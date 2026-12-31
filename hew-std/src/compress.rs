//! Hew runtime: gzip, deflate, and zlib compression/decompression.
//!
//! Provides compression and decompression using gzip, raw deflate, and zlib
//! formats for compiled Hew programs. Callers must pass an explicit
//! `max_output_len` to each decompression entry point so compressed input fails
//! closed instead of expanding until OOM. A conservative starting cap is
//! [`DEFAULT_MAX_OUTPUT_LEN`] bytes; tighten it per call site when a smaller
//! decoded payload is expected. Raw C codec buffers come from the sized-block
//! allocator and are released with [`hew_compress_free`]. The `_hew` adapters
//! instead return managed byte or string owners to compiled Hew code.
use hew_runtime::bytes::BytesTriple;
use hew_runtime::parse_error_slot::{self, ErrorMetadata, ErrorSlotKind};
use std::io::{self, Read};

use flate2::bufread::{DeflateDecoder, GzDecoder, ZlibDecoder};
use flate2::read::{DeflateEncoder, GzEncoder, ZlibEncoder};
use flate2::Compression;
use hew_cabi::cabi::{malloc_bytes, str_to_malloc};
use hew_cabi::string::{string_from_str, HewString};
use std::os::raw::c_char;

/// Conservative starting point for explicit decompression caps.
pub const DEFAULT_MAX_OUTPUT_LEN: usize = 64 * 1024 * 1024;

/// Last-error classification tags returned by [`hew_compress_last_error_kind`].
#[cfg(test)]
const COMPRESS_ERROR_OK: i32 = 0;
const COMPRESS_ERROR_INVALID_LIMIT: i32 = 1;
const COMPRESS_ERROR_OUTPUT_LIMIT_EXCEEDED: i32 = 2;
const COMPRESS_ERROR_CORRUPT_INPUT: i32 = 3;
const COMPRESS_ERROR_CODEC_FAILED: i32 = 4;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ReadMode {
    Compress,
    Decompress,
}

fn set_last_error(kind: i32, msg: impl Into<String>, limit: i64) {
    parse_error_slot::set_error_with_metadata(
        ErrorSlotKind::Compress,
        ErrorMetadata {
            kind,
            limit,
            ..ErrorMetadata::default()
        },
        msg,
    );
}

fn clear_last_error() {
    parse_error_slot::clear_error(ErrorSlotKind::Compress);
}

#[cfg(test)]
fn get_last_error() -> String {
    parse_error_slot::get_error(ErrorSlotKind::Compress).unwrap_or_default()
}

/// Return and clear the reason the most recent codec call in this actor (or
/// non-actor thread) failed, or the empty string if it succeeded.
///
/// Reading is the clear, so a reason is consumed exactly once and a later
/// successful call can never be read as the earlier failure. This is what
/// separates a valid empty codec result from a failed one: both produce zero
/// bytes, only the failure leaves a reason here.
/// The returned legacy C string is released with [`hew_cabi::cabi::free_cstring`].
#[must_use]
pub extern "C" fn hew_compress_last_error() -> *mut c_char {
    let message = parse_error_slot::get_error(ErrorSlotKind::Compress).unwrap_or_default();
    clear_last_error();
    str_to_malloc(&message)
}

/// Return and clear the latest codec error as an owned managed Hew string.
///
/// Returns null (the canonical empty managed string) when no error is recorded.
/// The C entry point keeps its legacy header-bearing, NUL-terminated contract;
/// compiled Hew callers use this entry point and release through string glue.
#[no_mangle]
#[must_use]
pub extern "C" fn hew_compress_last_error_hew() -> *mut HewString {
    let message = parse_error_slot::get_error(ErrorSlotKind::Compress).unwrap_or_default();
    clear_last_error();
    string_from_str(&message)
}

/// Return the structured error kind for the most recent codec call in this
/// actor (or non-actor thread) without clearing the slot.
///
/// Discriminants:
/// - `0`: ok (no error)
/// - `1`: invalid `max_output_len` (`InvalidLimit`)
/// - `2`: output exceeded `max_output_len` (`OutputLimitExceeded`)
/// - `3`: malformed, truncated, or invalid compressed stream (`CorruptInput`)
/// - `4`: other codec, null-argument, or allocation failure (`CodecFailed`)
#[no_mangle]
#[must_use]
pub extern "C" fn hew_compress_last_error_kind() -> i32 {
    parse_error_slot::get_metadata(ErrorSlotKind::Compress).kind
}

/// Return the limit value associated with the most recent `InvalidLimit` or
/// `OutputLimitExceeded` error in this actor (or non-actor thread), or `0`
/// otherwise.
#[no_mangle]
#[must_use]
pub extern "C" fn hew_compress_last_error_limit() -> i64 {
    parse_error_slot::get_metadata(ErrorSlotKind::Compress).limit
}

#[derive(Debug)]
enum CompressError {
    InvalidInput(&'static str),
    InvalidMaxOutputLen(i64),
    OutputLimitExceeded { limit: usize },
    OutputTooLargeForBytes { len: usize },
    Read(io::Error),
    AllocationFailed,
}

impl std::fmt::Display for CompressError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::InvalidInput(message) => f.write_str(message),
            Self::InvalidMaxOutputLen(limit) if *limit < 0 => {
                write!(f, "max output length must be non-negative, got {limit}")
            }
            Self::InvalidMaxOutputLen(limit) => {
                write!(
                    f,
                    "max output length exceeds addressable range, got {limit}"
                )
            }
            Self::OutputLimitExceeded { limit } => {
                write!(f, "output exceeded {limit} byte limit")
            }
            Self::OutputTooLargeForBytes { len } => {
                write!(
                    f,
                    "output of {len} bytes exceeds the maximum a bytes value can hold"
                )
            }
            Self::Read(err) => write!(f, "stream read failed: {err}"),
            Self::AllocationFailed => f.write_str("malloc failed"),
        }
    }
}

fn hew_max_output_len(max_output_len: i64) -> Result<usize, CompressError> {
    usize::try_from(max_output_len).map_err(|_| CompressError::InvalidMaxOutputLen(max_output_len))
}

/// Read input through `reader` into a `malloc`-allocated buffer.
///
/// Returns a pointer to the buffer and writes its length to `out_len`.
/// Returns null on read, size-limit, or allocation failure.
///
/// # Safety
///
/// `out_len` must point to a writable `usize`.
unsafe fn read_to_malloc(
    reader: impl Read,
    out_len: *mut usize,
    max_output_len: usize,
    mode: ReadMode,
) -> *mut u8 {
    let take_limit = (max_output_len as u64).saturating_add(1);
    let mut limited_reader = reader.take(take_limit);
    let mut buf = Vec::new();
    if let Err(err) = limited_reader.read_to_end(&mut buf) {
        let kind = match mode {
            ReadMode::Decompress => COMPRESS_ERROR_CORRUPT_INPUT,
            ReadMode::Compress => COMPRESS_ERROR_CODEC_FAILED,
        };
        set_last_error(kind, CompressError::Read(err).to_string(), 0);
        return std::ptr::null_mut();
    }
    if buf.len() > max_output_len {
        let reported_limit = i64::try_from(max_output_len).unwrap_or(i64::MAX);
        set_last_error(
            COMPRESS_ERROR_OUTPUT_LIMIT_EXCEEDED,
            CompressError::OutputLimitExceeded {
                limit: max_output_len,
            }
            .to_string(),
            reported_limit,
        );
        return std::ptr::null_mut();
    }
    let buf_len = buf.len();
    let ptr = malloc_bytes(&buf);
    if ptr.is_null() {
        set_last_error(
            COMPRESS_ERROR_CODEC_FAILED,
            CompressError::AllocationFailed.to_string(),
            0,
        );
        return std::ptr::null_mut();
    }
    // SAFETY: out_len is a valid writable pointer per caller contract.
    unsafe { *out_len = buf_len };
    clear_last_error();
    ptr
}

/// A decoder over a whole input buffer that refuses bytes left over once the
/// compressed data ends, so truncation and concatenation are not silent.
struct WholeInput<D> {
    decoder: D,
    rest: fn(&D) -> &[u8],
}

impl<D: Read> Read for WholeInput<D> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        let count = self.decoder.read(buf)?;
        if count == 0 && !buf.is_empty() && !(self.rest)(&self.decoder).is_empty() {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                "trailing data after the compressed stream",
            ));
        }
        Ok(count)
    }
}

/// Every member of a gzip file in turn, as RFC 1952 allows. Zero bytes after
/// the last member end the input, as GNU gzip treats the padding of a
/// block-padded file; anything else after a member must be another member.
struct GzipMembers<'a> {
    member: GzDecoder<&'a [u8]>,
    saw_member: bool,
}

impl<'a> GzipMembers<'a> {
    fn new(slice: &'a [u8]) -> Self {
        Self {
            member: GzDecoder::new(slice),
            saw_member: false,
        }
    }
}

impl Read for GzipMembers<'_> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if !self.saw_member && self.member.get_ref().is_empty() {
            return Err(io::Error::new(
                io::ErrorKind::UnexpectedEof,
                "empty gzip stream",
            ));
        }
        loop {
            let count = self.member.read(buf)?;
            if self.member.header().is_some() {
                self.saw_member = true;
            }
            if count > 0 || buf.is_empty() {
                return Ok(count);
            }
            if !self.saw_member {
                return Err(io::Error::new(
                    io::ErrorKind::InvalidInput,
                    "corrupt gzip stream missing header",
                ));
            }
            let rest = *self.member.get_ref();
            if rest.iter().all(|&byte| byte == 0) {
                return Ok(0);
            }
            self.member = GzDecoder::new(rest);
        }
    }
}

/// Build a byte slice from a raw pointer and length, returning `None` on
/// invalid arguments.
///
/// # Safety
///
/// `data` must point to at least `len` readable bytes, or be null when `len`
/// is 0.
unsafe fn input_slice<'a>(data: *const u8, len: usize) -> Option<&'a [u8]> {
    if data.is_null() && len > 0 {
        return None;
    }
    if len == 0 {
        Some(&[])
    } else {
        // SAFETY: Caller guarantees data is valid for len bytes.
        Some(unsafe { std::slice::from_raw_parts(data, len) })
    }
}

unsafe fn prepare_input<'a>(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
) -> Result<&'a [u8], *mut u8> {
    if out_len.is_null() {
        set_last_error(
            COMPRESS_ERROR_CODEC_FAILED,
            "output length pointer was null",
            0,
        );
        return Err(std::ptr::null_mut());
    }
    // SAFETY: out_len is non-null and writable per caller contract.
    unsafe { *out_len = 0 };
    // SAFETY: caller guarantees data validity; forwarding contract.
    let Some(slice) = (unsafe { input_slice(data, len) }) else {
        set_last_error(
            COMPRESS_ERROR_CODEC_FAILED,
            CompressError::InvalidInput("input pointer was null with non-zero length").to_string(),
            0,
        );
        return Err(std::ptr::null_mut());
    };
    Ok(slice)
}

unsafe fn hew_gzip_compress_with_limit(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to prepare_input.
    let slice = match unsafe { prepare_input(data, len, out_len) } {
        Ok(slice) => slice,
        Err(ptr) => return ptr,
    };
    // SAFETY: out_len is valid per caller contract; forwarding to read_to_malloc.
    unsafe {
        read_to_malloc(
            GzEncoder::new(slice, Compression::default()),
            out_len,
            max_output_len,
            ReadMode::Compress,
        )
    }
}

unsafe fn hew_gzip_decompress_with_limit(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to prepare_input.
    let slice = match unsafe { prepare_input(data, len, out_len) } {
        Ok(slice) => slice,
        Err(ptr) => return ptr,
    };
    // SAFETY: out_len is valid per caller contract; forwarding to read_to_malloc.
    unsafe {
        read_to_malloc(
            // The output limit covers the members' sum.
            GzipMembers::new(slice),
            out_len,
            max_output_len,
            ReadMode::Decompress,
        )
    }
}

unsafe fn hew_deflate_compress_with_limit(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to prepare_input.
    let slice = match unsafe { prepare_input(data, len, out_len) } {
        Ok(slice) => slice,
        Err(ptr) => return ptr,
    };
    // SAFETY: out_len is valid per caller contract; forwarding to read_to_malloc.
    unsafe {
        read_to_malloc(
            DeflateEncoder::new(slice, Compression::default()),
            out_len,
            max_output_len,
            ReadMode::Compress,
        )
    }
}

unsafe fn hew_deflate_decompress_with_limit(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to prepare_input.
    let slice = match unsafe { prepare_input(data, len, out_len) } {
        Ok(slice) => slice,
        Err(ptr) => return ptr,
    };
    // SAFETY: out_len is valid per caller contract; forwarding to read_to_malloc.
    unsafe {
        read_to_malloc(
            WholeInput {
                decoder: DeflateDecoder::new(slice),
                rest: |decoder| decoder.get_ref(),
            },
            out_len,
            max_output_len,
            ReadMode::Decompress,
        )
    }
}

unsafe fn hew_zlib_compress_with_limit(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to prepare_input.
    let slice = match unsafe { prepare_input(data, len, out_len) } {
        Ok(slice) => slice,
        Err(ptr) => return ptr,
    };
    // SAFETY: out_len is valid per caller contract; forwarding to read_to_malloc.
    unsafe {
        read_to_malloc(
            ZlibEncoder::new(slice, Compression::default()),
            out_len,
            max_output_len,
            ReadMode::Compress,
        )
    }
}

unsafe fn hew_zlib_decompress_with_limit(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to prepare_input.
    let slice = match unsafe { prepare_input(data, len, out_len) } {
        Ok(slice) => slice,
        Err(ptr) => return ptr,
    };
    // SAFETY: out_len is valid per caller contract; forwarding to read_to_malloc.
    unsafe {
        read_to_malloc(
            WholeInput {
                decoder: ZlibDecoder::new(slice),
                rest: |decoder| decoder.get_ref(),
            },
            out_len,
            max_output_len,
            ReadMode::Decompress,
        )
    }
}

/// Gzip compress `data`.
///
/// Returns a `malloc`-allocated buffer and writes its length to `out_len`. The
/// caller must free the buffer with [`hew_compress_free`]. Returns null on
/// error or if `data` is null with `len > 0`.
///
/// # Safety
///
/// `data` must point to at least `len` readable bytes, or be null when `len`
/// is 0. `out_len` must point to a writable `usize`.
pub unsafe extern "C" fn hew_gzip_compress(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to hew_gzip_compress_with_limit.
    unsafe { hew_gzip_compress_with_limit(data, len, out_len, usize::MAX) }
}

/// Gzip decompress `data`.
///
/// Returns a `malloc`-allocated buffer and writes its length to `out_len`. The
/// caller must free the buffer with [`hew_compress_free`]. Returns null on
/// error or if `data` is null with `len > 0`.
///
/// # Safety
///
/// `data` must point to at least `len` readable bytes, or be null when `len`
/// is 0. `out_len` must point to a writable `usize`.
pub unsafe extern "C" fn hew_gzip_decompress(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to hew_gzip_decompress_with_limit.
    unsafe { hew_gzip_decompress_with_limit(data, len, out_len, max_output_len) }
}

/// Raw deflate compress `data`.
///
/// Returns a `malloc`-allocated buffer and writes its length to `out_len`. The
/// caller must free the buffer with [`hew_compress_free`]. Returns null on
/// error or if `data` is null with `len > 0`.
///
/// # Safety
///
/// `data` must point to at least `len` readable bytes, or be null when `len`
/// is 0. `out_len` must point to a writable `usize`.
pub unsafe extern "C" fn hew_deflate_compress(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to hew_deflate_compress_with_limit.
    unsafe { hew_deflate_compress_with_limit(data, len, out_len, usize::MAX) }
}

/// Raw deflate decompress `data`.
///
/// Returns a `malloc`-allocated buffer and writes its length to `out_len`. The
/// caller must free the buffer with [`hew_compress_free`]. Returns null on
/// error or if `data` is null with `len > 0`.
///
/// # Safety
///
/// `data` must point to at least `len` readable bytes, or be null when `len`
/// is 0. `out_len` must point to a writable `usize`. `max_output_len` is the
/// caller-chosen decompression cap.
pub unsafe extern "C" fn hew_deflate_decompress(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to hew_deflate_decompress_with_limit.
    unsafe { hew_deflate_decompress_with_limit(data, len, out_len, max_output_len) }
}

/// Zlib compress `data`.
///
/// Returns a `malloc`-allocated buffer and writes its length to `out_len`. The
/// caller must free the buffer with [`hew_compress_free`]. Returns null on
/// error or if `data` is null with `len > 0`.
///
/// # Safety
///
/// `data` must point to at least `len` readable bytes, or be null when `len`
/// is 0. `out_len` must point to a writable `usize`.
pub unsafe extern "C" fn hew_zlib_compress(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to hew_zlib_compress_with_limit.
    unsafe { hew_zlib_compress_with_limit(data, len, out_len, usize::MAX) }
}

/// Zlib decompress `data`.
///
/// Returns a `malloc`-allocated buffer and writes its length to `out_len`. The
/// caller must free the buffer with [`hew_compress_free`]. Returns null on
/// error or if `data` is null with `len > 0`.
///
/// # Safety
///
/// `data` must point to at least `len` readable bytes, or be null when `len`
/// is 0. `out_len` must point to a writable `usize`. `max_output_len` is the
/// caller-chosen decompression cap.
pub unsafe extern "C" fn hew_zlib_decompress(
    data: *const u8,
    len: usize,
    out_len: *mut usize,
    max_output_len: usize,
) -> *mut u8 {
    // SAFETY: caller contract is forwarded to hew_zlib_decompress_with_limit.
    unsafe { hew_zlib_decompress_with_limit(data, len, out_len, max_output_len) }
}

/// Free a buffer previously returned by any `hew_gzip_*`, `hew_deflate_*`, or
/// `hew_zlib_*` function.
///
/// # Safety
///
/// `ptr` must be a pointer previously returned by one of the compression
/// functions in this module, and must not have been freed already. Null is
/// accepted (no-op).
pub unsafe extern "C" fn hew_compress_free(ptr: *mut u8) {
    if ptr.is_null() {
        return;
    }
    // SAFETY: ptr came from read_to_malloc's sized-block allocation.
    unsafe { hew_cabi::mem::buf_free(ptr.cast()) }; // CSTRING-FREE: sized-block (read_to_malloc = malloc_bytes byte buffer)
}

// ---------------------------------------------------------------------------
// BytesTriple-ABI wrappers (used by std/compress.hew)
//
// All `_hew` entry points follow the BytesTriple ABI:
//   - `bytes` input args are passed as `*const BytesTriple` (by-pointer consumer).
//   - `bytes` return values are returned as `BytesTriple` by value, with a
//     matching `_raw` sibling that writes through a caller-supplied `*mut BytesTriple`
//     for use in the compiler's call-site out-pointer path.
//
// The by-pointer convention and `_raw` sidecars exist because codegen does not
// yet emit C-ABI coercion for by-value struct arguments and returns.
// ---------------------------------------------------------------------------

/// Extract a byte slice from a `BytesTriple` by-pointer consumer argument.
///
/// Returns an empty slice for a null pointer or a zero-length triple.
///
/// # Safety
///
/// If non-null, `triple` must point to a live `BytesTriple` whose payload
/// is valid for at least `offset + len` bytes.
unsafe fn bytes_slice_from_triple<'a>(triple: *const BytesTriple) -> &'a [u8] {
    if triple.is_null() {
        return &[];
    }
    // SAFETY: caller guarantees triple is non-null and valid.
    let t = unsafe { &*triple };
    if t.len == 0 || t.ptr.is_null() {
        return &[];
    }
    let offset = t.offset as usize;
    let len = t.len as usize;
    // SAFETY: t.ptr + offset is valid for len bytes per BytesTriple invariant.
    unsafe { std::slice::from_raw_parts(t.ptr.add(offset), len) }
}

/// Allocate a `BytesTriple` from a byte slice via the runtime allocator.
fn bytes_triple_from_slice(data: &[u8]) -> BytesTriple {
    if data.is_empty() {
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    }
    let Ok(len) = u32::try_from(data.len()) else {
        // Saturating here would hand back a silently truncated buffer that
        // reports success, so refuse the conversion instead.
        set_last_error(
            COMPRESS_ERROR_CODEC_FAILED,
            CompressError::OutputTooLargeForBytes { len: data.len() }.to_string(),
            0,
        );
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    };
    // SAFETY: data is valid for len bytes; hew_bytes_from_static copies the slice.
    unsafe { hew_runtime::bytes::hew_bytes_from_static(data.as_ptr(), len) }
}

/// Helper: compress input triple via `f(ptr, len, &out_len) -> *mut u8`.
///
/// # Safety
///
/// `triple` must be null or a valid `*const BytesTriple`.
unsafe fn compress_triple(
    triple: *const BytesTriple,
    f: unsafe extern "C" fn(*const u8, usize, *mut usize) -> *mut u8,
) -> BytesTriple {
    // SAFETY: forwarded per function contract.
    let input = unsafe { bytes_slice_from_triple(triple) };
    let mut out_len: usize = 0;
    // SAFETY: input slice is valid; out_len is writable.
    let ptr = unsafe { f(input.as_ptr(), input.len(), &raw mut out_len) };
    if ptr.is_null() {
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    }
    // SAFETY: ptr is valid for out_len bytes.
    let slice = unsafe { std::slice::from_raw_parts(ptr, out_len) };
    let result = bytes_triple_from_slice(slice);
    // SAFETY: ptr came from the codec function's sized-block allocation.
    unsafe { hew_compress_free(ptr) };
    result
}

/// Helper: decompress input triple via `f(ptr, len, &out_len, max) -> *mut u8`.
///
/// # Safety
///
/// `triple` must be null or a valid `*const BytesTriple`.
unsafe fn decompress_triple(
    triple: *const BytesTriple,
    max_output_len: i64,
    f: unsafe extern "C" fn(*const u8, usize, *mut usize, usize) -> *mut u8,
) -> BytesTriple {
    let max_output_len = match hew_max_output_len(max_output_len) {
        Ok(limit) => limit,
        Err(err) => {
            set_last_error(
                COMPRESS_ERROR_INVALID_LIMIT,
                err.to_string(),
                max_output_len,
            );
            return BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
        }
    };
    // SAFETY: forwarded per function contract.
    let input = unsafe { bytes_slice_from_triple(triple) };
    let mut out_len: usize = 0;
    // SAFETY: input slice is valid; out_len is writable.
    let ptr = unsafe {
        f(
            input.as_ptr(),
            input.len(),
            &raw mut out_len,
            max_output_len,
        )
    };
    if ptr.is_null() {
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    }
    // SAFETY: ptr is valid for out_len bytes.
    let slice = unsafe { std::slice::from_raw_parts(ptr, out_len) };
    let result = bytes_triple_from_slice(slice);
    // SAFETY: ptr came from the codec function's sized-block allocation.
    unsafe { hew_compress_free(ptr) };
    result
}

/// Gzip-compress `data` (`bytes`), returning a new `BytesTriple`.
///
/// Receives `data` as `*const BytesTriple` (by-pointer consumer convention).
/// Returns a `BytesTriple` by value; codegen classifies the aggregate return
/// per target (register pair on 64-bit SysV/AAPCS, sret on x64 Windows).
///
/// # Safety
///
/// `data` must be null or a valid `*const BytesTriple` for the duration of
/// the call.
#[no_mangle]
pub unsafe extern "C" fn hew_gzip_compress_hew(data: *const BytesTriple) -> BytesTriple {
    // SAFETY: data is null-or-valid per caller contract.
    unsafe { compress_triple(data, hew_gzip_compress) }
}

/// Gzip-decompress `data` (`bytes`), returning a new `BytesTriple`.
///
/// # Safety
///
/// `data` must be null or a valid `*const BytesTriple`. `max_output_len` must
/// be non-negative.
#[no_mangle]
pub unsafe extern "C" fn hew_gzip_decompress_hew(
    data: *const BytesTriple,
    max_output_len: i64,
) -> BytesTriple {
    // SAFETY: data is null-or-valid per caller contract.
    unsafe { decompress_triple(data, max_output_len, hew_gzip_decompress) }
}

/// Deflate-compress `data` (`bytes`), returning a new `BytesTriple`.
///
/// # Safety
///
/// `data` must be null or a valid `*const BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_deflate_compress_hew(data: *const BytesTriple) -> BytesTriple {
    // SAFETY: data is null-or-valid per caller contract.
    unsafe { compress_triple(data, hew_deflate_compress) }
}

/// Deflate-decompress `data` (`bytes`), returning a new `BytesTriple`.
///
/// # Safety
///
/// `data` must be null or a valid `*const BytesTriple`. `max_output_len` must
/// be non-negative.
#[no_mangle]
pub unsafe extern "C" fn hew_deflate_decompress_hew(
    data: *const BytesTriple,
    max_output_len: i64,
) -> BytesTriple {
    // SAFETY: data is null-or-valid per caller contract.
    unsafe { decompress_triple(data, max_output_len, hew_deflate_decompress) }
}

/// Zlib-compress `data` (`bytes`), returning a new `BytesTriple`.
///
/// # Safety
///
/// `data` must be null or a valid `*const BytesTriple`.
#[no_mangle]
pub unsafe extern "C" fn hew_zlib_compress_hew(data: *const BytesTriple) -> BytesTriple {
    // SAFETY: data is null-or-valid per caller contract.
    unsafe { compress_triple(data, hew_zlib_compress) }
}

/// Zlib-decompress `data` (`bytes`), returning a new `BytesTriple`.
///
/// # Safety
///
/// `data` must be null or a valid `*const BytesTriple`. `max_output_len` must
/// be non-negative.
#[no_mangle]
pub unsafe extern "C" fn hew_zlib_decompress_hew(
    data: *const BytesTriple,
    max_output_len: i64,
) -> BytesTriple {
    // SAFETY: data is null-or-valid per caller contract.
    unsafe { decompress_triple(data, max_output_len, hew_zlib_decompress) }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    #[test]
    fn error_readers_preserve_c_and_managed_string_contracts() {
        use hew_cabi::string::{string_as_str, string_release};

        set_last_error(COMPRESS_ERROR_CODEC_FAILED, "raw codec error", 0);
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_CODEC_FAILED);
        let raw = hew_compress_last_error();
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_OK);
        // SAFETY: the C error reader returns a legacy header-bearing C string.
        unsafe {
            assert_eq!(std::ffi::CStr::from_ptr(raw).to_bytes(), b"raw codec error");
            hew_cabi::cabi::free_cstring(raw);
        }
        set_last_error(COMPRESS_ERROR_CORRUPT_INPUT, "managed codec error 雪", 0);
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_CORRUPT_INPUT);
        let managed = hew_compress_last_error_hew();
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_OK);
        assert_eq!(hew_compress_last_error_limit(), 0);
        let cleared = hew_compress_last_error_hew();
        assert!(cleared.is_null(), "cleared slot must return canonical null");
        // SAFETY: the managed reader transfers independent string owners;
        // the empty representation may be null and the shared helpers accept it.
        unsafe {
            assert_eq!(string_as_str(managed), "managed codec error 雪");
            assert_eq!(string_as_str(cleared), "");
            string_release(managed);
            string_release(cleared);
        }
    }

    #[test]
    fn structured_error_classification_covers_all_kinds_and_clears_on_success() {
        use hew_cabi::string::{string_as_str, string_release};

        // 1. InvalidLimit via negative max_output_len on _hew entry point.
        let empty_triple = BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        // SAFETY: empty_triple is a valid zero-length BytesTriple.
        let _ = unsafe { hew_gzip_decompress_hew(&raw const empty_triple, -42) };
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_INVALID_LIMIT);
        assert_eq!(hew_compress_last_error_limit(), -42);
        let msg = hew_compress_last_error_hew();
        // SAFETY: msg is a live managed string owner.
        unsafe {
            assert!(string_as_str(msg).contains("-42"));
            string_release(msg);
        }
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_OK);
        assert_eq!(hew_compress_last_error_limit(), 0);

        // 2. OutputLimitExceeded records kind=2 and exact limit.
        let payload = [b'A'; 64];
        let mut compressed_len: usize = 0;
        // SAFETY: payload is a valid byte slice; compressed_len is writable.
        let compressed =
            unsafe { hew_zlib_compress(payload.as_ptr(), payload.len(), &raw mut compressed_len) };
        assert!(!compressed.is_null());
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_OK);
        let mut out_len: usize = 0;
        // SAFETY: compressed is valid for compressed_len bytes.
        let over = unsafe { hew_zlib_decompress(compressed, compressed_len, &raw mut out_len, 8) };
        assert!(over.is_null());
        assert_eq!(
            hew_compress_last_error_kind(),
            COMPRESS_ERROR_OUTPUT_LIMIT_EXCEEDED
        );
        assert_eq!(hew_compress_last_error_limit(), 8);
        // SAFETY: compressed was allocated by hew_zlib_compress.
        unsafe { hew_compress_free(compressed) };

        // 3. CorruptInput records kind=3 and limit=0 for malformed compressed input.
        let garbage = [1_u8, 2, 3, 4];
        // SAFETY: garbage is a valid byte slice.
        let bad = unsafe {
            hew_gzip_decompress(
                garbage.as_ptr(),
                garbage.len(),
                &raw mut out_len,
                DEFAULT_MAX_OUTPUT_LEN,
            )
        };
        assert!(bad.is_null());
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_CORRUPT_INPUT);
        assert_eq!(hew_compress_last_error_limit(), 0);

        // 4. CodecFailed records kind=4 for invalid C pointers.
        // SAFETY: testing null data with non-zero len.
        let bad_ptr = unsafe { hew_gzip_compress(std::ptr::null(), 4, &raw mut out_len) };
        assert!(bad_ptr.is_null());
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_CODEC_FAILED);
        assert_eq!(hew_compress_last_error_limit(), 0);

        // 5. Subsequent success clears kind, limit, and message.
        // SAFETY: payload is a valid byte slice.
        let ok = unsafe { hew_gzip_compress(payload.as_ptr(), payload.len(), &raw mut out_len) };
        assert!(!ok.is_null());
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_OK);
        assert_eq!(hew_compress_last_error_limit(), 0);
        assert!(hew_compress_last_error_hew().is_null());
        // SAFETY: ok was allocated by hew_gzip_compress.
        unsafe { hew_compress_free(ok) };
    }

    fn copy_and_free(ptr: *mut u8, len: usize) -> Vec<u8> {
        assert!(!ptr.is_null(), "pointer must be non-null");
        // SAFETY: ptr is valid for len bytes and allocated by this module.
        let bytes = unsafe { std::slice::from_raw_parts(ptr, len) }.to_vec();
        // SAFETY: ptr was allocated by this module.
        unsafe { hew_compress_free(ptr) };
        bytes
    }

    fn assert_limit_error_contains(expected: &str) {
        let err = get_last_error();
        assert!(
            err.contains(expected),
            "expected error containing {expected:?}, got {err:?}"
        );
    }

    fn gzip_zeros_stream(total_len: usize) -> Vec<u8> {
        let mut encoder = flate2::write::GzEncoder::new(Vec::new(), Compression::best());
        let chunk = vec![0_u8; 64 * 1024];
        let mut remaining = total_len;
        while remaining > 0 {
            let take = remaining.min(chunk.len());
            encoder
                .write_all(&chunk[..take])
                .expect("streaming gzip write should succeed");
            remaining -= take;
        }
        encoder.finish().expect("finishing gzip should succeed")
    }

    /// Helper: compress then decompress, asserting the roundtrip matches.
    unsafe fn assert_roundtrip(
        input: &[u8],
        compress_fn: unsafe extern "C" fn(*const u8, usize, *mut usize) -> *mut u8,
        decompress_fn: unsafe extern "C" fn(*const u8, usize, *mut usize, usize) -> *mut u8,
    ) {
        let mut compressed_len: usize = 0;
        // SAFETY: input is a valid slice; compressed_len is writable.
        let compressed =
            unsafe { compress_fn(input.as_ptr(), input.len(), &raw mut compressed_len) };
        assert!(!compressed.is_null(), "compression returned null");
        assert!(compressed_len > 0 || input.is_empty());

        let mut decompressed_len: usize = 0;
        // SAFETY: compressed is valid for compressed_len bytes; decompressed_len is writable.
        let decompressed = unsafe {
            decompress_fn(
                compressed,
                compressed_len,
                &raw mut decompressed_len,
                input.len(),
            )
        };
        assert!(!decompressed.is_null(), "decompression returned null");
        assert_eq!(decompressed_len, input.len());

        // SAFETY: decompressed is valid for decompressed_len bytes.
        let result = unsafe { std::slice::from_raw_parts(decompressed, decompressed_len) };
        assert_eq!(result, input);

        // SAFETY: both pointers were allocated by compression functions.
        unsafe {
            hew_compress_free(compressed);
            hew_compress_free(decompressed);
        };
    }

    #[test]
    fn test_gzip_roundtrip() {
        let input = b"Hello, Hew compression!";
        // SAFETY: input is a valid byte slice.
        unsafe { assert_roundtrip(input, hew_gzip_compress, hew_gzip_decompress) };
    }

    #[test]
    fn test_deflate_roundtrip() {
        let input = b"Deflate roundtrip test data";
        // SAFETY: input is a valid byte slice.
        unsafe { assert_roundtrip(input, hew_deflate_compress, hew_deflate_decompress) };
    }

    #[test]
    fn test_zlib_roundtrip() {
        let input = b"Zlib roundtrip test data";
        // SAFETY: input is a valid byte slice.
        unsafe { assert_roundtrip(input, hew_zlib_compress, hew_zlib_decompress) };
    }

    #[test]
    fn empty_input_compress_returns_nonnull_and_roundtrips() {
        // Empty-input path exercises the malloc_bytes sentinel allocation.
        // Gzip always emits a non-empty stream (header + trailer) even for
        // empty input, so compressed_len > 0 and the decompressed result is
        // empty but the returned pointer is non-null (1-byte sentinel).
        // SAFETY: empty slice is a valid input for all compression functions.
        unsafe {
            let mut compressed_len: usize = 0;
            let compressed = hew_gzip_compress([].as_ptr(), 0, &raw mut compressed_len);
            assert!(
                !compressed.is_null(),
                "gzip compress empty must return non-null"
            );

            let mut decompressed_len: usize = 999;
            let decompressed = hew_gzip_decompress(
                compressed,
                compressed_len,
                &raw mut decompressed_len,
                DEFAULT_MAX_OUTPUT_LEN,
            );
            assert!(
                !decompressed.is_null(),
                "gzip decompress empty must return non-null"
            );
            assert_eq!(
                decompressed_len, 0,
                "decompressed length of empty input must be 0"
            );

            hew_compress_free(compressed);
            hew_compress_free(decompressed);
        }
    }

    #[test]
    fn empty_input_decompress_returns_corrupt_input() {
        let mut out_len: usize = 99;
        // SAFETY: empty slice is valid for length 0.
        let gzip_res = unsafe {
            hew_gzip_decompress([].as_ptr(), 0, &raw mut out_len, DEFAULT_MAX_OUTPUT_LEN)
        };
        assert!(gzip_res.is_null(), "empty gzip input must fail");
        assert_eq!(out_len, 0);
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_CORRUPT_INPUT);

        let empty_triple = BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        // SAFETY: empty_triple is a valid zero-length BytesTriple.
        let triple_res = unsafe {
            hew_gzip_decompress_hew(
                &raw const empty_triple,
                i64::try_from(DEFAULT_MAX_OUTPUT_LEN).unwrap(),
            )
        };
        assert!(triple_res.ptr.is_null());
        assert_eq!(triple_res.len, 0);
        assert_eq!(hew_compress_last_error_kind(), COMPRESS_ERROR_CORRUPT_INPUT);
    }

    #[test]
    fn test_large_data() {
        // 64 KiB of repeating pattern — should compress well.
        #[expect(
            clippy::cast_sign_loss,
            reason = "test data: modular result always fits in u8"
        )]
        let input: Vec<u8> = (0..65_536).map(|i| (i % 251) as u8).collect();
        // SAFETY: input is a valid byte slice.
        unsafe {
            assert_roundtrip(&input, hew_gzip_compress, hew_gzip_decompress);
            assert_roundtrip(&input, hew_deflate_compress, hew_deflate_decompress);
            assert_roundtrip(&input, hew_zlib_compress, hew_zlib_decompress);
        };

        // Verify compression actually reduced size.
        let mut compressed_len: usize = 0;
        // SAFETY: input is valid; compressed_len is writable.
        let compressed =
            unsafe { hew_gzip_compress(input.as_ptr(), input.len(), &raw mut compressed_len) };
        assert!(!compressed.is_null());
        assert!(
            compressed_len < input.len(),
            "expected compression to reduce size: {compressed_len} >= {}",
            input.len()
        );
        // SAFETY: pointer was allocated by hew_gzip_compress.
        unsafe { hew_compress_free(compressed) };
    }

    #[test]
    fn test_null_handling() {
        // Null data with len > 0 should return null.
        let mut out_len: usize = 0;
        // SAFETY: testing null handling; out_len is writable.
        let result = unsafe { hew_gzip_compress(std::ptr::null(), 10, &raw mut out_len) };
        assert!(result.is_null());

        // Null out_len should return null.
        let data = b"test";
        // SAFETY: data is valid; testing null out_len.
        let result = unsafe { hew_gzip_compress(data.as_ptr(), data.len(), std::ptr::null_mut()) };
        assert!(result.is_null());

        // Free null is a no-op.
        // SAFETY: null is explicitly allowed.
        unsafe { hew_compress_free(std::ptr::null_mut()) };
    }

    #[test]
    fn test_gzip_zero_burst_roundtrip_with_explicit_limit() {
        let input = vec![0_u8; 10 * 1024 * 1024];

        let mut compressed_len: usize = 0;
        // SAFETY: input is a valid byte slice.
        let compressed =
            unsafe { hew_gzip_compress(input.as_ptr(), input.len(), &raw mut compressed_len) };
        assert!(!compressed.is_null(), "compression returned null");
        assert!(
            compressed_len < 32 * 1024,
            "expected 10 MiB of zeros to compress below 32 KiB, got {compressed_len}"
        );

        let mut decompressed_len: usize = 0;
        // SAFETY: compressed is valid for compressed_len bytes.
        let decompressed = unsafe {
            hew_gzip_decompress(
                compressed,
                compressed_len,
                &raw mut decompressed_len,
                DEFAULT_MAX_OUTPUT_LEN,
            )
        };
        assert!(!decompressed.is_null(), "decompression returned null");
        assert_eq!(decompressed_len, input.len());
        // SAFETY: decompressed is valid for decompressed_len bytes.
        let roundtrip = unsafe { std::slice::from_raw_parts(decompressed, decompressed_len) };
        assert_eq!(roundtrip, input);

        // SAFETY: both pointers were allocated by this module.
        unsafe {
            hew_compress_free(compressed);
            hew_compress_free(decompressed);
        };
    }

    #[test]
    fn test_gzip_decompress_rejects_large_bomb() {
        const BOMB_UNCOMPRESSED_LEN: usize = 10 * 1024 * 1024;
        const LOW_LIMIT: usize = 1024 * 1024;

        let compressed = gzip_zeros_stream(BOMB_UNCOMPRESSED_LEN);
        assert!(
            compressed.len() < 16 * 1024,
            "expected a small compressed bomb, got {} bytes",
            compressed.len()
        );

        let mut out_len: usize = 123;
        // SAFETY: compressed is a valid byte slice.
        let decompressed = unsafe {
            hew_gzip_decompress(
                compressed.as_ptr(),
                compressed.len(),
                &raw mut out_len,
                LOW_LIMIT,
            )
        };
        assert!(decompressed.is_null(), "bomb decompression should fail");
        assert_eq!(out_len, 0, "failing decode must zero out_len");
        assert_limit_error_contains("1048576 byte limit");
    }

    #[test]
    fn test_gzip_decompress_boundary_at_limit() {
        const LIMIT: usize = 64 * 1024;

        let exact_input = vec![0_u8; LIMIT];
        let over_input = vec![0_u8; LIMIT + 1];
        let mut compressed_exact_len: usize = 0;
        let mut compressed_over_len: usize = 0;
        // SAFETY: both inputs are valid byte slices.
        let compressed_exact = unsafe {
            hew_gzip_compress_with_limit(
                exact_input.as_ptr(),
                exact_input.len(),
                &raw mut compressed_exact_len,
                usize::MAX,
            )
        };
        // SAFETY: over_input is a valid byte slice.
        let compressed_over = unsafe {
            hew_gzip_compress_with_limit(
                over_input.as_ptr(),
                over_input.len(),
                &raw mut compressed_over_len,
                usize::MAX,
            )
        };
        let compressed_exact_bytes = copy_and_free(compressed_exact, compressed_exact_len);
        let compressed_over_bytes = copy_and_free(compressed_over, compressed_over_len);

        let mut exact_len: usize = 0;
        // SAFETY: compressed_exact_bytes is a valid byte slice.
        let exact = unsafe {
            hew_gzip_decompress_with_limit(
                compressed_exact_bytes.as_ptr(),
                compressed_exact_bytes.len(),
                &raw mut exact_len,
                LIMIT,
            )
        };
        assert!(!exact.is_null(), "exact-limit decode should succeed");
        assert_eq!(exact_len, LIMIT);
        // SAFETY: exact was allocated by this module.
        unsafe { hew_compress_free(exact) };

        let mut over_len: usize = LIMIT;
        // SAFETY: compressed_over_bytes is a valid byte slice.
        let over = unsafe {
            hew_gzip_decompress_with_limit(
                compressed_over_bytes.as_ptr(),
                compressed_over_bytes.len(),
                &raw mut over_len,
                LIMIT,
            )
        };
        assert!(over.is_null(), "cap+1 decode should fail");
        assert_eq!(over_len, 0, "failing decode must zero out_len");
        assert_limit_error_contains("65536 byte limit");
    }

    #[test]
    fn test_gzip_compress_boundary_at_limit() {
        #[expect(
            clippy::cast_possible_truncation,
            reason = "test data masks values to one byte before the cast"
        )]
        let input: Vec<u8> = (0usize..131_072)
            .map(|i| ((i.wrapping_mul(17) ^ (i >> 3)) & 0xff) as u8)
            .collect();

        let mut baseline_len: usize = 0;
        // SAFETY: input is a valid byte slice.
        let baseline = unsafe {
            hew_gzip_compress_with_limit(
                input.as_ptr(),
                input.len(),
                &raw mut baseline_len,
                usize::MAX,
            )
        };
        assert!(!baseline.is_null(), "baseline compression should succeed");
        // SAFETY: baseline was allocated by this module.
        unsafe { hew_compress_free(baseline) };

        let mut exact_len: usize = 0;
        // SAFETY: input is a valid byte slice.
        let exact = unsafe {
            hew_gzip_compress_with_limit(
                input.as_ptr(),
                input.len(),
                &raw mut exact_len,
                baseline_len,
            )
        };
        assert!(
            !exact.is_null(),
            "exact compressed-size limit should succeed"
        );
        assert_eq!(exact_len, baseline_len);
        // SAFETY: exact was allocated by this module.
        unsafe { hew_compress_free(exact) };

        let mut over_len: usize = baseline_len;
        // SAFETY: input is a valid byte slice.
        let over = unsafe {
            hew_gzip_compress_with_limit(
                input.as_ptr(),
                input.len(),
                &raw mut over_len,
                baseline_len.saturating_sub(1),
            )
        };
        assert!(
            over.is_null(),
            "compressed output above the cap should fail"
        );
        assert_eq!(over_len, 0, "failing encode must zero out_len");
        assert_limit_error_contains(&format!("{} byte limit", baseline_len - 1));
    }
}
