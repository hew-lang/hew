//! Managed UTF-8 string carrier shared by compiled Hew code and its runtime.
//!
//! A Hew string value is one opaque pointer to an immutable allocation. The
//! pointer names the allocation header, never a C character buffer. The exact
//! byte and scalar lengths plus an eagerly built bounded-stride index make
//! scalar indexing constant time and preserve embedded NUL bytes. Foreign C strings enter and leave only through
//! explicit copying adapters.

use core::slice;
use core::str::{self, Utf8Error};
use std::alloc::{alloc, dealloc, realloc, Layout};
use std::ffi::CStr;
use std::os::raw::c_char;
use std::sync::atomic::{AtomicU32, Ordering};

/// Opaque pointee for the managed Hew string handle.
///
/// Its allocation layout is private. Runtime and package code must use the
/// helpers in this module instead of dereferencing or casting the handle.
#[repr(C)]
#[derive(Debug)]
pub struct HewString {
    _private: [u8; 0],
}

#[repr(C)]
struct HewStringHeader<Length = usize> {
    byte_len: Length,
    capacity: Length,
    scalar_len: Length,
    rc: AtomicU32,
}

/// Native-target offset of the byte length for read-only debugger tooling.
/// Runtime and package code should use [`string_as_bytes`] instead.
pub const STRING_DEBUG_BYTE_LEN_OFFSET: usize = core::mem::offset_of!(HewStringHeader, byte_len);

/// Native-target offset of the atomic owner count for read-only inspection.
pub const STRING_DEBUG_REFCOUNT_OFFSET: usize = core::mem::offset_of!(HewStringHeader, rc);

/// Header size for a debugger describing a supported target's managed strings.
/// Derive cross-target offsets from the allocation header declaration as well.
#[must_use]
pub const fn string_debug_header_size(pointer_bytes: u64) -> Option<u64> {
    let size = match pointer_bytes {
        4 => core::mem::size_of::<HewStringHeader<u32>>() as u64,
        8 => core::mem::size_of::<HewStringHeader<u64>>() as u64,
        _ => return None,
    };
    // A 32-bit host can align u64 to four bytes. Apply the target pointer's
    // alignment to the same fields when describing a 64-bit allocation.
    Some(size.next_multiple_of(pointer_bytes))
}

const MAX_REFCOUNT: u32 = u32::MAX / 2;

/// Owner count of a string that is never freed or written: a compiler-emitted
/// literal in read-only image memory. Retain and release leave it untouched,
/// and append copies it like any other shared string. A counted string aborts
/// at [`MAX_REFCOUNT`] long before it could reach this value.
pub const STRING_IMMORTAL_REFCOUNT: u32 = u32::MAX;

/// Whether `value` is an immortal literal rather than a counted allocation.
/// Immortal strings own no heap storage, so budget accounting skips them.
///
/// # Safety
///
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_is_immortal(value: *const HewString) -> bool {
    // SAFETY: the caller supplies a live managed allocation.
    !value.is_null()
        && unsafe { (*header(value)).rc.load(Ordering::Relaxed) } == STRING_IMMORTAL_REFCOUNT
}

/// Whether `value` may be retained directly by no-op string operations without
/// carrying spare append capacity across actor heap-budget boundaries.
///
/// # Safety
///
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_is_immortal_or_exact(value: *const HewString) -> bool {
    if value.is_null() {
        return false;
    }
    // SAFETY: the caller supplies a live managed allocation.
    let hdr = unsafe { &*header(value) };
    hdr.rc.load(Ordering::Relaxed) == STRING_IMMORTAL_REFCOUNT || hdr.capacity == hdr.byte_len
}

/// Static ASCII string with the exact [`HewStringHeader`] layout and
/// [`STRING_IMMORTAL_REFCOUNT`], requiring neither heap allocation nor a
/// non-ASCII scalar index table.
#[repr(C)]
struct StaticAsciiString<const N: usize> {
    header: HewStringHeader,
    bytes: [u8; N],
}

const _: () = {
    assert!(
        core::mem::offset_of!(StaticAsciiString<1>, bytes)
            == core::mem::size_of::<HewStringHeader>()
    );
    assert!(
        core::mem::offset_of!(StaticAsciiString<4>, bytes)
            == core::mem::size_of::<HewStringHeader>()
    );
};

impl<const N: usize> StaticAsciiString<N> {
    const fn new(bytes: [u8; N]) -> Self {
        let mut i = 0;
        while i < N {
            assert!(
                bytes[i].is_ascii(),
                "StaticAsciiString requires ASCII bytes"
            );
            i += 1;
        }
        Self {
            header: HewStringHeader {
                byte_len: N,
                capacity: N,
                scalar_len: N,
                rc: AtomicU32::new(STRING_IMMORTAL_REFCOUNT),
            },
            bytes,
        }
    }

    const fn as_ptr(&'static self) -> *mut HewString {
        core::ptr::from_ref(self).cast::<HewString>().cast_mut()
    }
}

static IMMORTAL_TRUE: StaticAsciiString<4> = StaticAsciiString::new(*b"true");
static IMMORTAL_FALSE: StaticAsciiString<5> = StaticAsciiString::new(*b"false");
static IMMORTAL_ASCII: [StaticAsciiString<1>; 128] = {
    let mut table = [const { StaticAsciiString::new([0]) }; 128];
    let mut byte = 0usize;
    while byte < 128 {
        #[expect(
            clippy::cast_possible_truncation,
            reason = "loop bound keeps byte in 0..128"
        )]
        {
            table[byte] = StaticAsciiString::new([byte as u8]);
        }
        byte += 1;
    }
    table
};

/// The shared handle for text of one ASCII character, or `None` for other text.
///
/// It owns no heap storage, so a caller that charges a budget for new text
/// must not charge for this.
#[inline]
#[must_use]
pub const fn string_shared(text: &[u8]) -> Option<*mut HewString> {
    match text {
        [byte] if byte.is_ascii() => Some(IMMORTAL_ASCII[*byte as usize].as_ptr()),
        _ => None,
    }
}

/// Return an immortal managed string handle for `"true"` or `"false"`.
///
/// Retain, release, and budget accounting treat the returned handle as a
/// zero-cost static literal; any append copies it into a counted allocation.
#[must_use]
pub const fn string_from_bool(value: bool) -> *mut HewString {
    if value {
        IMMORTAL_TRUE.as_ptr()
    } else {
        IMMORTAL_FALSE.as_ptr()
    }
}
/// Scalar stride of the non-ASCII UTF-8 offset index appended to a string header.
pub const INDEX_STRIDE: usize = 32;

// Non-ASCII allocations keep a byte offset for every INDEX_STRIDE-th scalar
// after the UTF-8 capacity. The table belongs to the same allocation and is
// fully initialized before a handle can be shared.
const _: () = assert!(core::mem::align_of::<HewStringHeader>() >= core::mem::align_of::<usize>());

#[inline]
fn try_index_offset(capacity: usize) -> Option<usize> {
    let align = core::mem::align_of::<usize>();
    core::mem::size_of::<HewStringHeader>()
        .checked_add(capacity)?
        .checked_add(align - 1)
        .map(|size| size & !(align - 1))
}

#[inline]
fn index_offset(capacity: usize) -> usize {
    try_index_offset(capacity).unwrap_or_else(|| std::process::abort())
}

#[cold]
#[inline(never)]
fn abort_allocation() -> ! {
    std::process::abort()
}

#[cold]
#[inline(never)]
fn try_indexed_allocation_size(capacity: usize) -> Option<usize> {
    let table = capacity
        .div_ceil(INDEX_STRIDE)
        .checked_mul(core::mem::size_of::<usize>())?;
    let size = try_index_offset(capacity)?.checked_add(table)?;
    isize::try_from(size).ok().map(|_| size)
}

#[inline]
fn try_allocation_size(capacity: usize, indexed: bool) -> Option<usize> {
    if indexed {
        try_indexed_allocation_size(capacity)
    } else {
        let size = core::mem::size_of::<HewStringHeader>().checked_add(capacity)?;
        isize::try_from(size).ok().map(|_| size)
    }
}

#[inline]
fn try_allocation_layout(capacity: usize, indexed: bool) -> Option<Layout> {
    let size = try_allocation_size(capacity, indexed)?;
    Layout::from_size_align(size, core::mem::align_of::<HewStringHeader>()).ok()
}

#[inline]
fn allocation_layout(capacity: usize, indexed: bool) -> Layout {
    try_allocation_layout(capacity, indexed).unwrap_or_else(|| abort_allocation())
}

#[inline]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "string blocks are allocated with align_of::<HewStringHeader>()"
)]
fn try_alloc_string_block(layout: Layout) -> *mut HewStringHeader {
    // SAFETY: every string layout includes `HewStringHeader`, so `layout.size() > 0`.
    unsafe { alloc(layout) }.cast::<HewStringHeader>() // ALLOCATOR-PAIRING: GlobalAlloc
}

#[inline]
fn alloc_string_block(layout: Layout) -> *mut HewStringHeader {
    let allocation = try_alloc_string_block(layout);
    if allocation.is_null() {
        abort_allocation();
    }
    allocation
}

unsafe fn index_table(value: *const HewString) -> *const usize {
    // SAFETY: callers hold a live non-ASCII allocation. Its table starts at
    // the aligned end of the UTF-8 capacity, within its single owned block.
    unsafe {
        value
            .cast::<u8>()
            .add(index_offset((*header(value)).capacity))
            .cast()
    }
}

unsafe fn write_index(value: *mut HewString, byte_start: usize, scalar_start: usize) {
    // SAFETY: the caller has exclusive access to initialized UTF-8 bytes and
    // allocated table capacity. Table writes are disjoint from the byte slice.
    unsafe {
        let table = index_table(value).cast_mut();
        for (index, (offset, _)) in string_as_str(value)[byte_start..]
            .char_indices()
            .enumerate()
        {
            let scalar = scalar_start + index;
            if scalar.is_multiple_of(INDEX_STRIDE) {
                table.add(scalar / INDEX_STRIDE).write(byte_start + offset);
            }
        }
    }
}

/// Why a foreign C string could not be copied into managed string storage.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StringFromCStrError {
    /// A null C pointer does not spell an input string.
    NullInput,
    /// The bytes preceding the C terminator are not valid UTF-8.
    InvalidUtf8,
}

/// Why a managed string could not be copied to a C string.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StringToCStrError {
    /// A C string cannot represent an embedded NUL byte.
    InteriorNul,
}

#[inline]
unsafe fn header(value: *const HewString) -> *const HewStringHeader {
    value.cast()
}

/// Retained UTF-8 payload capacity, excluding headers and scalar index caches.
///
/// # Safety
/// A non-null handle must remain live throughout this read.
#[must_use]
pub unsafe fn string_payload_capacity(value: *const HewString) -> usize {
    if value.is_null() {
        return 0;
    }
    // SAFETY: the caller retains the immutable allocation header.
    unsafe { (*header(value)).capacity }
}

#[inline]
unsafe fn data(value: *const HewString) -> *const u8 {
    // SAFETY: callers establish that `value` names a live managed allocation.
    unsafe {
        value
            .cast::<u8>()
            .add(core::mem::size_of::<HewStringHeader>())
    }
}

/// Allocate one managed string from bytes already known to be valid UTF-8.
///
/// The empty string has the canonical null representation. Allocation failure
/// aborts, matching the compiler-private runtime's infallible value producers.
///
/// # Safety
///
/// When `len > 0`, `source` must be readable for `len` bytes and those bytes
/// must be valid UTF-8.
#[inline]
#[must_use]
pub unsafe fn string_alloc_utf8_unchecked(source: *const u8, len: usize) -> *mut HewString {
    if len == 0 {
        return core::ptr::null_mut();
    }
    // SAFETY: the caller supplies readable UTF-8 bytes of nonzero length.
    unsafe { string_alloc_nonnull(source, len) }
}

/// Whether `value` contains only ASCII bytes (including empty/null), in O(1).
///
/// # Safety
///
/// `value` must be null or a live managed string handle.
#[inline]
#[must_use]
pub unsafe fn string_is_ascii(value: *const HewString) -> bool {
    if value.is_null() {
        return true;
    }
    // SAFETY: a live non-null handle has an initialized header.
    let hdr = unsafe { &*header(value) };
    hdr.byte_len == hdr.scalar_len
}

// Allocate one exact-capacity ASCII string (no scalar index table).
#[inline]
unsafe fn string_alloc_ascii_slice(bytes: &[u8]) -> *mut HewString {
    let len = bytes.len();
    let allocation = alloc_string_block(allocation_layout(len, false));
    // SAFETY: the allocation is aligned and writable for the header and payload.
    unsafe {
        allocation.write(HewStringHeader {
            byte_len: len,
            capacity: len,
            scalar_len: len,
            rc: AtomicU32::new(1),
        });
        core::ptr::copy_nonoverlapping(bytes.as_ptr(), data(allocation.cast()).cast_mut(), len);
    }
    allocation.cast()
}

// Allocate one exact-capacity non-ASCII string with its scalar index table.
unsafe fn string_alloc_indexed_slice(bytes: &[u8], scalar_len: usize) -> *mut HewString {
    let len = bytes.len();
    debug_assert!(scalar_len != len);
    let allocation = alloc_string_block(allocation_layout(len, true));
    // SAFETY: the allocation is aligned and writable for the header, payload,
    // and scalar index table, which is initialized before publication.
    unsafe {
        allocation.write(HewStringHeader {
            byte_len: len,
            capacity: len,
            scalar_len,
            rc: AtomicU32::new(1),
        });
        core::ptr::copy_nonoverlapping(bytes.as_ptr(), data(allocation.cast()).cast_mut(), len);
        write_index(allocation.cast(), 0, 0);
    }
    allocation.cast()
}

// Allocate one exact-capacity string from one valid UTF-8 slice and its known scalar count.
#[inline]
unsafe fn string_alloc_slice(bytes: &[u8], scalar_len: usize) -> *mut HewString {
    if scalar_len == bytes.len() {
        // SAFETY: `scalar_len == bytes.len()` implies pure ASCII.
        unsafe { string_alloc_ascii_slice(bytes) }
    } else {
        // SAFETY: `bytes` is valid non-ASCII UTF-8 with its exact scalar count.
        unsafe { string_alloc_indexed_slice(bytes, scalar_len) }
    }
}

/// Allocate one managed string from bytes already known to be pure ASCII.
///
/// Empty text returns the canonical null handle; single ASCII bytes return
/// their static immortal handle.
///
/// # Safety
///
/// Every byte in `bytes` must be ASCII (`< 0x80`).
#[inline]
#[must_use]
pub unsafe fn string_from_ascii_unchecked(bytes: &[u8]) -> *mut HewString {
    debug_assert!(bytes.is_ascii());
    match bytes {
        [] => core::ptr::null_mut(),
        [byte] => IMMORTAL_ASCII[*byte as usize].as_ptr(),
        _ => {
            // SAFETY: caller guarantees `bytes` is pure ASCII.
            unsafe { string_alloc_ascii_slice(bytes) }
        }
    }
}

// Fast scalar count: pure-ASCII strings have scalar_len == byte_len; for
// non-ASCII UTF-8, every non-continuation byte (`(b as i8) >= -64`) starts one
// scalar, which auto-vectorizes without decoding codepoints.
#[inline]
fn count_utf8_scalars(bytes: &[u8]) -> usize {
    if bytes.is_ascii() {
        bytes.len()
    } else {
        count_utf8_scalars_nonascii(bytes)
    }
}

#[inline]
#[expect(
    clippy::cast_possible_wrap,
    reason = "UTF-8 continuation bytes are 0x80..=0xBF, i.e. i8 < -64"
)]
fn count_utf8_scalars_nonascii(bytes: &[u8]) -> usize {
    bytes.iter().filter(|&&b| (b as i8) >= -64).count()
}

// Shared allocator for the private null-empty and public non-null-empty views.
#[inline]
unsafe fn string_alloc_nonnull(source: *const u8, len: usize) -> *mut HewString {
    if source.is_null() || isize::try_from(len).is_err() {
        std::process::abort();
    }
    // SAFETY: the caller supplies valid UTF-8 readable for its complete length.
    let bytes = unsafe { slice::from_raw_parts(source, len) };
    if let Some(shared) = string_shared(bytes) {
        return shared;
    }
    if bytes.is_ascii() {
        // SAFETY: `bytes` is pure ASCII.
        unsafe { string_alloc_ascii_slice(bytes) }
    } else {
        let scalar_len = count_utf8_scalars_nonascii(bytes);
        // SAFETY: valid non-ASCII UTF-8 with its exact scalar count.
        unsafe { string_alloc_indexed_slice(bytes, scalar_len) }
    }
}

// Allocate one exact-capacity string holding `pieces` in order.
unsafe fn string_alloc_pieces(pieces: &[&[u8]], scalar_len: usize) -> *mut HewString {
    let len = pieces
        .iter()
        .try_fold(0usize, |total, piece| total.checked_add(piece.len()))
        .unwrap_or_else(|| std::process::abort());
    let indexed = scalar_len != len;
    let allocation = alloc_string_block(allocation_layout(len, indexed));
    // SAFETY: the allocation is aligned and writable for this header and its
    // complete payload. The private index is initialized before publication.
    unsafe {
        allocation.write(HewStringHeader {
            byte_len: len,
            capacity: len,
            scalar_len,
            rc: AtomicU32::new(1),
        });
        let mut cursor = data(allocation.cast()).cast_mut();
        for piece in pieces {
            core::ptr::copy_nonoverlapping(piece.as_ptr(), cursor, piece.len());
            cursor = cursor.add(piece.len());
        }
        if indexed {
            write_index(allocation.cast(), 0, 0);
        }
    }
    allocation.cast()
}

/// Concatenate `left` and `right` into one managed string.
///
/// Two empty inputs produce the canonical null empty handle. When exactly one
/// operand is empty and the other is immortal or exact-capacity, it is
/// retained in O(1) without copying; otherwise the result is copied into one
/// exact-capacity allocation so spare append slack never leaks across actor
/// heap budgets.
///
/// # Safety
/// Both handles are null or live managed strings.
#[must_use]
pub unsafe fn string_concat(left: *const HewString, right: *const HewString) -> *mut HewString {
    // SAFETY: the caller retains both live handles through this call.
    let (left_bytes, right_bytes) = unsafe { (string_as_bytes(left), string_as_bytes(right)) };
    if left_bytes.is_empty() {
        if right_bytes.is_empty() {
            return core::ptr::null_mut();
        }
        // SAFETY: `right` is non-empty, hence a live non-null managed handle.
        if unsafe { string_is_immortal_or_exact(right) } {
            // SAFETY: `right` is a live managed handle with immortal or exact storage.
            return unsafe { string_retain(right) };
        }
        // SAFETY: `right` holds valid UTF-8 with its recorded scalar count.
        return unsafe { string_alloc_slice(right_bytes, string_scalar_len(right)) };
    }
    if right_bytes.is_empty() {
        // SAFETY: `left` is non-empty, hence a live non-null managed handle.
        if unsafe { string_is_immortal_or_exact(left) } {
            // SAFETY: `left` is a live managed handle with immortal or exact storage.
            return unsafe { string_retain(left) };
        }
        // SAFETY: `left` holds valid UTF-8 with its recorded scalar count.
        return unsafe { string_alloc_slice(left_bytes, string_scalar_len(left)) };
    }
    // SAFETY: both handles remain live for reading their recorded scalar counts.
    let scalars = unsafe { string_scalar_len(left).checked_add(string_scalar_len(right)) }
        .unwrap_or_else(|| std::process::abort());
    // SAFETY: both pieces are valid UTF-8 with their exact combined scalar count.
    unsafe { string_alloc_pieces(&[left_bytes, right_bytes], scalars) }
}

/// Join `parts` with `sep` between consecutive elements in a single
/// exact-capacity allocation.
///
/// Empty input or an all-empty join produces the canonical null empty handle.
/// A single non-empty element that is immortal or exact-capacity is retained
/// in O(1) without copying; excess append capacity is compacted to exact size.
///
/// # Safety
/// Every handle in `parts` and `sep` must be null or a live managed string.
#[must_use]
pub unsafe fn string_join(parts: &[*const HewString], sep: *const HewString) -> *mut HewString {
    match parts {
        [] => return core::ptr::null_mut(),
        [only] => {
            // SAFETY: `*only` is null or a live managed handle per contract.
            let bytes = unsafe { string_as_bytes(*only) };
            if bytes.is_empty() {
                return core::ptr::null_mut();
            }
            // SAFETY: `*only` is non-empty, hence a live non-null managed handle.
            if unsafe { string_is_immortal_or_exact(*only) } {
                // SAFETY: `*only` is a live managed handle with immortal or exact storage.
                return unsafe { string_retain(*only) };
            }
            // SAFETY: `*only` holds valid UTF-8 with its recorded scalar count.
            return unsafe { string_alloc_slice(bytes, string_scalar_len(*only)) };
        }
        _ => {}
    }

    // SAFETY: `sep` is null or a live managed handle per contract.
    let (sep_bytes, sep_scalars) = unsafe { (string_as_bytes(sep), string_scalar_len(sep)) };
    let sep_count = parts.len() - 1;
    let mut total_bytes = sep_bytes
        .len()
        .checked_mul(sep_count)
        .unwrap_or_else(|| std::process::abort());
    let mut total_scalars = sep_scalars
        .checked_mul(sep_count)
        .unwrap_or_else(|| std::process::abort());

    for &part in parts {
        // SAFETY: every element in `parts` is null or a live managed handle.
        let (bytes, scalars) = unsafe { (string_as_bytes(part), string_scalar_len(part)) };
        total_bytes = total_bytes
            .checked_add(bytes.len())
            .unwrap_or_else(|| std::process::abort());
        total_scalars = total_scalars
            .checked_add(scalars)
            .unwrap_or_else(|| std::process::abort());
    }

    if total_bytes == 0 {
        return core::ptr::null_mut();
    }
    if total_bytes == 1 {
        // One of the inputs is that byte, and the others are empty.
        let inputs = parts.iter().copied().chain([sep]);
        for input in inputs {
            // SAFETY: every input is null or a live managed handle.
            let bytes = unsafe { string_as_bytes(input) };
            if let Some(shared) = string_shared(bytes) {
                return shared;
            }
        }
    }

    let indexed = total_scalars != total_bytes;
    let allocation = alloc_string_block(allocation_layout(total_bytes, indexed));

    // SAFETY: the allocation holds the header, `total_bytes` UTF-8 payload
    // bytes, and any required scalar index table, all disjoint from inputs.
    unsafe {
        allocation.write(HewStringHeader {
            byte_len: total_bytes,
            capacity: total_bytes,
            scalar_len: total_scalars,
            rc: AtomicU32::new(1),
        });
        let mut cursor = data(allocation.cast()).cast_mut();
        for (i, &part) in parts.iter().enumerate() {
            if i != 0 && !sep_bytes.is_empty() {
                core::ptr::copy_nonoverlapping(sep_bytes.as_ptr(), cursor, sep_bytes.len());
                cursor = cursor.add(sep_bytes.len());
            }
            let bytes = string_as_bytes(part);
            if !bytes.is_empty() {
                core::ptr::copy_nonoverlapping(bytes.as_ptr(), cursor, bytes.len());
                cursor = cursor.add(bytes.len());
            }
        }
        if indexed {
            write_index(allocation.cast(), 0, 0);
        }
    }
    allocation.cast()
}

/// Copy UTF-8 into a non-null managed string, including the empty string.
/// Uses the canonical allocator and the usual [`string_release`] pairing.
#[must_use]
pub fn string_from_str_nonnull(value: &str) -> *mut HewString {
    // SAFETY: str supplies non-null storage and valid UTF-8 even when empty.
    unsafe { string_alloc_nonnull(value.as_ptr(), value.len()) }
}

/// Normalize a transferred managed string owner for the public host boundary.
/// Non-null allocations are transferred unchanged; null becomes an allocated empty.
///
/// # Safety
/// `value` is null or one live owned managed string, consumed by this operation.
#[must_use]
pub unsafe fn string_into_nonnull(value: *mut HewString) -> *mut HewString {
    if value.is_null() {
        string_from_str_nonnull("")
    } else {
        value
    }
}

/// Allocate one managed string by copying a Rust string slice.
#[must_use]
pub fn string_from_str(value: &str) -> *mut HewString {
    // SAFETY: a Rust `str` is valid UTF-8 and readable for its byte length.
    unsafe { string_alloc_utf8_unchecked(value.as_ptr(), value.len()) }
}

/// Copy UTF-8 into a managed string without aborting on allocation failure.
/// `Some(null)` is the canonical empty string; `None` means unavailable.
#[must_use]
pub fn string_try_from_str(value: &str) -> Option<*mut HewString> {
    if value.is_empty() {
        return Some(core::ptr::null_mut());
    }
    let len = value.len();
    if let Some(shared) = string_shared(value.as_bytes()) {
        return Some(shared);
    }
    let scalar_len = count_utf8_scalars(value.as_bytes());
    let indexed = scalar_len != len;
    let layout = try_allocation_layout(len, indexed)?;
    let allocation = try_alloc_string_block(layout);
    if allocation.is_null() {
        return None;
    }
    // SAFETY: the checked allocation contains the header, text and optional
    // index; `value` supplies valid UTF-8 for the complete copy.
    unsafe {
        allocation.write(HewStringHeader {
            byte_len: len,
            capacity: len,
            scalar_len,
            rc: AtomicU32::new(1),
        });
        core::ptr::copy_nonoverlapping(value.as_ptr(), data(allocation.cast()).cast_mut(), len);
        if indexed {
            write_index(allocation.cast(), 0, 0);
        }
    }
    Some(allocation.cast())
}

/// The byte length of `value` repeated `count` times, or `None` when that
/// length does not fit in memory.
///
/// # Safety
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_repeat_len(value: *const HewString, count: usize) -> Option<usize> {
    // SAFETY: the caller retains the live handle.
    let len = unsafe { string_as_bytes(value) }.len().checked_mul(count)?;
    isize::try_from(len).ok().map(|_| len)
}

/// Repeat `value` `count` times into one exact-capacity string, writing the
/// result directly. `None` means the result does not fit in memory; nothing
/// aborts on a size the caller chose.
///
/// # Safety
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_try_repeat(value: *const HewString, count: usize) -> Option<*mut HewString> {
    // SAFETY: the caller retains the live handle.
    let (bytes, len) = unsafe { (string_as_bytes(value), string_repeat_len(value, count)?) };
    if len == 0 {
        return Some(core::ptr::null_mut());
    }
    if len == bytes.len() {
        if let Some(shared) = string_shared(bytes) {
            return Some(shared);
        }
    }
    // SAFETY: the caller retains the live handle.
    let scalar_len = unsafe { string_scalar_len(value) }.checked_mul(count)?;
    let indexed = scalar_len != len;
    let allocation = try_alloc_string_block(try_allocation_layout(len, indexed)?);
    if allocation.is_null() {
        return None;
    }
    // SAFETY: the allocation holds the header, `len` bytes and the optional
    // index, and `len` covers at least one piece; each copy extends the
    // written prefix into the disjoint bytes after it.
    unsafe {
        allocation.write(HewStringHeader {
            byte_len: len,
            capacity: len,
            scalar_len,
            rc: AtomicU32::new(1),
        });
        let start = data(allocation.cast()).cast_mut();
        core::ptr::copy_nonoverlapping(bytes.as_ptr(), start, bytes.len());
        let mut filled = bytes.len();
        while filled < len {
            let step = filled.min(len - filled);
            core::ptr::copy_nonoverlapping(start, start.add(filled), step);
            filled += step;
        }
        if indexed {
            write_index(allocation.cast(), 0, 0);
        }
    }
    Some(allocation.cast())
}

/// The byte length of `value` padded with `pad` to `width` scalars, or
/// `None` when that length does not fit in memory. A value already `width`
/// scalars wide keeps its own length.
///
/// # Safety
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_pad_len(value: *const HewString, width: usize, pad: char) -> Option<usize> {
    // SAFETY: the caller retains the live handle.
    let (bytes, scalars) = unsafe { (string_as_bytes(value), string_scalar_len(value)) };
    let len = width
        .saturating_sub(scalars)
        .checked_mul(pad.len_utf8())?
        .checked_add(bytes.len())?;
    isize::try_from(len).ok().map(|_| len)
}

/// Pad `value` with `pad` to `width` scalars on the left or the right into
/// one exact-capacity string, writing the result directly. The caller handles
/// a value already that wide. `None` means the result does not fit in memory.
///
/// # Safety
/// `value` must be null or a live managed string handle narrower than `width`.
#[must_use]
pub unsafe fn string_try_pad(
    value: *const HewString,
    width: usize,
    pad: char,
    left: bool,
) -> Option<*mut HewString> {
    // SAFETY: the caller retains the live handle.
    let (bytes, scalars, len) = unsafe {
        (
            string_as_bytes(value),
            string_scalar_len(value),
            string_pad_len(value, width, pad)?,
        )
    };
    let mut unit = [0u8; 4];
    let unit = pad.encode_utf8(&mut unit).as_bytes();
    let padding = len - bytes.len();
    if bytes.is_empty() && width == 1 {
        if let Some(shared) = string_shared(unit) {
            return Some(shared);
        }
    }
    let indexed = width != len;
    let allocation = try_alloc_string_block(try_allocation_layout(len, indexed)?);
    if allocation.is_null() {
        return None;
    }
    debug_assert!(scalars < width);
    // SAFETY: the allocation holds the header, `len` bytes and the optional
    // index; the padding and the value fill disjoint ranges of those bytes,
    // and each padding copy extends the written prefix into the bytes after it.
    unsafe {
        allocation.write(HewStringHeader {
            byte_len: len,
            capacity: len,
            scalar_len: width,
            rc: AtomicU32::new(1),
        });
        let start = data(allocation.cast()).cast_mut();
        let (fill, text) = if left {
            (start, start.add(padding))
        } else {
            (start.add(bytes.len()), start)
        };
        core::ptr::copy_nonoverlapping(bytes.as_ptr(), text, bytes.len());
        core::ptr::copy_nonoverlapping(unit.as_ptr(), fill, unit.len());
        let mut filled = unit.len();
        while filled < padding {
            let step = filled.min(padding - filled);
            core::ptr::copy_nonoverlapping(fill, fill.add(filled), step);
            filled += step;
        }
        if indexed {
            write_index(allocation.cast(), 0, 0);
        }
    }
    Some(allocation.cast())
}

/// Validate and copy an arbitrary byte slice into one managed string.
///
/// # Errors
///
/// Returns the UTF-8 validation error without allocating a managed value.
pub fn string_from_utf8(value: &[u8]) -> Result<*mut HewString, Utf8Error> {
    if value.is_ascii() {
        // SAFETY: every ASCII byte slice is valid UTF-8 with one scalar per byte.
        return Ok(unsafe { string_from_ascii_unchecked(value) });
    }
    let text = str::from_utf8(value)?;
    let scalar_len = count_utf8_scalars_nonascii(text.as_bytes());
    // SAFETY: `text` is valid non-ASCII UTF-8 with its exact scalar count.
    Ok(unsafe { string_alloc_indexed_slice(text.as_bytes(), scalar_len) })
}

/// Validate and copy one explicitly foreign, NUL-terminated C string.
///
/// The returned handle is always managed; the foreign pointer is never stored
/// or reinterpreted as a Hew string.
///
/// # Errors
///
/// Returns [`StringFromCStrError::NullInput`] for null or
/// [`StringFromCStrError::InvalidUtf8`] when the foreign bytes are not UTF-8.
///
/// # Safety
///
/// `value` must be null or point to a readable NUL-terminated C string.
pub unsafe fn string_from_cstr_copy(
    value: *const c_char,
) -> Result<*mut HewString, StringFromCStrError> {
    if value.is_null() {
        return Err(StringFromCStrError::NullInput);
    }
    // SAFETY: the caller supplies a readable NUL-terminated C string.
    let value = unsafe { CStr::from_ptr(value) }
        .to_str()
        .map_err(|_| StringFromCStrError::InvalidUtf8)?;
    Ok(string_from_str(value))
}

/// Copy a managed value into an owned foreign `CString`.
///
/// Rust owns this adapter's allocation; drop the `CString` normally. Use
/// [`cstring_from_string_copy`] and [`cstring_copy_release`] for raw C ownership.
///
/// # Errors
///
/// Returns [`StringToCStrError::InteriorNul`] instead of truncating input.
///
/// # Safety
///
/// `value` must be null (empty) or a live managed string handle.
pub unsafe fn string_to_cstring(
    value: *const HewString,
) -> Result<std::ffi::CString, StringToCStrError> {
    // SAFETY: the caller holds a live managed owner during the copy.
    std::ffi::CString::new(unsafe { string_as_bytes(value) })
        .map_err(|_| StringToCStrError::InteriorNul)
}

/// Copy a managed string into a freshly allocated NUL-terminated C string.
///
/// The allocation belongs exclusively to [`cstring_copy_release`]. It is not
/// a managed Hew string and must never be passed to [`string_release`].
///
/// # Errors
///
/// Returns [`StringToCStrError::InteriorNul`] when the managed value cannot be
/// represented by a NUL-terminated C string without truncation.
///
/// # Safety
///
/// `value` must be null (the canonical empty string) or a live managed handle.
pub unsafe fn cstring_from_string_copy(
    value: *const HewString,
) -> Result<*mut c_char, StringToCStrError> {
    // SAFETY: the caller provides a live managed handle.
    let bytes = unsafe { string_as_bytes(value) };
    if bytes.contains(&0) {
        return Err(StringToCStrError::InteriorNul);
    }
    let Some(size) = bytes.len().checked_add(1) else {
        std::process::abort();
    };
    // SAFETY: `size` is positive and was checked for arithmetic overflow.
    let out = crate::mem::buf_try_alloc(size).cast::<c_char>();
    if out.is_null() {
        std::process::abort();
    }
    // SAFETY: `out` owns `size` writable bytes and the source is disjoint.
    unsafe {
        core::ptr::copy_nonoverlapping(bytes.as_ptr(), out.cast::<u8>(), bytes.len());
        out.add(bytes.len()).write(0);
    }
    Ok(out)
}

/// Release a C-string copy returned by [`cstring_from_string_copy`].
///
/// # Safety
///
/// `value` must be null or an outstanding result from
/// [`cstring_from_string_copy`].
pub unsafe fn cstring_copy_release(value: *mut c_char) {
    // SAFETY: this is the documented allocator pair for the copied C string.
    unsafe { crate::mem::buf_free(value.cast()) };
}

/// Borrow the complete UTF-8 byte contents of a managed string.
///
/// Null is the canonical empty value and returns an empty slice.
///
/// # Safety
///
/// `value` must be null or a live managed string handle, and the returned
/// borrow must not outlive an owning reference to that handle.
#[must_use]
#[inline]
pub unsafe fn string_as_bytes<'a>(value: *const HewString) -> &'a [u8] {
    if value.is_null() {
        return &[];
    }
    // SAFETY: the handle contract gives a live initialized header.
    let len = unsafe { (*header(value)).byte_len };
    // SAFETY: the allocation carries exactly `len` initialized payload bytes.
    unsafe { slice::from_raw_parts(data(value), len) }
}

/// Borrow the complete text contents of a managed string.
///
/// # Safety
///
/// The requirements of [`string_as_bytes`] apply. Every managed allocation is
/// constructed from valid UTF-8, so no validation is repeated here.
#[must_use]
#[inline]
pub unsafe fn string_as_str<'a>(value: *const HewString) -> &'a str {
    // SAFETY: managed-string construction establishes the UTF-8 invariant.
    unsafe { str::from_utf8_unchecked(string_as_bytes(value)) }
}

/// Number of Unicode scalar values, in constant time.
///
/// # Safety
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_scalar_len(value: *const HewString) -> usize {
    if value.is_null() {
        return 0;
    }
    // SAFETY: the caller holds a live initialized allocation.
    unsafe { (*header(value)).scalar_len }
}

/// Byte offset of a scalar boundary, including the end boundary.
/// At most half an index group is scanned, independent of string length.
///
/// # Safety
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_scalar_byte_offset(value: *const HewString, index: usize) -> Option<usize> {
    // SAFETY: the caller holds the managed owner throughout this read.
    let scalar_len = unsafe { string_scalar_len(value) };
    if index > scalar_len {
        return None;
    }
    if value.is_null() {
        return Some(0);
    }
    // SAFETY: a non-null managed handle has an initialized header.
    let byte_len = unsafe { (*header(value)).byte_len };
    if index == scalar_len {
        return Some(byte_len);
    }
    if byte_len == scalar_len {
        return Some(index);
    }
    // SAFETY: this is a live indexed string and index names a scalar.
    unsafe { indexed_scalar_offset(value, index, scalar_len, string_as_str(value)) }
}

/// Resolve a scalar strictly inside a non-ASCII string.
///
/// # Safety
/// `text` and `scalar_len` must describe this live allocation, and
/// `index` must be less than `scalar_len`.
unsafe fn indexed_scalar_offset(
    value: *const HewString,
    index: usize,
    scalar_len: usize,
    text: &str,
) -> Option<usize> {
    let group = index / INDEX_STRIDE;
    let within = index % INDEX_STRIDE;
    // SAFETY: each group has one initialized entry in this live string.
    let table =
        unsafe { slice::from_raw_parts(index_table(value), scalar_len.div_ceil(INDEX_STRIDE)) };
    let start = table[group];
    let end = table.get(group + 1).copied().unwrap_or(text.len());
    let scalars = (scalar_len - group * INDEX_STRIDE).min(INDEX_STRIDE);
    // A UTF-8 group with one byte per scalar contains only ASCII.
    if end - start == scalars {
        return Some(start + within);
    }
    let mut chars = text[start..end].char_indices();
    let remaining = scalars - within - 1;
    let (tail, _) = if within <= remaining {
        chars.nth(within)?
    } else {
        chars.nth_back(remaining)?
    };
    Some(start + tail)
}

/// Read one Unicode scalar in constant time, or report an absent index.
///
/// # Safety
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_scalar_at(value: *const HewString, index: usize) -> Option<char> {
    // SAFETY: the caller holds this owner throughout both reads.
    let scalar_len = unsafe { string_scalar_len(value) };
    if index >= scalar_len {
        return None;
    }
    // SAFETY: a nonempty string owns valid UTF-8.
    let text = unsafe { string_as_str(value) };
    if text.len() == scalar_len {
        return Some(char::from(text.as_bytes()[index]));
    }
    // SAFETY: index names a scalar in this live indexed string.
    let offset = unsafe { indexed_scalar_offset(value, index, scalar_len, text) }?;
    text[offset..].chars().next()
}

/// Scalar offset of a byte boundary found by a UTF-8 substring search.
/// The index selects a group by binary search, then scans at most one group.
///
/// # Safety
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_byte_scalar_offset(value: *const HewString, offset: usize) -> Option<usize> {
    // SAFETY: the caller holds the managed owner throughout this read.
    let text = unsafe { string_as_str(value) };
    if !text.is_char_boundary(offset) {
        return None;
    }
    // SAFETY: the same managed owner remains live.
    let scalar_len = unsafe { string_scalar_len(value) };
    if offset == text.len() {
        return Some(scalar_len);
    }
    if scalar_len == text.len() {
        return Some(offset);
    }
    // SAFETY: non-ASCII strings initialize exactly this many index entries.
    let table =
        unsafe { slice::from_raw_parts(index_table(value), scalar_len.div_ceil(INDEX_STRIDE)) };
    let group = table.partition_point(|start| *start <= offset) - 1;
    Some(group * INDEX_STRIDE + text[table[group]..offset].chars().count())
}

/// Append a borrowed string to an owned receiver, copying shared storage.
/// Unique storage grows geometrically; only newly appended scalars are indexed.
///
/// # Safety
/// `value` transfers one live owner (or null); `suffix` is borrowed and must
/// remain live through this call. It may name the receiver's allocation.
#[must_use]
pub unsafe fn string_append(value: *mut HewString, suffix: *const HewString) -> *mut HewString {
    // SAFETY: both handles remain live until the receiver is consumed below.
    unsafe {
        if value.cast_const() == suffix && !value.is_null() {
            // A self-append can reallocate its source. Copy the appended bytes
            // before consuming that source; their size is the appended size.
            let bytes = string_as_bytes(suffix).to_vec();
            return append_utf8(value, &bytes, string_scalar_len(suffix));
        }
        append_utf8(value, string_as_bytes(suffix), string_scalar_len(suffix))
    }
}

/// Append UTF-8 text to an owned receiver, growing unique storage in place.
///
/// # Safety
/// `value` transfers one live owner or is null; `text` does not alias it.
#[must_use]
pub unsafe fn string_append_str(value: *mut HewString, text: &str) -> *mut HewString {
    // SAFETY: `text` is valid UTF-8 with its own scalar count.
    unsafe { append_utf8(value, text.as_bytes(), count_utf8_scalars(text.as_bytes())) }
}

/// Append one pre-encoded UTF-8 scalar (`bytes.len()` in `1..=4`) in place
/// when `value` is a uniquely owned buffer with spare capacity and the scalar
/// does not require adding an index table to an unindexed ASCII string.
///
/// Returns `true` if written in place, or `false` if the caller must grow or
/// detach storage.
///
/// # Safety
/// `value` must be null or a live managed string owner; `bytes` must encode
/// one valid Unicode scalar (`1..=4` bytes).
#[inline]
#[must_use]
pub unsafe fn string_try_push_bytes_in_place(value: *mut HewString, bytes: &[u8]) -> bool {
    if value.is_null() {
        return false;
    }
    // SAFETY: `value` is a live managed allocation owned by the caller.
    unsafe {
        if (*header(value)).rc.load(Ordering::Acquire) != 1 {
            return false;
        }
        // Only a sole owner may hold the header exclusively.
        let hdr = &mut *value.cast::<HewStringHeader>();
        let old_len = hdr.byte_len;
        let old_scalars = hdr.scalar_len;
        let old_capacity = hdr.capacity;
        let old_indexed = old_scalars != old_len;
        let added = bytes.len();
        // Adding a non-ASCII scalar to an unindexed ASCII string requires
        // reallocating to append the scalar index table.
        if (added > 1 && !old_indexed) || old_capacity - old_len < added {
            return false;
        }
        if added == 1 {
            data(value).cast_mut().add(old_len).write(bytes[0]);
        } else {
            core::ptr::copy_nonoverlapping(
                bytes.as_ptr(),
                data(value).cast_mut().add(old_len),
                added,
            );
        }
        if old_indexed && old_scalars.is_multiple_of(INDEX_STRIDE) {
            index_table(value)
                .cast_mut()
                .add(old_scalars / INDEX_STRIDE)
                .write(old_len);
        }
        hdr.byte_len = old_len + added;
        hdr.scalar_len = old_scalars + 1;
        true
    }
}

/// Append one pre-encoded UTF-8 scalar (`bytes.len()` in `1..=4`) to an owned
/// receiver, growing or detaching shared storage.
///
/// # Safety
/// `value` transfers one live owner or is null; `bytes` must be one valid
/// UTF-8 scalar (`1..=4` bytes).
#[must_use]
pub unsafe fn string_push_bytes(value: *mut HewString, bytes: &[u8]) -> *mut HewString {
    debug_assert!(!bytes.is_empty() && bytes.len() <= 4);
    // SAFETY: `bytes` encodes one valid Unicode scalar.
    unsafe { append_utf8(value, bytes, 1) }
}

/// Append one scalar to an owned receiver, copying shared storage.
///
/// # Safety
/// `value` transfers one live owner or is null.
#[must_use]
pub unsafe fn string_push(value: *mut HewString, scalar: char) -> *mut HewString {
    let mut bytes = [0u8; 4];
    // SAFETY: char encoding is valid UTF-8 and contains exactly one scalar.
    unsafe { string_push_bytes(value, scalar.encode_utf8(&mut bytes).as_bytes()) }
}

/// Exact payload capacity and COW uniqueness before appending UTF-8 bytes.
/// The allocation path consumes this same growth policy.
/// # Safety
/// `value` is a live borrowed string or null, with no concurrent mutation.
#[must_use]
pub unsafe fn string_append_plan(value: *const HewString, added: usize) -> Option<(usize, bool)> {
    if value.is_null() {
        return Some((added, true));
    }
    // SAFETY: the caller pins this immutable header until mutation commits.
    let old = unsafe { &*header(value) };
    let length = old.byte_len.checked_add(added)?;
    Some((
        append_capacity(old.capacity, length, added),
        old.rc.load(Ordering::Acquire) == 1,
    ))
}

/// Capacity for a payload of `length` bytes after appending `added` of them.
///
/// A push of one character is usually one step of a loop that builds text, so
/// it leaves more room. A short formatted string rarely grows again, and 8
/// bytes keep it in a smaller allocator size class than 16 would.
fn append_capacity(old: usize, length: usize, added: usize) -> usize {
    if length > old {
        let least = if added == 1 { 16 } else { 8 };
        length.max(old.saturating_mul(2)).max(least)
    } else {
        old
    }
}

unsafe fn append_utf8(
    mut value: *mut HewString,
    suffix: &[u8],
    added_scalars: usize,
) -> *mut HewString {
    if suffix.is_empty() {
        return value;
    }
    if value.is_null() {
        // SAFETY: callers supply valid UTF-8 and the empty receiver has no owner.
        return unsafe { string_alloc_nonnull(suffix.as_ptr(), suffix.len()) };
    }
    // SAFETY: the transferred receiver is a live allocation throughout the
    // capacity change. A shared receiver is only read, then released once.
    unsafe {
        let old = &*header(value);
        let old_len = old.byte_len;
        let old_scalars = old.scalar_len;
        let old_capacity = old.capacity;
        let old_indexed = old_scalars != old_len;
        let new_len = old_len
            .checked_add(suffix.len())
            .unwrap_or_else(|| std::process::abort());
        let new_scalars = old_scalars
            .checked_add(added_scalars)
            .unwrap_or_else(|| std::process::abort());
        let indexed = new_scalars != new_len;
        let capacity = append_capacity(old_capacity, new_len, suffix.len());
        let new_layout = allocation_layout(capacity, indexed);
        if old.rc.load(Ordering::Acquire) != 1 {
            let allocation = alloc_string_block(new_layout);
            allocation.write(HewStringHeader {
                byte_len: new_len,
                capacity,
                scalar_len: new_scalars,
                rc: AtomicU32::new(1),
            });
            let new_value = allocation.cast::<HewString>();
            core::ptr::copy_nonoverlapping(data(value), data(new_value).cast_mut(), old_len);
            core::ptr::copy_nonoverlapping(
                suffix.as_ptr(),
                data(new_value).cast_mut().add(old_len),
                suffix.len(),
            );
            if indexed {
                write_index(new_value, 0, 0);
            }
            string_release(value);
            return new_value;
        }
        if capacity != old_capacity || indexed != old_indexed {
            let old_layout = allocation_layout(old_capacity, old_indexed);
            let grown = realloc(value.cast::<u8>(), old_layout, new_layout.size()); // ALLOCATOR-PAIRING: GlobalAlloc
            if grown.is_null() {
                std::process::abort();
            }
            value = grown.cast();
            if old_indexed {
                // The index moves when the UTF-8 capacity grows. Copy permits
                // overlap and runs before appended bytes overwrite its old area.
                core::ptr::copy(
                    value.cast::<u8>().add(index_offset(old_capacity)),
                    value.cast::<u8>().add(index_offset(capacity)),
                    old_scalars.div_ceil(INDEX_STRIDE) * core::mem::size_of::<usize>(),
                );
            }
        }
        let current = &mut *value.cast::<HewStringHeader>();
        current.byte_len = new_len;
        current.capacity = capacity;
        current.scalar_len = new_scalars;
        core::ptr::copy_nonoverlapping(
            suffix.as_ptr(),
            data(value).cast_mut().add(old_len),
            suffix.len(),
        );
        if indexed {
            if old_indexed {
                if added_scalars == 1 {
                    if old_scalars.is_multiple_of(INDEX_STRIDE) {
                        index_table(value)
                            .cast_mut()
                            .add(old_scalars / INDEX_STRIDE)
                            .write(old_len);
                    }
                } else {
                    write_index(value, old_len, old_scalars);
                }
            } else if added_scalars == 1 {
                // Every prior scalar in `0..old_scalars` is single-byte ASCII,
                // so each stride boundary sits at `group * INDEX_STRIDE`.
                let table = index_table(value).cast_mut();
                let groups = new_scalars.div_ceil(INDEX_STRIDE);
                for group in 0..groups {
                    table.add(group).write(group * INDEX_STRIDE);
                }
            } else {
                write_index(value, 0, 0);
            }
        }
    }
    value
}

/// Retain one additional owner of a managed string and return the same handle.
///
/// Null is the canonical empty value and remains null.
///
/// # Safety
///
/// `value` must be null or a live managed string handle.
#[must_use]
pub unsafe fn string_retain(value: *const HewString) -> *mut HewString {
    if value.is_null() {
        return core::ptr::null_mut();
    }
    // SAFETY: the caller supplies a live managed allocation.
    let rc = unsafe { &(*header(value)).rc };
    if rc.load(Ordering::Relaxed) == STRING_IMMORTAL_REFCOUNT {
        return value.cast_mut();
    }
    let old = rc.fetch_add(1, Ordering::Relaxed);
    if old > MAX_REFCOUNT {
        std::process::abort();
    }
    value.cast_mut()
}

#[cold]
#[inline(never)]
unsafe fn release_indexed(value: *mut HewString) {
    // SAFETY: caller owns the final reference to a live non-ASCII allocation.
    unsafe {
        let hdr = &*header(value);
        let layout = allocation_layout(hdr.capacity, true);
        dealloc(value.cast::<u8>(), layout); // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

/// Release one owner of a managed string.
///
/// Null is the canonical empty value and is a no-op.
///
/// # Safety
///
/// `value` must be null or a live managed string owner that has not already
/// been released or transferred.
pub unsafe fn string_release(value: *mut HewString) {
    if value.is_null() {
        return;
    }
    // SAFETY: the caller supplies a live managed allocation.
    let rc = unsafe { &(*header(value)).rc };
    if rc.load(Ordering::Relaxed) == STRING_IMMORTAL_REFCOUNT {
        return;
    }
    match rc.fetch_sub(1, Ordering::Release) {
        1 => {
            // Every other owner's use happens before the free. This is a load
            // and not a fence, which ThreadSanitizer does not model.
            rc.load(Ordering::Acquire);
            // SAFETY: this was the final owner; read immutable layout fields
            // from the header before returning the block to the global allocator.
            unsafe {
                let hdr = &*header(value);
                if hdr.scalar_len != hdr.byte_len {
                    release_indexed(value);
                    return;
                }
                // SAFETY: every ASCII allocation was validated by
                // `try_allocation_layout` at creation, so `HewStringHeader`
                // plus `hdr.capacity` matches the allocated layout exactly.
                let layout = Layout::from_size_align_unchecked(
                    core::mem::size_of::<HewStringHeader>() + hdr.capacity,
                    core::mem::align_of::<HewStringHeader>(),
                );
                dealloc(value.cast::<u8>(), layout); // ALLOCATOR-PAIRING: GlobalAlloc
            }
        }
        0 => abort_allocation(),
        _ => {}
    }
}

#[cfg(test)]
mod tests;
