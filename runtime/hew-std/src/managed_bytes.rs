//! Hew `bytes` values as Rust slices, both ways.

use hew_runtime::bytes::{hew_bytes_from_static, BytesTriple};

/// Borrow the active region of a `bytes` value passed by address.
///
/// # Safety
///
/// `data` is null or a live `BytesTriple` that outlives the returned slice.
pub(crate) unsafe fn bytes_view<'a>(data: *const BytesTriple) -> &'a [u8] {
    // SAFETY: the caller passes null or a live triple.
    let Some(triple) = (unsafe { data.as_ref() }) else {
        return &[];
    };
    if triple.len == 0 || triple.ptr.is_null() {
        return &[];
    }
    // SAFETY: BytesTriple invariant: ptr+offset..ptr+offset+len is readable.
    unsafe {
        std::slice::from_raw_parts(
            triple.ptr.add(triple.offset as usize).cast_const(),
            triple.len as usize,
        )
    }
}

/// Copy `data` into a fresh `bytes` value the caller owns.
pub(crate) fn bytes_of(data: &[u8]) -> BytesTriple {
    let len = u32::try_from(data.len()).expect("a `bytes` value holds less than 4 GiB");
    // SAFETY: the slice is readable for its whole length, which is copied.
    unsafe { hew_bytes_from_static(data.as_ptr(), len) }
}
