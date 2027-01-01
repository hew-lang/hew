//! `std.encoding.compress`: gzip, raw deflate and zlib streams.
//!
//! Input: one selector byte, a two-byte output limit, then the stream.
//! Properties: decompression never panics and never returns more than the
//! caller's limit, so a small bomb is refused rather than inflated; below the
//! limit it reads every gzip member, refuses bytes after the compressed data
//! and otherwise agrees with `flate2`; and compressing any input then
//! decompressing it gives the input back.
#![no_main]

use std::io::Read;

use flate2::bufread::{DeflateDecoder, GzDecoder, ZlibDecoder};
use hew_std::compress::{
    hew_compress_free, hew_deflate_compress, hew_deflate_decompress, hew_gzip_compress,
    hew_gzip_decompress, hew_zlib_compress, hew_zlib_decompress,
};
use libfuzzer_sys::fuzz_target;

type Compress = unsafe extern "C" fn(*const u8, usize, *mut usize) -> *mut u8;
type Decompress = unsafe extern "C" fn(*const u8, usize, *mut usize, usize) -> *mut u8;

fn collect(ptr: *mut u8, len: usize) -> Option<Vec<u8>> {
    if ptr.is_null() {
        return None;
    }
    // SAFETY: a non-null result holds `len` bytes until freed below.
    let bytes = unsafe { std::slice::from_raw_parts(ptr, len) }.to_vec();
    // SAFETY: a codec result, released once.
    unsafe { hew_compress_free(ptr) };
    Some(bytes)
}

/// What `flate2` reads from the whole of `stream`, or `None` when it is corrupt,
/// gives more than `limit` bytes or goes on after the compressed data.
fn reference(selector: u8, stream: &[u8], limit: usize) -> Option<Vec<u8>> {
    let mut out = Vec::new();
    let rest = match selector {
        0 => return gzip_members(stream, limit),
        1 => {
            let mut decoder = DeflateDecoder::new(stream);
            read_up_to(&mut decoder, limit, &mut out)?;
            decoder.into_inner()
        }
        _ => {
            let mut decoder = ZlibDecoder::new(stream);
            read_up_to(&mut decoder, limit, &mut out)?;
            decoder.into_inner()
        }
    };
    rest.is_empty().then_some(out)
}

/// A gzip file is one member after another, and may end in zero padding.
fn gzip_members(mut rest: &[u8], limit: usize) -> Option<Vec<u8>> {
    let mut out = Vec::new();
    loop {
        let mut member = GzDecoder::new(rest);
        read_up_to(&mut member, limit, &mut out)?;
        member.header()?;
        rest = member.into_inner();
        if rest.iter().all(|&byte| byte == 0) {
            return Some(out);
        }
    }
}

/// Append all of `decoder` to `out` unless that makes it longer than `limit`.
fn read_up_to(decoder: &mut impl Read, limit: usize, out: &mut Vec<u8>) -> Option<()> {
    let allowed = u64::try_from(limit - out.len()).ok()?;
    decoder.take(allowed + 1).read_to_end(out).ok()?;
    (out.len() <= limit).then_some(())
}

fuzz_target!(|data: &[u8]| {
    let [selector, hi, lo, stream @ ..] = data else {
        return;
    };
    let selector = selector % 3;
    let (compress, decompress): (Compress, Decompress) = match selector {
        0 => (hew_gzip_compress, hew_gzip_decompress),
        1 => (hew_deflate_compress, hew_deflate_decompress),
        _ => (hew_zlib_compress, hew_zlib_decompress),
    };
    let limit = usize::from(u16::from_be_bytes([*hi, *lo])) * 64;

    let mut len = 0usize;
    // SAFETY: `stream` is live and `len` writable.
    let out = collect(
        unsafe { decompress(stream.as_ptr(), stream.len(), &raw mut len, limit) },
        len,
    );
    if let Some(out) = &out {
        assert!(
            out.len() <= limit,
            "{} bytes exceed the {limit}-byte limit",
            out.len()
        );
    }
    assert_eq!(out, reference(selector, stream, limit), "decoders disagree");

    let mut packed_len = 0usize;
    // SAFETY: as above.
    let packed = collect(
        unsafe { compress(stream.as_ptr(), stream.len(), &raw mut packed_len) },
        packed_len,
    )
    .expect("compression accepts any input");
    let mut back_len = 0usize;
    // SAFETY: as above.
    let back = collect(
        unsafe {
            decompress(
                packed.as_ptr(),
                packed.len(),
                &raw mut back_len,
                stream.len(),
            )
        },
        back_len,
    );
    assert_eq!(
        back.as_deref(),
        Some(stream),
        "round trip changed the bytes"
    );
});
