//! The serialization event ABI: C entry points over `hew_codec::{Sink, Source}`
//! that compiled encode and decode walks call.
//!
//! An encode walk opens a sink with `hew_ser_new`, emits one value's events and
//! takes the document with `hew_ser_finish_bytes` or `hew_ser_finish_string`.
//! A decode walk opens a source with `hew_de_new`, which always returns a
//! handle, and pulls. The first failure is latched: every later pull returns
//! a zero value and leaves the handle failed, so the walk checks
//! `hew_de_failed` where it must stop, releases what it built, and reads the
//! error through `hew_de_error_reader`. The runtime never frees anything the walk
//! owns.
//!
//! Tables are `hew_codec::Table` globals the compiler emits; handles are
//! exclusively owned by the walk that opened them.
#![expect(
    clippy::missing_panics_doc,
    reason = "these entries panic only on a walk that breaks the event grammar or an unknown format code, both compiler defects"
)]

use core::ffi::c_void;
use hew_cabi::string::{string_as_str, string_from_str, HewString};
use hew_codec::{DecodeError, Format, Sink, Source, Table, Value};

use crate::bytes::{hew_bytes_new, BytesTriple};

fn format(code: i32) -> Format {
    match code {
        0 => Format::Cbor,
        1 => Format::Json,
        2 => Format::Yaml,
        3 => Format::Toml,
        4 => Format::Msgpack,
        _ => panic!("hew codec: unknown format {code}"),
    }
}

pub(crate) fn owned_bytes(bytes: &[u8]) -> Option<BytesTriple> {
    let len = u32::try_from(bytes.len()).ok()?;
    let ptr = if len == 0 {
        core::ptr::null_mut()
    } else {
        let ptr = hew_bytes_new(len);
        // SAFETY: the managed buffer has room for exactly `len` bytes.
        unsafe { core::ptr::copy_nonoverlapping(bytes.as_ptr(), ptr, bytes.len()) };
        ptr
    };
    Some(BytesTriple {
        ptr,
        offset: 0,
        len,
    })
}

/// # Safety
/// `bytes` is a live managed byte carrier.
pub(crate) unsafe fn bytes_of<'a>(bytes: *const BytesTriple) -> &'a [u8] {
    // SAFETY: the caller supplies a live carrier.
    let value = unsafe { &*bytes };
    if value.len == 0 || value.ptr.is_null() {
        &[]
    } else {
        // SAFETY: a live carrier's active range is readable.
        unsafe {
            core::slice::from_raw_parts(value.ptr.add(value.offset as usize), value.len as usize)
        }
    }
}

// ── Encode ──────────────────────────────────────────────────────────────────

trait Writer {
    fn refusal(&self) -> Option<&'static str>;
}

impl Writer for Sink<'_> {
    fn refusal(&self) -> Option<&'static str> {
        Sink::refusal(self)
    }
}

impl Writer for hew_codec::JsonSink<'_> {
    fn refusal(&self) -> Option<&'static str> {
        hew_codec::JsonSink::refusal(self)
    }
}

const SIZE_REFUSAL: &str = "cannot encode: document exceeds the bytes length limit";

/// Lower bound on the encoded byte length of a length-prefixed string or byte
/// sequence across binary wire formats (CBOR and `MessagePack`).
fn min_len_prefixed_bytes(len: usize) -> u64 {
    let len = len as u64;
    let header: u64 = if len <= 31 {
        1
    } else if u8::try_from(len).is_ok() {
        2
    } else if u16::try_from(len).is_ok() {
        3
    } else {
        5
    };
    header.saturating_add(len)
}

// Nested callbacks share one encoder. Latch the first refusal until the
// outermost walk can unwind without publishing a partial document.
struct Encoder<T> {
    writer: T,
    refusal: Option<&'static str>,
    encoded_bytes: u64,
    max_bytes: Option<u64>,
}

impl<T: Writer> Encoder<T> {
    fn start(writer: T, max_bytes: Option<u64>) -> *mut c_void {
        Box::into_raw(Box::new(Self {
            writer,
            refusal: None,
            encoded_bytes: 0,
            max_bytes,
        }))
        .cast()
    }

    fn refuse(&mut self, message: &'static str) {
        if self.refusal.is_none() && self.writer.refusal().is_none() {
            self.refusal = Some(message);
        }
    }

    fn refuse_variant(&mut self) {
        self.refuse("cannot encode an unknown wire variant");
    }

    /// Account for a guaranteed lower bound of `bytes` in the encoded output.
    /// Returns `false` once the byte limit has been exceeded.
    fn charge(&mut self, bytes: u64) -> bool {
        let Some(limit) = self.max_bytes else {
            return true;
        };
        self.encoded_bytes = self.encoded_bytes.saturating_add(bytes);
        if self.encoded_bytes > limit {
            self.refuse(SIZE_REFUSAL);
            return false;
        }
        true
    }

    fn refusal(&self) -> Option<&'static str> {
        self.refusal.or_else(|| self.writer.refusal())
    }
}

type General = Encoder<Sink<'static>>;
type Json = Encoder<hew_codec::JsonSink<'static>>;

/// Consume a failed encoder and return its owned fault. On success the
/// caller retains the encoder for the appropriate finish operation.
///
/// # Safety
/// `s` is the sole live encoder handle. `json` selects the dedicated JSON writer.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_take_fault(
    s: *mut c_void,
    json: i8,
) -> *mut crate::fault::HewFault {
    // SAFETY: the caller supplies the matching encoder and transfers it
    // only when the walk has refused the value.
    let refusal = unsafe {
        if json != 0 {
            let refusal = (*s.cast::<Json>()).refusal();
            if refusal.is_some() {
                drop(Box::from_raw(s.cast::<Json>()));
            }
            refusal
        } else {
            let refusal = (*s.cast::<General>()).refusal();
            if refusal.is_some() {
                drop(Box::from_raw(s.cast::<General>()));
            }
            refusal
        }
    };
    refusal.map_or(core::ptr::null_mut(), encode_fault)
}

/// Whether the walk has refused its value. The callback of a type that contains
/// itself asks before it descends, so a refused value costs no more stack.
///
/// # Safety
/// `s` is a live handle from `hew_ser_new`.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_refused(s: *const c_void) -> i8 {
    // SAFETY: the caller supplies the live handle.
    i8::from(unsafe { &*s.cast::<General>() }.refusal().is_some())
}

/// As [`hew_ser_refused`], for a JSON walk.
///
/// # Safety
/// `s` is a live handle from `hew_json_ser_new`.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_refused(s: *const c_void) -> i8 {
    // SAFETY: the caller supplies the live handle.
    i8::from(unsafe { &*s.cast::<Json>() }.refusal().is_some())
}

/// # Safety
/// `sink` is a live handle from `hew_ser_new`.
unsafe fn encoder<'a>(sink: *mut c_void) -> &'a mut General {
    // SAFETY: the caller supplies the live, exclusively owned handle.
    unsafe { &mut *sink.cast::<General>() }
}

/// # Safety
/// `sink` is a live handle from `hew_ser_new`.
unsafe fn sink<'a>(sink: *mut c_void) -> &'a mut Sink<'static> {
    // SAFETY: the caller supplies the live, exclusively owned handle.
    unsafe { &mut encoder(sink).writer }
}

/// # Safety
/// `table` points at a compiler-emitted table that lives for the program.
unsafe fn table(table: *const Table<'static>) -> Table<'static> {
    // SAFETY: the caller supplies a static table.
    unsafe { *table }
}

#[no_mangle]
pub extern "C" fn hew_ser_new(format_code: i32) -> *mut c_void {
    let format = format(format_code);
    let max_bytes = (!format.is_text()).then_some(u64::from(u32::MAX));
    General::start(Sink::new(format), max_bytes)
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_null(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { sink(s) }.null();
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_bool(s: *mut c_void, value: i8) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    let _ = enc.charge(1);
    enc.writer.bool(value != 0);
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_i64(s: *mut c_void, value: i64) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    let _ = enc.charge(1);
    enc.writer.i64(value);
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_u64(s: *mut c_void, value: u64) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    let _ = enc.charge(1);
    enc.writer.u64(value);
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_f64(s: *mut c_void, value: f64) {
    // Every NaN is written as one value, so equal values encode alike.
    let value = if value.is_nan() { f64::NAN } else { value };
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    let _ = enc.charge(1);
    enc.writer.f64(value);
}

/// A `char` is a string of one scalar.
///
/// # Safety
/// `s` is a live sink; `value` is a Unicode scalar value.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_char(s: *mut c_void, value: u32) {
    let ch = char::from_u32(value).expect("hew codec: a char is a Unicode scalar");
    let mut buf = [0; 4];
    let text = ch.encode_utf8(&mut buf);
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    if enc.charge(min_len_prefixed_bytes(text.len())) {
        enc.writer.str(text);
    } else {
        enc.writer.null();
    }
}

/// # Safety
/// `s` is a live sink; `value` is a borrowed managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_str(s: *mut c_void, value: *const HewString) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    // SAFETY: per contract.
    let text = unsafe { string_as_str(value) };
    if enc.charge(min_len_prefixed_bytes(text.len())) {
        enc.writer.str(text);
    } else {
        enc.writer.null();
    }
}

/// # Safety
/// `s` is a live sink; `value` is a live managed byte carrier.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_bytes(s: *mut c_void, value: *const BytesTriple) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    // SAFETY: per contract.
    let bytes = unsafe { bytes_of(value) };
    if enc.charge(min_len_prefixed_bytes(bytes.len())) {
        enc.writer.bytes(bytes);
    } else {
        enc.writer.null();
    }
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_seq_begin(s: *mut c_void, len: i64) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    let _ = enc.charge(1);
    enc.writer.seq_begin(usize::try_from(len).unwrap_or(0));
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_set_begin(s: *mut c_void, len: i64) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    let _ = enc.charge(1);
    enc.writer.set_begin(usize::try_from(len).unwrap_or(0));
}

/// # Safety
/// `s` is a live sink with an open sequence or set.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_seq_end(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { sink(s) }.seq_end();
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_map_begin(s: *mut c_void, len: i64, string_keys: i8) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    let _ = enc.charge(1);
    enc.writer
        .map_begin(usize::try_from(len).unwrap_or(0), string_keys != 0);
}

/// # Safety
/// `s` is a live sink with an open map.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_map_end(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { sink(s) }.map_end();
}

/// # Safety
/// `s` is a live sink; `t` is a static table.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_record_begin(s: *mut c_void, t: *const Table<'static>) {
    // SAFETY: per contract.
    let enc = unsafe { encoder(s) };
    let _ = enc.charge(1);
    // SAFETY: per contract.
    enc.writer.record_begin(unsafe { table(t) });
}

/// # Safety
/// `s` is a live sink with an open record.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_field(s: *mut c_void, index: u32) {
    // SAFETY: per contract.
    unsafe { sink(s) }.field(index as usize);
}

/// # Safety
/// `s` is a live sink with an open record.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_record_end(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { sink(s) }.record_end();
}

/// # Safety
/// `s` is a live sink; `t` is a static table.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_variant(s: *mut c_void, t: *const Table<'static>, index: u32) {
    // SAFETY: per contract.
    unsafe {
        let table = table(t);
        let encoder = encoder(s);
        let _ = encoder.charge(1);
        if table.open && index as usize == table.members().len() {
            // Complete one slot so enclosing containers can finish normally.
            // No bytes from this walk will be returned.
            encoder.refuse_variant();
            encoder.writer.null();
        } else {
            encoder.writer.variant(table, index as usize);
        }
    }
}

/// # Safety
/// `s` is a live sink with an open variant.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_variant_end(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { sink(s) }.variant_end();
}

/// # Safety
/// `s` is a live sink holding one complete value.
unsafe fn finish(s: *mut c_void) -> Vec<u8> {
    // SAFETY: the caller transfers the handle here.
    unsafe { Box::from_raw(s.cast::<General>()) }
        .writer
        .finish()
}

/// Consume the sink and write its binary document to `out`. A document longer
/// than `bytes` can hold leaves `out` empty and returns a fault; any other
/// document returns null.
///
/// # Safety
/// `s` is a live sink holding one complete value, transferred here; `out` is
/// writable `BytesTriple` storage.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_finish_bytes(
    s: *mut c_void,
    out: *mut BytesTriple,
) -> *mut crate::fault::HewFault {
    // SAFETY: the caller transfers its sole handle here.
    let encoder = unsafe { Box::from_raw(s.cast::<General>()) };
    let result = encoder.refusal().map_or_else(
        || {
            let limit = encoder.max_bytes;
            let document = encoder.writer.finish();
            if limit.is_some_and(|limit| document.len() as u64 > limit) {
                return Err(SIZE_REFUSAL);
            }
            owned_bytes(&document).ok_or(SIZE_REFUSAL)
        },
        Err,
    );
    let (value, fault) = match result {
        Ok(value) => (value, core::ptr::null_mut()),
        Err(message) => (
            BytesTriple {
                ptr: core::ptr::null_mut(),
                offset: 0,
                len: 0,
            },
            encode_fault(message),
        ),
    };
    // SAFETY: `out` is writable and receives the sole owner.
    unsafe { out.write(value) };
    fault
}

fn encode_fault(message: &str) -> *mut crate::fault::HewFault {
    Box::into_raw(Box::new(crate::fault::HewFault::with_message(
        crate::internal::types::HEW_TRAP_USER_PANIC,
        message.into(),
    )))
}

/// Take the encoded CBOR value unless the schema walk refused it.
/// # Safety
/// The caller transfers the single live encoder.
pub(crate) unsafe fn finish_wire(s: *mut c_void) -> Option<Vec<u8>> {
    // SAFETY: the caller transfers its sole handle here.
    let encoder = unsafe { Box::from_raw(s.cast::<General>()) };
    if encoder.refusal().is_some() {
        return None;
    }
    let document = encoder.writer.finish();
    if encoder
        .max_bytes
        .is_some_and(|limit| document.len() as u64 > limit)
    {
        return None;
    }
    Some(document)
}

/// Consume the sink and return its document in a runtime buffer (freed by
/// `hew_ser_free_bytes`), for the actor envelope's payload slot.
///
/// # Safety
/// `s` is a live sink holding one complete value, transferred here; `out_len`
/// is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_finish_raw(s: *mut c_void, out_len: *mut usize) -> *mut u8 {
    // SAFETY: the actor encoder transfers its sole handle here.
    let Some(document) = (unsafe { finish_wire(s) }) else {
        if !out_len.is_null() {
            // SAFETY: the caller provides a writable length.
            unsafe { out_len.write(0) };
        }
        return core::ptr::null_mut();
    };
    let buffer = crate::mem::buf_try_alloc(document.len()).cast::<u8>();
    if buffer.is_null() {
        if !out_len.is_null() {
            // SAFETY: the caller provides a writable length.
            unsafe { out_len.write(0) };
        }
        return core::ptr::null_mut();
    }
    // SAFETY: the buffer has room for the document; `out_len` is writable.
    unsafe {
        core::ptr::copy_nonoverlapping(document.as_ptr(), buffer, document.len());
        if !out_len.is_null() {
            out_len.write(document.len());
        }
    }
    buffer
}

/// Consume the sink and return its text document.
///
/// # Safety
/// `s` is a live text-format sink holding one complete value, transferred here.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_finish_string(s: *mut c_void) -> *mut HewString {
    // SAFETY: per contract.
    let document = unsafe { finish(s) };
    let text = String::from_utf8(document).expect("hew codec: text formats write UTF-8");
    string_from_str(&text)
}

// Dedicated entries keep generated JSON walks independent of the multi-format writer.
unsafe fn json_sink<'a>(sink: *mut c_void) -> &'a mut hew_codec::JsonSink<'static> {
    // SAFETY: the generated JSON walk owns this live handle exclusively.
    unsafe { &mut (*sink.cast::<Json>()).writer }
}

#[no_mangle]
pub extern "C" fn hew_json_ser_new() -> *mut c_void {
    Json::start(hew_codec::JsonSink::new(), None)
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_null(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.null();
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_bool(s: *mut c_void, value: i8) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.bool(value != 0);
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_i64(s: *mut c_void, value: i64) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.i64(value);
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_u64(s: *mut c_void, value: u64) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.u64(value);
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_f64(s: *mut c_void, value: f64) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.f64(value);
}

/// A `char` is a string of one scalar.
///
/// # Safety
/// `s` is a live sink; `value` is a Unicode scalar value.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_char(s: *mut c_void, value: u32) {
    let ch = char::from_u32(value).expect("hew codec: a char is a Unicode scalar");
    // SAFETY: per contract.
    unsafe { json_sink(s) }.str(ch.encode_utf8(&mut [0; 4]));
}

/// # Safety
/// `s` is a live sink; `value` is a borrowed managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_str(s: *mut c_void, value: *const HewString) {
    // SAFETY: per contract.
    unsafe { json_sink(s).str(string_as_str(value)) };
}

/// # Safety
/// `s` is a live sink; `value` is a live managed byte carrier.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_bytes(s: *mut c_void, value: *const BytesTriple) {
    // SAFETY: per contract.
    unsafe { json_sink(s).bytes(bytes_of(value)) };
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_seq_begin(s: *mut c_void, len: i64) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.seq_begin(usize::try_from(len).unwrap_or(0));
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_set_begin(s: *mut c_void, len: i64) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.set_begin(usize::try_from(len).unwrap_or(0));
}

/// # Safety
/// `s` is a live sink with an open sequence or set.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_seq_end(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.seq_end();
}

/// # Safety
/// `s` is a live sink.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_map_begin(s: *mut c_void, len: i64, string_keys: i8) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.map_begin(usize::try_from(len).unwrap_or(0), string_keys != 0);
}

/// # Safety
/// `s` is a live sink with an open map.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_map_end(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.map_end();
}

/// # Safety
/// `s` is a live sink; `t` is a static table.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_record_begin(s: *mut c_void, t: *const Table<'static>) {
    // SAFETY: per contract.
    unsafe { json_sink(s).record_begin(table(t)) };
}

/// # Safety
/// `s` is a live sink with an open record.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_field(s: *mut c_void, index: u32) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.field(index as usize);
}

/// # Safety
/// `s` is a live sink with an open record.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_record_end(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.record_end();
}

/// # Safety
/// `s` is a live sink; `t` is a static table.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_variant(
    s: *mut c_void,
    t: *const Table<'static>,
    index: u32,
) {
    // SAFETY: per contract.
    unsafe {
        let table = table(t);
        let encoder = &mut *s.cast::<Json>();
        if table.open && index as usize == table.members().len() {
            // Complete one slot so enclosing containers can finish normally.
            // No bytes from this walk will be returned.
            encoder.refuse_variant();
            encoder.writer.null();
        } else {
            encoder.writer.variant(table, index as usize);
        }
    }
}

/// # Safety
/// `s` is a live sink with an open variant.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_variant_end(s: *mut c_void) {
    // SAFETY: per contract.
    unsafe { json_sink(s) }.variant_end();
}

/// Consume the complete JSON document and return its managed text.
///
/// # Safety
/// `s` is a live JSON sink transferred here, holding one complete value.
#[no_mangle]
pub unsafe extern "C" fn hew_json_ser_finish_string(s: *mut c_void) -> *mut HewString {
    // SAFETY: the generated JSON walk transfers its sole handle here.
    let document = unsafe { Box::from_raw(s.cast::<Json>()) }.writer.finish();
    let text = core::str::from_utf8(&document).expect("JSON writes UTF-8");
    string_from_str(text)
}

// ── Decode ──────────────────────────────────────────────────────────────────

/// A decode handle: the source while it is healthy, the first error after.
struct Reader {
    source: Option<Source<'static>>,
    error: Option<DecodeError>,
}

impl Reader {
    /// Run one pull; a failure latches and every later pull yields `default`.
    fn pull<T>(
        &mut self,
        default: T,
        read: impl FnOnce(&mut Source<'static>) -> Result<T, DecodeError>,
    ) -> T {
        let Some(source) = self.source.as_mut() else {
            return default;
        };
        match read(source) {
            Ok(value) => value,
            Err(error) => {
                self.fail(error);
                default
            }
        }
    }

    fn fail(&mut self, error: DecodeError) {
        self.source = None;
        self.error.get_or_insert(error);
    }
}

/// # Safety
/// `r` is a live handle from `hew_de_new`.
unsafe fn reader<'a>(r: *mut c_void) -> &'a mut Reader {
    // SAFETY: the caller supplies the live, exclusively owned handle.
    unsafe { &mut *r.cast::<Reader>() }
}

/// Parse a document. Always returns a handle; a malformed document leaves
/// it failed.
///
/// # Safety
/// For a binary format `input` points at a live `BytesTriple`; for a text
/// format it points at a slot holding a borrowed managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_de_new(format_code: i32, input: *const c_void) -> *mut c_void {
    let format = format(format_code);
    let text;
    let bytes = if format.is_text() {
        // SAFETY: text formats pass a managed string slot.
        text = unsafe { string_as_str(*input.cast::<*const HewString>()) };
        text.as_bytes()
    } else {
        // SAFETY: binary formats pass a byte carrier.
        unsafe { bytes_of(input.cast()) }
    };
    reader_for(format, bytes)
}

fn reader_for(format: Format, bytes: &[u8]) -> *mut c_void {
    reader_result(Source::new(format, bytes))
}

/// Parse a complete JSON document through the existing strict reader.
///
/// # Safety
/// `input` points at a slot holding a borrowed managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_json_de_new(input: *const c_void) -> *mut c_void {
    // SAFETY: the generated JSON decode walk supplies a borrowed string slot.
    let text = unsafe { string_as_str(*input.cast::<*const HewString>()) };
    reader_result(Source::json_str(text))
}

fn reader_result(source: Result<Source<'static>, DecodeError>) -> *mut c_void {
    let reader = match source {
        Ok(source) => Reader {
            source: Some(source),
            error: None,
        },
        Err(error) => Reader {
            source: None,
            error: Some(error),
        },
    };
    Box::into_raw(Box::new(reader)).cast()
}

/// Open a typed property argument supplied by the isolated test runner.
#[no_mangle]
pub extern "C" fn hew_test_property_reader(index: i64) -> *mut c_void {
    let input = (|| {
        let path = std::env::var_os("HEW_TEST_REPORT")
            .map(std::path::PathBuf::from)
            .and_then(|path| path.parent().map(|parent| parent.join("property.cbor")))
            .ok_or("property input is missing")?;
        let bytes = std::fs::read(path).map_err(|_| "cannot read property input")?;
        let mut source =
            Source::new(Format::Cbor, &bytes).map_err(|_| "invalid property input document")?;
        let Value::Seq(mut arguments) = source
            .read_any()
            .map_err(|_| "invalid property arguments")?
        else {
            return Err("property arguments are not a sequence");
        };
        let index = usize::try_from(index).map_err(|_| "invalid property argument index")?;
        if index >= arguments.len() {
            return Err("property argument index is missing");
        }
        Ok(Source::from_value(
            Format::Cbor,
            std::mem::replace(&mut arguments[index], Value::Null),
        ))
    })();
    let reader = match input {
        Ok(source) => Reader {
            source: Some(source),
            error: None,
        },
        Err(reason) => Reader {
            source: None,
            error: Some(DecodeError::Invalid {
                path: String::new(),
                reason: reason.into(),
            }),
        },
    };
    Box::into_raw(Box::new(reader)).cast()
}

/// Convert a refused runner argument into a normal owned fault.
///
/// # Safety
/// `r` is a live failed reader and remains owned by the caller.
#[no_mangle]
pub unsafe extern "C" fn hew_test_property_fault(r: *mut c_void) -> *mut crate::fault::HewFault {
    // SAFETY: the caller retains the live reader for this operation.
    let reason = unsafe { reader(r) }.error.as_ref().map_or_else(
        || "invalid generated property argument".to_string(),
        |error| format!("invalid generated property argument: {error}"),
    );
    let message = string_from_str(&reason);
    // SAFETY: the new managed string remains alive until the fault copies it.
    let fault = unsafe { crate::fault::hew_fault_new_panic(message) };
    // SAFETY: this function owns the single managed string reference.
    unsafe { hew_cabi::string::string_release(message) };
    fault
}

/// Parse a document from a raw buffer (an actor payload).
///
/// # Safety
/// `data` is readable for `len` bytes, or null when `len` is zero.
#[no_mangle]
pub unsafe extern "C" fn hew_de_new_raw(
    format_code: i32,
    data: *const u8,
    len: usize,
) -> *mut c_void {
    let bytes = if len == 0 || data.is_null() {
        &[][..]
    } else {
        // SAFETY: per contract.
        unsafe { core::slice::from_raw_parts(data, len) }
    };
    reader_for(format(format_code), bytes)
}

/// # Safety
/// `r` is a live reader, transferred here.
#[no_mangle]
pub unsafe extern "C" fn hew_de_free(r: *mut c_void) {
    // SAFETY: per contract.
    drop(unsafe { Box::from_raw(r.cast::<Reader>()) });
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_failed(r: *mut c_void) -> i32 {
    // SAFETY: per contract.
    i32::from(unsafe { reader(r) }.error.is_some())
}

/// A reader that replays the latched error as a `wire.DecodeError` value:
/// a map of one variant name to its fields, as a text format reads a struct
/// variant. The walk decodes it through the declared type's own plan.
///
/// # Safety
/// `r` is a live, failed reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_error_reader(r: *mut c_void) -> *mut c_void {
    // SAFETY: per contract.
    let error = unsafe { reader(r) }
        .error
        .take()
        .expect("hew codec: the error reader needs a failed reader");
    Box::into_raw(Box::new(Reader {
        source: Some(Source::from_value(Format::Json, error.into_value())),
        error: None,
    }))
    .cast()
}

/// Latch a duplicate the walk found by the value's own equality.
///
/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_duplicate(r: *mut c_void) {
    // SAFETY: per contract.
    let reader = unsafe { reader(r) };
    if let Some(error) = reader.source.as_ref().map(Source::duplicate) {
        reader.fail(error);
    }
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_is_null(r: *mut c_void) -> i32 {
    // SAFETY: per contract.
    i32::from(unsafe { reader(r) }.pull(false, Source::is_null))
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_unit(r: *mut c_void) {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull((), Source::read_unit);
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_bool(r: *mut c_void) -> i8 {
    // SAFETY: per contract.
    i8::from(unsafe { reader(r) }.pull(false, Source::read_bool))
}

/// An integer that fits `bits` bits, signed or unsigned.
///
/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_int(r: *mut c_void, bits: u32, signed: i8) -> i64 {
    // SAFETY: per contract.
    let reader = unsafe { reader(r) };
    if signed != 0 {
        let max = i64::MAX >> (64 - bits);
        reader.pull(0, |source| source.read_i64(-max - 1, max))
    } else {
        let max = u64::MAX >> (64 - bits);
        #[expect(
            clippy::cast_possible_wrap,
            reason = "the walk reinterprets the bits at its own unsigned width"
        )]
        let value = reader.pull(0, |source| source.read_u64(max)) as i64;
        value
    }
}

/// Read an unsigned integer under the checked data plan's inclusive bound.
/// The shared source reader supplies the located error and the reader latches it.
///
/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_u64(r: *mut c_void, maximum: u64) -> u64 {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull(0, |source| source.read_u64(maximum))
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_f64(r: *mut c_void) -> f64 {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull(0.0, Source::read_f64)
}

/// A number as the nearest `f32`, widened to `f64` so the caller's narrowing
/// is exact. A finite number past the `f32` range is a `Range` error.
///
/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_f32(r: *mut c_void) -> f64 {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull(0.0, Source::read_f32)
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_char(r: *mut c_void) -> u32 {
    // SAFETY: per contract.
    u32::from(unsafe { reader(r) }.pull('\0', Source::read_char))
}

/// An owned managed string, or null after a failure.
///
/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_str(r: *mut c_void) -> *mut HewString {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull(core::ptr::null_mut(), |source| {
        source.with_str(string_from_str)
    })
}

/// Write owned bytes to `out`; empty after a failure.
///
/// # Safety
/// `r` is a live reader; `out` is writable `BytesTriple` storage.
#[no_mangle]
pub unsafe extern "C" fn hew_de_bytes(r: *mut c_void, out: *mut BytesTriple) {
    // SAFETY: per contract.
    let reader = unsafe { reader(r) };
    let bytes = reader.pull(Vec::new(), Source::read_bytes);
    let value = owned_bytes(&bytes).unwrap_or_else(|| {
        reader.fail(DecodeError::Invalid {
            path: String::new(),
            reason: "bytes value exceeds the length limit".into(),
        });
        BytesTriple {
            ptr: core::ptr::null_mut(),
            offset: 0,
            len: 0,
        }
    });
    // SAFETY: `out` is writable and receives the sole owner.
    unsafe { out.write(value) };
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_seq_begin(r: *mut c_void) {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull((), |source| source.seq_begin().map(drop));
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_set_begin(r: *mut c_void) {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull((), |source| source.set_begin().map(drop));
}

/// A sequence of exactly `len` values.
///
/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_tuple_begin(r: *mut c_void, len: u32) {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull((), |source| source.tuple_begin(len as usize));
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_seq_next(r: *mut c_void) -> i32 {
    // SAFETY: per contract.
    i32::from(unsafe { reader(r) }.pull(false, Source::seq_next))
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_map_begin(r: *mut c_void, string_keys: i8) {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull((), |source| source.map_begin(string_keys != 0).map(drop));
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_map_next(r: *mut c_void) -> i32 {
    // SAFETY: per contract.
    i32::from(unsafe { reader(r) }.pull(false, Source::map_next))
}

/// # Safety
/// `r` is a live reader; `t` is a static table.
#[no_mangle]
pub unsafe extern "C" fn hew_de_record_begin(r: *mut c_void, t: *const Table<'static>) {
    // SAFETY: per contract.
    let t = unsafe { table(t) };
    // SAFETY: per contract.
    unsafe { reader(r) }.pull((), |source| source.record_begin(t));
}

/// Stage the next member; its index, or -1 at the end or after a failure.
///
/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_record_next(r: *mut c_void) -> i32 {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull(-1, |source| {
        source
            .record_next()
            .map(|index| index.map_or(-1, |index| i32::try_from(index).unwrap_or(-1)))
    })
}

/// The variant's index, or -1 after a failure.
///
/// # Safety
/// `r` is a live reader; `t` is a static table.
#[no_mangle]
pub unsafe extern "C" fn hew_de_variant(r: *mut c_void, t: *const Table<'static>) -> i32 {
    // SAFETY: per contract.
    let t = unsafe { table(t) };
    // SAFETY: per contract.
    unsafe { reader(r) }.pull(-1, |source| {
        source
            .variant(t)
            .map(|index| i32::try_from(index).unwrap_or(-1))
    })
}

/// # Safety
/// `r` is a live reader.
#[no_mangle]
pub unsafe extern "C" fn hew_de_variant_end(r: *mut c_void) {
    // SAFETY: per contract.
    unsafe { reader(r) }.pull((), Source::variant_end);
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_codec::Member;

    const JSON: i32 = 1;
    const CBOR: i32 = 0;

    static POINT_MEMBERS: [Member<'static>; 2] = [
        Member::new("x", 1, 0),
        Member::new("note", 2, Member::ACCEPT_ABSENT | Member::OMIT_NULL),
    ];
    static POINT: Table<'static> = Table::new(&POINT_MEMBERS, true);

    fn text(s: *mut HewString) -> String {
        // SAFETY: the test owns the fresh string until it drops it.
        let out = unsafe { string_as_str(s) }.to_owned();
        // SAFETY: fresh managed string.
        unsafe { crate::string::hew_string_drop(s) };
        out
    }

    /// `{x: 7}` with its optional note absent, through the extern calls.
    fn encode(format_code: i32) -> *mut c_void {
        let s = hew_ser_new(format_code);
        // SAFETY: the sink and table are live for the whole walk.
        unsafe {
            hew_ser_record_begin(s, &raw const POINT);
            hew_ser_field(s, 0);
            hew_ser_i64(s, 7);
            hew_ser_field(s, 1);
            hew_ser_null(s);
            hew_ser_record_end(s);
        }
        s
    }

    #[test]
    fn a_walk_encodes_through_static_tables() {
        // SAFETY: the sink is complete and transferred.
        let json = unsafe { hew_ser_finish_string(encode(JSON)) };
        assert_eq!(text(json), r#"{"x":7}"#);
        let mut out = BytesTriple {
            ptr: core::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        // SAFETY: the sink is complete and transferred; `out` is writable.
        let fault = unsafe { hew_ser_finish_bytes(encode(CBOR), &raw mut out) };
        assert!(fault.is_null());
        // SAFETY: `out` holds the fresh document.
        assert_eq!(unsafe { bytes_of(&raw const out) }, [0xa1, 0x01, 0x07]);
        // SAFETY: the test owns the fresh buffer.
        unsafe { crate::bytes::hew_bytes_drop(out.ptr) };
    }

    fn decode(document: &str) -> (i64, bool, Option<String>) {
        let input = string_from_str(document);
        // SAFETY: the slot holds a live managed string for the whole walk.
        unsafe {
            let r = hew_de_new(JSON, (&raw const input).cast());
            hew_de_record_begin(r, &raw const POINT);
            let mut x = 0;
            let mut note_absent = false;
            loop {
                match hew_de_record_next(r) {
                    0 => x = hew_de_int(r, 8, 1),
                    1 => note_absent = hew_de_is_null(r) != 0,
                    _ => break,
                }
            }
            let error = reader(r).error.as_ref().map(ToString::to_string);
            hew_de_free(r);
            crate::string::hew_string_drop(input);
            (x, note_absent, error)
        }
    }

    #[test]
    fn a_walk_decodes_and_a_failure_latches_its_path() {
        assert_eq!(decode(r#"{"x":7}"#), (7, true, None));
        assert_eq!(
            decode(r#"{"x":300}"#),
            (0, false, Some("Range: .x: 300 does not fit i8".into()))
        );
        assert_eq!(
            decode(r#"{"x":"#),
            (
                0,
                false,
                Some("Syntax: line 1, column 6: unexpected end of input".into())
            )
        );
    }

    #[test]
    fn binary_encode_exceeding_byte_limit_latches_fault_and_finishes_without_panic() {
        let payload = b"0123456789abcdef";
        let bytes = BytesTriple {
            ptr: payload.as_ptr().cast_mut(),
            offset: 0,
            len: u32::try_from(payload.len()).unwrap(),
        };

        // 1. Mid-walk size limit breach latches a refusal reported via `hew_ser_take_fault`.
        let s = General::start(Sink::new(Format::Cbor), Some(8));
        // SAFETY: `s` is a live encoder and `bytes` borrows `payload` for the call.
        unsafe {
            hew_ser_bytes(s, &raw const bytes);
            assert_eq!(hew_ser_refused(s), 1);
            let fault = hew_ser_take_fault(s, 0);
            assert!(!fault.is_null(), "oversized encode must report a HewFault");
            let fault = Box::from_raw(fault);
            assert_eq!(fault.code(), crate::internal::types::HEW_TRAP_USER_PANIC);
            assert_eq!(fault.message(), SIZE_REFUSAL);
        }

        // 2. Finishing a refused encoder reports the same fault.
        let s = General::start(Sink::new(Format::Cbor), Some(8));
        let mut out = BytesTriple {
            ptr: core::ptr::null_mut(),
            offset: 99,
            len: 99,
        };
        // SAFETY: `s` is transferred to `hew_ser_finish_bytes`; `out` is writable.
        unsafe {
            hew_ser_bytes(s, &raw const bytes);
            assert_eq!(hew_ser_refused(s), 1);
            let fault = Box::from_raw(hew_ser_finish_bytes(s, &raw mut out));
            assert_eq!(fault.message(), SIZE_REFUSAL);
        }
        assert!(out.ptr.is_null());
        assert_eq!(out.offset, 0);
        assert_eq!(out.len, 0);

        // 3. The walk counts a lower bound, so only the finished document shows
        //    that this one is too long.
        //    `{x: 7}` encodes to 3 bytes `[0xa1, 0x01, 0x07]`, while the lower
        //    bound charges 2 bytes (record header + i64).
        let s = General::start(Sink::new(Format::Cbor), Some(2));
        let mut out = BytesTriple {
            ptr: core::ptr::null_mut(),
            offset: 77,
            len: 77,
        };
        // SAFETY: `s` is transferred to `hew_ser_finish_bytes`; `out` is writable.
        unsafe {
            hew_ser_record_begin(s, &raw const POINT);
            hew_ser_field(s, 0);
            hew_ser_i64(s, 7);
            hew_ser_record_end(s);
            assert_eq!(hew_ser_refused(s), 0);
            let fault = Box::from_raw(hew_ser_finish_bytes(s, &raw mut out));
            assert_eq!(fault.message(), SIZE_REFUSAL);
        }
        assert!(out.ptr.is_null());
        assert_eq!(out.offset, 0);
        assert_eq!(out.len, 0);
    }
}
