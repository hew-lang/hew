use hew_cabi::string::{string_as_bytes, string_from_utf8, HewString};
use std::ptr;

use std::ffi::c_void;

use hew_cabi::vec::{HewTypeOwnershipKind, HewValueLayout};

// ---------------------------------------------------------------------------
// Element-layout witness (generic Stream<T> / Sink<T> width)
// ---------------------------------------------------------------------------
//
// The channel and stream queue cores carry opaque `Vec<u8>` envelopes; the
// `*_layout` runtime entries use a `HewValueLayout` witness (the same
// descriptor `Vec<owned-T>` uses) to decide how a
// typed element is serialized into and decoded out of that envelope:
//
// | ownership_kind  | envelope contents                       | thunks      |
// |-----------------|-----------------------------------------|-------------|
// | `Plain`         | the element's raw bytes (`size` wide)   | none        |
// | `String`        | the string's UTF-8 bytes (including NUL) | none        |
// | `Bytes`         | the bytes value's content bytes         | none        |
// | `LayoutManaged` | the element representation (`size` wide)| clone + drop|
//
// String and bytes elements stay content-encoded — that is what every
// platform stream backing (TCP, file, lines/chunks adapters) produces
// natively, and it keeps the queue's deep-copy handoff (no buffer shared
// between the producer and consumer threads). Only `LayoutManaged` elements
// (heap-owning records/enums) carry live ownership inside the envelope:
// send deep-copies the element in via `clone_fn`; recv moves the envelope
// out to the consumer (no clone, no drop); an envelope discarded without a
// consumer (queue drop, post-close send) is released via `drop_fn` exactly
// once by `ChannelCore`.

/// Abort fail-closed on a malformed element witness or a broken envelope
/// invariant. A wrong witness on an owned element is a silent UAF/leak
/// channel — never proceed past it.
pub(crate) fn abort_elem_witness(context: &str, reason: &str) -> ! {
    eprintln!("PANIC: {context}: {reason}");
    std::process::abort();
}

/// Validate a caller-supplied element layout witness, aborting fail-closed on
/// a malformed descriptor (mirrors `hew_vec_new_with_elem_layout`).
///
/// # Safety
///
/// `layout`, when non-null, must point to a `HewValueLayout` that lives for
/// the duration of the caller's operation (in practice a codegen static).
unsafe fn element_layout<'a>(layout: *const HewValueLayout, context: &str) -> &'a HewValueLayout {
    if layout.is_null() {
        abort_elem_witness(context, "element layout witness must be non-null");
    }
    // SAFETY: null was rejected above; caller guarantees the pointee lives.
    let l = unsafe { &*layout };
    // A zero-sized plain element (`()`) is an empty envelope; every other
    // representation occupies storage.
    if l.size == 0 && l.ownership_kind != HewTypeOwnershipKind::Plain {
        abort_elem_witness(context, "element layout size must be non-zero");
    }
    if l.align == 0 || !l.align.is_power_of_two() {
        abort_elem_witness(
            context,
            "element layout align must be a non-zero power of two",
        );
    }
    l
}

/// Validate a descriptor used by a copy-in queue operation.
///
/// # Safety
/// `layout` points to a live descriptor for the duration of the operation.
pub(crate) unsafe fn elem_layout_witness<'a>(
    layout: *const HewValueLayout,
    context: &str,
) -> &'a HewValueLayout {
    // SAFETY: descriptor validity is the caller's contract.
    let l = unsafe { element_layout(layout, context) };
    if l.ownership_kind == HewTypeOwnershipKind::LayoutManaged
        && (l.clone_fn.is_none() || (l.drop_fn.is_none() && l.release_start.is_none()))
    {
        abort_elem_witness(
            context,
            "layout-managed element witness is missing a clone or drop thunk",
        );
    }
    l
}

/// Validate a descriptor used by an owned-value transfer. A move-only value
/// needs its destructor but does not need a clone operation.
///
/// # Safety
/// `layout` points to a live descriptor for the duration of the operation.
pub(crate) unsafe fn move_elem_layout_witness<'a>(
    layout: *const HewValueLayout,
    context: &str,
) -> &'a HewValueLayout {
    // SAFETY: descriptor validity is the caller's contract.
    let layout = unsafe { element_layout(layout, context) };
    if layout.ownership_kind != HewTypeOwnershipKind::Plain
        && layout.drop_fn.is_none()
        && layout.release_start.is_none()
    {
        abort_elem_witness(context, "owned element witness is missing its drop thunk");
    }
    layout
}

/// The slot image of a plain element; a zero-sized element reads nothing.
fn plain_envelope(data: *const c_void, size: usize) -> Vec<u8> {
    if size == 0 {
        return Vec::new();
    }
    // SAFETY: the callers' contracts give `size` readable bytes at `data`.
    unsafe { std::slice::from_raw_parts(data.cast::<u8>(), size) }.to_vec()
}

/// Move a value into its descriptor-selected queue envelope. Content-backed
/// strings and bytes release their source only after encoding succeeds;
/// layout-managed values transfer their slot image without cloning.
///
/// # Safety
/// `data` is a writable live element slot. `layout` passed the move validator.
/// The caller must abandon the source slot after this function returns.
pub(crate) unsafe fn move_elem_envelope(
    data: *mut c_void,
    layout: &HewValueLayout,
    context: &str,
) -> Vec<u8> {
    if matches!(
        layout.ownership_kind,
        HewTypeOwnershipKind::Plain | HewTypeOwnershipKind::LayoutManaged
    ) {
        return plain_envelope(data, layout.size);
    }
    // SAFETY: content encoding reads the source without changing ownership.
    let envelope = unsafe { encode_elem_envelope(data, layout, context) };
    let drop = layout.drop_fn.expect("validated owned element destructor");
    // SAFETY: encoding succeeded, so the envelope now owns the content and
    // this is the sole release of the transferred source value.
    unsafe { drop(data) };
    envelope
}

pub(crate) use crate::channel_envelope::drop_elem_envelope;

/// Serialize one typed element into a queue envelope (the send side).
///
/// `LayoutManaged` elements are deep-copied in (memcpy + `clone_fn`), so the
/// caller keeps its value and the envelope owns an independent copy.
///
/// # Safety
///
/// `data` must point to one live element of the witness's type: `size`
/// readable bytes for `Plain`/`LayoutManaged`, a `*const HewString` slot for
/// `String`, a `BytesTriple` slot for `Bytes`.
pub(crate) unsafe fn encode_elem_envelope(
    data: *const c_void,
    layout: &HewValueLayout,
    context: &str,
) -> Vec<u8> {
    match layout.ownership_kind {
        HewTypeOwnershipKind::Plain => plain_envelope(data, layout.size),
        HewTypeOwnershipKind::String => {
            // SAFETY: caller guarantees `data` is a string slot.
            let sptr = unsafe { *data.cast::<*const HewString>() };
            // SAFETY: the slot contains a borrowed managed string, including null/empty.
            unsafe { string_as_bytes(sptr) }.to_vec()
        }
        HewTypeOwnershipKind::Bytes => {
            // SAFETY: caller guarantees `data` is a BytesTriple slot.
            let t = unsafe { &*data.cast::<crate::bytes::BytesTriple>() };
            if t.ptr.is_null() || t.len == 0 {
                Vec::new()
            } else {
                // SAFETY: `t.ptr + t.offset` is valid for `t.len` bytes per the
                // BytesTriple contract; read-only borrow.
                unsafe { std::slice::from_raw_parts(t.ptr.add(t.offset as usize), t.len as usize) }
                    .to_vec()
            }
        }
        HewTypeOwnershipKind::LayoutManaged => {
            let mut env = vec![0u8; layout.size];
            // Memcpy first so BitCopy fields / enum tag bytes are correct, then
            // run the clone thunk to deep-copy the owned heap (the clone-fn
            // contract requires `dst <- src` memcpy'd).
            // SAFETY: caller guarantees `size` readable bytes at `data`; `env`
            // was just allocated with `size` writable bytes.
            unsafe {
                ptr::copy_nonoverlapping(data.cast::<u8>(), env.as_mut_ptr(), layout.size);
            }
            let Some(clone_fn) = layout.clone_fn else {
                // Unreachable past elem_layout_witness; keep the abort so a
                // direct caller cannot silently bit-copy owned heap.
                abort_elem_witness(
                    context,
                    "layout-managed element witness lost its clone thunk",
                );
            };
            // SAFETY: `data` is the live source element; `env` holds a byte
            // copy of it (precondition of the clone thunk).
            let status = unsafe { clone_fn(data, env.as_mut_ptr().cast::<c_void>()) };
            if status != 0 {
                // The thunk rolled back its partial work; fail closed rather
                // than enqueue a half-cloned element.
                abort_elem_witness(context, "element clone thunk failed");
            }
            env
        }
    }
}

/// Decode an item of a foreign byte queue and charge it to the running actor.
/// Returns 1 with `out` initialized, 0 without a value, or 3 with a fault when
/// the actor can't hold the item, which is released.
///
/// # Safety
/// As [`decode_elem_envelope`].
pub(crate) unsafe fn receive_elem_envelope(
    item: Option<Vec<u8>>,
    out: *mut c_void,
    layout: &HewValueLayout,
    context: &str,
    fault: &mut *mut crate::fault::HewFault,
) -> i32 {
    // SAFETY: forwarded from the caller.
    let status = unsafe { decode_elem_envelope(item, out, layout, context) };
    if status != 1 {
        return status;
    }
    let Some(owner) = crate::owned_value_budget::current_owner() else {
        return 1;
    };
    // SAFETY: decoding initialized `out` with this descriptor.
    match unsafe { owner.acquire_value(layout, out) } {
        Ok(charge) => {
            charge.commit();
            1
        }
        Err(failure) => {
            // SAFETY: as above, and the refused item was never charged.
            *fault = unsafe { discard_refused_elem(layout, out, failure) };
            3
        }
    }
}

/// Release a decoded item that its reader's account refused, and make the
/// reader's fault.
///
/// # Safety
/// `out` holds one value of `layout` that no account holds.
pub(crate) unsafe fn discard_refused_elem(
    layout: &HewValueLayout,
    out: *mut c_void,
    failure: i32,
) -> *mut crate::fault::HewFault {
    if let Some(drop) = layout.drop_fn {
        // SAFETY: the caller transfers the value.
        crate::owned_value_budget::with_value_owner(&None, || unsafe { drop(out) });
    }
    crate::fault::hew_fault_new(if failure == hew_cabi::managed::HEAP_EXCEEDED {
        crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
    } else {
        crate::internal::types::HEW_TRAP_USER_PANIC
    })
}

/// Decode one queue envelope into the consumer's out slot (the recv side).
///
/// Returns 1 when a value was written to `out`, including empty string or
/// bytes content, and 0 at EOF or after a decoding failure.
/// Ownership of a decoded `LayoutManaged` element MOVES to the consumer: no
/// clone runs, no drop runs, and the envelope bytes are dead afterwards.
///
/// # Safety
///
/// `out` must point to one writable element slot of the witness's type (see
/// [`encode_elem_envelope`] for the per-kind slot shapes).
pub(crate) unsafe fn decode_elem_envelope(
    item: Option<Vec<u8>>,
    out: *mut c_void,
    layout: &HewValueLayout,
    context: &str,
) -> i32 {
    let Some(item) = item else {
        return 0;
    };
    match layout.ownership_kind {
        HewTypeOwnershipKind::String => {
            // Empty contents are a valid `Some("")`; malformed UTF-8 reports
            // an error without initializing a string slot.
            let s = match string_from_utf8(&item) {
                Ok(value) => value,
                Err(error) => {
                    crate::stream_error::set_last_error(format!(
                        "{context}: invalid string element: {error}"
                    ));
                    return 0;
                }
            };
            // SAFETY: caller guarantees `out` is a string slot.
            unsafe { *out.cast::<*mut HewString>() = s };
            1
        }
        HewTypeOwnershipKind::Bytes => {
            let Ok(len) = u32::try_from(item.len()) else {
                crate::stream_error::set_last_error(format!(
                    "{context}: bytes element exceeds its length representation"
                ));
                return 0;
            };
            // SAFETY: item is valid for len bytes; from_static copies it into a
            // fresh refcount-1 buffer the consumer owns.
            let triple = unsafe { crate::bytes::hew_bytes_from_static(item.as_ptr(), len) };
            // SAFETY: caller guarantees `out` is a BytesTriple slot.
            unsafe { *out.cast::<crate::bytes::BytesTriple>() = triple };
            1
        }
        HewTypeOwnershipKind::Plain => {
            if item.len() != layout.size {
                // A Plain envelope of the wrong width is a malformed message
                // (e.g. a text payload received through an integer witness).
                // No ownership is at stake — report and bind "no value",
                // matching the legacy `decode_i64_payload` discipline.
                crate::set_last_error(format!(
                    "{context}: expected {}-byte element payload, got {} bytes",
                    layout.size,
                    item.len()
                ));
                return 0;
            }
            if layout.size != 0 {
                // SAFETY: lengths checked above; caller guarantees `size`
                // writable bytes at `out`.
                unsafe { ptr::copy_nonoverlapping(item.as_ptr(), out.cast::<u8>(), layout.size) };
            }
            1
        }
        HewTypeOwnershipKind::LayoutManaged => {
            if item.len() != layout.size {
                // An owned envelope that does not match its witness means two
                // different witnesses were used on one queue — the ownership
                // state of these bytes is unknowable. Abort fail-closed; a
                // graceful return would leak the envelope's owned heap and
                // hand the consumer garbage.
                abort_elem_witness(
                    context,
                    "owned envelope size does not match the element witness",
                );
            }
            // Move out: byte-copy to `out`; the consumer is the new owner (no
            // clone, no drop — mirrors `hew_vec_pop_owned`).
            // SAFETY: lengths checked above; caller guarantees `size` writable
            // bytes at `out`.
            unsafe { ptr::copy_nonoverlapping(item.as_ptr(), out.cast::<u8>(), layout.size) };
            1
        }
    }
}
