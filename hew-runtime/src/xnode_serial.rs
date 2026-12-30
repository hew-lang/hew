//! Cross-node actor-message codec registry.
//!
//! ## Why this exists
//!
//! A `Serializable` actor message that crosses a process boundary cannot be
//! transmitted as its in-memory representation: a `string` field is a pointer
//! to a header-aware refcounted C-string buffer, a nested record is an inline
//! struct that itself contains such pointers, and an `enum` is a tag plus an
//! opaque payload buffer holding the active variant's fields. Shipping those
//! raw bytes across a process boundary makes the receiver dereference pointers
//! that belong to the *sender's* address space — the documented crash is
//! `free_cstring: C-string header sentinel missing` when the receiving actor's
//! handler touches such a field.
//!
//! The body codec that turns such a value into portable bytes is CBOR through
//! the `codec` event ABI: codegen emits, per cross-node message type, an
//! encode / decode adapter pair that walks the value's layout *in codegen* (the
//! single source of truth for field order and offsets) and drives the
//! `hew_ser_*` / `hew_de_*` events that `hew-codec` writes and reads.
//!
//! ## What this module is
//!
//! The registry maps each actor type's local dispatch index to its portable
//! declaration and value codecs. An inbound frame resolves its dotted
//! declaration within the target actor type, then uses that receiver's local index.
//! Registration stores codegen-emitted adapter pointers; `hew-codec` remains
//! the authority for payload bytes.
//!
//! ## Ownership across the boundary
//!
//! - A serialize thunk returns a sized-block-allocator byte buffer the runtime owns;
//!   the runtime copies those bytes into the envelope and frees the buffer with
//!   `hew_ser_free_bytes`.
//! - A deserialize thunk borrows the envelope bytes (no copy) and returns a
//!   freshly allocated value the receiving node owns (e.g. a `string` field
//!   becomes a freshly allocated C-string buffer). A malformed or truncated
//!   frame fails closed (the thunk returns null) rather than fabricating a value.

use std::os::raw::c_void;
use std::sync::{Arc, Mutex};

/// Free a buffer returned by a serialize adapter (`hew_ser_finish_raw`).
///
/// # Safety
/// `ptr` must be null or a buffer from `hew_ser_finish_raw`.
#[no_mangle]
pub unsafe extern "C" fn hew_ser_free_bytes(ptr: *mut u8) {
    if !ptr.is_null() {
        // SAFETY: ptr came from the sized-block allocator in hew_ser_finish_raw.
        unsafe { crate::mem::buf_free(ptr.cast::<c_void>()) };
    }
}

/// C-ABI signature of a codegen-emitted deserialize thunk: it borrows the wire
/// bytes, returns a sized-block-allocator reconstructed value the caller owns, and
/// writes the value's in-memory struct byte size to `*out_struct_size` (which
/// differs from the wire length, so the runtime can hand the mailbox / ask path
/// the correct byte count).
pub type DeserializeThunk =
    unsafe extern "C" fn(data: *const u8, len: usize, out_struct_size: *mut usize) -> *mut c_void;

/// C-ABI signature of a codegen-emitted serialize thunk: it reads the value at
/// `value_ptr` and returns a sized-block-allocator byte buffer (length via `out_len`)
/// the caller owns (free with `hew_ser_free_bytes`).
pub type SerializeThunk =
    unsafe extern "C" fn(value_ptr: *const c_void, out_len: *mut usize) -> *mut u8;

/// C-ABI signature of a codegen-emitted destructor: it releases the owned
/// fields of a value in place, leaving its storage to the caller.
pub type DropThunk = unsafe extern "C" fn(value: *mut c_void);

/// One registered value codec: its two directions, the destructor for a value
/// the runtime holds but never delivers, and the value's in-memory size.
#[derive(Clone)]
pub(crate) struct CodecData {
    pub(crate) declaration: Arc<str>,
    /// Request entries bind the dispatch to its concrete service graph.
    pub(crate) contract: Option<Arc<hew_codec::contract::Contract>>,
    pub(crate) serialize: SerializeThunk,
    pub(crate) deserialize: DeserializeThunk,
    pub(crate) drop: Option<DropThunk>,
    pub(crate) size: usize,
    pub(crate) layout: *const hew_cabi::value::HewValueLayout,
}

// SAFETY: registry protection and explicit unregister retain immutable metadata;
// callable snapshots additionally retain their defining generation.
unsafe impl Send for CodecData {}
// SAFETY: the same immutable metadata contract permits shared reads.
unsafe impl Sync for CodecData {}

/// A usable codec snapshot always owns an independent defining-code root.
#[derive(Clone)]
pub(crate) struct ThunkPair {
    data: CodecData,
    _code: crate::code_owner::CodeRoot,
}

impl std::ops::Deref for ThunkPair {
    type Target = CodecData;
    fn deref(&self) -> &Self::Target {
        &self.data
    }
}

impl CodecData {
    /// Registry protection keeps metadata valid through fallible admission.
    fn retain(&self) -> Option<ThunkPair> {
        // SAFETY: the registry entry remains protected until acquisition returns.
        let slot =
            unsafe { self.layout.as_ref() }.map_or(std::ptr::null(), |layout| layout.code_owner);
        // SAFETY: the loader unregisters this entry before dropping its node.
        let code = unsafe { crate::code_owner::CodeRoot::try_acquire(slot) }?;
        Some(ThunkPair {
            data: self.clone(),
            _code: code,
        })
    }

    /// Codegen shares these adapters only within one concrete actor type;
    /// interceptor variants share them, distinct generic substitutions do not.
    pub(crate) fn same_codec(&self, other: &Self) -> bool {
        self.contract == other.contract
            && self.declaration == other.declaration
            && self.serialize as usize == other.serialize as usize
            && self.deserialize as usize == other.deserialize as usize
            && self.drop.map(|drop| drop as usize) == other.drop.map(|drop| drop as usize)
            && self.size == other.size
    }
}

/// Local codec key. Neither the dispatch address nor index crosses the wire.
#[derive(Clone, Copy, PartialEq, Eq)]
struct CodecKey {
    dispatch: usize,
    msg_type: i32,
}

impl CodecKey {
    fn new(dispatch: *const c_void, msg_type: i32) -> Self {
        Self {
            dispatch: dispatch as usize,
            msg_type,
        }
    }
}

static THUNK_REGISTRY: Mutex<Vec<(CodecKey, CodecData)>> = Mutex::new(Vec::new());

/// Register the request codec and canonical declaration for one local handler.
/// Re-registration must agree on declaration, layout and adapters.
///
/// # Panics
/// Panics on invalid UTF-8 or conflicting codec registration.
///
/// # Safety
/// The thunks must match the declared ABI. `declaration` must be valid, static,
/// NUL-terminated UTF-8. `dispatch` is an opaque key, never dereferenced.
/// The first request for a distributed dispatch lends its descriptor in
/// `data` for `len` bytes. Subsequent requests and local codecs pass null/0.
#[no_mangle]
pub unsafe extern "C" fn hew_xnode_register_codec(
    dispatch: *const c_void,
    msg_type: i32,
    declaration: *const std::ffi::c_char,
    serialize: SerializeThunk,
    deserialize: DeserializeThunk,
    drop: Option<DropThunk>,
    size: usize,
    layout: *const hew_cabi::value::HewValueLayout,
    data: *const u8,
    len: usize,
) {
    let contract = (len != 0).then(|| {
        // SAFETY: generated registration lends the descriptor for this call.
        let bytes = unsafe { std::slice::from_raw_parts(data, len) };
        Arc::new(
            hew_codec::contract::Contract::decode(bytes)
                .expect("invalid compiler service contract"),
        )
    });
    register_codec_into(
        &THUNK_REGISTRY,
        "request",
        dispatch,
        msg_type,
        CodecData {
            contract,
            // SAFETY: codegen supplies a static NUL-terminated UTF-8 declaration.
            declaration: unsafe { std::ffi::CStr::from_ptr(declaration) }
                .to_str()
                .expect("wire declaration is UTF-8")
                .into(),
            serialize,
            deserialize,
            drop,
            size,
            layout,
        },
    );
}

/// Replies use the same local request key; their declaration agrees with the request.
static REPLY_REGISTRY: Mutex<Vec<(CodecKey, CodecData)>> = Mutex::new(Vec::new());

/// Register the reply serialize/deserialize thunk pair for an ask, keyed by
/// `(dispatch, request msg_type)`. Same fail-closed collision guard as
/// `hew_xnode_register_codec`.
///
/// # Panics
/// Panics on invalid UTF-8 or conflicting codec registration.
///
/// # Safety
/// `serialize` / `deserialize` must be valid codegen-emitted reply-type thunks.
/// `dispatch` is an opaque key (never dereferenced). `declaration` must be valid,
/// static, NUL-terminated UTF-8.
#[no_mangle]
pub unsafe extern "C" fn hew_xnode_register_reply_codec(
    dispatch: *const c_void,
    msg_type: i32,
    declaration: *const std::ffi::c_char,
    serialize: SerializeThunk,
    deserialize: DeserializeThunk,
    drop: Option<DropThunk>,
    size: usize,
    layout: *const hew_cabi::value::HewValueLayout,
) {
    register_codec_into(
        &REPLY_REGISTRY,
        "reply",
        dispatch,
        msg_type,
        CodecData {
            contract: None,
            // SAFETY: codegen supplies a static NUL-terminated UTF-8 declaration.
            declaration: unsafe { std::ffi::CStr::from_ptr(declaration) }
                .to_str()
                .expect("wire declaration is UTF-8")
                .into(),
            serialize,
            deserialize,
            drop,
            size,
            layout,
        },
    );
}

/// Shared register body for both registries. On a same-key re-registration with
/// DIFFERENT thunk addresses, fail closed in EVERY build mode: abort the process
/// rather than silently overwrite (which would re-open the cross-node
/// type-confusion in release). With the `(dispatch, msg_type)` key this branch
/// is unreachable by construction — it guards an invariant, it is not a live
/// recovery path.
fn register_codec_into(
    registry: &Mutex<Vec<(CodecKey, CodecData)>>,
    which: &str,
    dispatch: *const c_void,
    msg_type: i32,
    mut codec: CodecData,
) {
    let key = CodecKey::new(dispatch, msg_type);
    let Ok(mut reg) = registry.lock() else {
        return;
    };
    if which == "request" {
        if let Some(shared) = reg.iter().find_map(|(other, entry)| {
            entry
                .contract
                .as_ref()
                .filter(|_| other.dispatch == key.dispatch)
        }) {
            assert!(
                codec.contract.as_ref().is_none_or(|graph| graph == shared),
                "conflicting service contracts for one dispatch"
            );
            codec.contract = Some(Arc::clone(shared));
        }
        if let Some(contract) = &codec.contract {
            assert!(
                contract.operations.contains_key(codec.declaration.as_ref()),
                "codec declaration missing from service contract"
            );
        }
    }
    if let Some(slot) = reg.iter_mut().find(|(k, _)| *k == key) {
        let same = slot.1.same_codec(&codec);
        // Fail closed in release AND debug: a TRUE collision on the full
        // `(dispatch, msg_type)` key means two distinct codecs claim the same
        // actor-type + discriminant — an unrecoverable wire-routing ambiguity.
        // Refuse rather than pick one and silently mis-route. Identical
        // re-registration (a duplicated ctor) passes the assert and is a no-op.
        assert!(
            same,
            "hew_xnode_register_codec ({which}): collision on dispatch={:#x} \
             msg_type={msg_type} — two distinct codecs share one \
             (actor-type, msg_type) key; cross-node routing is ambiguous",
            key.dispatch
        );
    } else {
        assert!(
            !reg.iter()
                .any(|(existing, registered)| existing.dispatch == key.dispatch
                    && registered.declaration == codec.declaration),
            "two local handlers claim one wire declaration"
        );
        reg.push((key, codec));
    }
}

// KEEP(wasm32): this is the live cross-node actor wire codec. `pub mod
// xnode_serial` is unconditional in lib.rs while its only consumer,
// `pub mod hew_node`, is `#[cfg(not(target_arch = "wasm32"))]`, so a wasm32
// build — which compiles no cross-node transport — is the one place these
// entry points have no caller. On native every remote actor send or ask
// reaches them, and the fail-closed rule of the wire-format doctrine (no
// registered codec means the send is refused) is enforced here.
//
// The four `lookup_*` resolvers below are the codec-key layer those entry
// points call, so they stay reachable without an allow of their own.

/// The complete request codec for `(dispatch, msg_type)`, if registered.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn lookup_request(dispatch: *const c_void, msg_type: i32) -> Option<ThunkPair> {
    let key = CodecKey::new(dispatch, msg_type);
    let reg = THUNK_REGISTRY.lock().ok()?;
    reg.iter()
        .find(|(k, _)| *k == key)
        .and_then(|(_, codec)| codec.retain())
}

/// Resolve a portable handler declaration to this actor type's local dispatch index.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn local_message(dispatch: *const c_void, declaration: &str) -> Option<i32> {
    THUNK_REGISTRY
        .lock()
        .ok()?
        .iter()
        .find(|(key, codec)| {
            key.dispatch == dispatch as usize && codec.declaration.as_ref() == declaration
        })
        .map(|(key, _)| key.msg_type)
}

/// Resolve a local projection against the actor's registered dispatch. An
/// interface can ask for fewer operations than the actor implements. Always
/// publish the provider's actual shapes for those operations.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn local_contract(
    dispatch: *const c_void,
    requested: hew_codec::contract::Contract,
) -> Option<hew_codec::contract::Contract> {
    use hew_codec::contract::Comparison;
    let mut selected: Option<Arc<hew_codec::contract::Contract>> = None;
    for declaration in requested.operations.keys() {
        let message = local_message(dispatch, declaration)?;
        let request = lookup_request(dispatch, message)?;
        let reply = lookup_reply(dispatch, message)?;
        let provider = request.contract.as_ref()?;
        if reply.declaration != request.declaration
            || selected
                .as_ref()
                .is_some_and(|prior| !Arc::ptr_eq(prior, provider))
        {
            return None;
        }
        selected = Some(Arc::clone(provider));
    }
    let provider = selected?;
    if *provider == requested {
        return Some(requested);
    }
    provider.compare(&requested, Comparison::Admission).ok()?;
    Some(provider.projection(&requested))
}

/// The complete reply codec for `(dispatch, request msg_type)`, if registered.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn lookup_reply(dispatch: *const c_void, msg_type: i32) -> Option<ThunkPair> {
    let key = CodecKey::new(dispatch, msg_type);
    let reg = REPLY_REGISTRY.lock().ok()?;
    reg.iter()
        .find(|(k, _)| *k == key)
        .and_then(|(_, codec)| codec.retain())
}

/// Decode an ask REPLY wire payload (keyed by `(dispatch, request msg_type)`)
/// into a freshly reconstructed reply value + its in-memory struct size. Returns
/// `(null, 0)` if no reply codec is registered or the decode fails.
///
/// # Safety
/// `data` must be valid for `len` bytes (or null when `len == 0`).
// KEEP(wasm32): see the codec note above; caller is hew_node.rs.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn decode_reply(
    dispatch: *const c_void,
    msg_type: i32,
    data: *const u8,
    len: usize,
) -> (*mut c_void, usize) {
    let Some(codec) = lookup_reply(dispatch, msg_type) else {
        return (std::ptr::null_mut(), 0);
    };
    let mut struct_size: usize = 0;
    // SAFETY: thunk is a valid codegen-emitted reply deserialize thunk.
    let value = unsafe { (codec.deserialize)(data, len, &raw mut struct_size) };
    (value, struct_size)
}

/// Encode a cross-node REQUEST/tell payload value (keyed by `(dispatch,
/// msg_type)`) into a freshly `malloc`'d byte buffer (length via `out_len`).
/// Returns null + `*out_len = 0` if no codec is registered (fail-closed: the
/// send path then refuses to transmit raw bytes).
///
/// # Safety
/// `value_ptr` must point to a valid value of the message type for `msg_type`;
/// `out_len` must be a valid writable pointer.
// KEEP(wasm32): see the codec note above; caller is hew_node.rs.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) unsafe fn encode_payload(
    dispatch: *const c_void,
    msg_type: i32,
    value_ptr: *const c_void,
    out_len: *mut usize,
) -> *mut u8 {
    let Some(codec) = lookup_request(dispatch, msg_type) else {
        if !out_len.is_null() {
            // SAFETY: out_len validated non-null.
            unsafe { *out_len = 0 };
        }
        return std::ptr::null_mut();
    };
    // SAFETY: thunk is a valid codegen-emitted serialize thunk.
    unsafe { (codec.serialize)(value_ptr, out_len) }
}

/// Remove one retiring live module's metadata before its image can unload.
/// # Safety
/// `owner` is the live module slot. Its loader has closed registry acquisitions
/// and retains the image until this unregister call has completed.
#[no_mangle]
pub unsafe extern "C" fn hew_xnode_unregister_code(owner: *const hew_cabi::code::HewCodeLeaseSlot) {
    if owner.is_null() {
        return;
    }
    #[cfg(not(target_arch = "wasm32"))]
    crate::call_metadata::unregister_code(owner);
    for registry in [&THUNK_REGISTRY, &REPLY_REGISTRY] {
        let mut entries = registry
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        entries.retain(|(_, codec)| {
            // SAFETY: all registry entries remain valid until their explicit unregister.
            unsafe { codec.layout.as_ref() }.is_none_or(|layout| layout.code_owner != owner)
        });
    }
}

#[cfg(any(test, feature = "fuzzing"))]
pub(crate) fn service_contract(name: &str) -> hew_codec::contract::Contract {
    use hew_codec::contract::{Contract, Shape, Signature};
    Contract::single(
        name,
        Signature {
            arguments: vec![],
            request: vec![],
            reply: "unit".into(),
            fails: false,
        },
        [("unit".into(), Shape::Unit)].into(),
    )
    .unwrap()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::ffi::CString;
    use std::os::raw::c_char;

    // ── Cross-node codec collision repro ────────────────────────────────────
    //
    // Two distinct actor TYPES whose single-field handlers SipHash-collide on
    // the low 32 bits of `msg_type` must each route to their OWN codec. The
    // registry key is `(dispatch_ptr, msg_type)`: the per-actor-type dispatch
    // function pointer disambiguates colliding `msg_type` integers. A frame for
    // actor B can only ever select B's codec; A's codec is keyed under A's
    // dispatch pointer and is unreachable from B's declaration. Without the
    // dispatch key the second
    // registration overwrites the first, so one actor's frames are silently
    // decoded by the other actor's codec — remote type-confusion.
    //
    // The two codecs reconstruct DIFFERENT owned-field layouts (codec A: a bare
    // `i64`; codec B: an owned `string`) so the wrong-codec selection is a
    // genuine type confusion (an i64 read as a string length+pointer, or a
    // string's bytes read as an i64), not a size coincidence.

    /// Two distinct dispatch-pointer stand-ins for actor types A and B. The real
    /// key is `__hew_actor_dispatch_<ActorType>`'s address; in the unit test any
    /// two distinct stable addresses model two distinct actor types.
    static DISPATCH_A: u8 = 0;
    static DISPATCH_B: u8 = 0;

    fn dispatch_a() -> *const c_void {
        std::ptr::addr_of!(DISPATCH_A).cast()
    }
    fn dispatch_b() -> *const c_void {
        std::ptr::addr_of!(DISPATCH_B).cast()
    }

    /// Codec A serialize: encode a single `i64` field.
    unsafe extern "C" fn ser_a(value_ptr: *const c_void, out_len: *mut usize) -> *mut u8 {
        // SAFETY: the test passes a pointer to an i64.
        let v = unsafe { *value_ptr.cast::<i64>() };
        let buf = crate::codec::hew_ser_new(0);
        // SAFETY: buf is a live sink.
        unsafe { crate::codec::hew_ser_i64(buf, v) };
        // SAFETY: buf consumed; out_len writable.
        unsafe { crate::codec::hew_ser_finish_raw(buf, out_len) }
    }

    #[test]
    fn code_owner_codec_snapshot_survives_unregister() {
        use hew_cabi::code::{HewCodeLease, HewCodeLeaseSlot};
        use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};
        use std::sync::atomic::{AtomicUsize, Ordering};

        unsafe extern "C" fn retain(context: *const c_void) {
            // SAFETY: the test counter outlives registry entries and snapshots.
            unsafe { &*context.cast::<AtomicUsize>() }.fetch_add(1, Ordering::SeqCst);
        }
        unsafe extern "C" fn release(context: *const c_void) {
            // SAFETY: the test counter outlives registry entries and snapshots.
            unsafe { &*context.cast::<AtomicUsize>() }.fetch_sub(1, Ordering::SeqCst);
        }
        unsafe extern "C" fn admit(context: *const c_void) -> bool {
            // SAFETY: forwarded lifetime contract; this fixture admits lookups.
            unsafe { retain(context) };
            true
        }
        let roots = AtomicUsize::new(0);
        let lease = HewCodeLease {
            context: (&raw const roots).cast(),
            retain,
            release,
            try_retain: Some(admit),
        };
        let owner = HewCodeLeaseSlot {
            lease: &raw const lease,
        };
        let layout = HewValueLayout {
            size: size_of::<i64>(),
            align: align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: &raw const owner,
            managed: std::ptr::null(),
        };
        let live = service_contract("tests.Live.run").encode().unwrap();
        // SAFETY: all metadata remains live until unregister and snapshot release.
        unsafe {
            crate::call_metadata::hew_meta_register(
                73,
                42,
                crate::call_metadata::decode_i64_fixture,
                &raw const layout,
            );
            hew_xnode_register_codec(
                dispatch_a(),
                73,
                c"tests.Live.run".as_ptr(),
                ser_a,
                de_a,
                None,
                size_of::<i64>(),
                &raw const layout,
                live.as_ptr(),
                live.len(),
            );
        };
        let malformed =
            crate::call_metadata::Metadata::from_entries(&[crate::call_metadata::Entry {
                key: 73,
                schema: 42,
                bytes: &[0x61, b'x'],
            }])
            .unwrap();
        assert!(!malformed.compatible());
        assert_eq!(roots.load(Ordering::SeqCst), 0);
        let codec = lookup_request(dispatch_a(), 73).unwrap();
        assert_eq!(roots.load(Ordering::SeqCst), 1);
        // SAFETY: the fixture retains metadata while unregister removes it.
        unsafe { hew_xnode_unregister_code(&raw const owner) };
        assert!(malformed.compatible(), "the retired key is now unknown");
        assert!(lookup_request(dispatch_a(), 73).is_none());
        let value = 731_i64;
        let mut len = 0;
        // SAFETY: the admitted snapshot retains its executable callbacks.
        let bytes = unsafe { (codec.serialize)((&raw const value).cast(), &raw mut len) };
        let mut size = 0;
        // SAFETY: serialize returned valid bytes and the snapshot remains rooted.
        let decoded = unsafe { (codec.deserialize)(bytes, len, &raw mut size) };
        // SAFETY: this codec returns a sized-block i64 slot.
        assert_eq!(unsafe { *decoded.cast::<i64>() }, value);
        assert_eq!(size, size_of::<i64>());
        // SAFETY: release each allocator-owned buffer once.
        unsafe {
            hew_ser_free_bytes(bytes);
            crate::mem::buf_free(decoded);
        }
        drop(codec);
        assert_eq!(roots.load(Ordering::SeqCst), 0);
    }

    /// Codec A deserialize: reconstruct a single `i64` into a sized-block slot.
    unsafe extern "C" fn de_a(
        data: *const u8,
        len: usize,
        out_struct_size: *mut usize,
    ) -> *mut c_void {
        // SAFETY: data valid for len bytes (test contract).
        let reader = unsafe { crate::codec::hew_de_new_raw(0, data, len) };
        // SAFETY: reader live.
        let v = unsafe { crate::codec::hew_de_int(reader, 64, 1) };
        // SAFETY: reader live.
        let failed = unsafe { crate::codec::hew_de_failed(reader) };
        // SAFETY: reader live, consumed here.
        unsafe { crate::codec::hew_de_free(reader) };
        if failed != 0 {
            return std::ptr::null_mut();
        }
        // SAFETY: malloc for an i64 slot.
        let slot = crate::mem::buf_try_alloc(std::mem::size_of::<i64>()).cast::<i64>();
        if slot.is_null() {
            return std::ptr::null_mut();
        }
        // SAFETY: slot is a fresh i64.
        unsafe { *slot = v };
        if !out_struct_size.is_null() {
            // SAFETY: out_struct_size writable.
            unsafe { *out_struct_size = std::mem::size_of::<i64>() };
        }
        slot.cast()
    }

    /// Codec B serialize: encode a single owned `string` field.
    unsafe extern "C" fn ser_b(value_ptr: *const c_void, out_len: *mut usize) -> *mut u8 {
        // SAFETY: the test passes a pointer to a `*const c_char`.
        let s = unsafe { *value_ptr.cast::<*const c_char>() };
        // SAFETY: s is a valid C string.
        let text = unsafe { core::ffi::CStr::from_ptr(s) }
            .to_str()
            .unwrap_or_default();
        let managed = hew_cabi::string::string_from_str(text);
        let buf = crate::codec::hew_ser_new(0);
        // SAFETY: buf live; managed is a live string.
        unsafe { crate::codec::hew_ser_str(buf, managed) };
        // SAFETY: the test owns the managed string.
        unsafe { crate::string::hew_string_drop(managed) };
        // SAFETY: buf consumed; out_len writable.
        unsafe { crate::codec::hew_ser_finish_raw(buf, out_len) }
    }

    /// Codec B deserialize: reconstruct an owned `string` into a sized-block slot
    /// holding the owned `*mut c_char` (owned-field layout differs from A).
    unsafe extern "C" fn de_b(
        data: *const u8,
        len: usize,
        out_struct_size: *mut usize,
    ) -> *mut c_void {
        // SAFETY: data valid for len bytes (test contract).
        let reader = unsafe { crate::codec::hew_de_new_raw(0, data, len) };
        // SAFETY: reader live.
        let managed = unsafe { crate::codec::hew_de_str(reader) };
        // SAFETY: reader live.
        let failed = unsafe { crate::codec::hew_de_failed(reader) };
        // SAFETY: reader live, consumed here.
        unsafe { crate::codec::hew_de_free(reader) };
        if failed != 0 {
            return std::ptr::null_mut();
        }
        // SAFETY: the reader handed back a live managed string.
        let text = unsafe { hew_cabi::string::string_as_str(managed) }.to_owned();
        // SAFETY: the test owns the managed string.
        unsafe { crate::string::hew_string_drop(managed) };
        // SAFETY: text is valid for its length.
        let s = unsafe { hew_cabi::cabi::malloc_cstring(text.as_ptr(), text.len()) };
        // SAFETY: malloc for a `*mut c_char` slot.
        let slot =
            crate::mem::buf_try_alloc(std::mem::size_of::<*mut c_char>()).cast::<*mut c_char>();
        if slot.is_null() {
            // SAFETY: reclaim the owned string on alloc failure.
            unsafe { crate::cabi::free_cstring(s) };
            return std::ptr::null_mut();
        }
        // SAFETY: slot is a fresh owned-pointer slot.
        unsafe { *slot = s };
        if !out_struct_size.is_null() {
            // SAFETY: out_struct_size writable.
            unsafe { *out_struct_size = std::mem::size_of::<*mut c_char>() };
        }
        slot.cast()
    }

    /// Encode an i64 the way actor A's send path would (codec A serialize).
    fn encode_with_a(value: i64) -> Vec<u8> {
        let mut len = 0usize;
        // SAFETY: ser_a reads the i64 we point at; out_len writable.
        let bytes = unsafe { ser_a(std::ptr::addr_of!(value).cast(), &raw mut len) };
        assert!(!bytes.is_null());
        // SAFETY: bytes valid for len.
        let v = unsafe { std::slice::from_raw_parts(bytes, len) }.to_vec();
        // SAFETY: bytes came from hew_ser_finish_raw.
        unsafe { hew_ser_free_bytes(bytes) };
        v
    }

    /// Encode a string the way actor B's send path would (codec B serialize).
    fn encode_with_b(value: &str) -> Vec<u8> {
        let cstr = CString::new(value).unwrap();
        let ptr = cstr.as_ptr();
        let mut len = 0usize;
        // SAFETY: ser_b reads the `*const c_char` we point at; out_len writable.
        let bytes = unsafe { ser_b(std::ptr::addr_of!(ptr).cast(), &raw mut len) };
        assert!(!bytes.is_null());
        // SAFETY: bytes valid for len.
        let v = unsafe { std::slice::from_raw_parts(bytes, len) }.to_vec();
        // SAFETY: bytes came from hew_ser_finish_raw.
        unsafe { hew_ser_free_bytes(bytes) };
        v
    }

    #[test]
    fn one_descriptor_serves_every_request_on_the_dispatch() {
        static DISPATCH: u8 = 0;
        let dispatch = std::ptr::addr_of!(DISPATCH).cast();
        let mut graph = service_contract("tests.Shared.first");
        graph
            .extend(service_contract("tests.Shared.second"))
            .unwrap();
        let bytes = graph.encode().unwrap();
        // SAFETY: both adapters use i64 slots and static declarations. The
        // first request lends the graph, the second supplies no descriptor.
        unsafe {
            hew_xnode_register_codec(
                dispatch,
                0,
                c"tests.Shared.first".as_ptr(),
                ser_a,
                de_a,
                None,
                8,
                std::ptr::null(),
                bytes.as_ptr(),
                bytes.len(),
            );
            hew_xnode_register_codec(
                dispatch,
                1,
                c"tests.Shared.second".as_ptr(),
                ser_a,
                de_a,
                None,
                8,
                std::ptr::null(),
                std::ptr::null(),
                0,
            );
        }
        let first = lookup_request(dispatch, 0).unwrap();
        let second = lookup_request(dispatch, 1).unwrap();
        assert!(Arc::ptr_eq(
            first.contract.as_ref().unwrap(),
            second.contract.as_ref().unwrap()
        ));
    }

    #[test]
    fn colliding_actors_route_to_own_codec() {
        // Both actors share one SipHash-colliding msg_type.
        const COLLIDING_MSG_TYPE: i32 = 0x5151_5151;

        let alpha = service_contract("tests.Alpha.handle").encode().unwrap();
        let beta = service_contract("tests.Beta.handle").encode().unwrap();
        // SAFETY: register two distinct codecs under the SAME msg_type but
        // DIFFERENT dispatch keys (modeling two distinct actor types).
        unsafe {
            hew_xnode_register_codec(
                dispatch_a(),
                COLLIDING_MSG_TYPE,
                c"tests.Alpha.handle".as_ptr(),
                ser_a,
                de_a,
                None,
                8,
                core::ptr::null(),
                alpha.as_ptr(),
                alpha.len(),
            );
            hew_xnode_register_codec(
                dispatch_b(),
                COLLIDING_MSG_TYPE,
                c"tests.Beta.handle".as_ptr(),
                ser_b,
                de_b,
                None,
                8,
                core::ptr::null(),
                beta.as_ptr(),
                beta.len(),
            );
        }

        // Actor A's frame (an i64) must decode under A's codec to the i64 value.
        let a_bytes = encode_with_a(-987_654_321);
        // SAFETY: decode against A's dispatch key; bytes valid for their length.
        let codec = lookup_request(dispatch_a(), COLLIDING_MSG_TYPE).expect("registered codec");
        let mut a_size = 0;
        // SAFETY: the registered thunk borrows the frame bytes for this decode.
        let a_val =
            unsafe { (codec.deserialize)(a_bytes.as_ptr(), a_bytes.len(), &raw mut a_size) };
        assert!(
            !a_val.is_null(),
            "actor A's frame must route to A's codec, not be lost to B's registration"
        );
        // SAFETY: a_val is a sized-block i64 slot from de_a.
        let a_decoded = unsafe { *a_val.cast::<i64>() };
        assert_eq!(a_size, std::mem::size_of::<i64>());
        assert_eq!(
            a_decoded, -987_654_321,
            "actor A's i64 must decode correctly under A's codec"
        );
        // SAFETY: a_val came from de_a (sized-block allocation of an i64 slot).
        unsafe { crate::mem::buf_free(a_val) };

        // Actor B's frame (a string) must decode under B's codec to the string.
        let b_bytes = encode_with_b("collision-payload");
        // SAFETY: decode against B's dispatch key; bytes valid for their length.
        let codec = lookup_request(dispatch_b(), COLLIDING_MSG_TYPE).expect("registered codec");
        let mut b_size = 0;
        // SAFETY: the registered thunk borrows the frame bytes for this decode.
        let b_val =
            unsafe { (codec.deserialize)(b_bytes.as_ptr(), b_bytes.len(), &raw mut b_size) };
        assert!(
            !b_val.is_null(),
            "actor B's frame must route to B's codec, not A's (type-confusion)"
        );
        // SAFETY: b_val is a sized-block `*mut c_char` slot from de_b.
        let b_str_ptr = unsafe { *b_val.cast::<*mut c_char>() };
        assert_eq!(b_size, std::mem::size_of::<*mut c_char>());
        // SAFETY: b_str_ptr is an owned C string from de_b.
        let b_decoded = unsafe { std::ffi::CStr::from_ptr(b_str_ptr) }
            .to_str()
            .unwrap()
            .to_owned();
        assert_eq!(
            b_decoded, "collision-payload",
            "actor B's string must decode correctly under B's codec, not be \
             reinterpreted by A's i64 codec"
        );
        // SAFETY: b_str_ptr is an owned string; b_val is its sized-block slot.
        unsafe {
            crate::cabi::free_cstring(b_str_ptr);
            crate::mem::buf_free(b_val);
        }
    }
}
