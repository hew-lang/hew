//! Immutable, schema-tagged wire values carried by one actor delivery.
//! The compiler supplies the lexical snapshot explicitly at each send.
//! Incoming metadata is visible only through the interceptor's request.

use crate::bytes::BytesTriple;
use crate::coro_state::HewCoroState;
use crate::internal::types::{HEW_TRAP_HEAP_EXCEEDED, HEW_TRAP_METADATA_LIMIT};
use crate::tracing::HewTraceContext;
#[cfg(not(target_arch = "wasm32"))]
use crate::util::RwLockExt;
use std::ffi::c_void;

type Decoder =
    unsafe extern "C" fn(*mut c_void, *mut c_void, *mut *mut crate::fault::HewFault) -> i32;

// Multiple live generations can consume the same declaration. Keep their
// checked walks separate so retiring one never invalidates another's code.
#[cfg(not(target_arch = "wasm32"))]
#[derive(Clone, Copy)]
struct Schema {
    fingerprint: u64,
    decode: Decoder,
    layout: hew_cabi::value::HewValueLayout,
}

#[cfg(not(target_arch = "wasm32"))]
static SCHEMAS: std::sync::RwLock<std::collections::BTreeMap<u64, Vec<Schema>>> =
    std::sync::RwLock::new(std::collections::BTreeMap::new());

/// Publish the canonical declaration and wire schema before admitting calls.
///
/// # Panics
/// Conflicting module declarations cannot safely exchange metadata.
///
/// # Safety
/// The synchronous decoder and value layout must describe the same wire type.
/// Their code is static or retained until `hew_xnode_unregister_code`.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_meta_register(
    key: u64,
    schema: u64,
    decode: unsafe extern "C" fn(*mut c_void, *mut c_void, *mut *mut crate::fault::HewFault) -> i32,
    layout: *const hew_cabi::value::HewValueLayout,
) {
    // SAFETY: the compiler lends the descriptor through this registration.
    let layout = unsafe { *layout };
    let mut registry = SCHEMAS.write_or_recover();
    let readers = registry.entry(key).or_default();
    assert!(
        readers.iter().all(|reader| reader.fingerprint == schema),
        "incompatible wire schemas for the same metadata key"
    );
    if !readers
        .iter()
        .any(|reader| reader.layout.code_owner == layout.code_owner)
    {
        readers.push(Schema {
            fingerprint: schema,
            decode,
            layout,
        });
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn unregister_code(owner: *const hew_cabi::code::HewCodeLeaseSlot) {
    SCHEMAS.write_or_recover().retain(|_, readers| {
        readers.retain(|reader| reader.layout.code_owner != owner);
        !readers.is_empty()
    });
}

/// An encoded value and its declaration and schema fingerprints.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct Entry<'a> {
    pub(crate) key: u64,
    pub(crate) schema: u64,
    pub(crate) bytes: &'a [u8],
}

impl Entry<'_> {
    /// # Safety
    /// The walk checks its cursor, publishes a complete owner to the caller's
    /// writable slot only on success, and rolls back any partial value.
    unsafe fn decode_into(&self, out: *mut c_void, decode: Decoder) -> bool {
        let mut fault = std::ptr::null_mut();
        // SAFETY: the entry retains the encoded document throughout the walk.
        // The decoder transfers its fault and borrows the reader and slot.
        unsafe {
            let cursor = crate::codec::hew_de_new_raw(0, self.bytes.as_ptr(), self.bytes.len());
            let ok = crate::codec::hew_de_failed(cursor) == 0
                && decode(cursor, out, &raw mut fault) == 0;
            crate::codec::hew_de_free(cursor);
            crate::fault::hew_fault_drop(fault);
            ok
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn compatible(&self) -> bool {
        let registry = SCHEMAS.read_or_recover();
        let Some(readers) = registry.get(&self.key) else {
            // No interceptor in this process consumes the key.
            return true;
        };
        let Some((reader, _code)) = readers.iter().find_map(|reader| {
            // SAFETY: the read lock keeps the slot valid through acquisition.
            let root =
                unsafe { crate::code_owner::CodeRoot::try_acquire(reader.layout.code_owner) }?;
            Some((*reader, root))
        }) else {
            return false;
        };
        drop(registry);
        if self.schema != reader.fingerprint {
            return false;
        }
        let size = reader.layout.size.max(1) as u64;
        let align = reader.layout.align as u64;
        // SAFETY: the registered layout describes this decoder's complete
        // output. The code root covers the walk and synchronous destruction.
        unsafe {
            let slot = crate::mem::hew_alloc(size, align);
            if slot.is_null() {
                return false;
            }
            let valid = self.decode_into(slot.cast(), reader.decode);
            if valid {
                if let Some(release) = reader.layout.drop_fn {
                    release(slot.cast());
                }
            }
            crate::mem::hew_dealloc(slot, size, align);
            valid
        }
    }
}

/// A delivery retains the immutable binding buffer directly. Only binding and
/// wire admission construct buffers. A send, fork or resume just takes a ref.
#[derive(Debug)]
pub(crate) struct Metadata(BytesTriple);

// SAFETY: only sealed bytes are shared. The backing has an atomic refcount
// and no code can mutate it through this private handle.
unsafe impl Send for Metadata {}
// SAFETY: shared access only lends immutable views tied to the owner.
unsafe impl Sync for Metadata {}

impl Default for Metadata {
    fn default() -> Self {
        Self(BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        })
    }
}

impl Clone for Metadata {
    fn clone(&self) -> Self {
        // SAFETY: self retains the sealed backing throughout capture.
        unsafe { Self::from_snapshot(&raw const self.0) }
    }
}

impl Drop for Metadata {
    fn drop(&mut self) {
        // SAFETY: each delivery owns one physical reference. The original
        // lexical binding separately accounts for its source-language owner.
        unsafe { crate::bytes::hew_bytes_drop(self.0.ptr) };
    }
}

impl PartialEq for Metadata {
    fn eq(&self, other: &Self) -> bool {
        self.bytes() == other.bytes()
    }
}

impl Eq for Metadata {}

impl Metadata {
    fn bytes(&self) -> &[u8] {
        // SAFETY: the immutable buffer remains live for this borrow.
        unsafe { crate::codec::bytes_of(&raw const self.0) }
    }

    /// # Safety
    /// A non-null pointer lends an empty slot or a snapshot sealed by
    /// `hew_meta_set`. No user-provided bytes enter this path.
    unsafe fn from_snapshot(snapshot: *const BytesTriple) -> Self {
        // SAFETY: the caller retains the slot through capture.
        let Some(value) = (unsafe { snapshot.as_ref() }) else {
            return Self::default();
        };
        // SAFETY: value is null-backed or owns a live bytes reference.
        unsafe { crate::bytes::hew_bytes_clone_ref(value.ptr) };
        Self(*value)
    }

    /// Private buffer layout: count, then (key, schema, byte length, CBOR)
    /// in key order. The wire codec always transmits triples, never this index.
    fn pack(entries: &[Entry<'_>]) -> Result<Vec<u8>, &'static str> {
        Self::check_bounds(entries)?;
        if entries.is_empty() {
            return Ok(Vec::new());
        }
        let mut bytes =
            Vec::with_capacity(4 + entries.iter().map(|e| 20 + e.bytes.len()).sum::<usize>());
        bytes.extend_from_slice(&u32::try_from(entries.len()).unwrap().to_le_bytes());
        for entry in entries {
            bytes.extend_from_slice(&entry.key.to_le_bytes());
            bytes.extend_from_slice(&entry.schema.to_le_bytes());
            bytes.extend_from_slice(&u32::try_from(entry.bytes.len()).unwrap().to_le_bytes());
            bytes.extend_from_slice(entry.bytes);
        }
        Ok(bytes)
    }

    pub(crate) fn from_entries(entries: &[Entry<'_>]) -> Result<Self, &'static str> {
        crate::codec::owned_bytes(&Self::pack(entries)?)
            .map(Self)
            .ok_or("metadata exceeds the wire budget")
    }

    pub(crate) fn entries(&self) -> impl ExactSizeIterator<Item = Entry<'_>> {
        fn take<const N: usize>(bytes: &mut &[u8]) -> [u8; N] {
            let (field, rest) = bytes.split_first_chunk().expect("sealed metadata field");
            *bytes = rest;
            *field
        }
        let mut bytes = self.bytes();
        let count = if bytes.is_empty() {
            0
        } else {
            u32::from_le_bytes(take(&mut bytes))
        };
        (0..count).map(move |_| {
            let key = u64::from_le_bytes(take(&mut bytes));
            let schema = u64::from_le_bytes(take(&mut bytes));
            let len = u32::from_le_bytes(take(&mut bytes));
            Entry {
                key,
                schema,
                bytes: bytes.split_off(..len as usize).unwrap(),
            }
        })
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn compatible(&self) -> bool {
        self.entries().all(|entry| entry.compatible())
    }

    fn bind(&self, entry: Entry<'_>) -> Result<Vec<u8>, &'static str> {
        let mut entries: Vec<_> = self.entries().collect();
        match entries.binary_search_by_key(&entry.key, |item| item.key) {
            Ok(i) if entries[i].schema != entry.schema => {
                return Err("incompatible metadata schema")
            }
            Ok(i) => entries[i] = entry,
            Err(i) => entries.insert(i, entry),
        }
        Self::pack(&entries)
    }

    #[cfg(test)]
    pub(crate) fn strong_count(&self) -> u32 {
        assert!(!self.0.ptr.is_null());
        // SAFETY: the test retains a nonempty snapshot while observing it.
        unsafe { crate::bytes::owner_count(self.0.ptr) }
    }
}

/// The sealed message context. Only a service request can carry one.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct DeliveryContext {
    pub(crate) metadata: Metadata,
    pub(crate) trace: HewTraceContext,
}

impl DeliveryContext {
    #[inline]
    pub(crate) fn same_snapshot(&self, other: &Self) -> bool {
        self.metadata.0.ptr == other.metadata.0.ptr
            && self.metadata.0.offset == other.metadata.0.offset
            && self.metadata.0.len == other.metadata.0.len
            && self.trace == other.trace
    }

    pub(crate) fn incoming() -> Self {
        // SAFETY: the installed context is live for this synchronous snapshot.
        unsafe { crate::execution_context::current_context().as_ref() }
            .map_or_else(Self::default, |context| context.incoming.clone())
    }

    /// # Safety
    /// A non-null pointer borrows a private snapshot until capture returns.
    pub(crate) unsafe fn capture(snapshot: *const BytesTriple) -> Self {
        Self {
            // SAFETY: the compiler lends this send site's lexical snapshot.
            metadata: unsafe { Metadata::from_snapshot(snapshot) },
            trace: crate::tracing::for_send(),
        }
    }
}

/// Add or replace one binding, publishing an immutable snapshot only after
/// checking the wire limits and reserving its backing in the caller's budget.
///
/// # Safety
/// `parent` is null or borrows a compiler-owned snapshot. The compiler supplies
/// the exact encode walk for the initialized value in `slot`. The writable
/// `out` receives one owned bytes value on success and is untouched on failure.
#[no_mangle]
pub unsafe extern "C" fn hew_meta_set(
    parent: *const crate::bytes::BytesTriple,
    key: u64,
    schema: u64,
    slot: *const c_void,
    encode: unsafe extern "C" fn(*mut c_void, *const c_void),
    out: *mut crate::bytes::BytesTriple,
) -> i32 {
    let sink = crate::codec::hew_ser_new(0);
    // SAFETY: the walk borrows the complete value and writes one CBOR document.
    let Some(bytes) = (unsafe {
        encode(sink, slot);
        crate::codec::finish_wire(sink)
    }) else {
        return HEW_TRAP_METADATA_LIMIT;
    };
    // SAFETY: the compiler keeps the parent snapshot live through this walk.
    let map = unsafe { Metadata::from_snapshot(parent) };
    let Ok(bytes) = map.bind(Entry {
        key,
        schema,
        bytes: &bytes,
    }) else {
        return HEW_TRAP_METADATA_LIMIT;
    };
    let size = bytes.len() as u64;
    let Ok(reservation) = crate::owned_value_budget::current_owner()
        .map(|owner| owner.reserve_new(size))
        .transpose()
    else {
        return HEW_TRAP_HEAP_EXCEEDED;
    };
    let Some(sealed) = crate::codec::owned_bytes(&bytes) else {
        return HEW_TRAP_HEAP_EXCEEDED;
    };
    if let Some(reservation) = reservation {
        reservation.commit(&[crate::owned_value_budget::ManagedStorage {
            identity: sealed.ptr as usize,
            bytes: size,
        }]);
    }
    // SAFETY: success transfers exactly one initialized bytes owner.
    unsafe { out.write(sealed) };
    0
}

/// Decode a fresh value from the admitted request. Return one only when
/// a complete value was written, zero otherwise.
///
/// # Safety
/// The current interceptor supplies the exact decoder for writable `out`.
/// It checks the cursor and unwinds any partial owner before returning failure.
#[no_mangle]
pub unsafe extern "C" fn hew_meta_get(
    _state: *const HewCoroState,
    key: u64,
    schema: u64,
    out: *mut c_void,
    decode: unsafe extern "C" fn(*mut c_void, *mut c_void, *mut *mut crate::fault::HewFault) -> i32,
) -> i32 {
    let context = DeliveryContext::incoming();
    let Some(entry) = context.metadata.entries().find(|item| item.key == key) else {
        return 0;
    };
    // SAFETY: the caller provides this declaration's walk and output slot.
    i32::from(schema == entry.schema && unsafe { entry.decode_into(out, decode) })
}

/// Copy the incoming trace, independent of the receiving dispatch span.
///
/// # Safety
/// `out` points to one writable trace context.
#[no_mangle]
pub unsafe extern "C" fn hew_call_trace(out: *mut HewTraceContext) {
    // SAFETY: the caller provides a complete output slot.
    unsafe { out.write(DeliveryContext::incoming().trace) };
}

#[cfg(test)]
pub(crate) fn fixture(value: u8) -> DeliveryContext {
    DeliveryContext {
        metadata: Metadata::from_entries(&[Entry {
            key: 1,
            schema: 2,
            bytes: &[value],
        }])
        .unwrap(),
        trace: HewTraceContext {
            trace_id_hi: 9,
            trace_id_lo: 13,
            span_id: 17,
            parent_span_id: 3,
            flags: 0,
        },
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) unsafe extern "C" fn decode_i64_fixture(
    cursor: *mut c_void,
    slot: *mut c_void,
    _fault: *mut *mut crate::fault::HewFault,
) -> i32 {
    // SAFETY: the test registers the signed 64-bit layout with this walk.
    unsafe {
        let value = crate::codec::hew_de_int(cursor, 64, 1);
        let failed = crate::codec::hew_de_failed(cursor);
        if failed == 0 {
            slot.cast::<i64>().write(value);
        }
        failed
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) fn register_i64_fixture(key: u64, schema: u64) {
    let layout = hew_cabi::value::HewValueLayout {
        size: size_of::<i64>(),
        align: align_of::<i64>(),
        ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
        release_flags: 0,
        clone_fn: None,
        drop_fn: None,
        release_start: None,
        code_owner: std::ptr::null(),
        managed: std::ptr::null(),
    };
    // SAFETY: a static walk with a copied, matching plain descriptor.
    unsafe { hew_meta_register(key, schema, decode_i64_fixture, &raw const layout) }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::ptr;

    unsafe extern "C" fn encode_i64(sink: *mut c_void, slot: *const c_void) {
        // SAFETY: the fixture passes a borrowed i64 and live encoder.
        unsafe { crate::codec::hew_ser_i64(sink, *slot.cast::<i64>()) }
    }

    const EMPTY: BytesTriple = BytesTriple {
        ptr: ptr::null_mut(),
        offset: 0,
        len: 0,
    };

    fn bind_i64(parent: &BytesTriple, key: u64, value: i64, out: &mut BytesTriple) -> i32 {
        // SAFETY: the fixture lends a private snapshot and one integer slot.
        unsafe { hew_meta_set(parent, key, 2, (&raw const value).cast(), encode_i64, out) }
    }

    #[test]
    fn lexical_snapshots_preserve_the_parent_and_sealed_absence() {
        let mut outer = EMPTY;
        let mut inner = EMPTY;
        assert_eq!(bind_i64(&EMPTY, 1, 7, &mut outer), 0);
        assert_eq!(bind_i64(&outer, 1, 8, &mut inner), 0);
        // SAFETY: the fixture keeps each private snapshot live through capture.
        unsafe {
            let captured = DeliveryContext::capture(&raw const inner);
            assert_eq!(captured.metadata.strong_count(), 2);
            crate::bytes::hew_bytes_drop(inner.ptr);
            assert_eq!(captured.metadata.strong_count(), 1);
            assert_eq!(captured.metadata, fixture(8).metadata);
            assert_eq!(
                DeliveryContext::capture(&raw const outer).metadata,
                fixture(7).metadata
            );
            assert_eq!(
                DeliveryContext::capture(&EMPTY).metadata,
                Metadata::default()
            );
            assert_eq!(
                DeliveryContext::capture(ptr::null()).metadata,
                Metadata::default()
            );
            crate::bytes::hew_bytes_drop(outer.ptr);
        }
    }

    #[test]
    fn metadata_limit_counts_distinct_keys_after_override() {
        let mut snapshot = EMPTY;
        for key in 0..256 {
            let mut next = EMPTY;
            assert_eq!(bind_i64(&snapshot, key, 7, &mut next), 0);
            // SAFETY: the next snapshot owns its own backing.
            unsafe { crate::bytes::hew_bytes_drop(snapshot.ptr) };
            snapshot = next;
        }
        let mut next = EMPTY;
        assert_eq!(
            bind_i64(&snapshot, 256, 8, &mut next),
            HEW_TRAP_METADATA_LIMIT
        );
        assert!(next.ptr.is_null());
        assert_eq!(bind_i64(&snapshot, 255, 8, &mut next), 0);
        // SAFETY: both successful calls published independently owned snapshots.
        unsafe {
            crate::bytes::hew_bytes_drop(next.ptr);
            crate::bytes::hew_bytes_drop(snapshot.ptr);
        }
    }

    #[test]
    fn metadata_limit_counts_total_encoded_values_after_override() {
        unsafe extern "C" fn encode_bytes(sink: *mut c_void, slot: *const c_void) {
            // SAFETY: the fixture passes borrowed bytes and a live encoder.
            unsafe { crate::codec::hew_ser_bytes(sink, slot.cast()) }
        }
        // CBOR encodes these byte strings with a five-byte length prefix.
        let mut value = crate::codec::owned_bytes(&vec![0; 1_048_576 - 4]).unwrap();
        let mut snapshot = EMPTY;
        let mut next = EMPTY;
        // SAFETY: the fixture lends each private snapshot and one bytes slot.
        unsafe {
            assert_eq!(
                hew_meta_set(
                    ptr::null(),
                    1,
                    2,
                    (&raw const value).cast(),
                    encode_bytes,
                    &raw mut snapshot
                ),
                HEW_TRAP_METADATA_LIMIT
            );
            assert!(snapshot.ptr.is_null());
            value.len -= 1;
            assert_eq!(
                hew_meta_set(
                    ptr::null(),
                    1,
                    2,
                    (&raw const value).cast(),
                    encode_bytes,
                    &raw mut snapshot
                ),
                0
            );
            assert_eq!(
                bind_i64(&snapshot, 2, 7, &mut next),
                HEW_TRAP_METADATA_LIMIT
            );
            assert!(next.ptr.is_null());
            assert_eq!(
                hew_meta_set(
                    &raw const snapshot,
                    1,
                    2,
                    (&raw const value).cast(),
                    encode_bytes,
                    &raw mut next
                ),
                0
            );
            crate::bytes::hew_bytes_drop(next.ptr);
            crate::bytes::hew_bytes_drop(snapshot.ptr);
            crate::bytes::hew_bytes_drop(value.ptr);
        }
    }

    #[test]
    fn binding_reserves_the_snapshot_before_publishing_its_backing() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};
        let _runtime = crate::runtime_test_guard();
        let mut snapshot = EMPTY;
        let small = ValueOwner::new(Some(1));
        with_value_owner(&Some(small.clone()), || {
            assert_eq!(
                bind_i64(&EMPTY, 1, 7, &mut snapshot),
                HEW_TRAP_HEAP_EXCEEDED
            );
            assert!(snapshot.ptr.is_null());
            assert_eq!(small.live_bytes(), 0);
        });
        let owner = ValueOwner::new(Some(256));
        with_value_owner(&Some(owner.clone()), || {
            assert_eq!(bind_i64(&EMPTY, 1, 7, &mut snapshot), 0);
            assert_eq!(owner.live_bytes(), u64::from(snapshot.len));
            // SAFETY: this test owns the one published snapshot.
            unsafe { crate::bytes::hew_bytes_drop_managed(snapshot.ptr) };
            assert_eq!(owner.live_bytes(), 0);
        });
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn declared_wire_schema_rejects_a_mismatched_peer() {
        let key = 0xcafe_f00d;
        let metadata = Metadata::from_entries(&[Entry {
            key,
            schema: 12,
            bytes: &[1],
        }])
        .unwrap();
        register_i64_fixture(key, 13);
        assert!(!metadata.compatible());
        assert!(Metadata::default().compatible());
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn admission_releases_only_successfully_decoded_metadata() {
        use hew_cabi::string::HewString;
        use std::sync::atomic::{AtomicUsize, Ordering};

        static DROPS: AtomicUsize = AtomicUsize::new(0);
        unsafe extern "C" fn decode(
            cursor: *mut c_void,
            slot: *mut c_void,
            _fault: *mut *mut crate::fault::HewFault,
        ) -> i32 {
            // SAFETY: the test registers one owned string slot with this walk.
            unsafe {
                let text = crate::codec::hew_de_str(cursor);
                let failed = crate::codec::hew_de_failed(cursor);
                if failed == 0 {
                    slot.cast::<*mut HewString>().write(text);
                }
                failed
            }
        }
        unsafe extern "C-unwind" fn release(slot: *mut c_void) {
            // SAFETY: a successful walk transfers the decoded string here.
            unsafe { crate::string::hew_string_drop(slot.cast::<*mut HewString>().read()) };
            DROPS.fetch_add(1, Ordering::Relaxed);
        }
        let layout = hew_cabi::value::HewValueLayout {
            size: size_of::<*mut HewString>(),
            align: align_of::<*mut HewString>(),
            ownership_kind: hew_cabi::value::HewTypeOwnershipKind::String,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(release),
            release_start: None,
            code_owner: ptr::null(),
            managed: ptr::null(),
        };
        let mut entry = Entry {
            key: 0x5eed,
            schema: 44,
            bytes: &[0x61, b'x'],
        };
        // SAFETY: registration copies the descriptor with its static callbacks.
        unsafe { hew_meta_register(entry.key, entry.schema, decode, &raw const layout) };
        assert!(entry.compatible());
        assert_eq!(DROPS.load(Ordering::Relaxed), 1);
        entry.bytes = &[1];
        assert!(!entry.compatible());
        assert_eq!(DROPS.load(Ordering::Relaxed), 1);
    }
}
