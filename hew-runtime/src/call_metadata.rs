//! Immutable, schema-tagged wire values carried by one actor delivery.
//! A handler begins with empty outgoing metadata, even when its incoming
//! request is decorated. Forks retain only their creator's outgoing map.

use crate::coro_state::HewCoroState;
use crate::tracing::HewTraceContext;
use std::cell::RefCell;
use std::ffi::c_void;
use std::sync::Arc;

// Module constructors register fingerprints only. No generated pointer or
// code lease survives in this process-wide wire declaration table.
#[cfg(not(target_arch = "wasm32"))]
static SCHEMAS: parking_lot::RwLock<std::collections::BTreeMap<u64, u64>> =
    parking_lot::RwLock::new(std::collections::BTreeMap::new());

/// Publish the canonical declaration and wire schema before admitting calls.
///
/// # Panics
/// Conflicting module declarations cannot safely exchange metadata.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub extern "C" fn hew_meta_register(key: u64, schema: u64) {
    assert_eq!(
        *SCHEMAS.write().entry(key).or_insert(schema),
        schema,
        "incompatible wire schemas for the same metadata key"
    );
}

/// An encoded value and its declaration and schema fingerprints.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct Entry {
    pub(crate) key: u64,
    pub(crate) schema: u64,
    pub(crate) bytes: Arc<[u8]>,
}

/// Entries stay ordered by declaration. Sharing an empty map costs no allocation.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub(crate) struct Metadata(pub(crate) Option<Arc<Vec<Entry>>>);

impl Metadata {
    pub(crate) fn entries(&self) -> &[Entry] {
        self.0.as_deref().map_or(&[], Vec::as_slice)
    }

    /// Ignore keys this process never consumes. A recognized declaration
    /// must use the receiver's schema before its request can reach a mailbox.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn compatible(&self) -> bool {
        if self.0.is_none() {
            return true;
        }
        let schemas = SCHEMAS.read();
        self.entries().iter().all(|entry| {
            schemas
                .get(&entry.key)
                .is_none_or(|schema| *schema == entry.schema)
        })
    }

    fn bind(&mut self, entry: Entry) -> i32 {
        let entries = Arc::make_mut(self.0.get_or_insert_with(Arc::default));
        match entries.binary_search_by_key(&entry.key, |item| item.key) {
            Ok(i) if entries[i].schema != entry.schema => return -1,
            Ok(i) => entries[i] = entry,
            Err(i) => entries.insert(i, entry),
        }
        0
    }
}

/// The sealed message context. Only a service request can carry one.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct DeliveryContext {
    pub(crate) metadata: Metadata,
    pub(crate) trace: HewTraceContext,
}

impl DeliveryContext {
    pub(crate) fn incoming() -> Self {
        // SAFETY: the installed context is live for this synchronous snapshot.
        unsafe { crate::execution_context::current_context().as_ref() }
            .map_or_else(Self::default, |context| context.incoming.clone())
    }

    /// # Safety
    /// A non-null state is retained throughout this snapshot.
    pub(crate) unsafe fn capture(state: *const HewCoroState) -> Self {
        Self {
            // SAFETY: the invoking frame retains its parent until capture returns.
            metadata: unsafe { outgoing(state) },
            trace: crate::tracing::current_context(),
        }
    }
}

// Ordinary host functions without a published invocation use the current
// stack. A parked stack transfers these scopes with the rest of its locals.
thread_local! {
    static HOST: RefCell<Vec<Metadata>> = const { RefCell::new(Vec::new()) };
}

pub(crate) fn take_for_park() -> Vec<Metadata> {
    HOST.take()
}

pub(crate) fn restore_after_park(stack: Vec<Metadata>) {
    HOST.set(stack);
}

/// # Safety
/// A non-null state is a live invocation.
pub(crate) unsafe fn outgoing(state: *const HewCoroState) -> Metadata {
    let state = if state.is_null() {
        crate::turn_poll::published_invocation().cast_const()
    } else {
        state
    };
    // SAFETY: the current frame retains its invocation and any caller context.
    unsafe { state.as_ref() }.map_or_else(
        || HOST.with_borrow(|stack| stack.last().cloned().unwrap_or_default()),
        |state| state.execution().outgoing.clone(),
    )
}

fn active(state: *mut HewCoroState) -> *mut HewCoroState {
    if state.is_null() {
        crate::turn_poll::published_invocation()
    } else {
        state
    }
}

/// Save the outgoing context before evaluating a metadata block.
///
/// # Safety
/// A non-null state is exclusively executing. Every entry has a matching leave.
#[no_mangle]
pub unsafe extern "C" fn hew_meta_enter(state: *mut HewCoroState) {
    let state = active(state);
    if state.is_null() {
        HOST.with_borrow_mut(|stack| stack.push(stack.last().cloned().unwrap_or_default()));
    } else {
        // SAFETY: the invoking frame exclusively owns this lexical entry.
        unsafe { crate::coro_state::enter_lexical(state, None) };
    }
}

/// Restore the outgoing context after a metadata block.
///
/// # Safety
/// The executing frame must have a matching outstanding entry.
#[no_mangle]
pub unsafe extern "C" fn hew_meta_leave(state: *mut HewCoroState) {
    let state = active(state);
    if state.is_null() {
        HOST.with_borrow_mut(|stack| {
            stack.pop();
        });
    } else {
        // SAFETY: every lexical entry owns one retained context.
        unsafe { crate::coro_state::hew_coro_state_leave_token(state) };
    }
}

/// A rejected one-way message owns this snapshot after its envelope returns
/// the typed fields. A null pointer and zero length always denote empty bytes.
/// Offset one distinguishes sealed absence from a never-submitted message
/// without acquiring a buffer or changing its clone or release contract.
///
/// # Safety
/// `snapshot` is the generated message's exclusive, initialized private slot.
/// A non-null state is retained throughout the capture.
#[no_mangle]
pub unsafe extern "C" fn hew_meta_seal(
    state: *const HewCoroState,
    snapshot: *mut crate::bytes::BytesTriple,
) -> i32 {
    // SAFETY: the caller lends this field for the failed admission.
    let snapshot = unsafe { &mut *snapshot };
    if snapshot.offset != 0 || snapshot.len != 0 {
        return 0;
    }
    // SAFETY: the current invocation remains live through the snapshot.
    let map = unsafe { outgoing(state) };
    if map.0.is_none() {
        snapshot.offset = 1;
        return 0;
    }
    let mut sink = hew_codec::Sink::new(hew_codec::Format::Cbor);
    map.write(&mut sink);
    let bytes = sink.finish();
    let size = bytes.len() as u64;
    let Ok(reservation) = crate::owned_value_budget::current_owner()
        .map(|owner| owner.reserve_new(size))
        .transpose()
    else {
        return hew_cabi::managed::HEAP_EXCEEDED;
    };
    let Some(sealed) = crate::codec::owned_bytes(&bytes) else {
        return hew_cabi::managed::HEAP_EXCEEDED;
    };
    if let Some(reservation) = reservation {
        reservation.commit(&[crate::owned_value_budget::ManagedStorage {
            identity: sealed.ptr as usize,
            bytes: size,
        }]);
    }
    *snapshot = sealed;
    0
}

/// Restore the original metadata only while constructing a retried request.
/// Returns one when the caller owes a matching leave, zero for a fresh message.
///
/// # Safety
/// `snapshot` borrows a private slot initialized by the generated message or
/// `hew_meta_seal`. A non-null invocation is exclusively executing.
#[no_mangle]
pub unsafe extern "C" fn hew_meta_recover(
    state: *mut HewCoroState,
    snapshot: *const crate::bytes::BytesTriple,
) -> i32 {
    // SAFETY: the caller retains this private slot throughout recovery.
    let snapshot = unsafe { &*snapshot };
    let map = if snapshot.len == 0 {
        // SAFETY: the frame and shared map remain live during this query.
        if snapshot.offset == 0 || unsafe { outgoing(state) }.0.is_none() {
            return 0;
        }
        Metadata::default()
    } else {
        // SAFETY: only the compiler creates this private snapshot.
        let bytes = unsafe { crate::codec::bytes_of(snapshot) };
        Metadata::recover(bytes).unwrap_or_else(|_| std::process::abort())
    };
    // SAFETY: the matching leave restores the lexical map after sealing.
    unsafe {
        hew_meta_enter(state);
        if let Some(state) = active(state).as_mut() {
            state.execution_mut().outgoing = map;
        } else {
            HOST.with_borrow_mut(|stack| {
                if let Some(current) = stack.last_mut() {
                    *current = map;
                }
            });
        }
    }
    1
}

/// Encode a borrowed value once, before any request can retain this map.
///
/// # Safety
/// The current frame owns a fresh metadata entry. The compiler supplies the
/// exact encode walk for the initialized value in `slot`.
#[no_mangle]
pub unsafe extern "C" fn hew_meta_set(
    state: *mut HewCoroState,
    key: u64,
    schema: u64,
    slot: *const c_void,
    encode: unsafe extern "C" fn(*mut c_void, *const c_void),
) -> i32 {
    let sink = crate::codec::hew_ser_new(0);
    // SAFETY: the walk borrows the complete value and writes one CBOR document.
    let Some(bytes) = (unsafe {
        encode(sink, slot);
        crate::codec::finish_wire(sink)
    }) else {
        return -1;
    };
    let entry = Entry {
        key,
        schema,
        bytes: bytes.into(),
    };
    // SAFETY: the lexical entry owns this invocation's context.
    if let Some(state) = unsafe { active(state).as_mut() } {
        state.execution_mut().outgoing.bind(entry)
    } else {
        HOST.with_borrow_mut(|stack| stack.last_mut().map_or(-1, |map| map.bind(entry)))
    }
}

/// Decode a fresh value from the incoming request. Returns one for presence,
/// zero for absence and a negative status for an incompatible value.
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
    let entries = context.metadata.entries();
    let Ok(i) = entries.binary_search_by_key(&key, |item| item.key) else {
        return 0;
    };
    let entry = &entries[i];
    if schema != entry.schema {
        return -1;
    }
    let mut fault = std::ptr::null_mut();
    // SAFETY: the context retains the complete CBOR document through the walk.
    // A failing walk rolls back its own partial result and transfers its fault.
    unsafe {
        let cursor = crate::codec::hew_de_new_raw(0, entry.bytes.as_ptr(), entry.bytes.len());
        let ok =
            crate::codec::hew_de_failed(cursor) == 0 && decode(cursor, out, &raw mut fault) == 0;
        crate::codec::hew_de_free(cursor);
        crate::fault::hew_fault_drop(fault);
        if ok {
            1
        } else {
            -1
        }
    }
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
        metadata: Metadata(Some(Arc::new(vec![Entry {
            key: 1,
            schema: 2,
            bytes: Arc::from([value]),
        }]))),
        trace: HewTraceContext {
            trace_id_hi: 9,
            trace_id_lo: 13,
            span_id: 17,
            parent_span_id: 3,
            flags: 0,
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::ptr;

    unsafe extern "C" fn encode_i64(sink: *mut c_void, slot: *const c_void) {
        // SAFETY: the fixture passes a borrowed i64 and live encoder.
        unsafe { crate::codec::hew_ser_i64(sink, *slot.cast::<i64>()) }
    }

    #[test]
    fn rejected_submissions_retain_the_first_map_including_absence() {
        let _runtime = crate::runtime_test_guard();
        let (_ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the fixture owns this state, both snapshots and every lexical entry.
        unsafe {
            let state = crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
            let mut snapshot = crate::bytes::BytesTriple {
                ptr: ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            let mut empty = snapshot;
            assert_eq!(hew_meta_recover(state, &raw const snapshot), 0);
            assert_eq!(hew_meta_seal(state, &raw mut empty), 0);
            assert!(empty.ptr.is_null());
            hew_meta_enter(state);
            let first = 7i64;
            let second = 8i64;
            assert_eq!(
                hew_meta_set(state, 1, 2, (&raw const first).cast(), encode_i64),
                0
            );
            assert_eq!(hew_meta_seal(state, &raw mut snapshot), 0);
            let first_ptr = snapshot.ptr;
            assert!(!first_ptr.is_null());
            hew_meta_enter(state);
            assert_eq!(
                hew_meta_set(state, 1, 2, (&raw const second).cast(), encode_i64),
                0
            );
            assert_eq!(
                hew_meta_set(state, 1, 3, (&raw const first).cast(), encode_i64),
                -1
            );
            assert_eq!(hew_meta_seal(state, &raw mut snapshot), 0);
            assert_eq!(snapshot.ptr, first_ptr);
            assert_eq!(hew_meta_recover(state, &raw const snapshot), 1);
            assert_eq!(outgoing(state), fixture(7).metadata);
            hew_meta_leave(state);
            assert_eq!(outgoing(state), fixture(8).metadata);
            assert_eq!(hew_meta_recover(state, &raw const empty), 1);
            assert_eq!(outgoing(state), Metadata::default());
            hew_meta_leave(state);
            hew_meta_leave(state);
            assert_eq!(outgoing(state), fixture(7).metadata);
            hew_meta_leave(state);
            assert_eq!(outgoing(state), Metadata::default());
            crate::bytes::hew_bytes_drop(empty.ptr);
            crate::bytes::hew_bytes_drop(snapshot.ptr);
            crate::coro_state::hew_coro_state_free(state);
        }
    }

    #[test]
    fn rejection_reserves_one_snapshot_before_publishing_its_backing() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};
        let _runtime = crate::runtime_test_guard();
        let state = ptr::null_mut();
        let mut snapshot = crate::bytes::BytesTriple {
            ptr: ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        let value = 7i64;
        // SAFETY: the host scope runs synchronously, lending its sole snapshot.
        unsafe {
            hew_meta_enter(state);
            assert_eq!(
                hew_meta_set(state, 1, 2, (&raw const value).cast(), encode_i64),
                0
            );
            let small = ValueOwner::new(Some(1));
            with_value_owner(&Some(small.clone()), || {
                assert_eq!(
                    hew_meta_seal(state, &raw mut snapshot),
                    hew_cabi::managed::HEAP_EXCEEDED
                );
                assert!(snapshot.ptr.is_null());
                assert_eq!(small.live_bytes(), 0);
            });
            let owner = ValueOwner::new(Some(256));
            with_value_owner(&Some(owner.clone()), || {
                assert_eq!(hew_meta_seal(state, &raw mut snapshot), 0);
                assert_eq!(hew_meta_seal(state, &raw mut snapshot), 0);
                assert_eq!(owner.live_bytes(), u64::from(snapshot.len));
                crate::bytes::hew_bytes_drop_managed(snapshot.ptr);
                assert_eq!(owner.live_bytes(), 0);
            });
            hew_meta_leave(state);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn declared_wire_schema_rejects_a_mismatched_peer() {
        let mut metadata = Metadata::default();
        let key = 0xcafe_f00d;
        assert_eq!(
            metadata.bind(Entry {
                key,
                schema: 12,
                bytes: Arc::from([1])
            }),
            0
        );
        hew_meta_register(key, 13);
        assert!(!metadata.compatible());
        assert!(Metadata::default().compatible());
    }
}
