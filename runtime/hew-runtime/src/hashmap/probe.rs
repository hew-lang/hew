//! Borrowed collection probing. Hashing and equality are requests to the
//! caller, so a callback can suspend without retaining a Rust stack or holding
//! a scheduler worker. Only commit changes the map's ownership.

use super::{
    abort_layout_clone, alloc_layout_entries, clone_layout_blob, copy_slot_bytes,
    dealloc_layout_entries, hash_tag, key_eq, key_hash, occupy, slot_key, slot_state, slot_tag,
    slot_val, try_clone_blob, HewLayoutHashMap, EMPTY, OCCUPIED, TOMBSTONE,
};
use crate::owned_value_budget::copying::{abandon_value, copying};
use crate::owned_value_budget::{self, BackingChange, DetachPermit, ManagedStorage, ValueOwner};
use crate::release_walker::{hew_release_sync, HewReleaseCursor};
use crate::vec::release_abandoned_value;
use core::{ffi::c_void, ptr};
use hew_cabi::hash_policy::{
    hash_bytes, home_slot, insertion_plan, next_slot, InsertionPlan, HASH_STATE,
};
pub use hew_cabi::map::HewLayoutMapProbe;
use hew_cabi::map::{HewMapDirectKeyKind, HewMapProbeStatus, HewValueLayout};
use std::hash::{BuildHasher, RandomState};
use std::sync::atomic::Ordering;
use std::sync::OnceLock;

const PHASE_READY: u8 = 0;
const PHASE_REHASH: u8 = 1;
const PHASE_HASH: u8 = 2;
const PHASE_SCAN: u8 = 3;
const PHASE_EQUAL: u8 = 4;

/// More neighbouring slots in use than this means keys chosen to collide. With
/// evenly spread keys, a table of a hundred million entries at its 75% limit
/// has about 500 in a row at worst. No operation passes more slots than one
/// such run holds.
const CROWDED: usize = 1024;

/// The starting state for the hashes of a crowded table. It is even and the
/// public state is odd, so the two always differ.
fn secret_state() -> u64 {
    static SECRET: OnceLock<u64> = OnceLock::new();
    *SECRET.get_or_init(|| RandomState::new().hash_one(HASH_STATE) & !1)
}

/// Internal runtime state-machine operations over the caller-allocated
/// [`HewLayoutMapProbe`] defined in `hew-cabi`.
trait ProbeOps {
    fn map_ptr(&self) -> *mut HewLayoutHashMap;
    fn set_map(&mut self, map: *mut HewLayoutHashMap);
    fn is_staged(&self) -> bool;
    fn is_inserting(&self) -> bool;
    fn is_found(&self) -> bool;
    unsafe fn advance_rehash(&mut self) -> HewMapProbeStatus;
    unsafe fn advance(&mut self) -> HewMapProbeStatus;
    fn next_slot(&mut self);
    unsafe fn crowds(&self, slot: usize) -> bool;
    fn rehash_in_secret(&mut self);
    unsafe fn accept_rehash_slot(&mut self, old_slot: usize, index: usize, tag: u8);
    unsafe fn accept_hash(&mut self, hash: u64);
    fn require_ready(&self);
    unsafe fn value(&self) -> *mut u8;
    unsafe fn publish_resize(&mut self) -> Option<(*mut u8, usize, usize, usize)>;
    unsafe fn free_staged(&mut self);
    unsafe fn disarm(&mut self);
}

impl ProbeOps for HewLayoutMapProbe {
    #[inline]
    fn map_ptr(&self) -> *mut HewLayoutHashMap {
        self.map.cast()
    }

    #[inline]
    fn set_map(&mut self, map: *mut HewLayoutHashMap) {
        self.map = map.cast();
    }

    #[inline]
    fn is_staged(&self) -> bool {
        self.staged != 0
    }

    #[inline]
    fn is_inserting(&self) -> bool {
        self.inserting != 0
    }

    #[inline]
    fn is_found(&self) -> bool {
        self.found != 0
    }

    #[cold]
    #[inline(never)]
    unsafe fn advance_rehash(&mut self) -> HewMapProbeStatus {
        // SAFETY: every probe entry point retains the same exclusive map loan.
        unsafe {
            let map = self.map_ptr();
            while self.rehash_next < (*map).cap {
                let index = self.rehash_next;
                self.rehash_next += 1;
                if *slot_state((*map).entries, index, (*map).stride) == OCCUPIED {
                    self.phase = PHASE_HASH;
                    self.has_old_slot = 1;
                    self.old_slot = index;
                    return HewMapProbeStatus::NeedHash;
                }
            }
            self.phase = PHASE_HASH;
            self.has_old_slot = 0;
            HewMapProbeStatus::NeedHash
        }
    }

    #[expect(
        clippy::inline_always,
        reason = "folds the probe phase machine inside resolve_probe under opt-level=s"
    )]
    #[inline(always)]
    unsafe fn advance(&mut self) -> HewMapProbeStatus {
        // SAFETY: every probe entry point retains the same exclusive map loan;
        // no mutable Rust reference crosses a callback or allocation.
        unsafe {
            loop {
                match self.phase {
                    PHASE_REHASH => return self.advance_rehash(),
                    PHASE_HASH => return HewMapProbeStatus::NeedHash,
                    PHASE_EQUAL => return HewMapProbeStatus::NeedEq,
                    PHASE_READY => return HewMapProbeStatus::Ready,
                    PHASE_SCAN => match *slot_state(self.entries, self.index, self.stride) {
                        EMPTY if self.has_tombstone == 0 && self.crowds(self.index) => {
                            self.rehash_in_secret();
                        }
                        EMPTY => {
                            if self.has_tombstone != 0 {
                                self.index = self.tombstone;
                            }
                            self.phase = PHASE_READY;
                        }
                        OCCUPIED => self.phase = PHASE_EQUAL,
                        TOMBSTONE => {
                            if self.has_tombstone == 0 {
                                self.has_tombstone = 1;
                                self.tombstone = self.index;
                            }
                            self.next_slot();
                        }
                        _ => unreachable!("map probe encountered an invalid slot state"),
                    },
                    _ => unreachable!("map probe encountered an invalid phase"),
                }
            }
        }
    }

    #[inline]
    fn next_slot(&mut self) {
        self.index = next_slot(self.index, self.cap);
        if self.index == self.start {
            assert!(
                self.has_tombstone != 0,
                "a full probe must contain a tombstone"
            );
            self.index = self.tombstone;
            self.phase = PHASE_READY;
        } else {
            self.phase = PHASE_SCAN;
        }
    }

    /// Whether an entry in this empty slot would leave too many in a row.
    /// Looking both ways also finds keys that each took their own first slot.
    #[inline]
    unsafe fn crowds(&self, slot: usize) -> bool {
        if !self.is_inserting() || self.cap <= CROWDED || self.hash_state != HASH_STATE {
            return false;
        }
        // SAFETY: `self.entries` holds `self.cap` slots of `self.stride` bytes.
        unsafe { crowds_scan_entries(self.entries, self.cap, self.stride, slot) }
    }

    /// Start over in a fresh buffer of the same size whose hashes nobody
    /// outside this process can predict.
    #[cold]
    #[inline(never)]
    fn rehash_in_secret(&mut self) {
        // SAFETY: the current buffer's geometry is valid. A staged buffer only
        // borrows its entries, which are all still in the map.
        unsafe {
            let entries = alloc_layout_entries(self.cap, self.stride, self.alignment);
            if self.is_staged() {
                dealloc_layout_entries(self.entries, self.cap, self.stride, self.alignment);
            }
            self.entries = entries;
        }
        self.staged = 1;
        self.hash_state = secret_state();
        self.rehash_next = 0;
        self.has_tombstone = 0;
        self.phase = PHASE_REHASH;
    }

    #[cold]
    #[inline(never)]
    unsafe fn accept_rehash_slot(&mut self, old_slot: usize, index: usize, tag: u8) {
        // SAFETY: rehashing only copies borrowed slot bits into fresh,
        // larger storage. The old map still owns every copied value.
        unsafe {
            let map = &*self.map_ptr();
            let mut destination = index;
            while *slot_state(self.entries, destination, map.stride) != EMPTY {
                destination = next_slot(destination, self.cap);
            }
            if self.crowds(destination) {
                self.rehash_in_secret();
                return;
            }
            copy_slot_bytes(
                slot_key(map.entries, old_slot, map.stride, map.key_offset),
                slot_key(self.entries, destination, map.stride, map.key_offset),
                map.key_layout.value.size,
            );
            if map.val_layout.size > 0 {
                copy_slot_bytes(
                    slot_val(map.entries, old_slot, map.stride, map.val_offset),
                    slot_val(self.entries, destination, map.stride, map.val_offset),
                    map.val_layout.size,
                );
            }
            occupy(self.entries, destination, map.stride, map.key_offset, tag);
        }
        self.phase = PHASE_REHASH;
    }

    #[inline]
    unsafe fn accept_hash(&mut self, hash: u64) {
        assert!(self.phase == PHASE_HASH, "map probe did not request a hash");
        let index = home_slot(self.hash_state, hash, self.cap);
        if self.has_old_slot != 0 {
            let old_slot = self.old_slot;
            // SAFETY: caller upholds the borrowed rehash contract.
            unsafe { self.accept_rehash_slot(old_slot, index, hash_tag(hash)) };
        } else {
            self.tag = hash_tag(hash);
            self.index = index;
            self.start = index;
            self.phase = PHASE_SCAN;
        }
    }

    #[inline]
    fn require_ready(&self) {
        if self.phase != PHASE_READY {
            crate::set_last_error("map probe is not ready to commit");
            std::process::abort();
        }
    }

    #[inline]
    unsafe fn value(&self) -> *mut u8 {
        // SAFETY: a found ready probe names an occupied slot in this live map.
        unsafe {
            let map = self.map_ptr();
            slot_val(self.entries, self.index, (*map).stride, (*map).val_offset)
        }
    }

    unsafe fn publish_resize(&mut self) -> Option<(*mut u8, usize, usize, usize)> {
        if !self.is_staged() {
            return None;
        }
        // SAFETY: staged bits become the sole owners; caller commits any
        // managed backing update before deallocating the replaced buffer.
        let old = unsafe {
            let map = &mut *self.map_ptr();
            let old = (map.entries, map.cap, self.stride, self.alignment);
            map.entries = self.entries;
            map.cap = self.cap;
            map.tombstones = 0;
            map.hash_state = self.hash_state;
            old
        };
        self.staged = 0;
        Some(old)
    }

    #[cold]
    #[inline(never)]
    unsafe fn free_staged(&mut self) {
        // SAFETY: `self.entries` was allocated with `(self.cap, self.stride, self.alignment)`
        // and borrows its slot payloads from the unchanged table without owning them.
        unsafe {
            dealloc_layout_entries(self.entries, self.cap, self.stride, self.alignment);
        }
        self.staged = 0;
        self.entries = ptr::null_mut();
    }

    #[inline]
    unsafe fn disarm(&mut self) {
        if self.is_staged() {
            // SAFETY: staged scratch is uniquely owned by this probe.
            unsafe { self.free_staged() };
        }
        self.map = ptr::null_mut();
    }
}

/// Initialize a caller-allocated probe in place over a validated non-null
/// `map` and `key`, staging any required resize buffer without mutating the map.
///
/// # Safety
/// `probe` is non-null and writable; `map` and `key` are non-null, live, and
/// match the map's key descriptor.
#[inline]
unsafe fn probe_init(
    probe: *mut HewLayoutMapProbe,
    map: *mut HewLayoutHashMap,
    key: *const c_void,
    inserting: i32,
) {
    // SAFETY: caller established a live map and writable probe slot.
    unsafe {
        let m = &*map;
        let old_entries = m.entries;
        let old_cap = m.cap;
        let len = m.len;
        let tombstones = m.tombstones;
        let stride = m.stride;
        let alignment = m.key_layout.value.align.max(m.val_layout.align);
        let hash_state = m.hash_state;
        let plan = if inserting == 0 {
            Some(InsertionPlan::Keep)
        } else {
            insertion_plan(old_cap, len, tombstones)
        };
        let Some(plan) = plan else {
            crate::set_last_error("hew_hashmap_probe_begin: map capacity overflow");
            std::process::abort();
        };
        let (cap, staged) = match plan {
            InsertionPlan::Keep => (old_cap, false),
            InsertionPlan::Rehash(new_cap) => (new_cap, true),
        };
        let entries = if staged {
            alloc_layout_entries(cap, stride, alignment)
        } else {
            old_entries
        };
        let phase = if staged {
            PHASE_REHASH
        } else if inserting == 0 && len == 0 {
            PHASE_READY
        } else {
            PHASE_HASH
        };
        probe.write(HewLayoutMapProbe {
            hash_state,
            map: map.cast(),
            key,
            entries,
            cap,
            stride,
            alignment,
            rehash_next: 0,
            start: 0,
            index: 0,
            tombstone: 0,
            old_slot: 0,
            phase,
            staged: u8::from(staged),
            inserting: u8::from(inserting != 0),
            found: 0,
            has_tombstone: 0,
            has_old_slot: 0,
            tag: 0,
        });
    }
}

const fn direct_key_size(kind: HewMapDirectKeyKind) -> usize {
    match kind {
        HewMapDirectKeyKind::Bool | HewMapDirectKeyKind::Scalar1 => 1,
        HewMapDirectKeyKind::Scalar2 => 2,
        HewMapDirectKeyKind::Scalar4 => 4,
        HewMapDirectKeyKind::Scalar8 => 8,
        HewMapDirectKeyKind::String => core::mem::size_of::<*const hew_cabi::string::HewString>(),
        HewMapDirectKeyKind::Bytes => core::mem::size_of::<crate::bytes::BytesTriple>(),
    }
}

/// Built-in synchronous hash and equality operations matching the compiler's
/// `Scalar`, `String`, and `Bytes` key callbacks, dispatched once outside the
/// probe loop via monomorphization.
trait DirectKey {
    /// Pre-fetched query operand valid across the probe loop.
    type Prepared: Copy;

    /// Whether comparing two keys reads memory outside the slot, so that a
    /// search looks at the slot's hash tag first.
    const TAGGED: bool = false;

    /// Extract the query operand once before scanning.
    ///
    /// # Safety
    /// `key` must point to a readable value matching this key kind.
    unsafe fn prepare(key: *const c_void) -> Self::Prepared;

    /// Hash a prepared query starting from `state`.
    ///
    /// # Safety
    /// Any borrowed pointer inside `query` must still be live.
    unsafe fn hash_prepared(state: u64, query: Self::Prepared) -> u64;

    /// Hash a readable value in a table slot starting from `state`.
    ///
    /// # Safety
    /// `key` must point to a readable value matching this key kind.
    unsafe fn hash(state: u64, key: *const c_void) -> u64 {
        // SAFETY: forwarded caller contract.
        unsafe { Self::hash_prepared(state, Self::prepare(key)) }
    }

    /// Compare a table slot key against a prepared query for equality.
    ///
    /// # Safety
    /// `lhs` and any borrowed pointer inside `query` must be live and readable.
    unsafe fn eq_prepared(lhs: *const c_void, query: Self::Prepared) -> bool;

    /// Compare two readable values of this key kind for equality.
    ///
    /// # Safety
    /// `lhs` and `rhs` must point to readable values matching this key kind.
    unsafe fn eq(lhs: *const c_void, rhs: *const c_void) -> bool {
        // SAFETY: forwarded caller contract.
        unsafe { Self::eq_prepared(lhs, Self::prepare(rhs)) }
    }
}

struct BoolKey;
impl DirectKey for BoolKey {
    type Prepared = bool;
    #[inline]
    unsafe fn prepare(key: *const c_void) -> bool {
        // SAFETY: caller guarantees `key` holds a readable `bool` byte.
        unsafe { key.cast::<u8>().read_unaligned() != 0 }
    }
    #[inline]
    unsafe fn hash_prepared(_state: u64, query: bool) -> u64 {
        u64::from(query)
    }
    #[inline]
    unsafe fn eq_prepared(lhs: *const c_void, query: bool) -> bool {
        // SAFETY: caller guarantees `lhs` holds a readable `bool` byte.
        (unsafe { lhs.cast::<u8>().read_unaligned() } != 0) == query
    }
}

struct Scalar1Key;
impl DirectKey for Scalar1Key {
    type Prepared = u8;
    #[inline]
    unsafe fn prepare(key: *const c_void) -> u8 {
        // SAFETY: caller guarantees `key` holds a readable 1-byte scalar.
        unsafe { key.cast::<u8>().read_unaligned() }
    }
    #[inline]
    unsafe fn hash_prepared(_state: u64, query: u8) -> u64 {
        u64::from(query)
    }
    #[inline]
    unsafe fn eq_prepared(lhs: *const c_void, query: u8) -> bool {
        // SAFETY: caller guarantees `lhs` holds a readable 1-byte scalar.
        unsafe { lhs.cast::<u8>().read_unaligned() == query }
    }
}

struct Scalar2Key;
impl DirectKey for Scalar2Key {
    type Prepared = u16;
    #[inline]
    unsafe fn prepare(key: *const c_void) -> u16 {
        // SAFETY: caller guarantees `key` holds a readable 2-byte scalar.
        unsafe { key.cast::<u16>().read_unaligned() }
    }
    #[inline]
    unsafe fn hash_prepared(_state: u64, query: u16) -> u64 {
        u64::from(query)
    }
    #[inline]
    unsafe fn eq_prepared(lhs: *const c_void, query: u16) -> bool {
        // SAFETY: caller guarantees `lhs` holds a readable 2-byte scalar.
        unsafe { lhs.cast::<u16>().read_unaligned() == query }
    }
}

struct Scalar4Key;
impl DirectKey for Scalar4Key {
    type Prepared = u32;
    #[inline]
    unsafe fn prepare(key: *const c_void) -> u32 {
        // SAFETY: caller guarantees `key` holds a readable 4-byte scalar.
        unsafe { key.cast::<u32>().read_unaligned() }
    }
    #[inline]
    unsafe fn hash_prepared(_state: u64, query: u32) -> u64 {
        u64::from(query)
    }
    #[inline]
    unsafe fn eq_prepared(lhs: *const c_void, query: u32) -> bool {
        // SAFETY: caller guarantees `lhs` holds a readable 4-byte scalar.
        unsafe { lhs.cast::<u32>().read_unaligned() == query }
    }
}

struct Scalar8Key;
impl DirectKey for Scalar8Key {
    type Prepared = u64;
    #[inline]
    unsafe fn prepare(key: *const c_void) -> u64 {
        // SAFETY: caller guarantees `key` holds a readable 8-byte scalar.
        unsafe { key.cast::<u64>().read_unaligned() }
    }
    #[inline]
    unsafe fn hash_prepared(_state: u64, query: u64) -> u64 {
        query
    }
    #[inline]
    unsafe fn eq_prepared(lhs: *const c_void, query: u64) -> bool {
        // SAFETY: caller guarantees `lhs` holds a readable 8-byte scalar.
        unsafe { lhs.cast::<u64>().read_unaligned() == query }
    }
}

struct StringKey;
impl DirectKey for StringKey {
    type Prepared = (*const hew_cabi::string::HewString, *const u8, usize);
    const TAGGED: bool = true;
    #[inline]
    unsafe fn prepare(key: *const c_void) -> Self::Prepared {
        // SAFETY: caller guarantees `key` holds a live managed string handle.
        unsafe {
            let s = key
                .cast::<*const hew_cabi::string::HewString>()
                .read_unaligned();
            let bytes = hew_cabi::string::string_as_bytes(s);
            (s, bytes.as_ptr(), bytes.len())
        }
    }
    #[inline]
    unsafe fn hash_prepared(state: u64, query: Self::Prepared) -> u64 {
        // SAFETY: `query` holds a live byte slice extracted from a live string.
        let bytes = unsafe { core::slice::from_raw_parts(query.1, query.2) };
        hash_bytes(state, bytes)
    }
    #[inline(always)]
    #[expect(
        clippy::inline_always,
        reason = "inlines string equality inside the hot loop of probe_ready_direct"
    )]
    unsafe fn eq_prepared(lhs: *const c_void, query: Self::Prepared) -> bool {
        // SAFETY: `lhs` and `query` hold live managed string handles.
        unsafe {
            let a = lhs
                .cast::<*const hew_cabi::string::HewString>()
                .read_unaligned();
            if a == query.0 {
                return true;
            }
            let rhs = core::slice::from_raw_parts(query.1, query.2);
            hew_cabi::string::string_as_bytes(a) == rhs
        }
    }
}

struct BytesKey;
impl DirectKey for BytesKey {
    type Prepared = crate::bytes::BytesTriple;
    const TAGGED: bool = true;
    #[inline]
    unsafe fn prepare(key: *const c_void) -> Self::Prepared {
        // SAFETY: caller guarantees `key` holds a live `BytesTriple`.
        unsafe { key.cast::<crate::bytes::BytesTriple>().read_unaligned() }
    }
    #[inline]
    unsafe fn hash_prepared(state: u64, query: Self::Prepared) -> u64 {
        // SAFETY: `query` holds a live `BytesTriple`.
        unsafe { crate::bytes::hew_bytes_hash(state, query.ptr, query.offset, query.len) }
    }
    #[inline(always)]
    #[expect(
        clippy::inline_always,
        reason = "inlines bytes equality inside the hot loop of probe_ready_direct"
    )]
    unsafe fn eq_prepared(lhs: *const c_void, query: Self::Prepared) -> bool {
        // SAFETY: caller guarantees `lhs` holds a live `BytesTriple`.
        unsafe {
            let a = lhs.cast::<crate::bytes::BytesTriple>().read_unaligned();
            crate::bytes::hew_bytes_eq(a.ptr, a.offset, a.len, query.ptr, query.offset, query.len)
        }
    }
}

/// Begin a lookup or insertion into caller-allocated `probe` without invoking
/// a user callback. An insertion stages any required resize; all original
/// owners remain in the old map. Returns `false` and clears `*probe` on invalid
/// input.
///
/// # Panics
/// Panics if doubling the table capacity overflows.
///
/// # Safety
/// `probe` is writable storage for [`HewLayoutMapProbe`]. Map and key are live,
/// match the map's descriptors, and remain exclusively borrowed until commit or
/// [`hew_hashmap_probe_free`]. Drain any pending callback before ending that
/// loan. `inserting` is zero for lookup/removal and nonzero for insertion.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_begin(
    probe: *mut HewLayoutMapProbe,
    map: *mut HewLayoutHashMap,
    key: *const c_void,
    inserting: i32,
) -> bool {
    if probe.is_null() {
        crate::set_last_error("hew_hashmap_probe_begin: probe is null");
        return false;
    }
    if map.is_null() {
        // SAFETY: `probe` is non-null and writable.
        unsafe { probe.write(HewLayoutMapProbe::empty()) };
        crate::set_last_error("hew_hashmap_probe_begin: map is null");
        return false;
    }
    if key.is_null() {
        // SAFETY: `probe` is non-null and writable.
        unsafe { probe.write(HewLayoutMapProbe::empty()) };
        crate::set_last_error("hew_hashmap_probe_begin: key is null");
        return false;
    }
    // SAFETY: null checks passed; caller guarantees writable probe and live map/key.
    unsafe { probe_init(probe, map, key, inserting) };
    true
}

/// Drive `probe` to `PHASE_READY` through the single `HewLayoutMapProbe::advance`
/// scan, monomorphized per built-in key kind so the loop contains no kind dispatch.
///
/// # Safety
/// `probe` borrows a live map and key matching `K`.
unsafe fn resolve_probe<K: DirectKey>(probe: &mut HewLayoutMapProbe) {
    // SAFETY: `probe` borrows `map` and `key`, driving the exact `advance`
    // state machine to `PHASE_READY` without mutating the map's ownership.
    unsafe {
        let map_ref = &*probe.map_ptr();
        loop {
            match probe.advance() {
                HewMapProbeStatus::Ready => break,
                HewMapProbeStatus::NeedHash => {
                    let operand: *const c_void = if probe.has_old_slot != 0 {
                        slot_key(
                            map_ref.entries,
                            probe.old_slot,
                            map_ref.stride,
                            map_ref.key_offset,
                        )
                        .cast()
                    } else {
                        probe.key
                    };
                    let hash = K::hash(probe.hash_state, operand);
                    probe.accept_hash(hash);
                }
                HewMapProbeStatus::NeedEq => {
                    let left = slot_key(
                        probe.entries,
                        probe.index,
                        map_ref.stride,
                        map_ref.key_offset,
                    )
                    .cast();
                    if K::eq(left, probe.key) {
                        probe.found = 1;
                        probe.phase = PHASE_READY;
                    } else {
                        probe.next_slot();
                    }
                }
            }
        }
    }
}

#[cold]
#[inline(never)]
unsafe fn crowds_scan_entries(entries: *mut u8, cap: usize, stride: usize, slot: usize) -> bool {
    let mut run = 1;
    for step in [1, cap - 1] {
        let mut at = (slot + step) & (cap - 1);
        // SAFETY: the mask keeps `at` inside this power-of-two table.
        while run <= CROWDED && unsafe { *slot_state(entries, at, stride) } != EMPTY {
            run += 1;
            at = (at + step) & (cap - 1);
        }
    }
    run > CROWDED
}

#[cold]
#[inline(never)]
unsafe fn probe_ready_slow<K: DirectKey>(
    probe: *mut HewLayoutMapProbe,
    map: *mut HewLayoutHashMap,
    key: *const c_void,
    rehash_secret: bool,
) {
    // SAFETY: `probe` is writable and `map`/`key` are live values matching `K`.
    unsafe {
        probe_init(probe, map, key, 1);
        let probe_ref = &mut *probe;
        if rehash_secret {
            probe_ref.rehash_in_secret();
        }
        resolve_probe::<K>(probe_ref);
    }
}

/// Write a ready probe field by field, without staging a 128-byte temporary.
///
/// # Safety
/// `probe` is writable and `map` is live.
#[inline]
unsafe fn write_ready_probe(
    probe: *mut HewLayoutMapProbe,
    map: *mut HewLayoutHashMap,
    key: *const c_void,
    index: usize,
    tag: u8,
    inserting: bool,
    found: bool,
) {
    // SAFETY: the caller guarantees a writable `probe` and a live `map`.
    unsafe {
        let m = &*map;
        (*probe).hash_state = m.hash_state;
        (*probe).map = map.cast();
        (*probe).key = key;
        (*probe).entries = m.entries;
        (*probe).cap = m.cap;
        (*probe).stride = m.stride;
        (*probe).alignment = m.key_layout.value.align.max(m.val_layout.align);
        (*probe).rehash_next = 0;
        (*probe).start = index;
        (*probe).index = index;
        (*probe).tombstone = 0;
        (*probe).old_slot = 0;
        (*probe).phase = PHASE_READY;
        (*probe).staged = 0;
        (*probe).inserting = u8::from(inserting);
        (*probe).found = u8::from(found);
        (*probe).has_tombstone = 0;
        (*probe).has_old_slot = 0;
        (*probe).tag = tag;
    }
}

/// Whether an occupied slot holds the prepared key, whose hash tag is `tag`.
///
/// # Safety
/// `index` names an occupied slot of `map`, whose keys match `K`.
#[inline(always)]
#[expect(
    clippy::inline_always,
    reason = "keeps key equality inside the hot loops of find_direct and probe_ready_direct"
)]
unsafe fn slot_holds<K: DirectKey>(
    map: &HewLayoutHashMap,
    index: usize,
    tag: u8,
    prepared: K::Prepared,
) -> bool {
    // SAFETY: the caller guarantees an occupied slot, and a `string` or
    // `bytes` key's alignment leaves room for its tag.
    unsafe {
        (!K::TAGGED || *slot_tag(map.entries, index, map.stride) == tag)
            && K::eq_prepared(
                slot_key(map.entries, index, map.stride, map.key_offset).cast(),
                prepared,
            )
    }
}

/// The slot that holds `key`, if the map has it.
///
/// # Safety
/// `map` and `key` are live values matching `K`.
#[inline]
unsafe fn find_direct<K: DirectKey>(map: &HewLayoutHashMap, key: *const c_void) -> Option<usize> {
    if map.len == 0 {
        return None;
    }
    // SAFETY: the caller guarantees a live map and key matching `K`.
    unsafe {
        let prepared = K::prepare(key);
        let hash = K::hash_prepared(map.hash_state, prepared);
        let start = home_slot(map.hash_state, hash, map.cap);
        let mut index = start;
        loop {
            match *slot_state(map.entries, index, map.stride) {
                EMPTY => return None,
                OCCUPIED if slot_holds::<K>(map, index, hash_tag(hash), prepared) => {
                    return Some(index);
                }
                _ => {}
            }
            index = next_slot(index, map.cap);
            if index == start {
                return None;
            }
        }
    }
}

/// Borrow the value stored for a built-in synchronous key, or null when the
/// map lacks the key. A set answers with an address that only says the key is
/// there.
///
/// # Safety
/// `map` is null or live, and `key` is a live value matching the map's key
/// descriptor and `kind`. The result is borrowed until the map changes.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_find(
    map: *const HewLayoutHashMap,
    key: *const c_void,
    kind: i32,
) -> *const c_void {
    // SAFETY: the caller guarantees a null or live map and a matching key.
    unsafe {
        let Some(map) = map.as_ref() else {
            return ptr::null();
        };
        let Some(kind) = HewMapDirectKeyKind::from_i32(kind) else {
            std::process::abort();
        };
        let found = match kind {
            HewMapDirectKeyKind::Bool => find_direct::<BoolKey>(map, key),
            HewMapDirectKeyKind::Scalar1 => find_direct::<Scalar1Key>(map, key),
            HewMapDirectKeyKind::Scalar2 => find_direct::<Scalar2Key>(map, key),
            HewMapDirectKeyKind::Scalar4 => find_direct::<Scalar4Key>(map, key),
            HewMapDirectKeyKind::Scalar8 => find_direct::<Scalar8Key>(map, key),
            HewMapDirectKeyKind::String => find_direct::<StringKey>(map, key),
            HewMapDirectKeyKind::Bytes => find_direct::<BytesKey>(map, key),
        };
        found.map_or(ptr::null(), |index| {
            slot_val(map.entries, index, map.stride, map.val_offset)
                .cast_const()
                .cast()
        })
    }
}

/// Resolve a direct-key probe in registers for the common non-staged case.
///
/// # Safety
/// `probe` is writable; `map` and `key` are validated live values matching `K`.
unsafe fn probe_ready_direct<K: DirectKey>(
    probe: *mut HewLayoutMapProbe,
    map: *mut HewLayoutHashMap,
    key: *const c_void,
    inserting: bool,
) {
    // SAFETY: caller guarantees live `map` and `key` matching `K`, and writable `probe`.
    unsafe {
        let m = &*map;
        if !inserting {
            let found = find_direct::<K>(m, key);
            write_ready_probe(
                probe,
                map,
                key,
                found.unwrap_or(0),
                0,
                false,
                found.is_some(),
            );
            return;
        }

        let cap = m.cap;
        match insertion_plan(cap, m.len, m.tombstones) {
            Some(InsertionPlan::Keep) => {}
            Some(InsertionPlan::Rehash(_)) | None => {
                probe_ready_slow::<K>(probe, map, key, false);
                return;
            }
        }

        let prepared = K::prepare(key);
        let hash = K::hash_prepared(m.hash_state, prepared);
        let tag = hash_tag(hash);
        let start = home_slot(m.hash_state, hash, cap);
        let mut index = start;
        let mut tombstone = None;
        loop {
            match *slot_state(m.entries, index, m.stride) {
                EMPTY => {
                    if tombstone.is_none()
                        && cap > CROWDED
                        && m.hash_state == HASH_STATE
                        && crowds_scan_entries(m.entries, cap, m.stride, index)
                    {
                        probe_ready_slow::<K>(probe, map, key, true);
                        return;
                    }
                    let index = tombstone.unwrap_or(index);
                    write_ready_probe(probe, map, key, index, tag, true, false);
                    return;
                }
                OCCUPIED => {
                    if slot_holds::<K>(m, index, tag, prepared) {
                        write_ready_probe(probe, map, key, index, tag, true, true);
                        return;
                    }
                }
                TOMBSTONE => {
                    tombstone.get_or_insert(index);
                }
                _ => unreachable!("map probe encountered an invalid slot state"),
            }
            index = next_slot(index, cap);
            if index == start {
                let index = tombstone.expect("a full probe must contain a tombstone");
                write_ready_probe(probe, map, key, index, tag, true, false);
                return;
            }
        }
    }
}

/// Begin and resolve a lookup or insertion probe for a built-in synchronous
/// key in one call, initializing caller-allocated `probe` directly to the ready
/// state for the commit endpoints (or clearing `*probe` and returning `false` on
/// invalid input).
///
/// # Panics
/// Panics if doubling the table capacity overflows.
///
/// # Safety
/// `probe` is writable storage for [`HewLayoutMapProbe`]. `map` and `key` are
/// live, match the map's key descriptor and `kind`, and remain exclusively
/// borrowed until commit or [`hew_hashmap_probe_free`]. `inserting` is zero for
/// lookup/removal and nonzero for insertion.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_ready(
    probe: *mut HewLayoutMapProbe,
    map: *mut HewLayoutHashMap,
    key: *const c_void,
    kind: i32,
    inserting: i32,
) -> bool {
    if probe.is_null() {
        crate::set_last_error("hew_hashmap_probe_ready: probe is null");
        return false;
    }
    if map.is_null() {
        // SAFETY: `probe` is non-null and writable.
        unsafe { probe.write(HewLayoutMapProbe::empty()) };
        crate::set_last_error("hew_hashmap_probe_ready: map is null");
        return false;
    }
    if key.is_null() {
        // SAFETY: `probe` is non-null and writable.
        unsafe { probe.write(HewLayoutMapProbe::empty()) };
        crate::set_last_error("hew_hashmap_probe_ready: key is null");
        return false;
    }
    let Some(kind) = HewMapDirectKeyKind::from_i32(kind) else {
        // SAFETY: `probe` is non-null and writable.
        unsafe { probe.write(HewLayoutMapProbe::empty()) };
        crate::set_last_error("hew_hashmap_probe_ready: unknown direct key kind");
        return false;
    };
    // SAFETY: `map` is non-null and live per contract.
    if unsafe { (*map).key_layout.value.size } != direct_key_size(kind) {
        // SAFETY: `probe` is non-null and writable.
        unsafe { probe.write(HewLayoutMapProbe::empty()) };
        crate::set_last_error("hew_hashmap_probe_ready: key size does not match direct key kind");
        return false;
    }
    let inserting = inserting != 0;
    // SAFETY: `probe` is writable; `map` and `key` are validated live values matching `kind`.
    unsafe {
        // Dispatch on `kind` once outside the probe loop.
        match kind {
            HewMapDirectKeyKind::Bool => probe_ready_direct::<BoolKey>(probe, map, key, inserting),
            HewMapDirectKeyKind::Scalar1 => {
                probe_ready_direct::<Scalar1Key>(probe, map, key, inserting);
            }
            HewMapDirectKeyKind::Scalar2 => {
                probe_ready_direct::<Scalar2Key>(probe, map, key, inserting);
            }
            HewMapDirectKeyKind::Scalar4 => {
                probe_ready_direct::<Scalar4Key>(probe, map, key, inserting);
            }
            HewMapDirectKeyKind::Scalar8 => {
                probe_ready_direct::<Scalar8Key>(probe, map, key, inserting);
            }
            HewMapDirectKeyKind::String => {
                probe_ready_direct::<StringKey>(probe, map, key, inserting);
            }
            HewMapDirectKeyKind::Bytes => {
                probe_ready_direct::<BytesKey>(probe, map, key, inserting);
            }
        }
    }
    true
}

#[inline]
unsafe fn probe_unarmed(probe: *const HewLayoutMapProbe) -> bool {
    // SAFETY: caller guarantees `probe` is null or points to a readable probe slot.
    probe.is_null() || unsafe { (*probe).map.is_null() }
}

/// # Safety
/// `probe` is live and uniquely driven; its borrowed operands remain live.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_step(probe: *mut HewLayoutMapProbe) -> i32 {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return HewMapProbeStatus::Ready as i32;
    }
    // SAFETY: forwarded unique probe contract.
    unsafe { (*probe).advance() as i32 }
}

/// # Panics
/// Panics if the probe has no pending callback request.
///
/// # Safety
/// The last step requested Hash or Eq. The returned key is borrowed until the
/// matching result is submitted or the probe is freed after callback drain.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_left(probe: *const HewLayoutMapProbe) -> *const c_void {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return ptr::null();
    }
    // SAFETY: the probe and the selected map slot are borrowed and live.
    unsafe {
        let probe = &*probe;
        let map = &*probe.map_ptr();
        match probe.phase {
            PHASE_HASH if probe.has_old_slot != 0 => {
                slot_key(map.entries, probe.old_slot, map.stride, map.key_offset).cast()
            }
            PHASE_HASH => probe.key,
            PHASE_EQUAL => slot_key(probe.entries, probe.index, map.stride, map.key_offset).cast(),
            _ => {
                crate::set_last_error("map probe has no callback operand");
                std::process::abort();
            }
        }
    }
}

/// Where the requested hash must start.
///
/// # Safety
/// `probe` is live.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_hash_state(probe: *const HewLayoutMapProbe) -> u64 {
    cabi_guard!(probe.is_null(), HASH_STATE);
    // SAFETY: the caller keeps the probe alive.
    unsafe { (*probe).hash_state }
}

/// # Safety
/// The last step requested Eq and the probe's key loan is still live.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_right(probe: *const HewLayoutMapProbe) -> *const c_void {
    cabi_guard!(probe.is_null(), ptr::null());
    // SAFETY: caller retains the query through this borrowed access.
    unsafe { (*probe).key }
}

/// # Safety
/// Submit exactly one result for the last `NeedHash` request; the callback has
/// completed and no longer accesses its borrowed operands.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_submit_hash(probe: *mut HewLayoutMapProbe, hash: u64) {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return;
    }
    // SAFETY: forwarded exclusive probe and completed callback contract.
    unsafe { (*probe).accept_hash(hash) };
}

/// # Panics
/// Panics if the probe did not request equality.
///
/// # Safety
/// Submit exactly one result for the last `NeedEq` request after its callback
/// has completed and released its operand loans.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_submit_eq(probe: *mut HewLayoutMapProbe, equal: bool) {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return;
    }
    // SAFETY: caller uniquely drives this live probe.
    unsafe {
        let probe = &mut *probe;
        if probe.phase != PHASE_EQUAL {
            crate::set_last_error("map probe did not request equality");
            std::process::abort();
        }
        if equal {
            probe.found = 1;
            probe.phase = PHASE_READY;
        } else {
            probe.next_slot();
        }
    }
}

/// Abandon an uncommitted probe without changing its map or releasing values,
/// freeing any staged resize buffer and disarming the caller-frame slot.
///
/// # Safety
/// `probe` is null or uniquely owned by its caller frame. Its active callback,
/// if any, has finished or been cancelled and drained before the receiver/key
/// loan ends. Calling this on an already disarmed or empty probe is a no-op.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_free(probe: *mut HewLayoutMapProbe) {
    if !probe.is_null() {
        // SAFETY: caller holds exclusive access to its probe slot.
        unsafe { (*probe).disarm() };
    }
}

#[inline]
unsafe fn ready_mut<'a>(probe: *mut HewLayoutMapProbe) -> &'a mut HewLayoutMapProbe {
    // SAFETY: caller passes a live, uniquely borrowed ready probe slot.
    let probe = unsafe { &mut *probe };
    probe.require_ready();
    probe
}

/// Reservation for one receiver update. The decision to detach remains
/// stable if another holder concurrently releases its reference.
struct MapWrite {
    slot: *mut *mut HewLayoutHashMap,
    shared: bool,
    backing: Option<BackingChange>,
    children: Option<DetachPermit>,
}

impl MapWrite {
    unsafe fn prepare_with_owner(
        slot: *mut *mut HewLayoutHashMap,
        source: *mut HewLayoutHashMap,
        shared: bool,
        cap: usize,
        staged: bool,
        owner: Option<&ValueOwner>,
    ) -> Result<Self, i32> {
        // SAFETY: `source` is a validated live handle in this exclusive receiver slot.
        unsafe {
            let map = &*source;
            let mut write = Self {
                slot,
                shared,
                backing: None,
                children: None,
            };
            if shared || staged {
                if let Some(owner) = owner {
                    let old = if shared {
                        None
                    } else {
                        Some(ManagedStorage {
                            identity: map.entries as usize,
                            bytes: super::managed::backing_bytes(map, map.cap)?,
                        })
                    };
                    let bytes = super::managed::backing_bytes(map, cap)?;
                    write.backing = Some(
                        owner
                            .prepare_backing_change(old, bytes, !shared)
                            .map_err(|_| hew_cabi::managed::HEAP_EXCEEDED)?,
                    );
                    if shared {
                        write.children =
                            Some(owned_value_budget::prepare_map_detach(owner, source)?);
                    }
                }
            }
            Ok(write)
        }
    }

    unsafe fn prepare(
        slot: *mut *mut HewLayoutHashMap,
        cap: usize,
        staged: bool,
        checked: bool,
    ) -> Result<Self, i32> {
        // SAFETY: the caller holds a live handle in this exclusive receiver slot.
        unsafe {
            let source = super::handle(slot);
            let map = source.as_ref().ok_or(hew_cabi::managed::UNDESCRIBED)?;
            let shared = map.owners.load(Ordering::Acquire) != 1;
            let owner = if checked && (shared || staged) {
                owned_value_budget::current_owner()
            } else {
                None
            };
            Self::prepare_with_owner(slot, source, shared, cap, staged, owner.as_ref())
        }
    }

    /// Give the slot a private copy, or leave the shared table there and
    /// return the status an entry refused its copy with.
    unsafe fn detach(
        mut self,
        entries: *mut u8,
        cap: usize,
        hash_state: u64,
    ) -> Result<*mut HewLayoutHashMap, i32> {
        // SAFETY: either the source or the staged rehash pins these slot bits.
        // No fallible step remains once the detached owners have been copied.
        unsafe {
            let old = *self.slot;
            let copy = || super::copy_map(&*old, entries, cap, hash_state);
            let detached = match &mut self.children {
                Some(children) => children.copying(copy),
                None => copy(),
            }?;
            if let Some(children) = self.children {
                if let Err(status) = children.commit_map(detached) {
                    drop(self.backing);
                    super::abandon_map(detached);
                    return Err(status);
                }
            }
            if let Some(backing) = self.backing {
                backing.commit((*detached).entries as usize);
            }
            self.slot.write(detached);
            owned_value_budget::with_value_owner(&None, || super::release_map(old, false));
            Ok(detached)
        }
    }

    unsafe fn publish(self, probe: &mut HewLayoutMapProbe) -> Result<*mut HewLayoutHashMap, i32> {
        // SAFETY: caller retains this probe's loans and has staged borrowed
        // operands. A private rehash moves entries. A shared one clones them,
        // and a refused clone changes neither the probe nor the slot.
        unsafe {
            if *self.slot != probe.map_ptr() {
                std::process::abort();
            }
            if self.shared {
                let detached = self.detach(probe.entries, probe.cap, probe.hash_state)?;
                // Staged scratch is still borrowed. Release those scratch bits
                // using the replacement's identical layout without dropping entries.
                if probe.is_staged() {
                    probe.free_staged();
                }
                probe.set_map(detached);
                probe.entries = (*detached).entries;
            } else {
                let old_entries = probe.publish_resize();
                if let Some(backing) = self.backing {
                    backing.commit((*probe.map_ptr()).entries as usize);
                }
                if let Some((entries, cap, stride, alignment)) = old_entries {
                    dealloc_layout_entries(entries, cap, stride, alignment);
                }
            }
            Ok(probe.map_ptr())
        }
    }
}

#[cold]
#[inline(never)]
unsafe fn ensure_unique_shared(
    slot: *mut *mut HewLayoutHashMap,
    map: *mut HewLayoutHashMap,
    checked: bool,
) -> Result<*mut HewLayoutHashMap, i32> {
    // SAFETY: the caller has exclusive access to this live owner slot.
    unsafe {
        let plan = MapWrite::prepare(slot, (*map).cap, false, checked)?;
        if plan.shared {
            plan.detach((*map).entries, (*map).cap, (*map).hash_state)
        } else {
            Ok(map)
        }
    }
}

#[inline]
pub(super) unsafe fn ensure_unique(
    slot: *mut *mut HewLayoutHashMap,
    checked: bool,
) -> Result<*mut HewLayoutHashMap, i32> {
    // SAFETY: the caller has exclusive access to this live owner slot.
    unsafe {
        let map = super::handle(slot);
        if map.is_null() {
            return Err(hew_cabi::managed::UNDESCRIBED);
        }
        if (*map).owners.load(Ordering::Acquire) == 1 {
            return Ok(map);
        }
        ensure_unique_shared(slot, map, checked)
    }
}

/// Move both owners out of a resolved entry. A miss leaves even a shared map
/// alone. Detach preserves slot positions, so no callback runs after the
/// uniqueness check. Until refill the tombstone makes abandonment an ordinary
/// removal, including when a consuming update callback faults.
///
/// # Safety
/// The caller holds a ready lookup probe for the exclusive owner in `slot`.
/// The typed outputs are writable and disjoint. On a quota refusal the caller
/// still owns the probe. Otherwise this call consumes it.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_open_slot_checked_layout(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    position: *mut i64,
    key: *mut c_void,
    value: *mut c_void,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: the probe pins a live map until commit. A checked detach
    // publishes an identical table or leaves all inputs untouched.
    unsafe {
        if probe.is_null()
            || (*probe).map.is_null()
            || position.is_null()
            || key.is_null()
            || value.is_null()
            || super::handle(slot) != (*probe).map_ptr()
            || (*probe).is_staged()
        {
            status.write(hew_cabi::managed::UNDESCRIBED);
            return false;
        }
        let p = &mut *probe;
        if !p.is_found() {
            p.map = ptr::null_mut();
            status.write(0);
            return false;
        }
        let map = match ensure_unique(slot, true) {
            Ok(map) => &mut *map,
            Err(error) => {
                status.write(error);
                return false;
            }
        };
        p.require_ready();
        let index = p.index;
        p.map = ptr::null_mut();
        let entries = map.entries;
        let stride = map.stride;
        let source_key = slot_key(entries, index, stride, map.key_offset);
        let source_value = slot_val(entries, index, stride, map.val_offset);
        position.write(i64::try_from(index).unwrap_or_else(|_| std::process::abort()));
        copy_slot_bytes(source_key, key.cast(), map.key_layout.value.size);
        copy_slot_bytes(source_value, value.cast(), map.val_layout.size);
        *slot_state(entries, index, stride) = TOMBSTONE;
        map.len -= 1;
        map.tombstones += 1;
        status.write(0);
        true
    }
}

/// Restore a resolved entry without probing, growing or acquiring any owner.
///
/// # Safety
/// `map`, `position` and the original key come from the same successful open,
/// with no intervening access. Both typed inputs transfer ownership.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_refill_slot_layout(
    map: *mut HewLayoutHashMap,
    position: i64,
    key: *const c_void,
    value: *const c_void,
) {
    // SAFETY: the caller holds the same private table. Check the saved slot
    // before accessing the payload, including on narrower targets.
    unsafe {
        let index = usize::try_from(position).unwrap_or_else(|_| std::process::abort());
        if map.is_null()
            || key.is_null()
            || value.is_null()
            || (*map).owners.load(Ordering::Acquire) != 1
            || index >= (*map).cap
            || *slot_state((*map).entries, index, (*map).stride) != TOMBSTONE
        {
            std::process::abort();
        }
        let map = &mut *map;
        let entries = map.entries;
        let stride = map.stride;
        let dest_key = slot_key(entries, index, stride, map.key_offset);
        let dest_value = slot_val(entries, index, stride, map.val_offset);
        copy_slot_bytes(key.cast(), dest_key, map.key_layout.value.size);
        copy_slot_bytes(value.cast(), dest_value, map.val_layout.size);
        *slot_state(entries, index, stride) = OCCUPIED;
        map.len += 1;
        map.tombstones -= 1;
    }
}

/// Remove a found entry after checking the full cost of a required detach.
/// A quota refusal leaves the ready probe and its owner slot intact.
/// # Safety
/// The probe and slot refer to the same map. All outputs are writable and disjoint.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_probe_remove_take_checked(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    out: *mut c_void,
    release_out: *mut *mut HewReleaseCursor,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: caller provides a live lookup probe and writable outputs.
    unsafe {
        status.write(hew_cabi::managed::UNDESCRIBED);
        if probe.is_null()
            || (*probe).map.is_null()
            || release_out.is_null()
            || super::handle(slot) != (*probe).map_ptr()
        {
            return false;
        }
        release_out.write(ptr::null_mut());
        if (*probe).is_found() {
            if (*(*probe).map_ptr()).val_layout.size > 0 && out.is_null() {
                return false;
            }
            match ensure_unique(slot, true) {
                Ok(map) => (*probe).set_map(map),
                Err(error) => {
                    status.write(error);
                    return false;
                }
            }
        }
        status.write(0);
        hew_hashmap_probe_remove_take(probe, slot, out, release_out)
    }
}

/// Remove a found element after checking the full cost of a required detach.
/// # Safety
/// The probe and slot refer to the same set. The outputs are writable and disjoint.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_probe_remove_checked(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    release_out: *mut *mut HewReleaseCursor,
    status: *mut i32,
) -> bool {
    // SAFETY: the set's zero-sized value does not need an output slot.
    unsafe {
        hew_hashmap_probe_remove_take_checked(probe, slot, ptr::null_mut(), release_out, status)
    }
}

/// # Safety
/// Consume one ready lookup probe whose receiver remains borrowed. No output
/// owner is acquired, and no user callback is invoked.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_contains(probe: *mut HewLayoutMapProbe) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    // SAFETY: forwarded ready probe ownership.
    unsafe {
        let p = ready_mut(probe);
        let found = p.is_found();
        p.disarm();
        found
    }
}

/// The stored value a ready lookup probe found, or null when the key is absent.
///
/// # Safety
/// `probe` is live and ready. The result borrows the map, not the probe, and
/// ends before any map mutation or release.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_value(probe: *const HewLayoutMapProbe) -> *const c_void {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return ptr::null();
    }
    // SAFETY: the caller lends a live probe over a live map.
    unsafe {
        (*probe).require_ready();
        if (*probe).is_found() {
            (*probe).value().cast_const().cast()
        } else {
            ptr::null()
        }
    }
}

/// # Safety
/// Consume a ready lookup probe. If present, `out` is aligned writable storage
/// for the map's value, disjoint from the map and key, and acquires one clone.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_get_clone(
    probe: *mut HewLayoutMapProbe,
    out: *mut c_void,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    // SAFETY: the caller transfers the ready probe and its live borrowed map.
    unsafe {
        let p = ready_mut(probe);
        let found = p.is_found();
        if found {
            let map = p.map_ptr();
            if out.is_null() && ((*map).val_layout.size > 0 || (*map).val_layout.clone_fn.is_some())
            {
                p.disarm();
                crate::set_last_error(
                    "hew_hashmap_probe_get_clone: out must hold the cloned value",
                );
                return false;
            }
            clone_layout_blob((*map).val_layout, p.value(), out.cast(), "map lookup value");
        }
        p.disarm();
        found
    }
}

/// # Safety
/// Consume a ready lookup probe. If present, copy the value's borrowed bits
/// into aligned `out`; its loan must end before any map mutation or release.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_get_borrow(
    probe: *mut HewLayoutMapProbe,
    out: *mut c_void,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    // SAFETY: output borrows the same live value and acquires no owner.
    unsafe {
        let p = ready_mut(probe);
        let found = p.is_found();
        if found && (*p.map_ptr()).val_layout.size > 0 {
            if out.is_null() {
                p.disarm();
                crate::set_last_error("hew_hashmap_probe_get_borrow: out is null");
                return false;
            }
            copy_slot_bytes(p.value(), out.cast(), (*p.map_ptr()).val_layout.size);
        }
        p.disarm();
        found
    }
}

/// # Safety
/// Consume a ready removal probe. A found value moves into aligned writable
/// `out`; the stored key is released. Caller captures any release fault.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_probe_remove_take(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    out: *mut c_void,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    if release_out.is_null() {
        // SAFETY: caller transferred exclusive ownership of `probe`; disarm it on fail-closed refusal.
        unsafe { (*probe).disarm() };
        return false;
    }
    // SAFETY: release_out is writable; clear it before checking remaining preconditions.
    unsafe { *release_out = ptr::null_mut() };
    // SAFETY: forwarded ready probe, live receiver and disjoint output contract.
    unsafe {
        let p = ready_mut(probe);
        if p.is_found() && (*p.map_ptr()).val_layout.size > 0 && out.is_null() {
            p.disarm();
            crate::set_last_error("hew_hashmap_probe_remove_take: out is null");
            return false;
        }
        let found = remove(p, slot, Some(out), release_out);
        p.disarm();
        found
    }
}

unsafe fn remove(
    probe: &HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    output: Option<*mut c_void>,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    use crate::release_walker::{release_or_detach, StackSlot};
    // SAFETY: the caller provides a disjoint writable cursor output.
    unsafe { *release_out = ptr::null_mut() };
    if !probe.is_found() {
        return false;
    }
    // SAFETY: the ready probe identifies one occupied entry in the exclusively
    // borrowed map. It changes ownership without an intervening callback request.
    unsafe {
        let map = &mut *ensure_unique(slot, false).unwrap_or_else(|_| std::process::abort());
        let key_layout = map.key_layout.value;
        let val_layout = map.val_layout;
        let key = slot_key(map.entries, probe.index, map.stride, map.key_offset);
        let value = slot_val(map.entries, probe.index, map.stride, map.val_offset);
        if key_layout.can_direct_drop()
            || (key_layout.drop_fn.is_none() && key_layout.release_start.is_none())
        {
            let mut key_buf = StackSlot::new(key_layout.size, key_layout.align);
            if key_layout.size > 0 {
                ptr::copy_nonoverlapping(key, key_buf.as_mut_ptr(), key_layout.size);
            }
            let mut val_buf = StackSlot::new(
                if output.is_some() { 0 } else { val_layout.size },
                val_layout.align,
            );
            let displaced_val = if let Some(output) = output {
                if val_layout.size > 0 {
                    ptr::copy_nonoverlapping(value, output.cast(), val_layout.size);
                }
                false
            } else {
                if val_layout.size > 0 {
                    ptr::copy_nonoverlapping(value, val_buf.as_mut_ptr(), val_layout.size);
                }
                true
            };
            *slot_state(map.entries, probe.index, map.stride) = TOMBSTONE;
            map.len -= 1;
            map.tombstones += 1;
            // End the map borrow before running any direct drop.
            let _ = map;
            let _ = release_or_detach(key_buf.as_mut_ptr().cast(), key_layout);
            if displaced_val {
                *release_out = release_or_detach(val_buf.as_mut_ptr().cast(), val_layout);
            }
            return true;
        }
        let mut displaced = vec![HewReleaseCursor::detached(key.cast(), key_layout)];
        if let Some(output) = output {
            if val_layout.size > 0 {
                ptr::copy_nonoverlapping(value, output.cast(), val_layout.size);
            }
        } else {
            displaced.push(HewReleaseCursor::detached(value.cast(), val_layout));
        }
        *slot_state(map.entries, probe.index, map.stride) = TOMBSTONE;
        map.len -= 1;
        map.tombstones += 1;
        *release_out = HewReleaseCursor::join(displaced);
    }
    true
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum InsertMode {
    Clone,
    TakeValue,
    TakeElement,
    RawTransfer,
}

type ValuePermit = Option<crate::owned_value_budget::materialize::MaterializationPermit>;

/// Whether releasing a value of `layout` runs no user code, cannot fail and
/// does not wait, so an insertion can finish it in place.
#[inline]
const fn can_direct_drop_or_noop(layout: &HewValueLayout) -> bool {
    layout.release_start.is_none() && (layout.drop_fn.is_none() || layout.can_direct_drop())
}

#[inline]
const fn is_plain_copy_layout(layout: &HewValueLayout) -> bool {
    matches!(
        layout.ownership_kind,
        hew_cabi::value::HewTypeOwnershipKind::Plain
    ) && layout.clone_fn.is_none()
        && layout.drop_fn.is_none()
        && layout.release_start.is_none()
}

/// Canonical compiler-certified `string` handle (no user-authored `Clone`/`close`).
#[inline]
const fn is_canonical_string_layout(layout: &HewValueLayout) -> bool {
    layout.can_direct_drop()
        && matches!(
            layout.ownership_kind,
            hew_cabi::value::HewTypeOwnershipKind::String
        )
        && layout.size == core::mem::size_of::<*mut hew_cabi::string::HewString>()
        && layout.release_start.is_none()
}

unsafe fn input_permit_with_owner(
    owner: &ValueOwner,
    layout: *const hew_cabi::value::HewValueLayout,
    slot: *const c_void,
    copied: bool,
) -> Result<ValuePermit, i32> {
    use crate::owned_value_budget::materialize::{HewManagedInput, MaterializationPermit};
    // SAFETY: the map retains its field descriptor throughout this transaction.
    let empty = unsafe {
        (*layout).size == 0
            && (*layout)
                .managed
                .as_ref()
                .is_some_and(|managed| managed.visit.is_none() && managed.slot_bytes == 0)
    };
    if slot.is_null() && empty {
        return Ok(None);
    }
    let inputs = [HewManagedInput {
        layout,
        slot,
        copies: u64::from(copied),
        consume: u8::from(!copied),
    }];
    // SAFETY: the probe pins this input until commit or cancellation.
    unsafe { MaterializationPermit::prepare(owner.clone(), 0, &inputs).map(Some) }
}

pub(super) unsafe fn input_permit(
    layout: *const hew_cabi::value::HewValueLayout,
    slot: *const c_void,
    copied: bool,
) -> Result<ValuePermit, i32> {
    let Some(owner) = crate::owned_value_budget::current_owner() else {
        return Ok(None);
    };
    // SAFETY: caller upholds live layout and input slot contracts.
    unsafe { input_permit_with_owner(&owner, layout, slot, copied) }
}

/// Copy a value and charge the copy. A refusal leaves `out` without an owner.
pub(super) unsafe fn copy_input(
    mut permit: ValuePermit,
    layout: &hew_cabi::value::HewValueLayout,
    source: *const c_void,
    out: *mut c_void,
) -> Result<(), i32> {
    // SAFETY: the caller lends a live source and disjoint writable storage.
    unsafe {
        if permit.is_none() {
            return try_clone_blob(*layout, source.cast(), out.cast(), "map copy");
        }
        copying(&mut permit, || {
            try_clone_blob(*layout, source.cast(), out.cast(), "map copy")
        })?;
        adopt_input(permit, layout, out).inspect_err(|_| abandon_value(out, *layout))
    }
}

/// Charge an initialized slot. A refusal leaves the value there uncharged.
pub(super) unsafe fn adopt_input(
    permit: ValuePermit,
    layout: &hew_cabi::value::HewValueLayout,
    slot: *const c_void,
) -> Result<(), i32> {
    // SAFETY: the ordinary copy/move just initialized this reserved slot.
    permit.map_or(Ok(()), |permit| unsafe { permit.commit_copy(layout, slot) })
}

unsafe fn insert(
    probe: &mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    value: *const c_void,
    mode: InsertMode,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    // SAFETY: raw glue uses its enclosing materialization permit, if bounded.
    unsafe {
        let write = MapWrite::prepare(slot, probe.cap, probe.is_staged(), false)
            .unwrap_or_else(|_| std::process::abort());
        let inserted = insert_prepared(probe, value, mode, release_out, None, None, write)
            .unwrap_or_else(|status| {
                abort_layout_clone(format!("map insert: clone callback returned {status}"))
            });
        probe.disarm();
        inserted
    }
}

struct InsertScratch {
    ptr: *mut u8,
    key_offset: usize,
    val_offset: usize,
    key_layout: HewValueLayout,
    value_layout: HewValueLayout,
    /// Whether the slot holds a charged copy. A moved input stays its
    /// caller's until the insertion commits.
    key_live: bool,
    val_live: bool,
}

impl Drop for InsertScratch {
    fn drop(&mut self) {
        // SAFETY: a live slot is an initialized owner inside this one entry,
        // and releasing it takes its bits out of the entry first.
        unsafe {
            if self.val_live {
                let value = self.ptr.add(self.val_offset);
                release_abandoned_value(value.cast(), self.value_layout);
            }
            if self.key_live {
                let key = self.ptr.add(self.key_offset);
                release_abandoned_value(key.cast(), self.key_layout);
            }
        }
    }
}

/// Overwrite an existing entry and release or detach the displaced old value
/// first, then any incoming duplicate key second.
///
/// # Safety
/// `destination_value`, `val`, and `key` point to valid initialized slots of
/// `value_layout` and `key_layout`. Caller has ended any live borrows of the
/// map after this function copies into `destination_value`.
unsafe fn finish_overwrite(
    destination_value: *mut u8,
    val: *const u8,
    key: *mut u8,
    key_layout: HewValueLayout,
    value_layout: HewValueLayout,
    drop_dup_key: bool,
    guard: &mut InsertScratch,
) -> *mut HewReleaseCursor {
    use crate::release_walker::{release_or_detach, StackSlot};
    // SAFETY: caller guarantees valid disjoint slots and layouts.
    unsafe {
        let value_no_drop = value_layout.drop_fn.is_none() && value_layout.release_start.is_none();
        let key_no_drop = key_layout.drop_fn.is_none() && key_layout.release_start.is_none();
        if value_no_drop {
            if value_layout.size > 0 {
                copy_slot_bytes(val, destination_value, value_layout.size);
            }
            guard.val_live = false;
            if drop_dup_key {
                guard.key_live = false;
                if !key_no_drop {
                    return release_or_detach(key.cast(), key_layout);
                }
            }
            return ptr::null_mut();
        }
        if value_layout.can_direct_drop() {
            let mut old_val_buf = StackSlot::new(value_layout.size, value_layout.align);
            if value_layout.size > 0 {
                copy_slot_bytes(
                    destination_value,
                    old_val_buf.as_mut_ptr(),
                    value_layout.size,
                );
                copy_slot_bytes(val, destination_value, value_layout.size);
            }
            guard.val_live = false;
            if drop_dup_key {
                guard.key_live = false;
            }
            let _ = release_or_detach(old_val_buf.as_mut_ptr().cast(), value_layout);
            return if drop_dup_key && !key_no_drop {
                release_or_detach(key.cast(), key_layout)
            } else {
                ptr::null_mut()
            };
        }
        let mut displaced = vec![HewReleaseCursor::detached(
            destination_value.cast(),
            value_layout,
        )];
        if value_layout.size > 0 {
            copy_slot_bytes(val, destination_value, value_layout.size);
        }
        guard.val_live = false;
        if drop_dup_key {
            guard.key_live = false;
            if !key_no_drop {
                displaced.push(HewReleaseCursor::detached(key.cast(), key_layout));
            }
        }
        HewReleaseCursor::join(displaced)
    }
}

/// Commit a ready insertion. A refused copy returns its status and leaves the
/// probe, the map and the caller's owners as they were.
unsafe fn insert_prepared(
    probe: &mut HewLayoutMapProbe,
    value: *const c_void,
    mode: InsertMode,
    release_out: *mut *mut HewReleaseCursor,
    key_permit: ValuePermit,
    value_permit: ValuePermit,
    write: MapWrite,
) -> Result<bool, i32> {
    use crate::release_walker::StackSlot;
    // SAFETY: snapshot geometry before allocating or changing the map.
    let (key_layout, value_layout, stride, key_offset, val_offset) = unsafe {
        let map = probe.map_ptr();
        (
            (*map).key_layout.value,
            (*map).val_layout,
            (*map).stride,
            (*map).key_offset,
            (*map).val_offset,
        )
    };
    let alignment = key_layout.align.max(value_layout.align);
    if mode == InsertMode::Clone && value.is_null() && value_layout.clone_fn.is_some() {
        abort_layout_clone("map insert value: clone callback requires a non-null input slot");
    }
    // Stage inputs before publishing a resize: copying ingress may borrow the
    // old map's own slots, which cease to exist when storage is committed.
    // SAFETY: map construction verified the allocation and field geometry.
    let mut scratch_buf = unsafe { StackSlot::new(stride, alignment) };
    let scratch = scratch_buf.as_mut_ptr();
    let mut guard = InsertScratch {
        ptr: scratch,
        key_offset,
        val_offset,
        key_layout,
        value_layout,
        key_live: false,
        val_live: false,
    };
    // SAFETY: scratch contains one aligned map slot; the input contracts name
    // matching initialized key/value blobs. Raw transfers still borrow the
    // caller's owner until all slot updates commit below.
    unsafe {
        let key = scratch.add(key_offset);
        let val = scratch.add(val_offset);
        if matches!(mode, InsertMode::Clone | InsertMode::TakeValue) {
            copy_input(key_permit, &key_layout, probe.key.cast(), key.cast())?;
            guard.key_live = true;
        } else {
            if key_layout.size > 0 {
                copy_slot_bytes(probe.key.cast::<u8>(), key, key_layout.size);
            }
            adopt_input(key_permit, &key_layout, key.cast())?;
        }
        if mode == InsertMode::Clone {
            copy_input(value_permit, &value_layout, value, val.cast())?;
            guard.val_live = true;
        } else {
            if value_layout.size > 0 {
                copy_slot_bytes(value.cast::<u8>(), val, value_layout.size);
            }
            adopt_input(value_permit, &value_layout, val.cast())?;
        }
        let map = &mut *write.publish(probe)?;
        let destination_key = slot_key(map.entries, probe.index, stride, key_offset);
        let destination_value = slot_val(map.entries, probe.index, stride, val_offset);
        if !probe.is_found() {
            if key_layout.size > 0 {
                copy_slot_bytes(key, destination_key, key_layout.size);
            }
            guard.key_live = false;
            let state = slot_state(map.entries, probe.index, stride);
            if *state == TOMBSTONE {
                map.tombstones -= 1;
            }
            occupy(map.entries, probe.index, stride, key_offset, probe.tag);
            map.len += 1;
            if value_layout.size > 0 {
                copy_slot_bytes(val, destination_value, value_layout.size);
            }
            guard.val_live = false;
            drop(guard);
            *release_out = ptr::null_mut();
            return Ok(true);
        }
        let _ = map;
        *release_out = finish_overwrite(
            destination_value,
            val,
            key,
            key_layout,
            value_layout,
            mode != InsertMode::RawTransfer,
            &mut guard,
        );
        drop(guard);
    }
    Ok(false)
}

/// Commit an unbudgeted insertion directly into an unshared, non-staged table
/// without staging scratch or materialization permits. Handles plain copyable
/// entries, moved (`TakeElement`) new insertions of any type, moved overwrites
/// whose displaced value and duplicate key are no-drop or `DIRECT_DROP`, and
/// cloned overwrites of plain values under plain or canonical string keys.
///
/// # Safety
/// `p` is ready for `source`, `source` is uniquely owned (`owners == 1`), no
/// resize is staged, `release_out` is writable, and the layout preconditions
/// checked by `insert_checked` hold.
#[inline]
unsafe fn insert_in_place_unbudgeted(
    p: &mut HewLayoutMapProbe,
    source: *mut HewLayoutHashMap,
    value: *const c_void,
    mode: InsertMode,
    key_layout: &HewValueLayout,
    val_layout: &HewValueLayout,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    use crate::release_walker::StackSlot;
    // SAFETY: caller established exclusive live table, ready probe, and matching descriptors.
    unsafe {
        let map = &mut *source;
        let idx = p.index;
        let stride = map.stride;
        let entries = map.entries;
        let key_offset = map.key_offset;
        let val_offset = map.val_offset;
        *release_out = ptr::null_mut();
        if !p.is_found() {
            copy_slot_bytes(
                p.key.cast(),
                slot_key(entries, idx, stride, key_offset),
                key_layout.size,
            );
            copy_slot_bytes(
                value.cast(),
                slot_val(entries, idx, stride, val_offset),
                val_layout.size,
            );
            let state = slot_state(entries, idx, stride);
            if *state == TOMBSTONE {
                map.tombstones -= 1;
            }
            occupy(entries, idx, stride, key_offset, p.tag);
            map.len += 1;
            p.disarm();
            return true;
        }
        let dst_val = slot_val(entries, idx, stride, val_offset);
        if let Some(drop_fn) = val_layout.drop_fn {
            let mut old_val_buf = StackSlot::new(val_layout.size, val_layout.align);
            copy_slot_bytes(dst_val, old_val_buf.as_mut_ptr(), val_layout.size);
            copy_slot_bytes(value.cast(), dst_val, val_layout.size);
            // End map borrow before invoking direct drop; `source` pins `CodeRoot`.
            let _ = map;
            drop_fn(old_val_buf.as_mut_ptr().cast());
        } else {
            copy_slot_bytes(value.cast(), dst_val, val_layout.size);
        }
        if mode == InsertMode::TakeElement {
            if let Some(drop_fn) = key_layout.drop_fn {
                drop_fn(p.key.cast_mut());
            }
        }
        p.disarm();
        false
    }
}

unsafe fn insert_checked(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    value: *const c_void,
    mode: InsertMode,
    release_out: *mut *mut HewReleaseCursor,
    status: *mut i32,
) -> bool {
    // SAFETY: refusal leaves this unique probe and its operands untouched;
    // success consumes it through the same ordinary insertion implementation.
    unsafe {
        status.write(0);
        let p = &mut *probe;
        let source = super::handle(slot);
        if source.is_null() {
            status.write(hew_cabi::managed::UNDESCRIBED);
            return false;
        }
        let shared = (*source).owners.load(Ordering::Acquire) != 1;
        let owner = owned_value_budget::current_owner();
        let map_ptr = p.map_ptr();
        let key_layout = &(*map_ptr).key_layout.value;
        let val_layout = &(*map_ptr).val_layout;
        if owner.is_none() && !shared && !p.is_staged() && source == map_ptr {
            let can_fast_in_place = (is_plain_copy_layout(key_layout)
                && is_plain_copy_layout(val_layout))
                || (mode == InsertMode::TakeElement
                    && (!p.is_found()
                        || (can_direct_drop_or_noop(key_layout)
                            && can_direct_drop_or_noop(val_layout))))
                || (mode == InsertMode::Clone
                    && p.is_found()
                    && (is_plain_copy_layout(key_layout)
                        || is_canonical_string_layout(key_layout))
                    && is_plain_copy_layout(val_layout));
            if can_fast_in_place {
                p.require_ready();
                return insert_in_place_unbudgeted(
                    p,
                    source,
                    value,
                    mode,
                    key_layout,
                    val_layout,
                    release_out,
                );
            }
        }
        insert_checked_slow(
            p,
            slot,
            source,
            shared,
            owner.as_ref(),
            value,
            mode,
            release_out,
            status,
        )
    }
}

#[cold]
#[inline(never)]
#[expect(
    clippy::too_many_arguments,
    reason = "out-of-line slow path preserves all validated operands from insert_checked"
)]
unsafe fn insert_checked_slow(
    p: &mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    source: *mut HewLayoutHashMap,
    shared: bool,
    owner: Option<&ValueOwner>,
    value: *const c_void,
    mode: InsertMode,
    release_out: *mut *mut HewReleaseCursor,
    status: *mut i32,
) -> bool {
    // SAFETY: caller validated `p`, `source`, `release_out`, and `status`.
    unsafe {
        let map = &*p.map_ptr();
        let write =
            match MapWrite::prepare_with_owner(slot, source, shared, p.cap, p.is_staged(), owner) {
                Ok(write) => write,
                Err(error) => {
                    status.write(error);
                    return false;
                }
            };
        let (key, value_permit) = if let Some(owner) = owner {
            let key = match input_permit_with_owner(
                owner,
                &raw const map.key_layout.value,
                p.key,
                matches!(mode, InsertMode::Clone | InsertMode::TakeValue),
            ) {
                Ok(permit) => permit,
                Err(error) => {
                    status.write(error);
                    return false;
                }
            };
            let value_permit = match input_permit_with_owner(
                owner,
                &raw const map.val_layout,
                value,
                mode == InsertMode::Clone,
            ) {
                Ok(permit) => permit,
                Err(error) => {
                    status.write(error);
                    return false;
                }
            };
            (key, value_permit)
        } else {
            (None, None)
        };
        p.require_ready();
        match insert_prepared(p, value, mode, release_out, key, value_permit, write) {
            Ok(inserted) => {
                p.disarm();
                inserted
            }
            Err(error) => {
                status.write(error);
                false
            }
        }
    }
}

/// Copy one found value only after its typed clone plan fits. A value that
/// refuses its copy also returns its status here.
/// # Safety
/// Probe/output satisfy get-clone; refusal preserves the ready probe for
/// `hew_hashmap_probe_free` and leaves the value output uninitialized.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_probe_get_clone_checked(
    probe: *mut HewLayoutMapProbe,
    out: *mut c_void,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: the caller supplies writable status; clear before inspecting remaining args.
    unsafe { status.write(0) };
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        // SAFETY: status verified non-null above.
        unsafe { status.write(hew_cabi::managed::UNDESCRIBED) };
        return false;
    }
    // SAFETY: the source map retains this descriptor and found slot.
    unsafe {
        let p = &mut *probe;
        if !p.is_found() {
            p.require_ready();
            p.disarm();
            return false;
        }
        let layout = &(*p.map_ptr()).val_layout;
        if (layout.size > 0 || layout.clone_fn.is_some()) && out.is_null() {
            status.write(hew_cabi::managed::UNDESCRIBED);
            return false;
        }
        let src = p.value();
        let Some(owner) = owned_value_budget::current_owner() else {
            p.require_ready();
            if is_plain_copy_layout(layout) {
                copy_slot_bytes(src, out.cast(), layout.size);
            } else if let Err(error) = try_clone_blob(*layout, src, out.cast(), "map copy") {
                status.write(error);
                return false;
            }
            p.disarm();
            return true;
        };
        let permit = match input_permit_with_owner(&owner, layout, src.cast(), true) {
            Ok(permit) => permit,
            Err(error) => {
                status.write(error);
                return false;
            }
        };
        p.require_ready();
        if let Err(error) = copy_input(permit, layout, src.cast(), out) {
            status.write(error);
            return false;
        }
        p.disarm();
        true
    }
}

const fn requires_value_pointer(layout: HewValueLayout, clone_semantics: bool) -> bool {
    layout.size > 0
        || layout.drop_fn.is_some()
        || layout.release_start.is_some()
        || (clone_semantics && layout.clone_fn.is_some())
}

/// Checked copied insertion; refusal preserves the ready probe and all loans.
/// # Safety
/// Arguments satisfy insert-clone and status is a writable compiler output.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_probe_insert_clone_checked(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    value: *const c_void,
    release_out: *mut *mut HewReleaseCursor,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: status is writable; guard remaining required pointers before forwarding.
    unsafe { status.write(0) };
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } || slot.is_null() || release_out.is_null() {
        // SAFETY: status verified non-null above.
        unsafe { status.write(hew_cabi::managed::UNDESCRIBED) };
        return false;
    }
    // SAFETY: caller guarantees `probe` points to a live probe attached to a live map.
    let val_layout = unsafe { (*(*probe).map_ptr()).val_layout };
    if value.is_null() && requires_value_pointer(val_layout, true) {
        // SAFETY: status verified non-null above.
        unsafe { status.write(hew_cabi::managed::UNDESCRIBED) };
        return false;
    }
    // SAFETY: forwarded ready probe, matching input and checked output contracts.
    unsafe { insert_checked(probe, slot, value, InsertMode::Clone, release_out, status) }
}

/// Checked insertion that moves the key and the value. A key the map already
/// holds is released. Refusal preserves the probe and both input owners.
/// # Safety
/// Arguments satisfy insert-take-entry and status is a writable compiler output.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_probe_insert_take_checked(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    value: *const c_void,
    release_out: *mut *mut HewReleaseCursor,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: status is writable; guard remaining required pointers before forwarding.
    unsafe { status.write(0) };
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } || slot.is_null() || release_out.is_null() {
        // SAFETY: status verified non-null above.
        unsafe { status.write(hew_cabi::managed::UNDESCRIBED) };
        return false;
    }
    // SAFETY: caller guarantees `probe` points to a live probe attached to a live map.
    let val_layout = unsafe { (*(*probe).map_ptr()).val_layout };
    if value.is_null() && requires_value_pointer(val_layout, false) {
        // SAFETY: status verified non-null above.
        unsafe { status.write(hew_cabi::managed::UNDESCRIBED) };
        return false;
    }
    // SAFETY: forwarded ready probe, matching input and checked output contracts.
    unsafe {
        insert_checked(
            probe,
            slot,
            value,
            InsertMode::TakeElement,
            release_out,
            status,
        )
    }
}

/// Checked copied set insertion using the map's shared ownership transaction.
/// # Safety
/// Arguments satisfy set insert-clone and status is writable.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_probe_insert_clone_checked(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    release_out: *mut *mut HewReleaseCursor,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: status is writable; guard remaining required pointers before forwarding.
    unsafe { status.write(0) };
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } || slot.is_null() || release_out.is_null() {
        // SAFETY: status verified non-null above.
        unsafe { status.write(hew_cabi::managed::UNDESCRIBED) };
        return false;
    }
    // SAFETY: the set's value descriptor is the canonical plain zero-width slot.
    unsafe {
        insert_checked(
            probe,
            slot,
            ptr::null(),
            InsertMode::Clone,
            release_out,
            status,
        )
    }
}

/// Checked affine set insertion using the map's shared ownership transaction.
/// # Safety
/// Arguments satisfy set insert-take and status is writable.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_probe_insert_take_checked(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    release_out: *mut *mut HewReleaseCursor,
    status: *mut i32,
) -> bool {
    cabi_guard!(status.is_null(), false);
    // SAFETY: status is writable; guard remaining required pointers before forwarding.
    unsafe { status.write(0) };
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } || slot.is_null() || release_out.is_null() {
        // SAFETY: status verified non-null above.
        unsafe { status.write(hew_cabi::managed::UNDESCRIBED) };
        return false;
    }
    // SAFETY: the set's value descriptor is the canonical plain zero-width slot.
    unsafe {
        insert_checked(
            probe,
            slot,
            ptr::null(),
            InsertMode::TakeElement,
            release_out,
            status,
        )
    }
}

/// # Safety
/// Consume a ready insertion probe and copy its borrowed key/value into the
/// map. `value` matches the map descriptor. Caller captures release faults.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_probe_insert_clone(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    value: *const c_void,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    // SAFETY: caller guarantees `probe` is live and attached to a live map.
    let val_layout = unsafe { (*(*probe).map_ptr()).val_layout };
    if release_out.is_null() || (value.is_null() && requires_value_pointer(val_layout, true)) {
        // SAFETY: caller transferred exclusive ownership of `probe`; disarm on fail-closed refusal.
        unsafe { (*probe).disarm() };
        if !release_out.is_null() {
            // SAFETY: caller provided a writable release output slot.
            unsafe { *release_out = ptr::null_mut() };
        }
        return false;
    }
    // SAFETY: forwarded live insertion operands and ready probe ownership.
    unsafe {
        insert(
            ready_mut(probe),
            slot,
            value,
            InsertMode::Clone,
            release_out,
        )
    }
}

/// # Safety
/// Consume a ready insertion probe, copy its borrowed key and transfer one
/// independent value owner into the map. Caller captures release faults.
pub unsafe extern "C-unwind" fn hew_hashmap_probe_insert_take(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    value: *const c_void,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    // SAFETY: caller guarantees `probe` is live and attached to a live map.
    let val_layout = unsafe { (*(*probe).map_ptr()).val_layout };
    if release_out.is_null() || (value.is_null() && requires_value_pointer(val_layout, false)) {
        // SAFETY: caller transferred exclusive ownership of `probe` and any non-null `value`.
        unsafe { (*probe).disarm() };
        if !value.is_null() {
            // SAFETY: discharge transferred value owner on fail-closed refusal.
            unsafe {
                release_abandoned_value(value, val_layout);
            }
        }
        if !release_out.is_null() {
            // SAFETY: caller provided a writable release output slot.
            unsafe { *release_out = ptr::null_mut() };
        }
        return false;
    }
    // SAFETY: forwarded key loan, value transfer and ready probe ownership.
    unsafe {
        insert(
            ready_mut(probe),
            slot,
            value,
            InsertMode::TakeValue,
            release_out,
        )
    }
}

/// # Safety
/// Consume a ready set insertion probe. Copy its borrowed element into the set
/// when new. A duplicate copy is released; caller captures release faults.
pub unsafe extern "C-unwind" fn hew_hashset_probe_insert_clone(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    if release_out.is_null() {
        // SAFETY: caller transferred exclusive ownership of `probe`; disarm on fail-closed refusal.
        unsafe { (*probe).disarm() };
        return false;
    }
    // SAFETY: a set probe's value descriptor is the plain zero-sized marker.
    unsafe {
        insert(
            ready_mut(probe),
            slot,
            ptr::null(),
            InsertMode::Clone,
            release_out,
        )
    }
}

/// Move one key and one value into the map without running either `clone`. A
/// key the map already holds is released, and the value replaces the old one.
///
/// A decoder builds its maps and sets with this and the entry below before any
/// account holds them, so what they release is in none.
///
/// # Safety
/// Consume a ready insertion probe. Its key and `value` are independent owners
/// matching the map descriptors, and neither is released by the caller.
/// `release_out` is writable; capture its release faults.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_probe_insert_take_entry(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    value: *const c_void,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    owned_value_budget::with_value_owner(&None, || {
        // SAFETY: the caller transfers both owners with the ready probe.
        unsafe {
            insert(
                ready_mut(probe),
                slot,
                value,
                InsertMode::TakeElement,
                release_out,
            )
        }
    })
}

/// # Safety
/// Consume a ready set insertion probe and its independent element owner. The
/// set takes it when new and releases it when duplicate. Capture release faults.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_probe_insert_take(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    if release_out.is_null() {
        // SAFETY: caller transferred exclusive ownership of `probe` and `probe.key`;
        // disarm the probe and release the transferred element owner.
        unsafe {
            let key_layout = (*(*probe).map_ptr()).key_layout.value;
            let key = (*probe).key;
            (*probe).disarm();
            if !key.is_null() {
                release_abandoned_value(key, key_layout);
            }
        }
        return false;
    }
    owned_value_budget::with_value_owner(&None, || {
        // SAFETY: the caller transfers the query owner; a set's value is plain ZST.
        unsafe {
            insert(
                ready_mut(probe),
                slot,
                ptr::null(),
                InsertMode::TakeElement,
                release_out,
            )
        }
    })
}

/// # Safety
/// Consume a ready set removal probe, releasing a found element. The query is
/// still borrowed and caller-owned; capture any element release fault.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_probe_remove(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    release_out: *mut *mut HewReleaseCursor,
) -> bool {
    // SAFETY: `probe` is null or points to a live caller-frame probe slot.
    if unsafe { probe_unarmed(probe) } {
        return false;
    }
    if release_out.is_null() {
        // SAFETY: caller transferred exclusive ownership of `probe`; disarm on fail-closed refusal.
        unsafe { (*probe).disarm() };
        return false;
    }
    // SAFETY: the set probe borrows its wrapped map, whose value is plain ZST.
    unsafe {
        let p = ready_mut(probe);
        let found = remove(p, slot, None, release_out);
        p.disarm();
        found
    }
}

/// The synchronous C ABI uses the same state machine. Generated Hew code
/// drives requests through its own checked continuation protocol instead.
pub(super) unsafe fn drive(
    probe: &mut HewLayoutMapProbe,
    map: *mut HewLayoutHashMap,
    key: *const c_void,
    inserting: bool,
    fault: *mut *mut c_void,
) -> Result<(), i32> {
    let probe_ptr: *mut HewLayoutMapProbe = probe;
    // SAFETY: the C entry point validated a live receiver and matching key.
    let ok = unsafe { hew_hashmap_probe_begin(probe_ptr, map, key, i32::from(inserting)) };
    debug_assert!(ok);
    loop {
        // SAFETY: this driver uniquely owns the probe and never suspends.
        let result = unsafe {
            match (*probe_ptr).advance() {
                HewMapProbeStatus::Ready => return Ok(()),
                HewMapProbeStatus::NeedHash => {
                    let Some(hash) = (*map).key_layout.hash_fn else {
                        crate::set_last_error("synchronous map operation requires a hash callback");
                        std::process::abort();
                    };
                    key_hash(
                        hash,
                        (*probe_ptr).hash_state,
                        hew_hashmap_probe_left(probe_ptr),
                        fault,
                    )
                    .map(|value| hew_hashmap_probe_submit_hash(probe_ptr, value))
                }
                HewMapProbeStatus::NeedEq => {
                    let Some(equal) = (*map).key_layout.eq_fn else {
                        crate::set_last_error(
                            "synchronous map operation requires an equality callback",
                        );
                        std::process::abort();
                    };
                    key_eq(
                        equal,
                        hew_hashmap_probe_left(probe_ptr),
                        hew_hashmap_probe_right(probe_ptr),
                        fault,
                    )
                    .map(|value| hew_hashmap_probe_submit_eq(probe_ptr, value))
                }
            }
        };
        if let Err(status) = result {
            // SAFETY: the callback finished without transferring any input;
            // freeing the probe drops raw staging storage only.
            unsafe { hew_hashmap_probe_free(probe_ptr) };
            return Err(status);
        }
    }
}

pub(super) unsafe fn get_pointer(probe: *mut HewLayoutMapProbe) -> *const c_void {
    // SAFETY: the caller transfers the ready probe; returned storage remains
    // borrowed from its caller-owned map.
    unsafe {
        let p = ready_mut(probe);
        let value = if p.is_found() {
            p.value().cast()
        } else {
            ptr::null()
        };
        p.disarm();
        value
    }
}

pub(super) unsafe fn remove_drop(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
) -> bool {
    // SAFETY: the caller transfers a ready removal probe and captures releases.
    unsafe {
        let mut cursor = ptr::null_mut();
        let p = ready_mut(probe);
        let found = remove(p, slot, None, &raw mut cursor);
        p.disarm();
        hew_release_sync(cursor);
        found
    }
}

pub(super) unsafe fn insert_transfer(
    probe: *mut HewLayoutMapProbe,
    slot: *mut *mut HewLayoutHashMap,
    value: *const c_void,
) -> bool {
    // SAFETY: the C transfer-in contract lends independent owners, taking the
    // value on both paths and the key only for a new entry.
    unsafe {
        let mut cursor = ptr::null_mut();
        let inserted = insert(
            ready_mut(probe),
            slot,
            value,
            InsertMode::RawTransfer,
            &raw mut cursor,
        );
        hew_release_sync(cursor);
        inserted
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hashmap::{hew_hashmap_free_layout, hew_hashmap_new_with_layout};
    use crate::hashset::{hew_hashset_free_layout, hew_hashset_new_with_layout};
    use crate::layout_intrinsics::{hew_layout_key_i64, hew_layout_val_i64, hew_layout_val_unit};
    use hew_cabi::map::HewMapKeyLayout;
    use hew_cabi::value::HewTypeOwnershipKind;
    use std::sync::atomic::AtomicUsize;

    static KEY_DROPS: AtomicUsize = AtomicUsize::new(0);
    static VAL_DROPS: AtomicUsize = AtomicUsize::new(0);

    unsafe extern "C" fn dummy_hash(
        _key: *const c_void,
        out: *mut u64,
        fault: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: test passes writable aligned out slots.
        unsafe {
            *out = 1;
            *fault = ptr::null_mut();
        }
        0
    }

    unsafe extern "C" fn dummy_eq(
        lhs: *const c_void,
        rhs: *const c_void,
        out: *mut bool,
        fault: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: test passes two initialized i64 slots and writable outputs.
        unsafe {
            *out = lhs.cast::<i64>().read() == rhs.cast::<i64>().read();
            *fault = ptr::null_mut();
        }
        0
    }

    unsafe extern "C" fn copy_i64_key(src: *const c_void, dst: *mut c_void) -> i32 {
        // SAFETY: test passes valid initialized i64 buffers.
        unsafe {
            dst.cast::<i64>().write(src.cast::<i64>().read());
        }
        0
    }

    unsafe extern "C-unwind" fn drop_counted_key(_slot: *mut c_void) {
        KEY_DROPS.fetch_add(1, Ordering::SeqCst);
    }

    unsafe extern "C-unwind" fn drop_counted_val(_slot: *mut c_void) {
        VAL_DROPS.fetch_add(1, Ordering::SeqCst);
    }

    unsafe fn drive_ready(probe: &mut HewLayoutMapProbe) -> *mut HewLayoutMapProbe {
        let ptr: *mut HewLayoutMapProbe = probe;
        loop {
            // SAFETY: caller exclusively drives a live probe.
            match unsafe { (*ptr).advance() } {
                HewMapProbeStatus::Ready => return ptr,
                HewMapProbeStatus::NeedHash => {
                    // SAFETY: test key is i64.
                    unsafe { hew_hashmap_probe_submit_hash(ptr, 1) };
                }
                HewMapProbeStatus::NeedEq => {
                    // SAFETY: both keys are initialized i64 slots.
                    unsafe {
                        let eq = hew_hashmap_probe_left(ptr).cast::<i64>().read()
                            == hew_hashmap_probe_right(ptr).cast::<i64>().read();
                        hew_hashmap_probe_submit_eq(ptr, eq);
                    }
                }
            }
        }
    }

    unsafe fn begin_ready(
        map: *mut HewLayoutHashMap,
        key: *const c_void,
        inserting: i32,
    ) -> HewLayoutMapProbe {
        let mut probe = HewLayoutMapProbe::empty();
        // SAFETY: caller passes live map and key.
        assert!(unsafe { hew_hashmap_probe_begin(&raw mut probe, map, key, inserting) });
        // SAFETY: probe is initialized and live.
        unsafe { drive_ready(&mut probe) };
        probe
    }

    unsafe fn insert(map: &mut *mut HewLayoutHashMap, key: i64) {
        let (mut present, mut fault) = (false, ptr::null_mut());
        // SAFETY: the test owns the handle, and key and value are i64 slots.
        let status = unsafe {
            crate::hashmap::hew_hashmap_insert_layout(
                map,
                (&raw const key).cast(),
                (&raw const key).cast(),
                &raw mut present,
                &raw mut fault,
            )
        };
        assert_eq!(status, 0);
    }

    unsafe fn value(map: *mut HewLayoutHashMap, key: i64) -> Option<i64> {
        let (mut value, mut present, mut fault) = (0_i64, false, ptr::null_mut());
        // SAFETY: the map is live, and key and value are i64 slots.
        let status = unsafe {
            crate::hashmap::hew_hashmap_get_clone_layout(
                map,
                (&raw const key).cast(),
                (&raw mut value).cast(),
                &raw mut present,
                &raw mut fault,
            )
        };
        assert_eq!(status, 0);
        present.then_some(value)
    }

    /// The most entries a lookup of any key passes.
    unsafe fn longest_run(map: *mut HewLayoutHashMap) -> usize {
        // SAFETY: the map is live and unchanged while the test reads its slots.
        unsafe {
            let map = &*map;
            let taken = |slot| *slot_state(map.entries, slot % map.cap, map.stride) != EMPTY;
            let mut longest = 0;
            let mut run = 0;
            for slot in 0..2 * map.cap {
                run = if taken(slot) { run + 1 } else { 0 };
                longest = longest.max(run);
            }
            longest
        }
    }

    #[test]
    fn keys_chosen_to_collide_move_a_map_to_a_secret_state() {
        use hew_cabi::hash_policy::hash_bytes;
        // 3,000 entries fill a table of 4,096 slots to its limit.
        let chosen: Vec<i64> = (0..)
            .filter(|key: &i64| {
                home_slot(HASH_STATE, hash_bytes(HASH_STATE, &key.to_le_bytes()), 4096) < 8
            })
            .take(3000)
            .collect();
        // SAFETY: the shipped i64 descriptors match every key and value here.
        unsafe {
            let new = || {
                hew_hashmap_new_with_layout(
                    &raw const hew_layout_key_i64,
                    &raw const hew_layout_val_i64,
                )
            };
            let mut ordinary = new();
            for key in 0..3000 {
                insert(&mut ordinary, key);
            }
            assert_eq!((*ordinary).hash_state, HASH_STATE);
            hew_hashmap_free_layout(ordinary);

            let mut map = new();
            for &key in &chosen[..1000] {
                insert(&mut map, key);
            }
            assert_eq!((*map).hash_state, HASH_STATE);
            let before = crate::hashmap::hew_hashmap_clone_layout(map);
            for &key in &chosen[1000..] {
                insert(&mut map, key);
            }
            assert_ne!((*map).hash_state, HASH_STATE);
            assert_eq!(((*map).len, (*map).cap), (3000, 4096));
            assert!(longest_run(map) < CROWDED, "{} entries", longest_run(map));
            let after = crate::hashmap::hew_hashmap_clone_layout(map);
            let extra = -1;
            insert(&mut map, extra);
            assert_eq!((*map).hash_state, (*after).hash_state);
            for (at, &key) in chosen.iter().enumerate() {
                assert_eq!(value(map, key), Some(key));
                assert_eq!(value(before, key), (at < 1000).then_some(key));
            }
            assert_eq!(
                (value(map, extra), value(after, extra)),
                (Some(extra), None)
            );
            for map in [map, before, after] {
                hew_hashmap_free_layout(map);
            }
        }
    }

    #[test]
    fn keys_chosen_to_sit_side_by_side_move_it_too() {
        use hew_cabi::hash_policy::hash_bytes;
        // Every key gets its own first slot, so no insertion passes another,
        // but looking for an absent key would pass them all.
        let mut taken = vec![false; 3000];
        let chosen: Vec<i64> = (0..)
            .filter(|key: &i64| {
                let slot = home_slot(HASH_STATE, hash_bytes(HASH_STATE, &key.to_le_bytes()), 4096);
                slot < 3000 && !std::mem::replace(&mut taken[slot], true)
            })
            .take(3000)
            .collect();
        // SAFETY: the shipped i64 descriptors match every key and value here.
        unsafe {
            let mut map = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i64,
                &raw const hew_layout_val_i64,
            );
            for &key in &chosen {
                insert(&mut map, key);
            }
            assert_eq!(((*map).len, (*map).cap), (3000, 4096));
            assert_ne!((*map).hash_state, HASH_STATE);
            assert!(longest_run(map) < CROWDED, "{} entries", longest_run(map));
            assert!(chosen.iter().all(|&key| value(map, key) == Some(key)));
            hew_hashmap_free_layout(map);
        }
    }

    #[test]
    fn keys_that_collide_only_after_growth_move_it_too() {
        use hew_cabi::hash_policy::hash_bytes;
        // Spread at 2,048 slots, but in one place once the table doubles.
        let slot =
            |key: &i64, cap| home_slot(HASH_STATE, hash_bytes(HASH_STATE, &key.to_le_bytes()), cap);
        let mut taken = vec![false; 2048];
        let chosen: Vec<i64> = (0..)
            .filter(|key| {
                slot(key, 4096) < 8 && !std::mem::replace(&mut taken[slot(key, 2048)], true)
            })
            .take(1535)
            .collect();
        // SAFETY: the shipped i64 descriptors match every key and value here.
        unsafe {
            let mut map = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i64,
                &raw const hew_layout_val_i64,
            );
            for &key in &chosen {
                insert(&mut map, key);
            }
            assert_eq!(((*map).hash_state, (*map).cap), (HASH_STATE, 2048));
            insert(&mut map, -1);
            assert_ne!((*map).hash_state, HASH_STATE);
            assert_eq!(((*map).len, (*map).cap), (1536, 4096));
            assert!(chosen.iter().all(|&key| value(map, key) == Some(key)));
            hew_hashmap_free_layout(map);
        }
    }

    #[test]
    fn open_slot_preserves_colliding_keys_and_skips_detach_on_miss() {
        // Without native callbacks, re-probing on refill cannot succeed.
        let layout = HewMapKeyLayout {
            hash_fn: None,
            eq_fn: None,
            ..hew_layout_key_i64
        };
        // SAFETY: the descriptors, query keys and outputs are live i64 slots.
        // Only the test drives probes, deliberately colliding every key.
        unsafe {
            let mut map =
                hew_hashmap_new_with_layout(&raw const layout, &raw const hew_layout_val_i64);
            for key in 1_i64..=3 {
                let mut probe = begin_ready(map, (&raw const key).cast(), 1);
                assert!(insert_transfer(
                    &raw mut probe,
                    &raw mut map,
                    (&raw const key).cast()
                ));
            }
            let saved = crate::hashmap::hew_hashmap_clone_layout(map);
            for query in [4_i64, 2] {
                let mut probe = begin_ready(map, (&raw const query).cast(), 0);
                let mut status = -1;
                let (mut position, mut key, mut value) = (-1_i64, 0_i64, 0_i64);
                let found = hew_hashmap_probe_open_slot_checked_layout(
                    &raw mut probe,
                    &raw mut map,
                    &raw mut position,
                    (&raw mut key).cast(),
                    (&raw mut value).cast(),
                    &raw mut status,
                );
                assert_eq!(status, 0);
                assert_eq!(found, query == 2);
                if found {
                    assert_ne!(map, saved);
                    assert_eq!((key, value), (2, 2));
                    value += 10;
                    hew_hashmap_refill_slot_layout(
                        map,
                        position,
                        (&raw const key).cast(),
                        (&raw const value).cast(),
                    );
                } else {
                    assert_eq!(map, saved);
                    assert_eq!(position, -1);
                }
            }
            for (receiver, expected) in [(map, [1_i64, 12, 3]), (saved, [1, 2, 3])] {
                for (query, expected) in (1_i64..=3).zip(expected) {
                    let mut probe = begin_ready(receiver, (&raw const query).cast(), 0);
                    let mut actual = -1_i64;
                    assert!(hew_hashmap_probe_get_clone(
                        &raw mut probe,
                        (&raw mut actual).cast()
                    ));
                    assert_eq!(actual, expected);
                }
                hew_hashmap_free_layout(receiver);
            }
        }
    }

    #[test]
    fn open_slot_fast_path_respects_budget_for_unique_and_shared_maps() {
        use crate::hashmap::managed::{
            hew_hashmap_clone_layout_checked, hew_hashmap_new_with_layout_checked,
        };
        use crate::owned_value_budget::{with_value_owner, ValueOwner};
        use hew_cabi::managed::{HewManagedValueDescriptor, HEAP_EXCEEDED};

        const MAP_MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(crate::owned_value_budget::visit::hew_managed_visit_map),
        };
        let map_layout = HewValueLayout {
            managed: &MAP_MANAGED,
            ..hew_layout_val_i64
        };
        let owner = ValueOwner::new(Some(256));
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: descriptors, query keys, and output slots match live i64 values.
            unsafe {
                let mut status = -1;
                let mut map = hew_hashmap_new_with_layout_checked(
                    &raw const hew_layout_key_i64,
                    &raw const hew_layout_val_i64,
                    &raw const map_layout,
                    &raw mut status,
                );
                assert_eq!(status, 0);
                assert_eq!(owner.live_bytes(), 256);

                let key = 7_i64;
                let val = 41_i64;
                let mut probe = begin_ready(map, (&raw const key).cast(), 1);
                let mut cursor = ptr::null_mut();
                assert!(hew_hashmap_probe_insert_clone_checked(
                    &raw mut probe,
                    &raw mut map,
                    (&raw const val).cast(),
                    &raw mut cursor,
                    &raw mut status,
                ));
                assert_eq!(status, 0);
                assert!(cursor.is_null());

                // Unique map: opens and refills in place without allocating or
                // detaching under a zero-headroom heap budget.
                let original = map;
                let mut probe = begin_ready(map, (&raw const key).cast(), 0);
                let (mut pos, mut out_key, mut out_val) = (-1_i64, 0_i64, 0_i64);
                assert!(hew_hashmap_probe_open_slot_checked_layout(
                    &raw mut probe,
                    &raw mut map,
                    &raw mut pos,
                    (&raw mut out_key).cast(),
                    (&raw mut out_val).cast(),
                    &raw mut status,
                ));
                assert_eq!(status, 0);
                assert_eq!(map, original);
                assert_eq!((out_key, out_val), (7, 41));
                assert_eq!(owner.live_bytes(), 256);

                let updated = out_val + 1;
                hew_hashmap_refill_slot_layout(
                    map,
                    pos,
                    (&raw const out_key).cast(),
                    (&raw const updated).cast(),
                );
                assert_eq!(owner.live_bytes(), 256);

                // Shared map: must attempt checked detach and refuse with
                // HEAP_EXCEEDED without mutating the map or consuming the probe.
                let shared =
                    hew_hashmap_clone_layout_checked(map, &raw const map_layout, &raw mut status);
                assert_eq!(status, 0);
                let mut probe = begin_ready(map, (&raw const key).cast(), 0);
                let mut pos2 = -1_i64;
                assert!(!hew_hashmap_probe_open_slot_checked_layout(
                    &raw mut probe,
                    &raw mut map,
                    &raw mut pos2,
                    (&raw mut out_key).cast(),
                    (&raw mut out_val).cast(),
                    &raw mut status,
                ));
                assert_eq!(status, HEAP_EXCEEDED);
                assert_eq!(map, original);
                assert_eq!((*map).len, 1);
                assert!(!probe.map.is_null());
                hew_hashmap_probe_free(&raw mut probe);

                hew_hashmap_free_layout(shared);
                hew_hashmap_free_layout(map);
                assert_eq!(owner.live_bytes(), 0);
            }
        });
    }

    #[test]
    fn probe_insert_rejects_null_value_for_valued_maps() {
        let zst_drop_val = HewValueLayout {
            drop_fn: Some(drop_counted_val),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            ..hew_layout_val_unit
        };
        let zst_clone_val = HewValueLayout {
            clone_fn: Some(copy_i64_key),
            drop_fn: Some(drop_counted_val),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            ..hew_layout_val_unit
        };

        // SAFETY: all descriptors, keys, and probes are owned by this test.
        unsafe {
            for val_layout in [hew_layout_val_i64, zst_drop_val, zst_clone_val] {
                let mut map = hew_hashmap_new_with_layout(
                    &raw const hew_layout_key_i64,
                    &raw const val_layout,
                );
                let key = 7_i64;

                // Checked variants reject null value without consuming probe.
                let mut probe = begin_ready(map, (&raw const key).cast(), 1);
                let mut release = ptr::null_mut();
                let mut status = 0_i32;
                assert!(!hew_hashmap_probe_insert_clone_checked(
                    &raw mut probe,
                    &raw mut map,
                    ptr::null(),
                    &raw mut release,
                    &raw mut status,
                ));
                assert_eq!(status, hew_cabi::managed::UNDESCRIBED);

                status = 0;
                assert!(!hew_hashmap_probe_insert_take_checked(
                    &raw mut probe,
                    &raw mut map,
                    ptr::null(),
                    &raw mut release,
                    &raw mut status,
                ));
                assert_eq!(status, hew_cabi::managed::UNDESCRIBED);
                hew_hashmap_probe_free(&raw mut probe);

                // Unchecked variants disarm probe on null value refusal.
                let mut p_clone = begin_ready(map, (&raw const key).cast(), 1);
                assert!(!hew_hashmap_probe_insert_clone(
                    &raw mut p_clone,
                    &raw mut map,
                    ptr::null(),
                    &raw mut release,
                ));
                assert!(release.is_null());

                let mut p_take = begin_ready(map, (&raw const key).cast(), 1);
                assert!(!hew_hashmap_probe_insert_take(
                    &raw mut p_take,
                    &raw mut map,
                    ptr::null(),
                    &raw mut release,
                ));
                assert!(release.is_null());

                hew_hashmap_free_layout(map);
            }
        }
    }

    #[test]
    fn unchecked_probe_ops_free_probe_and_drop_inputs_on_null_release_out() {
        KEY_DROPS.store(0, Ordering::SeqCst);
        VAL_DROPS.store(0, Ordering::SeqCst);
        let zst_drop_val = HewValueLayout {
            drop_fn: Some(drop_counted_val),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            ..hew_layout_val_unit
        };
        let counted_key_layout = HewMapKeyLayout {
            value: HewValueLayout {
                clone_fn: Some(copy_i64_key),
                drop_fn: Some(drop_counted_key),
                ownership_kind: HewTypeOwnershipKind::LayoutManaged,
                release_flags: 0,
                ..hew_layout_key_i64.value
            },
            hash_fn: Some(dummy_hash),
            eq_fn: Some(dummy_eq),
        };

        // SAFETY: all descriptors, keys, values, and probes are owned by this test.
        unsafe {
            // Null `release_out` on non-checked probe ops disarms probe and drops moved value/element.
            let mut drop_only_map =
                hew_hashmap_new_with_layout(&raw const counted_key_layout, &raw const zst_drop_val);
            let k1 = 11_i64;
            let v1 = 0_u8;
            let mut p_take_null_rel = begin_ready(drop_only_map, (&raw const k1).cast(), 1);
            assert!(!hew_hashmap_probe_insert_take(
                &raw mut p_take_null_rel,
                &raw mut drop_only_map,
                (&raw const v1).cast(),
                ptr::null_mut(),
            ));
            assert_eq!(VAL_DROPS.load(Ordering::SeqCst), 1);

            let mut p_clone_null_rel = begin_ready(drop_only_map, (&raw const k1).cast(), 1);
            assert!(!hew_hashmap_probe_insert_clone(
                &raw mut p_clone_null_rel,
                &raw mut drop_only_map,
                (&raw const v1).cast(),
                ptr::null_mut(),
            ));

            let mut p_rem_null_rel = begin_ready(drop_only_map, (&raw const k1).cast(), 0);
            assert!(!hew_hashmap_probe_remove_take(
                &raw mut p_rem_null_rel,
                &raw mut drop_only_map,
                ptr::null_mut(),
                ptr::null_mut(),
            ));
            hew_hashmap_free_layout(drop_only_map);

            // HashSet null `release_out` on insert_take drops transferred element and disarms probe.
            let mut set = hew_hashset_new_with_layout(&raw const counted_key_layout);
            let k2 = 22_i64;
            let probe = |set, inserting| {
                let mut p = HewLayoutMapProbe::empty();
                assert!(crate::hashset::hew_hashset_probe_begin(
                    &raw mut p,
                    set,
                    (&raw const k2).cast(),
                    inserting,
                ));
                drive_ready(&mut p);
                p
            };
            let mut s_take = probe(set, 1);
            assert!(!hew_hashset_probe_insert_take(
                &raw mut s_take,
                &raw mut set,
                ptr::null_mut()
            ));
            assert_eq!(KEY_DROPS.load(Ordering::SeqCst), 1);

            let mut s_clone = probe(set, 1);
            assert!(!hew_hashset_probe_insert_clone(
                &raw mut s_clone,
                &raw mut set,
                ptr::null_mut()
            ));

            let mut s_rem = probe(set, 0);
            assert!(!hew_hashset_probe_remove(
                &raw mut s_rem,
                &raw mut set,
                ptr::null_mut()
            ));

            // Valid HashSet insert_clone with null value via unit descriptor still succeeds.
            let mut s_ok = probe(set, 1);
            let mut set_rel = ptr::null_mut();
            assert!(hew_hashset_probe_insert_clone(
                &raw mut s_ok,
                &raw mut set,
                &raw mut set_rel
            ));
            hew_release_sync(set_rel);
            hew_hashset_free_layout(set);
            assert_eq!(KEY_DROPS.load(Ordering::SeqCst), 2);
        }
    }

    /// Drive the general callback trampoline using the exact built-in hash/eq
    /// semantics (`DirectKey`, matching `physical_key.rs`).
    unsafe fn drive_trampoline_for_kind(probe: *mut HewLayoutMapProbe, kind: HewMapDirectKeyKind) {
        // SAFETY: caller passes a live probe whose key descriptor matches `kind`.
        unsafe {
            loop {
                match hew_hashmap_probe_step(probe) {
                    x if x == HewMapProbeStatus::Ready as i32 => return,
                    x if x == HewMapProbeStatus::NeedHash as i32 => {
                        let key = hew_hashmap_probe_left(probe);
                        let state = hew_hashmap_probe_hash_state(probe);
                        let hash = match kind {
                            HewMapDirectKeyKind::Bool => BoolKey::hash(state, key),
                            HewMapDirectKeyKind::Scalar1 => Scalar1Key::hash(state, key),
                            HewMapDirectKeyKind::Scalar2 => Scalar2Key::hash(state, key),
                            HewMapDirectKeyKind::Scalar4 => Scalar4Key::hash(state, key),
                            HewMapDirectKeyKind::Scalar8 => Scalar8Key::hash(state, key),
                            HewMapDirectKeyKind::String => StringKey::hash(state, key),
                            HewMapDirectKeyKind::Bytes => BytesKey::hash(state, key),
                        };
                        hew_hashmap_probe_submit_hash(probe, hash);
                    }
                    x if x == HewMapProbeStatus::NeedEq as i32 => {
                        let lhs = hew_hashmap_probe_left(probe);
                        let rhs = hew_hashmap_probe_right(probe);
                        let equal = match kind {
                            HewMapDirectKeyKind::Bool => BoolKey::eq(lhs, rhs),
                            HewMapDirectKeyKind::Scalar1 => Scalar1Key::eq(lhs, rhs),
                            HewMapDirectKeyKind::Scalar2 => Scalar2Key::eq(lhs, rhs),
                            HewMapDirectKeyKind::Scalar4 => Scalar4Key::eq(lhs, rhs),
                            HewMapDirectKeyKind::Scalar8 => Scalar8Key::eq(lhs, rhs),
                            HewMapDirectKeyKind::String => StringKey::eq(lhs, rhs),
                            HewMapDirectKeyKind::Bytes => BytesKey::eq(lhs, rhs),
                        };
                        hew_hashmap_probe_submit_eq(probe, equal);
                    }
                    other => panic!("unexpected probe status {other}"),
                }
            }
        }
    }

    /// Assert that `hew_hashmap_probe_ready` and the general trampoline produce
    /// the exact same probe state (`found`, `index`, `staged`, `cap`, `hash_state`)
    /// on identical maps.
    unsafe fn assert_probe_parity(
        direct_map: *mut HewLayoutHashMap,
        trampoline_map: *mut HewLayoutHashMap,
        key: *const c_void,
        kind: HewMapDirectKeyKind,
        inserting: i32,
    ) -> (HewLayoutMapProbe, HewLayoutMapProbe) {
        // SAFETY: caller guarantees both maps and `key` are live and match `kind`.
        unsafe {
            let mut dp = HewLayoutMapProbe::empty();
            let mut tp = HewLayoutMapProbe::empty();
            assert!(hew_hashmap_probe_ready(
                &raw mut dp,
                direct_map,
                key,
                kind as i32,
                inserting
            ));
            assert!(hew_hashmap_probe_begin(
                &raw mut tp,
                trampoline_map,
                key,
                inserting
            ));
            drive_trampoline_for_kind(&raw mut tp, kind);
            assert_eq!(dp.found, tp.found, "found mismatch for {kind:?}");
            assert_eq!(dp.index, tp.index, "slot index mismatch for {kind:?}");
            assert_eq!(dp.staged, tp.staged, "staged mismatch for {kind:?}");
            assert_eq!(dp.cap, tp.cap, "cap mismatch for {kind:?}");
            assert_eq!(
                dp.hash_state, tp.hash_state,
                "hash_state mismatch for {kind:?}"
            );
            (dp, tp)
        }
    }

    /// Return the exact slot indices and `i64` values of occupied entries in
    /// table iteration order.
    unsafe fn slot_order_i64_values(map: *const HewLayoutHashMap) -> Vec<(usize, i64)> {
        // SAFETY: `map` is live with `i64` values.
        unsafe {
            let m = &*map;
            (0..m.cap)
                .filter(|&i| *slot_state(m.entries, i, m.stride) == OCCUPIED)
                .map(|i| {
                    let val = ptr::read_unaligned(
                        slot_val(m.entries, i, m.stride, m.val_offset).cast::<i64>(),
                    );
                    (i, val)
                })
                .collect()
        }
    }

    /// Insert `(key, value)` into both maps and assert probe and return parity.
    unsafe fn insert_i64_parity(
        dm: &mut *mut HewLayoutHashMap,
        tm: &mut *mut HewLayoutHashMap,
        key: *const c_void,
        kind: HewMapDirectKeyKind,
        value: i64,
    ) {
        // SAFETY: caller owns both maps and lends a live key of `kind`.
        unsafe {
            let (mut dp, mut tp) = assert_probe_parity(*dm, *tm, key, kind, 1);
            let (mut dr, mut tr, mut ds, mut ts) = (ptr::null_mut(), ptr::null_mut(), 0, 0);
            let di = hew_hashmap_probe_insert_clone_checked(
                &raw mut dp,
                dm,
                (&raw const value).cast(),
                &raw mut dr,
                &raw mut ds,
            );
            let ti = hew_hashmap_probe_insert_clone_checked(
                &raw mut tp,
                tm,
                (&raw const value).cast(),
                &raw mut tr,
                &raw mut ts,
            );
            assert_eq!((di, ds, ts), (ti, 0, 0));
            hew_release_sync(dr);
            hew_release_sync(tr);
        }
    }

    #[test]
    fn probe_ready_matches_general_trampoline_on_i64_resizes_and_tombstones() {
        use crate::layout_intrinsics::{hew_layout_key_i64, hew_layout_val_i64};

        // SAFETY: maps and keys are owned by this test.
        unsafe {
            let mut dm = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i64,
                &raw const hew_layout_val_i64,
            );
            let mut tm = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i64,
                &raw const hew_layout_val_i64,
            );

            let zero = 0_i64;
            let (mut dp, mut tp) = assert_probe_parity(
                dm,
                tm,
                (&raw const zero).cast(),
                HewMapDirectKeyKind::Scalar8,
                0,
            );
            assert!(!hew_hashmap_probe_contains(&raw mut dp));
            assert!(!hew_hashmap_probe_contains(&raw mut tp));

            for k in 0_i64..40 {
                insert_i64_parity(
                    &mut dm,
                    &mut tm,
                    (&raw const k).cast(),
                    HewMapDirectKeyKind::Scalar8,
                    k * 10,
                );
            }
            assert_eq!(slot_order_i64_values(dm), slot_order_i64_values(tm));

            for k in (0_i64..40).step_by(2) {
                let (mut dp, mut tp) = assert_probe_parity(
                    dm,
                    tm,
                    (&raw const k).cast(),
                    HewMapDirectKeyKind::Scalar8,
                    0,
                );
                let (mut dv, mut tv, mut dr, mut tr, mut ds, mut ts) =
                    (0_i64, 0_i64, ptr::null_mut(), ptr::null_mut(), 0, 0);
                assert_eq!(
                    hew_hashmap_probe_remove_take_checked(
                        &raw mut dp,
                        &raw mut dm,
                        (&raw mut dv).cast(),
                        &raw mut dr,
                        &raw mut ds,
                    ),
                    hew_hashmap_probe_remove_take_checked(
                        &raw mut tp,
                        &raw mut tm,
                        (&raw mut tv).cast(),
                        &raw mut tr,
                        &raw mut ts,
                    ),
                );
                assert_eq!((dv, tv, ds, ts), (k * 10, k * 10, 0, 0));
                hew_release_sync(dr);
                hew_release_sync(tr);
            }
            assert_eq!(slot_order_i64_values(dm), slot_order_i64_values(tm));

            for k in 100_i64..150 {
                insert_i64_parity(
                    &mut dm,
                    &mut tm,
                    (&raw const k).cast(),
                    HewMapDirectKeyKind::Scalar8,
                    k + 1,
                );
            }
            assert_eq!(slot_order_i64_values(dm), slot_order_i64_values(tm));
            hew_hashmap_free_layout(dm);
            hew_hashmap_free_layout(tm);
        }
    }

    #[test]
    fn probe_ready_matches_general_trampoline_on_string_and_bytes_keys() {
        use crate::layout_intrinsics::{
            hew_layout_key_bytes, hew_layout_key_string, hew_layout_val_i64,
        };
        use hew_cabi::string::{string_from_str, HewString};

        // SAFETY: maps and keys are owned by this test.
        unsafe {
            let mut dm = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_string,
                &raw const hew_layout_val_i64,
            );
            let mut tm = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_string,
                &raw const hew_layout_val_i64,
            );
            let strings: Vec<*mut HewString> = (0..32)
                .map(|i| match i {
                    0 => ptr::null_mut(),
                    1 => string_from_str("auth"),
                    2 => string_from_str("a\0b"),
                    3 => string_from_str("🌍-key"),
                    _ => string_from_str(&format!("service-{i}")),
                })
                .collect();
            for (idx, &s) in strings.iter().enumerate() {
                insert_i64_parity(
                    &mut dm,
                    &mut tm,
                    (&raw const s).cast(),
                    HewMapDirectKeyKind::String,
                    i64::try_from(idx).unwrap(),
                );
            }
            assert_eq!(slot_order_i64_values(dm), slot_order_i64_values(tm));
            for &s in &strings {
                let (mut dp, mut tp) = assert_probe_parity(
                    dm,
                    tm,
                    (&raw const s).cast(),
                    HewMapDirectKeyKind::String,
                    0,
                );
                assert!(hew_hashmap_probe_contains(&raw mut dp));
                assert!(hew_hashmap_probe_contains(&raw mut tp));
                crate::string::hew_string_drop(s);
            }
            hew_hashmap_free_layout(dm);
            hew_hashmap_free_layout(tm);

            let mut dm = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_bytes,
                &raw const hew_layout_val_i64,
            );
            let mut tm = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_bytes,
                &raw const hew_layout_val_i64,
            );
            for i in 0_u32..24 {
                let payload = format!("bytes-{i}");
                let b = crate::bytes::hew_bytes_from_static(
                    payload.as_ptr(),
                    u32::try_from(payload.len()).unwrap(),
                );
                insert_i64_parity(
                    &mut dm,
                    &mut tm,
                    (&raw const b).cast(),
                    HewMapDirectKeyKind::Bytes,
                    i64::from(i),
                );
                crate::bytes::hew_bytes_drop(b.ptr);
            }
            assert_eq!(slot_order_i64_values(dm), slot_order_i64_values(tm));
            hew_hashmap_free_layout(dm);
            hew_hashmap_free_layout(tm);
        }
    }

    #[test]
    fn probe_ready_rejects_invalid_inputs_fail_closed() {
        use crate::layout_intrinsics::{hew_layout_key_i32, hew_layout_val_i64};

        // SAFETY: map and key are owned by this test; null/invalid inputs are
        // explicitly tested under the fail-closed contract.
        unsafe {
            let m32 = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i32,
                &raw const hew_layout_val_i64,
            );
            let k32 = 7_i32;
            let mut probe = HewLayoutMapProbe::empty();
            assert!(!hew_hashmap_probe_ready(
                ptr::null_mut(),
                m32,
                (&raw const k32).cast(),
                HewMapDirectKeyKind::Scalar4 as i32,
                0,
            ));
            assert!(!hew_hashmap_probe_ready(
                &raw mut probe,
                ptr::null_mut(),
                (&raw const k32).cast(),
                HewMapDirectKeyKind::Scalar4 as i32,
                0,
            ));
            assert!(!hew_hashmap_probe_ready(
                &raw mut probe,
                m32,
                ptr::null(),
                HewMapDirectKeyKind::Scalar4 as i32,
                0,
            ));
            assert!(!hew_hashmap_probe_ready(
                &raw mut probe,
                m32,
                (&raw const k32).cast(),
                99,
                0
            ));
            assert!(!hew_hashmap_probe_ready(
                &raw mut probe,
                m32,
                (&raw const k32).cast(),
                HewMapDirectKeyKind::Scalar8 as i32,
                0,
            ));
            hew_hashmap_free_layout(m32);
        }
    }

    #[test]
    fn probe_ready_matches_general_trampoline_on_crowded_secret_rehash() {
        use crate::layout_intrinsics::{hew_layout_key_i64, hew_layout_val_i64};

        // Pick keys whose home slot under HASH_STATE at cap=2048 falls inside
        // [0..256], so inserting CROWDED + 16 keys packs a gap-free contiguous
        // run > CROWDED (1024) and triggers `rehash_in_secret` in both maps.
        let mut crowded_keys = Vec::with_capacity(CROWDED + 16);
        let mut candidate: u64 = 1;
        while crowded_keys.len() < CROWDED + 16 {
            if home_slot(HASH_STATE, candidate, 2048) < 256 {
                crowded_keys.push(candidate.cast_signed());
            }
            candidate += 1;
        }

        // SAFETY: maps and keys are owned by this test.
        unsafe {
            let mut dm = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i64,
                &raw const hew_layout_val_i64,
            );
            let mut tm = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i64,
                &raw const hew_layout_val_i64,
            );

            for (idx, &k) in crowded_keys.iter().enumerate() {
                let v = idx as i64;
                let (mut dp, mut tp) = assert_probe_parity(
                    dm,
                    tm,
                    (&raw const k).cast(),
                    HewMapDirectKeyKind::Scalar8,
                    1,
                );
                let (mut dr, mut tr, mut ds, mut ts) = (ptr::null_mut(), ptr::null_mut(), 0, 0);
                hew_hashmap_probe_insert_clone_checked(
                    &raw mut dp,
                    &raw mut dm,
                    (&raw const v).cast(),
                    &raw mut dr,
                    &raw mut ds,
                );
                hew_hashmap_probe_insert_clone_checked(
                    &raw mut tp,
                    &raw mut tm,
                    (&raw const v).cast(),
                    &raw mut tr,
                    &raw mut ts,
                );
                assert_eq!((ds, ts), (0, 0));
                hew_release_sync(dr);
                hew_release_sync(tr);
            }

            assert_ne!(
                (*dm).hash_state,
                HASH_STATE,
                "crowded insertions must have triggered secret rehash"
            );
            assert_eq!((*dm).hash_state, (*tm).hash_state);
            assert_eq!(slot_order_i64_values(dm), slot_order_i64_values(tm));

            for &k in &crowded_keys {
                let (mut dp, mut tp) = assert_probe_parity(
                    dm,
                    tm,
                    (&raw const k).cast(),
                    HewMapDirectKeyKind::Scalar8,
                    0,
                );
                assert!(hew_hashmap_probe_contains(&raw mut dp));
                assert!(hew_hashmap_probe_contains(&raw mut tp));
            }
            hew_hashmap_free_layout(dm);
            hew_hashmap_free_layout(tm);
        }
    }

    #[test]
    fn insert_take_and_clone_unbudgeted_string_key_refcounts_exact() {
        use crate::layout_intrinsics::{hew_layout_key_string, hew_layout_val_string};
        use core::sync::atomic::AtomicU32;
        use hew_cabi::string::{string_as_str, string_from_str, HewString};

        #[expect(
            clippy::cast_ptr_alignment,
            reason = "HewString header stores the AtomicU32 refcount at a 4-byte-aligned offset"
        )]
        unsafe fn rc(s: *const HewString) -> u32 {
            // SAFETY: caller passes a live heap HewString.
            unsafe {
                (*s.cast::<u8>()
                    .add(hew_cabi::string::STRING_DEBUG_REFCOUNT_OFFSET)
                    .cast::<AtomicU32>())
                .load(Ordering::Relaxed)
            }
        }

        // SAFETY: map and strings are owned by this test.
        unsafe {
            let mut map = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_string,
                &raw const hew_layout_val_string,
            );
            let k1 = string_from_str("alpha");
            let v1 = string_from_str("first-value");
            let k1_hold = crate::string::hew_string_clone(k1);
            let v1_hold = crate::string::hew_string_clone(v1);
            assert_eq!((rc(k1_hold), rc(v1_hold)), (2, 2));

            // New TakeElement insert moves k1 and v1 in without extra retains.
            let mut probe = HewLayoutMapProbe::empty();
            assert!(hew_hashmap_probe_ready(
                &raw mut probe,
                map,
                (&raw const k1).cast(),
                HewMapDirectKeyKind::String as i32,
                1,
            ));
            let (mut rel, mut status) = (ptr::null_mut(), 0);
            assert!(hew_hashmap_probe_insert_take_checked(
                &raw mut probe,
                &raw mut map,
                (&raw const v1).cast(),
                &raw mut rel,
                &raw mut status,
            ));
            assert_eq!((status, rc(k1_hold), rc(v1_hold)), (0, 2, 2));
            hew_release_sync(rel);

            // Present-key TakeElement overwrite drops displaced v1 and duplicate k2.
            let k2 = string_from_str("alpha");
            let k2_hold = crate::string::hew_string_clone(k2);
            let v2 = string_from_str("second-value");
            let v2_hold = crate::string::hew_string_clone(v2);
            assert!(hew_hashmap_probe_ready(
                &raw mut probe,
                map,
                (&raw const k2).cast(),
                HewMapDirectKeyKind::String as i32,
                1,
            ));
            assert!(!hew_hashmap_probe_insert_take_checked(
                &raw mut probe,
                &raw mut map,
                (&raw const v2).cast(),
                &raw mut rel,
                &raw mut status,
            ));
            assert_eq!(status, 0);
            hew_release_sync(rel);
            assert_eq!(rc(v1_hold), 1, "displaced old value must be released");
            assert_eq!(rc(k2_hold), 1, "duplicate moved key must be released");
            assert_eq!(rc(k1_hold), 2, "original stored key must stay retained");
            assert_eq!(rc(v2_hold), 2, "new stored value must stay retained");

            // Get returns retained handle matching "second-value".
            assert!(hew_hashmap_probe_ready(
                &raw mut probe,
                map,
                (&raw const k1_hold).cast(),
                HewMapDirectKeyKind::String as i32,
                0,
            ));
            let mut got: *mut HewString = ptr::null_mut();
            assert!(hew_hashmap_probe_get_clone_checked(
                &raw mut probe,
                (&raw mut got).cast(),
                &raw mut status,
            ));
            assert_eq!(
                (status, string_as_str(got), rc(v2_hold)),
                (0, "second-value", 3)
            );
            crate::string::hew_string_drop(got);

            hew_hashmap_free_layout(map);
            assert_eq!((rc(k1_hold), rc(v2_hold)), (1, 1));
            crate::string::hew_string_drop(k1_hold);
            crate::string::hew_string_drop(k2_hold);
            crate::string::hew_string_drop(v1_hold);
            crate::string::hew_string_drop(v2_hold);
        }
    }
}
