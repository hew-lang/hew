//! Runtime-owned actor identity and liveness registry (`LiveActors`).
//!
//! Every local actor incarnation owns one identity slot from spawn until it
//! has retired and its last handle value is released. The slot is the single
//! authority for three facts about that incarnation: whether its allocation is
//! live (an atomic reader/writer lease over the actor pointer), how many
//! handle values still name it (the direct token's references), and the
//! terminal completion its observers read after the allocation is gone.
//!
//! The free functions here resolve the registry off the current runtime
//! ([`crate::platform::executor::current_live_actors`]); [`LiveActors`] itself
//! is owned by `RuntimeInner` (one process-wide instance on `wasm32`).
//!
//! # Serials
//!
//! A local actor id packs a route slot over a serial (`pid.rs`), and the
//! direct handle token is the same serial under the actor-token tag
//! ([`HewLocalPidId::for_actor_serial`]). The serial names the identity slot
//! and its generation:
//!
//! ```text
//! first generation:  serial = index + 1
//! generation g >= 2: serial = (class + 1) << PAYLOAD_BITS | (g - 1) << class | offset
//! ```
//!
//! Slot index `i` lives in segment `class = floor(log2(i + 1))` at
//! `offset = i + 1 - 2^class`. Segment `class` holds `2^class` slots and is
//! allocated when its first slot is needed. Fresh slot indices come from one
//! process-wide counter, so a slot's first incarnation takes the next small
//! serial, as sequential spawns always have, and sequential and concurrent
//! runtimes never share a serial. Retired slots are reused in FIFO order and
//! every reuse advances the generation, so an id or token naming an earlier
//! generation finds a different occupant and fails closed. Low slots, which a
//! small program reuses most, carry the most generation bits, up to the 32 the
//! slot's reference word records. A slot whose generations run out is set
//! aside rather than wrapped, so no serial is issued twice in a process.
//!
//! Lookups take two loads and no lock. Scans visit only tracked slots,
//! through a sharded index that tracking and untracking maintain. The slot
//! table is bounded by the most identities alive at once, never by the number
//! of spawns.

use std::alloc::{alloc_zeroed, dealloc, handle_alloc_error, Layout};
use std::collections::VecDeque;
use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::{AtomicPtr, AtomicU64, AtomicUsize, Ordering};
use std::sync::Arc;

use crate::actor::HewActor;
use crate::actor_native::NativeActorCompletion;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::lifetime::poison_safe::PoisonSafe;

/// Serial geometry. `wasm32` handle tokens are one 32-bit word that also
/// carries the actor-token tag, so its serials are 31 bits wide.
mod layout {
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) const SERIAL_BITS: u32 = 48;
    #[cfg(target_arch = "wasm32")]
    pub(super) const SERIAL_BITS: u32 = 31;
    #[cfg(not(target_arch = "wasm32"))]
    const CLASS_BITS: u32 = 6;
    #[cfg(target_arch = "wasm32")]
    const CLASS_BITS: u32 = 5;
    const PAYLOAD_BITS: u32 = SERIAL_BITS - CLASS_BITS;
    const PAYLOAD_MASK: u64 = (1 << PAYLOAD_BITS) - 1;
    /// Segment classes, each keeping at least one generation bit.
    pub(super) const CLASS_COUNT: usize = PAYLOAD_BITS as usize;
    pub(super) const SERIAL_MASK: u64 = (1 << SERIAL_BITS) - 1;

    // The field holds zero for a first generation or `class + 1` after it.
    const _: () = assert!(CLASS_COUNT < 1 << CLASS_BITS);

    /// Where one identity slot lives.
    #[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
    pub(super) struct Position {
        pub(super) class: u32,
        pub(super) offset: u64,
    }

    /// The dense slot index of `position`.
    pub(super) fn index_of(position: Position) -> u64 {
        (1 << position.class) - 1 + position.offset
    }

    /// The position of dense slot index `index`, or `None` past the last class.
    pub(super) fn position_of_index(index: u64) -> Option<Position> {
        let biased = index.checked_add(1)?;
        let class = u64::BITS - 1 - biased.leading_zeros();
        ((class as usize) < CLASS_COUNT).then(|| Position {
            class,
            offset: biased - (1 << class),
        })
    }

    /// A slot's generations: what its serial field holds, capped so the
    /// identity reference word (`refs_tag`) carries the whole generation.
    pub(super) fn max_generation(class: u32) -> u64 {
        (1 << (PAYLOAD_BITS - class)).min(u64::from(u32::MAX))
    }

    pub(super) fn encode(position: Position, generation: u64) -> u64 {
        debug_assert!((1..=max_generation(position.class)).contains(&generation));
        if generation == 1 {
            // The dense index plus one: below every later generation.
            return (1 << position.class) + position.offset;
        }
        (u64::from(position.class + 1) << PAYLOAD_BITS)
            | ((generation - 1) << position.class)
            | position.offset
    }

    /// Split a serial into its slot position and generation. Zero, an
    /// out-of-range serial and a later-generation field of zero name no slot.
    pub(super) fn decode(serial: u64) -> Option<(Position, u64)> {
        if serial > SERIAL_MASK {
            return None;
        }
        let payload = serial & PAYLOAD_MASK;
        let field = u32::try_from(serial >> PAYLOAD_BITS).ok()?;
        let Some(class) = field.checked_sub(1) else {
            return Some((position_of_index(payload.checked_sub(1)?)?, 1));
        };
        if class as usize >= CLASS_COUNT {
            return None;
        }
        let generation = payload >> class;
        (generation != 0).then(|| {
            (
                Position {
                    class,
                    offset: payload & ((1 << class) - 1),
                },
                generation + 1,
            )
        })
    }

    /// A serial naming a segment class past the last, which no slot issues.
    #[cfg(test)]
    pub(super) fn never_issued(n: u64) -> u64 {
        assert!(n <= PAYLOAD_MASK);
        let serial = ((CLASS_COUNT as u64 + 1) << PAYLOAD_BITS) | n;
        debug_assert!(decode(serial).is_none());
        serial
    }

    /// The serial the slot issues next, or `None` once its generations are spent.
    pub(super) fn successor(serial: u64) -> Option<u64> {
        let (position, generation) = decode(serial)?;
        (generation < max_generation(position.class)).then(|| encode(position, generation + 1))
    }
}

use layout::{Position, CLASS_COUNT};

/// The next never-issued slot index in this process. Fresh indices are shared
/// by every runtime so a serial names one incarnation process-wide.
static NEXT_FRESH_INDEX: AtomicU64 = AtomicU64::new(0);

#[cfg(test)]
thread_local! {
    /// One-shot replacement for the fresh-index counter, so a test can drive
    /// the exhausted boundary without spending the process-wide counter.
    static FRESH_INDEX_SEED: std::cell::Cell<Option<u64>> = const { std::cell::Cell::new(None) };
}

/// Make the next fresh slot index on this thread come from `index`. One-shot.
#[cfg(test)]
pub(crate) fn seed_next_fresh_index_for_test(index: u64) {
    FRESH_INDEX_SEED.with(|slot| slot.set(Some(index)));
}

/// A stub actor id, distinct for each `n`, that no spawn can issue, so a
/// fixture's entries in a process-wide table never meet a real actor's.
#[cfg(test)]
pub(crate) fn never_issued_actor_id_for_test(n: u64) -> u64 {
    layout::never_issued(n)
}

/// The first index past the last segment class.
#[cfg(test)]
pub(crate) fn exhausted_fresh_index_for_test() -> u64 {
    (1 << CLASS_COUNT) - 1
}

fn take_fresh_position() -> Option<Position> {
    #[cfg(test)]
    if let Some(index) = FRESH_INDEX_SEED.with(std::cell::Cell::take) {
        return layout::position_of_index(index);
    }
    // Stop at the first unrepresentable index instead of walking past it.
    let index = NEXT_FRESH_INDEX
        .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |index| {
            layout::position_of_index(index).map(|_| index + 1)
        })
        .ok()?;
    layout::position_of_index(index)
}

/// The serial half of a packed actor id (`pid.rs` keeps the route slot above
/// bit 48).
#[inline]
fn id_serial(actor_id: u64) -> u64 {
    actor_id & ((1 << 48) - 1)
}

/// An actor identity as diagnostics, observe and traces show it: the identity
/// slot, counted from one, and that slot's generation, as `7.2`. An id that
/// names no slot shows as its number.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct ActorLabel {
    number: u64,
    serial: u64,
}

impl ActorLabel {
    /// The label of an actor id, whose route slot the label leaves out.
    #[inline]
    pub(crate) fn of(actor_id: u64) -> Self {
        Self {
            number: actor_id,
            serial: id_serial(actor_id),
        }
    }

    /// The label of a bare serial, as a location carries it.
    #[inline]
    pub(crate) fn of_serial(serial: u64) -> Self {
        Self {
            number: serial,
            serial,
        }
    }

    /// The slot, counted from one, and its generation, or `None` for an id
    /// that names no slot. Arithmetic only, so a signal handler may call it.
    #[inline]
    pub(crate) fn parts(self) -> Option<(u64, u64)> {
        let (position, generation) = layout::decode(self.serial)?;
        Some((layout::index_of(position) + 1, generation))
    }
}

impl std::fmt::Display for ActorLabel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.parts() {
            Some((slot, generation)) => write!(f, "{slot}.{generation}"),
            None => write!(f, "{}", self.number),
        }
    }
}

// Live-pointer lease word (portable across 32-bit wasm32 and 64-bit native).
const SLOT_LIVE: usize = 1usize << (usize::BITS - 1);
const SLOT_INIT: usize = 1usize << (usize::BITS - 2);
const SLOT_WRITER: usize = 1usize << (usize::BITS - 3);
const LEASE_MASK: usize = !(SLOT_LIVE | SLOT_INIT | SLOT_WRITER);

// Identity reference word: the generation tag binds the word to one
// incarnation, so a stale token can neither retain nor release a successor.
// `layout::max_generation` keeps every generation within the tag's 32 bits.
const REFS_COUNT: u64 = (1 << 31) - 1;
const REFS_RETIRED: u64 = 1 << 31;
const REFS_TAG_SHIFT: u32 = 32;

#[inline]
fn refs_tag(generation: u64) -> u64 {
    debug_assert!((1..=u64::from(u32::MAX)).contains(&generation));
    generation << REFS_TAG_SHIFT
}

#[inline]
fn refs_name(word: u64, tag: u64) -> bool {
    (word >> REFS_TAG_SHIFT) << REFS_TAG_SHIFT == tag && word & REFS_COUNT != 0
}

/// Opaque wrapper around `*mut HewActor` that makes it `Send`.
///
/// # Safety
///
/// Actor pointers are managed by the runtime and only freed under
/// controlled conditions (shutdown, explicit free, or runtime reclamation).
#[cfg(not(target_arch = "wasm32"))]
pub(crate) struct ActorPtr(pub(crate) *mut HewActor);

// SAFETY: see doc on ActorPtr above.
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Send for ActorPtr {}
// SAFETY: `HewActor` is `Sync` and all reads under shared registry leases only
// access synchronized/atomic actor fields.
#[cfg(not(target_arch = "wasm32"))]
unsafe impl Sync for ActorPtr {}

/// One actor incarnation's identity, liveness and terminal observation.
#[repr(C)]
struct IdentitySlot {
    /// `SLOT_LIVE | SLOT_INIT | SLOT_WRITER | reader leases` over `actor`.
    lease: AtomicUsize,
    /// `tag << 32 | REFS_RETIRED | count`: one reference for the live route
    /// until retirement plus one per handle value. Zero while vacant.
    refs: AtomicU64,
    /// Packed id of the occupying incarnation; written while the slot is
    /// reserved and cleared when the identity is reclaimed.
    id: AtomicU64,
    /// The live allocation while `SLOT_LIVE` is set.
    actor: AtomicPtr<HewActor>,
    /// Terminal completion retained for observers (`Arc::into_raw`), so a
    /// `stopped` issued after reclamation still reads the incarnation's result.
    completion: AtomicPtr<NativeActorCompletion>,
    /// Where this slot sits in its live-index shard while tracked; written
    /// under that shard's lock.
    live_index: AtomicUsize,
}

/// Shards of the live-slot index. A slot's shard is fixed by its dense index.
const LIVE_SHARDS: usize = 16;

fn live_shard(index: u64) -> usize {
    // Only the low bits select the shard.
    #[expect(
        clippy::cast_possible_truncation,
        reason = "the modulus drops the truncated bits"
    )]
    let low = index as usize;
    low % LIVE_SHARDS
}

struct SlotLeaseGuard<'a>(&'a IdentitySlot);

impl Drop for SlotLeaseGuard<'_> {
    #[inline]
    fn drop(&mut self) {
        self.0.lease.fetch_sub(1, Ordering::Release);
    }
}

impl IdentitySlot {
    /// Lease the live allocation if it is tracked under `expected_id`.
    #[inline]
    fn lease_live(&self, expected_id: u64) -> Option<(*mut HewActor, SlotLeaseGuard<'_>)> {
        let (id, actor, guard) = self.lease_any()?;
        (id == expected_id).then_some((actor, guard))
    }

    #[inline]
    fn lease_any(&self) -> Option<(u64, *mut HewActor, SlotLeaseGuard<'_>)> {
        let mut cur = self.lease.load(Ordering::Acquire);
        loop {
            if (cur & (SLOT_INIT | SLOT_WRITER)) != 0 {
                std::hint::spin_loop();
                cur = self.lease.load(Ordering::Acquire);
                continue;
            }
            if (cur & SLOT_LIVE) == 0 {
                return None;
            }
            debug_assert!((cur & LEASE_MASK) < LEASE_MASK);
            match self.lease.compare_exchange_weak(
                cur,
                cur + 1,
                Ordering::AcqRel,
                Ordering::Acquire,
            ) {
                Ok(_) => {
                    let guard = SlotLeaseGuard(self);
                    // `id` and `actor` change only while the slot is not live.
                    let id = self.id.load(Ordering::Relaxed);
                    let actor = self.actor.load(Ordering::Relaxed);
                    return Some((id, actor, guard));
                }
                Err(actual) => cur = actual,
            }
        }
    }

    /// Acquire exclusive writer access if this slot is live, waiting for any
    /// in-flight reader leases to drain.
    #[inline]
    fn acquire_writer(&self) -> bool {
        let mut cur = self.lease.load(Ordering::Acquire);
        loop {
            if (cur & (SLOT_INIT | SLOT_WRITER)) != 0 {
                std::hint::spin_loop();
                cur = self.lease.load(Ordering::Acquire);
                continue;
            }
            if (cur & SLOT_LIVE) == 0 {
                return false;
            }
            match self.lease.compare_exchange_weak(
                cur,
                cur | SLOT_WRITER,
                Ordering::AcqRel,
                Ordering::Acquire,
            ) {
                Ok(_) => {
                    while (self.lease.load(Ordering::Acquire) & LEASE_MASK) != 0 {
                        std::hint::spin_loop();
                    }
                    return true;
                }
                Err(actual) => cur = actual,
            }
        }
    }

    #[inline]
    fn release_writer_keep_live(&self) {
        self.lease.fetch_and(!SLOT_WRITER, Ordering::Release);
    }

    /// End liveness under the writer lease. The identity stays until its
    /// references are released.
    #[inline]
    fn clear_writer_and_untrack(&self) {
        self.actor.store(ptr::null_mut(), Ordering::Relaxed);
        self.lease.store(0, Ordering::Release);
    }
}

/// How one handle-value release ended.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum IdentityRelease {
    /// The token names no identity in this registry.
    NotHeld,
    /// One reference was released; the identity remains.
    Released,
    /// The last reference of a retired identity was released and its slot
    /// recycled.
    Reclaimed(u64),
}

/// Runtime-owned actor identity and liveness state.
pub(crate) struct LiveActors {
    segments: [AtomicPtr<IdentitySlot>; CLASS_COUNT],
    /// Recycled serials, oldest first.
    free: PoisonSafe<VecDeque<u64>>,
    /// Dense indices of the tracked slots.
    live: [PoisonSafe<Vec<u64>>; LIVE_SHARDS],
    /// Tracked (live) actors.
    len: AtomicUsize,
    /// Background teardown threads that hold raw actor/supervisor pointers.
    #[cfg(not(target_arch = "wasm32"))]
    deferred_teardown_threads: PoisonSafe<Vec<std::thread::JoinHandle<()>>>,
}

impl LiveActors {
    /// Construct an empty registry for a runtime.
    pub(crate) const fn new() -> Self {
        Self {
            segments: [const { AtomicPtr::new(ptr::null_mut()) }; CLASS_COUNT],
            free: PoisonSafe::new(VecDeque::new()),
            live: [const { PoisonSafe::new(Vec::new()) }; LIVE_SHARDS],
            len: AtomicUsize::new(0),
            #[cfg(not(target_arch = "wasm32"))]
            deferred_teardown_threads: PoisonSafe::new(Vec::new()),
        }
    }

    fn segment_layout(class: u32) -> Layout {
        Layout::array::<IdentitySlot>(1 << class).expect("identity segment layout")
    }

    #[expect(
        clippy::cast_ptr_alignment,
        reason = "alloc_zeroed receives the IdentitySlot array layout"
    )]
    fn ensure_segment(&self, class: u32) {
        let entry = &self.segments[class as usize];
        if !entry.load(Ordering::Acquire).is_null() {
            return;
        }
        let layout = Self::segment_layout(class);
        // SAFETY: `IdentitySlot` is all atomics, valid when zeroed (vacant).
        let fresh = unsafe { alloc_zeroed(layout) }.cast::<IdentitySlot>();
        if fresh.is_null() {
            handle_alloc_error(layout);
        }
        if entry
            .compare_exchange(ptr::null_mut(), fresh, Ordering::AcqRel, Ordering::Acquire)
            .is_err()
        {
            // SAFETY: `fresh` was never published.
            unsafe { dealloc(fresh.cast(), layout) };
        }
    }

    #[inline]
    fn slot_at(&self, position: Position) -> Option<&IdentitySlot> {
        let segment = self.segments[position.class as usize].load(Ordering::Acquire);
        if segment.is_null() {
            return None;
        }
        let offset = usize::try_from(position.offset).ok()?;
        // SAFETY: a published segment holds `2^class` slots and lives until
        // `LiveActors::drop`; `offset < 2^class` by construction of `decode`.
        Some(unsafe { &*segment.add(offset) })
    }

    /// The slot a serial names, with its generation.
    #[inline]
    fn slot(&self, serial: u64) -> Option<(&IdentitySlot, u64)> {
        let (position, generation) = layout::decode(serial)?;
        Some((self.slot_at(position)?, generation))
    }

    /// Reserve a vacant slot for a new incarnation and return its serial.
    /// `None` once no slot can issue another serial.
    pub(crate) fn reserve(&self) -> Option<u64> {
        if let Some(serial) = self.free.access(VecDeque::pop_front) {
            return Some(serial);
        }
        let position = take_fresh_position()?;
        self.ensure_segment(position.class);
        Some(layout::encode(position, 1))
    }

    /// Return an unpublished reservation; the slot issues its next generation.
    pub(crate) fn release_reservation(&self, serial: u64) {
        self.recycle(serial);
    }

    fn recycle(&self, serial: u64) {
        // A slot with no generation left is set aside: its serial space is spent.
        if let Some(next) = layout::successor(serial) {
            self.free.access(|free| free.push_back(next));
        }
    }

    /// Publish the identity of a reserved slot and return its direct token.
    ///
    /// The identity starts with one reference, the live route, which
    /// retirement drops.
    pub(crate) fn register(
        &self,
        serial: u64,
        actor_id: u64,
        completion: Option<Arc<NativeActorCompletion>>,
    ) -> HewLocalPidId {
        let (slot, generation) = self.slot(serial).expect("registered serial was reserved");
        debug_assert_eq!(id_serial(actor_id), serial);
        debug_assert_eq!(slot.refs.load(Ordering::Acquire), 0);
        slot.id.store(actor_id, Ordering::Relaxed);
        slot.completion.store(
            completion.map_or(ptr::null_mut(), |c| Arc::into_raw(c).cast_mut()),
            Ordering::Relaxed,
        );
        slot.refs.store(refs_tag(generation) | 1, Ordering::Release);
        HewLocalPidId::for_actor_serial(serial)
    }

    /// Publish a registered actor's allocation as live.
    ///
    /// # Safety
    ///
    /// `actor` is fully initialised and its id names an identity this
    /// registry has registered and not yet retired.
    unsafe fn track(&self, actor: *mut HewActor) -> bool {
        // SAFETY: caller guarantees `actor` is valid and initialised.
        let id = unsafe { (*actor).id };
        let Some((position, generation)) = layout::decode(id_serial(id)) else {
            return false;
        };
        let Some(slot) = self.slot_at(position) else {
            return false;
        };
        let word = slot.refs.load(Ordering::Acquire);
        if !refs_name(word, refs_tag(generation))
            || word & REFS_RETIRED != 0
            || slot.id.load(Ordering::Acquire) != id
            || slot
                .lease
                .compare_exchange(0, SLOT_INIT, Ordering::AcqRel, Ordering::Acquire)
                .is_err()
        {
            return false;
        }
        slot.actor.store(actor, Ordering::Relaxed);
        let index = layout::index_of(position);
        self.live[live_shard(index)].access(|live| {
            slot.live_index.store(live.len(), Ordering::Relaxed);
            live.push(index);
        });
        slot.lease.store(SLOT_LIVE, Ordering::Release);
        self.len.fetch_add(1, Ordering::AcqRel);
        true
    }

    /// Drop an untracked slot from the live index.
    fn unindex_live(&self, position: Position, slot: &IdentitySlot) {
        let index = layout::index_of(position);
        self.live[live_shard(index)].access(|live| {
            let at = slot.live_index.load(Ordering::Relaxed);
            debug_assert_eq!(live.get(at), Some(&index));
            live.swap_remove(at);
            if let Some(&moved) = live.get(at) {
                let moved = layout::position_of_index(moved).and_then(|moved| self.slot_at(moved));
                if let Some(moved) = moved {
                    moved.live_index.store(at, Ordering::Relaxed);
                }
            }
        });
    }

    /// The dense indices of every tracked slot, copied shard by shard.
    fn live_indices(&self) -> Vec<u64> {
        let mut indices = Vec::with_capacity(self.len.load(Ordering::Acquire));
        for shard in &self.live {
            shard.access(|live| indices.extend_from_slice(live));
        }
        indices
    }

    /// End liveness for `actor_id` if it is tracked as `expected`, then drop
    /// the identity's live route.
    fn untrack(&self, actor_id: u64, expected: *mut HewActor) -> bool {
        let serial = id_serial(actor_id);
        let Some((position, generation)) = layout::decode(serial) else {
            return false;
        };
        let Some(slot) = self.slot_at(position) else {
            return false;
        };
        if !slot.acquire_writer() {
            return false;
        }
        if slot.id.load(Ordering::Relaxed) != actor_id
            || slot.actor.load(Ordering::Relaxed) != expected
        {
            slot.release_writer_keep_live();
            return false;
        }
        slot.clear_writer_and_untrack();
        self.unindex_live(position, slot);
        self.len.fetch_sub(1, Ordering::AcqRel);
        let _ = self.retire_identity(slot, serial, generation);
        true
    }

    /// Drop the live route. The identity stays observable while handle values
    /// name it and is reclaimed with the last of them. Returns whether no
    /// handle value named it, so retirement reclaimed it at once.
    fn retire_identity(&self, slot: &IdentitySlot, serial: u64, generation: u64) -> bool {
        let tag = refs_tag(generation);
        let previous = slot
            .refs
            .fetch_update(Ordering::AcqRel, Ordering::Acquire, |word| {
                (refs_name(word, tag) && word & REFS_RETIRED == 0)
                    .then(|| (word - 1) | REFS_RETIRED)
            });
        let reclaimed = previous.is_ok_and(|word| word & REFS_COUNT == 1);
        if reclaimed {
            self.reclaim_identity(slot, serial);
        }
        reclaimed
    }

    /// Recycle a retired identity whose last reference was just released.
    fn reclaim_identity(&self, slot: &IdentitySlot, serial: u64) -> u64 {
        let actor_id = slot.id.load(Ordering::Relaxed);
        let completion = slot.completion.swap(ptr::null_mut(), Ordering::AcqRel);
        if !completion.is_null() {
            // SAFETY: the slot owned one strong reference from `register`.
            drop(unsafe { Arc::from_raw(completion) });
        }
        slot.id.store(0, Ordering::Relaxed);
        slot.refs.store(0, Ordering::Release);
        self.recycle(serial);
        crate::monitor::forget_unreferenced_actor_terminal(actor_id);
        actor_id
    }

    /// Add one handle-value reference to the identity `token` names.
    pub(crate) fn retain_token(&self, token: HewLocalPidId) -> bool {
        let Some((slot, generation)) = token.actor_serial().and_then(|s| self.slot(s)) else {
            return false;
        };
        let tag = refs_tag(generation);
        slot.refs
            .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |word| {
                refs_name(word, tag).then(|| {
                    assert!(
                        word & REFS_COUNT < REFS_COUNT,
                        "actor identity reference count overflow"
                    );
                    word + 1
                })
            })
            .is_ok()
    }

    /// Release one handle-value reference to the identity `token` names.
    pub(crate) fn release_token(&self, token: HewLocalPidId) -> IdentityRelease {
        let Some(serial) = token.actor_serial() else {
            return IdentityRelease::NotHeld;
        };
        let Some((slot, generation)) = self.slot(serial) else {
            return IdentityRelease::NotHeld;
        };
        let tag = refs_tag(generation);
        let previous = slot
            .refs
            .fetch_update(Ordering::AcqRel, Ordering::Acquire, |word| {
                refs_name(word, tag).then(|| {
                    assert!(
                        word & REFS_RETIRED != 0 || word & REFS_COUNT > 1,
                        "unowned actor identity release"
                    );
                    word - 1
                })
            });
        match previous {
            Err(_) => IdentityRelease::NotHeld,
            Ok(word) if word & REFS_RETIRED != 0 && word & REFS_COUNT == 1 => {
                IdentityRelease::Reclaimed(self.reclaim_identity(slot, serial))
            }
            Ok(_) => IdentityRelease::Released,
        }
    }

    /// The live actor id behind a direct token, or `None` once it retired.
    pub(crate) fn resolve_token(&self, token: HewLocalPidId) -> Option<u64> {
        self.token_id(token, false)
    }

    /// The actor id behind a direct token while any handle value names it,
    /// including after retirement.
    pub(crate) fn observe_token(&self, token: HewLocalPidId) -> Option<u64> {
        self.token_id(token, true)
    }

    fn token_id(&self, token: HewLocalPidId, include_retired: bool) -> Option<u64> {
        let serial = token.actor_serial()?;
        let (slot, generation) = self.slot(serial)?;
        let id = slot.id.load(Ordering::Acquire);
        if id_serial(id) != serial {
            return None;
        }
        let word = slot.refs.load(Ordering::Acquire);
        (refs_name(word, refs_tag(generation)) && (include_retired || word & REFS_RETIRED == 0))
            .then_some(id)
    }

    /// Whether `actor_id` still has an identity, live or retired.
    pub(crate) fn has_identity(&self, actor_id: u64) -> bool {
        self.slot(id_serial(actor_id))
            .is_some_and(|(slot, generation)| {
                slot.id.load(Ordering::Acquire) == actor_id
                    && refs_name(slot.refs.load(Ordering::Acquire), refs_tag(generation))
            })
    }

    /// The terminal completion and incarnation `token` names.
    ///
    /// The caller owns a reference to `token`, which keeps the identity, and
    /// therefore the retained completion, from being reclaimed during the call.
    pub(crate) fn token_completion(
        &self,
        token: HewLocalPidId,
    ) -> Option<(Arc<NativeActorCompletion>, ActorIncarnation)> {
        let actor_id = self.observe_token(token)?;
        let (slot, _) = self.slot(token.actor_serial()?)?;
        let completion = slot.completion.load(Ordering::Acquire);
        if completion.is_null() {
            return None;
        }
        // SAFETY: the slot retains one strong reference until reclamation,
        // which the caller's own reference excludes.
        let completion = unsafe {
            Arc::increment_strong_count(completion);
            Arc::from_raw(completion)
        };
        Some((completion, ActorIncarnation::from_id(actor_id)))
    }

    /// Visit every segment slot, stopping early when `visit` returns `Some`.
    #[cfg(test)]
    fn visit_slots<R>(&self, mut visit: impl FnMut(&IdentitySlot) -> Option<R>) -> Option<R> {
        for (class, entry) in self.segments.iter().enumerate() {
            let segment = entry.load(Ordering::Acquire);
            if segment.is_null() {
                continue;
            }
            for offset in 0..1usize << class {
                // SAFETY: a published segment holds `2^class` slots.
                if let Some(out) = visit(unsafe { &*segment.add(offset) }) {
                    return Some(out);
                }
            }
        }
        None
    }

    /// Register an identity for a fixed test actor id, bypassing reservation.
    /// Only for a registry the test owns, where no spawn can reserve the slot.
    #[cfg(test)]
    pub(crate) fn register_exact_for_test(&self, actor_id: u64) -> HewLocalPidId {
        let serial = id_serial(actor_id);
        let (position, _) = layout::decode(serial).expect("test id names an identity slot");
        self.ensure_segment(position.class);
        self.register(serial, actor_id, None)
    }

    /// Retire an identity registered by [`Self::register_exact_for_test`].
    #[cfg(test)]
    pub(crate) fn retire_exact_for_test(&self, actor_id: u64) {
        let serial = id_serial(actor_id);
        let (slot, generation) = self.slot(serial).expect("registered test identity");
        let _ = self.retire_identity(slot, serial, generation);
    }

    /// `(identities, live actors)` held by this registry.
    #[cfg(test)]
    pub(crate) fn counts(&self) -> (usize, usize) {
        let mut identities = 0;
        let _ = self.visit_slots::<()>(|slot| {
            identities += usize::from(slot.refs.load(Ordering::Acquire) & REFS_COUNT != 0);
            None
        });
        (identities, self.len.load(Ordering::Acquire))
    }

    /// Serials waiting for reuse.
    #[cfg(test)]
    pub(crate) fn recycled_len(&self) -> usize {
        self.free.access(|free| free.len())
    }
}

impl Drop for LiveActors {
    fn drop(&mut self) {
        for (class, entry) in (0u32..).zip(self.segments.iter_mut()) {
            let segment = *entry.get_mut();
            if segment.is_null() {
                continue;
            }
            for offset in 0..1usize << class {
                // SAFETY: exclusive `&mut self`; the segment holds `2^class` slots.
                let completion = unsafe { *(*segment.add(offset)).completion.get_mut() };
                if !completion.is_null() {
                    // SAFETY: the slot owned one strong reference from `register`.
                    drop(unsafe { Arc::from_raw(completion) });
                }
            }
            // SAFETY: allocated in `ensure_segment` with this layout.
            unsafe { dealloc(segment.cast(), Self::segment_layout(class)) };
        }
    }
}

#[inline]
fn current() -> Option<&'static LiveActors> {
    crate::platform::executor::current_live_actors_opt()
}

/// Reserve an identity serial in the current runtime.
pub(crate) fn reserve_identity() -> Option<u64> {
    crate::platform::executor::current_live_actors().reserve()
}

/// Publish a registered actor's allocation as live in the current runtime.
///
/// # Safety
///
/// `actor` must be a valid, fully initialised `HewActor` whose id names an
/// identity registered in the current runtime.
pub(crate) unsafe fn track_actor(actor: *mut HewActor) -> bool {
    // SAFETY: forwarded caller contract.
    unsafe { crate::platform::executor::current_live_actors().track(actor) }
}

/// Give a test-built actor a fresh identity in the current runtime and track it.
///
/// # Safety
///
/// `actor` must be a valid, fully initialised `HewActor` not already tracked.
#[cfg(test)]
pub(crate) unsafe fn track_test_actor(actor: *mut HewActor) -> bool {
    let actors = crate::platform::executor::current_live_actors();
    let Some(serial) = actors.reserve() else {
        return false;
    };
    // SAFETY: caller guarantees `actor` is valid and exclusively owned.
    unsafe {
        (*actor).id = crate::pid::next_actor_id(serial).expect("reserved serial is representable");
        let completion = (*actor).native_completion().cloned();
        (*actor).local_pid_id = actors.register(serial, (*actor).id, completion);
        actors.track(actor)
    }
}

/// Whether two actor ids name the same identity slot (in any generation).
#[cfg(test)]
pub(crate) fn shares_identity_slot_for_test(left: u64, right: u64) -> bool {
    let position = |id| layout::decode(id_serial(id)).map(|(position, _)| position);
    position(left).is_some() && position(left) == position(right)
}

/// The id `actor_id`'s identity slot carries in its next generation: an
/// incarnation of the same slot that is not live.
#[cfg(test)]
pub(crate) fn successor_id_for_test(actor_id: u64) -> u64 {
    let serial = id_serial(actor_id);
    let successor = layout::successor(serial).expect("the slot has a later generation");
    actor_id - serial + successor
}

#[cfg(test)]
pub(crate) fn actor_count_for_test() -> usize {
    current().map_or(0, |actors| actors.len.load(Ordering::Acquire))
}

#[cfg(test)]
pub(crate) fn identity_counts_for_test() -> (usize, usize) {
    current().map_or((0, 0), LiveActors::counts)
}

/// Remove an actor from the live tracking map.
pub(crate) fn untrack_actor(actor: *mut HewActor) -> bool {
    // SAFETY: caller guarantees `actor` is valid and not yet freed.
    let id = unsafe { (*actor).id };
    current().is_some_and(|actors| actors.untrack(id, actor))
}

/// Remove and return the actor tracked under `actor_id` if it still matches `expected`.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn take_actor_by_id(actor_id: u64, expected: *mut HewActor) -> Option<*mut HewActor> {
    current()
        .is_some_and(|actors| actors.untrack(actor_id, expected))
        .then_some(expected)
}

/// The live actor id behind a direct token in the current runtime.
pub(crate) fn resolve_token(token: HewLocalPidId) -> Option<u64> {
    current()?.resolve_token(token)
}

/// The actor id behind a direct token while any handle value names it.
pub(crate) fn observe_token(token: HewLocalPidId) -> Option<u64> {
    current()?.observe_token(token)
}

/// Whether `actor_id` still has an identity in the current runtime.
pub(crate) fn has_actor_identity(actor_id: u64) -> bool {
    current().is_some_and(|actors| actors.has_identity(actor_id))
}

/// Name `actor_id`'s identity as a handle value does, so it and its terminal
/// result outlive the allocation; false once the identity is reclaimed.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn retain_identity(actor_id: u64) -> bool {
    current().is_some_and(|actors| {
        actors.retain_token(HewLocalPidId::for_actor_serial(id_serial(actor_id)))
    })
}

/// Release a reference [`retain_identity`] took.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn release_identity(actor_id: u64) {
    if let Some(actors) = current() {
        let _ = actors.release_token(HewLocalPidId::for_actor_serial(id_serial(actor_id)));
    }
}

/// The terminal completion of `actor_id` while a handle value still names its
/// identity, live or retired. A transient reference keeps the identity from
/// being reclaimed while the completion is read.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn retained_completion(actor_id: u64) -> Option<Arc<NativeActorCompletion>> {
    if !retain_identity(actor_id) {
        return None;
    }
    let completion = token_completion(HewLocalPidId::for_actor_serial(id_serial(actor_id)))
        .filter(|(_, incarnation)| incarnation.actor_id() == actor_id)
        .map(|(completion, _)| completion);
    release_identity(actor_id);
    completion
}

/// The terminal completion a direct token names in the current runtime.
pub(crate) fn token_completion(
    token: HewLocalPidId,
) -> Option<(Arc<NativeActorCompletion>, ActorIncarnation)> {
    current()?.token_completion(token)
}

/// Swap `slot` to null under the owning actor's slot writer lease, serializing
/// against [`has_drain_blocking_suspended_actor`].
pub(crate) fn swap_slot_under_registry_lock(
    actor_id: u64,
    slot: &AtomicPtr<c_void>,
) -> *mut c_void {
    if let Some((identity, _)) = current().and_then(|actors| actors.slot(id_serial(actor_id))) {
        if identity.acquire_writer() {
            let prev = slot.swap(ptr::null_mut(), Ordering::AcqRel);
            identity.release_writer_keep_live();
            return prev;
        }
    }
    slot.swap(ptr::null_mut(), Ordering::AcqRel)
}

#[inline]
fn lease_live(actor_id: u64) -> Option<(*mut HewActor, SlotLeaseGuard<'static>)> {
    let (slot, _) = current()?.slot(id_serial(actor_id))?;
    slot.lease_live(actor_id)
}

/// Check whether an actor ID still maps to the expected live actor pointer.
pub(crate) fn with_live_actor_by_id<R>(
    actor_id: u64,
    expected: *mut HewActor,
    f: impl FnOnce(&HewActor) -> R,
) -> Option<R> {
    let (actor, _guard) = lease_live(actor_id)?;
    // SAFETY: `_guard` holds the slot lease across `f`.
    (actor == expected).then(|| f(unsafe { &*expected }))
}

/// Look up an actor by ID and return a copy of its raw pointer if live.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn get_actor_ptr_by_id(actor_id: u64) -> Option<*mut HewActor> {
    lease_live(actor_id).map(|(actor, _guard)| actor)
}

// ── Allocation lifetime word (`HewActor::send_pin_count`) ────────────────
//
// The low bits count the references that may still dereference an actor
// allocation: by-id pins, scheduler queue entries and the activation running
// it. The two high bits record who frees the allocation:
//
//   00  external: its holder frees it (raw spawn API, supervisor roster).
//   01  runtime-owned: the runtime frees it once its terminal cleanup ends.
//   11  retiring: terminal cleanup has claimed it and is ending its liveness.
//   10  retired: untracked; the release that drops the last reference frees it.
//
// A retired word only loses references: no pin can find an untracked actor,
// and a queue entry is retained only by a holder of another reference. The one
// release that leaves the word exactly `LIFETIME_RETIRED` is therefore the
// unique free point.

/// Reference count bits of the lifetime word.
pub(crate) const LIFETIME_REFS: u32 = (1 << 30) - 1;
const LIFETIME_RUNTIME: u32 = 1 << 30;
const LIFETIME_RETIRED: u32 = 1 << 31;
const LIFETIME_OWNER: u32 = LIFETIME_RUNTIME | LIFETIME_RETIRED;

/// Take one more lifetime reference.
///
/// # Safety
///
/// `actor` is live, and the caller already holds a reference to it or finds
/// it tracked under a slot lease.
#[inline]
pub(crate) unsafe fn retain_lifetime_ref(actor: *mut HewActor) {
    // SAFETY: caller guarantees a live allocation.
    let previous = unsafe { (*actor).send_pin_count.fetch_add(1, Ordering::AcqRel) };
    assert!(
        previous & LIFETIME_REFS < LIFETIME_REFS,
        "actor lifetime reference count overflow"
    );
}

/// Drop one lifetime reference. Returns `true` when it was the last reference
/// of a retired actor, which the caller must then free.
///
/// # Safety
///
/// The caller owns exactly one reference to the live `actor`.
#[inline]
#[must_use]
pub(crate) unsafe fn release_lifetime_ref(actor: *mut HewActor) -> bool {
    // AcqRel: the final release acquires every earlier holder's writes.
    // SAFETY: the caller's reference keeps the allocation live.
    let previous = unsafe { (*actor).send_pin_count.fetch_sub(1, Ordering::AcqRel) };
    assert!(
        previous & LIFETIME_REFS != 0,
        "actor lifetime reference count underflow"
    );
    previous == LIFETIME_RETIRED | 1
}

/// Hand the last reference of a retired actor to a scheduler worker, which
/// frees it when that reference is released after a no-op activation.
///
/// # Safety
///
/// `actor` is retired and the caller holds its only reference.
unsafe fn hand_off_retired_actor(actor: *mut HewActor) {
    crate::resume::sched_enqueue_owned(crate::activation::SchedulerQueueEntry { actor });
}

/// Mark a freshly built actor as freed by the runtime once it retires.
pub(crate) fn mark_runtime_owned(actor: &HewActor) {
    actor
        .send_pin_count
        .fetch_or(LIFETIME_RUNTIME, Ordering::AcqRel);
}

/// Take the allocation for an explicit owner: a supervisor adopting a child,
/// or a free path. Succeeds for an external actor and for a runtime-owned one
/// that has not begun retiring; once retirement claims it, the runtime alone
/// frees it.
pub(crate) fn claim_allocation(actor: &HewActor) -> bool {
    actor
        .send_pin_count
        .fetch_update(Ordering::AcqRel, Ordering::Acquire, |word| {
            match word & LIFETIME_OWNER {
                0 => Some(word),
                LIFETIME_RUNTIME => Some(word & !LIFETIME_RUNTIME),
                _ => None,
            }
        })
        .is_ok()
}

/// Adopt `actor` into a supervisor roster whose supervision edge the caller
/// has already written. An actor that reached its terminal state first may
/// have published its end to no supervisor, so it is refused; one that
/// reaches it later reads the edge after its terminal transition (`fence`
/// pairs with the terminal paths), so its end always reaches the roster.
pub(crate) fn adopt_supervised_child(actor: &HewActor) -> bool {
    std::sync::atomic::fence(Ordering::SeqCst);
    let state = actor.actor_state.load(Ordering::Acquire);
    if state == crate::internal::types::HewActorState::Stopped as i32
        || state == crate::internal::types::HewActorState::Crashed as i32
    {
        return false;
    }
    claim_allocation(actor)
}

/// Claim a runtime-owned actor for retirement. Fails for an external actor,
/// or one already retiring.
pub(crate) fn begin_retirement(actor: &HewActor) -> bool {
    actor
        .send_pin_count
        .fetch_update(Ordering::AcqRel, Ordering::Acquire, |word| {
            (word & LIFETIME_OWNER == LIFETIME_RUNTIME).then_some(word | LIFETIME_RETIRED)
        })
        .is_ok()
}

/// Return a retiring actor that could not be untracked to runtime ownership.
pub(crate) fn abandon_retirement(actor: &HewActor) {
    actor
        .send_pin_count
        .fetch_and(!LIFETIME_RETIRED, Ordering::AcqRel);
}

/// Publish retirement once the actor is untracked. From here the last
/// reference frees the allocation; with none left, a worker is handed one.
///
/// # Safety
///
/// `actor` is live, retiring and no longer tracked.
pub(crate) unsafe fn finish_retirement(actor: *mut HewActor) {
    // SAFETY: the caller keeps the retiring allocation live.
    let word = unsafe { &(*actor).send_pin_count };
    let previous = word.fetch_update(Ordering::AcqRel, Ordering::Acquire, |word| {
        debug_assert_eq!(word & LIFETIME_OWNER, LIFETIME_OWNER);
        // With no reference left, keep one for the hand-off below.
        Some((word & !LIFETIME_RUNTIME) + u32::from(word & LIFETIME_REFS == 0))
    });
    if previous.is_ok_and(|word| word & LIFETIME_REFS == 0) {
        // SAFETY: the update above minted the only reference.
        unsafe { hand_off_retired_actor(actor) };
    }
}

/// RAII guard holding one lifetime reference to a pinned actor.
pub(crate) struct ActorPin(*mut HewActor);

// SAFETY: `HewActor` is `Send`; the guard only touches the atomic
// `send_pin_count` field.
unsafe impl Send for ActorPin {}

impl Drop for ActorPin {
    #[inline]
    fn drop(&mut self) {
        // SAFETY: the pin owns one reference to the live allocation.
        if unsafe { release_lifetime_ref(self.0) } {
            // A pin can drop under any caller's locks, so the free runs on a
            // worker instead. Nothing else can reach a retired actor with no
            // references, so this thread may mint the worker's reference.
            // SAFETY: this release left the actor retired and unreferenced.
            unsafe {
                retain_lifetime_ref(self.0);
                hand_off_retired_actor(self.0);
            }
        }
    }
}

impl ActorPin {
    /// Borrow the pinned actor allocation.
    #[inline]
    #[must_use]
    pub(crate) fn actor(&self) -> &HewActor {
        // SAFETY: construction increments `send_pin_count` while the actor is
        // tracked; the free path cannot reclaim it until this guard drops.
        unsafe { &*self.0 }
    }

    /// Return the pinned actor pointer for existing internal operations.
    #[inline]
    #[must_use]
    pub(crate) fn as_ptr(&self) -> *mut HewActor {
        self.0
    }
}

/// Resolve one `ActorId` and hold its liveness/send pin until drop.
#[inline]
pub(crate) fn pin_actor_by_id(actor_id: u64) -> Option<ActorPin> {
    let (actor, guard) = lease_live(actor_id)?;
    // SAFETY: `guard` holds the slot's reader lease, so `untrack_actor`
    // cannot complete before the reference is counted.
    unsafe { retain_lifetime_ref(actor) };
    drop(guard);
    Some(ActorPin(actor))
}

/// Look up an actor by ID and, if live, call `f` with its raw pointer while
/// guaranteeing the allocation cannot be freed for the duration of `f`.
#[inline]
pub(crate) fn with_actor_send_by_id<R>(
    actor_id: u64,
    f: impl FnOnce(*mut HewActor) -> R,
) -> Option<R> {
    let pin = pin_actor_by_id(actor_id)?;
    Some(f(pin.as_ptr()))
}

/// Like [`with_actor_send_by_id`], lending the pin itself.
#[inline]
pub(crate) fn with_actor_pin<R>(actor_id: u64, f: impl FnOnce(&ActorPin) -> R) -> Option<R> {
    let pin = pin_actor_by_id(actor_id)?;
    Some(f(&pin))
}

/// The exact identity of one actor incarnation: its packed id, whose serial
/// names one identity slot generation and is never issued twice.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct ActorIncarnation {
    actor_id: u64,
}

impl ActorIncarnation {
    /// No wake target.
    pub(crate) const NONE: Self = Self { actor_id: 0 };

    /// Capture the incarnation of a live actor, or [`Self::NONE`] for null.
    ///
    /// # Safety
    ///
    /// `actor`, if non-null, must be live for the duration of this call.
    #[inline]
    pub(crate) unsafe fn of(actor: *mut HewActor) -> Self {
        if actor.is_null() {
            return Self::NONE;
        }
        // SAFETY: caller guarantees `actor` is live for this read.
        Self::from_id(unsafe { (*actor).id })
    }

    /// Rebuild an incarnation from its packed id (an ABI-boundary record).
    #[inline]
    pub(crate) const fn from_id(actor_id: u64) -> Self {
        Self { actor_id }
    }

    /// Whether this records no target at all.
    #[inline]
    pub(crate) const fn is_none(self) -> bool {
        self.actor_id == 0
    }

    /// The incarnation's packed actor id.
    #[inline]
    pub(crate) const fn actor_id(self) -> u64 {
        self.actor_id
    }
}

/// Pin the exact incarnation named by `target` and run `f` while it is held.
#[inline]
pub(crate) fn with_live_incarnation<R>(
    target: ActorIncarnation,
    f: impl FnOnce(&ActorPin) -> R,
) -> Option<R> {
    if target.is_none() {
        return None;
    }
    with_actor_pin(target.actor_id, f)
}

/// Check whether `actor_id` still maps to the expected live actor pointer.
pub(crate) fn is_actor_live_with_id(actor_id: u64, expected: *mut HewActor) -> bool {
    with_live_actor_by_id(actor_id, expected, |_| ()).is_some()
}

/// Lease every tracked slot in turn, stopping early when `visit` returns
/// `Some`. A slot untracked after the index was copied is skipped.
fn visit_live<R>(mut visit: impl FnMut(u64, *mut HewActor) -> Option<R>) -> Option<R> {
    let actors = current()?;
    actors
        .live_indices()
        .into_iter()
        .filter_map(|index| actors.slot_at(layout::position_of_index(index)?))
        .find_map(|slot| {
            let (id, actor, _guard) = slot.lease_any()?;
            visit(id, actor)
        })
}

/// Assert that actor cleanup ended every live actor route in the current
/// runtime. Spawn registers and tracks an identity under one publication
/// lease, so an untracked registry holds no unretired route.
pub(crate) fn assert_current_actor_routes_retired() {
    let live = current().map_or(0, |actors| actors.len.load(Ordering::Acquire));
    assert_eq!(live, 0, "live actor routes survived actor cleanup");
}

#[cfg(not(target_arch = "wasm32"))]
mod native {
    use super::{current, visit_live, ActorPtr, HewActor, Ordering};
    use crate::runtime::{rt_current, rt_current_opt};
    use std::collections::HashMap;

    #[inline]
    unsafe fn is_actor_drain_blocking(actor: *mut HewActor) -> bool {
        // SAFETY: caller holds the slot reader lease.
        let a = unsafe { &*actor };
        let state = a.actor_state.load(Ordering::Acquire);
        // A runnable actor is queued, held by a worker, or between the wake
        // that made it runnable and that wake's queue push: work to drain.
        if state == crate::internal::types::HewActorState::Runnable as i32 {
            return true;
        }
        if state != crate::internal::types::HewActorState::Suspended as i32 {
            return false;
        }
        if !a.checked_invocation.load(Ordering::Acquire).is_null() {
            return true;
        }
        let gate = a.parked_ask_channel.load(Ordering::Acquire);
        if gate.is_null() {
            return true;
        }
        // SAFETY: `parked_ask_channel` is swapped to null under `SLOT_WRITER`
        // before releasing the retained channel.
        let cancelled = unsafe {
            (*gate.cast::<crate::reply_channel::HewReplyChannel>())
                .cancelled
                .load(Ordering::Acquire)
        };
        !cancelled
    }

    pub(crate) fn has_drain_blocking_suspended_actor() -> bool {
        // SAFETY: the visit holds the slot reader lease across inspection,
        // serializing against `swap_slot_under_registry_lock` and `untrack_actor`.
        visit_live(|_, actor| unsafe { is_actor_drain_blocking(actor) }.then_some(())).is_some()
    }

    /// Safe to call only once worker threads are joined: the returned pointers
    /// are unpinned, so a concurrent free would dangle them.
    pub(crate) fn snapshot_live_actor_ptrs() -> Vec<*mut HewActor> {
        let mut ptrs = Vec::new();
        let _ = visit_live::<()>(|_, actor| {
            ptrs.push(actor);
            None
        });
        ptrs
    }

    /// Copy identities while workers are live. Resolve each through a fresh pin
    /// before accessing its allocation; an actor may retire after this snapshot.
    pub(crate) fn snapshot_live_actor_ids() -> Vec<u64> {
        let mut ids = Vec::new();
        let _ = visit_live::<()>(|id, _| {
            ids.push(id);
            None
        });
        ids
    }

    /// Take every tracked actor out of the live registry, retiring each live
    /// route.
    pub(crate) fn drain_all_for_cleanup() -> HashMap<u64, ActorPtr> {
        let Some(actors) = current() else {
            return HashMap::new();
        };
        let mut live = Vec::new();
        let _ = visit_live::<()>(|id, actor| {
            live.push((id, actor));
            None
        });
        live.into_iter()
            .filter(|&(id, actor)| actors.untrack(id, actor))
            .map(|(id, actor)| (id, ActorPtr(actor)))
            .collect()
    }

    pub(crate) fn push_deferred_teardown_thread(handle: std::thread::JoinHandle<()>) {
        let finished = rt_current()
            .live_actors
            .deferred_teardown_threads
            .access(|threads| {
                threads.push(handle);
                let mut finished = Vec::new();
                for i in (0..threads.len()).rev() {
                    if threads[i].is_finished() {
                        finished.push(threads.swap_remove(i));
                    }
                }
                finished
            });
        for handle in finished {
            crate::util::report_join_panic("deferred teardown thread", handle.join());
        }
    }

    pub(crate) fn drain_deferred_teardown_threads() {
        let Some(rt) = rt_current_opt() else { return };
        let threads = &rt.live_actors.deferred_teardown_threads;
        loop {
            let handles = threads.access(|threads| {
                if threads.is_empty() {
                    None
                } else {
                    Some(std::mem::take(threads))
                }
            });
            let Some(handles) = handles else { return };
            for handle in handles {
                crate::util::report_join_panic("deferred teardown thread", handle.join());
            }
        }
    }

    #[cfg(test)]
    pub(crate) fn deferred_teardown_thread_count() -> usize {
        rt_current()
            .live_actors
            .deferred_teardown_threads
            .access(|threads| threads.len())
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) use native::deferred_teardown_thread_count;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use native::{
    drain_all_for_cleanup, drain_deferred_teardown_threads, has_drain_blocking_suspended_actor,
    push_deferred_teardown_thread, snapshot_live_actor_ids, snapshot_live_actor_ptrs,
};

#[cfg(target_arch = "wasm32")]
mod wasm_guest {
    use super::{visit_live, ActorIncarnation, HewActor, Ordering};

    fn is_guest_actor_active(ptr: *mut HewActor) -> bool {
        use crate::internal::types::HewActorState;
        // SAFETY: caller holds the slot lease.
        let actor = unsafe { &*ptr };
        let state = actor.actor_state.load(Ordering::Acquire);
        ![
            HewActorState::Idle,
            HewActorState::Stopped,
            HewActorState::Crashed,
        ]
        .iter()
        .any(|idle| state == *idle as i32)
            || !actor.checked_invocation.load(Ordering::Acquire).is_null()
    }

    /// Retained guest snapshots require every actor turn and its cleanup to finish.
    pub(crate) fn has_active_guest_actor() -> bool {
        visit_live(|_, actor| is_guest_actor_active(actor).then_some(())).is_some()
    }

    /// Copy exact incarnations before cooperative cleanup advances the driver.
    pub(crate) fn snapshot_live_incarnations() -> Vec<ActorIncarnation> {
        let mut incarnations = Vec::new();
        let _ = visit_live::<()>(|_, actor| {
            // SAFETY: the visit's lease retains this tracked allocation.
            incarnations.push(unsafe { ActorIncarnation::of(actor) });
            None
        });
        incarnations
    }
}

#[cfg(target_arch = "wasm32")]
pub(crate) use wasm_guest::{has_active_guest_actor, snapshot_live_incarnations};

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;

    /// Register a fresh identity in a standalone registry, as spawn does.
    fn register(actors: &LiveActors) -> (u64, HewLocalPidId) {
        let serial = actors.reserve().expect("identity slot");
        let id = crate::pid::hew_pid_make(0, serial);
        (id, actors.register(serial, id, None))
    }

    fn retire(actors: &LiveActors, id: u64) -> bool {
        let (slot, generation) = actors.slot(id_serial(id)).expect("registered identity");
        actors.retire_identity(slot, id_serial(id), generation)
    }

    /// A label reads the slot, counted from one, and the generation from the
    /// serial alone; the route slot above it and an unissued serial do not
    /// change how the number reads.
    #[test]
    fn actor_label_reads_slot_and_generation() {
        let second = layout::successor(7).expect("a second generation");
        let third = layout::successor(second).expect("a third generation");
        assert_eq!(ActorLabel::of(7).to_string(), "7.1");
        assert_eq!(ActorLabel::of(second).to_string(), "7.2");
        assert_eq!(ActorLabel::of(third).parts(), Some((7, 3)));
        assert_eq!(
            ActorLabel::of(crate::pid::hew_pid_make(3, second)).to_string(),
            "7.2"
        );
        let unissued = never_issued_actor_id_for_test(5);
        assert_eq!(ActorLabel::of(unissued).to_string(), unissued.to_string());
        assert_eq!(ActorLabel::of(0).to_string(), "0");
        assert_eq!(ActorLabel::of_serial(third).to_string(), "7.3");
        let routed = crate::pid::hew_pid_make(3, 7);
        assert_eq!(
            ActorLabel::of_serial(routed).to_string(),
            routed.to_string(),
            "a number wider than a serial names no slot"
        );
    }

    #[test]
    fn serial_layout_round_trips_every_class_boundary() {
        for index in [0, 1, 2, 3, 6, 7, 1023, 1024, (1 << 20) - 2, (1 << 20) - 1] {
            let position = layout::position_of_index(index).expect("representable index");
            assert_eq!(
                (1 << position.class) - 1 + position.offset,
                index,
                "a position addresses its dense index"
            );
            let serial = layout::encode(position, 1);
            assert_eq!(
                serial,
                index + 1,
                "a first incarnation takes the next small serial"
            );
            assert_eq!(layout::decode(serial), Some((position, 1)));
            let next = layout::successor(serial).expect("a fresh slot has generations left");
            assert_eq!(layout::decode(next), Some((position, 2)));
            assert!(next > layout::encode(position, 1));
            let third = layout::successor(next).expect("a fresh slot has generations left");
            assert_eq!(layout::decode(third), Some((position, 3)));
        }
        assert_eq!(layout::decode(0), None, "zero is the invalid actor serial");
        assert_eq!(
            layout::position_of_index(exhausted_fresh_index_for_test()),
            None
        );
    }

    #[test]
    fn a_slot_whose_generations_run_out_is_set_aside_not_wrapped() {
        // The last class keeps one later-generation bit: two incarnations.
        let last = layout::position_of_index(exhausted_fresh_index_for_test() - 1)
            .expect("last representable index");
        let second = layout::successor(layout::encode(last, 1)).expect("second generation");
        assert_eq!(layout::decode(second), Some((last, 2)));
        assert_eq!(layout::successor(second), None);

        // A low class has generations to spare and never steps backward.
        let mut serial = layout::encode(layout::position_of_index(0).unwrap(), 1);
        for _ in 0..64 {
            let next = layout::successor(serial).unwrap();
            assert!(next > serial, "generations never wrap toward an old serial");
            serial = next;
        }
    }

    #[test]
    fn the_densest_slot_stops_where_its_reference_tag_ends() {
        let first = layout::position_of_index(0).unwrap();
        let generations = layout::max_generation(first.class);
        assert_eq!(generations, u64::from(u32::MAX));
        let last = layout::encode(first, generations);
        assert_eq!(layout::decode(last), Some((first, generations)));
        assert_eq!(layout::successor(last), None);

        // The last generation's token owns its slot; the first generation's
        // stale token, the farthest from it, can neither retain nor release it.
        let actors = LiveActors::new();
        actors.ensure_segment(first.class);
        actors.free.access(|free| free.push_back(last));
        let serial = actors.reserve().expect("the seeded generation");
        assert_eq!(serial, last);
        let id = crate::pid::hew_pid_make(0, serial);
        let token = actors.register(serial, id, None);
        let stale = HewLocalPidId::for_actor_serial(layout::encode(first, 1));
        assert!(!actors.retain_token(stale));
        assert_eq!(actors.release_token(stale), IdentityRelease::NotHeld);
        assert_eq!(actors.observe_token(token), Some(id));

        // Retiring the last generation sets the slot aside.
        assert!(retire(&actors, id));
        assert_eq!(actors.recycled_len(), 0);
    }

    #[test]
    fn churn_recycles_one_slot_and_keeps_storage_bounded() {
        let actors = LiveActors::new();
        let mut serials = std::collections::HashSet::new();
        let mut slots = std::collections::HashSet::new();
        for _ in 0..10_000 {
            let (id, token) = register(&actors);
            assert!(serials.insert(id), "no serial is issued twice");
            slots.insert(layout::decode(id_serial(id)).unwrap().0);
            assert_eq!(actors.resolve_token(token), Some(id));
            assert!(retire(&actors, id));
            assert_eq!(actors.observe_token(token), None);
        }
        assert_eq!(slots.len(), 1, "sequential churn reuses one identity slot");
        assert_eq!(actors.counts(), (0, 0));
        assert_eq!(actors.recycled_len(), 1);
    }

    #[test]
    fn stale_ids_and_tokens_fail_closed_after_their_slot_is_recycled() {
        let _rt = crate::scheduler::NoWorkerSchedulerForTest::install();
        let mut first = Box::new(crate::test_actor::stub_actor());
        let first_raw: *mut HewActor = &raw mut *first;
        // SAFETY: the boxed stub stays live and untracked until this call.
        assert!(unsafe { track_test_actor(first_raw) });
        let (stale_id, stale_token) = (first.id, first.local_pid_id);
        assert!(untrack_actor(first_raw));

        let mut second = Box::new(crate::test_actor::stub_actor());
        let second_raw: *mut HewActor = &raw mut *second;
        // SAFETY: as above.
        assert!(unsafe { track_test_actor(second_raw) });
        assert_eq!(
            layout::decode(id_serial(second.id)).unwrap().0,
            layout::decode(id_serial(stale_id)).unwrap().0,
            "the second incarnation reuses the first one's slot"
        );
        assert_ne!(second.id, stale_id);
        assert_ne!(second.local_pid_id, stale_token);

        // Every by-id and by-token authority refuses the dead incarnation.
        assert!(pin_actor_by_id(stale_id).is_none());
        assert_eq!(get_actor_ptr_by_id(stale_id), None);
        assert!(!is_actor_live_with_id(stale_id, second_raw));
        assert_eq!(take_actor_by_id(stale_id, second_raw), None);
        assert_eq!(resolve_token(stale_token), None);
        assert_eq!(observe_token(stale_token), None);
        assert!(!has_actor_identity(stale_id));
        let live = current().unwrap();
        assert!(!live.retain_token(stale_token));
        assert_eq!(live.release_token(stale_token), IdentityRelease::NotHeld);

        // The live occupant is untouched by the stale operations.
        assert_eq!(get_actor_ptr_by_id(second.id), Some(second_raw));
        assert_eq!(resolve_token(second.local_pid_id), Some(second.id));
        assert!(untrack_actor(second_raw));
        assert_eq!(live.counts(), (0, 0));
    }

    #[test]
    fn a_retired_identity_lives_until_its_last_handle_is_released() {
        let actors = LiveActors::new();
        let (id, token) = register(&actors);
        assert!(actors.retain_token(token));
        assert!(actors.retain_token(token));
        assert!(!retire(&actors, id));
        // Retirement is exact: a second retire changes nothing.
        assert!(!retire(&actors, id));

        assert_eq!(actors.resolve_token(token), None);
        assert_eq!(actors.observe_token(token), Some(id));
        assert!(actors.has_identity(id));
        assert_eq!(actors.counts(), (1, 0));
        assert_eq!(actors.release_token(token), IdentityRelease::Released);
        assert_eq!(actors.observe_token(token), Some(id));
        assert_eq!(actors.release_token(token), IdentityRelease::Reclaimed(id));
        assert_eq!(actors.observe_token(token), None);
        assert!(!actors.has_identity(id));
        assert_eq!(actors.release_token(token), IdentityRelease::NotHeld);
        assert_eq!(actors.counts(), (0, 0));

        // Held handles keep exactly their own slot; churn around them recycles.
        let (held_id, held) = register(&actors);
        assert!(actors.retain_token(held));
        assert!(!retire(&actors, held_id));
        for _ in 0..2_000 {
            let (other_id, other) = register(&actors);
            assert_ne!(other, held);
            assert!(retire(&actors, other_id));
        }
        assert_eq!(actors.counts(), (1, 0));
        assert_eq!(actors.observe_token(held), Some(held_id));
        assert_eq!(
            actors.release_token(held),
            IdentityRelease::Reclaimed(held_id)
        );
    }

    #[test]
    fn sequential_runtime_registries_never_reuse_process_identity() {
        let first = LiveActors::new();
        let (old_id, old) = register(&first);
        assert!(retire(&first, old_id));
        drop(first);

        let second = LiveActors::new();
        let (new_id, new) = register(&second);
        assert_ne!(new, old);
        assert_ne!(new_id, old_id);
        assert_eq!(second.resolve_token(old), None);
        assert_eq!(second.resolve_token(new), Some(new_id));

        // A token from a concurrent registry never resolves in another one.
        let third = LiveActors::new();
        let (_, foreign) = register(&third);
        assert_eq!(second.resolve_token(foreign), None);
    }

    #[test]
    fn unpublished_reservations_return_with_a_new_generation() {
        let actors = LiveActors::new();
        let serial = actors.reserve().unwrap();
        actors.release_reservation(serial);
        let next = actors.reserve().unwrap();
        assert_ne!(next, serial);
        assert_eq!(
            layout::decode(next).unwrap().0,
            layout::decode(serial).unwrap().0
        );
    }

    #[test]
    fn concurrent_retain_resolve_release_and_retire() {
        let actors = Arc::new(LiveActors::new());
        let (id, token) = register(&actors);
        let barrier = Arc::new(std::sync::Barrier::new(9));
        let workers: Vec<_> = (0..8)
            .map(|_| {
                let actors = Arc::clone(&actors);
                let barrier = Arc::clone(&barrier);
                std::thread::spawn(move || {
                    assert!(actors.retain_token(token));
                    barrier.wait();
                    for _ in 0..1_000 {
                        assert!(actors.retain_token(token));
                        let _ = actors.resolve_token(token);
                        assert_eq!(actors.release_token(token), IdentityRelease::Released);
                    }
                    actors.release_token(token)
                })
            })
            .collect();
        barrier.wait();
        let retire_reclaimed = retire(&actors, id);
        let release_reclaimed = workers
            .into_iter()
            .map(|worker| worker.join().expect("identity worker"))
            .filter(|release| *release == IdentityRelease::Reclaimed(id))
            .count();
        assert_eq!(
            release_reclaimed + usize::from(retire_reclaimed),
            1,
            "exactly one of the final release and retirement reclaims the identity"
        );
        assert_eq!(actors.observe_token(token), None);
        assert_eq!(actors.counts(), (0, 0));
    }

    #[test]
    fn ownership_moves_once_between_runtime_external_and_retired() {
        let actor = crate::test_actor::stub_actor();
        let refs = |actor: &HewActor| actor.send_pin_count.load(Ordering::Acquire);
        // External actors belong to their holder and never retire.
        assert!(claim_allocation(&actor));
        assert!(!begin_retirement(&actor));

        // An adopter takes a runtime-owned actor before it retires.
        mark_runtime_owned(&actor);
        assert!(claim_allocation(&actor));
        assert!(!begin_retirement(&actor));
        assert_eq!(refs(&actor), 0);

        // A retirement that cannot end liveness hands the actor back.
        mark_runtime_owned(&actor);
        assert!(begin_retirement(&actor));
        abandon_retirement(&actor);
        assert!(claim_allocation(&actor));

        // Once retirement claims it, no adopter or free path can.
        mark_runtime_owned(&actor);
        assert!(begin_retirement(&actor));
        assert!(!claim_allocation(&actor));
        assert!(!begin_retirement(&actor));
        let raw = std::ptr::from_ref(&actor).cast_mut();
        // SAFETY: the stub stays live; one reference stands in for an activation.
        unsafe {
            retain_lifetime_ref(raw);
            finish_retirement(raw);
            assert!(!claim_allocation(&actor));
            // The last release of a retired actor is the free point.
            assert!(release_lifetime_ref(raw));
        }
        assert_eq!(refs(&actor), LIFETIME_RETIRED);
    }

    #[test]
    fn a_supervisor_adopts_only_a_child_that_has_not_ended() {
        use crate::internal::types::HewActorState;
        for (state, adopted) in [
            (HewActorState::Idle, true),
            (HewActorState::Runnable, true),
            (HewActorState::Stopped, false),
            (HewActorState::Crashed, false),
        ] {
            let actor = crate::test_actor::stub_actor();
            mark_runtime_owned(&actor);
            actor.actor_state.store(state as i32, Ordering::Release);
            assert_eq!(adopt_supervised_child(&actor), adopted, "{state:?}");
            // A refused child stays the runtime's to retire and free.
            assert_eq!(begin_retirement(&actor), !adopted, "{state:?}");
        }
    }

    #[test]
    fn liveness_reads_treat_missing_runtime_as_empty_registry() {
        let _lock = crate::scheduler::SchedTestLock::acquire();
        assert!(
            crate::runtime::rt_default().is_none(),
            "test requires the runtime slot to be empty"
        );

        let actor = std::ptr::dangling_mut::<HewActor>();
        assert_eq!(with_live_actor_by_id(42, actor, |_| unreachable!()), None);
        assert_eq!(get_actor_ptr_by_id(42), None);
        assert!(!is_actor_live_with_id(42, actor));
        assert!(drain_all_for_cleanup().is_empty());
        drain_deferred_teardown_threads();
    }

    #[test]
    fn push_deferred_teardown_thread_reaps_already_finished_handles() {
        use std::sync::atomic::AtomicBool;

        let _rt = crate::scheduler::NoWorkerSchedulerForTest::install();

        for _ in 0..3 {
            let handle = std::thread::spawn(|| {});
            while !handle.is_finished() {
                std::thread::yield_now();
            }
            push_deferred_teardown_thread(handle);
        }

        let handle = std::thread::spawn(|| {});
        while !handle.is_finished() {
            std::thread::yield_now();
        }
        push_deferred_teardown_thread(handle);
        assert_eq!(deferred_teardown_thread_count(), 0);

        let release = Arc::new(AtomicBool::new(false));
        let release2 = Arc::clone(&release);
        push_deferred_teardown_thread(std::thread::spawn(move || {
            while !release2.load(Ordering::Acquire) {
                std::thread::yield_now();
            }
        }));

        let handle = std::thread::spawn(|| {});
        while !handle.is_finished() {
            std::thread::yield_now();
        }
        push_deferred_teardown_thread(handle);
        assert_eq!(deferred_teardown_thread_count(), 1);

        release.store(true, Ordering::Release);
        drain_deferred_teardown_threads();
        assert_eq!(deferred_teardown_thread_count(), 0);
    }

    #[test]
    fn scans_visit_only_the_tracked_slots() {
        use crate::internal::types::HewActorState;
        let _rt = crate::scheduler::NoWorkerSchedulerForTest::install();
        let stubs: Vec<*mut HewActor> = (0..64)
            .map(|_| {
                let stub = crate::test_actor::stub_actor();
                stub.actor_state
                    .store(HewActorState::Idle as i32, Ordering::Relaxed);
                Box::into_raw(Box::new(stub))
            })
            .collect();
        for &raw in &stubs {
            // SAFETY: each boxed stub is live and untracked.
            assert!(unsafe { track_test_actor(raw) });
        }
        // Untracking from the front moves later entries within their shards.
        // Each untracked stub is then suspended, so a scan that still reached
        // one would report a drain-blocking actor.
        for &raw in stubs.iter().step_by(2) {
            assert!(untrack_actor(raw));
            // SAFETY: the stub stays live and owned by this test.
            unsafe { &*raw }
                .actor_state
                .store(HewActorState::Suspended as i32, Ordering::Relaxed);
        }
        let mut live = snapshot_live_actor_ids();
        live.sort_unstable();
        let mut expected: Vec<u64> = stubs
            .iter()
            .skip(1)
            .step_by(2)
            // SAFETY: the stubs stay live until the end of the test.
            .map(|&raw| unsafe { (*raw).id })
            .collect();
        expected.sort_unstable();
        assert_eq!(live, expected);
        let actors = current().unwrap();
        assert_eq!(actors.live_indices().len(), expected.len());
        assert!(!has_drain_blocking_suspended_actor());

        assert_eq!(drain_all_for_cleanup().len(), expected.len());
        assert!(actors.live_indices().is_empty());
        assert_current_actor_routes_retired();
        for raw in stubs {
            // SAFETY: every stub is untracked and owned by this test.
            drop(unsafe { Box::from_raw(raw) });
        }
    }

    #[test]
    fn cleanup_refuses_a_surviving_live_route() {
        let _rt = crate::scheduler::NoWorkerSchedulerForTest::install();
        let mut actor = Box::new(crate::test_actor::stub_actor());
        let raw: *mut HewActor = &raw mut *actor;
        // SAFETY: the boxed stub stays live and untracked until this call.
        assert!(unsafe { track_test_actor(raw) });
        assert!(std::panic::catch_unwind(assert_current_actor_routes_retired).is_err());
        assert!(untrack_actor(raw));
        assert_current_actor_routes_retired();
    }

    #[test]
    fn concurrent_track_pin_and_untrack_stress() {
        use std::sync::Barrier;

        const THREADS: usize = 8;
        const ACTORS_PER_THREAD: usize = 32;

        let _rt = crate::scheduler::NoWorkerSchedulerForTest::install();
        assert_eq!(actor_count_for_test(), 0);

        let owned: Arc<Vec<usize>> = Arc::new(
            (0..THREADS * ACTORS_PER_THREAD)
                .map(|_| Box::into_raw(Box::new(crate::test_actor::stub_actor())) as usize)
                .collect(),
        );
        let start = Arc::new(Barrier::new(THREADS + 1));
        let rt = std::ptr::from_ref(crate::runtime::rt_current()) as usize;

        let workers: Vec<_> = (0..THREADS)
            .map(|tid| {
                let owned = Arc::clone(&owned);
                let start = Arc::clone(&start);
                std::thread::spawn(move || {
                    // SAFETY: the test runtime outlives every worker.
                    let _enter = unsafe {
                        crate::runtime::enter(&*(rt as *const crate::runtime::RuntimeInner))
                    };
                    start.wait();
                    for offset in 0..ACTORS_PER_THREAD {
                        let raw = owned[tid * ACTORS_PER_THREAD + offset] as *mut HewActor;
                        // SAFETY: each worker owns its disjoint stub actors.
                        assert!(unsafe { track_test_actor(raw) });
                        // SAFETY: as above.
                        let id = unsafe { (*raw).id };
                        // SAFETY: as above; a tracked actor refuses a second track.
                        assert!(!unsafe { track_actor(raw) });
                        assert!(is_actor_live_with_id(id, raw));
                        assert_eq!(get_actor_ptr_by_id(id), Some(raw));
                        let pin = pin_actor_by_id(id).expect("tracked actor must pin");
                        assert_eq!(pin.actor().id, id);
                        drop(pin);
                        // SAFETY: `raw` is live until the test frees it.
                        let slot = unsafe { &(*raw).parked_ask_channel };
                        let _ = swap_slot_under_registry_lock(id, slot);
                        if offset % 2 == 0 {
                            assert!(untrack_actor(raw));
                            assert!(!is_actor_live_with_id(id, raw));
                        }
                    }
                })
            })
            .collect();

        start.wait();
        for _ in 0..64 {
            let _ = has_drain_blocking_suspended_actor();
            let _ = snapshot_live_actor_ids();
        }
        for worker in workers {
            worker.join().expect("live_actors stress worker panicked");
        }

        let expected_remaining = (THREADS * ACTORS_PER_THREAD) / 2;
        assert_eq!(actor_count_for_test(), expected_remaining);
        assert_eq!(snapshot_live_actor_ptrs().len(), expected_remaining);
        let drained = drain_all_for_cleanup();
        assert_eq!(drained.len(), expected_remaining);
        assert_eq!(actor_count_for_test(), 0);
        assert!(snapshot_live_actor_ids().is_empty());
        assert_eq!(identity_counts_for_test(), (0, 0));
        for raw in owned.iter() {
            // SAFETY: every stub is untracked and owned by this test.
            drop(unsafe { Box::from_raw(*raw as *mut HewActor) });
        }
    }
}
