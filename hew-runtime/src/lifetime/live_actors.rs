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
//! # Identity and address
//!
//! A local actor id packs a route slot over the actor's *serial* (`pid.rs`):
//! the place its spawn took in the process, counted from one and never issued
//! twice. The serial is the identity that programs, diagnostics, observers and
//! peers see. It depends on spawn order alone, so a program prints the same
//! one in every run and in the sandbox VM.
//!
//! The identity slot is where the runtime finds that actor, and its *address*
//! never leaves the process. A direct handle token is the address under the
//! actor-token tag ([`HewLocalPidId::for_actor_address`]):
//!
//! ```text
//! address = (class + 1) << PAYLOAD_BITS | (generation - 1) << class | offset
//! ```
//!
//! Slot index `i` lives in segment `class = floor(log2(i + 1))` at
//! `offset = i + 1 - 2^class`. Segment `class` holds `2^class` slots and is
//! allocated when its first slot is needed. Fresh slot indices come from one
//! process-wide counter, so sequential and concurrent runtimes never share an
//! address. Retired slots are reused in FIFO order and every reuse advances
//! the generation, so a token naming an earlier generation finds a different
//! occupant and fails closed. A handle value keeps its slot from being reused,
//! so generations may wrap: spawns are never counted against a capacity. A
//! reference that keeps nothing alive ([`ActorIncarnation`]) carries the id
//! beside the address and checks it.
//!
//! Lookups by token or incarnation take two loads and no lock. A bare id, from
//! a peer or the C ABI, is first mapped to its address under the lock that
//! reservation and reuse take. Scans visit only tracked slots, through an
//! index that tracking and untracking maintain. The slot table is bounded by
//! the most identities alive at once, never by the number of spawns.

use rustc_hash::FxHashMap;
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

/// Address geometry. `wasm32` handle tokens are one 32-bit word that also
/// carries the actor-token tag, so its addresses are 31 bits wide.
mod layout {
    #[cfg(not(target_arch = "wasm32"))]
    const ADDRESS_BITS: u32 = 48;
    #[cfg(target_arch = "wasm32")]
    const ADDRESS_BITS: u32 = 31;
    #[cfg(not(target_arch = "wasm32"))]
    const CLASS_BITS: u32 = 6;
    #[cfg(target_arch = "wasm32")]
    const CLASS_BITS: u32 = 5;
    const PAYLOAD_BITS: u32 = ADDRESS_BITS - CLASS_BITS;
    const PAYLOAD_MASK: u64 = (1 << PAYLOAD_BITS) - 1;
    /// Segment classes, each keeping at least one generation bit.
    pub(super) const CLASS_COUNT: usize = PAYLOAD_BITS as usize;

    // The field holds `class + 1`, so no address is zero.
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

    /// A slot's generations: what its address field holds, capped so the
    /// identity reference word (`refs_tag`) carries the whole generation.
    pub(super) fn max_generation(class: u32) -> u64 {
        (1 << (PAYLOAD_BITS - class)).min(u64::from(u32::MAX))
    }

    pub(super) fn encode(position: Position, generation: u64) -> u64 {
        debug_assert!((1..=max_generation(position.class)).contains(&generation));
        (u64::from(position.class + 1) << PAYLOAD_BITS)
            | ((generation - 1) << position.class)
            | position.offset
    }

    /// Split an address into its slot position and generation, or `None` for
    /// a number that addresses no slot.
    pub(super) fn decode(address: u64) -> Option<(Position, u64)> {
        let class = u32::try_from(address >> PAYLOAD_BITS)
            .ok()?
            .checked_sub(1)?;
        if class as usize >= CLASS_COUNT {
            return None;
        }
        let payload = address & PAYLOAD_MASK;
        let generation = (payload >> class) + 1;
        (generation <= max_generation(class)).then(|| {
            (
                Position {
                    class,
                    offset: payload & ((1 << class) - 1),
                },
                generation,
            )
        })
    }

    /// The address of the slot's next generation.
    pub(super) fn successor(address: u64) -> Option<u64> {
        let (position, generation) = decode(address)?;
        Some(encode(
            position,
            generation % max_generation(position.class) + 1,
        ))
    }
}

use layout::{Position, CLASS_COUNT};

/// The next serial this process issues: an actor's place in its spawn order.
static NEXT_SERIAL: AtomicU64 = AtomicU64::new(1);

/// The next never-used slot index in this process. Fresh indices are shared
/// by every runtime so an address names one slot process-wide.
static NEXT_FRESH_INDEX: AtomicU64 = AtomicU64::new(0);

#[cfg(test)]
thread_local! {
    /// One-shot replacement for the serial counter, so a test can drive its
    /// boundary without spending the process-wide counter.
    static SERIAL_SEED: std::cell::Cell<Option<u64>> = const { std::cell::Cell::new(None) };
}

/// Make the next serial reserved on this thread `serial`. One-shot.
#[cfg(test)]
pub(crate) fn seed_next_serial_for_test(serial: u64) {
    SERIAL_SEED.with(|slot| slot.set(Some(serial)));
}

/// A stub actor id, distinct for each `n`, that no spawn can issue, so a
/// fixture's entries in a process-wide table never meet a real actor's.
#[cfg(test)]
pub(crate) fn never_issued_actor_id_for_test(n: u64) -> u64 {
    (1 << 47) | n
}

/// Issue the next serial, or `None` once the packed id cannot carry another.
fn take_serial() -> Option<u64> {
    #[cfg(test)]
    if let Some(serial) = SERIAL_SEED.with(std::cell::Cell::take) {
        return crate::pid::actor_slot_fits_internal_alias(serial).then_some(serial);
    }
    // Stop at the first unrepresentable serial instead of walking past it.
    NEXT_SERIAL
        .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |serial| {
            crate::pid::actor_slot_fits_internal_alias(serial).then_some(serial + 1)
        })
        .ok()
}

fn take_fresh_position() -> Option<Position> {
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
    crate::pid::hew_pid_serial(actor_id)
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
    /// Packed id of the occupying incarnation; written before the references
    /// that name it and cleared when the identity is reclaimed.
    id: AtomicU64,
    /// The live allocation while `SLOT_LIVE` is set.
    actor: AtomicPtr<HewActor>,
    /// Terminal completion retained for observers (`Arc::into_raw`), so a
    /// `stopped` issued after reclamation still reads the incarnation's result.
    completion: AtomicPtr<NativeActorCompletion>,
    /// Where this slot sits in the live index while tracked; written under
    /// that index's lock.
    live_index: AtomicUsize,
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

/// An identity reserved for one spawn: the serial it issues and the slot it
/// occupies.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Reservation {
    pub(crate) serial: u64,
    address: u64,
}

/// Which slot each reserved serial occupies, and the slots no serial occupies.
struct Occupancy {
    /// Vacant addresses, oldest first.
    vacant: VecDeque<u64>,
    /// The address of each reserved or registered serial.
    addresses: FxHashMap<u64, u64>,
}

/// Runtime-owned actor identity and liveness state.
pub(crate) struct LiveActors {
    segments: [AtomicPtr<IdentitySlot>; CLASS_COUNT],
    occupancy: PoisonSafe<Occupancy>,
    /// Dense indices of the tracked slots.
    live: PoisonSafe<Vec<u64>>,
    /// Background teardown threads that hold raw actor/supervisor pointers.
    #[cfg(not(target_arch = "wasm32"))]
    deferred_teardown_threads: PoisonSafe<Vec<std::thread::JoinHandle<()>>>,
}

impl LiveActors {
    /// Construct an empty registry for a runtime.
    pub(crate) const fn new() -> Self {
        Self {
            segments: [const { AtomicPtr::new(ptr::null_mut()) }; CLASS_COUNT],
            occupancy: PoisonSafe::new(Occupancy {
                vacant: VecDeque::new(),
                addresses: FxHashMap::with_hasher(rustc_hash::FxBuildHasher),
            }),
            live: PoisonSafe::new(Vec::new()),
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

    /// The slot an address names, with its generation.
    #[inline]
    fn slot(&self, address: u64) -> Option<(&IdentitySlot, u64)> {
        let (position, generation) = layout::decode(address)?;
        Some((self.slot_at(position)?, generation))
    }

    /// The slot a direct token names, with its generation.
    #[inline]
    fn token_slot(&self, token: HewLocalPidId) -> Option<(&IdentitySlot, u64)> {
        self.slot(token.actor_address()?)
    }

    /// The direct token of the identity `serial` names.
    fn token_of_serial(&self, serial: u64) -> Option<HewLocalPidId> {
        let address = self
            .occupancy
            .access(|occupancy| occupancy.addresses.get(&serial).copied())?;
        Some(HewLocalPidId::for_actor_address(address))
    }

    /// The slot of the identity `actor_id` names; its `id` says whether that
    /// identity is still the occupant.
    fn id_slot(&self, actor_id: u64) -> Option<&IdentitySlot> {
        let (slot, _) = self.token_slot(self.token_of_serial(id_serial(actor_id))?)?;
        Some(slot)
    }

    /// Reserve the next serial and a vacant slot for a new incarnation.
    /// `None` once no serial or slot is left to issue.
    pub(crate) fn reserve(&self) -> Option<Reservation> {
        let serial = take_serial()?;
        self.occupancy.access(|occupancy| {
            let address = if let Some(address) = occupancy.vacant.pop_front() {
                address
            } else {
                let position = take_fresh_position()?;
                self.ensure_segment(position.class);
                layout::encode(position, 1)
            };
            occupancy.addresses.insert(serial, address);
            Some(Reservation { serial, address })
        })
    }

    /// Return an unpublished reservation; its slot moves to the next
    /// generation.
    pub(crate) fn release_reservation(&self, reservation: Reservation) {
        self.recycle(reservation.serial, reservation.address);
    }

    fn recycle(&self, serial: u64, address: u64) {
        let next = layout::successor(address).expect("a reserved address names a slot");
        self.occupancy.access(|occupancy| {
            occupancy.addresses.remove(&serial);
            occupancy.vacant.push_back(next);
        });
    }

    /// Publish the identity of a reserved slot and return its direct token.
    ///
    /// The identity starts with one reference, the live route, which
    /// retirement drops.
    pub(crate) fn register(
        &self,
        reservation: Reservation,
        actor_id: u64,
        completion: Option<Arc<NativeActorCompletion>>,
    ) -> HewLocalPidId {
        let token = HewLocalPidId::for_actor_address(reservation.address);
        let (slot, generation) = self.token_slot(token).expect("a reserved slot");
        debug_assert_eq!(id_serial(actor_id), reservation.serial);
        debug_assert_eq!(slot.refs.load(Ordering::Acquire), 0);
        slot.id.store(actor_id, Ordering::Release);
        slot.completion.store(
            completion.map_or(ptr::null_mut(), |c| Arc::into_raw(c).cast_mut()),
            Ordering::Relaxed,
        );
        slot.refs.store(refs_tag(generation) | 1, Ordering::Release);
        token
    }

    /// Publish a registered actor's allocation as live.
    ///
    /// # Safety
    ///
    /// `actor` is fully initialised and its token names an identity this
    /// registry has registered and not yet retired.
    unsafe fn track(&self, actor: *mut HewActor) -> bool {
        // SAFETY: caller guarantees `actor` is valid and initialised.
        let (id, token) = unsafe { ((*actor).id, (*actor).local_pid_id) };
        let Some((position, generation)) = token.actor_address().and_then(layout::decode) else {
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
        self.live.access(|live| {
            slot.live_index.store(live.len(), Ordering::Relaxed);
            live.push(index);
        });
        slot.lease.store(SLOT_LIVE, Ordering::Release);
        true
    }

    /// Drop an untracked slot from the live index.
    fn unindex_live(&self, position: Position, slot: &IdentitySlot) {
        let index = layout::index_of(position);
        self.live.access(|live| {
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

    /// Tracked (live) actors.
    fn live_count(&self) -> usize {
        self.live.access(|live| live.len())
    }

    /// The dense indices of every tracked slot.
    fn live_indices(&self) -> Vec<u64> {
        self.live.access(|live| live.clone())
    }

    /// End liveness for the incarnation `token` names if it is tracked as
    /// `actor_id` at `expected`, then drop the identity's live route.
    fn untrack(&self, token: HewLocalPidId, actor_id: u64, expected: *mut HewActor) -> bool {
        let Some(address) = token.actor_address() else {
            return false;
        };
        let Some((position, generation)) = layout::decode(address) else {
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
        let _ = self.retire_identity(slot, address, generation);
        true
    }

    /// Drop the live route. The identity stays observable while handle values
    /// name it and is reclaimed with the last of them. Returns whether no
    /// handle value named it, so retirement reclaimed it at once.
    fn retire_identity(&self, slot: &IdentitySlot, address: u64, generation: u64) -> bool {
        let tag = refs_tag(generation);
        let previous = slot
            .refs
            .fetch_update(Ordering::AcqRel, Ordering::Acquire, |word| {
                (refs_name(word, tag) && word & REFS_RETIRED == 0)
                    .then(|| (word - 1) | REFS_RETIRED)
            });
        let reclaimed = previous.is_ok_and(|word| word & REFS_COUNT == 1);
        if reclaimed {
            self.reclaim_identity(slot, address);
        }
        reclaimed
    }

    /// Recycle a retired identity whose last reference was just released.
    fn reclaim_identity(&self, slot: &IdentitySlot, address: u64) -> u64 {
        let actor_id = slot.id.load(Ordering::Relaxed);
        let completion = slot.completion.swap(ptr::null_mut(), Ordering::AcqRel);
        if !completion.is_null() {
            // SAFETY: the slot owned one strong reference from `register`.
            drop(unsafe { Arc::from_raw(completion) });
        }
        slot.id.store(0, Ordering::Release);
        slot.refs.store(0, Ordering::Release);
        self.recycle(id_serial(actor_id), address);
        crate::monitor::forget_actor_terminal(actor_id);
        actor_id
    }

    /// Add one handle-value reference to the identity `token` names.
    pub(crate) fn retain_token(&self, token: HewLocalPidId) -> bool {
        let Some((slot, generation)) = self.token_slot(token) else {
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
        let Some(address) = token.actor_address() else {
            return IdentityRelease::NotHeld;
        };
        let Some((slot, generation)) = self.slot(address) else {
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
                IdentityRelease::Reclaimed(self.reclaim_identity(slot, address))
            }
            Ok(_) => IdentityRelease::Released,
        }
    }

    /// The live incarnation behind a direct token, or `None` once it retired.
    pub(crate) fn resolve_token(&self, token: HewLocalPidId) -> Option<ActorIncarnation> {
        self.token_incarnation(token, false)
    }

    /// The incarnation behind a direct token while any handle value names it,
    /// including after retirement.
    pub(crate) fn observe_token(&self, token: HewLocalPidId) -> Option<ActorIncarnation> {
        self.token_incarnation(token, true)
    }

    fn token_incarnation(
        &self,
        token: HewLocalPidId,
        include_retired: bool,
    ) -> Option<ActorIncarnation> {
        let (slot, generation) = self.token_slot(token)?;
        // `register` writes the id before the references and reclamation
        // clears it before them, so an id read before this generation's
        // references still stand is this generation's.
        let actor_id = slot.id.load(Ordering::Acquire);
        let word = slot.refs.load(Ordering::Acquire);
        (refs_name(word, refs_tag(generation)) && (include_retired || word & REFS_RETIRED == 0))
            .then_some(ActorIncarnation { actor_id, token })
    }

    /// Lease the live allocation behind a direct token.
    #[inline]
    fn lease_token(&self, token: HewLocalPidId) -> Option<(*mut HewActor, SlotLeaseGuard<'_>)> {
        let (slot, generation) = self.token_slot(token)?;
        let (_, actor, guard) = slot.lease_any()?;
        // A leased slot keeps its occupant, so its generation is stable here.
        refs_name(slot.refs.load(Ordering::Acquire), refs_tag(generation)).then_some((actor, guard))
    }

    /// Lease the live allocation of one exact incarnation.
    #[inline]
    fn lease_incarnation(
        &self,
        target: ActorIncarnation,
    ) -> Option<(*mut HewActor, SlotLeaseGuard<'_>)> {
        let (slot, _) = self.token_slot(target.token)?;
        slot.lease_live(target.actor_id)
    }

    /// The incarnation `serial` names while it has an identity, live or
    /// retired.
    fn identity_of_serial(&self, serial: u64) -> Option<ActorIncarnation> {
        self.observe_token(self.token_of_serial(serial)?)
            .filter(|incarnation| id_serial(incarnation.actor_id) == serial)
    }

    /// The terminal completion and incarnation `token` names.
    ///
    /// The caller owns a reference to `token`, which keeps the identity, and
    /// therefore the retained completion, from being reclaimed during the call.
    pub(crate) fn token_completion(
        &self,
        token: HewLocalPidId,
    ) -> Option<(Arc<NativeActorCompletion>, ActorIncarnation)> {
        let incarnation = self.observe_token(token)?;
        let (slot, _) = self.token_slot(token)?;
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
        Some((completion, incarnation))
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

    /// Register an identity for a fixed test actor id, bypassing the serial
    /// counter. Only for a registry the test owns.
    #[cfg(test)]
    pub(crate) fn register_exact_for_test(&self, actor_id: u64) -> HewLocalPidId {
        seed_next_serial_for_test(id_serial(actor_id));
        let reservation = self.reserve().expect("test id is a serial");
        self.register(reservation, actor_id, None)
    }

    /// Retire an identity registered by [`Self::register_exact_for_test`].
    #[cfg(test)]
    pub(crate) fn retire_exact_for_test(&self, token: HewLocalPidId) {
        let (slot, generation) = self.token_slot(token).expect("registered test identity");
        let address = token.actor_address().expect("registered test identity");
        let _ = self.retire_identity(slot, address, generation);
    }

    /// `(identities, live actors)` held by this registry.
    #[cfg(test)]
    pub(crate) fn counts(&self) -> (usize, usize) {
        let mut identities = 0;
        let _ = self.visit_slots::<()>(|slot| {
            identities += usize::from(slot.refs.load(Ordering::Acquire) & REFS_COUNT != 0);
            None
        });
        (identities, self.live_count())
    }

    /// `(slots waiting for reuse, serials holding a slot)`.
    #[cfg(test)]
    fn occupancy(&self) -> (usize, usize) {
        self.occupancy
            .access(|occupancy| (occupancy.vacant.len(), occupancy.addresses.len()))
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

/// Reserve an identity in the current runtime.
pub(crate) fn reserve_identity() -> Option<Reservation> {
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
    let Some(reservation) = actors.reserve() else {
        return false;
    };
    // SAFETY: caller guarantees `actor` is valid and exclusively owned.
    unsafe {
        (*actor).id = crate::pid::next_actor_id(reservation.serial)
            .expect("reserved serial is representable");
        let completion = (*actor).native_completion().cloned();
        (*actor).local_pid_id = actors.register(reservation, (*actor).id, completion);
        actors.track(actor)
    }
}

/// Whether two tokens name the same identity slot (in any generation).
#[cfg(test)]
pub(crate) fn shares_identity_slot_for_test(left: HewLocalPidId, right: HewLocalPidId) -> bool {
    let position = |token: HewLocalPidId| {
        let (position, _) = layout::decode(token.actor_address()?)?;
        Some(position)
    };
    position(left).is_some() && position(left) == position(right)
}

#[cfg(test)]
pub(crate) fn actor_count_for_test() -> usize {
    current().map_or(0, LiveActors::live_count)
}

#[cfg(test)]
pub(crate) fn identity_counts_for_test() -> (usize, usize) {
    current().map_or((0, 0), LiveActors::counts)
}

/// Remove an actor from the live tracking map.
pub(crate) fn untrack_actor(actor: *mut HewActor) -> bool {
    // SAFETY: caller guarantees `actor` is valid and not yet freed.
    let (id, token) = unsafe { ((*actor).id, (*actor).local_pid_id) };
    current().is_some_and(|actors| actors.untrack(token, id, actor))
}

/// Remove and return the actor tracked under `actor_id` if it still matches `expected`.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn take_actor_by_id(actor_id: u64, expected: *mut HewActor) -> Option<*mut HewActor> {
    let actors = current()?;
    let token = actors.token_of_serial(id_serial(actor_id))?;
    actors
        .untrack(token, actor_id, expected)
        .then_some(expected)
}

/// The live incarnation behind a direct token in the current runtime.
pub(crate) fn resolve_token(token: HewLocalPidId) -> Option<ActorIncarnation> {
    current()?.resolve_token(token)
}

/// The incarnation behind a direct token while any handle value names it.
pub(crate) fn observe_token(token: HewLocalPidId) -> Option<ActorIncarnation> {
    current()?.observe_token(token)
}

/// Whether `target` still has an identity, live or retired, in the current
/// runtime.
pub(crate) fn has_identity(target: ActorIncarnation) -> bool {
    observe_token(target.token) == Some(target)
}

/// The incarnation `serial` names while it has an identity, live or retired,
/// in the current runtime, whichever route its id carries.
pub(crate) fn identity_of_serial(serial: u64) -> Option<ActorIncarnation> {
    current()?.identity_of_serial(serial)
}

/// Name `target`'s identity as a handle value does, so it and its terminal
/// result outlive the allocation; false once the identity is reclaimed.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn retain_identity(target: ActorIncarnation) -> bool {
    current().is_some_and(|actors| actors.retain_token(target.token))
}

/// Release a reference [`retain_identity`] took.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn release_identity(target: ActorIncarnation) {
    if let Some(actors) = current() {
        let _ = actors.release_token(target.token);
    }
}

/// The terminal completion of `target` while a handle value still names its
/// identity, live or retired. A transient reference keeps the identity from
/// being reclaimed while the completion is read.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn retained_completion(target: ActorIncarnation) -> Option<Arc<NativeActorCompletion>> {
    if !retain_identity(target) {
        return None;
    }
    let completion = token_completion(target.token)
        .filter(|(_, incarnation)| *incarnation == target)
        .map(|(completion, _)| completion);
    release_identity(target);
    completion
}

/// The terminal completion a direct token names in the current runtime.
pub(crate) fn token_completion(
    token: HewLocalPidId,
) -> Option<(Arc<NativeActorCompletion>, ActorIncarnation)> {
    current()?.token_completion(token)
}

/// Swap `slot` to null under `actor`'s slot writer lease, serializing against
/// [`has_drain_blocking_suspended_actor`].
pub(crate) fn swap_slot_under_registry_lock(
    actor: &HewActor,
    slot: &AtomicPtr<c_void>,
) -> *mut c_void {
    if let Some((identity, _)) = current().and_then(|actors| actors.token_slot(actor.local_pid_id))
    {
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
    current()?.id_slot(actor_id)?.lease_live(actor_id)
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

/// Publish retirement once the actor is untracked, for an owner that frees it
/// itself when no reference remains. True when none does; otherwise the last
/// reference's release frees it.
///
/// # Safety
///
/// `actor` is live, retiring and no longer tracked.
pub(crate) unsafe fn finish_retirement_in_place(actor: *mut HewActor) -> bool {
    // SAFETY: the caller keeps the retiring allocation live.
    let word = unsafe { &(*actor).send_pin_count };
    word.fetch_and(!LIFETIME_RUNTIME, Ordering::AcqRel) & LIFETIME_REFS == 0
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

/// Count one lifetime reference to a leased actor.
#[inline]
fn pin_leased((actor, guard): (*mut HewActor, SlotLeaseGuard<'_>)) -> ActorPin {
    // SAFETY: `guard` holds the slot's reader lease, so `untrack_actor`
    // cannot complete before the reference is counted.
    unsafe { retain_lifetime_ref(actor) };
    drop(guard);
    ActorPin(actor)
}

/// Pin the live actor `actor_id` names.
#[inline]
pub(crate) fn pin_actor_by_id(actor_id: u64) -> Option<ActorPin> {
    lease_live(actor_id).map(pin_leased)
}

/// Pin the live actor a direct token names.
#[inline]
pub(crate) fn pin_actor(token: HewLocalPidId) -> Option<ActorPin> {
    current()?.lease_token(token).map(pin_leased)
}

/// Pin one exact incarnation.
#[inline]
pub(crate) fn pin_incarnation(target: ActorIncarnation) -> Option<ActorPin> {
    current()?.lease_incarnation(target).map(pin_leased)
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

/// One exact actor incarnation: its packed id, which is never issued twice,
/// and the token that locates it. It keeps nothing alive.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct ActorIncarnation {
    actor_id: u64,
    token: HewLocalPidId,
}

impl ActorIncarnation {
    /// No wake target.
    pub(crate) const NONE: Self = Self::from_parts(0, HewLocalPidId::INVALID);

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
        unsafe { Self::from_parts((*actor).id, (*actor).local_pid_id) }
    }

    /// Rebuild an incarnation from the parts a record stores.
    #[inline]
    pub(crate) const fn from_parts(actor_id: u64, token: HewLocalPidId) -> Self {
        Self { actor_id, token }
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

    /// The direct token that locates the incarnation.
    #[inline]
    pub(crate) const fn token(self) -> HewLocalPidId {
        self.token
    }
}

/// Pin the exact incarnation named by `target` and run `f` while it is held.
#[inline]
pub(crate) fn with_live_incarnation<R>(
    target: ActorIncarnation,
    f: impl FnOnce(&ActorPin) -> R,
) -> Option<R> {
    pin_incarnation(target).map(|pin| f(&pin))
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

/// Copy the tracked incarnations. Pin each before accessing its allocation; an
/// actor may retire after this snapshot.
pub(crate) fn snapshot_live_incarnations() -> Vec<ActorIncarnation> {
    let mut incarnations = Vec::new();
    let _ = visit_live::<()>(|_, actor| {
        // SAFETY: the visit's lease retains this tracked allocation.
        incarnations.push(unsafe { ActorIncarnation::of(actor) });
        None
    });
    incarnations
}

/// Which actors a stop selects.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum StopSelection {
    /// Those with no supervisor, which the stop sequence stops first
    /// (HEW-SPEC-2026 §5.9.4). A supervisor's own actor and its children stop
    /// with the supervisor.
    Unsupervised,
    /// Every one, for a runtime torn down without the program's end.
    #[cfg(not(target_arch = "wasm32"))]
    All,
    /// The `#[background]` ones, supervised or not, which are terminated
    /// before anything stops (HEW-SPEC-2026 §5.9.1). The other selections
    /// leave them out.
    Background,
}

/// The actors `selection` names whose end has not finished, latest spawn
/// first.
pub(crate) fn unfinished_in_reverse_spawn_order(selection: StopSelection) -> Vec<ActorIncarnation> {
    let mut selected = Vec::new();
    let _ = visit_live::<()>(|_, actor| {
        // SAFETY: the visit's lease retains this tracked allocation.
        let live = unsafe { &*actor };
        let unfinished = live
            .native_completion()
            .is_some_and(|completion| !completion.is_finished());
        let chosen = match selection {
            StopSelection::Unsupervised => !live.is_background() && live.supervisor.is_null(),
            #[cfg(not(target_arch = "wasm32"))]
            StopSelection::All => !live.is_background(),
            StopSelection::Background => live.is_background(),
        };
        if unfinished && chosen {
            // SAFETY: as above.
            selected.push(unsafe { ActorIncarnation::of(actor) });
        }
        None
    });
    selected.sort_by_key(|live| std::cmp::Reverse(crate::pid::hew_pid_serial(live.actor_id)));
    selected
}

/// Wake every call parked on a full mailbox, so each polls its admission again.
pub(crate) fn wake_capacity_waits() {
    for live in snapshot_live_incarnations() {
        let Some(pin) = pin_incarnation(live) else {
            continue;
        };
        // SAFETY: the pin retains the actor and its mailbox.
        if let Some(mailbox) = unsafe {
            pin.actor()
                .mailbox
                .cast::<crate::mailbox::HewMailbox>()
                .as_ref()
        } {
            mailbox.native_capacity.notify();
        }
    }
}

/// Assert that actor cleanup ended every live actor route in the current
/// runtime. Spawn registers and tracks an identity under one publication
/// lease, so an untracked registry holds no unretired route.
pub(crate) fn assert_current_actor_routes_retired() {
    let live = current().map_or(0, LiveActors::live_count);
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
        crate::program_end::suspended_turn_holds_work(a)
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

    /// Take every tracked actor out of the live registry, retiring each live
    /// route.
    pub(crate) fn drain_all_for_cleanup() -> HashMap<u64, ActorPtr> {
        let Some(actors) = current() else {
            return HashMap::new();
        };
        let mut live = Vec::new();
        let _ = visit_live::<()>(|id, actor| {
            // SAFETY: the visit's lease retains this tracked allocation.
            live.push((id, unsafe { (*actor).local_pid_id }, actor));
            None
        });
        live.into_iter()
            .filter(|&(id, token, actor)| actors.untrack(token, id, actor))
            .map(|(id, _, actor)| (id, ActorPtr(actor)))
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
    push_deferred_teardown_thread, snapshot_live_actor_ptrs,
};

#[cfg(target_arch = "wasm32")]
mod wasm_guest {
    use super::{visit_live, HewActor, Ordering};

    fn is_guest_actor_active(ptr: *mut HewActor) -> bool {
        use crate::internal::types::HewActorState;
        // SAFETY: caller holds the slot lease.
        let actor = unsafe { &*ptr };
        let state = actor.actor_state.load(Ordering::Acquire);
        if state == HewActorState::Suspended as i32 && crate::program_end::observer_only_turn(actor)
        {
            return false;
        }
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
}

#[cfg(target_arch = "wasm32")]
pub(crate) use wasm_guest::has_active_guest_actor;

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;

    /// Register a fresh identity in a standalone registry, as spawn does.
    fn register(actors: &LiveActors) -> (u64, HewLocalPidId) {
        let reservation = actors.reserve().expect("identity slot");
        let id = crate::pid::hew_pid_make(0, reservation.serial);
        (id, actors.register(reservation, id, None))
    }

    fn retire(actors: &LiveActors, token: HewLocalPidId) -> bool {
        let (slot, generation) = actors.token_slot(token).expect("registered identity");
        let address = token.actor_address().expect("registered identity");
        actors.retire_identity(slot, address, generation)
    }

    fn observed_id(actors: &LiveActors, token: HewLocalPidId) -> Option<u64> {
        actors.observe_token(token).map(ActorIncarnation::actor_id)
    }

    fn position(token: HewLocalPidId) -> Position {
        let address = token.actor_address().expect("a direct token");
        layout::decode(address).expect("a slot address").0
    }

    #[test]
    fn addresses_round_trip_every_class_boundary() {
        for index in [0, 1, 2, 3, 6, 7, 1023, 1024, (1 << 20) - 2, (1 << 20) - 1] {
            let position = layout::position_of_index(index).expect("representable index");
            assert_eq!(layout::index_of(position), index);
            let first = layout::encode(position, 1);
            assert_eq!(layout::decode(first), Some((position, 1)));
            let second = layout::successor(first).expect("a slot address");
            assert_eq!(layout::decode(second), Some((position, 2)));
            let token = HewLocalPidId::for_actor_address(second);
            assert_eq!(token.actor_address(), Some(second));
        }
        assert_eq!(layout::decode(0), None, "zero addresses no slot");
        assert_eq!(layout::decode(u64::MAX), None);
        assert_eq!(layout::position_of_index((1 << CLASS_COUNT) - 1), None);
    }

    /// A handle value keeps its slot from being reused, so a slot outlives its
    /// generations: they wrap, and no number of spawns uses a slot up.
    #[test]
    fn a_slot_is_reused_past_its_last_generation() {
        for index in [0, (1 << CLASS_COUNT) - 2] {
            let position = layout::position_of_index(index).expect("representable index");
            let generations = layout::max_generation(position.class);
            let last = layout::encode(position, generations);
            assert_eq!(layout::decode(last), Some((position, generations)));
            assert_eq!(
                layout::successor(last),
                Some(layout::encode(position, 1)),
                "the last generation is followed by the first"
            );
        }

        let actors = LiveActors::new();
        let slot = layout::position_of_index(0).unwrap();
        let last = layout::encode(slot, layout::max_generation(slot.class));
        actors.ensure_segment(slot.class);
        actors
            .occupancy
            .access(|occupancy| occupancy.vacant.push_back(last));
        let (id, token) = register(&actors);
        assert_eq!(token.actor_address(), Some(last));
        assert_eq!(observed_id(&actors, token), Some(id));
        assert!(retire(&actors, token));

        let (next_id, next) = register(&actors);
        assert_eq!(next.actor_address(), Some(layout::encode(slot, 1)));
        assert_ne!(next_id, id);
        assert_eq!(observed_id(&actors, token), None);
        assert!(actors.identity_of_serial(id).is_none());
        assert_eq!(observed_id(&actors, next), Some(next_id));
    }

    /// The serial is the spawn order, whichever slot a spawn occupies: one
    /// that reuses a slot is numbered before a later one that takes a new slot.
    #[test]
    fn serials_follow_spawn_order_through_slot_reuse() {
        let actors = LiveActors::new();
        let (first_id, first) = register(&actors);
        assert!(retire(&actors, first));
        let (second_id, second) = register(&actors);
        let (third_id, third) = register(&actors);
        assert_eq!(position(second), position(first), "the slot is reused");
        assert_ne!(position(third), position(first));
        assert!(first_id < second_id && second_id < third_id);
        for (id, token) in [(second_id, second), (third_id, third)] {
            let incarnation = actors
                .identity_of_serial(id)
                .expect("a registered identity");
            assert_eq!(incarnation, ActorIncarnation::from_parts(id, token));
            assert_eq!(actors.resolve_token(token), Some(incarnation));
        }
        assert!(actors.identity_of_serial(first_id).is_none());
    }

    #[test]
    fn churn_recycles_one_slot_and_keeps_storage_bounded() {
        let actors = LiveActors::new();
        let mut ids = std::collections::HashSet::new();
        let mut slots = std::collections::HashSet::new();
        for _ in 0..10_000 {
            let (id, token) = register(&actors);
            assert!(ids.insert(id), "no id is issued twice");
            slots.insert(position(token));
            assert_eq!(
                actors.resolve_token(token),
                Some(ActorIncarnation::from_parts(id, token))
            );
            assert!(retire(&actors, token));
            assert_eq!(actors.observe_token(token), None);
        }
        assert_eq!(slots.len(), 1, "sequential churn reuses one identity slot");
        assert_eq!(actors.counts(), (0, 0));
        assert_eq!(actors.occupancy(), (1, 0));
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
            position(second.local_pid_id),
            position(stale_token),
            "the second incarnation reuses the first one's slot"
        );
        assert_ne!(second.id, stale_id);
        assert_ne!(second.local_pid_id, stale_token);

        // Every by-id and by-token authority refuses the dead incarnation,
        // and one located at the live token is refused by its id.
        assert!(pin_actor_by_id(stale_id).is_none());
        assert!(pin_actor(stale_token).is_none());
        for token in [stale_token, second.local_pid_id] {
            let dead = ActorIncarnation::from_parts(stale_id, token);
            assert!(pin_incarnation(dead).is_none());
        }
        assert_eq!(get_actor_ptr_by_id(stale_id), None);
        assert!(!is_actor_live_with_id(stale_id, second_raw));
        assert_eq!(take_actor_by_id(stale_id, second_raw), None);
        assert_eq!(resolve_token(stale_token), None);
        assert_eq!(observe_token(stale_token), None);
        assert!(identity_of_serial(id_serial(stale_id)).is_none());
        let live = current().unwrap();
        assert!(!live.retain_token(stale_token));
        assert_eq!(live.release_token(stale_token), IdentityRelease::NotHeld);

        // The live occupant is untouched by the stale operations.
        assert_eq!(get_actor_ptr_by_id(second.id), Some(second_raw));
        // SAFETY: the tracked stub stays live for this read.
        let live_incarnation = unsafe { ActorIncarnation::of(second_raw) };
        assert_eq!(resolve_token(second.local_pid_id), Some(live_incarnation));
        assert_eq!(
            pin_actor(second.local_pid_id).map(|pin| pin.as_ptr()),
            Some(second_raw)
        );
        assert_eq!(
            pin_incarnation(live_incarnation).map(|pin| pin.as_ptr()),
            Some(second_raw)
        );
        assert!(untrack_actor(second_raw));
        assert_eq!(live.counts(), (0, 0));
    }

    #[test]
    fn a_retired_identity_lives_until_its_last_handle_is_released() {
        let actors = LiveActors::new();
        let (id, token) = register(&actors);
        assert!(actors.retain_token(token));
        assert!(actors.retain_token(token));
        assert!(!retire(&actors, token));
        // Retirement is exact: a second retire changes nothing.
        assert!(!retire(&actors, token));

        assert_eq!(actors.resolve_token(token), None);
        assert_eq!(observed_id(&actors, token), Some(id));
        assert!(actors.identity_of_serial(id).is_some());
        assert_eq!(actors.counts(), (1, 0));
        assert_eq!(actors.release_token(token), IdentityRelease::Released);
        assert_eq!(observed_id(&actors, token), Some(id));
        assert_eq!(actors.release_token(token), IdentityRelease::Reclaimed(id));
        assert_eq!(actors.observe_token(token), None);
        assert!(actors.identity_of_serial(id).is_none());
        assert_eq!(actors.release_token(token), IdentityRelease::NotHeld);
        assert_eq!(actors.counts(), (0, 0));

        // Held handles keep exactly their own slot; churn around them recycles.
        let (held_id, held) = register(&actors);
        assert!(actors.retain_token(held));
        assert!(!retire(&actors, held));
        for _ in 0..2_000 {
            let (_, other) = register(&actors);
            assert_ne!(other, held);
            assert!(retire(&actors, other));
        }
        assert_eq!(actors.counts(), (1, 0));
        assert_eq!(observed_id(&actors, held), Some(held_id));
        assert_eq!(
            actors.release_token(held),
            IdentityRelease::Reclaimed(held_id)
        );
    }

    #[test]
    fn sequential_runtime_registries_never_reuse_process_identity() {
        let first = LiveActors::new();
        let (old_id, old) = register(&first);
        assert!(retire(&first, old));
        drop(first);

        let second = LiveActors::new();
        let (new_id, new) = register(&second);
        assert_ne!(new, old);
        assert_ne!(new_id, old_id);
        assert_eq!(second.resolve_token(old), None);
        assert_eq!(observed_id(&second, new), Some(new_id));
        assert!(second.identity_of_serial(old_id).is_none());

        // A token from a concurrent registry never resolves in another one.
        let third = LiveActors::new();
        let (_, foreign) = register(&third);
        assert_eq!(second.resolve_token(foreign), None);
    }

    #[test]
    fn unpublished_reservations_return_with_a_new_generation() {
        let actors = LiveActors::new();
        let unpublished = actors.reserve().unwrap();
        actors.release_reservation(unpublished);
        let next = actors.reserve().unwrap();
        assert!(next.serial > unpublished.serial);
        assert_eq!(
            Some(next.address),
            layout::successor(unpublished.address),
            "the slot is reused under its next generation"
        );
        assert_eq!(actors.occupancy(), (0, 1));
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
        let retire_reclaimed = retire(&actors, token);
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
        // Untracking from the front moves later entries in the index.
        // Each untracked stub is then suspended, so a scan that still reached
        // one would report a drain-blocking actor.
        for &raw in stubs.iter().step_by(2) {
            assert!(untrack_actor(raw));
            // SAFETY: the stub stays live and owned by this test.
            unsafe { &*raw }
                .actor_state
                .store(HewActorState::Suspended as i32, Ordering::Relaxed);
        }
        let mut live: Vec<u64> = snapshot_live_incarnations()
            .into_iter()
            .map(ActorIncarnation::actor_id)
            .collect();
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
                        // SAFETY: as above.
                        let _ = swap_slot_under_registry_lock(unsafe { &*raw }, slot);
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
            let _ = snapshot_live_incarnations();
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
        assert!(snapshot_live_incarnations().is_empty());
        assert_eq!(identity_counts_for_test(), (0, 0));
        for raw in owned.iter() {
            // SAFETY: every stub is untracked and owned by this test.
            drop(unsafe { Box::from_raw(*raw as *mut HewActor) });
        }
    }
}
