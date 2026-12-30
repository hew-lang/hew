//! Two-level hierarchical timer wheel for the Hew runtime.
//!
//! * **Level 0:** 256 slots × 1 ms = 256 ms range
//! * **Level 1:** 64 slots × 256 ms ≈ 16.4 s range
//! * **Overflow:** unordered bucket for timers > 16.4 s
//!
//! Entries retain nanosecond fractions; buckets index time without rounding
//! deadlines. A tick only collects entries whose exact deadline has elapsed.
//!
//! Every bucket accepts a head insertion. A fixed-width address index
//! validates handles before cancellation or unlinking, including after reuse.
//!
//! The wheel struct is `Box`-allocated (opaque to callers).  Internal locking
//! uses [`std::sync::Mutex`].

use crate::runtime_sync::Mutex;
use crate::timer_deadline::Deadline;
use std::ffi::{c_int, c_void};
use std::ptr;
use std::sync::OnceLock;

#[cfg(kani)]
#[path = "../../proofs/runtime_protocols/src/wheel_registration.rs"]
mod formal_registration;

fn now_ms_for_wheel() -> u64 {
    crate::platform::clock::now_ms()
}

pub(crate) fn now_for_wheel() -> Deadline {
    // SAFETY: monotonic clock sampling has no preconditions.
    Deadline::from_nanos(
        unsafe { crate::clock::hew_instant_now() }
            .max(0)
            .cast_unsigned(),
    )
}

/// Timer callback signature matching the C `hew_timer_cb` typedef.
pub type HewTimerCb = unsafe extern "C" fn(*mut c_void);

// ---------------------------------------------------------------------------
// Insert and removal hooks
//
// The reactor ticks the process wheel and sleeps until its next deadline.
// `timer_periodic` registers a hook here that wakes the reactor when an insert
// lands before that deadline, and one that reports a removal, which can end
// the program's last wake source. The hooks live in `timer_wheel` because the
// wheel is the insert and removal site and `timer_periodic` depends on
// `timer_wheel`.
// ---------------------------------------------------------------------------

type InsertHook = fn(*mut HewTimerWheel, u64);
type RemoveHook = fn(*mut HewTimerWheel);

static INSERT_HOOK: OnceLock<InsertHook> = OnceLock::new();
static REMOVE_HOOK: OnceLock<RemoveHook> = OnceLock::new();

/// Register the process wheel's insert hook. Only the first registration
/// takes effect.
//
// KEEP(wasm32): wasm32 ticks its wheel from the host driver and never
// registers, so `notify_inserted` is a no-op there.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn register_insert_hook(hook: InsertHook) {
    let _ = INSERT_HOOK.set(hook);
}

/// Report an insert at `deadline_ns`. Called with the wheel lock released.
#[inline]
fn notify_inserted(tw: *mut HewTimerWheel, deadline_ns: u64) {
    if let Some(hook) = INSERT_HOOK.get() {
        hook(tw, deadline_ns);
    }
}

/// Register the process wheel's removal hook. Only the first registration
/// takes effect.
//
// KEEP(wasm32): nothing on wasm32 waits for the program's idle edges, so it
// never registers and `notify_removed` is a no-op there.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn register_remove_hook(hook: RemoveHook) {
    let _ = REMOVE_HOOK.set(hook);
}

/// Report a pending entry's removal. Called with the wheel lock released.
#[inline]
fn notify_removed(tw: *mut HewTimerWheel) {
    if let Some(hook) = REMOVE_HOOK.get() {
        hook(tw);
    }
}

// ---------------------------------------------------------------------------
// Constants
// ---------------------------------------------------------------------------

const L0_BITS: u32 = 8;
const L1_BITS: u32 = 6;
const L0_SIZE: usize = 1 << L0_BITS; // 256
const L1_SIZE: usize = 1 << L1_BITS; // 64
const L0_WORDS: usize = L0_SIZE / 64; // 4
const L0_MS: u64 = 1;
const L1_MS: u64 = (L0_SIZE as u64) * L0_MS; // 256
const MAX_MS: u64 = (L1_SIZE as u64) * L1_MS; // 16384

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

#[path = "timer_entry.rs"]
mod entry;
pub use entry::HewTimerEntry;
pub(crate) use entry::Index;
use entry::{
    collect_expired_entries_at, fire_expired_entries, free_entry_list, order_expired_entries,
    remove_entry_from_list, Bucket, ExpiredEntry, Live,
};

/// Internal state protected by a [`Mutex`].
#[derive(Debug)]
struct WheelInner {
    live: Live,
    l0: [*mut HewTimerEntry; L0_SIZE],
    l1: [*mut HewTimerEntry; L1_SIZE],
    l0_nonempty: [u64; L0_WORDS],
    l1_nonempty: u64,
    overflow: *mut HewTimerEntry,
    current_ms: u64,
    current_fraction_ns: u32,
    next_generation: u64,
}

// SAFETY: All raw pointers are owned exclusively by the wheel and only
// accessed under the Mutex.
unsafe impl Send for WheelInner {}

/// Opaque, heap-allocated timer wheel exposed to C via raw pointer.
#[derive(Debug)]
pub struct HewTimerWheel {
    inner: Mutex<WheelInner>,
}

/// Identity-bearing timer handle used for cancellation.
#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct HewTimerHandle {
    pub entry: *mut HewTimerEntry,
    pub generation: u64,
}

impl HewTimerHandle {
    pub(crate) const fn null() -> Self {
        Self {
            entry: ptr::null_mut(),
            generation: 0,
        }
    }
}

// ---------------------------------------------------------------------------
// Internal helpers
// ---------------------------------------------------------------------------

/// Insert `entry` into the correct level (or overflow) based on its deadline.
///
/// Caller must hold the lock.
fn insert_entry(w: &mut WheelInner, entry: *mut HewTimerEntry) {
    // SAFETY: `entry` is a valid, owned node. Caller holds the lock.
    let deadline = unsafe { (*entry).deadline_ms };
    let delta = deadline.saturating_sub(w.current_ms);

    let bucket = if delta < (L0_SIZE as u64) * L0_MS {
        #[expect(clippy::cast_possible_truncation, reason = "masked to L0_SIZE")]
        let slot = (deadline / L0_MS) as usize & (L0_SIZE - 1);
        Bucket::Near(slot)
    } else if delta < MAX_MS {
        Bucket::Far((deadline / L1_MS) as usize & (L1_SIZE - 1))
    } else {
        Bucket::Overflow
    };
    entry::prepend(w.head(bucket), entry, bucket);
    w.set_bucket_nonempty(bucket);
}

impl WheelInner {
    fn head(&mut self, bucket: Bucket) -> &mut *mut HewTimerEntry {
        match bucket {
            Bucket::Near(i) => &mut self.l0[i],
            Bucket::Far(i) => &mut self.l1[i],
            Bucket::Overflow => &mut self.overflow,
        }
    }

    #[inline]
    fn set_bucket_nonempty(&mut self, bucket: Bucket) {
        match bucket {
            Bucket::Near(i) => self.l0_nonempty[i >> 6] |= 1u64 << (i & 63),
            Bucket::Far(i) => self.l1_nonempty |= 1u64 << i,
            Bucket::Overflow => {}
        }
    }

    #[inline]
    fn sync_bucket_bit(&mut self, bucket: Bucket) {
        match bucket {
            Bucket::Near(i) => {
                let mask = 1u64 << (i & 63);
                if self.l0[i].is_null() {
                    self.l0_nonempty[i >> 6] &= !mask;
                } else {
                    self.l0_nonempty[i >> 6] |= mask;
                }
            }
            Bucket::Far(i) => {
                let mask = 1u64 << i;
                if self.l1[i].is_null() {
                    self.l1_nonempty &= !mask;
                } else {
                    self.l1_nonempty |= mask;
                }
            }
            Bucket::Overflow => {}
        }
    }

    fn collect(&mut self, slot: usize, now: Deadline, expired: &mut Vec<ExpiredEntry>) {
        collect_expired_entries_at(&mut self.l0[slot], now, expired, &mut self.live);
        self.sync_bucket_bit(Bucket::Near(slot));
    }
}

/// Cascade entries from the current L1 slot into L0.
fn cascade_l1_to_l0(w: &mut WheelInner) {
    let l1_slot = (w.current_ms / L1_MS) as usize & (L1_SIZE - 1);
    let mut entry = w.l1[l1_slot];
    w.l1[l1_slot] = ptr::null_mut();
    w.l1_nonempty &= !(1u64 << l1_slot);

    while !entry.is_null() {
        // SAFETY: entry is a valid node formerly in the L1 slot.
        let next = unsafe { (*entry).next_entry() };
        // SAFETY: entry is a valid node being re-inserted; caller holds the lock.
        unsafe {
            (*entry).set_next(ptr::null_mut());
        }
        insert_entry(w, entry);
        entry = next;
    }
}

/// Cascade entries from overflow into L1 when we cross the max range boundary.
fn cascade_overflow(w: &mut WheelInner) {
    let mut entry = std::mem::replace(&mut w.overflow, ptr::null_mut());
    while !entry.is_null() {
        // SAFETY: the detached list belongs to this wheel under lock.
        let next = unsafe { (*entry).next_entry() };
        insert_entry(w, entry);
        entry = next;
    }
}

fn mark_entry_cancelled(w: &WheelInner, entry: *mut HewTimerEntry, generation: u64) {
    if let Some(cur) = entry::lookup(&w.live, entry, generation) {
        // SAFETY: only the wheel can unlink this live entry under the lock.
        unsafe { (*cur).cancelled = 1 };
    }
}

fn remove_entry(w: &mut WheelInner, entry: *mut HewTimerEntry, generation: u64) -> *mut c_void {
    let mut touched = None;
    let removed = remove_entry_from_list(
        |bucket| {
            touched = Some(bucket);
            match bucket {
                Bucket::Near(i) => &mut w.l0[i],
                Bucket::Far(i) => &mut w.l1[i],
                Bucket::Overflow => &mut w.overflow,
            }
        },
        &mut w.live,
        entry,
        generation,
    )
    .unwrap_or_default();
    if let Some(bucket) = touched {
        w.sync_bucket_bit(bucket);
    }
    removed
}

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Create a new timer wheel.
///
/// # Safety
///
/// No preconditions.  The caller must eventually call [`hew_timer_wheel_free`].
#[must_use]
pub unsafe extern "C" fn hew_timer_wheel_new() -> *mut HewTimerWheel {
    let now = now_ms_for_wheel();
    let tw = Box::new(HewTimerWheel {
        inner: Mutex::new(WheelInner {
            live: Live::default(),
            l0: [ptr::null_mut(); L0_SIZE],
            l1: [ptr::null_mut(); L1_SIZE],
            l0_nonempty: [0; L0_WORDS],
            l1_nonempty: 0,
            overflow: ptr::null_mut(),
            current_ms: now,
            current_fraction_ns: 0,
            next_generation: 1,
        }),
    });
    Box::into_raw(tw)
}

/// Destroy a timer wheel, freeing all pending entries.
///
/// # Safety
///
/// `tw` must be a valid pointer returned by [`hew_timer_wheel_new`] and must
/// not be used after this call.
pub unsafe extern "C" fn hew_timer_wheel_free(tw: *mut HewTimerWheel) {
    cabi_guard!(tw.is_null());
    // SAFETY: caller guarantees `tw` is valid and surrenders ownership.
    let wheel = unsafe { Box::from_raw(tw) };
    let mut w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    for slot in &mut w.l0 {
        free_entry_list(*slot);
        *slot = ptr::null_mut();
    }
    for slot in &mut w.l1 {
        free_entry_list(*slot);
        *slot = ptr::null_mut();
    }
    w.l0_nonempty = [0; L0_WORDS];
    w.l1_nonempty = 0;
    free_entry_list(w.overflow);
    w.overflow = ptr::null_mut();
    // Mutex + Box dropped automatically.
}

/// Schedule a timer to fire after `delay_ms` milliseconds.
///
/// Returns the raw timer entry pointer. Callers that need to cancel must use
/// [`hew_timer_wheel_schedule_handle`] instead so cancellation can validate the
/// entry generation.
///
/// # Safety
///
/// `tw` must be a valid pointer returned by [`hew_timer_wheel_new`].  `cb`
/// and `data` must remain valid until the timer fires or is cancelled.
pub unsafe extern "C" fn hew_timer_wheel_schedule(
    tw: *mut HewTimerWheel,
    delay_ms: u64,
    cb: HewTimerCb,
    data: *mut c_void,
) -> *mut HewTimerEntry {
    // SAFETY: upheld by this function's caller.
    unsafe { hew_timer_wheel_schedule_handle(tw, delay_ms, cb, data).entry }
}

#[derive(Clone, Copy)]
enum TimerSchedule {
    After(u64),
    #[cfg(any(test, hew_protocol_host))]
    At(u64),
    Precise(Deadline),
}

/// Advance across a long reactor stall without visiting every elapsed
/// millisecond. All entries are already linked under this lock, so one scan can
/// separate due callbacks from future entries and re-bucket the latter around
/// the new cursor.
fn advance_large_gap(w: &mut WheelInner, now: Deadline, expired: &mut Vec<ExpiredEntry>) {
    let mut entries = Vec::new();
    let mut take = |mut entry: *mut HewTimerEntry| {
        while !entry.is_null() {
            entries.push(entry);
            // SAFETY: every entry is owned by one wheel list under this lock.
            let next = unsafe { (*entry).next_entry() };
            // SAFETY: the entry is detached before it is classified.
            unsafe { (*entry).set_next(ptr::null_mut()) };
            entry = next;
        }
    };
    for slot in &mut w.l0 {
        take(std::mem::replace(slot, ptr::null_mut()));
    }
    for slot in &mut w.l1 {
        take(std::mem::replace(slot, ptr::null_mut()));
    }
    w.l0_nonempty = [0; L0_WORDS];
    w.l1_nonempty = 0;
    take(std::mem::replace(&mut w.overflow, ptr::null_mut()));
    w.current_ms = now.millis;
    for entry in entries {
        // SAFETY: detached entries remain live and exclusively owned here.
        if unsafe { (*entry).deadline() } <= now {
            w.live.remove(entry as usize);
            // SAFETY: fields are read while this function exclusively owns the
            // detached node; the callback runs after the wheel lock is released.
            unsafe {
                expired.push(ExpiredEntry {
                    cb: (*entry).cb,
                    data: (*entry).data,
                    cancelled: (*entry).cancelled,
                    raw: entry,
                });
            }
        } else {
            insert_entry(w, entry);
        }
    }
}

unsafe fn timer_wheel_schedule_handle_inner(
    tw: *mut HewTimerWheel,
    schedule: TimerSchedule,
    cb: HewTimerCb,
    data: *mut c_void,
) -> HewTimerHandle {
    cabi_guard!(tw.is_null(), HewTimerHandle::null());
    // SAFETY: caller guarantees `tw` is valid.
    let wheel = unsafe { &*tw };
    let mut w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);

    if w.next_generation == 0 {
        crate::set_last_error("timer entry generation space exhausted");
        return HewTimerHandle::null();
    }
    let deadline = match schedule {
        TimerSchedule::After(delay_ms) => {
            let coarse = now_ms_for_wheel();
            let sampled = now_for_wheel();
            let start = sampled.max(Deadline::from_millis(coarse)).max(Deadline {
                millis: w.current_ms,
                fraction_ns: w.current_fraction_ns,
            });
            let Some(millis) = start.millis.checked_add(delay_ms) else {
                crate::set_last_error("timer deadline exceeds wheel range");
                return HewTimerHandle::null();
            };
            Deadline {
                millis,
                fraction_ns: start.fraction_ns,
            }
        }
        // A deadline that elapsed before registration is already due. Keep it
        // in the current slot so the next tick can collect it immediately.
        #[cfg(any(test, hew_protocol_host))]
        TimerSchedule::At(deadline_ms) => Deadline::from_millis(deadline_ms.max(w.current_ms)),
        TimerSchedule::Precise(deadline) => deadline.max(Deadline {
            millis: w.current_ms,
            fraction_ns: w.current_fraction_ns,
        }),
    };
    // `hew_timer_wheel_next_deadline_ms` reserves u64::MAX as its empty-wheel
    // sentinel. Reject that deadline explicitly instead of accepting a timer
    // that the ticker would then treat as absent forever.
    if deadline.millis == u64::MAX {
        crate::set_last_error("timer deadline u64::MAX is reserved");
        return HewTimerHandle::null();
    }
    let generation = w.next_generation;
    w.next_generation = w.next_generation.wrapping_add(1);

    let entry = Box::into_raw(Box::new(HewTimerEntry::new(
        deadline,
        generation,
        Some(cb),
        data,
    )));

    w.live.insert(entry as usize, entry);
    insert_entry(&mut w, entry);
    let handle = HewTimerHandle { entry, generation };
    // Release the wheel lock before notifying, so the woken reactor can read
    // the next deadline without contending.
    drop(w);
    notify_inserted(tw, deadline.saturated_nanos().min(u64::MAX - 1));
    handle
}

/// Schedule a timer and return the identity-bearing handle needed to cancel it.
///
/// # Safety
///
/// `tw` must be a valid pointer returned by [`hew_timer_wheel_new`].  `cb`
/// and `data` must remain valid until the timer fires or is cancelled.
pub unsafe extern "C" fn hew_timer_wheel_schedule_handle(
    tw: *mut HewTimerWheel,
    delay_ms: u64,
    cb: HewTimerCb,
    data: *mut c_void,
) -> HewTimerHandle {
    // SAFETY: upheld by this function's caller.
    unsafe { timer_wheel_schedule_handle_inner(tw, TimerSchedule::After(delay_ms), cb, data) }
}

/// Schedule a timer at an absolute monotonic deadline.
///
/// A deadline already behind the wheel cursor is treated as immediately due
/// and fires on the next tick. Coroutine sleeps and cooperative WASM callers
/// use this form so a lagging wheel cursor cannot shorten their wait.
///
/// # Safety
///
/// `tw` must be a valid pointer returned by [`hew_timer_wheel_new`]. `cb` and
/// `data` must remain valid until the timer fires or is cancelled.
#[cfg(any(test, hew_protocol_host))]
pub(crate) unsafe fn timer_wheel_schedule_at_handle(
    tw: *mut HewTimerWheel,
    deadline_ms: u64,
    cb: HewTimerCb,
    data: *mut c_void,
) -> HewTimerHandle {
    // SAFETY: upheld by this function's caller.
    unsafe { timer_wheel_schedule_handle_inner(tw, TimerSchedule::At(deadline_ms), cb, data) }
}

/// Schedule an exact absolute deadline; wheel buckets do not quantize it.
/// # Safety
/// Same wheel and callback ownership contract as `timer_wheel_schedule_at_handle`.
pub(crate) unsafe fn timer_wheel_schedule_precise_handle(
    tw: *mut HewTimerWheel,
    deadline: Deadline,
    cb: HewTimerCb,
    data: *mut c_void,
) -> HewTimerHandle {
    // SAFETY: caller supplies the live wheel and callback ownership.
    unsafe { timer_wheel_schedule_handle_inner(tw, TimerSchedule::Precise(deadline), cb, data) }
}

/// Mark a timer entry as cancelled.
///
/// # Safety
///
/// `tw` must be valid.  `entry` must have been returned by
/// [`hew_timer_wheel_schedule_handle`] on the same wheel and `generation` must
/// be the generation returned in the same handle.  Concurrent deadline firing
/// may already have unlinked and freed `entry`; stale entries are ignored after
/// validating liveness and identity under the wheel lock.
pub unsafe extern "C" fn hew_timer_wheel_cancel(
    tw: *mut HewTimerWheel,
    entry: *mut HewTimerEntry,
    generation: u64,
) {
    cabi_guard!(tw.is_null() || entry.is_null() || generation == 0);
    // SAFETY: caller guarantees `tw` is valid.
    // SAFETY: caller guarantees the wheel remains live.
    let wheel = unsafe { &*tw };
    let w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    mark_entry_cancelled(&w, entry, generation);
}

/// Remove a timer entry from the wheel and return its `data` pointer so the
/// caller can reclaim ownership of the callback payload.
///
/// Returns null if no matching live entry is present (it already fired, was
/// collected for firing, or was never scheduled on this wheel). Unlike
/// [`hew_timer_wheel_cancel`], this unlinks and frees the entry node
/// immediately and hands the `data` pointer back to the caller — the wheel no
/// longer references it. Removal is atomic with deadline firing: an entry that
/// the tick has already collected (unlinked) will not be found here, so the
/// payload is reclaimed by exactly one party (this call or the firing
/// callback), never both.
///
/// # Safety
///
/// `tw` must be valid. `entry` must have been returned by
/// [`hew_timer_wheel_schedule_handle`] on the same wheel and `generation` must
/// be the generation returned in the same handle.
pub unsafe extern "C" fn hew_timer_wheel_remove(
    tw: *mut HewTimerWheel,
    entry: *mut HewTimerEntry,
    generation: u64,
) -> *mut c_void {
    cabi_guard!(
        tw.is_null() || entry.is_null() || generation == 0,
        ptr::null_mut()
    );
    // SAFETY: caller guarantees `tw` is valid.
    let wheel = unsafe { &*tw };
    let mut w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let removed = remove_entry(&mut w, entry, generation);
    drop(w);
    if !removed.is_null() {
        notify_removed(tw);
    }
    removed
}

/// Advance `tw` through `now` and synchronously run every callback due in that
/// interval. Returning from this function is the completion boundary for all
/// callbacks included in its fired count.
#[cfg(any(test, hew_protocol_host))]
pub(crate) unsafe fn timer_wheel_tick_to(tw: *mut HewTimerWheel, now: u64) -> c_int {
    // SAFETY: caller supplies the live wheel and callback ownership.
    unsafe { timer_wheel_tick_at(tw, Deadline::from_millis(now)) }
}

/// Advance using exact time, retaining not-yet-due entries in the current bucket.
/// # Safety
/// The wheel and callback data must remain live through this call.
pub(crate) unsafe fn timer_wheel_tick_at(tw: *mut HewTimerWheel, now: Deadline) -> c_int {
    cabi_guard!(tw.is_null(), 0);
    // SAFETY: caller guarantees `tw` is valid.
    let wheel = unsafe { &*tw };

    // Collect expired entries under the lock, then fire them after releasing
    // it.  This prevents deadlock when a callback schedules or cancels a
    // timer on the same wheel.
    let mut expired: Vec<ExpiredEntry> = Vec::new();

    {
        let mut w = wheel
            .inner
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);

        let now = now.max(Deadline {
            millis: w.current_ms,
            fraction_ns: w.current_fraction_ns,
        });
        if now.millis.saturating_sub(w.current_ms) > MAX_MS {
            advance_large_gap(&mut w, now, &mut expired);
        }

        // Absolute registrations can already be due when inserted. They are
        // placed in the current slot and must be observable without requiring
        // the cursor to wrap through that slot again.
        #[expect(
            clippy::cast_possible_truncation,
            reason = "masked to L0_SIZE which fits in usize"
        )]
        let current_slot = (w.current_ms / L0_MS) as usize & (L0_SIZE - 1);
        w.collect(current_slot, now, &mut expired);

        while w.current_ms < now.millis {
            w.current_ms += 1;

            #[expect(
                clippy::cast_possible_truncation,
                reason = "masked to L0_SIZE which fits in usize"
            )]
            let l0_slot = (w.current_ms / L0_MS) as usize & (L0_SIZE - 1);

            // Cascade before collecting the boundary slot. An L1 entry whose
            // deadline is exactly this boundary is redistributed into the
            // current L0 slot and must complete in this tick, not after the
            // slot wraps around again.
            if l0_slot == 0 {
                cascade_l1_to_l0(&mut w);

                let l1_slot = (w.current_ms / L1_MS) as usize & (L1_SIZE - 1);
                if l1_slot == 0 {
                    cascade_overflow(&mut w);
                }
            }

            w.collect(l0_slot, now, &mut expired);
        }

        w.current_fraction_ns = now.fraction_ns;
        // Lock is released here.
    }

    order_expired_entries(&mut expired);
    fire_expired_entries(expired)
}

/// Advance the wheel to the current time and fire all expired timers.
///
/// Returns the total number of timers fired.
///
/// # Safety
///
/// `tw` must be a valid pointer returned by [`hew_timer_wheel_new`].  All
/// callback/data pairs must still be valid.
pub unsafe extern "C" fn hew_timer_wheel_tick(tw: *mut HewTimerWheel) -> c_int {
    let now = now_for_wheel();
    // SAFETY: upheld by this function's caller.
    unsafe { timer_wheel_tick_at(tw, now) }
}

/// The earliest live deadline in one list, if any.
fn list_earliest(mut entry: *mut HewTimerEntry) -> Option<Deadline> {
    let mut earliest = None;
    while !entry.is_null() {
        // SAFETY: list entries are owned by the wheel; the caller holds its lock.
        unsafe {
            if (*entry).cancelled == 0 {
                earliest = Some(earliest.map_or((*entry).deadline(), |d: Deadline| {
                    d.min((*entry).deadline())
                }));
            }
            entry = (*entry).next_entry();
        }
    }
    earliest
}

/// Earliest live deadline in L0, visiting only occupied slots in circular
/// time order starting at `start`.
fn earliest_in_l0(w: &WheelInner, start: usize) -> Option<Deadline> {
    if (w.l0_nonempty[0] | w.l0_nonempty[1] | w.l0_nonempty[2] | w.l0_nonempty[3]) == 0 {
        return None;
    }
    let start_word = start >> 6;
    let start_bit = start & 63;
    let scan_word = |word_idx: usize, mut bits: u64| -> Option<Deadline> {
        let base = word_idx << 6;
        while bits != 0 {
            let bit = bits.trailing_zeros() as usize;
            if let Some(deadline) = list_earliest(w.l0[base + bit]) {
                return Some(deadline);
            }
            bits &= bits - 1;
        }
        None
    };
    if let Some(deadline) = scan_word(start_word, w.l0_nonempty[start_word] & (!0u64 << start_bit))
    {
        return Some(deadline);
    }
    for step in 1..L0_WORDS {
        let word_idx = (start_word + step) & (L0_WORDS - 1);
        if let Some(deadline) = scan_word(word_idx, w.l0_nonempty[word_idx]) {
            return Some(deadline);
        }
    }
    if start_bit != 0 {
        let low_mask = (1u64 << start_bit) - 1;
        if let Some(deadline) = scan_word(start_word, w.l0_nonempty[start_word] & low_mask) {
            return Some(deadline);
        }
    }
    None
}

/// Earliest live deadline in L1, visiting only occupied slots in circular
/// time order starting at `start`.
fn earliest_in_l1(w: &WheelInner, start: usize) -> Option<Deadline> {
    #[expect(
        clippy::cast_possible_truncation,
        reason = "start is masked to L1_SIZE (64), which fits in u32"
    )]
    let mut bits = w.l1_nonempty.rotate_right(start as u32);
    while bits != 0 {
        let offset = bits.trailing_zeros() as usize;
        if let Some(deadline) = list_earliest(w.l1[(start + offset) & (L1_SIZE - 1)]) {
            return Some(deadline);
        }
        bits &= bits - 1;
    }
    None
}

/// The earliest live deadline. Within one level the slots cover consecutive,
/// non-overlapping ranges, so visiting them in time order from the cursor
/// finds that level's earliest entry; entries left in a slot the cursor has
/// passed are overdue and found in the cursor's own slot first. The levels
/// overlap in time: an L1 bucket holds entries inside the L0 window until the
/// cursor cascades it, so the result is the earliest across all levels.
fn earliest_deadline(w: &WheelInner) -> Option<Deadline> {
    #[expect(
        clippy::cast_possible_truncation,
        reason = "masked to the level size, which fits in usize"
    )]
    let l0_start = (w.current_ms / L0_MS) as usize & (L0_SIZE - 1);
    let l0 = earliest_in_l0(w, l0_start);
    // The current L1 bucket was already cascaded. A newly inserted entry
    // there belongs to the next rotation, so visit that bucket last. Starting
    // there can hide a nearer deadline after a large-gap re-bucket.
    let l1_start = ((w.current_ms / L1_MS) as usize + 1) & (L1_SIZE - 1);
    let l1 = earliest_in_l1(w, l1_start);
    let overflow = list_earliest(w.overflow);
    [l0, l1, overflow].into_iter().flatten().min()
}

/// Return milliseconds until the next pending timer, or −1 if none exist,
/// measured from the wheel cursor.
///
/// # Safety
///
/// `tw` must be a valid pointer returned by [`hew_timer_wheel_new`].
pub unsafe extern "C" fn hew_timer_wheel_next_deadline_ms(tw: *mut HewTimerWheel) -> i64 {
    cabi_guard!(tw.is_null(), -1);
    // SAFETY: caller guarantees `tw` is valid.
    // SAFETY: caller guarantees the wheel remains live.
    let wheel = unsafe { &*tw };
    let w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let Some(earliest) = earliest_deadline(&w) else {
        return -1;
    };
    let now = w.current_ms;
    drop(w);
    i64::try_from(
        earliest
            .ceil_millis()
            .unwrap_or(u64::MAX)
            .saturating_sub(now),
    )
    .unwrap_or(i64::MAX)
}

#[cfg(test)]
#[allow(dead_code, reason = "used by wasm32-only shutdown tests")]
pub(crate) unsafe fn timer_wheel_earliest_abs_deadline_ms(tw: *mut HewTimerWheel) -> Option<u64> {
    if tw.is_null() {
        return None;
    }
    // SAFETY: caller guarantees `tw` is valid.
    // SAFETY: caller guarantees the wheel remains live.
    let wheel = unsafe { &*tw };
    let w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    let mut earliest: u64 = u64::MAX;
    let mut scan = |mut e: *mut HewTimerEntry| {
        while !e.is_null() {
            // SAFETY: entries are valid under lock.
            unsafe {
                if (*e).cancelled == 0 && (*e).deadline_ms < earliest {
                    earliest = (*e).deadline_ms;
                }
                e = (*e).next_entry();
            }
        }
    };
    for slot in &w.l0 {
        scan(*slot);
    }
    for slot in &w.l1 {
        scan(*slot);
    }
    scan(w.overflow);
    if earliest == u64::MAX {
        None
    } else {
        Some(earliest)
    }
}

/// Exact earliest pending deadline for native reactors and drivers.
/// # Safety
/// The wheel must be live for this call.
pub(crate) unsafe fn timer_wheel_next_deadline(tw: *mut HewTimerWheel) -> Option<Deadline> {
    if tw.is_null() {
        return None;
    }
    // SAFETY: caller guarantees the wheel remains live.
    let wheel = unsafe { &*tw };
    let w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    earliest_deadline(&w)
}

/// Test-only: move the wheel cursor forward by `delta_ms` without changing any
/// entries. This models a wheel cursor that was advanced independently of a
/// caller's separately sampled monotonic deadline.
///
/// # Safety
///
/// `tw` must be a valid pointer returned by [`hew_timer_wheel_new`]. The wheel
/// must not be accessed concurrently.
#[cfg(test)]
pub(crate) unsafe fn timer_wheel_advance_cursor_for_test(tw: *mut HewTimerWheel, delta_ms: u64) {
    // SAFETY: caller guarantees `tw` is valid and exclusively accessed.
    let wheel = unsafe { &*tw };
    let mut w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    w.current_ms = w.current_ms.saturating_add(delta_ms);
    w.current_fraction_ns = 0;
}

/// Read the exact cursor most recently serviced by the wheel.
/// # Safety
/// The wheel must be live.
pub(crate) unsafe fn timer_wheel_cursor(tw: *mut HewTimerWheel) -> Deadline {
    // SAFETY: caller guarantees the wheel remains live.
    let wheel = unsafe { &*tw };
    let w = wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    Deadline {
        millis: w.current_ms,
        fraction_ns: w.current_fraction_ns,
    }
}

/// Read the current wheel cursor without advancing it.
///
/// # Safety
///
/// `tw` must be a valid pointer returned by [`hew_timer_wheel_new`].
#[cfg(any(test, hew_protocol_host, target_arch = "wasm32"))]
pub(crate) unsafe fn timer_wheel_cursor_ms(tw: *mut HewTimerWheel) -> u64 {
    // SAFETY: caller guarantees `tw` is valid.
    let wheel = unsafe { &*tw };
    wheel
        .inner
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .current_ms
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
pub(crate) use entry::{BUCKET_VISITS, ENTRY_VISITS};

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicI32, Ordering};

    /// Each callback borrows a counter owned by its test.
    unsafe extern "C" fn test_cb(data: *mut c_void) {
        if !data.is_null() {
            // SAFETY: every scheduler in these tests passes a pointer to a
            // live `AtomicI32` that outlives the tick that fires the callback.
            let counter = unsafe { &*data.cast::<AtomicI32>() };
            counter.fetch_add(1, Ordering::SeqCst);
        }
    }

    #[test]
    fn timer_arm_cancel_and_remove_visit_constant_entries() {
        fn visits(n: usize, deadline: u64) -> ([usize; 3], [usize; 3]) {
            // SAFETY: this test owns the wheel and never fires a callback.
            unsafe {
                let wheel = make_timer_wheel(0);
                let target =
                    timer_wheel_schedule_at_handle(wheel, deadline, test_cb, ptr::null_mut());
                for _ in 1..n {
                    timer_wheel_schedule_at_handle(wheel, deadline, test_cb, ptr::null_mut());
                }
                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                timer_wheel_schedule_at_handle(wheel, deadline + 1, test_cb, ptr::null_mut());
                let arm = ENTRY_VISITS.replace(0);
                let arm_bucket = BUCKET_VISITS.replace(0);
                hew_timer_wheel_cancel(wheel, target.entry, target.generation);
                let cancel = ENTRY_VISITS.replace(0);
                let cancel_bucket = BUCKET_VISITS.replace(0);
                hew_timer_wheel_remove(wheel, target.entry, target.generation);
                let remove = ENTRY_VISITS.replace(0);
                let remove_bucket = BUCKET_VISITS.replace(0);
                hew_timer_wheel_free(wheel);
                (
                    [arm, cancel, remove],
                    [arm_bucket, cancel_bucket, remove_bucket],
                )
            }
        }
        for deadline in [5, 500, 50_000] {
            let (small_idx, small_bucket) = visits(256, deadline);
            let (large_idx, large_bucket) = visits(1024, deadline);
            assert_eq!(small_idx, large_idx);
            assert_eq!(small_bucket, large_bucket);
            assert_eq!(small_idx, [1, 1, 2]);
            assert_eq!(small_bucket, [1, 0, 2]);
        }
    }

    #[test]
    fn null_safety() {
        // SAFETY: testing null-pointer guards.
        unsafe {
            assert!(
                hew_timer_wheel_schedule(ptr::null_mut(), 100, test_cb, ptr::null_mut()).is_null()
            );
            assert!(hew_timer_wheel_schedule_handle(
                ptr::null_mut(),
                100,
                test_cb,
                ptr::null_mut()
            )
            .entry
            .is_null());
            hew_timer_wheel_cancel(ptr::null_mut(), ptr::null_mut(), 0);
            assert_eq!(hew_timer_wheel_tick(ptr::null_mut()), 0);
            assert_eq!(hew_timer_wheel_next_deadline_ms(ptr::null_mut()), -1);
            hew_timer_wheel_free(ptr::null_mut());
        }
    }

    // ── Helpers for deterministic (wall-clock-free) tests ─────────────

    fn make_wheel_at(current_ms: u64) -> WheelInner {
        WheelInner {
            live: Live::default(),
            l0: [ptr::null_mut(); L0_SIZE],
            l1: [ptr::null_mut(); L1_SIZE],
            l0_nonempty: [0; L0_WORDS],
            l1_nonempty: 0,
            overflow: ptr::null_mut(),
            current_ms,
            current_fraction_ns: 0,
            next_generation: 1,
        }
    }

    /// Construct a `HewTimerWheel` at a fixed time, bypassing `hew_now_ms`.
    fn make_timer_wheel(current_ms: u64) -> *mut HewTimerWheel {
        Box::into_raw(Box::new(HewTimerWheel {
            inner: Mutex::new(make_wheel_at(current_ms)),
        }))
    }

    #[test]
    fn one_tick_orders_submillisecond_deadlines_then_registration() {
        struct Probe<'a> {
            counter: &'a AtomicI32,
            index: AtomicI32,
        }
        unsafe extern "C" fn record(data: *mut c_void) {
            // SAFETY: these probes live through the synchronous tick below.
            let probe = unsafe { &*data.cast::<Probe<'_>>() };
            probe.index.store(
                probe.counter.fetch_add(1, Ordering::SeqCst),
                Ordering::SeqCst,
            );
        }

        // Exercise direct insertion, the upper wheel and a large clock jump.
        for millis in [20, 2_000, 120_000] {
            let counter = AtomicI32::new(0);
            let probes = [900, 200, 200].map(|fraction_ns| {
                (
                    Deadline {
                        millis,
                        fraction_ns,
                    },
                    Probe {
                        counter: &counter,
                        index: AtomicI32::new(-1),
                    },
                )
            });
            let wheel = make_timer_wheel(0);
            // SAFETY: this test owns the wheel. Each callback borrows its
            // probe, which stays in the array until the wheel is gone.
            unsafe {
                for (deadline, probe) in &probes {
                    timer_wheel_schedule_precise_handle(
                        wheel,
                        *deadline,
                        record,
                        std::ptr::from_ref(probe).cast_mut().cast(),
                    );
                }
                assert_eq!(timer_wheel_tick_to(wheel, millis + 1), 3);
                hew_timer_wheel_free(wheel);
            }
            assert_eq!(probes.map(|(_, probe)| probe.index.into_inner()), [2, 0, 1]);
        }
    }

    #[test]
    fn maximum_deadline_is_rejected_at_schedule_boundary() {
        let fire_count = AtomicI32::new(0);
        let data = (&raw const fire_count).cast::<c_void>().cast_mut();
        let tw = make_timer_wheel(1);
        crate::hew_clear_error();

        // SAFETY: `tw` is test-owned and `data` outlives every call below.
        unsafe {
            let relative = hew_timer_wheel_schedule_handle(tw, u64::MAX, test_cb, data);
            assert!(relative.entry.is_null());

            let absolute = timer_wheel_schedule_at_handle(tw, u64::MAX, test_cb, data);
            assert!(absolute.entry.is_null());
            assert_eq!(hew_timer_wheel_next_deadline_ms(tw), -1);
            assert_eq!(fire_count.load(Ordering::SeqCst), 0);

            let error = crate::hew_last_error();
            assert!(!error.is_null());
            assert_eq!(
                std::ffi::CStr::from_ptr(error).to_str().unwrap(),
                "timer deadline u64::MAX is reserved"
            );

            let wheel = &*tw;
            assert_eq!(
                wheel
                    .inner
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .next_generation,
                1
            );
            hew_timer_wheel_free(tw);
        }
    }

    #[test]
    fn next_deadline_finds_uncascaded_l1_entry_before_l0_entry() {
        // The 1 045 ms entry lands in L1 from cursor 0 and stays there until
        // the cursor crosses 1 024; the 1 050 ms entry lands in L0 from cursor
        // 1 000. The earlier L1 entry is the next deadline.
        // SAFETY: using make_timer_wheel for deterministic time.
        unsafe {
            let tw = make_timer_wheel(0);
            timer_wheel_schedule_at_handle(tw, 1_045, test_cb, ptr::null_mut());
            assert_eq!(timer_wheel_tick_to(tw, 1_000), 0);
            timer_wheel_schedule_at_handle(tw, 1_050, test_cb, ptr::null_mut());
            assert_eq!(hew_timer_wheel_next_deadline_ms(tw), 45);
            hew_timer_wheel_free(tw);
        }
    }

    #[test]
    fn free_cleans_all_levels() {
        let count = AtomicI32::new(0);
        let data = std::ptr::from_ref(&count).cast_mut().cast();
        // SAFETY: the wheel is freed while the callback counter is still live.
        unsafe {
            let tw = make_timer_wheel(0);
            for deadline in [10, 500, 20_000] {
                timer_wheel_schedule_at_handle(tw, deadline, test_cb, data);
            }
            hew_timer_wheel_free(tw);
        }
        assert_eq!(count.load(Ordering::SeqCst), 0);
    }

    #[test]
    fn probe_b_stale_cancel_does_not_cancel_reused_entry_address() {
        let fire_count = AtomicI32::new(0);
        let data = (&raw const fire_count).cast::<c_void>().cast_mut();
        // SAFETY: this test reuses one allocation slot with explicit lifetime
        // boundaries to model allocator reuse of E's address for E2.
        unsafe {
            let mut storage = Box::new(std::mem::MaybeUninit::<HewTimerEntry>::uninit());
            let entry = storage.as_mut_ptr().cast::<HewTimerEntry>();
            ptr::write(
                entry,
                HewTimerEntry::new(Deadline::from_millis(1), 41, Some(test_cb), data),
            );
            let stale_entry = entry;
            let stale_generation = (*entry).generation;
            ptr::drop_in_place(entry);

            ptr::write(
                entry,
                HewTimerEntry::new(Deadline::from_millis(10), 42, Some(test_cb), data),
            );
            let mut w = make_wheel_at(0);
            w.live.insert(entry as usize, entry);
            insert_entry(&mut w, entry);
            mark_entry_cancelled(&w, stale_entry, stale_generation);
            assert_eq!(
                (*entry).cancelled,
                0,
                "stale generation must not cancel a new live entry at the same address"
            );

            let mut expired = Vec::new();
            w.collect(10, Deadline::from_millis(10), &mut expired);
            assert_eq!(expired.len(), 1);
            let expired_entry = expired.pop().unwrap();
            assert_eq!(expired_entry.cancelled, 0);
            if let Some(cb) = expired_entry.cb {
                cb(expired_entry.data);
            }
            assert_eq!(fire_count.load(Ordering::SeqCst), 1);
            ptr::drop_in_place(entry);
        }
    }

    #[test]
    fn cancel_after_tick_free_is_ignored() {
        let fire_count = AtomicI32::new(0);
        let data = (&raw const fire_count).cast::<c_void>().cast_mut();
        // SAFETY: the stale cancel models a source-completion thread that
        // already captured the timer entry before the deadline thread fired it.
        unsafe {
            let tw = make_timer_wheel(0);
            let h = timer_wheel_schedule_at_handle(tw, 1, test_cb, data);

            assert_eq!(timer_wheel_tick_to(tw, 1), 1);
            assert_eq!(fire_count.load(Ordering::SeqCst), 1);

            hew_timer_wheel_cancel(tw, h.entry, h.generation);
            hew_timer_wheel_free(tw);
        }
    }

    #[test]
    fn next_deadline_after_large_gap_orders_l1_rotation_correctly() {
        // SAFETY: this fixture owns the wheel and uses inert callbacks.
        let (next, fired) = unsafe {
            let wheel = make_timer_wheel(0);
            timer_wheel_schedule_at_handle(wheel, 49_152, test_cb, ptr::null_mut());
            timer_wheel_schedule_at_handle(wheel, 33_259, test_cb, ptr::null_mut());
            let fired = timer_wheel_tick_to(wheel, 32_769);
            let next = hew_timer_wheel_next_deadline_ms(wheel);
            hew_timer_wheel_free(wheel);
            (next, fired)
        };
        assert_eq!(fired, 0);
        assert_eq!(next, 490);
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod failure_properties {
        use super::*;
        use crate::deterministic::{hew_simtime_advance_ms, hew_simtime_enable};
        use proptest::prelude::*;

        const MS: u64 = 1_000_000;

        #[derive(Debug, Clone, Copy)]
        enum Registration {
            Exact(i64),
            PastMs(u64),
            AfterMs(u64),
        }

        #[derive(Debug, Clone, Copy)]
        enum Tick {
            AfterNs(u64),
            Ffi,
            Earliest,
        }

        #[derive(Debug, Clone, Copy)]
        enum Op {
            Schedule(Registration),
            AdvanceMs(u64),
            Tick(Tick),
            Flag(usize),
            Remove(usize),
        }

        fn interval_ns() -> impl Strategy<Value = u64> {
            prop_oneof![
                Just(0),
                0..2 * MS,
                0..50_000 * MS,
                (255_999_900..=256_000_100u64),
                Just(256 * MS),
                (16_383_999_900..=16_384_000_100u64),
                Just(16_384 * MS),
            ]
        }

        fn operation() -> impl Strategy<Value = Op> {
            prop_oneof![
                3 => interval_ns().prop_map(|ns| Op::Schedule(Registration::Exact(ns.cast_signed()))),
                1 => (1..256u64).prop_map(|ms| Op::Schedule(Registration::PastMs(ms))),
                3 => interval_ns().prop_map(|ns| Op::Schedule(Registration::AfterMs(ns / MS))),
                2 => interval_ns().prop_map(|ns| Op::AdvanceMs(ns / MS)),
                2 => interval_ns().prop_map(|ns| Op::Tick(Tick::AfterNs(ns))),
                2 => Just(Op::Tick(Tick::Ffi)),
                2 => Just(Op::Tick(Tick::Earliest)),
                2 => any::<usize>().prop_map(Op::Flag),
                2 => any::<usize>().prop_map(Op::Remove),
            ]
        }

        struct TestWheel(*mut HewTimerWheel);
        impl Drop for TestWheel {
            fn drop(&mut self) {
                // SAFETY: the fixture owns this wheel and all callback data is still live.
                unsafe { hew_timer_wheel_free(self.0) };
            }
        }

        #[derive(PartialEq, Eq)]
        enum State {
            Armed,
            Flagged,
            Fired,
            Gone,
        }

        struct Timer {
            deadline: u64,
            handle: HewTimerHandle,
            state: State,
        }

        impl TestWheel {
            // The caller keeps the counter alive until the wheel is dropped.
            unsafe fn schedule(
                &self,
                when: Registration,
                cursor: u64,
                clock_ms: u64,
                counter: &AtomicI32,
            ) -> Timer {
                // SAFETY: the caller owns the live callback data, and self owns the wheel.
                unsafe {
                    let data = std::ptr::from_ref(counter).cast_mut().cast();
                    let (handle, deadline) = match when {
                        Registration::Exact(offset) => {
                            let ns = cursor.saturating_add_signed(offset);
                            (
                                timer_wheel_schedule_precise_handle(
                                    self.0,
                                    Deadline::from_nanos(ns),
                                    test_cb,
                                    data,
                                ),
                                ns.max(cursor),
                            )
                        }
                        Registration::AfterMs(delay) => (
                            hew_timer_wheel_schedule_handle(self.0, delay, test_cb, data),
                            cursor.max(clock_ms * MS) + delay * MS,
                        ),
                        Registration::PastMs(age) => {
                            let now_ms = cursor / MS;
                            (
                                timer_wheel_schedule_at_handle(
                                    self.0,
                                    now_ms.saturating_sub(age),
                                    test_cb,
                                    data,
                                ),
                                now_ms * MS,
                            )
                        }
                    };
                    assert!(!handle.entry.is_null());
                    Timer {
                        deadline,
                        handle,
                        state: State::Armed,
                    }
                }
            }
        }

        fn earliest(timers: &[Timer]) -> Option<u64> {
            timers
                .iter()
                .filter(|t| t.state == State::Armed)
                .map(|t| t.deadline)
                .min()
        }

        fn expire(timers: &mut [Timer], cursor: u64) -> i32 {
            let mut expected = 0;
            for timer in timers {
                if timer.deadline <= cursor {
                    match timer.state {
                        State::Armed => {
                            expected += 1;
                            timer.state = State::Fired;
                        }
                        State::Flagged => timer.state = State::Gone,
                        _ => {}
                    }
                }
            }
            expected
        }

        fn run_sequence(start_ms: u64, operations: &[Op]) {
            let counters: Vec<_> = operations.iter().map(|_| AtomicI32::new(0)).collect();
            let mut clock_ms = start_ms;
            let mut cursor = start_ms * MS;
            hew_simtime_enable(start_ms.cast_signed());
            // SAFETY: the simulated clock is process-isolated. Each handle belongs
            // to this wheel and each callback borrows a fixed slot in counters.
            unsafe {
                let wheel = TestWheel(hew_timer_wheel_new());
                assert!(!wheel.0.is_null());
                let mut timers = Vec::<Timer>::new();
                for &op in operations {
                    match op {
                        Op::Schedule(when) => {
                            timers.push(wheel.schedule(
                                when,
                                cursor,
                                clock_ms,
                                &counters[timers.len()],
                            ));
                        }
                        Op::AdvanceMs(delta) => {
                            clock_ms += delta;
                            hew_simtime_advance_ms(delta.cast_signed());
                        }
                        Op::Flag(index) | Op::Remove(index) if !timers.is_empty() => {
                            let i = index % timers.len();
                            let timer = &mut timers[i];
                            let HewTimerHandle { entry, generation } = timer.handle;
                            if matches!(op, Op::Flag(_)) {
                                // Repeating a flag leaves the payload reclaimable until its tick.
                                hew_timer_wheel_cancel(wheel.0, entry, generation);
                                hew_timer_wheel_cancel(wheel.0, entry, generation);
                                if timer.state == State::Armed {
                                    timer.state = State::Flagged;
                                }
                            } else {
                                let expected =
                                    if matches!(timer.state, State::Armed | State::Flagged) {
                                        timer.state = State::Gone;
                                        std::ptr::from_ref(&counters[i]).cast_mut().cast()
                                    } else {
                                        ptr::null_mut()
                                    };
                                assert_eq!(
                                    hew_timer_wheel_remove(wheel.0, entry, generation),
                                    expected
                                );
                                assert!(
                                    hew_timer_wheel_remove(wheel.0, entry, generation).is_null()
                                );
                            }
                        }
                        Op::Flag(_) | Op::Remove(_) => {}
                        Op::Tick(tick) => {
                            cursor = match tick {
                                Tick::Ffi => cursor.max(clock_ms * MS),
                                Tick::AfterNs(delta) => cursor + delta,
                                Tick::Earliest => earliest(&timers).unwrap_or(cursor).max(cursor),
                            };
                            let fired = match tick {
                                Tick::Ffi => hew_timer_wheel_tick(wheel.0),
                                _ => timer_wheel_tick_at(wheel.0, Deadline::from_nanos(cursor)),
                            };
                            let expected = expire(&mut timers, cursor);
                            assert_eq!(fired, expected, "tick at {cursor} ns");
                        }
                    }
                    let next = earliest(&timers);
                    assert_eq!(
                        timer_wheel_next_deadline(wheel.0).map(Deadline::saturated_nanos),
                        next
                    );
                    assert_eq!(
                        hew_timer_wheel_next_deadline_ms(wheel.0),
                        next.map_or(-1, |ns| (ns.div_ceil(MS) - cursor / MS).cast_signed())
                    );
                    for (timer, count) in timers.iter().zip(&counters) {
                        assert_eq!(
                            count.load(Ordering::SeqCst),
                            i32::from(timer.state == State::Fired),
                            "deadline={} cursor={cursor}",
                            timer.deadline
                        );
                    }
                }
                // The final tick must unlink expired entries even if they were flagged.
                for timer in timers {
                    assert!(hew_timer_wheel_remove(
                        wheel.0,
                        timer.handle.entry,
                        timer.handle.generation
                    )
                    .is_null());
                }
            }
        }

        #[test]
        fn earliest_skips_cancelled_slots_across_word_and_level_wrap() {
            // SAFETY: all handles belong to this isolated wheel.
            unsafe {
                let wheel = hew_timer_wheel_new();
                let mut count = AtomicI32::new(0);
                let data = std::ptr::from_ref(&count).cast_mut().cast();
                // Move cursor near the end of word 2 (slot 190) so L0 scans wrap
                // across words 2 -> 3 -> 0 -> 1 -> 2 and L1 wraps across 63 -> 0.
                let base_ms = timer_wheel_cursor_ms(wheel);
                let start_ms = ((base_ms / 16_384) + 1) * 16_384 + 63 * 256 + 190;
                timer_wheel_tick_to(wheel, start_ms);

                // Earlier L0 slot (word 3) cancelled in place, live L0 wraps into word 1.
                let c_l0 = timer_wheel_schedule_at_handle(wheel, start_ms + 20, test_cb, data);
                let live_l0 = timer_wheel_schedule_at_handle(wheel, start_ms + 180, test_cb, data);
                hew_timer_wheel_cancel(wheel, c_l0.entry, c_l0.generation);
                assert_eq!(
                    timer_wheel_next_deadline(wheel),
                    Some(Deadline::from_millis(start_ms + 180))
                );

                // Removing the live L0 entry falls through to a live L1 entry past a
                // cancelled earlier L1 slot wrapping across L1 slot 63 -> 0 -> 2.
                let c_l1 = timer_wheel_schedule_at_handle(wheel, start_ms + 400, test_cb, data);
                let live_l1 = timer_wheel_schedule_at_handle(wheel, start_ms + 900, test_cb, data);
                hew_timer_wheel_cancel(wheel, c_l1.entry, c_l1.generation);
                assert!(
                    !hew_timer_wheel_remove(wheel, live_l0.entry, live_l0.generation).is_null()
                );
                assert_eq!(
                    timer_wheel_next_deadline(wheel),
                    Some(Deadline::from_millis(start_ms + 900))
                );

                assert!(
                    !hew_timer_wheel_remove(wheel, live_l1.entry, live_l1.generation).is_null()
                );
                assert_eq!(timer_wheel_next_deadline(wheel), None);
                hew_timer_wheel_free(wheel);
                let _ = count.get_mut();
            }
        }

        #[test]
        fn exact_wheel_matches_absolute_deadline_oracle() {
            // Simulated time is shared by every thread in the runtime.
            crate::run_in_isolated_test_process(
                "timer_wheel::tests::failure_properties::exact_wheel_matches_absolute_deadline_oracle",
                "HEW_WHEEL_ORACLE_CHILD",
                || {
                    proptest!(ProptestConfig::with_cases(96), |(
                        start_ms in 0..=32_768u64,
                        burst in prop::collection::vec(any::<u8>(), 0..=64),
                        ops in prop::collection::vec(operation(), 1..64),
                    )| {
                        // Cross a generated L1 boundary one nanosecond at a time.
                        let boundary_ns = (256 + (256 - start_ms % 256) % 256) * MS;
                        let mut sequence = vec![
                            Op::Schedule(Registration::Exact(boundary_ns.cast_signed())),
                            Op::Tick(Tick::AfterNs(boundary_ns - 1)),
                            Op::Tick(Tick::AfterNs(1)),
                        ];
                        sequence.extend(burst.into_iter().map(|ms| Op::Schedule(Registration::AfterMs(u64::from(ms)))));
                        sequence.extend(ops);
                        // Drain even when the simulated clock has advanced ahead of the cursor.
                        sequence.extend([Op::Tick(Tick::Ffi), Op::Tick(Tick::AfterNs(50_000 * MS)), Op::Tick(Tick::Ffi)]);
                        run_sequence(start_ms, &sequence);
                    });
                },
            );
        }
    }
}
