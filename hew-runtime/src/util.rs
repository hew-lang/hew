//! Shared helpers for poison-recovery on `std::sync` primitives and the
//! thread-local block pools behind runtime object recycling.
//!
//! The Hew runtime recovers from poisoned locks rather than panicking,
//! because a panicked thread should not cascade-crash independent actors.

use std::alloc::Layout;
use std::cell::Cell;
use std::io::Write as _;
use std::ptr;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Condvar, Mutex, MutexGuard, PoisonError};
use std::thread::LocalKey;
use std::time::Duration;

use crate::runtime_sync::InlineMutex;

/// Aligns `T` to a cache line (128 bytes on aarch64/Apple Silicon where the L2
/// prefetcher pairs 64-byte lines, 64 bytes elsewhere) to prevent false sharing.
#[cfg_attr(target_arch = "aarch64", repr(align(128)))]
#[cfg_attr(not(target_arch = "aarch64"), repr(align(64)))]
#[derive(Debug, Default)]
pub(crate) struct CachePadded<T>(pub(crate) T);

impl<T> std::ops::Deref for CachePadded<T> {
    type Target = T;

    #[inline]
    fn deref(&self) -> &T {
        &self.0
    }
}

impl<T> std::ops::DerefMut for CachePadded<T> {
    #[inline]
    fn deref_mut(&mut self) -> &mut T {
        &mut self.0
    }
}

/// Cache-line-sharded monotonic counter for hot-path runtime metrics.
///
/// Eliminates cross-core cache-line bouncing on global counters (`MESSAGES_SENT`,
/// `MESSAGES_RECEIVED`, `TASKS_SPAWNED`, `STEALS_TOTAL`) by hashing each thread
/// onto its own cache-line-aligned shard on native targets, while collapsing to
/// a single `AtomicU64` on single-threaded `wasm32`.
#[cfg(not(target_arch = "wasm32"))]
const COUNTER_SHARDS: usize = 64;

#[cfg(not(target_arch = "wasm32"))]
static NEXT_COUNTER_SHARD: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

#[cfg(not(target_arch = "wasm32"))]
std::thread_local! {
    static THREAD_COUNTER_SHARD: usize =
        NEXT_COUNTER_SHARD.fetch_add(1, Ordering::Relaxed) & (COUNTER_SHARDS - 1);
}

/// The calling thread's place among `shards` copies of a shared table. Threads
/// take places in turn, so those of a pool spread evenly.
pub(crate) fn thread_shard(shards: usize) -> usize {
    static NEXT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    std::thread_local! {
        static OWN: usize = NEXT.fetch_add(1, Ordering::Relaxed);
    }
    OWN.try_with(|own| *own).unwrap_or(0) % shards
}

#[derive(Debug)]
pub(crate) struct ShardedCounter {
    #[cfg(not(target_arch = "wasm32"))]
    shards: [CachePadded<AtomicU64>; COUNTER_SHARDS],
    #[cfg(target_arch = "wasm32")]
    value: AtomicU64,
}

impl ShardedCounter {
    pub(crate) const fn new() -> Self {
        #[cfg(not(target_arch = "wasm32"))]
        {
            Self {
                shards: [const { CachePadded(AtomicU64::new(0)) }; COUNTER_SHARDS],
            }
        }
        #[cfg(target_arch = "wasm32")]
        {
            Self {
                value: AtomicU64::new(0),
            }
        }
    }

    #[inline]
    pub(crate) fn fetch_add(&self, val: u64, order: Ordering) {
        #[cfg(not(target_arch = "wasm32"))]
        {
            let idx = THREAD_COUNTER_SHARD.with(|&slot| slot);
            self.shards[idx].fetch_add(val, order);
        }
        #[cfg(target_arch = "wasm32")]
        {
            self.value.fetch_add(val, order);
        }
    }

    pub(crate) fn load(&self, order: Ordering) -> u64 {
        #[cfg(not(target_arch = "wasm32"))]
        {
            let mut sum = 0u64;
            for shard in &self.shards {
                sum = sum.wrapping_add(shard.load(order));
            }
            sum
        }
        #[cfg(target_arch = "wasm32")]
        {
            self.value.load(order)
        }
    }

    pub(crate) fn store(&self, val: u64, order: Ordering) {
        #[cfg(not(target_arch = "wasm32"))]
        {
            self.shards[0].store(val, order);
            for shard in &self.shards[1..] {
                shard.store(0, order);
            }
        }
        #[cfg(target_arch = "wasm32")]
        {
            self.value.store(val, order);
        }
    }
}

/// Cache-line-sharded signed gauge for hot-path up/down runtime counters.
///
/// Supports increments on one worker thread and decrements on another without
/// cross-core cache-line bouncing. `load()` sums all shards and clamps at 0.
#[derive(Debug)]
pub(crate) struct ShardedGauge {
    #[cfg(not(target_arch = "wasm32"))]
    shards: [CachePadded<std::sync::atomic::AtomicI64>; COUNTER_SHARDS],
    #[cfg(target_arch = "wasm32")]
    value: std::sync::atomic::AtomicI64,
}

impl ShardedGauge {
    pub(crate) const fn new() -> Self {
        #[cfg(not(target_arch = "wasm32"))]
        {
            Self {
                shards: [const { CachePadded(std::sync::atomic::AtomicI64::new(0)) };
                    COUNTER_SHARDS],
            }
        }
        #[cfg(target_arch = "wasm32")]
        {
            Self {
                value: std::sync::atomic::AtomicI64::new(0),
            }
        }
    }

    #[inline]
    #[expect(
        clippy::cast_possible_wrap,
        reason = "runtime gauge deltas fit comfortably in i64"
    )]
    pub(crate) fn fetch_add(&self, val: u64, order: Ordering) {
        #[cfg(not(target_arch = "wasm32"))]
        {
            let idx = THREAD_COUNTER_SHARD.with(|&slot| slot);
            self.shards[idx].fetch_add(val as i64, order);
        }
        #[cfg(target_arch = "wasm32")]
        {
            self.value.fetch_add(val as i64, order);
        }
    }

    #[inline]
    #[expect(
        clippy::cast_possible_wrap,
        reason = "runtime gauge deltas fit comfortably in i64"
    )]
    pub(crate) fn fetch_sub(&self, val: u64, order: Ordering) {
        #[cfg(not(target_arch = "wasm32"))]
        {
            let idx = THREAD_COUNTER_SHARD.with(|&slot| slot);
            self.shards[idx].fetch_sub(val as i64, order);
        }
        #[cfg(target_arch = "wasm32")]
        {
            self.value.fetch_sub(val as i64, order);
        }
    }

    #[expect(
        clippy::cast_sign_loss,
        reason = "clamped non-negative with .max(0) before casting to u64"
    )]
    pub(crate) fn load(&self, order: Ordering) -> u64 {
        #[cfg(not(target_arch = "wasm32"))]
        {
            let mut sum = 0i64;
            for shard in &self.shards {
                sum = sum.wrapping_add(shard.load(order));
            }
            sum.max(0) as u64
        }
        #[cfg(target_arch = "wasm32")]
        {
            self.value.load(order).max(0) as u64
        }
    }

    #[expect(
        clippy::cast_possible_wrap,
        reason = "runtime gauge values fit comfortably in i64"
    )]
    pub(crate) fn store(&self, val: u64, order: Ordering) {
        #[cfg(not(target_arch = "wasm32"))]
        {
            self.shards[0].store(val as i64, order);
            for shard in &self.shards[1..] {
                shard.store(0, order);
            }
        }
        #[cfg(target_arch = "wasm32")]
        {
            self.value.store(val as i64, order);
        }
    }

    #[cfg(test)]
    pub(crate) fn swap(&self, val: u64, order: Ordering) -> u64 {
        let load_order = match order {
            Ordering::AcqRel => Ordering::Acquire,
            Ordering::Release => Ordering::Relaxed,
            other => other,
        };
        let store_order = match order {
            Ordering::AcqRel => Ordering::Release,
            Ordering::Acquire => Ordering::Relaxed,
            other => other,
        };
        let prev = self.load(load_order);
        self.store(val, store_order);
        prev
    }
}

/// Batches a [`Depot`] holds at most.
const DEPOT_BATCHES: usize = 4;

/// Released blocks on their way between threads.
///
/// A block returns to the pool of the thread that releases it. A record one
/// thread makes and another releases, such as the envelope and reply channel
/// of a call from `main`, would leave the maker's pool always empty and the
/// releaser's always full, so every call would reach the allocator. Pools of
/// such records share a depot: a full pool leaves half its blocks there and
/// an empty one takes such a batch, one short lock for each batch.
///
/// Batches a depot cannot hold go back to the allocator, so it bounds the
/// memory it retains.
pub(crate) struct Depot(InlineMutex<Batches>);

struct Batches {
    /// The first block of each batch, whose blocks stay linked.
    heads: [*mut u8; DEPOT_BATCHES],
    len: usize,
}

// SAFETY: a batch in the depot is owned by it alone, and only raw storage,
// whose contents were already dropped, is handed over.
unsafe impl Send for Batches {}

impl Depot {
    pub(crate) const fn new() -> Self {
        Self(InlineMutex::new(Batches {
            heads: [ptr::null_mut(); DEPOT_BATCHES],
            len: 0,
        }))
    }

    /// Keep the batch that starts at `head`, unless the depot is full.
    fn put(&self, head: *mut u8) -> bool {
        let mut batches = self.0.lock();
        let len = batches.len;
        let Some(slot) = batches.heads.get_mut(len) else {
            return false;
        };
        *slot = head;
        batches.len += 1;
        true
    }

    fn take(&self) -> Option<*mut u8> {
        let mut batches = self.0.lock();
        batches.len = batches.len.checked_sub(1)?;
        Some(batches.heads[batches.len])
    }
}

/// One thread's cache of released blocks of a single layout, linked through
/// each block's first word.
///
/// Coroutine frames and message envelopes are pooled this way, in a
/// `thread_local!` reached only through [`alloc_block`] and [`free_block`].
/// Those use the global allocator instead once the thread's storage is torn
/// down, and on every call in a sanitizer build, so a use after free or double
/// free still reaches the sanitizer. Allocator accounting
/// sees the blocks a pool takes from the allocator and returns to it, so a
/// retained block stays live and its reuse is no heap event.
pub(crate) struct TlsPool {
    head: Cell<*mut u8>,
    count: Cell<u32>,
    cap: u32,
    layout: Layout,
    depot: Option<&'static Depot>,
}

impl TlsPool {
    /// A pool of `layout` blocks retaining at most `cap` of them.
    pub(crate) const fn new(layout: Layout, cap: u32) -> Self {
        let mut pool = Self {
            head: Cell::new(ptr::null_mut()),
            count: Cell::new(0),
            cap,
            layout: Layout::new::<*mut u8>(),
            depot: None,
        };
        pool.hold(layout);
        pool
    }

    /// A pool for blocks that threads release for one another. Every pool
    /// that shares `depot` has this `layout` and `cap`.
    pub(crate) const fn sharing(layout: Layout, cap: u32, depot: &'static Depot) -> Self {
        assert!(cap >= 2, "a shared pool moves half its blocks at a time");
        let mut pool = Self::new(layout, cap);
        pool.depot = Some(depot);
        pool
    }

    /// Blocks in one batch of the depot.
    const fn batch(&self) -> u32 {
        self.cap / 2
    }

    /// Move the newest half of this full pool to the depot, or to the
    /// allocator when the depot is full.
    #[expect(
        clippy::cast_ptr_alignment,
        reason = "every pooled layout is aligned for a pointer"
    )]
    fn spill(&self, depot: &Depot) {
        let head = self.head.get();
        let mut last = head;
        for _ in 1..self.batch() {
            // SAFETY: a full pool links more blocks than one batch holds.
            last = unsafe { last.cast::<*mut u8>().read() };
        }
        // SAFETY: as above; `last` is the batch's final block.
        self.head.set(unsafe { last.cast::<*mut u8>().read() });
        self.count.set(self.count.get() - self.batch());
        // SAFETY: the detached batch is exclusively owned, and this ends it.
        unsafe { last.cast::<*mut u8>().write(ptr::null_mut()) };
        if !depot.put(head) {
            let mut block = head;
            while !block.is_null() {
                // SAFETY: the refused batch still owns its linked blocks, all
                // from the global allocator with this pool's layout.
                unsafe {
                    let next = block.cast::<*mut u8>().read();
                    std::alloc::dealloc(block, self.layout); // ALLOCATOR-PAIRING: GlobalAlloc
                    block = next;
                }
            }
        }
    }

    /// Refill this empty pool with a batch from the depot.
    fn refill(&self) {
        if let Some(head) = self.depot.and_then(Depot::take) {
            self.head.set(head);
            self.count.set(self.batch());
        }
    }

    /// One pool per layout, each retaining at most `cap` blocks.
    pub(crate) const fn for_layouts<const N: usize>(layouts: [Layout; N], cap: u32) -> [Self; N] {
        let mut pools = [const { Self::new(Layout::new::<*mut u8>(), 0) }; N];
        let mut index = 0;
        while index < N {
            pools[index].hold(layouts[index]);
            pools[index].cap = cap;
            index += 1;
        }
        pools
    }

    /// Hold blocks of `layout`, which must have room for the link.
    const fn hold(&mut self, layout: Layout) {
        assert!(
            layout.size() >= size_of::<*mut u8>() && layout.align() >= align_of::<*mut u8>(),
            "a pooled block holds its link in its first word"
        );
        self.layout = layout;
    }

    #[expect(
        clippy::cast_ptr_alignment,
        reason = "every pooled layout is aligned for a pointer"
    )]
    fn pop(&self) -> Option<*mut u8> {
        let head = self.head.get();
        if head.is_null() {
            return None;
        }
        // SAFETY: a cached block is exclusively owned by this pool and links
        // the next cached block through its first word.
        self.head.set(unsafe { head.cast::<*mut u8>().read() });
        self.count.set(self.count.get() - 1);
        Some(head)
    }

    #[expect(
        clippy::cast_ptr_alignment,
        reason = "every pooled layout is aligned for a pointer"
    )]
    fn push(&self, block: *mut u8) -> bool {
        if self.count.get() >= self.cap {
            let Some(depot) = self.depot else {
                return false;
            };
            self.spill(depot);
        }
        // SAFETY: the caller hands over an exclusively owned block of this
        // pool's layout, which holds at least one pointer.
        unsafe { block.cast::<*mut u8>().write(self.head.get()) };
        self.head.set(block);
        self.count.set(self.count.get() + 1);
        true
    }

    /// Blocks this pool currently retains.
    #[cfg(test)]
    pub(crate) fn cached(&self) -> u32 {
        self.count.get()
    }
}

impl Drop for TlsPool {
    fn drop(&mut self) {
        while let Some(block) = self.pop() {
            // SAFETY: every cached block came from the global allocator with
            // this pool's layout and its contents were already dropped.
            unsafe { std::alloc::dealloc(block, self.layout) }; // ALLOCATOR-PAIRING: GlobalAlloc
        }
    }
}

/// Allocate a `layout` block, reusing one the pool `select` picks from this
/// thread's `key` retains. Null when the allocator refuses.
pub(crate) fn alloc_block<K>(
    key: &'static LocalKey<K>,
    select: impl FnOnce(&K) -> &TlsPool,
    layout: Layout,
) -> *mut u8 {
    if !cfg!(hew_sanitized) {
        let pooled = key.try_with(|pools| {
            let pool = select(pools);
            pool.pop().or_else(|| {
                pool.refill();
                pool.pop()
            })
        });
        if let Ok(Some(block)) = pooled {
            return block;
        }
    }
    // SAFETY: every pooled layout holds at least one pointer.
    unsafe { std::alloc::alloc(layout) } // ALLOCATOR-PAIRING: GlobalAlloc
}

/// Release a block from [`alloc_block`] whose contents are already dropped,
/// to the pool `select` picks from this thread's `key` or to the allocator.
///
/// # Safety
/// `block` is exclusively owned, came from [`alloc_block`] with this `layout`
/// (or the global allocator with it), and is not used again.
pub(crate) unsafe fn free_block<K>(
    key: &'static LocalKey<K>,
    select: impl FnOnce(&K) -> &TlsPool,
    block: *mut u8,
    layout: Layout,
) {
    if !cfg!(hew_sanitized) && key.try_with(|pools| select(pools).push(block)) == Ok(true) {
        return;
    }
    // SAFETY: the caller hands over a live `layout` block from the allocator.
    unsafe { std::alloc::dealloc(block, layout) }; // ALLOCATOR-PAIRING: GlobalAlloc
}

#[cfg(not(target_arch = "wasm32"))]
mod native {
    use super::quarantine_panic_payload;
    use std::sync::{PoisonError, RwLock, RwLockReadGuard, RwLockWriteGuard};

    /// Build a JSON array by writing each element directly into the output string.
    ///
    /// Consumed only by the profiler's JSON snapshot endpoints; gated to the
    /// `profiler` feature (plus `test`) so non-profiler builds don't carry it dead.
    #[cfg(any(feature = "profiler", test))]
    pub(crate) fn json_array<I, F>(items: I, mut write_item: F) -> String
    where
        I: IntoIterator,
        F: FnMut(&mut String, I::Item),
    {
        let mut json = String::from("[");
        let mut first = true;
        for item in items {
            if first {
                first = false;
            } else {
                json.push(',');
            }
            write_item(&mut json, item);
        }
        json.push(']');
        json
    }

    /// Push a JSON string value into `out`, escaping control characters as needed.
    ///
    /// Consumed only by the profiler's JSON snapshot endpoints; gated to the
    /// `profiler` feature (plus `test`) so non-profiler builds don't carry it dead.
    #[cfg(any(feature = "profiler", test))]
    pub(crate) fn push_json_string(out: &mut String, s: &str) {
        use std::fmt::Write as _;

        out.push('"');
        for ch in s.chars() {
            match ch {
                '"' => out.push_str("\\\""),
                '\\' => out.push_str("\\\\"),
                '\n' => out.push_str("\\n"),
                '\r' => out.push_str("\\r"),
                '\t' => out.push_str("\\t"),
                ch if ch.is_control() => {
                    let _ = write!(out, "\\u{:04x}", ch as u32);
                }
                ch => out.push(ch),
            }
        }
        out.push('"');
    }

    /// Extract a readable message from a panic payload.
    pub(crate) fn panic_payload_message(panic_payload: &(dyn std::any::Any + Send)) -> String {
        if let Some(s) = panic_payload.downcast_ref::<&str>() {
            (*s).to_string()
        } else if let Some(s) = panic_payload.downcast_ref::<String>() {
            s.clone()
        } else {
            "non-string panic payload".to_string()
        }
    }

    /// Extract a diagnostic string, then release the owned payload through the
    /// runtime's containment authority.
    pub(crate) fn take_panic_payload_message(payload: Box<dyn std::any::Any + Send>) -> String {
        let message = panic_payload_message(payload.as_ref());
        quarantine_panic_payload(payload);
        message
    }

    /// Report a background-thread panic observed while joining during teardown.
    pub(crate) fn report_join_panic(context: &str, join_result: std::thread::Result<()>) {
        if let Err(panic_payload) = join_result {
            let message = format!(
                "{context} panicked during teardown: {}",
                take_panic_payload_message(panic_payload)
            );
            crate::set_last_error(message.clone());
            eprintln!("hew: {message}");
        }
    }

    /// Extension trait for [`RwLock`] that recovers from poisoned locks.
    pub(crate) trait RwLockExt<T> {
        #[cfg_attr(feature = "std-locks", track_caller)]
        fn read_or_recover(&self) -> RwLockReadGuard<'_, T>;
        #[cfg_attr(feature = "std-locks", track_caller)]
        fn write_or_recover(&self) -> RwLockWriteGuard<'_, T>;
    }

    impl<T> RwLockExt<T> for RwLock<T> {
        #[cfg_attr(feature = "std-locks", track_caller)]
        fn read_or_recover(&self) -> RwLockReadGuard<'_, T> {
            self.read().unwrap_or_else(PoisonError::into_inner)
        }

        #[cfg_attr(feature = "std-locks", track_caller)]
        fn write_or_recover(&self) -> RwLockWriteGuard<'_, T> {
            self.write().unwrap_or_else(PoisonError::into_inner)
        }
    }

    /// Convert a C string pointer to a Rust `&str`, setting last error on failure.
    ///
    /// # Safety
    ///
    /// `ptr` must be a valid, null-terminated C string or null.
    pub(crate) unsafe fn cstr_to_str<'a>(
        ptr: &'a *const std::ffi::c_char,
        context: &str,
    ) -> Option<&'a str> {
        if ptr.is_null() {
            crate::set_last_error(format!("{context}: null pointer"));
            return None;
        }
        // SAFETY: Caller guarantees ptr is a valid NUL-terminated C string.
        if let Ok(s) = unsafe { std::ffi::CStr::from_ptr(*ptr) }.to_str() {
            Some(s)
        } else {
            crate::set_last_error(format!("{context}: invalid UTF-8"));
            None
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(crate) use native::{cstr_to_str, report_join_panic, take_panic_payload_message, RwLockExt};
#[cfg(all(any(feature = "profiler", test), not(target_arch = "wasm32")))]
pub(crate) use native::{json_array, push_json_string};

/// Dispose a caught panic payload without allowing hostile payload drop glue
/// to escape the runtime containment boundary.
///
/// `catch_unwind` transfers ownership of the payload allocation to its `Err`
/// value. Dropping that value is arbitrary Rust code: a custom panic payload
/// may itself panic from `Drop`. One secondary panic is quarantined and its
/// replacement payload is disposed as well. A recursively hostile chain is
/// not recoverable without either leaking or permitting an unwind through the
/// boundary, so the process terminates deterministically after two attempts.
pub(crate) fn quarantine_panic_payload(mut payload: Box<dyn std::any::Any + Send>) {
    for _ in 0..2 {
        match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| drop(payload))) {
            Ok(()) => return,
            Err(next_payload) => payload = next_payload,
        }
    }

    // Do not use `eprintln!` on this terminal path: its internal write is
    // unwrapped and can panic when stderr is unavailable, which would let a
    // third unwind escape the containment boundary instead of aborting.
    let _ = std::io::stderr()
        .write_all(b"fatal: recursively panicking runtime panic-payload destructor\n");
    std::process::abort();
}

/// Extension trait for [`Mutex`] that recovers from poisoned locks.
pub(crate) trait MutexExt<T> {
    #[cfg_attr(feature = "std-locks", track_caller)]
    fn lock_or_recover(&self) -> MutexGuard<'_, T>;
}

impl<T> MutexExt<T> for Mutex<T> {
    #[cfg_attr(feature = "std-locks", track_caller)]
    fn lock_or_recover(&self) -> MutexGuard<'_, T> {
        self.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

/// Extension trait for [`Condvar`] that recovers from poisoned waits.
pub(crate) trait CondvarExt {
    #[cfg_attr(feature = "std-locks", track_caller)]
    fn wait_or_recover<'a, T>(&self, guard: MutexGuard<'a, T>) -> MutexGuard<'a, T>;

    #[cfg_attr(feature = "std-locks", track_caller)]
    fn wait_timeout_or_recover<'a, T>(
        &self,
        guard: MutexGuard<'a, T>,
        dur: Duration,
    ) -> (MutexGuard<'a, T>, std::sync::WaitTimeoutResult);
}

impl CondvarExt for Condvar {
    #[cfg_attr(feature = "std-locks", track_caller)]
    fn wait_or_recover<'a, T>(&self, guard: MutexGuard<'a, T>) -> MutexGuard<'a, T> {
        self.wait(guard).unwrap_or_else(PoisonError::into_inner)
    }

    #[cfg_attr(feature = "std-locks", track_caller)]
    fn wait_timeout_or_recover<'a, T>(
        &self,
        guard: MutexGuard<'a, T>,
        dur: Duration,
    ) -> (MutexGuard<'a, T>, std::sync::WaitTimeoutResult) {
        self.wait_timeout(guard, dur)
            .unwrap_or_else(PoisonError::into_inner)
    }
}

/// The global allocator of this crate's test binary: the system allocator,
/// with a count of the bytes it holds and a watch for one block's release.
#[cfg(all(test, not(target_arch = "wasm32")))]
pub(crate) mod test_allocator {
    use std::alloc::{GlobalAlloc, Layout, System};
    use std::sync::atomic::{AtomicUsize, Ordering};

    static LIVE_BYTES: AtomicUsize = AtomicUsize::new(0);
    /// Address of the watched block, or 0 once it is released.
    static WATCHED: AtomicUsize = AtomicUsize::new(0);
    /// The layout the watched block was released with; alignment 0 until then.
    static RELEASED_SIZE: AtomicUsize = AtomicUsize::new(0);
    static RELEASED_ALIGN: AtomicUsize = AtomicUsize::new(0);

    struct TestAllocator;

    // SAFETY: every call is forwarded unchanged to the system allocator; the
    // counters only observe sizes and addresses.
    unsafe impl GlobalAlloc for TestAllocator {
        unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
            // SAFETY: the caller upholds the `GlobalAlloc` contract.
            let ptr = unsafe { System.alloc(layout) };
            if !ptr.is_null() {
                LIVE_BYTES.fetch_add(layout.size(), Ordering::Relaxed);
            }
            ptr
        }

        unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
            // SAFETY: the caller upholds the `GlobalAlloc` contract.
            let ptr = unsafe { System.alloc_zeroed(layout) };
            if !ptr.is_null() {
                LIVE_BYTES.fetch_add(layout.size(), Ordering::Relaxed);
            }
            ptr
        }

        unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
            LIVE_BYTES.fetch_sub(layout.size(), Ordering::Relaxed);
            let address = ptr as usize;
            if WATCHED.load(Ordering::Relaxed) == address
                && WATCHED
                    .compare_exchange(address, 0, Ordering::AcqRel, Ordering::Relaxed)
                    .is_ok()
            {
                RELEASED_SIZE.store(layout.size(), Ordering::Relaxed);
                RELEASED_ALIGN.store(layout.align(), Ordering::Release);
            }
            // SAFETY: the caller upholds the `GlobalAlloc` contract.
            unsafe { System.dealloc(ptr, layout) }
        }

        unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
            // SAFETY: the caller upholds the `GlobalAlloc` contract.
            let new = unsafe { System.realloc(ptr, layout, new_size) };
            if !new.is_null() {
                LIVE_BYTES.fetch_sub(layout.size(), Ordering::Relaxed);
                LIVE_BYTES.fetch_add(new_size, Ordering::Relaxed);
            }
            new
        }
    }

    #[global_allocator]
    static ALLOCATOR: TestAllocator = TestAllocator;

    /// Bytes this process currently holds from the allocator.
    pub(crate) fn live_bytes() -> u64 {
        LIVE_BYTES.load(Ordering::Relaxed) as u64
    }

    /// The release watch is one per process; a test holds this while it
    /// watches.
    pub(crate) static WATCH: std::sync::Mutex<()> = std::sync::Mutex::new(());

    /// Watch for `block` to be released to the allocator, replacing any
    /// earlier watch.
    pub(crate) fn watch_release(block: *mut u8) {
        RELEASED_ALIGN.store(0, Ordering::Relaxed);
        RELEASED_SIZE.store(0, Ordering::Relaxed);
        WATCHED.store(block as usize, Ordering::Release);
    }

    /// The layout the watched block was released with, once it has been.
    pub(crate) fn watched_release() -> Option<Layout> {
        let align = RELEASED_ALIGN.load(Ordering::Acquire);
        (align != 0).then(|| {
            Layout::from_size_align(RELEASED_SIZE.load(Ordering::Relaxed), align)
                .expect("a released layout")
        })
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicBool, AtomicUsize};

    #[test]
    fn json_array_empty_returns_empty_array() {
        let json = json_array(std::iter::empty::<i32>(), |_, _| unreachable!());
        assert_eq!(json, "[]");
    }

    #[test]
    fn json_array_multiple_items_inserts_commas_between_items() {
        use std::fmt::Write as _;

        let json = json_array([1, 2, 3], |out, value| {
            let _ = write!(out, "{value}");
        });

        assert_eq!(json, "[1,2,3]");
    }

    #[test]
    fn push_json_string_escapes_json_metacharacters_and_controls() {
        let mut json = String::new();
        push_json_string(&mut json, "quo\"te\\slash\nline\rreturn\t\x1f");
        assert_eq!(json, r#""quo\"te\\slash\nline\rreturn\t\u001f""#);
    }

    #[test]
    fn cstr_to_str_borrows_through_pointer_binding() {
        let text = std::ffi::CString::new("hew").unwrap();
        let ptr = text.as_ptr();
        // SAFETY: ptr originates from the live CString above.
        let parsed = unsafe { cstr_to_str(&ptr, "test cstr_to_str") }.unwrap();
        assert_eq!(parsed, "hew");
    }

    /// Blocks a test pool retains at most.
    const TEST_POOL_CAP: u32 = 8;

    /// A pool hands blocks back newest first and, once full, releases each
    /// further block to the allocator with the pool's layout.
    #[test]
    fn a_pool_reuses_newest_first_and_releases_what_it_cannot_keep() {
        std::thread_local! {
            static POOL: TlsPool = const { TlsPool::new(TEARDOWN_BLOCK, TEST_POOL_CAP) };
        }

        let cached = || POOL.with(TlsPool::cached);
        let alloc = || alloc_block(&POOL, |pool| pool, TEARDOWN_BLOCK);
        // SAFETY: every block below came from `alloc` and is released once.
        let free = |block| unsafe { free_block(&POOL, |pool| pool, block, TEARDOWN_BLOCK) };

        if !cfg!(hew_sanitized) {
            let first = alloc();
            let second = alloc();
            free(first);
            free(second);
            assert_eq!(cached(), 2);
            assert_eq!(alloc(), second);
            assert_eq!(alloc(), first);
            assert_eq!(cached(), 0);
            free(first);
            free(second);
        }

        let cap = TEST_POOL_CAP as usize;
        let mut blocks: Vec<_> = (0..cap + 4).map(|_| alloc()).collect();
        for block in blocks.drain(..cap) {
            free(block);
        }
        let kept = if cfg!(hew_sanitized) {
            0
        } else {
            TEST_POOL_CAP
        };
        let _watch = WATCH.lock_or_recover();
        for block in blocks {
            assert_eq!(cached(), kept);
            test_allocator::watch_release(block);
            free(block);
            assert_eq!(
                test_allocator::watched_release(),
                Some(TEARDOWN_BLOCK),
                "a full pool kept or leaked a released block"
            );
        }
        assert_eq!(cached(), kept);
    }

    /// Blocks one thread releases serve another thread's allocations through
    /// the depot, and a batch the full depot refuses goes to the allocator.
    #[test]
    fn a_full_pool_hands_batches_to_other_threads_through_its_depot() {
        /// A block on its way to the thread that releases it.
        #[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
        struct Block(*mut u8);
        // SAFETY: only one thread at a time uses the blocks of this test.
        unsafe impl Send for Block {}

        static DEPOT: Depot = Depot::new();
        std::thread_local! {
            static POOL: TlsPool =
                const { TlsPool::sharing(TEARDOWN_BLOCK, TEST_POOL_CAP, &DEPOT) };
        }

        if cfg!(hew_sanitized) {
            return;
        }
        let alloc = || Block(alloc_block(&POOL, |pool| pool, TEARDOWN_BLOCK));
        // SAFETY: every block below came from `alloc` and is released once.
        let free =
            |block: Block| unsafe { free_block(&POOL, |pool| pool, block.0, TEARDOWN_BLOCK) };
        let cap = TEST_POOL_CAP as usize;
        let batch = cap / 2;

        // Fill the depot and the pool, then release one block more.
        let _watch = WATCH.lock_or_recover();
        let mut blocks: Vec<_> = (0..cap + DEPOT_BATCHES * batch).map(|_| alloc()).collect();
        let extra = alloc();
        let mut handed_over = std::thread::scope(|scope| {
            scope
                .spawn(move || {
                    for block in &blocks {
                        free(*block);
                    }
                    assert_eq!(POOL.with(TlsPool::cached), TEST_POOL_CAP);
                    let newest = blocks.split_off(blocks.len() - batch);
                    test_allocator::watch_release(newest[0].0);
                    free(extra);
                    assert_eq!(
                        test_allocator::watched_release(),
                        Some(TEARDOWN_BLOCK),
                        "a batch the depot refused was kept or leaked"
                    );
                    let own: Vec<_> = (0..POOL.with(TlsPool::cached)).map(|_| alloc()).collect();
                    assert_eq!(own.len(), cap - batch + 1);
                    for block in &own {
                        free(*block);
                    }
                    blocks.retain(|block| !own.contains(block));
                    blocks
                })
                .join()
                .expect("the releasing thread finishes")
        });

        assert_eq!(handed_over.len(), DEPOT_BATCHES * batch);
        let mut taken: Vec<_> = handed_over.iter().map(|_| alloc()).collect();
        assert!(DEPOT.take().is_none(), "every batch was handed over");
        taken.sort_unstable();
        handed_over.sort_unstable();
        assert_eq!(taken, handed_over, "each block is handed over once");
        for block in taken {
            free(block);
        }
    }

    /// Pooled blocks the teardown tests watch; any layout a pool accepts.
    const TEARDOWN_BLOCK: Layout = Layout::new::<[usize; 6]>();

    use super::test_allocator::WATCH;

    /// Freeing pooled storage from a thread-local destructor that runs after
    /// the thread's pool is torn down reaches the allocator with the block's
    /// layout, and neither that free nor a fresh allocation consults the dead
    /// pool. The pool's own teardown returns the block it cached.
    #[test]
    fn a_release_after_its_pool_is_torn_down_reaches_the_allocator() {
        static CACHED_RETURNED: AtomicBool = AtomicBool::new(false);
        static TORN_DOWN: AtomicBool = AtomicBool::new(false);
        static FRESH: AtomicBool = AtomicBool::new(false);
        static RELEASED: AtomicUsize = AtomicUsize::new(0);
        static SELECTED: AtomicUsize = AtomicUsize::new(0);

        std::thread_local! {
            static POOL: TlsPool = const { TlsPool::new(TEARDOWN_BLOCK, TEST_POOL_CAP) };
            static HOLDER: Holder = const { Holder(Cell::new(ptr::null_mut())) };
        }

        fn counted(pool: &TlsPool) -> &TlsPool {
            SELECTED.fetch_add(1, Ordering::SeqCst);
            pool
        }

        struct Holder(Cell<*mut u8>);

        impl Drop for Holder {
            fn drop(&mut self) {
                CACHED_RETURNED.store(
                    test_allocator::watched_release() == Some(TEARDOWN_BLOCK),
                    Ordering::SeqCst,
                );
                TORN_DOWN.store(POOL.try_with(|_| ()).is_err(), Ordering::SeqCst);
                SELECTED.store(0, Ordering::SeqCst);
                let fresh = alloc_block(&POOL, counted, TEARDOWN_BLOCK);
                FRESH.store(!fresh.is_null(), Ordering::SeqCst);
                for block in [self.0.get(), fresh] {
                    if block.is_null() {
                        continue;
                    }
                    test_allocator::watch_release(block);
                    // SAFETY: each block came from `alloc_block` with this
                    // layout and is released once.
                    unsafe { free_block(&POOL, counted, block, TEARDOWN_BLOCK) };
                    if test_allocator::watched_release() == Some(TEARDOWN_BLOCK) {
                        RELEASED.fetch_add(1, Ordering::SeqCst);
                    }
                }
            }
        }

        let _watch = WATCH.lock_or_recover();
        std::thread::spawn(|| {
            // Register the holder's destructor first, then the pool's: thread
            // locals are destroyed in reverse order, so the pool goes first.
            // A sanitized build never touches it, so it is touched here.
            HOLDER.with(|holder| {
                POOL.with(|_| ());
                holder.0.set(alloc_block(&POOL, counted, TEARDOWN_BLOCK));
            });
            let cached = alloc_block(&POOL, counted, TEARDOWN_BLOCK);
            test_allocator::watch_release(cached);
            // SAFETY: `cached` came from `alloc_block` and is released once.
            unsafe { free_block(&POOL, counted, cached, TEARDOWN_BLOCK) };
        })
        .join()
        .expect("thread exits after releasing into a torn-down pool");
        assert!(
            CACHED_RETURNED.load(Ordering::SeqCst),
            "the pool's teardown returns its cached block"
        );
        assert!(
            TORN_DOWN.load(Ordering::SeqCst),
            "the holder is destroyed after the pool"
        );
        assert!(
            FRESH.load(Ordering::SeqCst),
            "an allocation after teardown is served"
        );
        assert_eq!(
            RELEASED.load(Ordering::SeqCst),
            2,
            "both late frees reach the allocator with the pool's layout"
        );
        assert_eq!(
            SELECTED.load(Ordering::SeqCst),
            0,
            "nothing after teardown consults the dead pool"
        );
    }

    /// A block freed from a thread-local destructor while its pool still
    /// lives is cached there, and the pool's own teardown then returns it to
    /// the allocator with its layout.
    #[test]
    fn a_release_cached_during_teardown_reaches_the_allocator_with_its_pool() {
        static POOL_ALIVE: AtomicBool = AtomicBool::new(false);
        static RELEASED_AT_FREE: AtomicBool = AtomicBool::new(true);
        static SELECTED: AtomicUsize = AtomicUsize::new(0);

        std::thread_local! {
            static POOL: TlsPool = const { TlsPool::new(TEARDOWN_BLOCK, TEST_POOL_CAP) };
            static HOLDER: Holder = const { Holder(Cell::new(ptr::null_mut())) };
        }

        fn counted(pool: &TlsPool) -> &TlsPool {
            SELECTED.fetch_add(1, Ordering::SeqCst);
            pool
        }

        struct Holder(Cell<*mut u8>);

        impl Drop for Holder {
            fn drop(&mut self) {
                POOL_ALIVE.store(POOL.try_with(|_| ()).is_ok(), Ordering::SeqCst);
                SELECTED.store(0, Ordering::SeqCst);
                test_allocator::watch_release(self.0.get());
                // SAFETY: the holder owns this one block from `alloc_block`.
                unsafe { free_block(&POOL, counted, self.0.get(), TEARDOWN_BLOCK) };
                RELEASED_AT_FREE.store(
                    test_allocator::watched_release().is_some(),
                    Ordering::SeqCst,
                );
            }
        }

        let _watch = WATCH.lock_or_recover();
        std::thread::spawn(|| {
            // The pool's destructor is registered first, so it runs last.
            POOL.with(|_| ());
            let block = alloc_block(&POOL, counted, TEARDOWN_BLOCK);
            HOLDER.with(|holder| holder.0.set(block));
        })
        .join()
        .expect("thread exits after its pool returns the cached block");
        assert!(
            POOL_ALIVE.load(Ordering::SeqCst),
            "the holder is destroyed before the pool"
        );
        let cached = !cfg!(hew_sanitized);
        assert_eq!(
            RELEASED_AT_FREE.load(Ordering::SeqCst),
            !cached,
            "a live pool keeps the block until its teardown"
        );
        assert_eq!(SELECTED.load(Ordering::SeqCst), usize::from(cached));
        assert_eq!(
            test_allocator::watched_release(),
            Some(TEARDOWN_BLOCK),
            "the pool's teardown returns the block with its layout"
        );
    }

    /// A free from an `atexit` handler, after `exit` has torn down the
    /// calling thread's pool, reaches the allocator with the block's layout
    /// without consulting the dead pool. It runs in a child process, so the
    /// exit, or an abort from touching the dead pool, ends only the child.
    /// These systems run the exiting thread's local destructors in `exit`.
    #[test]
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    fn a_release_from_an_atexit_handler_reaches_the_allocator() {
        /// The child's status when `exit` returns without running the handler.
        const HANDLER_SKIPPED: i32 = 40;

        static HELD: std::sync::atomic::AtomicPtr<u8> =
            std::sync::atomic::AtomicPtr::new(ptr::null_mut());
        static SELECTED: AtomicUsize = AtomicUsize::new(0);

        std::thread_local! {
            static POOL: TlsPool = const { TlsPool::new(TEARDOWN_BLOCK, TEST_POOL_CAP) };
        }

        fn counted(pool: &TlsPool) -> &TlsPool {
            SELECTED.fetch_add(1, Ordering::SeqCst);
            pool
        }

        extern "C" fn release_at_exit() {
            let outcome = (|| {
                if POOL.try_with(|_| ()).is_ok() {
                    return Err("the pool was still alive in the exit handler\n");
                }
                SELECTED.store(0, Ordering::SeqCst);
                let fresh = alloc_block(&POOL, counted, TEARDOWN_BLOCK);
                if fresh.is_null() {
                    return Err("an allocation after teardown was refused\n");
                }
                for block in [HELD.load(Ordering::SeqCst), fresh] {
                    test_allocator::watch_release(block);
                    // SAFETY: each block came from `alloc_block` with this
                    // layout and is released once.
                    unsafe { free_block(&POOL, counted, block, TEARDOWN_BLOCK) };
                    if test_allocator::watched_release() != Some(TEARDOWN_BLOCK) {
                        return Err("a late free did not reach the allocator with its layout\n");
                    }
                }
                if SELECTED.load(Ordering::SeqCst) == 0 {
                    Ok(())
                } else {
                    Err("a late call consulted the dead pool\n")
                }
            })();
            let status = match outcome {
                Ok(()) => crate::ISOLATED_TEST_PASSED,
                Err(reason) => {
                    // SAFETY: a raw write of a live buffer to stderr touches
                    // no thread-local state.
                    unsafe { libc::write(2, reason.as_ptr().cast(), reason.len()) };
                    1
                }
            };
            // SAFETY: ending the process from its exit handler skips the
            // remaining handlers, which this child does not need.
            unsafe { libc::_exit(status) };
        }

        crate::run_in_isolated_test_process(
            "util::tests::a_release_from_an_atexit_handler_reaches_the_allocator",
            "HEW_TLS_POOL_ATEXIT_CHILD",
            || {
                // Cache one block, hold another, then exit from this thread:
                // `exit` destroys this thread's locals before it runs exit
                // handlers. A sanitized build never touches the pool, so it is
                // touched here.
                POOL.with(|_| ());
                let cached = alloc_block(&POOL, counted, TEARDOWN_BLOCK);
                HELD.store(
                    alloc_block(&POOL, counted, TEARDOWN_BLOCK),
                    Ordering::SeqCst,
                );
                // SAFETY: `cached` came from `alloc_block` and is released once.
                unsafe { free_block(&POOL, counted, cached, TEARDOWN_BLOCK) };
                // SAFETY: the handler is a plain function that ends the process.
                assert_eq!(unsafe { libc::atexit(release_at_exit) }, 0);
                std::process::exit(HANDLER_SKIPPED);
            },
        );
    }
}
