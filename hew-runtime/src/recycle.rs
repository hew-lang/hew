//! Thread-local recycling of fixed-layout runtime records.
//!
//! A warmed local ask creates and retires the same handful of runtime records
//! every time: invocation states, cancellation tokens and observers, wait
//! signals, reply channels, wait edges and reply operations. Each record keeps
//! its exact Rust layout and ownership contract; only its backing block is
//! recycled. A retired block returns to a small cache on the thread that
//! retires it, and the next record of the same type on that thread reuses it
//! instead of calling the global allocator.
//!
//! Every cached block was produced by `Box::new` or `Arc::new` for the same
//! `T`, so a block may always be released through the ordinary allocator
//! instead: code that frees a recycled record with `Box::from_raw` stays
//! correct, and a full cache, a cache in use further up the stack or a thread
//! that is tearing down its locals simply falls back to the allocator.
//!
//! Each cache holds at most [`DEPTH`] blocks, so the memory a thread retains
//! is bounded per record type and is released when the thread exits.

use std::cell::RefCell;
use std::mem::ManuallyDrop;
use std::ptr::NonNull;
use std::sync::Arc;
use std::thread::LocalKey;

/// Most retired blocks one thread keeps for one record type.
pub(crate) const DEPTH: usize = 16;

/// Retired, uninitialized `Box<T>` blocks owned by one thread.
pub(crate) struct BoxCache<T: 'static> {
    blocks: RefCell<Vec<NonNull<T>>>,
}

impl<T: 'static> BoxCache<T> {
    pub(crate) const fn new() -> Self {
        Self {
            blocks: RefCell::new(Vec::new()),
        }
    }
}

impl<T: 'static> Drop for BoxCache<T> {
    fn drop(&mut self) {
        for block in self.blocks.get_mut().drain(..) {
            // SAFETY: every cached block came from `Box::<T>::new` and its
            // value was already dropped in place.
            drop(unsafe { Box::from_raw(block.as_ptr().cast::<ManuallyDrop<T>>()) });
        }
    }
}

/// Retired, uninitialized `Arc<T>` blocks owned by one thread. Each block
/// still carries the unique strong reference it had when it was retired.
pub(crate) struct ArcCache<T: 'static> {
    blocks: RefCell<Vec<NonNull<T>>>,
}

impl<T: 'static> ArcCache<T> {
    pub(crate) const fn new() -> Self {
        Self {
            blocks: RefCell::new(Vec::new()),
        }
    }
}

impl<T: 'static> Drop for ArcCache<T> {
    fn drop(&mut self) {
        for block in self.blocks.get_mut().drain(..) {
            // SAFETY: every cached block is the unique strong reference of an
            // `Arc<T>` whose value was already dropped in place. Viewing it
            // as `ManuallyDrop<T>`, which has the same layout, releases the
            // allocation without dropping the value again.
            drop(unsafe { Arc::from_raw(block.as_ptr().cast_const().cast::<ManuallyDrop<T>>()) });
        }
    }
}

fn take_block<T>(cache: &RefCell<Vec<NonNull<T>>>) -> Option<NonNull<T>> {
    cache.try_borrow_mut().ok()?.pop()
}

/// Keep `block`, or hand it back when the cache is full or busy.
fn keep_block<T>(cache: &RefCell<Vec<NonNull<T>>>, block: NonNull<T>) -> Option<NonNull<T>> {
    let Ok(mut blocks) = cache.try_borrow_mut() else {
        return Some(block);
    };
    if blocks.len() >= DEPTH {
        return Some(block);
    }
    if blocks.capacity() == 0 {
        blocks.reserve_exact(DEPTH);
    }
    blocks.push(block);
    None
}

/// Box `value`, reusing a block this thread retired when one is cached.
pub(crate) fn boxed<T: 'static>(cache: &'static LocalKey<BoxCache<T>>, value: T) -> *mut T {
    if size_of::<T>() == 0 {
        return Box::into_raw(Box::new(value));
    }
    match cache
        .try_with(|cache| take_block(&cache.blocks))
        .ok()
        .flatten()
    {
        Some(block) => {
            // SAFETY: a cached block is an uninitialized `Box<T>` allocation.
            unsafe { block.as_ptr().write(value) };
            block.as_ptr()
        }
        None => Box::into_raw(Box::new(value)),
    }
}

/// Drop the boxed record at `ptr` and retire its block to this thread.
///
/// # Safety
/// `ptr` came from [`boxed`] or `Box::<T>::into_raw` and is uniquely owned;
/// it is not used again.
pub(crate) unsafe fn free_boxed<T: 'static>(cache: &'static LocalKey<BoxCache<T>>, ptr: *mut T) {
    let Some(block) = NonNull::new(ptr) else {
        return;
    };
    if size_of::<T>() == 0 {
        // SAFETY: the caller transfers its unique box.
        drop(unsafe { Box::from_raw(ptr) });
        return;
    }
    // SAFETY: the caller transfers its unique, initialized record. Its drop
    // runs before the cache is borrowed, so a nested retirement cannot
    // observe the cache mid-update.
    unsafe { std::ptr::drop_in_place(ptr) };
    let rejected = cache
        .try_with(|cache| keep_block(&cache.blocks, block))
        .unwrap_or(Some(block));
    if let Some(block) = rejected {
        // SAFETY: the value was dropped above; release the allocation alone.
        drop(unsafe { Box::from_raw(block.as_ptr().cast::<ManuallyDrop<T>>()) });
    }
}

/// An owning box whose block returns to a thread cache when it drops.
pub(crate) struct Recycled<T: 'static> {
    ptr: NonNull<T>,
    cache: &'static LocalKey<BoxCache<T>>,
}

// SAFETY: `Recycled<T>` uniquely owns its `T`, exactly like `Box<T>`; the
// cache it names is a thread-local key, so dropping it on another thread
// retires the block to that thread's cache.
unsafe impl<T: Send + 'static> Send for Recycled<T> {}
// SAFETY: shared access only lends `&T`, exactly like `Box<T>`.
unsafe impl<T: Sync + 'static> Sync for Recycled<T> {}

impl<T: 'static> Recycled<T> {
    pub(crate) fn new(cache: &'static LocalKey<BoxCache<T>>, value: T) -> Self {
        // SAFETY: `boxed` never returns null.
        let ptr = unsafe { NonNull::new_unchecked(boxed(cache, value)) };
        Self { ptr, cache }
    }
}

impl<T: 'static> std::ops::Deref for Recycled<T> {
    type Target = T;
    fn deref(&self) -> &T {
        // SAFETY: the box owns an initialized value until it drops.
        unsafe { self.ptr.as_ref() }
    }
}

impl<T: 'static> std::ops::DerefMut for Recycled<T> {
    fn deref_mut(&mut self) -> &mut T {
        // SAFETY: the box uniquely owns an initialized value until it drops.
        unsafe { self.ptr.as_mut() }
    }
}

impl<T: std::fmt::Debug + 'static> std::fmt::Debug for Recycled<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        (**self).fmt(f)
    }
}

impl<T: 'static> Drop for Recycled<T> {
    fn drop(&mut self) {
        // SAFETY: the box uniquely owns its value and is not used again.
        unsafe { free_boxed(self.cache, self.ptr.as_ptr()) };
    }
}

/// Make an `Arc` holding `value`, reusing a block this thread retired.
pub(crate) fn arc<T: 'static>(cache: &'static LocalKey<ArcCache<T>>, value: T) -> Arc<T> {
    if size_of::<T>() == 0 {
        return Arc::new(value);
    }
    match cache
        .try_with(|cache| take_block(&cache.blocks))
        .ok()
        .flatten()
    {
        Some(block) => {
            // SAFETY: a cached block is the unique strong reference of an
            // `Arc<T>` allocation whose value slot is uninitialized; writing a
            // new value restores the `Arc::into_raw` pointer it came from.
            unsafe {
                block.as_ptr().write(value);
                Arc::from_raw(block.as_ptr().cast_const())
            }
        }
        None => Arc::new(value),
    }
}

/// Release `arc`. When it is the last reference, with no weak references,
/// drop its value and retire its block to this thread; otherwise release it
/// like any other reference.
pub(crate) fn release_arc<T: 'static>(cache: &'static LocalKey<ArcCache<T>>, mut arc: Arc<T>) {
    if size_of::<T>() == 0 || Arc::get_mut(&mut arc).is_none() {
        return;
    }
    let block = Arc::into_raw(arc).cast_mut();
    // SAFETY: `get_mut` proved this the unique reference with no weak
    // references, so nothing else can observe the value while it is dropped
    // in place, and the allocation stays owned by this strong reference.
    unsafe { std::ptr::drop_in_place(block) };
    // SAFETY: `Arc::into_raw` never returns null.
    let block = unsafe { NonNull::new_unchecked(block) };
    let rejected = cache
        .try_with(|cache| keep_block(&cache.blocks, block))
        .unwrap_or(Some(block));
    if let Some(block) = rejected {
        // SAFETY: the value was dropped above; release the allocation alone.
        drop(unsafe { Arc::from_raw(block.as_ptr().cast_const().cast::<ManuallyDrop<T>>()) });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};

    static DROPS: AtomicUsize = AtomicUsize::new(0);

    struct Counted(#[allow(dead_code, reason = "gives the record a non-zero size")] u64);

    impl Drop for Counted {
        fn drop(&mut self) {
            DROPS.fetch_add(1, Ordering::SeqCst);
        }
    }

    thread_local! {
        static BOXES: BoxCache<Counted> = const { BoxCache::new() };
        static ARCS: ArcCache<Counted> = const { ArcCache::new() };
        static FULL: BoxCache<u64> = const { BoxCache::new() };
    }

    #[test]
    fn a_retired_box_block_is_reused_and_each_value_drops_once() {
        let before = DROPS.load(Ordering::SeqCst);
        let first = boxed(&BOXES, Counted(1));
        // SAFETY: `first` is the unique box just made.
        unsafe { free_boxed(&BOXES, first) };
        assert_eq!(DROPS.load(Ordering::SeqCst), before + 1);
        let second = boxed(&BOXES, Counted(2));
        assert_eq!(first, second, "the retired block is reused");
        // An ordinary box release frees a recycled block correctly.
        // SAFETY: `second` is a unique `Box<Counted>` allocation.
        drop(unsafe { Box::from_raw(second) });
        assert_eq!(DROPS.load(Ordering::SeqCst), before + 2);
    }

    #[test]
    fn a_shared_arc_is_released_normally_and_a_unique_one_is_reused() {
        let before = DROPS.load(Ordering::SeqCst);
        let first = arc(&ARCS, Counted(1));
        let address = Arc::as_ptr(&first);
        let other = Arc::clone(&first);
        release_arc(&ARCS, first);
        assert_eq!(
            DROPS.load(Ordering::SeqCst),
            before,
            "a shared value stays live"
        );
        release_arc(&ARCS, other);
        assert_eq!(DROPS.load(Ordering::SeqCst), before + 1);
        let reused = arc(&ARCS, Counted(2));
        assert_eq!(Arc::as_ptr(&reused), address, "the retired block is reused");
        let weak = Arc::downgrade(&reused);
        release_arc(&ARCS, reused);
        assert_eq!(DROPS.load(Ordering::SeqCst), before + 2);
        assert!(weak.upgrade().is_none());
    }

    #[test]
    fn a_full_cache_releases_extra_blocks_to_the_allocator() {
        let boxes: Vec<_> = (0..DEPTH as u64 + 4).map(|n| boxed(&FULL, n)).collect();
        for b in boxes {
            // SAFETY: each box is unique and freed once.
            unsafe { free_boxed(&FULL, b) };
        }
        FULL.with(|cache| assert_eq!(cache.blocks.borrow().len(), DEPTH));
    }
}
