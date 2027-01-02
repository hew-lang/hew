//! Sized heap blocks on the Rust global allocator (D463).
//!
//! Every allocation Hew owns goes through the Rust global allocator. Where the
//! size and alignment are known at both the allocation and the release site,
//! the caller uses `hew_alloc` / `hew_dealloc` (`runtime/hew-runtime/src/mem.rs`) or
//! plain `Box` / `Vec` / `alloc::alloc`. This module covers the other shape:
//! a raw C-ABI byte buffer whose release site holds only the pointer -- a
//! mailbox payload, a reply value, a serialized frame, an actor state wrapper.
//! [`buf_alloc`] stores the payload size in a header immediately before the
//! returned pointer, so [`buf_free`] reconstructs the exact [`Layout`] the
//! global allocator needs.
//!
//! # Why not `libc::malloc`
//!
//! `libc::malloc` and the Rust global allocator are one heap on POSIX only by
//! coincidence. On Windows the Rust `System` allocator is `HeapAlloc` while
//! libc is the UCRT heap, so releasing a block through the other family
//! corrupts the heap; over-aligned blocks differ on every target. Routing
//! through one allocator also makes `std.observe`'s heap counters complete by
//! construction, because `ProfilingAllocator` wraps `GlobalAlloc`.
//!
//! # Why the header is also the oracle
//!
//! On Linux the Rust `System` allocator forwards to `libc::malloc` for
//! alignments up to 16, so a plain family swap that got a pair wrong would be
//! invisible to `ASan` and would only surface on Windows. Because these blocks
//! carry a header, the returned pointer is *not* an allocation base: a stray
//! `libc::free` on it, or a header read on a libc block, is an invalid free
//! that `ASan` reports on Linux. The header is what makes `make core-safety` an
//! oracle for this migration.
//!
//! # Layout contract
//!
//! ```text
//! base                      ptr = base + HEADER
//!  |                         |
//!  v                         v
//!  [ size: usize | padding ] [ payload: size bytes ]
//!  \------ 16 bytes -------/
//! ```
//!
//! The block is allocated with alignment [`BUF_ALIGN`] (16), matching what
//! `libc::malloc` guaranteed before the migration, and the header is exactly
//! [`BUF_ALIGN`] bytes so the payload pointer keeps that alignment.
//!
//! A zero-length request allocates a one-byte payload, so the returned pointer
//! is always non-null and always releasable -- the same sentinel behaviour the
//! `libc::malloc(n.max(1))` call sites relied on.

use std::alloc::{alloc, dealloc, handle_alloc_error, realloc, Layout};
use std::ffi::c_void;

/// Alignment of every block this module hands out.
///
/// 16 bytes: what `libc::malloc` guaranteed on every target Hew supports, so
/// payloads that were over-aligned before the migration stay over-aligned.
pub const BUF_ALIGN: usize = 16;

/// Bytes reserved before the payload for the size header. Equal to
/// [`BUF_ALIGN`] so the payload pointer keeps the block's alignment.
const HEADER: usize = BUF_ALIGN;

/// Block layout for a `size`-byte payload, or `None` when the total would
/// overflow `isize`.
#[inline]
fn block_layout(size: usize) -> Option<Layout> {
    let total = size.checked_add(HEADER)?;
    Layout::from_size_align(total, BUF_ALIGN).ok()
}

/// Read the payload size recorded for a block handed out by [`buf_alloc`].
///
/// # Safety
///
/// `ptr` must be a non-null pointer returned by [`buf_alloc`] or
/// [`buf_realloc`] and still live.
#[inline]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "the block is allocated with align BUF_ALIGN (16) >= align_of::<usize>(), \
              and the header sits at its base"
)]
unsafe fn payload_size(ptr: *mut c_void) -> usize {
    // SAFETY: caller guarantees ptr came from this module, so the 16 bytes
    // before it are the header and are suitably aligned for `usize`.
    unsafe { ptr.cast::<u8>().sub(HEADER).cast::<usize>().read() }
}

/// Return the payload size recorded for a live block handed out by
/// [`buf_alloc`], [`buf_try_alloc`], or [`buf_realloc`].
///
/// # Safety
///
/// `ptr` must be a non-null pointer returned by this module and still live.
#[must_use]
#[inline]
pub unsafe fn buf_size(ptr: *const c_void) -> usize {
    // SAFETY: caller guarantees `ptr` came from this module and is still live;
    // `payload_size` only reads the immutable size header before `ptr`.
    unsafe { payload_size(ptr.cast_mut()) }
}

/// Allocate a `size`-byte payload, returning null when the allocator cannot
/// satisfy the request.
///
/// A `size` of 0 allocates a one-byte sentinel, so a successful result is
/// never null. Use this where the caller has a real recovery path (mailbox
/// admission reports an OOM outcome to the sender); use [`buf_alloc`] where
/// it does not.
///
/// The result must be released with [`buf_free`], never `libc::free`.
#[must_use]
#[inline]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "the block is allocated with align BUF_ALIGN (16) >= align_of::<usize>()"
)]
pub fn buf_try_alloc(size: usize) -> *mut c_void {
    let size = size.max(1);
    let Some(layout) = block_layout(size) else {
        return std::ptr::null_mut();
    };
    // SAFETY: layout has non-zero size (HEADER > 0).
    let base = unsafe { alloc(layout) }; // ALLOCATOR-PAIRING: GlobalAlloc
    if base.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: base is a fresh block of at least HEADER bytes, aligned to
    // BUF_ALIGN >= align_of::<usize>().
    unsafe { base.cast::<usize>().write(size) };
    // SAFETY: the block is HEADER + size bytes, so base + HEADER is in range.
    unsafe { base.add(HEADER).cast::<c_void>() }
}

/// Allocate a `size`-byte payload from the Rust global allocator, aborting on
/// allocation failure through [`handle_alloc_error`].
///
/// A `size` of 0 allocates a one-byte sentinel, so the result is never null.
///
/// The result must be released with [`buf_free`], never `libc::free`.
#[must_use]
#[inline]
pub fn buf_alloc(size: usize) -> *mut c_void {
    let ptr = buf_try_alloc(size);
    if ptr.is_null() {
        handle_alloc_error(block_layout(size.max(1)).unwrap_or(Layout::new::<usize>()));
    }
    ptr
}

/// Resize the block at `ptr` to `new_size` bytes, preserving the leading
/// `min(old, new)` payload bytes.
///
/// A null `ptr` allocates. Aborts on OOM, like [`buf_alloc`].
///
/// # Safety
///
/// `ptr`, if non-null, must have come from [`buf_alloc`] or [`buf_realloc`]
/// and must not have been released. It is invalid after this call.
#[must_use]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "realloc preserves the block's align BUF_ALIGN (16) >= align_of::<usize>()"
)]
pub unsafe fn buf_realloc(ptr: *mut c_void, new_size: usize) -> *mut c_void {
    if ptr.is_null() {
        return buf_alloc(new_size);
    }
    let new_size = new_size.max(1);
    // SAFETY: caller guarantees ptr came from this module.
    let old_size = unsafe { payload_size(ptr) };
    // SAFETY: same guarantee; the base is HEADER bytes before the payload.
    let base = unsafe { ptr.cast::<u8>().sub(HEADER) };
    let Some(old_layout) = block_layout(old_size) else {
        // The recorded size came from a successful block_layout, so this is
        // unreachable unless the header was corrupted.
        handle_alloc_error(Layout::new::<usize>());
    };
    let Some(new_layout) = block_layout(new_size) else {
        handle_alloc_error(old_layout);
    };
    // SAFETY: base was allocated with old_layout; new_layout has the same
    // alignment and a non-zero size.
    let grown = unsafe { realloc(base, old_layout, new_layout.size()) }; // ALLOCATOR-PAIRING: GlobalAlloc
    if grown.is_null() {
        handle_alloc_error(new_layout);
    }
    // SAFETY: grown is a live block of at least HEADER bytes.
    unsafe { grown.cast::<usize>().write(new_size) };
    // SAFETY: the block is HEADER + new_size bytes.
    unsafe { grown.add(HEADER).cast::<c_void>() }
}

/// Release a block handed out by [`buf_alloc`] or [`buf_realloc`].
///
/// Null is a no-op, matching `libc::free(NULL)`.
///
/// # Safety
///
/// `ptr`, if non-null, must have come from this module and must not have been
/// released already.
#[inline]
pub unsafe fn buf_free(ptr: *mut c_void) {
    if ptr.is_null() {
        return;
    }
    // SAFETY: caller guarantees ptr came from this module.
    let size = unsafe { payload_size(ptr) };
    // SAFETY: same guarantee; the base is HEADER bytes before the payload.
    let base = unsafe { ptr.cast::<u8>().sub(HEADER) };
    let Some(layout) = block_layout(size) else {
        // Only reachable through a corrupted header; deallocating with a wrong
        // layout is undefined behaviour, so fail closed instead.
        handle_alloc_error(Layout::new::<usize>());
    };
    // SAFETY: base was allocated with exactly this layout.
    unsafe { dealloc(base, layout) }; // ALLOCATOR-PAIRING: GlobalAlloc
}

#[cfg(test)]
mod tests {
    //! The layout contract against a recording allocator: each `buf_*` call
    //! reaches the global allocator once, every block is laid out as exactly
    //! the header plus the payload its caller asked for, and every release or
    //! move names the layout the block was given. The oracle is the requested
    //! payload size; it never reads a header to decide what the layout is.

    use super::*;
    use std::alloc::{GlobalAlloc, System};
    use std::cell::Cell;
    use std::ptr::null_mut;

    /// One global allocator call made while the calling thread records.
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    enum Call {
        Alloc {
            base: usize,
            layout: Layout,
        },
        Realloc {
            base: usize,
            layout: Layout,
            new_size: usize,
            moved_to: usize,
        },
        Dealloc {
            base: usize,
            layout: Layout,
        },
    }

    /// Calls kept per recording; one buffer operation makes at most one.
    const LOG: usize = 4;

    std::thread_local! {
        static RECORDING: Cell<bool> = const { Cell::new(false) };
        static REFUSE_NEXT: Cell<bool> = const { Cell::new(false) };
        static RECORDED: Cell<usize> = const { Cell::new(0) };
        static CALLS: [Cell<Option<Call>>; LOG] = const { [const { Cell::new(None) }; LOG] };
    }

    /// The system allocator, with each call a recording thread makes logged
    /// into fixed thread-local storage, so recording itself never allocates.
    struct RecordingAllocator;

    fn record(call: Call) {
        if RECORDING.get() {
            let index = RECORDED.get();
            CALLS.with(|calls| {
                if let Some(entry) = calls.get(index) {
                    entry.set(Some(call));
                }
            });
            RECORDED.set(index + 1);
        }
    }

    // SAFETY: every call is forwarded unchanged to the system allocator,
    // except a refusal the recording thread asked for, which returns null.
    unsafe impl GlobalAlloc for RecordingAllocator {
        unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
            let base = if RECORDING.get() && REFUSE_NEXT.replace(false) {
                null_mut()
            } else {
                // SAFETY: the caller upholds the `GlobalAlloc` contract.
                unsafe { System.alloc(layout) }
            };
            record(Call::Alloc {
                base: base as usize,
                layout,
            });
            base
        }

        unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
            record(Call::Dealloc {
                base: ptr as usize,
                layout,
            });
            // SAFETY: the caller upholds the `GlobalAlloc` contract.
            unsafe { System.dealloc(ptr, layout) }
        }

        unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
            // SAFETY: the caller upholds the `GlobalAlloc` contract.
            let moved = unsafe { System.realloc(ptr, layout, new_size) };
            record(Call::Realloc {
                base: ptr as usize,
                layout,
                new_size,
                moved_to: moved as usize,
            });
            moved
        }
    }

    #[global_allocator]
    static ALLOCATOR: RecordingAllocator = RecordingAllocator;

    /// Run one buffer operation and return the allocator calls it made.
    fn recorded<R>(operation: impl FnOnce() -> R) -> (R, Vec<Call>) {
        RECORDED.set(0);
        RECORDING.set(true);
        let result = operation();
        RECORDING.set(false);
        REFUSE_NEXT.set(false);
        let count = RECORDED.get();
        assert!(
            count <= LOG,
            "{count} allocator calls for one buffer operation"
        );
        let calls = CALLS.with(|calls| {
            calls[..count]
                .iter()
                .map(|call| call.get().expect("recorded call"))
                .collect()
        });
        (result, calls)
    }

    /// The block a `size`-byte payload occupies: the header, then the payload
    /// the caller asked for, with a zero-byte request kept as one byte.
    fn block(size: usize) -> Layout {
        Layout::from_size_align(BUF_ALIGN + size.max(1), BUF_ALIGN).expect("block layout")
    }

    /// The allocation base of a payload pointer.
    fn base(payload: *mut c_void) -> usize {
        payload as usize - BUF_ALIGN
    }

    /// Write a pattern over the whole payload, so an undersized block is an
    /// out-of-bounds write a sanitizer reports.
    ///
    /// # Safety
    /// `payload` owns at least `len` writable bytes.
    unsafe fn fill(payload: *mut c_void, len: usize, seed: usize) {
        for index in 0..len {
            // SAFETY: the caller grants `len` writable bytes.
            unsafe { payload.cast::<u8>().add(index).write(pattern(index, seed)) };
        }
    }

    #[expect(
        clippy::cast_possible_truncation,
        reason = "the pattern keeps the low byte"
    )]
    fn pattern(index: usize, seed: usize) -> u8 {
        (index.wrapping_mul(31) ^ seed) as u8
    }

    /// Payload sizes from empty through the former 64-byte pool class and
    /// past it, then page-sized and larger blocks.
    fn sizes() -> impl Iterator<Item = usize> {
        (0..=200).chain([255, 256, 257, 4095, 4096, 4097, 65_536, 1 << 20])
    }

    /// Sizes a block is moved between, around each former pool boundary.
    const EDGES: [usize; 14] = [0, 1, 15, 16, 17, 48, 63, 64, 65, 79, 80, 81, 128, 4096];

    #[test]
    fn every_block_is_allocated_and_freed_at_exactly_header_plus_payload() {
        type Allocate = fn(usize) -> *mut c_void;
        let allocators: [(&str, Allocate); 2] =
            [("buf_alloc", buf_alloc), ("buf_try_alloc", buf_try_alloc)];
        for size in sizes() {
            for (name, allocate) in allocators {
                let (payload, calls) = recorded(|| allocate(size));
                assert_eq!(
                    calls,
                    [Call::Alloc {
                        base: base(payload),
                        layout: block(size)
                    }],
                    "{name}({size})"
                );
                assert_eq!(payload as usize % BUF_ALIGN, 0, "{name}({size}) alignment");
                // SAFETY: the payload owns `max(size, 1)` bytes and is freed once.
                unsafe {
                    assert_eq!(payload_size(payload), size.max(1), "{name}({size}) header");
                    assert_eq!(buf_size(payload), size.max(1), "{name}({size}) buf_size");
                    fill(payload, size.max(1), size);
                    let ((), calls) = recorded(|| buf_free(payload));
                    assert_eq!(
                        calls,
                        [Call::Dealloc {
                            base: base(payload),
                            layout: block(size)
                        }],
                        "buf_free after {name}({size})"
                    );
                }
            }
        }
    }

    #[test]
    fn realloc_moves_a_block_between_exact_layouts_and_keeps_its_bytes() {
        for from in EDGES {
            for to in EDGES {
                let payload = buf_alloc(from);
                // SAFETY: the payload owns `max(from, 1)` bytes, is moved once
                // and the moved block is freed once.
                unsafe {
                    fill(payload, from.max(1), from);
                    let (moved, calls) = recorded(|| buf_realloc(payload, to));
                    assert_eq!(
                        calls,
                        [Call::Realloc {
                            base: base(payload),
                            layout: block(from),
                            new_size: block(to).size(),
                            moved_to: base(moved),
                        }],
                        "buf_realloc({from} -> {to})"
                    );
                    assert_eq!(
                        payload_size(moved),
                        to.max(1),
                        "header after {from} -> {to}"
                    );
                    for index in 0..from.max(1).min(to.max(1)) {
                        assert_eq!(
                            moved.cast::<u8>().add(index).read(),
                            pattern(index, from),
                            "byte {index} after {from} -> {to}"
                        );
                    }
                    fill(moved, to.max(1), to);
                    let ((), calls) = recorded(|| buf_free(moved));
                    assert_eq!(
                        calls,
                        [Call::Dealloc {
                            base: base(moved),
                            layout: block(to)
                        }],
                        "buf_free after {from} -> {to}"
                    );
                }
            }
        }
        for size in EDGES {
            // SAFETY: a null block is an allocation; the result is freed once.
            unsafe {
                let (payload, calls) = recorded(|| buf_realloc(null_mut(), size));
                assert_eq!(
                    calls,
                    [Call::Alloc {
                        base: base(payload),
                        layout: block(size)
                    }],
                    "buf_realloc(null, {size})"
                );
                buf_free(payload);
            }
        }
    }

    /// Fixed-seed `SplitMix64`, so every run walks the same histories.
    struct SplitMix(u64);

    impl SplitMix {
        fn next(&mut self) -> u64 {
            self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
            let mut z = self.0;
            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
            z ^ (z >> 31)
        }

        #[expect(
            clippy::cast_possible_truncation,
            reason = "the bound fits in usize, so the remainder does"
        )]
        fn below(&mut self, bound: usize) -> usize {
            (self.next() % bound as u64) as usize
        }

        fn size(&mut self) -> usize {
            match self.below(3) {
                0 => self.below(97),
                1 => 97 + self.below(928),
                _ => 1025 + self.below(70_000),
            }
        }
    }

    /// Text of a few characters, ASCII or not, sometimes long enough for a
    /// second entry in a string's index table.
    fn text(random: &mut SplitMix) -> String {
        let alphabet: &[char] = if random.below(2) == 0 {
            &['a', 'b', ' ', 'z']
        } else {
            &['a', 'é', '本', '🌊']
        };
        let length = match random.below(4) {
            0 => random.below(3),
            1 | 2 => random.below(40),
            _ => random.below(300),
        };
        (0..length)
            .map(|_| alphabet[random.below(alphabet.len())])
            .collect()
    }

    /// Run a string operation and hold its allocator calls against `blocks`,
    /// the layout each live block was given.
    fn on_blocks<R>(
        blocks: &mut std::collections::HashMap<usize, Layout>,
        context: &str,
        operation: impl FnOnce() -> R,
    ) -> R {
        let (result, calls) = recorded(operation);
        for call in calls {
            match call {
                Call::Alloc { base, layout } => {
                    assert_eq!(blocks.insert(base, layout), None, "{context}: {call:?}");
                }
                Call::Realloc {
                    base,
                    layout,
                    new_size,
                    moved_to,
                } => {
                    assert_eq!(blocks.remove(&base), Some(layout), "{context}: {call:?}");
                    let moved = Layout::from_size_align(new_size, layout.align()).unwrap();
                    assert_eq!(blocks.insert(moved_to, moved), None, "{context}: {call:?}");
                }
                Call::Dealloc { base, layout } => {
                    assert_eq!(blocks.remove(&base), Some(layout), "{context}: {call:?}");
                }
            }
        }
        result
    }

    #[test]
    fn string_histories_name_each_blocks_layout() {
        use crate::string as strings;

        let mut random = SplitMix(0x5354_5249_4E47);
        for history in 0..64 {
            let mut blocks = std::collections::HashMap::new();
            let mut live: Vec<(*mut strings::HewString, String)> = Vec::new();
            for step in 0..64 {
                let context = format!("history {history} step {step}");
                let choice = if live.is_empty() { 0 } else { random.below(7) };
                let index = random.below(live.len().max(1));
                match choice {
                    0 => {
                        let text = text(&mut random);
                        let value = on_blocks(&mut blocks, &context, || {
                            strings::string_from_utf8(text.as_bytes()).unwrap()
                        });
                        live.push((value, text));
                    }
                    1 => {
                        let suffix = text(&mut random);
                        let (value, text) = &mut live[index];
                        // SAFETY: the entry owns `value` and takes the result.
                        *value = on_blocks(&mut blocks, &context, || unsafe {
                            strings::string_append_str(*value, &suffix)
                        });
                        text.push_str(&suffix);
                    }
                    2 => {
                        let scalar = ['x', 'é', '🌊'][random.below(3)];
                        let (value, text) = &mut live[index];
                        // SAFETY: the entry owns `value` and takes the result.
                        *value = on_blocks(&mut blocks, &context, || unsafe {
                            strings::string_push(*value, scalar)
                        });
                        text.push(scalar);
                    }
                    3 => {
                        let scalar = ['x', 'é', '中', '🌊'][random.below(4)];
                        let mut encoded = [0u8; 4];
                        let bytes = scalar.encode_utf8(&mut encoded).as_bytes();
                        let (value, text) = &mut live[index];
                        // SAFETY: the entry owns `value`; in-place push mutates
                        // without changing layout, fallback allocates/reallocs.
                        *value = on_blocks(&mut blocks, &context, || unsafe {
                            if strings::string_try_push_bytes_in_place(*value, bytes) {
                                *value
                            } else {
                                strings::string_push_bytes(*value, bytes)
                            }
                        });
                        text.push(scalar);
                    }
                    4 => {
                        let (value, text) = live[index].clone();
                        // SAFETY: `value` is live; the new entry owns the retain.
                        let shared = on_blocks(&mut blocks, &context, || unsafe {
                            strings::string_retain(value)
                        });
                        live.push((shared, text));
                    }
                    5 => {
                        let other = random.below(live.len());
                        let joined = format!("{}{}", live[index].1, live[other].1);
                        // SAFETY: both operands are live and only read.
                        let value = on_blocks(&mut blocks, &context, || unsafe {
                            strings::string_concat(live[index].0, live[other].0)
                        });
                        live.push((value, joined));
                    }
                    _ => {
                        let (value, _) = live.swap_remove(index);
                        // SAFETY: the removed entry owned `value`.
                        on_blocks(&mut blocks, &context, || unsafe {
                            strings::string_release(value);
                        });
                    }
                }
                for (value, text) in &live {
                    // SAFETY: every entry's string is live.
                    assert_eq!(unsafe { strings::string_as_str(*value) }, text, "{context}");
                }
            }
            for (value, _) in live {
                // SAFETY: each remaining entry owns its string.
                on_blocks(&mut blocks, "the end", || unsafe {
                    strings::string_release(value);
                });
            }
            assert!(blocks.is_empty(), "history {history} leaks {blocks:?}");
        }
    }

    #[test]
    fn generated_histories_release_every_block_with_the_layout_it_was_given() {
        let mut random = SplitMix(0x4D45_4D2D_3132);
        for history in 0..64 {
            // The ledger: each live payload and the size its caller asked for.
            let mut live: Vec<(*mut c_void, usize)> = Vec::new();
            for step in 0..64 {
                let context = format!("history {history} step {step}");
                let choice = if live.is_empty() { 0 } else { random.below(4) };
                match choice {
                    0 | 1 => {
                        let size = random.size();
                        let (payload, calls) = if choice == 0 {
                            recorded(|| buf_alloc(size))
                        } else {
                            recorded(|| buf_try_alloc(size))
                        };
                        assert_eq!(
                            calls,
                            [Call::Alloc {
                                base: base(payload),
                                layout: block(size)
                            }],
                            "{context}: allocate {size}"
                        );
                        live.push((payload, size));
                    }
                    2 => {
                        let index = random.below(live.len());
                        let (payload, size) = live[index];
                        let resized = random.size();
                        // SAFETY: the ledger's payload is live and moved once.
                        let (moved, calls) = recorded(|| unsafe { buf_realloc(payload, resized) });
                        assert_eq!(
                            calls,
                            [Call::Realloc {
                                base: base(payload),
                                layout: block(size),
                                new_size: block(resized).size(),
                                moved_to: base(moved),
                            }],
                            "{context}: move {size} -> {resized}"
                        );
                        live[index] = (moved, resized);
                    }
                    _ => {
                        let (payload, size) = live.swap_remove(random.below(live.len()));
                        // SAFETY: the ledger's payload is live and freed once.
                        let ((), calls) = recorded(|| unsafe { buf_free(payload) });
                        assert_eq!(
                            calls,
                            [Call::Dealloc {
                                base: base(payload),
                                layout: block(size)
                            }],
                            "{context}: free {size}"
                        );
                    }
                }
            }
            for (payload, size) in live {
                // SAFETY: each remaining payload is live and freed once.
                let ((), calls) = recorded(|| unsafe { buf_free(payload) });
                assert_eq!(
                    calls,
                    [Call::Dealloc {
                        base: base(payload),
                        layout: block(size)
                    }],
                    "history {history}: final free {size}"
                );
            }
        }
    }

    #[test]
    fn a_block_freed_on_another_thread_is_released_with_its_own_layout() {
        for size in [0, 1, 48, 64, 65, 4096] {
            let payload = buf_alloc(size) as usize;
            let calls = std::thread::spawn(move || {
                // SAFETY: this thread takes over the one live payload and frees it.
                recorded(|| unsafe { buf_free(payload as *mut c_void) }).1
            })
            .join()
            .expect("freeing thread");
            assert_eq!(
                calls,
                [Call::Dealloc {
                    base: payload - BUF_ALIGN,
                    layout: block(size)
                }],
                "cross-thread free of {size}"
            );
        }
    }

    #[test]
    fn refused_requests_return_null_and_hold_nothing() {
        for size in [
            usize::MAX,
            usize::MAX - BUF_ALIGN,
            isize::MAX.unsigned_abs(),
        ] {
            let (payload, calls) = recorded(|| buf_try_alloc(size));
            assert!(payload.is_null(), "buf_try_alloc({size}) is refused");
            assert_eq!(
                calls,
                [],
                "an unrepresentable {size}-byte block asks nothing"
            );
        }
        // SAFETY: null is the documented no-op input.
        let ((), calls) = recorded(|| unsafe { buf_free(null_mut()) });
        assert_eq!(calls, [], "buf_free(null)");
        for size in [0, 32, 64, 65, 4096] {
            let (payload, calls) = recorded(|| {
                REFUSE_NEXT.set(true);
                buf_try_alloc(size)
            });
            assert!(payload.is_null(), "a refused {size}-byte block is null");
            assert_eq!(
                calls,
                [Call::Alloc {
                    base: 0,
                    layout: block(size)
                }],
                "a refused {size}-byte block asks once and keeps nothing"
            );
        }
    }
}
