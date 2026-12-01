//! Allocator accounting counts what reaches the allocator: a block a runtime
//! pool retains stays live, and reusing it is no heap event.
#![cfg(feature = "profiler")]

use hew_runtime::cont::{hew_cont_frame_alloc, hew_cont_frame_free};
use hew_runtime::profiler::allocator::{
    hew_memory_alloc_count, hew_memory_bytes_live, hew_memory_dealloc_count,
};

#[test]
fn a_reused_frame_block_stays_live_without_heap_events() {
    const ROUNDS: u64 = 64;
    std::thread::spawn(|| {
        // SAFETY: every frame below is released exactly once.
        unsafe {
            let warm = hew_cont_frame_alloc(100);
            assert!(!warm.is_null());
            hew_cont_frame_free(warm);
        }
        let allocations = hew_memory_alloc_count();
        let frees = hew_memory_dealloc_count();
        let live = hew_memory_bytes_live();
        for _ in 0..ROUNDS {
            // SAFETY: the frame is released once, before the next round.
            unsafe {
                let frame = hew_cont_frame_alloc(100);
                assert!(!frame.is_null());
                hew_cont_frame_free(frame);
            }
        }
        // Sanitizer builds pool nothing, so each round reaches the allocator.
        let events = if cfg!(hew_sanitized) { ROUNDS } else { 0 };
        assert_eq!(hew_memory_alloc_count() - allocations, events);
        assert_eq!(hew_memory_dealloc_count() - frees, events);
        assert_eq!(hew_memory_bytes_live(), live);
    })
    .join()
    .expect("frame rounds run on their own thread");
}
