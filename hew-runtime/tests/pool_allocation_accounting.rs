//! A block a runtime pool reuses is counted as the allocation and free it
//! stands for, so allocator accounting reads the same with or without pools.
#![cfg(feature = "profiler")]

use hew_runtime::cont::{hew_cont_frame_alloc, hew_cont_frame_free};
use hew_runtime::profiler::allocator::{
    hew_memory_alloc_count, hew_memory_bytes_live, hew_memory_dealloc_count,
};

#[test]
fn reused_frame_blocks_count_as_allocations_and_frees() {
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
        assert_eq!(hew_memory_alloc_count() - allocations, ROUNDS);
        assert_eq!(hew_memory_dealloc_count() - frees, ROUNDS);
        assert_eq!(hew_memory_bytes_live(), live);
    })
    .join()
    .expect("frame rounds run on their own thread");
}
