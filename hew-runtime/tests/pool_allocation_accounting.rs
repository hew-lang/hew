//! The allocator counts heap operations from every thread in the process.
//! Run the frame measurement on the only thread, including under nextest.

use hew_runtime::cont::{hew_cont_frame_alloc, hew_cont_frame_free};
use hew_runtime::hashmap::{
    hew_hashmap_free_layout, hew_hashmap_new_with_layout, hew_hashmap_probe_begin,
    hew_hashmap_probe_contains, hew_hashmap_probe_step,
};
use hew_runtime::layout_intrinsics::{hew_layout_key_i64, hew_layout_val_i64};
use hew_runtime::profiler::allocator::{
    hew_memory_alloc_count, hew_memory_bytes_live, hew_memory_dealloc_count,
};
use libtest_mimic::{Arguments, Trial};

/// The allocator that `hew-lib` sets for native programs.
#[cfg(not(target_arch = "wasm32"))]
#[global_allocator]
static GLOBAL: hew_runtime::profiler::allocator::ProfilingAllocator =
    hew_runtime::profiler::allocator::ProfilingAllocator;

fn main() {
    let mut args = Arguments::from_args();
    args.test_threads = Some(1);
    let trials = if cfg!(target_arch = "wasm32") {
        Vec::new()
    } else {
        vec![
            Trial::test(
                "a_reused_frame_block_stays_live_without_heap_events",
                || {
                    measure_frame_allocations();
                    Ok(())
                },
            ),
            Trial::test("a_reused_map_probe_stays_live_without_heap_events", || {
                measure_map_probe_allocations();
                Ok(())
            }),
        ]
    };
    libtest_mimic::run(&args, trials).exit();
}

fn measure_frame_allocations() {
    const ROUNDS: u64 = 64;

    // A cold frame establishes that the global allocator is counting.
    let allocations = hew_memory_alloc_count();
    let live = hew_memory_bytes_live();
    // SAFETY: this test owns the warm-up frame and releases it once.
    unsafe {
        let frame = hew_cont_frame_alloc(100);
        assert!(!frame.is_null());
        assert_eq!(hew_memory_alloc_count() - allocations, 1);
        assert!(hew_memory_bytes_live() >= live + 100);
        hew_cont_frame_free(frame);
    }

    // The pool retains the block. Sanitizer builds release it every time.
    let retained = hew_memory_bytes_live();
    if cfg!(hew_sanitized) {
        assert_eq!(retained, live);
    } else {
        assert!(retained >= live + 100);
    }

    let allocations = hew_memory_alloc_count();
    let frees = hew_memory_dealloc_count();
    for _ in 0..ROUNDS {
        // SAFETY: the frame is released once, before the next round.
        unsafe {
            let frame = hew_cont_frame_alloc(100);
            assert!(!frame.is_null());
            hew_cont_frame_free(frame);
        }
    }
    let events = if cfg!(hew_sanitized) { ROUNDS } else { 0 };
    assert_eq!(hew_memory_alloc_count() - allocations, events);
    assert_eq!(hew_memory_dealloc_count() - frees, events);
    assert_eq!(hew_memory_bytes_live(), retained);
}

fn measure_map_probe_allocations() {
    const ROUNDS: u64 = 64;

    // SAFETY: descriptors, map, and stack key remain live through each lookup.
    unsafe {
        let map = hew_hashmap_new_with_layout(
            &raw const hew_layout_key_i64,
            &raw const hew_layout_val_i64,
        );
        let key = 42_i64;

        // Warm one probe block so the TLS pool retains it.
        let cold = hew_hashmap_probe_begin(map, (&raw const key).cast(), 0);
        assert!(!cold.is_null());
        assert_eq!(hew_hashmap_probe_step(cold), 0);
        assert!(!hew_hashmap_probe_contains(cold));

        let retained = hew_memory_bytes_live();
        let allocations = hew_memory_alloc_count();
        let frees = hew_memory_dealloc_count();
        for _ in 0..ROUNDS {
            let probe = hew_hashmap_probe_begin(map, (&raw const key).cast(), 0);
            assert!(!probe.is_null());
            assert_eq!(hew_hashmap_probe_step(probe), 0);
            assert!(!hew_hashmap_probe_contains(probe));
        }
        let events = if cfg!(hew_sanitized) { ROUNDS } else { 0 };
        assert_eq!(hew_memory_alloc_count() - allocations, events);
        assert_eq!(hew_memory_dealloc_count() - frees, events);
        assert_eq!(hew_memory_bytes_live(), retained);

        hew_hashmap_free_layout(map);
    }
}
