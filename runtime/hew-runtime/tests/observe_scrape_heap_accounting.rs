//! Verify that `observe::scrape_text` samples heap metrics before allocating
//! scrape-internal merge/output buffers under the production global allocator.
#![cfg(not(target_arch = "wasm32"))]

use std::ffi::c_void;

use hew_runtime::observe::{hew_observe_probe_turn, read_u64, scrape_text, set_hot_tier_enabled};
use hew_runtime::profiler::allocator::{hew_memory_bytes_live, ProfilingAllocator};

/// The allocator that `hew-native` sets for native programs.
#[global_allocator]
static GLOBAL: ProfilingAllocator = ProfilingAllocator;

fn parse_scrape_metric(scrape: &str, prefix: &str) -> u64 {
    scrape
        .lines()
        .find_map(|line| line.strip_prefix(prefix)?.trim().parse::<u64>().ok())
        .unwrap_or_else(|| panic!("missing `{prefix}` in scrape"))
}

#[test]
fn scrape_does_not_perturb_heap_metrics() {
    set_hot_tier_enabled(true);
    let dispatch = parse_scrape_metric as *const c_void;
    // Populate enough attributed handlers that merging during a scrape
    // allocates well over 64 KiB on `ProfilingAllocator`.
    for msg_type in 1..=4096_i32 {
        hew_observe_probe_turn(dispatch, msg_type, 17);
    }

    let live_before = hew_memory_bytes_live();
    let alloc_before = read_u64("heap.allocated_total").unwrap();

    let scrape = scrape_text();

    let alloc_after = read_u64("heap.allocated_total").unwrap();
    let scraped_live = parse_scrape_metric(&scrape, "heap_live_bytes ");
    let scraped_alloc = parse_scrape_metric(&scrape, "heap_allocated_total ");

    assert_eq!(
        scraped_live, live_before,
        "scrape-internal allocations must not inflate heap_live_bytes"
    );
    assert_eq!(
        scraped_alloc, alloc_before,
        "scrape-internal allocations must not inflate heap_allocated_total"
    );
    assert!(
        alloc_after.saturating_sub(scraped_alloc) >= 64 * 1024,
        "expected scrape itself to allocate >= 64 KiB under ProfilingAllocator (delta = {})",
        alloc_after.saturating_sub(scraped_alloc)
    );
}
