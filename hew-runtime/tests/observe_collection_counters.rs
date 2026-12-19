//! Isolated process test for the hot-tier collection observe series.
//!
//! Running in its own integration-test binary guarantees no concurrent
//! collection test in `hew-runtime` can mutate `HEAP_COUNTERS` while exact
//! aggregate totals are asserted.

#[path = "common/map_status.rs"]
mod map_status;

use hew_cabi::string::{string_from_str, string_release};
use hew_runtime::{
    hashmap::{
        hew_hashmap_clone_layout, hew_hashmap_free_layout, hew_hashmap_insert_clone_layout,
        hew_hashmap_new_with_layout,
    },
    layout_intrinsics::{hew_layout_key_i64, hew_layout_val_i64},
    observe::{
        hew_observe_read_u64, read_u64, rendered_name_collides_with_builtin, scrape_text,
        series_text, set_hot_tier_enabled,
    },
    vec::{hew_vec_clone_owned, hew_vec_free_owned, hew_vec_new_i64, hew_vec_push_i64},
};

const COLLECTION_SERIES: [&str; 5] = [
    "collection.retains_total",
    "collection.detaches_total",
    "collection.copied_elements_total",
    "collection.copied_bytes_total",
    "collection.traversed_slots_total",
];

fn read_cabi(name: &str) -> i64 {
    let handle = string_from_str(name);
    // SAFETY: `handle` is a live managed string owned for the duration of the call.
    let value = unsafe { hew_observe_read_u64(handle) };
    // SAFETY: releases the single owner created above.
    unsafe { string_release(handle) };
    value
}

fn assert_cold_tier_gating() {
    set_hot_tier_enabled(false);
    for name in COLLECTION_SERIES {
        assert_eq!(
            read_u64(name),
            None,
            "{name} must be None with hot tier off"
        );
        assert_eq!(read_cabi(name), -1, "{name} C ABI must return -1 when off");
        assert!(
            rendered_name_collides_with_builtin(name),
            "{name} must be reserved"
        );
    }
    let cold_scrape = scrape_text();
    for name in COLLECTION_SERIES {
        let rendered = name.replace('.', "_");
        assert!(
            !cold_scrape.contains(&rendered),
            "{rendered} must be absent from cold scrape"
        );
    }

    let series = series_text();
    for name in COLLECTION_SERIES {
        assert!(
            series.contains(&format!("{name}\n")),
            "series missing {name}"
        );
    }
}

#[test]
fn collection_observe_series_report_exact_totals_and_gate_on_hot_tier() {
    assert_cold_tier_gating();

    set_hot_tier_enabled(true);
    for name in COLLECTION_SERIES {
        assert_eq!(read_u64(name), Some(0), "{name} should start at 0");
    }

    // SAFETY: every vector and map handle is constructed and released with its
    // matching layout inside this isolated test process.
    unsafe {
        let mut vec = hew_vec_new_i64();
        for i in 0..4_i64 {
            hew_vec_push_i64(&raw mut vec, i);
        }
        // One retain on clone, then one detach copying 4 i64 elements (32 bytes, 4 slots).
        let vec_alias = hew_vec_clone_owned(vec);
        hew_vec_push_i64(&raw mut vec, 4);

        let mut map = hew_hashmap_new_with_layout(
            &raw const hew_layout_key_i64,
            &raw const hew_layout_val_i64,
        );
        for i in 0..6_i64 {
            let val = i * 10;
            assert!(map_status::success(|out, fault| {
                hew_hashmap_insert_clone_layout(
                    &raw mut map,
                    (&raw const i).cast(),
                    (&raw const val).cast(),
                    out,
                    fault,
                )
            }));
        }
        // One retain on clone, then one detach copying 6 (i64, i64) entries (96 bytes).
        let map_alias = hew_hashmap_clone_layout(map);
        let extra_key = 99_i64;
        let extra_val = 990_i64;
        assert!(map_status::success(|out, fault| {
            hew_hashmap_insert_clone_layout(
                &raw mut map,
                (&raw const extra_key).cast(),
                (&raw const extra_val).cast(),
                out,
                fault,
            )
        }));

        assert_eq!(read_u64("collection.retains_total"), Some(2));
        assert_eq!(read_u64("collection.detaches_total"), Some(2));
        assert_eq!(read_u64("collection.copied_elements_total"), Some(10));
        assert_eq!(
            read_u64("collection.copied_bytes_total"),
            Some(4 * 8 + 6 * 16)
        );
        let traversed = read_u64("collection.traversed_slots_total").expect("traversed slots");
        assert!(
            traversed >= 10,
            "traversed_slots ({traversed}) must include at least the 10 detached entries"
        );

        // C ABI reads agree with Rust reads.
        assert_eq!(read_cabi("collection.retains_total"), 2);
        assert_eq!(read_cabi("collection.detaches_total"), 2);
        assert_eq!(read_cabi("collection.copied_elements_total"), 10);
        assert_eq!(read_cabi("collection.copied_bytes_total"), 128);
        assert_eq!(
            read_cabi("collection.traversed_slots_total"),
            i64::try_from(traversed).unwrap()
        );

        // Scrape output emits Prometheus TYPE + exact sample lines without
        // perturbing any collection counter.
        let scrape = scrape_text();
        assert!(scrape
            .contains("# TYPE collection_retains_total counter\ncollection_retains_total 2\n"));
        assert!(scrape
            .contains("# TYPE collection_detaches_total counter\ncollection_detaches_total 2\n"));
        assert!(scrape.contains(
            "# TYPE collection_copied_elements_total counter\ncollection_copied_elements_total 10\n"
        ));
        assert!(scrape.contains(
            "# TYPE collection_copied_bytes_total counter\ncollection_copied_bytes_total 128\n"
        ));
        assert!(scrape.contains(&format!(
            "# TYPE collection_traversed_slots_total counter\ncollection_traversed_slots_total {traversed}\n"
        )));

        // Scraping did not increment any collection counter.
        assert_eq!(read_u64("collection.retains_total"), Some(2));
        assert_eq!(read_u64("collection.detaches_total"), Some(2));
        assert_eq!(read_u64("collection.copied_elements_total"), Some(10));
        assert_eq!(read_u64("collection.copied_bytes_total"), Some(128));
        assert_eq!(
            read_u64("collection.traversed_slots_total"),
            Some(traversed)
        );

        hew_vec_free_owned(vec);
        hew_vec_free_owned(vec_alias);
        hew_hashmap_free_layout(map);
        hew_hashmap_free_layout(map_alias);
    }

    set_hot_tier_enabled(false);
}
