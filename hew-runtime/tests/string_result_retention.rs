//! R1/R2/R3 retention measurements for deterministic, local runtime string
//! producers.
//!
//! A transferred symbol is admitted only when two live calls return distinct
//! allocations (R1), each arrives with refcount one (R2), and releasing both
//! leaves the producer/input usable for a third call (R3). A shared-refcount
//! symbol instead proves same-address aliasing, an exact +1 retain, and both
//! release orders.

use std::sync::atomic::{AtomicU32, Ordering};

use hew_cabi::string::{string_as_str, string_from_str, HewString};
use hew_runtime::bytes::{hew_bytes_decode_utf8_lossy, hew_bytes_drop, hew_bytes_from_static};
use hew_runtime::log_core::hew_log_encode_field_value;
use hew_runtime::observe::{hew_observe_scrape, hew_observe_series};
use hew_runtime::string::{hew_char_to_string, hew_string_clone, hew_string_drop};

/// Read the owner count at the offset supplied by the managed string carrier.
///
/// # Safety
///
/// `data` must point to a live header-aware Hew string allocation.
#[expect(
    clippy::cast_ptr_alignment,
    reason = "the carrier supplies the aligned AtomicU32 field offset"
)]
unsafe fn string_owner_count(data: *mut HewString) -> u32 {
    // SAFETY: the live header contains the atomic field at its declared offset.
    unsafe {
        &*data
            .cast::<u8>()
            .add(hew_cabi::string::STRING_DEBUG_REFCOUNT_OFFSET)
            .cast::<AtomicU32>()
    }
    .load(Ordering::Acquire)
}

fn assert_managed_transferred(
    symbol: &str,
    mut call: impl FnMut() -> *mut HewString,
    expected: &str,
) {
    let first = call();
    let second = call();
    assert_ne!(first, second, "{symbol}: two live results share storage");
    // SAFETY: both results are live managed owners.
    unsafe {
        assert_eq!(string_as_str(first), expected);
        assert_eq!(string_as_str(second), expected);
        hew_string_drop(first);
        hew_string_drop(second);
    }
}

/// Like [`assert_managed_transferred`], for a snapshot whose exact text
/// changes between calls: both live results must still be independent owners.
fn assert_managed_contains(symbol: &str, mut call: impl FnMut() -> *mut HewString, needle: &str) {
    let first = call();
    let second = call();
    assert_ne!(first, second, "{symbol}: two live results share storage");
    // SAFETY: both results are live managed owners.
    unsafe {
        assert!(
            string_as_str(first).contains(needle),
            "{symbol}: must remain a readable runtime snapshot"
        );
        hew_string_drop(first);
        assert!(
            string_as_str(second).contains(needle),
            "{symbol}: releasing one result disturbed its sibling"
        );
        hew_string_drop(second);
    }

    let third = call();
    // SAFETY: `third` is a fresh live owner.
    unsafe {
        assert!(string_as_str(third).contains(needle));
        hew_string_drop(third);
    }
}

#[test]
fn local_runtime_string_results_are_transferred() {
    let bytes = b"local codec";
    // SAFETY: the input slice is valid for its full length.
    let triple =
        unsafe { hew_bytes_from_static(bytes.as_ptr(), u32::try_from(bytes.len()).unwrap()) };

    assert_managed_transferred(
        "hew_bytes_decode_utf8_lossy",
        || {
            // SAFETY: `triple` owns a readable byte range for the duration of the call.
            unsafe { hew_bytes_decode_utf8_lossy(&raw const triple) }
        },
        "local codec",
    );
    assert_managed_transferred(
        "hew_char_to_string",
        // SAFETY: every i32 is accepted; this is U+1F980 CRAB.
        || unsafe { hew_char_to_string(0x1f980) },
        "🦀",
    );

    let field = string_from_str("line one\n\"quoted\"");
    assert_managed_transferred(
        "hew_log_encode_field_value",
        // SAFETY: `field` is a live managed string for every call.
        || unsafe { hew_log_encode_field_value(field) },
        "\"line one\\n\\\"quoted\\\"\"",
    );
    // SAFETY: this test holds the only owner of `field`.
    unsafe { hew_string_drop(field) };

    // SAFETY: `triple.ptr` is the one owner returned by
    // `hew_bytes_from_static`; all string conversions only borrowed it.
    unsafe { hew_bytes_drop(triple.ptr) };
}

#[test]
fn string_clone_returns_one_independently_balanced_shared_owner() {
    for drop_original_first in [true, false] {
        let original = string_from_str("shared owner");
        // SAFETY: `original` is a live header-aware string allocation.
        assert_eq!(unsafe { string_owner_count(original) }, 1);

        // SAFETY: `original` is a live header-aware string allocation.
        let clone = unsafe { hew_string_clone(original) };
        assert_eq!(clone, original, "clone must alias the same allocation");
        // SAFETY: both names alias the live allocation after the retain.
        assert_eq!(unsafe { string_owner_count(clone) }, 2);

        let (first, survivor) = if drop_original_first {
            (original, clone)
        } else {
            (clone, original)
        };
        // SAFETY: `first` owns one of the two live refcount shares.
        unsafe { hew_string_drop(first) };
        // SAFETY: `survivor` owns the remaining live share.
        assert_eq!(unsafe { string_owner_count(survivor) }, 1);
        // SAFETY: the remaining share keeps the allocation live and readable.
        assert_eq!(unsafe { string_as_str(survivor) }, "shared owner");
        // SAFETY: `survivor` is the final live refcount share.
        unsafe { hew_string_drop(survivor) };
    }
}

/// Both observe exports allocate a new header-aware string per call and keep
/// their metric state separate from the caller-owned output allocation.
/// `assert_transferred` measures exactly that R1/R2/R3 contract before the
/// compiler may promote either row to `result-retention = "transferred"`.
#[test]
fn observe_string_results_are_transferred() {
    assert_managed_contains(
        "hew_observe_scrape",
        || hew_observe_scrape(),
        "heap_live_bytes",
    );
    assert_managed_contains(
        "hew_observe_series",
        || hew_observe_series(),
        "heap.live_bytes",
    );
}

#[test]
fn vector_string_get_retains_one_share_in_either_release_order() {
    use hew_runtime::vec::{hew_vec_free, hew_vec_get_str, hew_vec_new_str, hew_vec_push_str};

    for vector_first in [true, false] {
        // SAFETY: the vector retains the inserted string. The getter and
        // vector each own one share until their respective releases.
        unsafe {
            let mut vector = hew_vec_new_str();
            let original = string_from_str("element");
            hew_vec_push_str(&raw mut vector, original);
            hew_string_drop(original);
            assert_eq!(string_owner_count(original), 1);
            let share = hew_vec_get_str(vector, 0).cast_mut();
            assert_eq!(share, original);
            assert_eq!(string_owner_count(share), 2);
            if vector_first {
                hew_vec_free(vector);
            } else {
                hew_string_drop(share);
            }
            assert_eq!(string_owner_count(original), 1);
            assert_eq!(string_as_str(original), "element");
            if vector_first {
                hew_string_drop(share);
            } else {
                hew_vec_free(vector);
            }
        }
    }
}

#[test]
fn string_updates_consume_one_owner_and_ranges_copy_their_input() {
    use hew_runtime::string::{
        hew_string_append, hew_string_clear, hew_string_get, hew_string_get_range, hew_string_push,
        hew_string_slice_range,
    };

    // SAFETY: each update takes one owner. The suffix and range input are
    // borrowed, and the test releases every remaining owner exactly once.
    unsafe {
        let source = string_from_str("café");
        let suffix = string_from_str("st");
        let updated = hew_string_append(hew_string_clone(source), suffix);
        assert_eq!(string_as_str(source), "café");
        assert_eq!(string_owner_count(source), 1);
        assert_eq!(string_owner_count(suffix), 1);
        hew_string_drop(suffix);
        assert_eq!(string_owner_count(updated), 1);
        let pushed = hew_string_push(updated, u32::from('!'));
        assert_eq!(string_owner_count(pushed), 1);
        assert_eq!(string_as_str(pushed), "cafést!");
        assert_eq!(hew_string_get(pushed, 3), i32::from(b'\xe9'));
        for range in [hew_string_get_range, hew_string_slice_range] {
            let first = range(pushed, 2, 4, false, false);
            let second = range(pushed, 2, 4, false, false);
            assert_ne!(first, second);
            for result in [first, second] {
                assert_eq!(string_owner_count(result), 1);
                assert_eq!(string_as_str(result), "fé");
                hew_string_drop(result);
            }
            assert_eq!(string_as_str(pushed), "cafést!");
        }
        let empty = hew_string_clear(hew_string_clone(pushed));
        assert!(empty.is_null());
        assert_eq!(string_owner_count(pushed), 1);
        hew_string_drop(empty);
        hew_string_drop(pushed);
        hew_string_drop(source);
    }
}

#[test]
fn string_trim_and_replace_cover_both_retained_and_fresh_results() {
    use hew_runtime::string::{hew_string_replace, hew_string_trim};

    // Retained path: unchanged exact strings share storage and bump refcount,
    // remaining valid in both release orders.
    for drop_input_first in [true, false] {
        // SAFETY: inputs are live exact-capacity managed strings released symmetrically.
        unsafe {
            let input = string_from_str("steady");
            assert_eq!(string_owner_count(input), 1);

            let trimmed = hew_string_trim(input);
            assert_eq!(trimmed, input, "unchanged trim must retain input storage");
            assert_eq!(string_owner_count(input), 2);

            let absent = string_from_str("z");
            let replacement = string_from_str("x");
            let replaced = hew_string_replace(input, absent, replacement);
            assert_eq!(
                replaced, input,
                "no-match replace must retain input storage"
            );
            assert_eq!(string_owner_count(input), 3);

            hew_string_drop(absent);
            hew_string_drop(replacement);

            if drop_input_first {
                hew_string_drop(input);
                assert_eq!(string_owner_count(trimmed), 2);
                assert_eq!(string_as_str(trimmed), "steady");
                hew_string_drop(trimmed);
                assert_eq!(string_owner_count(replaced), 1);
                assert_eq!(string_as_str(replaced), "steady");
                hew_string_drop(replaced);
            } else {
                hew_string_drop(trimmed);
                hew_string_drop(replaced);
                assert_eq!(string_owner_count(input), 1);
                assert_eq!(string_as_str(input), "steady");
                hew_string_drop(input);
            }
        }
    }

    // Fresh path: modified outputs allocate distinct sole-owned storage (rc == 1).
    // SAFETY: each handle is live and released once.
    unsafe {
        let padded = string_from_str("  steady  ");
        let trimmed = hew_string_trim(padded);
        assert_ne!(
            trimmed, padded,
            "trimmed result must allocate fresh storage"
        );
        assert_eq!(string_owner_count(padded), 1);
        assert_eq!(string_owner_count(trimmed), 1);
        assert_eq!(string_as_str(trimmed), "steady");
        hew_string_drop(padded);
        hew_string_drop(trimmed);

        let source = string_from_str("a-b-a");
        let old = string_from_str("a");
        let new = string_from_str("c");
        let replaced = hew_string_replace(source, old, new);
        assert_ne!(
            replaced, source,
            "changed replace must allocate fresh storage"
        );
        assert_eq!(string_owner_count(source), 1);
        assert_eq!(string_owner_count(replaced), 1);
        assert_eq!(string_as_str(replaced), "c-b-c");
        hew_string_drop(source);
        hew_string_drop(old);
        hew_string_drop(new);
        hew_string_drop(replaced);
    }
}

#[test]
fn vec_join_str_covers_both_retained_singleton_and_fresh_multi_element_results() {
    use hew_runtime::string::hew_vec_join_str;
    use hew_runtime::vec::{hew_vec_free, hew_vec_new_str, hew_vec_push_str};

    // Retained singleton path: joining a single exact string retains that
    // element and stays valid regardless of whether the vector or joined
    // string drops first.
    for free_vec_first in [true, false] {
        // SAFETY: vector and strings are live managed handles released symmetrically.
        unsafe {
            let mut vec = hew_vec_new_str();
            let elem = string_from_str("solo");
            let sep = string_from_str(",");
            hew_vec_push_str(&raw mut vec, elem);
            hew_string_drop(elem);
            assert_eq!(string_owner_count(elem), 1);

            let joined = hew_vec_join_str(vec, sep);
            assert_eq!(
                joined, elem,
                "singleton exact join must retain its sole element"
            );
            assert_eq!(string_owner_count(joined), 2);
            hew_string_drop(sep);

            if free_vec_first {
                hew_vec_free(vec);
                assert_eq!(string_owner_count(joined), 1);
                assert_eq!(string_as_str(joined), "solo");
                hew_string_drop(joined);
            } else {
                hew_string_drop(joined);
                assert_eq!(string_owner_count(elem), 1);
                assert_eq!(string_as_str(elem), "solo");
                hew_vec_free(vec);
            }
        }
    }

    // Fresh multi-element path: joining multiple elements allocates a new
    // sole-owned string (rc == 1) distinct from every element.
    // SAFETY: vector and strings are live managed handles released symmetrically.
    unsafe {
        let mut vec = hew_vec_new_str();
        let first = string_from_str("alpha");
        let second = string_from_str("beta");
        let sep = string_from_str("-");
        hew_vec_push_str(&raw mut vec, first);
        hew_vec_push_str(&raw mut vec, second);
        let joined = hew_vec_join_str(vec, sep);
        assert_ne!(joined, first);
        assert_ne!(joined, second);
        assert_eq!(string_owner_count(joined), 1);
        assert_eq!(string_as_str(joined), "alpha-beta");
        hew_string_drop(first);
        hew_string_drop(second);
        hew_string_drop(sep);
        hew_vec_free(vec);
        hew_string_drop(joined);
    }
}

#[test]
fn vec_clone_and_clone_owned_retain_shared_backing_and_detach_on_write() {
    use hew_runtime::vec::{
        hew_vec_clone, hew_vec_clone_owned, hew_vec_free, hew_vec_free_owned, hew_vec_get_i64,
        hew_vec_len, hew_vec_new_i64, hew_vec_push_i64,
    };

    for free_original_first in [true, false] {
        // SAFETY: each vector handle is owned and released symmetrically.
        unsafe {
            let mut original = hew_vec_new_i64();
            hew_vec_push_i64(&raw mut original, 10);
            hew_vec_push_i64(&raw mut original, 20);
            assert_eq!((*original).owners.load(Ordering::Acquire), 1);

            let shared = hew_vec_clone(original);
            assert_eq!(shared, original, "hew_vec_clone must retain shared backing");
            assert_eq!((*original).owners.load(Ordering::Acquire), 2);

            let owned_alias = hew_vec_clone_owned(original);
            assert_eq!(
                owned_alias, original,
                "hew_vec_clone_owned must retain shared backing"
            );
            assert_eq!((*original).owners.load(Ordering::Acquire), 3);

            // Mutating one alias detaches into a freshly allocated sole-owned backing.
            let mut detached = owned_alias;
            hew_vec_push_i64(&raw mut detached, 30);
            assert_ne!(
                detached, original,
                "writing a shared clone must detach into fresh storage"
            );
            assert_eq!((*detached).owners.load(Ordering::Acquire), 1);
            assert_eq!((*original).owners.load(Ordering::Acquire), 2);
            assert_eq!(hew_vec_len(detached), 3);
            assert_eq!(hew_vec_get_i64(detached, 2), 30);
            assert_eq!(hew_vec_len(original), 2);
            hew_vec_free_owned(detached);

            if free_original_first {
                hew_vec_free(original);
                assert_eq!((*shared).owners.load(Ordering::Acquire), 1);
                assert_eq!(hew_vec_get_i64(shared, 1), 20);
                hew_vec_free(shared);
            } else {
                hew_vec_free(shared);
                assert_eq!((*original).owners.load(Ordering::Acquire), 1);
                assert_eq!(hew_vec_get_i64(original, 1), 20);
                hew_vec_free(original);
            }
        }
    }
}
