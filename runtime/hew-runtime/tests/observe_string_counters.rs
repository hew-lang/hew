//! Isolated process test for `string.copied_bytes_total` and
//! `string.retains_total` accounting.
//!
//! Running in its own integration-test binary guarantees no concurrent string
//! test mutates `HEAP_COUNTERS` while exact copied-byte totals are asserted.

use core::ptr;
use hew_cabi::string::{string_as_str, string_from_str, string_release, HewString};
use hew_runtime::{
    observe::{read_u64, set_hot_tier_enabled},
    owned_value_budget::{with_value_owner, ValueOwner},
    string::{
        hew_string_append, hew_string_append_bool_checked, hew_string_append_f64_checked,
        hew_string_append_i64_checked, hew_string_append_literal_checked,
        hew_string_append_u64_checked, hew_string_clone, hew_string_concat, hew_string_drop,
        hew_string_push, hew_string_push_checked, hew_string_trim, hew_vec_join_str,
    },
    vec::{hew_vec_free, hew_vec_new_str, hew_vec_push_str},
};

fn copied_total() -> u64 {
    read_u64("string.copied_bytes_total").expect("hot tier enabled")
}

fn retains_total() -> u64 {
    read_u64("string.retains_total").expect("hot tier enabled")
}

/// An explicit copy and a no-op trim share the text. The empty string has no
/// owner to count, and releasing a copy counts nothing.
///
/// # Safety
///
/// `text` must be a live managed string of exact capacity.
unsafe fn assert_sharing_counts_retains(text: *const HewString) {
    let before = retains_total();
    // SAFETY: the caller lends a live string and each copy is released once.
    unsafe {
        assert!(hew_string_clone(ptr::null()).is_null());
        let copy = hew_string_clone(text);
        let trimmed = hew_string_trim(text);
        assert_eq!((copy.cast_const(), trimmed.cast_const()), (text, text));
        assert_eq!(retains_total() - before, 2);
        hew_string_drop(copy);
        hew_string_drop(trimmed);
    }
    assert_eq!(retains_total() - before, 2);

    // SAFETY: the vector is owned here and the joined copy is released once.
    unsafe {
        let mut parts = hew_vec_new_str();
        hew_vec_push_str(&raw mut parts, text);
        let before = retains_total();
        let joined = hew_vec_join_str(parts, ptr::null());
        assert_eq!(joined.cast_const(), text);
        assert_eq!(retains_total() - before, 1, "a lone part joins to itself");
        hew_string_drop(joined);
        hew_vec_free(parts);
    }
}

#[test]
fn string_copy_counter_excludes_retained_concat_and_counts_formatted_appends() {
    set_hot_tier_enabled(true);
    assert_eq!(copied_total(), 0);

    // SAFETY: all managed string handles are live and released symmetrically
    // inside this isolated test process.
    unsafe {
        let exact = string_from_str("hello");
        let empty = ptr::null();

        // Concatenating with an empty operand retains an exact string with no
        // UTF-8 payload copy -> 0 bytes charged.
        let r_right = hew_string_concat(exact, empty);
        assert_eq!(r_right, exact);
        assert_eq!(
            copied_total(),
            0,
            "retained right-empty concat copies 0 bytes"
        );

        let r_left = hew_string_concat(empty, exact);
        assert_eq!(r_left, exact);
        assert_eq!(
            copied_total(),
            0,
            "retained left-empty concat copies 0 bytes"
        );

        let r_both_empty = hew_string_concat(empty, empty);
        assert!(r_both_empty.is_null());
        assert_eq!(retains_total(), 2, "one owner per shared operand");

        assert_sharing_counts_retains(exact);
        assert_eq!(copied_total(), 0, "empty+empty concat copies 0 bytes");

        hew_string_drop(r_right);
        hew_string_drop(r_left);

        // Real concatenation allocates and copies both operands.
        let world = string_from_str(" world");
        let joined = hew_string_concat(exact, world);
        assert_ne!(joined, exact);
        assert_ne!(joined, world);
        assert_eq!(string_as_str(joined), "hello world");
        assert_eq!(copied_total(), 11, "real concat charges full copied length");
        hew_string_drop(joined);
        hew_string_drop(world);
        hew_string_drop(exact);

        // Formatted appends record exact copied UTF-8 bytes, including prefix
        // bytes on growth/detach and only newly appended bytes within spare
        // unique capacity.
        let mut status = -1;
        let base = copied_total();

        // Start from null -> literal "n=" (2 bytes, exact initial allocation, cap = 2).
        let mut acc =
            hew_string_append_literal_checked(ptr::null_mut(), b"n=".as_ptr(), 2, &raw mut status);
        assert_eq!(status, 0);
        assert_eq!(copied_total() - base, 2);

        // Empty literal appends copy 0 bytes.
        acc = hew_string_append_literal_checked(acc, b"".as_ptr(), 0, &raw mut status);
        assert_eq!(status, 0);
        assert_eq!(copied_total() - base, 2);

        // Append i64 "-42" (3 bytes): cap grows from 2 to 8, charging old
        // prefix (2) + added (3) = 5 bytes -> running delta 7.
        acc = hew_string_append_i64_checked(acc, -42, &raw mut status);
        assert_eq!(status, 0);
        assert_eq!(copied_total() - base, 7);

        // Append u64 "7" (1 byte): fits in spare capacity (len 5 -> 6 <= 8),
        // charging only added (1) -> running delta 8.
        acc = hew_string_append_u64_checked(acc, 7, &raw mut status);
        assert_eq!(status, 0);
        assert_eq!(copied_total() - base, 8);

        // Append f64 "1.5" (3 bytes): cap grows from 8 to 16, charging old
        // prefix (6) + added (3) = 9 bytes -> running delta 17.
        acc = hew_string_append_f64_checked(acc, 1.5, &raw mut status);
        assert_eq!(status, 0);
        assert_eq!(copied_total() - base, 17);

        // Append bool "true" (4 bytes): fits in spare capacity (len 9 -> 13 <= 16),
        // charging only added (4) -> running delta 21.
        acc = hew_string_append_bool_checked(acc, 1, &raw mut status);
        assert_eq!(status, 0);
        assert_eq!(copied_total() - base, 21);

        // Push checked '!' (1 byte): fits in spare capacity (len 13 -> 14 <= 16),
        // charging only added (1) -> running delta 22.
        acc = hew_string_push_checked(acc, u32::from('!'), &raw mut status);
        assert_eq!(status, 0);
        assert_eq!(copied_total() - base, 22);
        assert_eq!(string_as_str(acc), "n=-4271.5true!");

        // Concatenating an over-allocated string (len 14, cap 16) with empty
        // compacts into a fresh exact allocation, copying all 14 bytes.
        let before_compact = copied_total();
        let compacted = hew_string_concat(acc, empty);
        assert_ne!(compacted, acc);
        assert_eq!(string_as_str(compacted), "n=-4271.5true!");
        assert_eq!(
            copied_total() - before_compact,
            14,
            "compacting concat with empty operand must charge copied bytes"
        );
        hew_string_drop(compacted);

        // Unchecked append and push also record copied bytes (len 14 -> 15 -> 16,
        // still within cap 16).
        let before_unchecked = copied_total();
        let dot = string_from_str(".");
        acc = hew_string_append(acc, dot);
        acc = hew_string_push(acc, u32::from('?'));
        assert_eq!(copied_total() - before_unchecked, 2);
        assert_eq!(string_as_str(acc), "n=-4271.5true!.?");
        string_release(dot);

        // Budget refusal on a checked append charges 0 bytes.
        let exhausted = ValueOwner::new(Some(0));
        with_value_owner(&Some(exhausted), || {
            let before_refused = copied_total();
            let refused = hew_string_append_literal_checked(
                ptr::null_mut(),
                b"overflow".as_ptr(),
                8,
                &raw mut status,
            );
            assert!(refused.is_null());
            assert_eq!(status, hew_cabi::managed::HEAP_EXCEEDED);
            assert_eq!(
                copied_total() - before_refused,
                0,
                "refused append must not charge copied bytes"
            );
        });

        hew_string_drop(acc);
    }

    set_hot_tier_enabled(false);
}
