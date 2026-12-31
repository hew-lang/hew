use super::{
    cstring_copy_release, cstring_from_string_copy, string_as_bytes, string_as_str, string_concat,
    string_from_cstr_copy, string_from_str, string_from_utf8, string_release, string_retain,
    string_scalar_at, string_scalar_len, string_to_cstring, StringFromCStrError,
};
use std::ffi::CString;

#[test]
fn fallible_string_copy_preserves_unicode_and_empty_representation() {
    assert!(super::string_try_from_str("").unwrap().is_null());
    assert!(super::try_allocation_size(usize::MAX, true).is_none());
    assert!(super::try_allocation_size(usize::MAX, false).is_none());
    let value = super::string_try_from_str("é中🦊").unwrap();
    // SAFETY: the fallible constructor returned one live owner.
    unsafe {
        assert_eq!(string_as_str(value), "é中🦊");
        assert_eq!(string_scalar_len(value), 3);
        string_release(value);
    }
}

#[test]
fn embedded_nul_round_trips_through_managed_string() {
    let value = string_from_str("a\0b");

    // SAFETY: `value` is a live managed string for the duration of the borrows.
    unsafe {
        assert_eq!(string_as_bytes(value), b"a\0b");
        assert_eq!(string_as_str(value), "a\0b");
        string_release(value);
    }
}

#[test]
fn empty_string_uses_the_canonical_null_handle() {
    let value = string_from_str("");

    assert!(value.is_null());
    // SAFETY: null is the canonical live representation of the empty string.
    unsafe {
        assert_eq!(string_as_bytes(value), b"");
        assert_eq!(string_as_str(value), "");
        assert!(string_retain(value).is_null());
        string_release(value);
    }
}

#[test]
fn retained_handle_survives_releasing_the_original_owner() {
    let value = string_from_str("é\0中");
    // SAFETY: `value` is a live managed string owner.
    let retained = unsafe { string_retain(value) };
    // SAFETY: the first release leaves the retained owner live.
    unsafe { string_release(value) };

    // SAFETY: `retained` remains a live owner until the final release below.
    unsafe {
        assert_eq!(string_as_str(retained), "é\0中");
        string_release(retained);
    }
}

#[test]
fn invalid_utf8_is_rejected_without_creating_a_managed_value() {
    let error = string_from_utf8(&[0xf0, 0x28, 0x8c, 0x28])
        .expect_err("malformed UTF-8 must not enter the managed string carrier");

    assert_eq!(error.valid_up_to(), 0);
}

#[test]
fn foreign_cstr_is_validated_and_copied_into_managed_storage() {
    let input = CString::new("héllo").unwrap();
    // SAFETY: `input` is a live NUL-terminated C string for this call.
    let value = unsafe { string_from_cstr_copy(input.as_ptr()) }.unwrap();

    // SAFETY: `value` is a live managed string until the release below.
    unsafe {
        assert_eq!(string_as_str(value), "héllo");
        string_release(value);
    }
}

#[test]
fn invalid_foreign_cstr_utf8_is_rejected() {
    let input = [0xff_u8, 0];
    // SAFETY: `input` is NUL-terminated and readable for this call.
    let error = unsafe { string_from_cstr_copy(input.as_ptr().cast()) }
        .expect_err("invalid foreign UTF-8 must not enter managed storage");

    assert_eq!(error, StringFromCStrError::InvalidUtf8);
}

#[test]
fn embedded_nul_cannot_be_silently_narrowed_to_a_cstr() {
    let value = string_from_str("a\0b");
    // SAFETY: `value` is a live managed string.
    let result = unsafe { cstring_from_string_copy(value) };

    assert!(result.is_err());
    // SAFETY: `value` remains owned by this test after the failed conversion.
    unsafe { string_release(value) };
}

#[test]
fn explicit_cstr_copy_uses_its_own_allocator_pair() {
    let value = string_from_str("café");
    // SAFETY: `value` is live and contains no embedded NUL.
    let cstr = unsafe { cstring_from_string_copy(value) }.unwrap();

    // SAFETY: the returned pointer remains live until `cstring_copy_release`.
    unsafe {
        assert_eq!(std::ffi::CStr::from_ptr(cstr).to_bytes(), "café".as_bytes());
        cstring_copy_release(cstr);
        string_release(value);
    }
}

#[test]
fn rust_cstring_copy_has_independent_lifetime_and_rejects_nul() {
    let value = string_from_str("é中🙂");
    // SAFETY: the managed source remains live until copying finishes.
    unsafe {
        let foreign = string_to_cstring(value).unwrap();
        string_release(value);
        assert_eq!(foreign.to_str().unwrap(), "é中🙂");
        drop(foreign);
        let empty = string_to_cstring(core::ptr::null()).unwrap();
        assert_eq!(empty.as_bytes_with_nul(), &[0]);
        let nul = string_from_str("a\0b");
        assert_eq!(
            string_to_cstring(nul),
            Err(super::StringToCStrError::InteriorNul)
        );
        assert_eq!(string_as_str(nul), "a\0b");
        string_release(nul);
    }
}

#[test]
fn concat_copies_both_operands_into_one_exact_string() {
    let left = string_from_str("ab");
    // Long enough to need the scalar index, with multibyte scalars on both
    // sides of the index stride.
    let right = string_from_str(&"é中".repeat(24));
    // SAFETY: every handle is live until its release below.
    unsafe {
        let joined = string_concat(left, right);
        let expected = format!("ab{}", "é中".repeat(24));
        assert_eq!(string_as_str(joined), expected);
        assert_eq!(string_scalar_len(joined), expected.chars().count());
        for (index, scalar) in expected.chars().enumerate() {
            assert_eq!(string_scalar_at(joined, index), Some(scalar));
        }
        assert_eq!(string_as_str(left), "ab");
        let left_only = string_concat(left, core::ptr::null());
        assert_eq!(left_only, left, "empty right retains left in O(1)");
        let right_only = string_concat(core::ptr::null(), right);
        assert_eq!(right_only, right, "empty left retains right in O(1)");
        let nonnull_empty = super::string_from_str_nonnull("");
        assert!(string_concat(nonnull_empty, core::ptr::null()).is_null());
        assert!(string_concat(core::ptr::null(), nonnull_empty).is_null());
        let left_with_empty = string_concat(left, nonnull_empty);
        assert_eq!(left_with_empty, left);
        assert!(string_concat(core::ptr::null(), core::ptr::null()).is_null());
        // Releasing original owners leaves retained concat results intact.
        string_release(left);
        string_release(right);
        assert_eq!(string_as_str(left_only), "ab");
        assert_eq!(string_as_str(left_with_empty), "ab");
        assert_eq!(string_as_str(right_only), "é中".repeat(24));
        string_release(nonnull_empty);
        string_release(left_with_empty);
        string_release(left_only);
        string_release(right_only);
        string_release(joined);
    }
}

#[test]
fn indexed_strings_resolve_full_and_partial_ascii_groups() {
    let text = format!("é{}雪{}", "a\0".repeat(35), "b".repeat(70));
    for count in [32, 40, 64, 68, 72, 96, 128, 142] {
        let prefix: String = text.chars().take(count).collect();
        let value = string_from_str(&prefix);
        // SAFETY: the prefix owns its string until the release below.
        unsafe {
            for (index, (offset, scalar)) in prefix.char_indices().enumerate() {
                assert_eq!(super::string_scalar_byte_offset(value, index), Some(offset));
                assert_eq!(string_scalar_at(value, index), Some(scalar));
            }
            assert_eq!(
                super::string_scalar_byte_offset(value, count),
                Some(prefix.len())
            );
            assert_eq!(super::string_scalar_byte_offset(value, count + 1), None);
            string_release(value);
        }
    }
}

#[test]
fn immortal_literals_are_never_counted_freed_or_mutated() {
    use super::{
        string_append_str, string_is_immortal, HewString, HewStringHeader, STRING_IMMORTAL_REFCOUNT,
    };
    use core::sync::atomic::{AtomicU32, Ordering};

    #[repr(C)]
    struct Literal {
        header: HewStringHeader,
        bytes: [u8; 5],
    }
    static LITERAL: Literal = Literal {
        header: HewStringHeader {
            byte_len: 5,
            capacity: 5,
            scalar_len: 5,
            rc: AtomicU32::new(STRING_IMMORTAL_REFCOUNT),
        },
        bytes: *b"hello",
    };
    let literal = core::ptr::from_ref(&LITERAL).cast::<HewString>().cast_mut();
    // SAFETY: the static has the managed layout and outlives every handle.
    unsafe {
        assert!(string_is_immortal(literal));
        assert_eq!(string_as_str(literal), "hello");
        assert_eq!(string_retain(literal), literal);
        string_release(literal);
        string_release(literal);
        assert_eq!(
            LITERAL.header.rc.load(Ordering::Relaxed),
            STRING_IMMORTAL_REFCOUNT
        );
        let appended = string_append_str(literal, " world");
        assert_ne!(appended, literal);
        assert!(!string_is_immortal(appended));
        assert_eq!(string_as_str(appended), "hello world");
        assert_eq!(string_as_str(literal), "hello");
        string_release(appended);
    }
}

#[test]
fn bool_strings_are_immortal_and_stable() {
    use super::{string_append_str, string_from_bool, string_is_immortal};

    let t1 = string_from_bool(true);
    let t2 = string_from_bool(true);
    let f1 = string_from_bool(false);
    let f2 = string_from_bool(false);
    assert_eq!(t1, t2);
    assert_eq!(f1, f2);
    assert_ne!(t1, f1);

    // SAFETY: static immortal handles outlive every retain/release/read.
    unsafe {
        assert!(string_is_immortal(t1));
        assert!(string_is_immortal(f1));
        assert_eq!(string_as_str(t1), "true");
        assert_eq!(string_as_str(f1), "false");
        assert_eq!(string_scalar_len(t1), 4);
        assert_eq!(string_scalar_len(f1), 5);
        assert_eq!(string_retain(t1), t1);
        assert_eq!(string_retain(f1), f1);
        string_release(t1);
        string_release(t1);
        string_release(f1);
        string_release(f1);
        let grown = string_append_str(t1, "!");
        assert_ne!(grown, t1);
        assert!(!string_is_immortal(grown));
        assert_eq!(string_as_str(grown), "true!");
        assert_eq!(string_as_str(t1), "true");
        string_release(grown);
    }
}

#[test]
fn single_ascii_strings_are_immortal_and_stable() {
    use super::{
        string_append_str, string_from_str_nonnull, string_is_immortal, string_join, string_shared,
        string_try_from_str, string_try_pad, string_try_repeat,
    };

    // SAFETY: static immortal handles outlive every retain, release, and read.
    unsafe {
        for byte in 0u8..128 {
            let text = [byte];
            let s = core::str::from_utf8(&text).unwrap();
            let direct = string_shared(&[byte]).unwrap();
            let from_str = string_from_str(s);
            let from_nonnull = string_from_str_nonnull(s);
            let from_try = string_try_from_str(s).unwrap();
            let from_append = string_append_str(core::ptr::null_mut(), s);
            let from_join = string_join(
                &[core::ptr::null(), from_str, core::ptr::null()],
                core::ptr::null(),
            );
            for left in [false, true] {
                let padded = string_try_pad(core::ptr::null(), 1, byte.into(), left);
                assert_eq!(padded, Some(direct));
            }
            assert_eq!(string_try_repeat(direct, 1), Some(direct));
            assert_eq!(from_str, direct);
            assert_eq!(from_nonnull, direct);
            assert_eq!(from_try, direct);
            assert_eq!(from_append, direct);
            assert_eq!(from_join, direct);
            assert!(string_is_immortal(direct));
            assert_eq!(string_as_bytes(direct), &text);
            assert_eq!(string_scalar_len(direct), 1);
            assert_eq!(string_retain(direct), direct);
            string_release(direct);
            string_release(direct);
        }

        // Joining two empty strings with a 1-byte ASCII separator is immortal.
        let comma = string_from_str(",");
        let joined_sep = string_join(&[core::ptr::null(), core::ptr::null()], comma);
        assert_eq!(joined_sep, comma);
        assert!(string_is_immortal(joined_sep));

        // Appending onto an immortal 1-ASCII string detaches into a counted copy.
        let a = string_from_str("a");
        let grown = string_append_str(a, "b");
        assert_ne!(grown, a);
        assert!(!string_is_immortal(grown));
        assert_eq!(string_as_str(grown), "ab");
        assert_eq!(string_as_str(a), "a");
        string_release(grown);

        // Multi-byte single scalars remain ordinary heap-allocated strings.
        for non_ascii in ["é", "🌍"] {
            let owned = string_from_str(non_ascii);
            assert!(!string_is_immortal(owned));
            assert_eq!(string_as_str(owned), non_ascii);
            string_release(owned);
        }
    }
}

#[test]
fn string_join_handles_empty_single_and_multibyte_parts() {
    use super::string_join;

    // SAFETY: all handles remain live until explicitly released below.
    unsafe {
        let sep = string_from_str("—");
        assert!(string_join(&[], sep).is_null());
        assert!(string_join(&[core::ptr::null()], sep).is_null());
        assert!(string_join(&[core::ptr::null(), core::ptr::null()], core::ptr::null()).is_null());

        let only = string_from_str("solo");
        let joined_single = string_join(&[only], sep);
        assert_eq!(joined_single, only, "single-element join retains in O(1)");
        string_release(only);
        assert_eq!(string_as_str(joined_single), "solo");
        string_release(joined_single);

        let a = string_from_str("a\0é");
        let b = string_from_str(&"中🦊".repeat(20));
        let parts = [a.cast_const(), core::ptr::null(), b.cast_const()];
        let joined = string_join(&parts, sep);
        let expected = format!("a\0é——{}", "中🦊".repeat(20));
        assert_eq!(string_as_str(joined), expected);
        assert_eq!(string_scalar_len(joined), expected.chars().count());
        for (idx, ch) in expected.chars().enumerate() {
            assert_eq!(string_scalar_at(joined, idx), Some(ch));
        }

        string_release(joined);
        string_release(a);
        string_release(b);
        string_release(sep);
    }
}

#[test]
fn excess_capacity_strings_compact_instead_of_retaining_slack() {
    use super::{
        string_append_str, string_is_immortal_or_exact, string_join, string_payload_capacity,
    };

    // SAFETY: every handle is owned and released once below.
    unsafe {
        let slack = string_append_str(string_from_str("a"), "b");
        assert_eq!(string_as_str(slack), "ab");
        assert!(string_payload_capacity(slack) > 2);
        assert!(!string_is_immortal_or_exact(slack));

        let c_right = string_concat(slack, core::ptr::null());
        let c_left = string_concat(core::ptr::null(), slack);
        let j_single = string_join(&[slack.cast_const()], core::ptr::null());
        for compacted in [c_right, c_left, j_single] {
            assert_ne!(compacted, slack);
            assert_eq!(string_as_str(compacted), "ab");
            assert_eq!(string_payload_capacity(compacted), 2);
            assert!(string_is_immortal_or_exact(compacted));
            string_release(compacted);
        }
        string_release(slack);
    }
}

#[test]
fn string_from_utf8_handles_ascii_nul_non_ascii_and_invalid_bytes() {
    use super::{string_is_ascii, string_is_immortal};

    // SAFETY: every non-null handle created below is released once.
    unsafe {
        let empty = string_from_utf8(b"").unwrap();
        assert!(empty.is_null());
        assert!(string_is_ascii(empty));

        let one = string_from_utf8(b"x").unwrap();
        assert!(string_is_immortal(one));
        assert!(string_is_ascii(one));
        assert_eq!(string_as_str(one), "x");

        let one_nul = string_from_utf8(b"\0").unwrap();
        assert!(string_is_immortal(one_nul));
        assert!(string_is_ascii(one_nul));
        assert_eq!(string_as_bytes(one_nul), b"\0");

        let ascii_nul = string_from_utf8(b"hello\0world").unwrap();
        assert!(string_is_ascii(ascii_nul));
        assert_eq!(string_as_bytes(ascii_nul), b"hello\0world");
        assert_eq!(string_scalar_len(ascii_nul), 11);
        string_release(ascii_nul);

        let non_ascii_text = format!("a\0é{}", "中🦊".repeat(25));
        let non_ascii = string_from_utf8(non_ascii_text.as_bytes()).unwrap();
        assert!(!string_is_ascii(non_ascii));
        assert_eq!(string_as_str(non_ascii), non_ascii_text);
        assert_eq!(string_scalar_len(non_ascii), non_ascii_text.chars().count());
        for (i, ch) in non_ascii_text.chars().enumerate() {
            assert_eq!(string_scalar_at(non_ascii, i), Some(ch));
        }
        string_release(non_ascii);

        // Invalid UTF-8 reports exact std::str::Utf8Error positions.
        let actual = string_from_utf8(b"abc\xffdef").unwrap_err();
        assert_eq!(actual.valid_up_to(), 3);
        assert_eq!(actual.error_len(), Some(1));

        let actual_trunc = string_from_utf8(b"abc\xe2\x82").unwrap_err();
        assert_eq!(actual_trunc.valid_up_to(), 3);
        assert_eq!(actual_trunc.error_len(), None);
    }
}

#[test]
fn string_append_transitions_ascii_to_indexed_layout_cleanly() {
    use super::{string_append_str, string_is_ascii};

    // SAFETY: each uniquely owned handle is transferred into append and released at the end.
    unsafe {
        let mut s = string_from_str("hello");
        assert!(string_is_ascii(s));
        // Grow ASCII in place.
        s = string_append_str(s, ", world!");
        assert!(string_is_ascii(s));
        assert_eq!(string_as_str(s), "hello, world!");
        // Transition from non-indexed ASCII layout to indexed non-ASCII layout.
        s = string_append_str(s, " 🌍");
        assert!(!string_is_ascii(s));
        assert_eq!(string_as_str(s), "hello, world! 🌍");
        assert_eq!(string_scalar_at(s, 14), Some('🌍'));
        // Grow indexed non-ASCII layout across multiple index strides.
        let tail = "é中🦊".repeat(24);
        s = string_append_str(s, &tail);
        let expected = format!("hello, world! 🌍{tail}");
        assert_eq!(string_as_str(s), expected);
        assert_eq!(string_scalar_len(s), expected.chars().count());
        for (i, ch) in expected.chars().enumerate() {
            assert_eq!(string_scalar_at(s, i), Some(ch));
        }
        string_release(s);
    }
}
