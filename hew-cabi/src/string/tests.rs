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
        assert_eq!(string_as_str(left_only), "ab");
        assert_ne!(left_only, left, "the result is a fresh owner");
        assert!(string_concat(core::ptr::null(), core::ptr::null()).is_null());
        string_release(left_only);
        string_release(joined);
        string_release(right);
        string_release(left);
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
