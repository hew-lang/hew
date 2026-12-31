//! The runtime's text functions against Rust's own `str`, on generated text.
#![cfg(not(target_arch = "wasm32"))]
#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "every handle passed below is live, and each result is released once"
)]

use hew_cabi::string::{string_as_bytes, string_from_str, string_from_str_nonnull, HewString};
use hew_runtime::bytes::hew_bytes_drop;
use hew_runtime::string::*;
use hew_runtime::vec::{
    hew_vec_free, hew_vec_get_str, hew_vec_len, hew_vec_new_str, hew_vec_push_str, HewVec,
};
use proptest::collection::vec;
use proptest::prelude::*;
use proptest::sample::{select, Index};
use std::ptr::null;

/// Characters that text functions treat differently: letters whose case
/// mapping grows, white space, line ends, NUL, digits and every UTF-8 width.
/// There are few, so that generated texts often contain each other.
const CHARS: &[char] = &[
    'a', 'a', 'b', 'B', '7', ' ', '\n', '\r', '\0', 'é', 'ß', 'İ', '\u{3000}', '日', '🙂',
];

fn character() -> impl Strategy<Value = char> {
    prop_oneof![9 => select(CHARS), 1 => any::<char>()]
}

fn text_of(length: std::ops::Range<usize>) -> impl Strategy<Value = String> {
    vec(character(), length).prop_map(String::from_iter)
}

/// How a text is stored. Equal texts must behave alike in either form.
#[derive(Debug, Clone)]
enum Text {
    /// Exactly as long as its text, or null when that is empty.
    Exact(String),
    /// Grown a character at a time, so with spare room, or a live allocation
    /// of no text when that is empty.
    Grown(String),
}

/// Text of up to a few index strides.
fn text() -> impl Strategy<Value = Text> {
    let content = prop_oneof![3 => text_of(0..12), 1 => text_of(0..200), 1 => "[ab ]{0,80}"];
    (content, any::<bool>()).prop_map(|(content, grown)| {
        if grown {
            Text::Grown(content)
        } else {
            Text::Exact(content)
        }
    })
}

/// A text with one that is probably somewhere in it.
fn text_and_part() -> impl Strategy<Value = (Text, Text)> {
    (text(), text(), any::<Index>(), 0..4_usize, any::<bool>()).prop_map(
        |(whole, other, at, length, inside)| {
            let chars: Vec<char> = whole.as_str().chars().collect();
            let start = at.index(chars.len() + 1);
            let end = (start + length).min(chars.len());
            let part = if inside {
                Text::Exact(chars[start..end].iter().collect())
            } else {
                other
            };
            (whole, part)
        },
    )
}

impl Text {
    fn as_str(&self) -> &str {
        let (Self::Exact(text) | Self::Grown(text)) = self;
        text
    }

    fn handle(&self) -> Handle {
        let raw = match self {
            Self::Exact(text) => string_from_str(text),
            Self::Grown(text) => text
                .chars()
                .fold(string_from_str_nonnull(""), |grown, next| unsafe {
                    hew_string_push(grown, u32::from(next))
                }),
        };
        Handle {
            raw,
            text: self.as_str().to_owned(),
        }
    }
}

/// An owned handle and the text it must hold from now until it is released.
struct Handle {
    raw: *mut HewString,
    text: String,
}

impl Handle {
    fn get(&self) -> *const HewString {
        self.raw
    }

    fn share(&self) -> *mut HewString {
        unsafe { hew_string_clone(self.raw) }
    }
}

impl Drop for Handle {
    fn drop(&mut self) {
        if !std::thread::panicking() {
            assert_holds(self.raw, &self.text);
        }
        unsafe { hew_string_drop(self.raw) };
    }
}

fn int(value: usize) -> i64 {
    i64::try_from(value).unwrap()
}

/// `raw` holds exactly `expected`, with a scalar count and index to match.
#[track_caller]
fn assert_holds(raw: *const HewString, expected: &str) {
    unsafe {
        assert_eq!(
            String::from_utf8_lossy(string_as_bytes(raw)),
            String::from_utf8_lossy(expected.as_bytes())
        );
        assert_eq!(hew_string_length(raw), int(expected.chars().count()));
        for (index, scalar) in expected.chars().enumerate() {
            assert_eq!(hew_string_get(raw, int(index)), scalar as i32, "at {index}");
        }
    }
}

/// Check a result against `expected` and release it.
#[track_caller]
fn assert_gives(raw: *mut HewString, expected: &str) {
    assert_holds(raw, expected);
    unsafe { hew_string_drop(raw) };
}

/// Check a vector of strings against `expected` and release it.
#[track_caller]
fn assert_lists<'a>(list: *mut HewVec, expected: impl Iterator<Item = &'a str>) {
    unsafe {
        let mut length = 0;
        for part in expected {
            assert!(length < hew_vec_len(list), "no part {length}, {part:?}");
            assert_gives(hew_vec_get_str(list, length).cast_mut(), part);
            length += 1;
        }
        assert_eq!(hew_vec_len(list), length);
        hew_vec_free(list);
    }
}

/// The scalar offset of the byte offset `at`, or -1.
fn scalar_offset(text: &str, at: Option<usize>) -> i64 {
    at.map_or(-1, |at| int(text[..at].chars().count()))
}

/// The scalars that a range selects, or `None` if any bound lies outside.
fn selected(text: &str, start: i64, end: i64) -> Option<String> {
    let chars: Vec<char> = text.chars().collect();
    let bounds = usize::try_from(start).ok()?..usize::try_from(end).ok()?;
    Some(chars.get(bounds)?.iter().collect())
}

/// Run a checked call that no budget limits, so it must succeed.
#[track_caller]
fn accepted(call: impl FnOnce(*mut i32) -> *mut HewString) -> *mut HewString {
    let mut status = -1;
    let result = call(&raw mut status);
    assert_eq!(status, 0);
    result
}

proptest! {
    #[test]
    fn a_text_reads_as_its_scalars_and_bytes(text in text()) {
        let handle = text.handle();
        let (raw, text) = (handle.get(), text.as_str());
        let length = int(text.chars().count());
        unsafe {
            prop_assert_eq!(hew_string_byte_length(raw), int(text.len()));
            prop_assert_eq!(hew_string_is_empty(raw), text.is_empty());
            prop_assert_eq!(hew_string_is_ascii(raw) != 0, text.is_ascii());
            for index in [i64::MIN, -1, length, i64::MAX] {
                prop_assert_eq!(hew_string_get(raw, index), -1);
            }

            let mut at = 0;
            for (index, scalar) in text.chars().enumerate() {
                prop_assert_eq!(hew_string_index(raw, int(index)), scalar as i32);
                let step = hew_string_cursor_step(raw, at);
                prop_assert_eq!(step.scalar, u32::from(scalar));
                at += int(scalar.len_utf8());
                prop_assert_eq!(step.next_byte, at);
            }
            for outside in [-1, at] {
                prop_assert_eq!(hew_string_cursor_step(raw, outside).next_byte, -1);
            }

            let bytes = hew_string_to_bytes(raw);
            prop_assert_eq!(bytes.len as usize, text.len());
            if !text.is_empty() {
                let start = bytes.ptr.add(bytes.offset as usize);
                prop_assert_eq!(std::slice::from_raw_parts(start, text.len()), text.as_bytes());
            }
            hew_bytes_drop(bytes.ptr);
        }
    }

    #[test]
    fn searches_agree_with_str((text, part) in text_and_part(), start in -2..220_i64) {
        let (whole, needle) = (text.handle(), part.handle());
        let (raw, sought) = (whole.get(), needle.get());
        let (text, part) = (text.as_str(), part.as_str());
        let from = usize::try_from(start).ok().and_then(|start| {
            text.char_indices().map(|(at, _)| at).chain([text.len()]).nth(start)
        });
        let found_from = from.and_then(|from| Some(from + text[from..].find(part)?));
        unsafe {
            prop_assert_eq!(hew_string_find(raw, sought), scalar_offset(text, text.find(part)));
            prop_assert_eq!(
                hew_string_find_from(raw, sought, start),
                scalar_offset(text, found_from)
            );
            prop_assert_eq!(hew_string_contains(raw, sought), text.contains(part));
            prop_assert_eq!(hew_string_starts_with(raw, sought), text.starts_with(part));
            prop_assert_eq!(hew_string_ends_with(raw, sought), text.ends_with(part));
        }
    }

    #[test]
    fn a_range_selects_its_scalars_or_nothing(
        text in text(),
        first in any::<Index>(),
        second in any::<Index>(),
        (inclusive, open_end) in any::<(bool, bool)>(),
        other in text(),
    ) {
        let (handle, other_handle) = (text.handle(), other.handle());
        let raw = handle.get();
        let (text, other) = (text.as_str(), other.as_str());
        let length = int(text.chars().count());
        // Bounds from one below the text to two past its end.
        let start = int(first.index(text.chars().count() + 4)) - 1;
        let end = int(second.index(text.chars().count() + 4)) - 1;
        let expected = if open_end {
            selected(text, start, length)
        } else if end < 0 {
            None
        } else {
            selected(text, start, end + i64::from(inclusive))
        };
        unsafe {
            let got = hew_string_get_range(raw, start, end, inclusive, open_end);
            let slice = hew_string_slice_range(raw, start, end, inclusive, open_end);
            prop_assert_eq!(got.is_null(), expected.is_none());
            prop_assert_eq!(slice.is_null(), expected.is_none());
            let starts = |prefix| {
                hew_string_slice_range_starts_with(raw, start, end, inclusive, open_end, prefix)
            };
            let equals =
                |other| hew_string_slice_range_equals(raw, start, end, inclusive, open_end, other);
            if let Some(expected) = expected {
                prop_assert_eq!(starts(got), 1);
                prop_assert_eq!(equals(got), 1);
                prop_assert_eq!(starts(null()), 1);
                prop_assert_eq!(starts(other_handle.get()), i32::from(expected.starts_with(other)));
                prop_assert_eq!(equals(other_handle.get()), i32::from(expected == other));
                assert_gives(got, &expected);
                assert_gives(slice, &expected);
                if open_end {
                    assert_gives(hew_string_slice_codepoints_from(raw, start), &expected);
                } else {
                    let end = end + i64::from(inclusive);
                    assert_gives(hew_string_slice_codepoints(raw, start, end), &expected);
                }
            } else {
                prop_assert_eq!(starts(null()), -1);
                prop_assert_eq!(equals(null()), -1);
            }
        }
    }

    #[test]
    fn joining_texts_keeps_each_in_order(
        left in text(), right in text(), next in character(), alone in any::<bool>(),
    ) {
        let (a, b) = (left.handle(), right.handle());
        let (left, right) = (left.as_str(), right.as_str());
        let joined = format!("{left}{right}");
        let pushed = format!("{left}{next}");
        // A receiver that nothing else owns may grow in place.
        let receiver = || if alone { string_from_str(left) } else { a.share() };
        unsafe {
            assert_gives(hew_string_concat(a.get(), b.get()), &joined);
            assert_gives(hew_string_append(receiver(), b.get()), &joined);
            assert_gives(accepted(|s| hew_string_append_checked(receiver(), b.get(), s)), &joined);
            assert_gives(
                accepted(|status| {
                    let length = u32::try_from(right.len()).unwrap();
                    hew_string_append_literal_checked(receiver(), right.as_ptr(), length, status)
                }),
                &joined,
            );
            assert_gives(hew_string_append(a.share(), a.get()), &left.repeat(2));
            assert_gives(hew_string_push(receiver(), next.into()), &pushed);
            assert_gives(accepted(|s| hew_string_push_checked(receiver(), next.into(), s)), &pushed);

            let builder = hew_string_builder_new();
            hew_string_builder_append_string(builder, a.get());
            hew_string_builder_append_char(builder, next.into());
            let length = u32::try_from(right.len()).unwrap();
            hew_string_builder_append_literal(builder, right.as_ptr(), length);
            assert_gives(hew_string_builder_finish(builder), &format!("{pushed}{right}"));
        }
    }

    #[test]
    fn splits_agree_with_str_and_joining_undoes_them((text, separator) in text_and_part()) {
        let (whole, sep) = (text.handle(), separator.handle());
        let (text, separator) = (text.as_str(), separator.as_str());
        unsafe {
            assert_gives(
                {
                    let mut parts = hew_string_split(whole.get(), sep.get());
                    let joined = hew_vec_join_str(parts, sep.get());
                    // Joining only reads the vector.
                    let extra = string_from_str("extra");
                    hew_vec_push_str(&raw mut parts, extra);
                    hew_string_drop(extra);
                    hew_vec_free(parts);
                    joined
                },
                text,
            );
            let parts = hew_string_split(whole.get(), sep.get());
            if separator.is_empty() {
                let mut scalars = text.char_indices().map(|(at, c)| &text[at..at + c.len_utf8()]);
                assert_lists(parts, &mut scalars);
            } else {
                assert_lists(parts, text.split(separator));
            }
            // Unlike `str::lines`, a last line without `\n` loses its `\r` too.
            let lines = if text.is_empty() || text.ends_with('\n') {
                text.to_owned()
            } else {
                format!("{text}\n")
            };
            assert_lists(hew_string_lines(whole.get()), lines.lines());
        }
    }

    #[test]
    fn a_vector_joins_with_the_separator_between(
        parts in vec(text(), 0..5), separator in text_of(0..3),
    ) {
        let handles: Vec<Handle> = parts.iter().map(Text::handle).collect();
        let sep = Text::Exact(separator.clone()).handle();
        let expected = parts.iter().map(Text::as_str).collect::<Vec<_>>().join(&separator);
        unsafe {
            let mut list = hew_vec_new_str();
            for handle in &handles {
                hew_vec_push_str(&raw mut list, handle.get());
            }
            let joined = hew_vec_join_str(list, sep.get());
            hew_vec_free(list);
            assert_gives(joined, &expected);
        }
    }

    #[test]
    fn rewrites_agree_with_str(
        (text, old) in text_and_part(), new in text_of(0..3), count in -1..4_i64,
    ) {
        let (whole, from) = (text.handle(), old.handle());
        let (text, old) = (text.as_str(), old.as_str());
        let to = Text::Exact(new.clone()).handle();
        // Hew leaves text alone when asked to replace nothing, where Rust
        // puts the replacement around every character.
        let replaced = if old.is_empty() { text.to_owned() } else { text.replace(old, &new) };
        let repeated = text.repeat(usize::try_from(count).unwrap_or(0));
        let raw = whole.get();
        unsafe {
            assert_gives(hew_string_replace(raw, from.get(), to.get()), &replaced);
            assert_gives(hew_string_trim(raw), text.trim());
            assert_gives(hew_string_to_lowercase(raw), &text.to_lowercase());
            assert_gives(hew_string_to_uppercase(raw), &text.to_uppercase());
            assert_gives(hew_string_repeat(raw, count), &repeated);
            assert_gives(accepted(|s| hew_string_repeat_checked(raw, count, s)), &repeated);
        }
    }

    #[test]
    fn padding_fills_one_side_to_the_width(
        text in text(), extra in -3..80_i64, pad in character(), left in any::<bool>(),
    ) {
        let handle = text.handle();
        let text = text.as_str();
        let width = int(text.chars().count()) + extra;
        let fill = pad.to_string().repeat(usize::try_from(extra).unwrap_or(0));
        let expected = if left { format!("{fill}{text}") } else { format!("{text}{fill}") };
        let padded = accepted(|status| unsafe {
            hew_string_pad_checked(handle.get(), width, pad.into(), left, status)
        });
        assert_gives(padded, &expected);
    }

    #[test]
    fn order_equality_and_hash_depend_only_on_the_text(
        (a, b) in text_and_part(), same in any::<bool>(), state in any::<u64>(),
    ) {
        let b = if same { Text::Grown(a.as_str().to_owned()) } else { b };
        let (left, right) = (a.handle(), b.handle());
        let (a, b) = (a.as_str(), b.as_str());
        unsafe {
            prop_assert_eq!(hew_string_compare(left.get(), right.get()), a.cmp(b) as i32);
            prop_assert_eq!(hew_string_equals(left.get(), right.get()) != 0, a == b);
            let hashes =
                [left.get(), right.get()].map(|value| hew_string_hash(state, value));
            prop_assert_eq!(hashes[0] == hashes[1], a == b);
        }
    }

    #[test]
    fn numbers_become_their_decimal_text(
        signed in any::<i64>(),
        unsigned in any::<u64>(),
        (int, uint, byte, flag) in any::<(i32, u32, u8, bool)>(),
        float in any::<f64>(),
        before in text_of(0..3),
    ) {
        let receiver = || string_from_str(&before);
        unsafe {
            assert_gives(hew_int_to_string(int), &int.to_string());
            assert_gives(hew_uint_to_string(uint), &uint.to_string());
            assert_gives(hew_u8_to_string(byte), &byte.to_string());
            assert_gives(hew_i64_to_string(signed), &signed.to_string());
            assert_gives(hew_u64_to_string(unsigned), &unsigned.to_string());
            assert_gives(hew_bool_to_string(flag), &flag.to_string());
            assert_gives(
                accepted(|s| hew_string_append_i64_checked(receiver(), signed, s)),
                &format!("{before}{signed}"),
            );
            assert_gives(
                accepted(|s| hew_string_append_u64_checked(receiver(), unsigned, s)),
                &format!("{before}{unsigned}"),
            );
            assert_gives(
                accepted(|s| hew_string_append_bool_checked(receiver(), flag.into(), s)),
                &format!("{before}{flag}"),
            );
            // Interpolating a float shows what converting it shows.
            let shown = hew_float_to_string(float);
            let shown_text = String::from_utf8_lossy(string_as_bytes(shown)).into_owned();
            hew_string_drop(shown);
            assert_gives(
                accepted(|s| hew_string_append_f64_checked(receiver(), float, s)),
                &format!("{before}{shown_text}"),
            );

            let builder = hew_string_builder_new();
            hew_string_builder_append_i64(builder, signed);
            hew_string_builder_append_u64(builder, unsigned);
            hew_string_builder_append_bool(builder, flag.into());
            hew_string_builder_append_f64(builder, float);
            assert_gives(
                hew_string_builder_finish(builder),
                &format!("{signed}{unsigned}{flag}{float}"),
            );
        }
    }

    #[test]
    fn decimal_text_reads_back_as_its_number(
        whole in any::<i64>(), float in any::<f64>(), before in "[ +a-]?", after in "[ a]?",
    ) {
        let spelled = format!("{before}{whole}{after}");
        let expected = match before.as_str() {
            "" | "+" if after.is_empty() && !(before == "+" && whole < 0) => whole,
            "-" if after.is_empty() && whole >= 0 => -whole,
            _ => 0,
        };
        let spelled = Text::Exact(spelled).handle();
        let float_text = Text::Exact(float.to_string()).handle();
        unsafe {
            prop_assert_eq!(hew_string_to_int(spelled.get()), expected);
            prop_assert_eq!(hew_string_parse_float(float_text.get()).to_bits(), float.to_bits());
        }
    }

    #[test]
    fn a_character_and_its_number_agree(
        scalar in character(), number in any::<i64>(), radix in -1..40_i64,
    ) {
        let code = u32::from(scalar);
        let digit = scalar.to_digit(36).map_or(-1, i64::from);
        unsafe {
            assert_gives(hew_char_to_string(scalar as i32), &scalar.to_string());
        }
        prop_assert_eq!(hew_char_len_utf8(code), int(scalar.len_utf8()));
        prop_assert_eq!(hew_char_is_ascii(code), scalar.is_ascii());
        prop_assert_eq!(hew_char_is_control(code), scalar.is_control());
        prop_assert_eq!(
            hew_char_to_digit(code, radix),
            if (2..=36).contains(&radix) && digit < radix { digit } else { -1 }
        );
        for number in [i64::from(code), number, number % 0x12_0000] {
            let expected = u32::try_from(number).ok().and_then(char::from_u32);
            let expected = expected.map_or(-1, |scalar| scalar as i32);
            prop_assert_eq!(hew_char_from_i64(number), expected);
            if let Ok(number) = u64::try_from(number) {
                prop_assert_eq!(hew_char_from_u64(number), expected);
            }
        }
    }
}
