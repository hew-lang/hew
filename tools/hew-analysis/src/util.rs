//! Pure utility functions: line offsets, word extraction, coordinate conversion.

use crate::OffsetSpan;

/// Return `None` for an empty vec, `Some(v)` otherwise.
#[must_use]
pub fn non_empty<T>(v: Vec<T>) -> Option<Vec<T>> {
    if v.is_empty() {
        None
    } else {
        Some(v)
    }
}

/// Compute byte offsets of each line start.
#[must_use]
pub fn compute_line_offsets(source: &str) -> Vec<usize> {
    let mut offsets = vec![0];
    for (i, ch) in source.bytes().enumerate() {
        if ch == b'\n' {
            offsets.push(i + 1);
        }
    }
    offsets
}

/// Clamp `offset` to `source.len()` and walk back to a valid UTF-8 char boundary.
#[must_use]
pub(crate) fn clamp_char_boundary(source: &str, offset: usize) -> usize {
    let mut clamped = offset.min(source.len());
    while clamped > 0 && !source.is_char_boundary(clamped) {
        clamped -= 1;
    }
    clamped
}

/// Find the zero-based line containing a byte offset using the document's line starts.
pub(crate) fn offset_to_line(line_offsets: &[usize], offset: usize) -> usize {
    line_offsets
        .partition_point(|&start| start <= offset)
        .saturating_sub(1)
}

/// Convert byte offset to (line, character) — both 0-based, character in UTF-16 code units.
#[must_use]
pub fn offset_to_line_col(source: &str, line_offsets: &[usize], offset: usize) -> (usize, usize) {
    if line_offsets.is_empty() {
        return (0, 0);
    }
    // A span computed against a different (larger) source unit or landing inside
    // a multi-byte character degrades cleanly instead of panicking the LSP.
    let offset = clamp_char_boundary(source, offset);
    let line = offset_to_line(line_offsets, offset);
    let line_start = clamp_char_boundary(source, line_offsets[line].min(offset));
    let col_utf16 = source[line_start..offset]
        .chars()
        .map(char::len_utf16)
        .sum();
    (line, col_utf16)
}

/// Convert line/character (UTF-16 code units) to a byte offset in source,
/// using pre-computed line offsets.
#[must_use]
pub fn position_to_offset(source: &str, lo: &[usize], line: u32, character: u32) -> usize {
    let line_idx = line as usize;
    if line_idx < lo.len() {
        let line_start = clamp_char_boundary(source, lo[line_idx]);
        let line_end = clamp_char_boundary(
            source,
            lo.get(line_idx + 1).copied().unwrap_or(source.len()),
        )
        .max(line_start);
        let line_text = &source[line_start..line_end];
        // Clamp columns to the line content before its LF/CRLF terminator so
        // oversized columns stay on the requested line instead of advancing.
        let line_content = line_text
            .strip_suffix('\n')
            .map_or(line_text, |s| s.strip_suffix('\r').unwrap_or(s));
        let mut utf16_count = 0u32;
        let target = character;
        for (byte_idx, ch) in line_content.char_indices() {
            if utf16_count >= target {
                return line_start + byte_idx;
            }
            #[expect(
                clippy::cast_possible_truncation,
                reason = "len_utf16() returns 1 or 2, always fits in u32"
            )]
            {
                utf16_count += ch.len_utf16() as u32;
            }
        }
        line_start + line_content.len()
    } else {
        source.len()
    }
}

/// Convert a byte-offset range to `(start_line, start_col, end_line, end_col)` as `u32`,
/// using pre-computed line offsets. Character offsets are in UTF-16 code units.
#[must_use]
#[expect(
    clippy::cast_possible_truncation,
    reason = "line/column values in source files will not exceed u32"
)]
pub fn span_to_line_col_range(
    source: &str,
    lo: &[usize],
    start: usize,
    end: usize,
) -> (u32, u32, u32, u32) {
    let (sl, sc) = offset_to_line_col(source, lo, start);
    let (el, ec) = offset_to_line_col(source, lo, end);
    (sl as u32, sc as u32, el as u32, ec as u32)
}

/// Extract the word (identifier) at a byte offset in the source.
/// Also tries `offset - 1` when the cursor is right after an identifier.
#[must_use]
pub fn word_at_offset(source: &str, offset: usize) -> Option<String> {
    if let Some(w) = word_at_offset_exact(source, offset) {
        return Some(w);
    }
    if offset > 0 {
        return word_at_offset_exact(source, offset - 1);
    }
    None
}

/// Extract the identifier at exactly `offset`, or try to extend it with a
/// preceding dot-separated qualifier (e.g. `http.listen` -> `"http.listen"`).
#[must_use]
fn word_at_offset_exact(source: &str, offset: usize) -> Option<String> {
    if offset >= source.len() {
        return None;
    }
    let bytes = source.as_bytes();
    let is_ident = |b: u8| b.is_ascii_alphanumeric() || b == b'_';
    if !is_ident(bytes[offset]) {
        return None;
    }
    let start = source[..offset]
        .bytes()
        .rev()
        .take_while(|b| is_ident(*b))
        .count();
    let end = source[offset..]
        .bytes()
        .take_while(|b| is_ident(*b))
        .count();
    let word_start = offset - start;
    let word_end = offset + end;
    let word = &source[word_start..word_end];
    if word.is_empty() {
        return None;
    }

    if word_start >= 2 && bytes[word_start - 1] == b'.' {
        let prefix_end = word_start - 1;
        let prefix_len = source[..prefix_end]
            .bytes()
            .rev()
            .take_while(|b| is_ident(*b))
            .count();
        if prefix_len > 0 {
            let qualified = &source[prefix_end - prefix_len..word_end];
            return Some(qualified.to_string());
        }
    }

    Some(word.to_string())
}

/// Find the byte span of `name` within `source`, scanning forward from `search_from`.
///
/// Matches only at word boundaries (surrounded by non-ident bytes or start/end of
/// string). Returns the first match, falling back to `search_from..search_from+name.len()`
/// if none is found.
#[must_use]
pub fn find_name_span(source: &str, search_from: usize, name: &str) -> OffsetSpan {
    let is_ident = |b: u8| b.is_ascii_alphanumeric() || b == b'_';
    let bytes = source.as_bytes();
    let search_region = source.get(search_from..).unwrap_or("");
    let name_bytes = name.as_bytes();

    let mut i = 0;
    while i + name_bytes.len() <= search_region.len() {
        if search_region.as_bytes()[i..i + name_bytes.len()] == *name_bytes {
            let left_ok = if i == 0 {
                true
            } else {
                !is_ident(search_region.as_bytes()[i - 1])
            };
            let right_ok = match search_region.as_bytes().get(i + name_bytes.len()) {
                None => true,
                Some(&b) => !is_ident(b),
            };
            if left_ok && right_ok {
                let abs_start = search_from + i;
                return OffsetSpan {
                    start: abs_start,
                    end: abs_start + name_bytes.len(),
                };
            }
        }
        // Advance by one byte (safe: we work on ASCII identifier bytes in practice)
        i += 1;
        // Skip to next valid ident start to avoid partial UTF-8 issues
        while i < search_region.len() && (bytes[search_from + i] & 0b1100_0000) == 0b1000_0000 {
            i += 1;
        }
    }

    // Fallback: clamp both endpoints to valid UTF-8 char boundaries.
    let start = clamp_char_boundary(source, search_from);
    let end = clamp_char_boundary(source, start.saturating_add(name_bytes.len()));
    OffsetSpan { start, end }
}

/// Find the simple identifier name at the given byte offset (no dotted qualifier).
/// Returns the word and its byte-offset span.
#[must_use]
pub fn simple_word_at_offset(source: &str, offset: usize) -> Option<(String, OffsetSpan)> {
    if offset >= source.len() {
        return None;
    }
    let bytes = source.as_bytes();
    let is_ident = |b: u8| b.is_ascii_alphanumeric() || b == b'_';

    let probe = if is_ident(bytes[offset]) {
        offset
    } else if offset > 0 && is_ident(bytes[offset - 1]) {
        offset - 1
    } else {
        return None;
    };

    let start = probe
        - source[..probe]
            .bytes()
            .rev()
            .take_while(|b| is_ident(*b))
            .count();
    let end = probe + source[probe..].bytes().take_while(|b| is_ident(*b)).count();
    let word = &source[start..end];
    if word.is_empty() {
        None
    } else {
        Some((word.to_string(), OffsetSpan { start, end }))
    }
}

#[cfg(test)]
mod tests {
    use super::{
        compute_line_offsets, find_name_span, offset_to_line_col, position_to_offset,
        span_to_line_col_range,
    };

    #[test]
    fn offset_to_line_col_maps_in_range_offsets() {
        let source = "abc\ndef";
        let lo = compute_line_offsets(source);
        assert_eq!(offset_to_line_col(source, &lo, 0), (0, 0));
        assert_eq!(offset_to_line_col(source, &lo, 2), (0, 2));
        // Offset 4 is the first byte of the second line ('d').
        assert_eq!(offset_to_line_col(source, &lo, 4), (1, 0));
        assert_eq!(offset_to_line_col(source, &lo, 5), (1, 1));
        // Offset at source.len() is the end-of-file position.
        assert_eq!(offset_to_line_col(source, &lo, source.len()), (1, 3));
    }

    #[test]
    fn offset_to_line_col_clamps_out_of_range_offset_to_eof() {
        // A span computed against a larger source unit (e.g. a stdlib file) must
        // not panic when applied to this shorter source. It degrades to EOF.
        let source = "abc\ndef";
        let lo = compute_line_offsets(source);
        let eof = offset_to_line_col(source, &lo, source.len());
        assert_eq!(offset_to_line_col(source, &lo, 1289), eof);
        assert_eq!(offset_to_line_col(source, &lo, usize::MAX), eof);
    }

    #[test]
    fn offset_to_line_col_counts_utf16_code_units() {
        // '𝄞' (U+1D11E) is 4 UTF-8 bytes and 2 UTF-16 code units.
        let source = "a𝄞b";
        let lo = compute_line_offsets(source);
        // After 'a' (1 byte) + '𝄞' (4 bytes) = offset 5, the column is 1 + 2 = 3.
        assert_eq!(offset_to_line_col(source, &lo, 5), (0, 3));
    }

    #[test]
    fn span_to_line_col_range_survives_out_of_range_end() {
        // Reproduces the LSP crash shape: an out-of-bounds end offset attributed
        // to a short user document must clamp instead of panicking.
        let source = "import std.net;\nfn main() {}\n";
        let lo = compute_line_offsets(source);
        let (sl, sc, el, ec) = span_to_line_col_range(source, &lo, 0, 1306);
        assert_eq!((sl, sc), (0, 0));
        // The end clamps to EOF (last line start, end column).
        let (last_l, last_c) = offset_to_line_col(source, &lo, source.len());
        assert_eq!((el as usize, ec as usize), (last_l, last_c));
    }

    #[test]
    fn offset_to_line_col_handles_empty_line_offsets_and_mid_utf8_offsets() {
        assert_eq!(offset_to_line_col("café — 🦀", &[], 5), (0, 0));

        // 'é' (2 bytes, 1 UTF-16 unit), '—' (3 bytes, 1 UTF-16 unit), '🦀' (4 bytes, 2 UTF-16 units)
        let source = "café\n—🦀x";
        let lo = compute_line_offsets(source);
        // Every byte offset from 0 through past EOF must resolve without panicking.
        for offset in 0..=source.len() + 4 {
            let _ = offset_to_line_col(source, &lo, offset);
        }
        // Mid-character inside 'é' (byte 4 of "café") floors to the start of 'é' (column 3).
        assert_eq!(offset_to_line_col(source, &lo, 4), (0, 3));
        // Mid-character inside '—' (line 1, bytes 6..9) floors to column 0.
        let line1_start = lo[1];
        assert_eq!(offset_to_line_col(source, &lo, line1_start + 1), (1, 0));
        assert_eq!(offset_to_line_col(source, &lo, line1_start + 2), (1, 0));
        // Mid-character inside '🦀' (line 1, bytes +3..+7) floors to column 1 (after '—').
        assert_eq!(offset_to_line_col(source, &lo, line1_start + 4), (1, 1));
        assert_eq!(offset_to_line_col(source, &lo, line1_start + 6), (1, 1));
        // Right after '🦀' is column 1 + 2 = 3.
        assert_eq!(offset_to_line_col(source, &lo, line1_start + 7), (1, 3));
    }

    #[test]
    fn position_to_offset_handles_invalid_line_offsets_and_clamps_line_endings() {
        // Malformed mid-UTF-8 line_offsets must not panic.
        assert_eq!(position_to_offset("é", &[0, 1], 0, 0), 0);
        assert_eq!(position_to_offset("é", &[0, 1], 1, 0), 0);

        // Oversized column must clamp before LF and CRLF rather than crossing lines.
        let lf = "abc\ndef";
        let lf_lo = compute_line_offsets(lf);
        assert_eq!(position_to_offset(lf, &lf_lo, 0, 99), 3);

        let crlf = "abc\r\ndef";
        let crlf_lo = compute_line_offsets(crlf);
        assert_eq!(position_to_offset(crlf, &crlf_lo, 0, 99), 3);
    }

    #[test]
    fn find_name_span_fallback_stays_on_utf8_boundaries_without_overflow() {
        let span = find_name_span("🦀", 0, "x");
        assert!(
            "🦀".is_char_boundary(span.start) && "🦀".is_char_boundary(span.end),
            "fallback span {span:?} must land on valid UTF-8 boundaries"
        );
        assert_eq!((span.start, span.end), (0, 0));

        let oob = find_name_span("abc", usize::MAX, "x");
        assert_eq!((oob.start, oob.end), (3, 3));
    }
}
