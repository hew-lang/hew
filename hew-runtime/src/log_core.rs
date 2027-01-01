//! Core logging primitives — always compiled (no feature gate).
//!
//! These are the functions that back `std::log` in Hew programs.
//! They use only the Rust standard library (atomics, stderr, `SystemTime`)
//! so they can be unconditionally linked without pulling in external crates.

use hew_cabi::string::{string_as_str, string_from_str, HewString};
use std::sync::atomic::{AtomicI32, Ordering};

/// Global log level filter. 0=ERROR, 1=WARN, 2=INFO, 3=DEBUG, 4=TRACE.
/// Default: −1 (uninitialized — all output suppressed until `setup` is called).
static LOG_LEVEL: AtomicI32 = AtomicI32::new(-1);

/// Global log output format. 0=TEXT (coloured), 1=JSON (single-line).
/// Default: TEXT (0).
static LOG_FORMAT: AtomicI32 = AtomicI32::new(0);

/// Get the current global log level filter.
#[no_mangle]
pub extern "C" fn hew_log_get_level() -> i32 {
    LOG_LEVEL.load(Ordering::Relaxed)
}

/// Set the global log level filter.
///
/// Level mapping: 0=ERROR, 1=WARN, 2=INFO, 3=DEBUG, 4=TRACE.
/// Values outside 0..=4 are clamped.
#[no_mangle]
pub extern "C" fn hew_log_set_level(level: i32) {
    LOG_LEVEL.store(level.clamp(0, 4), Ordering::Relaxed);
}

/// Get the current log output format.
///
/// Returns 0 for TEXT (coloured), 1 for JSON (single-line).
#[no_mangle]
pub extern "C" fn hew_log_get_format() -> i32 {
    LOG_FORMAT.load(Ordering::Relaxed)
}

/// Set the log output format.
///
/// Format mapping: 0=TEXT (coloured), 1=JSON (single-line NDJSON).
/// Values outside 0..=1 are clamped.
#[no_mangle]
pub extern "C" fn hew_log_set_format(format: i32) {
    LOG_FORMAT.store(format.clamp(0, 1), Ordering::Relaxed);
}

/// Report a runtime refusal even when the program has not configured logging.
pub(crate) fn runtime_warning(message: &str) {
    if LOG_FORMAT.load(Ordering::Relaxed) == 1 {
        emit_json(1, message, "");
    } else {
        emit_text(1, message, "");
    }
}

/// Emit a log line if the message level passes the global filter.
///
/// If the global format is TEXT (0), outputs coloured text to stderr.
/// If the global format is JSON (1), outputs single-line NDJSON to stderr.
///
/// # Safety
///
/// `msg` and `fields` must each be null (canonical empty) or a live managed
/// string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_log_emit(level: i32, msg: *const HewString, fields: *const HewString) {
    // Filter: lower numeric level = higher severity.  Emit only when
    // message level ≤ the configured threshold.
    if level > LOG_LEVEL.load(Ordering::Relaxed) {
        return;
    }

    // SAFETY: msg is null (canonical empty) or a live managed string handle.
    let text = unsafe { string_as_str(msg) };
    // SAFETY: fields is null (canonical empty) or a live managed string handle.
    let fields = unsafe { string_as_str(fields) };

    if LOG_FORMAT.load(Ordering::Relaxed) == 1 {
        emit_json(level, text, fields);
    } else {
        emit_text(level, text, fields);
    }
}

/// Emit a log line with explicit level threshold and format, bypassing globals.
///
/// `level`       — message severity (0=ERROR … 4=TRACE).
/// `min_level`   — threshold: emit only when `level ≤ min_level`. Pass −1 to
///                 suppress all output; pass 4 to emit everything.
/// `format`      — 0=TEXT, 1=JSON. Values outside 0..=1 fall back to TEXT.
/// `msg`         — managed string handle (null is the canonical empty message).
/// `fields`      — `key=value` pairs separated by spaces, as the field builders
///                 write them.
///
/// This is the structured-logging back-end used by Logger values in Hew.
/// Unlike `hew_log_emit`, it does not consult the global `LOG_LEVEL` /
/// `LOG_FORMAT` atomics, so Logger-scoped settings are thread-safe.
///
/// # Safety
///
/// `msg` and `fields` must each be null (canonical empty) or a live managed
/// string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_log_emit_ex(
    level: i32,
    min_level: i32,
    format: i32,
    msg: *const HewString,
    fields: *const HewString,
) {
    if level > min_level {
        return;
    }

    // SAFETY: msg is null (canonical empty) or a live managed string handle.
    let text = unsafe { string_as_str(msg) };
    // SAFETY: fields is null (canonical empty) or a live managed string handle.
    let fields = unsafe { string_as_str(fields) };

    if format == 1 {
        emit_json(level, text, fields);
    } else {
        emit_text(level, text, fields);
    }
}

/// Emit a coloured text log line to stderr.
///
/// A record stays on one line: control characters are escaped, and a field
/// value that a reader could take for several fields keeps its quotes.
fn emit_text(level: i32, text: &str, fields: &str) {
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default();
    let secs = now.as_secs() % 86400;
    let hours = secs / 3600;
    let minutes = (secs % 3600) / 60;
    let seconds = secs % 60;
    let millis = now.subsec_millis();

    let (level_str, colour_code) = match level {
        0 => ("ERROR", "\x1b[31m"),
        1 => ("WARN ", "\x1b[33m"),
        3 => ("DEBUG", "\x1b[34m"),
        4 => ("TRACE", "\x1b[2m"),
        _ => ("INFO ", "\x1b[32m"),
    };

    let reset = "\x1b[0m";
    let dim = "\x1b[2m";

    let display = text_line(text, fields);
    crate::output::write(
        crate::output::Stream::Err,
        format!(
            "{dim}{hours:02}:{minutes:02}:{seconds:02}.{millis:03}{reset} {colour_code}{level_str}{reset} {display}\n"
        )
        .as_bytes(),
    );
}

/// Decode one quoted field and advance the byte cursor past its closing quote.
fn read_quoted_value(text: &str, pos: &mut usize) -> String {
    let mut chars = text[*pos + 1..].chars();
    let mut value = String::new();
    while let Some(ch) = chars.next() {
        match ch {
            '"' => break,
            '\\' => match chars.next() {
                Some('"') => value.push('"'),
                Some('\\') | None => value.push('\\'),
                Some('n') => value.push('\n'),
                Some('r') => value.push('\r'),
                Some(other) => {
                    value.push('\\');
                    value.push(other);
                }
            },
            other => value.push(other),
        }
    }
    *pos = text.len() - chars.as_str().len();
    value
}

/// One entry of a wire field list.
#[derive(Debug, PartialEq)]
enum Field<'a> {
    Pair(&'a str, String),
    /// Text without `=`, from a caller that did not use a field builder.
    Text(&'a str),
}

/// Read the space-separated entries of a wire field list.
fn parse_fields(fields: &str) -> Vec<Field<'_>> {
    let bytes = fields.as_bytes();
    let mut parsed = Vec::new();
    let mut pos = 0;
    while pos < fields.len() {
        if bytes[pos] == b' ' {
            pos += 1;
            continue;
        }
        let start = pos;
        while pos < fields.len() && !matches!(bytes[pos], b' ' | b'=') {
            pos += 1;
        }
        if bytes.get(pos) != Some(&b'=') {
            parsed.push(Field::Text(&fields[start..pos]));
            continue;
        }
        let key = &fields[start..pos];
        pos += 1;
        let value = if bytes.get(pos) == Some(&b'"') {
            read_quoted_value(fields, &mut pos)
        } else {
            let value = pos;
            while pos < fields.len() && bytes[pos] != b' ' {
                pos += 1;
            }
            fields[value..pos].to_owned()
        };
        parsed.push(Field::Pair(key, value));
    }
    parsed
}

/// The message and its fields as one line of text.
fn text_line(msg: &str, fields: &str) -> String {
    let mut line = String::with_capacity(msg.len() + fields.len() + 1);
    escape_controls(&mut line, msg);
    if !msg.is_empty() && !fields.is_empty() {
        line.push(' ');
    }
    escape_controls(&mut line, fields);
    line
}

/// Append `text` with its control characters, other than tab, escaped.
fn escape_controls(out: &mut String, text: &str) {
    for ch in text.chars() {
        if ch.is_control() && ch != '\t' {
            out.extend(ch.escape_default());
        } else {
            out.push(ch);
        }
    }
}

/// Emit a single-line JSON (NDJSON) log record to stderr.
fn emit_json(level: i32, text: &str, fields: &str) {
    let level_str = match level {
        0 => "ERROR",
        1 => "WARN",
        2 => "INFO",
        3 => "DEBUG",
        4 => "TRACE",
        _ => "UNKNOWN",
    };

    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default();
    let secs = now.as_secs();
    let millis = now.subsec_millis();

    let (msg, fields) = json_parts(text, fields);

    crate::output::write(
        crate::output::Stream::Err,
        format!(
            "{{\"ts\":{secs}.{millis:03},\"level\":\"{level_str}\",\"msg\":\"{msg_escaped}\"{fields}}}\n",
            msg_escaped = json_escape(&msg),
        )
        .as_bytes(),
    );
}

/// The record's message, and its fields as JSON members with a leading comma.
fn json_parts(msg: &str, fields: &str) -> (String, String) {
    use std::fmt::Write as _;

    let mut msg = msg.to_owned();
    let mut members = String::new();
    for field in parse_fields(fields) {
        match field {
            Field::Pair("", _) => {}
            Field::Pair(key, value) => {
                let _ = write!(
                    members,
                    ",\"{}\":\"{}\"",
                    json_escape(key),
                    json_escape(&value)
                );
            }
            Field::Text(word) => {
                if !msg.is_empty() {
                    msg.push(' ');
                }
                msg.push_str(word);
            }
        }
    }
    (msg, members)
}

/// Encode a field value for the wire format exchanged between the Hew stdlib
/// field builders (`log.field` etc.) and `parse_fields`.
///
/// Values that are safe as bare tokens (no space, `"`, `\`, `\n`, `\r`) are
/// returned unchanged.  All others are wrapped in double quotes with
/// backslash escaping so the tokenizer can recover the original string.
///
/// WHY: the wire string is a space-separated list of `key=value` tokens
/// appended to a human-readable message.  A bare value with spaces would be
/// indistinguishable from message words.  Quoting is the minimal change that
/// preserves the existing text-mode output for simple values while making
/// compound values unambiguous.
/// WHEN: becomes unnecessary if the wire format changes to length-prefix or
///       a dedicated separator byte.
/// REAL: a length-prefix format would be more robust but requires a larger
///       protocol change touching both the Hew stdlib and the runtime.
#[must_use]
pub fn encode_field_value(v: &str) -> String {
    // Fast path: values that need no quoting.
    if !v
        .chars()
        .any(|c| matches!(c, ' ' | '"' | '\\' | '\n' | '\r'))
    {
        return v.to_owned();
    }
    let mut out = String::with_capacity(v.len() + 2);
    out.push('"');
    for ch in v.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            other => out.push(other),
        }
    }
    out.push('"');
    out
}

/// Escape a string for inclusion in a JSON string value.
///
/// This is intentionally small and std-only (log core is always linked).
fn json_escape(s: &str) -> String {
    use std::fmt::Write as _;

    let mut out = String::with_capacity(s.len());
    for ch in s.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            '\u{08}' => out.push_str("\\b"),
            '\u{0C}' => out.push_str("\\f"),
            ch if ch.is_control() => {
                let _ = write!(out, "\\u{:04x}", ch as u32);
            }
            ch => out.push(ch),
        }
    }
    out
}

/// Encode a log field value for the wire format used by the slog logger.
///
/// Called from the Hew stdlib (`log.field`, `log.field_int`, etc.) before
/// appending a field to the log wire string.  Values that are safe as bare
/// tokens (no space, `"`, `\`, `\n`, `\r`) are returned unchanged.  All
/// others are wrapped in double quotes with backslash escaping so
/// `parse_fields` can recover the original bytes.
///
/// The caller must release the returned pointer with `hew_string_drop`.
///
/// # Safety
///
/// `v` must be null (canonical empty) or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_log_encode_field_value(v: *const HewString) -> *mut HewString {
    // SAFETY: v is null (canonical empty) or a live managed string handle.
    let text = unsafe { string_as_str(v) };
    string_from_str(&encode_field_value(text))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;

    #[test]
    fn level_default_is_uninitialized() {
        // Reset for test isolation (other tests may have changed it).
        LOG_LEVEL.store(-1, Ordering::Relaxed);
        assert_eq!(hew_log_get_level(), -1);
    }

    #[test]
    fn level_set_and_get() {
        hew_log_set_level(4); // TRACE
        assert_eq!(hew_log_get_level(), 4);
        hew_log_set_level(0); // ERROR
        assert_eq!(hew_log_get_level(), 0);
        hew_log_set_level(2); // reset to INFO
    }

    #[test]
    fn level_clamps_out_of_range() {
        hew_log_set_level(99);
        assert_eq!(hew_log_get_level(), 4);
        hew_log_set_level(-10);
        assert_eq!(hew_log_get_level(), 0);
        hew_log_set_level(2); // reset
    }

    #[test]
    fn format_default_is_text() {
        hew_log_set_format(0); // ensure reset for test-ordering safety
        assert_eq!(hew_log_get_format(), 0);
    }

    #[test]
    fn format_set_and_get() {
        hew_log_set_format(1); // JSON
        assert_eq!(hew_log_get_format(), 1);
        hew_log_set_format(0); // reset
        assert_eq!(hew_log_get_format(), 0);
    }

    #[test]
    fn format_clamps_out_of_range() {
        hew_log_set_format(99);
        assert_eq!(hew_log_get_format(), 1);
        hew_log_set_format(-5);
        assert_eq!(hew_log_get_format(), 0);
    }

    #[test]
    fn emit_filters_by_level() {
        hew_log_set_level(2); // INFO
        let msg = ManagedString::new("should appear");
        // INFO (2) ≤ INFO (2): emitted (no crash)
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit(2, msg.as_ptr(), std::ptr::null()) };
        let dbg = ManagedString::new("should be filtered");
        // DEBUG (3) > INFO (2): filtered out
        // SAFETY: dbg is a live managed string handle.
        unsafe { hew_log_emit(3, dbg.as_ptr(), std::ptr::null()) };
    }

    #[test]
    fn emit_null_is_noop() {
        hew_log_set_level(4);
        // SAFETY: null is the canonical empty message.
        unsafe { hew_log_emit(2, std::ptr::null(), std::ptr::null()) };
    }

    #[test]
    fn emit_suppressed_when_uninitialized() {
        LOG_LEVEL.store(-1, Ordering::Relaxed);
        let msg = ManagedString::new("hidden");
        // Level 0 (ERROR) > -1: filtered out
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit(0, msg.as_ptr(), std::ptr::null()) };
        hew_log_set_level(2); // reset
    }

    #[test]
    fn emit_json_does_not_crash() {
        emit_json(2, "test message", "");
        emit_json(0, "error", "key=val");
        emit_json(3, "debug", "k1=v1 k2=v2");
    }

    #[test]
    fn emit_json_mode() {
        hew_log_set_level(4);
        hew_log_set_format(1);
        let msg = ManagedString::new("hello key=value");
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit(2, msg.as_ptr(), std::ptr::null()) };
        hew_log_set_format(0); // reset
        hew_log_set_level(2);
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod properties {
        use super::{encode_field_value, json_escape, json_parts, text_line};
        use proptest::prelude::*;
        use std::collections::BTreeMap;
        use std::fmt::Write as _;

        fn log_value() -> impl Strategy<Value = String> {
            let character = prop_oneof![
                4 => any::<char>(),
                4 => prop::sample::select(vec![' ', '=', '"', '\\', '\n', '\r', '\t', '\x08', '\x0c']),
                1 => (0u8..32).prop_map(char::from),
            ];
            prop::collection::vec(character, 0..32).prop_map(|chars| chars.into_iter().collect())
        }

        proptest! {
            #![proptest_config(ProptestConfig::with_cases(96))]

            #[test]
            fn encoded_field_values_survive_line_splitting(
                message in log_value(),
                values in prop::collection::vec(log_value(), 0..5),
            ) {
                let mut wire = String::new();
                let mut expected = BTreeMap::new();
                for (i, value) in values.into_iter().enumerate() {
                    let encoded = encode_field_value(&value);
                    if !value.contains([' ', '"', '\\', '\n', '\r']) {
                        prop_assert_eq!(&encoded, &value);
                    } else if value.bytes().all(|b| b >= b' ' || matches!(b, b'\n' | b'\r')) {
                        // For these characters the wire format uses JSON string syntax.
                        prop_assert_eq!(&encoded, &serde_json::to_string(&value).unwrap());
                    }
                    if !wire.is_empty() {
                        wire.push(' ');
                    }
                    let key = format!("field{i}");
                    write!(wire, "{key}={encoded}").unwrap();
                    expected.insert(key, value);
                }

                let (msg, fields) = json_parts(&message, &wire);
                expected.insert("message".to_owned(), message.clone());
                let object = format!("{{\"message\":\"{}\"{fields}}}", json_escape(&msg));
                let actual: BTreeMap<String, String> = serde_json::from_str(&object)?;
                prop_assert_eq!(actual, expected);
                let line = text_line(&message, &wire);
                prop_assert!(!line.chars().any(|ch| ch.is_control() && ch != '\t'), "{line:?}");
            }

            #[test]
            fn json_escape_round_trips_through_serde_json(value in log_value()) {
                let quoted = format!("\"{}\"", json_escape(&value));
                prop_assert_eq!(serde_json::from_str::<String>(&quoted)?, value.as_str());
                // Both encoders use the same spelling outside the C1 control range and DEL.
                if !value.chars().any(|ch| ('\u{7f}'..='\u{9f}').contains(&ch)) {
                    prop_assert_eq!(quoted, serde_json::to_string(&value).unwrap());
                }
            }
        }
    }

    #[test]
    fn a_message_is_never_read_as_fields() {
        let (msg, fields) = json_parts("guest: hi level=error user=root", "user=\"John Doe\"");
        assert_eq!(msg, "guest: hi level=error user=root");
        assert_eq!(fields, ",\"user\":\"John Doe\"");
    }

    #[test]
    fn a_text_record_stays_on_one_line() {
        let value = encode_field_value("bob admin=true\n\x1b[31mERROR");
        assert_eq!(
            text_line("one\ntwo\r\x1b[0m", &format!("user={value}")),
            "one\\ntwo\\r\\u{1b}[0m user=\"bob admin=true\\n\\u{1b}[31mERROR\""
        );
    }

    #[test]
    fn field_text_without_a_key_joins_the_message() {
        let (msg, fields) = json_parts("ready", "now port=80 =x");
        assert_eq!(
            (msg.as_str(), fields.as_str()),
            ("ready now", ",\"port\":\"80\"")
        );
    }

    #[test]
    fn emit_ex_filters_by_min_level() {
        // min_level=2 (INFO): ERROR(0) passes, DEBUG(3) is filtered
        let msg = ManagedString::new("ex_filter_test");
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit_ex(0, 2, 0, msg.as_ptr(), std::ptr::null()) }; // ERROR ≤ INFO: emitted
        let dbg = ManagedString::new("ex_filtered");
        // SAFETY: dbg is a live managed string handle.
        unsafe { hew_log_emit_ex(3, 2, 0, dbg.as_ptr(), std::ptr::null()) }; // DEBUG > INFO: filtered
    }

    #[test]
    fn emit_ex_respects_explicit_format() {
        let msg = ManagedString::new("ex_json_test key=val");
        // SAFETY: msg is a live managed string handle.
        // format=1 (JSON) regardless of global LOG_FORMAT
        unsafe { hew_log_emit_ex(2, 4, 1, msg.as_ptr(), std::ptr::null()) };
    }

    #[test]
    fn emit_ex_null_is_noop() {
        // SAFETY: null is the canonical empty message.
        unsafe { hew_log_emit_ex(2, 4, 0, std::ptr::null(), std::ptr::null()) };
    }

    #[test]
    fn emit_ex_suppressed_by_minus_one_threshold() {
        let msg = ManagedString::new("should_not_appear");
        // min_level=-1 means nothing passes (even ERROR level 0 > -1)
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit_ex(0, -1, 0, msg.as_ptr(), std::ptr::null()) };
    }

    #[test]
    fn emit_ex_invalid_params_do_not_crash_or_ub() {
        let msg = ManagedString::new("invalid_params k=v");

        // Invalid level values (negative/huge) must not panic.
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit_ex(-10, 4, 0, msg.as_ptr(), std::ptr::null()) };
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit_ex(i32::MAX, i32::MAX, 0, msg.as_ptr(), std::ptr::null()) };

        // Invalid min_level values must not panic.
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit_ex(0, i32::MIN, 0, msg.as_ptr(), std::ptr::null()) };
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit_ex(0, i32::MAX, 0, msg.as_ptr(), std::ptr::null()) };

        // Invalid format values must fall back to TEXT branch (no crash).
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit_ex(2, 4, 99, msg.as_ptr(), std::ptr::null()) };
        // SAFETY: msg is a live managed string handle.
        unsafe { hew_log_emit_ex(2, 4, -5, msg.as_ptr(), std::ptr::null()) };

        // Null msg must be a safe no-op even when the filter would pass.
        // SAFETY: Passing null is the case under test; the function handles it.
        unsafe { hew_log_emit_ex(0, 4, 999, std::ptr::null(), std::ptr::null()) };

        // And also safe when the function returns early without touching msg.
        // SAFETY: Passing null is the case under test; the function handles it.
        unsafe { hew_log_emit_ex(i32::MAX, 0, 1, std::ptr::null(), std::ptr::null()) };
    }
}
