//! Behavioural tests for borrowed-tree JSON decoding across ordering, error
//! precedence, deep nesting, wide objects and value boundaries.

use hew_codec::{DecodeError, Format, Member, Source, Table};

const RECORD_MEMBERS: [Member<'static>; 4] = [
    Member::new("id", 1, 0),
    Member::new("name", 2, 0),
    Member::new("opt", 3, Member::ACCEPT_ABSENT),
    Member::new("skip", 4, Member::SKIP),
];
const RECORD: Table<'static> = Table::new(&RECORD_MEMBERS, false);

const WIDE_RECORD_MEMBERS: [Member<'static>; 10] = [
    Member::new("f0", 1, 0),
    Member::new("f1", 2, 0),
    Member::new("f2", 3, 0),
    Member::new("f3", 4, 0),
    Member::new("f4", 5, 0),
    Member::new("f5", 6, 0),
    Member::new("f6", 7, 0),
    Member::new("f7", 8, 0),
    Member::new("f8", 9, 0),
    Member::new("f9", 10, 0),
];
const WIDE_RECORD: Table<'static> = Table::new(&WIDE_RECORD_MEMBERS, false);

const NESTED_MEMBERS: [Member<'static>; 3] = [
    Member::new("id", 1, 0),
    Member::new("child", 2, 0),
    Member::new("payload", 3, 0),
];
const NESTED: Table<'static> = Table::new(&NESTED_MEMBERS, false);

#[test]
fn syntax_errors_late_in_document_precede_early_type_mismatches() {
    for (doc, expected_fragment) in [
        (
            r#"{"id":"wrong","name":"ok", BAD}"#,
            "expected a string key",
        ),
        (
            r#"{"id":"wrong","name":"ok","x":1,"x":2}"#,
            r#"duplicate key "x""#,
        ),
        (
            r#"{"id":"wrong","name":"a","\u0061":1,"a":2}"#,
            r#"duplicate key "a""#,
        ),
        (
            r#"{"id":"wrong","name":"ok"} trailing"#,
            "trailing characters after the value",
        ),
    ] {
        let err = Source::json(doc.as_bytes()).expect_err(doc);
        assert!(
            matches!(err, DecodeError::Syntax { .. })
                && err.to_string().contains(expected_fragment),
            "unexpected error for {doc}: {err}"
        );
    }
}

#[test]
fn records_decode_out_of_order_escaped_unknown_and_wide_fields() {
    // Reverse order with escaped keys, unknown fields, absent optional, and SKIP.
    let doc = r#"{"extra":[1,{"k":"v"}],"skip":99,"\u006eame":"esc\n\"\\😀","id":-42,"tail":true}"#;
    let mut src = Source::json_str(doc).unwrap();
    src.record_begin(RECORD).unwrap();
    let mut seen = Vec::new();
    while let Some(idx) = src.record_next().unwrap() {
        match idx {
            0 => seen.push(format!("id={}", src.read_i64(i64::MIN, i64::MAX).unwrap())),
            1 => seen.push(format!("name={}", src.with_str(str::to_owned).unwrap())),
            2 => {
                assert!(src.is_null().unwrap());
                seen.push("opt=none".to_owned());
            }
            3 => {
                src.read_unit().unwrap();
                seen.push("skip=null".to_owned());
            }
            _ => unreachable!(),
        }
    }
    assert_eq!(
        seen,
        ["id=-42", "name=esc\n\"\\😀", "opt=none", "skip=null"]
    );

    // Wide record (>8 fields) in reverse order spills RecordSlots to heap.
    let wide = r#"{"f9":9,"f8":8,"f7":7,"f6":6,"f5":5,"f4":4,"f3":3,"f2":2,"f1":1,"f0":0}"#;
    let mut src = Source::json_str(wide).unwrap();
    src.record_begin(WIDE_RECORD).unwrap();
    let mut vals = Vec::new();
    while let Some(idx) = src.record_next().unwrap() {
        vals.push((idx, src.read_i64(0, 100).unwrap()));
    }
    assert_eq!(
        vals,
        (0..10)
            .map(|i| (i, i64::try_from(i).unwrap()))
            .collect::<Vec<_>>()
    );
}

#[test]
fn deeply_nested_reverse_order_records_decode_correctly() {
    fn read_node(src: &mut Source<'static>) -> i64 {
        src.record_begin(NESTED).unwrap();
        let mut id = 0;
        let mut child_sum = 0;
        let mut payload_sum = 0;
        while let Some(idx) = src.record_next().unwrap() {
            match idx {
                0 => id = src.read_i64(0, 1000).unwrap(),
                1 => {
                    src.seq_begin().unwrap();
                    while src.seq_next().unwrap() {
                        child_sum += read_node(src);
                    }
                }
                2 => {
                    src.seq_begin().unwrap();
                    while src.seq_next().unwrap() {
                        payload_sum += src.read_i64(0, 1000).unwrap();
                    }
                }
                _ => unreachable!(),
            }
        }
        id + child_sum + payload_sum
    }

    let depth = 60usize;
    let mut doc = r#"{"payload":[1,2,3],"child":[],"id":0}"#.to_owned();
    for d in 1..depth {
        doc = format!(r#"{{"payload":[],"child":[{doc}],"id":{d}}}"#);
    }
    let mut src = Source::new(Format::Json, doc.as_bytes()).unwrap();

    let expected: i64 = (0..i64::try_from(depth).unwrap()).sum::<i64>() + 6;
    assert_eq!(read_node(&mut src), expected);
}

#[test]
fn reject_unknown_fields_and_escaped_duplicate_keys() {
    let mut strict = Source::json_str(r#"{"id":1,"name":"ok","skip":1}"#)
        .unwrap()
        .reject_unknown_fields();
    let err = strict.record_begin(RECORD).unwrap_err();
    assert!(matches!(err, DecodeError::Invalid { .. }));
    assert!(err.to_string().contains(r#"unknown record field "skip""#));

    // Escaped duplicate key at wide-object scale (>16 keys), checking exact
    // second-occurrence offset recovery without `key_offsets`.
    let mut entries: Vec<String> = (0..20).map(|i| format!(r#""k{i:02}":{i}"#)).collect();
    let dup_token = r#""\u006b05":99"#;
    entries.push(dup_token.to_owned());
    let doc = format!("{{{}}}", entries.join(","));
    let expected_offset = doc.find(dup_token).unwrap();
    let err = Source::json_str(&doc).unwrap_err();
    assert!(
        matches!(err, DecodeError::Syntax { offset, .. } if offset == expected_offset)
            && err.to_string().contains(r#"duplicate key "k05""#),
        "unexpected error: {err} (expected offset {expected_offset})"
    );
}

#[test]
fn duplicate_key_reports_smallest_key_and_second_offset_below_and_above_16() {
    // Below the 16-entry small-map threshold: "b" repeats before "a", yet the
    // sorted rule reports "a" at its second occurrence.
    let small = r#"{"b":1,"b":2,"a":3,"a":4}"#;
    let small_offset = small.rfind(r#""a""#).unwrap();
    let err = Source::json_str(small).unwrap_err();
    assert!(
        matches!(err, DecodeError::Syntax { offset, .. } if offset == small_offset)
            && err.to_string().contains(r#"duplicate key "a""#),
        "small object: {err} (expected offset {small_offset})"
    );

    // Above the 16-entry threshold: identical ordering and offset semantics.
    let mut entries: Vec<String> = vec![r#""b":1"#.into(), r#""b":2"#.into()];
    for i in 0..16 {
        entries.push(format!(r#""m{i:02}":{i}"#));
    }
    entries.push(r#""a":3"#.into());
    entries.push(r#""a":4"#.into());
    let large = format!("{{{}}}", entries.join(","));
    let large_offset = large.rfind(r#""a""#).unwrap();
    let err = Source::json_str(&large).unwrap_err();
    assert!(
        matches!(err, DecodeError::Syntax { offset, .. } if offset == large_offset)
            && err.to_string().contains(r#"duplicate key "a""#),
        "large object: {err} (expected offset {large_offset})"
    );
}

#[test]
fn cbor_map_rejects_duplicate_collection_keys_regardless_of_entry_order() {
    use hew_codec::Value;

    // Two map keys that normalize to the same canonical map (different key
    // insertion order), in a small CBOR map (<= 16 entries) so collection keys
    // bypass the scalar pairwise loop and normalize once each.
    let key_a = Value::Map(vec![
        (Value::Int(1), Value::Int(10)),
        (Value::Int(2), Value::Int(20)),
    ]);
    let key_b = Value::Map(vec![
        (Value::Int(2), Value::Int(20)),
        (Value::Int(1), Value::Int(10)),
    ]);
    let doc = Value::Map(vec![(key_a, Value::Int(1)), (key_b, Value::Int(2))]);
    let mut encoded = Vec::new();
    ciborium::into_writer(&doc, &mut encoded).unwrap();

    let err = Source::new(Format::Cbor, &encoded).unwrap_err();
    assert!(
        matches!(err, DecodeError::Syntax { .. }) && err.to_string().contains("duplicate key map"),
        "expected duplicate collection key error, got: {err}"
    );
}

#[test]
fn hostile_shapes_wide_reverse_and_ignored_decode_accurately() {
    // 4,000-field object picking one field.
    let pick_members = [Member::new("k0000", 1, 0)];
    let pick_table = Table::new(&pick_members, true);
    let wide_fields: Vec<String> = (0..4000).map(|i| format!(r#""k{i:04}":{i}"#)).collect();
    let wide_doc = format!("{{{}}}", wide_fields.join(","));
    let mut src = Source::json_str(&wide_doc).unwrap();
    src.record_begin(pick_table).unwrap();
    assert_eq!(src.record_next().unwrap(), Some(0));
    assert_eq!(src.read_i64(i64::MIN, i64::MAX).unwrap(), 0);
    assert_eq!(src.record_next().unwrap(), None);

    // 200-line reverse-order order record.
    let line_members = [
        Member::new("sku", 1, 0),
        Member::new("quantity", 2, 0),
        Member::new("cents", 3, 0),
    ];
    let line_table = Table::new(&line_members, true);
    let order_members = [
        Member::new("id", 1, 0),
        Member::new("customer", 2, 0),
        Member::new("lines", 3, 0),
    ];
    let order_table = Table::new(&order_members, true);
    let rev_lines: Vec<String> = (0..200)
        .map(|i| {
            format!(
                r#"{{"cents":{},"quantity":{},"sku":"SKU-{i:04}"}}"#,
                100 + i,
                10 + i % 50
            )
        })
        .collect();
    let rev_doc = format!(
        r#"{{"lines":[{}],"customer":"Prairie Hardware Ltd.","id":1042}}"#,
        rev_lines.join(",")
    );
    let mut src = Source::json_str(&rev_doc).unwrap();
    src.record_begin(order_table).unwrap();
    let mut count = 0usize;
    while let Some(idx) = src.record_next().unwrap() {
        match idx {
            0 => assert_eq!(src.read_i64(i64::MIN, i64::MAX).unwrap(), 1042),
            1 => assert_eq!(
                src.with_str(str::to_owned).unwrap(),
                "Prairie Hardware Ltd."
            ),
            2 => {
                src.seq_begin().unwrap();
                while src.seq_next().unwrap() {
                    src.record_begin(line_table).unwrap();
                    while let Some(fi) = src.record_next().unwrap() {
                        match fi {
                            0 => {
                                let expected = format!("SKU-{count:04}");
                                assert_eq!(src.with_str(str::to_owned).unwrap(), expected);
                            }
                            1 => {
                                let expected = i64::try_from(10 + count % 50).unwrap();
                                assert_eq!(src.read_i64(i64::MIN, i64::MAX).unwrap(), expected);
                            }
                            2 => {
                                let expected = i64::try_from(100 + count).unwrap();
                                assert_eq!(src.read_i64(i64::MIN, i64::MAX).unwrap(), expected);
                            }
                            _ => unreachable!(),
                        }
                    }
                    count += 1;
                }
            }
            _ => unreachable!(),
        }
    }
    assert_eq!(count, 200);

    // 400 ignored nested objects before one extracted field.
    let small_members = [Member::new("id", 1, 0)];
    let small_table = Table::new(&small_members, true);
    let ignored_items: Vec<String> = (0..400)
        .map(|i| format!(r#"{{"a":{i},"b":"ignored-string-{i}","c":[1,2,3,4]}}"#))
        .collect();
    let ignored_doc = format!(r#"{{"ignored":[{}],"id":42}}"#, ignored_items.join(","));
    let mut src = Source::json_str(&ignored_doc).unwrap();
    src.record_begin(small_table).unwrap();
    assert_eq!(src.record_next().unwrap(), Some(0));
    assert_eq!(src.read_i64(i64::MIN, i64::MAX).unwrap(), 42);
    assert_eq!(src.record_next().unwrap(), None);
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "72-case differential corpus pinned against baseline outputs"
)]
fn seventy_two_case_corpus_matches_baseline_messages_and_offsets() {
    use core::fmt::Write as _;

    const ENUM_MEMBERS: [Member<'static>; 2] = [
        Member::new("Empty", 1, 0),
        Member::new("Pair", 2, Member::PAYLOAD),
    ];
    const ENUM: Table<'static> = Table::new(&ENUM_MEMBERS, false);

    fn fmt_res<T: core::fmt::Debug>(res: Result<T, DecodeError>) -> String {
        match res {
            Ok(value) => format!("Ok({value:?})"),
            Err(error) => format!("Err({error})"),
        }
    }

    let mut actual: Vec<(&str, String)> = Vec::new();

    for &(label, doc, strict) in &[
        (
            "rec_in_order",
            r#"{"id":1,"name":"ok","opt":7,"skip":99}"#,
            false,
        ),
        (
            "rec_reverse",
            r#"{"skip":9,"opt":null,"name":"rev","id":-42}"#,
            false,
        ),
        (
            "rec_escaped_keys",
            r#"{"\u0069d":5,"n\u0061me":"esc\n\"\\😀"}"#,
            false,
        ),
        ("rec_absent_opt", r#"{"id":1,"name":"a"}"#, false),
        ("rec_missing_req", r#"{"id":1}"#, false),
        (
            "rec_unknown_allowed",
            r#"{"extra":[1,{"k":"v"}],"id":2,"name":"b","tail":true}"#,
            false,
        ),
        (
            "rec_unknown_rejected",
            r#"{"id":2,"name":"b","bogus":1}"#,
            true,
        ),
        (
            "rec_skip_rejected_when_strict",
            r#"{"id":2,"name":"b","skip":1}"#,
            true,
        ),
        (
            "rec_early_type_and_late_syntax",
            r#"{"id":"wrong","name":"ok", BAD}"#,
            false,
        ),
        (
            "rec_early_type_and_late_dup",
            r#"{"id":"wrong","name":"ok","x":1,"x":2}"#,
            false,
        ),
        (
            "rec_early_type_and_late_escaped_dup",
            r#"{"id":"wrong","name":"a","\u0061":1,"a":2}"#,
            false,
        ),
        (
            "rec_early_type_and_late_trailing",
            r#"{"id":"wrong","name":"ok"} trailing"#,
            false,
        ),
        ("rec_type_not_map", "[1,2]", false),
        ("rec_float_for_int", r#"{"id":1.0,"name":"ok"}"#, false),
        ("rec_exp_for_int", r#"{"id":1e2,"name":"ok"}"#, false),
        (
            "rec_range_i64_max",
            r#"{"id":9223372036854775807,"name":"ok"}"#,
            false,
        ),
        (
            "rec_range_i64_min",
            r#"{"id":-9223372036854775808,"name":"ok"}"#,
            false,
        ),
        (
            "rec_range_i64_overflow",
            r#"{"id":9223372036854775808,"name":"ok"}"#,
            false,
        ),
        (
            "rec_i128_overflow_to_float",
            r#"{"id":999999999999999999999999999999999999999,"name":"ok"}"#,
            false,
        ),
        ("rec_f64_overflow", r#"{"id":1e400,"name":"ok"}"#, false),
        (
            "rec_dup_order_smallest",
            r#"{"b":1,"a":2,"b":3,"a":4}"#,
            false,
        ),
        (
            "rec_dup_inner_first",
            r#"{"x":1,"x":{"k":[{"in":1,"in":2}]}}"#,
            false,
        ),
        ("rec_dup_surrogate", r#"{"\ud83d\ude00":1,"😀":2}"#, false),
        ("rec_invalid_escape", r#"{"id":1,"name":"\q"}"#, false),
        (
            "rec_unpaired_surrogate",
            r#"{"id":1,"name":"\ud800"}"#,
            false,
        ),
        ("rec_control_char", "{\"id\":1,\"name\":\"\x01\"}", false),
        ("rec_unterminated", r#"{"id":1,"name":"abc"#, false),
        ("rec_empty_obj", "{}", false),
    ] {
        let res = (|| -> Result<String, DecodeError> {
            let mut src = Source::new(Format::Json, doc.as_bytes())?;
            if strict {
                src = src.reject_unknown_fields();
            }
            src.record_begin(RECORD)?;
            let mut out = String::new();
            while let Some(idx) = src.record_next()? {
                match idx {
                    0 => write!(out, "id={};", src.read_i64(i64::MIN, i64::MAX)?).unwrap(),
                    1 => write!(out, "name={:?};", src.read_str()?).unwrap(),
                    2 => {
                        if src.is_null()? {
                            out.push_str("opt=None;");
                        } else {
                            write!(out, "opt=Some({});", src.read_i64(i64::MIN, i64::MAX)?)
                                .unwrap();
                        }
                    }
                    3 => {
                        src.read_unit()?;
                        out.push_str("skip=();");
                    }
                    _ => unreachable!(),
                }
            }
            Ok(out)
        })();
        actual.push((label, fmt_res(res)));
    }

    for &(label, doc) in &[
        ("enum_unit", r#""Empty""#),
        ("enum_unit_escaped", r#""\u0045mpty""#),
        ("enum_payload", r#"{"Pair":[1,2]}"#),
        ("enum_unknown_str", r#""Nope""#),
        ("enum_unknown_map", r#"{"Nope":1}"#),
        ("enum_unknown_int", "42"),
        ("enum_unit_with_payload", r#"{"Empty":1}"#),
        ("enum_payload_without_map", r#""Pair""#),
        ("enum_map_empty", "{}"),
        ("enum_map_two", r#"{"Pair":[1,2],"Other":3}"#),
        ("enum_wrong_type_bool", "true"),
        ("enum_wrong_type_float", "1.5"),
    ] {
        let res = (|| -> Result<String, DecodeError> {
            let mut src = Source::json(doc.as_bytes())?;
            let idx = src.variant(ENUM)?;
            let desc = if idx == 0 {
                "Empty".to_owned()
            } else {
                src.tuple_begin(2)?;
                assert!(src.seq_next()?);
                let a = src.read_i64(i64::MIN, i64::MAX)?;
                assert!(src.seq_next()?);
                let b = src.read_i64(i64::MIN, i64::MAX)?;
                assert!(!src.seq_next()?);
                format!("Pair({a},{b})")
            };
            src.variant_end()?;
            Ok(desc)
        })();
        actual.push((label, fmt_res(res)));
    }

    for &(label, doc) in &[
        ("f64_normal", "3.25"),
        ("f64_int", "42"),
        ("f64_nan", r#""NaN""#),
        ("f64_inf", r#""Infinity""#),
        ("f64_ninf", r#""-Infinity""#),
        ("f64_bad_str", r#""nope""#),
        ("f64_bad_bool", "true"),
    ] {
        let res = Source::json(doc.as_bytes()).and_then(|mut s| s.read_f64());
        let text = match res {
            Ok(v) if v.is_nan() => "Ok(NaN)".to_owned(),
            Ok(v) => format!("Ok({v})"),
            Err(e) => format!("Err({e})"),
        };
        actual.push((label, text));
    }

    for &(label, doc) in &[
        ("char_ok", r#""é""#),
        ("char_esc", r#""\n""#),
        ("char_empty", r#""""#),
        ("char_two", r#""ab""#),
        ("char_int", "1"),
    ] {
        actual.push((
            label,
            fmt_res(Source::json(doc.as_bytes()).and_then(|mut s| s.read_char())),
        ));
    }

    for &(label, doc) in &[
        ("bytes_ok", r#""aGVsbG8=""#),
        ("bytes_bad", r#""not base64!!!""#),
        ("bytes_int", "5"),
    ] {
        actual.push((
            label,
            fmt_res(Source::json(doc.as_bytes()).and_then(|mut s| s.read_bytes())),
        ));
    }

    for &(label, doc) in &[
        ("set_ok", "[1,2,3]"),
        ("set_dup_scalar", "[1,2,1]"),
        ("set_dup_obj_order", r#"[{"a":1,"b":2},{"b":2,"a":1}]"#),
        ("set_not_seq", "{}"),
    ] {
        let res = (|| -> Result<Vec<i64>, DecodeError> {
            let mut src = Source::json(doc.as_bytes())?;
            let len = src.set_begin()?;
            let mut values = Vec::with_capacity(len);
            while src.seq_next()? {
                if doc.contains('{') {
                    let _ = src.read_any()?;
                } else {
                    values.push(src.read_i64(i64::MIN, i64::MAX)?);
                }
            }
            Ok(values)
        })();
        actual.push((label, fmt_res(res)));
    }

    for &(label, doc) in &[
        ("str_map_ok", r#"{"b":2,"a":1}"#),
        ("str_map_empty", "{}"),
        ("str_map_bad", "[]"),
    ] {
        let res = (|| -> Result<Vec<(String, i64)>, DecodeError> {
            let mut src = Source::json(doc.as_bytes())?;
            let _ = src.map_begin(true)?;
            let mut entries = Vec::new();
            while src.map_next()? {
                let k = src.read_str()?;
                let v = src.read_i64(i64::MIN, i64::MAX)?;
                entries.push((k, v));
            }
            Ok(entries)
        })();
        actual.push((label, fmt_res(res)));
    }

    for &(label, doc) in &[
        ("pair_map_ok", r#"[[1,"a"],[2,"b"]]"#),
        ("pair_map_dup", r#"[[1,"a"],[1,"b"]]"#),
        ("pair_map_short", "[[1]]"),
        ("pair_map_long", r#"[[1,"a",3]]"#),
        ("pair_map_not_pair", "[1]"),
        ("pair_map_not_seq", "{}"),
    ] {
        let res = (|| -> Result<Vec<(i64, String)>, DecodeError> {
            let mut src = Source::json(doc.as_bytes())?;
            let _ = src.map_begin(false)?;
            let mut entries = Vec::new();
            while src.map_next()? {
                let k = src.read_i64(i64::MIN, i64::MAX)?;
                let v = src.read_str()?;
                entries.push((k, v));
            }
            Ok(entries)
        })();
        actual.push((label, fmt_res(res)));
    }

    let d127 = format!("{}{}", "[".repeat(127), "]".repeat(127));
    let d128 = format!("{}{}", "[".repeat(128), "]".repeat(128));
    actual.push((
        "depth_127",
        fmt_res(Source::json(d127.as_bytes()).map(|_| ())),
    ));
    actual.push((
        "depth_128",
        fmt_res(Source::json(d128.as_bytes()).map(|_| ())),
    ));
    actual.push((
        "invalid_utf8",
        fmt_res(Source::json(b"{\"k\":\"abc\xffdef\"}").map(|_| ())),
    ));
    let any_doc = r#"{"n":null,"b":true,"f":false,"i":-123,"fl":1.5,"s":"hi\n","a":[1,{"k":"v"}]}"#;
    actual.push((
        "read_any",
        fmt_res(Source::json(any_doc.as_bytes()).and_then(|mut s| s.read_any())),
    ));

    let expected: &[(&str, &str)] = &[
        (
            "rec_in_order",
            r#"Ok("id=1;name=\"ok\";opt=Some(7);skip=();")"#,
        ),
        (
            "rec_reverse",
            r#"Ok("id=-42;name=\"rev\";opt=None;skip=();")"#,
        ),
        (
            "rec_escaped_keys",
            r#"Ok("id=5;name=\"esc\\n\\\"\\\\😀\";opt=None;skip=();")"#,
        ),
        (
            "rec_absent_opt",
            r#"Ok("id=1;name=\"a\";opt=None;skip=();")"#,
        ),
        ("rec_missing_req", "Err(Missing: .name)"),
        (
            "rec_unknown_allowed",
            r#"Ok("id=2;name=\"b\";opt=None;skip=();")"#,
        ),
        (
            "rec_unknown_rejected",
            r#"Err(Invalid: unknown record field "bogus")"#,
        ),
        (
            "rec_skip_rejected_when_strict",
            r#"Err(Invalid: unknown record field "skip")"#,
        ),
        (
            "rec_early_type_and_late_syntax",
            "Err(Syntax: line 1, column 28: expected a string key)",
        ),
        (
            "rec_early_type_and_late_dup",
            r#"Err(Syntax: line 1, column 33: duplicate key "x")"#,
        ),
        (
            "rec_early_type_and_late_escaped_dup",
            r#"Err(Syntax: line 1, column 37: duplicate key "a")"#,
        ),
        (
            "rec_early_type_and_late_trailing",
            "Err(Syntax: line 1, column 28: trailing characters after the value)",
        ),
        (
            "rec_type_not_map",
            "Err(Type: expected map, found sequence)",
        ),
        (
            "rec_float_for_int",
            "Err(Type: .id: expected integer, found float)",
        ),
        (
            "rec_exp_for_int",
            "Err(Type: .id: expected integer, found float)",
        ),
        (
            "rec_range_i64_max",
            r#"Ok("id=9223372036854775807;name=\"ok\";opt=None;skip=();")"#,
        ),
        (
            "rec_range_i64_min",
            r#"Ok("id=-9223372036854775808;name=\"ok\";opt=None;skip=();")"#,
        ),
        (
            "rec_range_i64_overflow",
            "Err(Range: .id: 9223372036854775808 does not fit i64)",
        ),
        (
            "rec_i128_overflow_to_float",
            "Err(Type: .id: expected integer, found float)",
        ),
        (
            "rec_f64_overflow",
            "Err(Syntax: line 1, column 7: number out of range for a float)",
        ),
        (
            "rec_dup_order_smallest",
            r#"Err(Syntax: line 1, column 20: duplicate key "a")"#,
        ),
        (
            "rec_dup_inner_first",
            r#"Err(Syntax: line 1, column 26: duplicate key "in")"#,
        ),
        (
            "rec_dup_surrogate",
            r#"Err(Syntax: line 1, column 19: duplicate key "😀")"#,
        ),
        (
            "rec_invalid_escape",
            "Err(Syntax: line 1, column 18: invalid escape)",
        ),
        (
            "rec_unpaired_surrogate",
            "Err(Syntax: line 1, column 17: unpaired surrogate)",
        ),
        (
            "rec_control_char",
            "Err(Syntax: line 1, column 17: control character in string)",
        ),
        (
            "rec_unterminated",
            "Err(Syntax: line 1, column 20: unterminated string)",
        ),
        ("rec_empty_obj", "Err(Missing: .id)"),
        ("enum_unit", r#"Ok("Empty")"#),
        ("enum_unit_escaped", r#"Ok("Empty")"#),
        ("enum_payload", r#"Ok("Pair(1,2)")"#),
        (
            "enum_unknown_str",
            "Err(UnknownVariant: no variant named Nope)",
        ),
        (
            "enum_unknown_map",
            "Err(UnknownVariant: no variant named Nope)",
        ),
        (
            "enum_unknown_int",
            "Err(UnknownVariant: no variant named 42)",
        ),
        (
            "enum_unit_with_payload",
            "Err(Type: expected unit variant Empty, found map)",
        ),
        (
            "enum_payload_without_map",
            "Err(Type: expected Pair with a payload, found string)",
        ),
        (
            "enum_map_empty",
            "Err(Type: expected map of one entry, found map of 0)",
        ),
        (
            "enum_map_two",
            "Err(Type: expected map of one entry, found map of 2)",
        ),
        (
            "enum_wrong_type_bool",
            "Err(Type: expected variant, found bool)",
        ),
        (
            "enum_wrong_type_float",
            "Err(Type: expected variant, found float)",
        ),
        ("f64_normal", "Ok(3.25)"),
        ("f64_int", "Ok(42)"),
        ("f64_nan", "Ok(NaN)"),
        ("f64_inf", "Ok(inf)"),
        ("f64_ninf", "Ok(-inf)"),
        ("f64_bad_str", "Err(Type: expected float, found string)"),
        ("f64_bad_bool", "Err(Type: expected float, found bool)"),
        ("char_ok", "Ok('é')"),
        ("char_esc", r"Ok('\n')"),
        ("char_empty", "Err(Type: expected char, found string)"),
        ("char_two", "Err(Type: expected char, found string)"),
        ("char_int", "Err(Type: expected char, found integer)"),
        ("bytes_ok", "Ok([104, 101, 108, 108, 111])"),
        (
            "bytes_bad",
            "Err(Type: expected base64 string, found string)",
        ),
        (
            "bytes_int",
            "Err(Type: expected base64 string, found integer)",
        ),
        ("set_ok", "Ok([1, 2, 3])"),
        ("set_dup_scalar", "Err(Duplicate: 1 repeats)"),
        ("set_dup_obj_order", "Err(Duplicate: map repeats)"),
        ("set_not_seq", "Err(Type: expected sequence, found map)"),
        ("str_map_ok", r#"Ok([("b", 2), ("a", 1)])"#),
        ("str_map_empty", "Ok([])"),
        ("str_map_bad", "Err(Type: expected map, found sequence)"),
        ("pair_map_ok", r#"Ok([(1, "a"), (2, "b")])"#),
        ("pair_map_dup", "Err(Duplicate: 1 repeats)"),
        (
            "pair_map_short",
            "Err(Type: [0]: expected [key, value] pair, found sequence)",
        ),
        (
            "pair_map_long",
            "Err(Type: [0]: expected [key, value] pair, found sequence)",
        ),
        (
            "pair_map_not_pair",
            "Err(Type: [0]: expected [key, value] pair, found integer)",
        ),
        (
            "pair_map_not_seq",
            "Err(Type: expected sequence of [key, value] pairs, found map)",
        ),
        ("depth_127", "Ok(())"),
        (
            "depth_128",
            "Err(Syntax: line 1, column 128: nesting exceeds the limit of 127)",
        ),
        (
            "invalid_utf8",
            "Err(Syntax: line 1, column 10: invalid UTF-8)",
        ),
        (
            "read_any",
            r#"Ok(Map([(Str("n"), Null), (Str("b"), Bool(true)), (Str("f"), Bool(false)), (Str("i"), Int(-123)), (Str("fl"), Float(1.5)), (Str("s"), Str("hi\n")), (Str("a"), Seq([Int(1), Map([(Str("k"), Str("v"))])]))]))"#,
        ),
    ];

    assert_eq!(actual.len(), 72);
    assert_eq!(actual.len(), expected.len());
    for ((label, got), &(exp_label, want)) in actual.iter().zip(expected) {
        assert_eq!(*label, exp_label);
        assert_eq!(got, want, "case {label}");
    }
}
