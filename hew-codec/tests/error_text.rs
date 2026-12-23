//! The exact text, path and offset of decode errors.

use hew_codec::{DecodeError, Format, Member, Source, Table, Value};

fn syntax(format: Format, input: &[u8]) -> String {
    Source::new(format, input).unwrap_err().to_string()
}

fn json(text: &str) -> Source<'static> {
    Source::new(Format::Json, text.as_bytes()).unwrap()
}

#[test]
fn json_duplicate_keys_name_the_decoded_key_and_its_second_offset() {
    let cases = [
        (
            r#"{"a":1,"a":2}"#,
            r#"Syntax: line 1, column 8: duplicate key "a""#,
        ),
        // Escapes compare and render as the text they decode to.
        (
            r#"{"a":1,"\u0061":2}"#,
            r#"Syntax: line 1, column 8: duplicate key "a""#,
        ),
        (
            r#"{"\u0061":1,"b":0,"a":2}"#,
            r#"Syntax: line 1, column 19: duplicate key "a""#,
        ),
        (
            r#"{"\ud83d\ude00":1,"😀":2}"#,
            r#"Syntax: line 1, column 19: duplicate key "😀""#,
        ),
        (
            r#"{"q\"\n":1,"q\u0022\u000a":2}"#,
            r#"Syntax: line 1, column 12: duplicate key "q\"\n""#,
        ),
        (
            r#"{"":1,"":2}"#,
            r#"Syntax: line 1, column 7: duplicate key """#,
        ),
        // The smallest repeated key is named, at its own second occurrence.
        (
            r#"{"b":1,"a":1,"b":2,"a":2}"#,
            r#"Syntax: line 1, column 20: duplicate key "a""#,
        ),
        (
            r#"{"a":1,"a":2,"a":3}"#,
            r#"Syntax: line 1, column 8: duplicate key "a""#,
        ),
        // An inner object is refused before the object around it.
        (
            r#"{"x":1,"x":{"k":[{"in":1,"in":2}]}}"#,
            r#"Syntax: line 1, column 26: duplicate key "in""#,
        ),
        (
            "{\n  \"a\": 1,\n  \"a\": 2\n}",
            r#"Syntax: line 3, column 3: duplicate key "a""#,
        ),
    ];
    for (input, expected) in cases {
        assert_eq!(syntax(Format::Json, input.as_bytes()), expected, "{input}");
    }
    // Keys that differ only after decoding stay distinct.
    json(r#"{"a":1,"\\u0061":2,"A":3}"#);
}

#[test]
fn a_wide_object_reports_the_same_duplicate() {
    let mut fields: Vec<String> = (0..64).rev().map(|n| format!("\"k{n:02}\":{n}")).collect();
    fields.push(r#""k40":0"#.into());
    fields.push(r#""k07":0"#.into());
    let input = format!("{{{}}}", fields.join(","));
    let offset = input.rfind(r#""k07""#).unwrap();
    assert_eq!(
        syntax(Format::Json, input.as_bytes()),
        format!(
            "Syntax: line 1, column {}: duplicate key \"k07\"",
            offset + 1
        )
    );
}

#[test]
fn binary_duplicate_keys_of_every_kind_are_named() {
    let map = |keys: &[&[u8]]| {
        let mut bytes = vec![0xa0 | u8::try_from(keys.len()).unwrap()];
        for key in keys {
            bytes.extend_from_slice(key);
            bytes.push(0);
        }
        bytes
    };
    let reason = |keys: &[&[u8]]| match Source::new(Format::Cbor, &map(keys)) {
        Err(DecodeError::Syntax { reason, .. }) => reason,
        other => panic!("{other:?}"),
    };
    let nan = &[0xf9, 0x7e, 0x00][..];
    for (keys, name) in [
        (&[&[0x05][..], &[0x05]][..], "5"),
        (&[&[0xf5][..], &[0xf5]], "true"),
        (&[&[0xf6][..], &[0xf6]], "null"),
        (&[nan, nan], "float"),
        (&[&[0x41, 0x61][..], &[0x41, 0x61]], "bytes"),
        (&[&[0x81, 0x01][..], &[0x81, 0x01]], "sequence"),
        // {1: 1, 2: 2} and {2: 2, 1: 1}
        (&[&[0xa2, 1, 1, 2, 2][..], &[0xa2, 2, 2, 1, 1]], "map"),
        // Integers order before strings whatever the input order.
        (&[&[0x61, b'a'][..], &[0x61, b'a'], &[0x05], &[0x05]], "5"),
    ] {
        assert!(
            reason(keys).ends_with(&format!("duplicate key {name}")),
            "{}",
            reason(keys)
        );
    }
    // 0.0 and -0.0 are different keys, as are 5 and "5".
    for keys in [
        [&[0xf9, 0x00, 0x00][..], &[0xf9, 0x80, 0x00]],
        [&[0x05][..], &[0x61, b'5']],
    ] {
        assert!(Source::new(Format::Cbor, &map(&keys)).is_ok());
    }
}

const LINE: [Member<'static>; 2] = [Member::new("sku", 1, 0), Member::new("qty", 2, 0)];
const SHAPE: [Member<'static>; 1] = [Member::new("Rect", 1, Member::PAYLOAD)];
const ORDER: [Member<'static>; 1] = [Member::new("lines", 1, 0)];

#[test]
fn paths_join_fields_indices_keys_and_variants() {
    let (order, shape, line) = (
        Table::new(&ORDER, false),
        Table::new(&SHAPE, false),
        Table::new(&LINE, false),
    );
    let mut source = json(r#"{"lines":[0,{"q\"é\n":{"Rect":{"sku":"x"}}}]}"#);
    assert_eq!(source.path(), "");
    source.record_begin(order).unwrap();
    source.record_next().unwrap();
    assert_eq!(source.path(), ".lines");
    source.seq_begin().unwrap();
    source.seq_next().unwrap();
    assert_eq!(source.path(), ".lines[0]");
    source.read_i64(0, 9).unwrap();
    assert_eq!(source.path(), ".lines");
    source.seq_next().unwrap();
    source.map_begin(true).unwrap();
    source.map_next().unwrap();
    assert_eq!(source.path(), ".lines[1]");
    source.read_str().unwrap();
    assert_eq!(source.path(), r#".lines[1]["q\"é\n"]"#);
    source.variant(shape).unwrap();
    source.record_begin(line).unwrap();
    source.record_next().unwrap();
    assert_eq!(source.path(), r#".lines[1]["q\"é\n"].Rect.sku"#);
    source.read_str().unwrap();
    assert_eq!(
        source.record_next().unwrap_err().to_string(),
        r#"Missing: .lines[1]["q\"é\n"].Rect.qty"#
    );
}

#[test]
fn pair_form_paths_render_each_key_kind() {
    for (key, segment) in [
        ("7", "[7]"),
        ("-7", "[-7]"),
        ("true", "[true]"),
        ("null", "[null]"),
        ("1.5", "[float]"),
        ("[1]", "[sequence]"),
        (r#"{"a":1}"#, "[map]"),
    ] {
        let mut source = json(&format!("[[{key},0]]"));
        source.map_begin(false).unwrap();
        source.map_next().unwrap();
        source.read_any().unwrap();
        assert_eq!(source.path(), segment);
        assert_eq!(
            source.read_str().unwrap_err().to_string(),
            format!("Type: {segment}: expected string, found integer")
        );
    }
    let duplicate = |text: &str| json(text).map_begin(false).unwrap_err().to_string();
    assert_eq!(
        duplicate(r#"[["b",1],["b",2]]"#),
        r#"Duplicate: "b" repeats"#
    );
    assert_eq!(
        duplicate("[[2,1],[1,1],[2,2],[1,2]]"),
        "Duplicate: 1 repeats"
    );
}

#[test]
fn a_walk_duplicate_names_its_own_element_or_key() {
    // The walk asks after reading the element, when the path is its container's.
    let mut source = json(r#"{"lines":["x\n",3,true,null,[4,"in"]]}"#);
    source.record_begin(Table::new(&ORDER, false)).unwrap();
    source.record_next().unwrap();
    source.set_begin().unwrap();
    for name in [r#""x\n""#, "3", "true", "null"] {
        source.seq_next().unwrap();
        source.read_any().unwrap();
        assert_eq!(
            source.duplicate().to_string(),
            format!("Duplicate: .lines: {name} repeats")
        );
    }
    source.seq_next().unwrap();
    assert_eq!(
        source.duplicate().to_string(),
        "Duplicate: .lines[4]: sequence repeats"
    );
    source.seq_begin().unwrap();
    source.seq_next().unwrap();
    source.read_any().unwrap();
    source.seq_next().unwrap();
    source.read_any().unwrap();
    assert!(!source.seq_next().unwrap());
    assert_eq!(
        source.duplicate().to_string(),
        "Duplicate: .lines: sequence repeats"
    );

    let mut source = json(r#"{"k\t":0}"#);
    source.map_begin(true).unwrap();
    source.map_next().unwrap();
    assert_eq!(
        source.duplicate().to_string(),
        r#"Duplicate: "k\t" repeats"#
    );
    source.read_str().unwrap();
    source.read_any().unwrap();
    assert_eq!(
        source.duplicate().to_string(),
        r#"Duplicate: "k\t" repeats"#
    );
}

#[test]
fn a_walk_duplicate_ignores_what_its_value_held() {
    // {"k": [1, {"in": ["deep"]}]}, as each format spells it.
    let documents: [(Format, &[u8]); 5] = [
        (Format::Json, br#"{"k":[1,{"in":["deep"]}]}"#),
        (Format::Yaml, b"k: [1, {in: [deep]}]"),
        (Format::Toml, br#"k = [1, {in = ["deep"]}]"#),
        (Format::Cbor, b"\xa1\x61k\x82\x01\xa1\x62in\x81\x64deep"),
        (Format::Msgpack, b"\x81\xa1k\x92\x01\x81\xa2in\x91\xa4deep"),
    ];
    for (format, input) in documents {
        let mut source = Source::new(format, input).unwrap();
        let named = |source: &Source<'_>| source.duplicate().to_string();
        source.map_begin(true).unwrap();
        source.map_next().unwrap();
        source.read_str().unwrap();
        source.set_begin().unwrap();
        source.seq_next().unwrap();
        source.read_i64(0, 9).unwrap();
        source.seq_next().unwrap();
        source.map_begin(true).unwrap();
        source.map_next().unwrap();
        source.read_str().unwrap();
        source.set_begin().unwrap();
        source.seq_next().unwrap();
        source.read_str().unwrap();
        assert_eq!(
            named(&source),
            r#"Duplicate: ["k"][1]["in"]: "deep" repeats"#
        );
        assert!(!source.seq_next().unwrap());
        assert_eq!(named(&source), r#"Duplicate: ["k"][1]: "in" repeats"#);
        assert!(!source.map_next().unwrap());
        assert_eq!(named(&source), r#"Duplicate: ["k"]: map repeats"#);
        assert!(!source.seq_next().unwrap());
        assert_eq!(named(&source), r#"Duplicate: "k" repeats"#, "{format:?}");
    }
}

#[test]
fn unknown_fields_and_type_errors_keep_their_text() {
    let mut source = Source::from_value(
        Format::Json,
        Value::Map(vec![(Value::Str("z\"".into()), Value::Null)]),
    )
    .reject_unknown_fields();
    assert_eq!(
        source
            .record_begin(Table::new(&LINE, false))
            .unwrap_err()
            .to_string(),
        r#"Invalid: unknown record field "z\"""#
    );
}
