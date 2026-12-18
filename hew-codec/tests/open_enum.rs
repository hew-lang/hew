//! The unknown case consumes exactly one binary value and has no encoding.
use hew_codec::{DecodeError, Format, Member, Source, Table, Value};

#[test]
fn unknown_binary_tags_leave_the_next_element_readable() {
    let members = [Member::new("Known", 7, 0)];
    let table = Table::open_enum(&members);
    for format in [Format::Cbor, Format::Msgpack] {
        let mut reader = Source::from_value(
            format,
            Value::Seq(vec![
                Value::Map(vec![(Value::Int(0), Value::Seq(vec![Value::Null]))]),
                Value::Int(i128::from(u64::MAX)),
                Value::Int(7),
                Value::Int(42),
            ]),
        );
        assert_eq!(reader.seq_begin().unwrap(), 4);
        for index in [1, 1, 0] {
            assert!(reader.seq_next().unwrap());
            assert_eq!(reader.variant(table).unwrap(), index);
            if index == 1 {
                assert!(!reader.read_bytes().unwrap().is_empty());
            }
            reader.variant_end().unwrap();
        }
        assert!(reader.seq_next().unwrap());
        assert_eq!(reader.read_i64(0, 100).unwrap(), 42);
        assert!(!reader.seq_next().unwrap());
    }
}

#[test]
fn openness_does_not_relax_known_payloads_or_non_tag_keys() {
    let members = [
        Member::new("Unit", 0, 0),
        Member::new("Data", 7, Member::PAYLOAD),
    ];
    let table = Table::open_enum(&members);
    for value in [
        Value::Int(-1),
        Value::Int(i128::from(u64::MAX) + 1),
        Value::Str("Unknown".into()),
        Value::Map(vec![(Value::Int(0), Value::Null)]),
        Value::Map(vec![
            (Value::Int(1), Value::Null),
            (Value::Int(2), Value::Null),
        ]),
        Value::Int(7),
    ] {
        assert!(Source::from_value(Format::Cbor, value)
            .variant(table)
            .is_err());
    }
    assert!(matches!(
        Source::from_value(Format::Json, Value::Int(2)).variant(table),
        Err(DecodeError::UnknownVariant { .. })
    ));
    assert!(matches!(
        Source::from_value(Format::Cbor, Value::Int(2)).variant(Table::new(&members, true)),
        Err(DecodeError::UnknownVariant { .. })
    ));
}

#[test]
fn portable_unknown_is_decode_only() {
    use hew_codec::property::{Key, Node, Shape};
    let shape = Shape {
        root: 0,
        nodes: vec![Node::OpenVariant(vec![(
            Key {
                name: "A".into(),
                tag: Some(0),
                flags: 0,
            },
            None,
        )])],
        names: vec!["Narrow".into()],
        aggregates: vec![None],
        variants: vec![Some(0)],
        grouped_payloads: vec![false],
    };
    let decoded = hew_codec::typed::decode(&shape, Format::Cbor, &[0xa1, 2, 0x81, 22]).unwrap();
    assert_eq!(decoded.error, None);
    assert_eq!(decoded.value, serde_json::json!([1, [161, 2, 129, 22]]));
    assert!(matches!(
        hew_codec::typed::encode(&shape, Format::Cbor, &decoded.value),
        Err(DecodeError::Invalid { reason, .. }) if reason.contains("unknown wire variant")
    ));
}
