//! Contract validation and comparison without a transport.
use hew_codec::contract::{
    Comparison, Contract, Key, Member, Payload, Shape, Signature, Table, MAX_BYTES,
};

fn tree() -> Contract {
    Contract::single(
        "tree.Store.put",
        Signature {
            arguments: vec![],
            request: vec!["Tree".into()],
            reply: "unit".into(),
            fails: false,
        },
        [
            (
                "Tree".into(),
                Shape::Record(Table {
                    tagged: true,
                    open: false,
                    version: Some(1),
                    reserved: vec![2],
                    members: vec![Member {
                        label: "children".into(),
                        key: Key::Tag(1),
                        flags: 0,
                        value: "Vec<Tree>".into(),
                    }],
                }),
            ),
            ("Vec<Tree>".into(), Shape::Vector("Tree".into())),
            ("unit".into(), Shape::Unit),
        ]
        .into(),
    )
    .unwrap()
}

fn record(contract: &mut Contract) -> &mut Table<String> {
    let Shape::Record(table) = contract.schemas.get_mut("Tree").unwrap() else {
        panic!("record")
    };
    table
}

#[test]
fn recursive_contracts_compare_shared_edges_and_report_the_operation_and_member() {
    let old = tree();
    let mut current = Contract::decode(&old.encode().unwrap()).unwrap();
    // A rename keeps the number, so it is compatible but no longer exact.
    record(&mut current).members[0].label = "branches".into();
    assert_ne!(old, current);
    current.compare(&old, Comparison::Admission).unwrap();
    record(&mut current).members[0].key = Key::Tag(3);
    let issue = current.compare(&old, Comparison::Admission).unwrap_err();
    assert_eq!(issue.operation.as_deref(), Some("tree.Store.put"));
    assert_eq!(issue.path, ["Tree", "children"]);
}

#[test]
fn declared_versions_disambiguate_reservation_reuse() {
    let mut previous = tree();
    let mut current = tree();
    let table = record(&mut current);
    table.version = Some(2);
    table.reserved.clear();
    table.members.push(Member {
        label: "note".into(),
        key: Key::Tag(2),
        flags: hew_codec::Member::ACCEPT_ABSENT | hew_codec::Member::OMIT_NULL,
        value: "Option<string>".into(),
    });
    current
        .schemas
        .insert("Option<string>".into(), Shape::Option("string".into()));
    current.schemas.insert("string".into(), Shape::Scalar(None));
    assert!(current.valid());
    assert!(current.compare(&previous, Comparison::Admission).is_err());
    assert!(previous.compare(&current, Comparison::Admission).is_err());
    record(&mut previous).version = Some(3);
    previous.compare(&current, Comparison::Against).unwrap();
    current.compare(&previous, Comparison::Admission).unwrap();
}

#[test]
fn descriptors_refuse_duplicate_keys_dangling_edges_invalid_shapes_and_trailing_bytes() {
    let mut encoded = tree().encode().unwrap();
    assert!(encoded.len() < serde_json::to_vec(&tree()).unwrap().len());
    // Duplicate the only key/value pair in the operations fixmap.
    let offset = encoded.iter().position(|&byte| byte == 0x81).unwrap();
    let end = encoded.iter().position(|&byte| byte == 0x83).unwrap();
    let mut duplicate = encoded.clone();
    duplicate[offset] = 0x82;
    duplicate.splice(end..end, encoded[offset + 1..end].iter().copied());
    assert!(Contract::decode(&duplicate).is_err());
    encoded.push(0);
    assert!(Contract::decode(&encoded).is_err());
    assert!(Contract::decode(&vec![0; MAX_BYTES + 1]).is_err());
    for corrupt in [
        (|c: &mut Contract| {
            c.schemas.remove("Vec<Tree>");
        }) as fn(&mut Contract),
        |c| {
            let t = record(c);
            t.members.push(t.members[0].clone());
        },
        |c| record(c).members[0].flags = hew_codec::Member::PAYLOAD,
        |c| record(c).reserved = vec![1],
        |c| record(c).open = true,
        |c| {
            c.schemas.insert("i64".into(), Shape::Scalar(None));
        },
        |c| c.owner = "other".into(),
        |c| {
            c.operations.clear();
        },
    ] {
        let mut contract = tree();
        corrupt(&mut contract);
        assert!(Contract::decode(&rmp_serde::to_vec(&contract).unwrap()).is_err());
    }
}

#[test]
fn tuples_need_their_canonical_name_and_cannot_name_themselves() {
    let mut contract = tree();
    let signature = contract.operations.values_mut().next().unwrap();
    signature.request.push("i64".into());
    contract
        .schemas
        .insert("i64".into(), Shape::Tuple(vec!["i64".into()]));
    assert!(!contract.valid());
    assert!(Contract::decode(&rmp_serde::to_vec(&contract).unwrap()).is_err());
}

#[test]
fn admission_checks_each_fresh_optional_number_independently() {
    let with_note = |tag| {
        let mut contract = tree();
        record(&mut contract).members.push(Member {
            label: format!("note{tag}"),
            key: Key::Tag(tag),
            flags: hew_codec::Member::ACCEPT_ABSENT | hew_codec::Member::OMIT_NULL,
            value: "Option<string>".into(),
        });
        contract
            .schemas
            .insert("Option<string>".into(), Shape::Option("string".into()));
        contract
            .schemas
            .insert("string".into(), Shape::Scalar(None));
        contract
    };
    let (left, right) = (with_note(3), with_note(4));
    left.compare(&right, Comparison::Admission).unwrap();
    right.compare(&left, Comparison::Admission).unwrap();
    assert!(left.compare(&right, Comparison::Against).is_err());
    let mut moved = right;
    record(&mut moved).members[1].label = "note3".into();
    assert!(left.compare(&moved, Comparison::Admission).is_err());
}

#[test]
fn admission_rejects_a_label_moved_onto_a_shared_number_in_either_direction() {
    use hew_codec::contract::compare_shape;
    let field = |label: &str, tag| Member {
        label: label.into(),
        key: Key::Tag(tag),
        flags: hew_codec::Member::ACCEPT_ABSENT | hew_codec::Member::OMIT_NULL,
        value: "Option<string>".into(),
    };
    for version in [None, Some(1)] {
        let shape = |members| {
            Shape::Record(Table {
                tagged: true,
                open: false,
                version,
                reserved: vec![],
                members,
            })
        };
        for tag in 2..16 {
            let a = shape(vec![field("memo", 1), field("comment", tag)]);
            let b = shape(vec![field("memo", tag)]);
            for (old, new) in [(&a, &b), (&b, &a)] {
                let issue = compare_shape("Message", old, new, Comparison::Admission).unwrap_err();
                assert_eq!(issue.path, ["Message", "memo"]);
                assert!(issue.reason.contains("changed tag"));
            }
        }
    }
}

#[test]
fn distributed_operation_limit_is_inclusive() {
    use hew_codec::contract::MAX_OPERATIONS;
    let mut contract = tree();
    let signature = contract.operations["tree.Store.put"].clone();
    for i in 1..MAX_OPERATIONS {
        contract
            .operations
            .insert(format!("tree.Store.put{i}"), signature.clone());
    }
    let bytes = contract.encode().unwrap();
    assert_eq!(Contract::decode(&bytes).unwrap(), contract);
    contract
        .operations
        .insert("tree.Store.extra".into(), signature);
    assert!(contract.encode().is_err());
    assert!(Contract::decode(&rmp_serde::to_vec(&contract).unwrap()).is_err());
}

#[test]
fn differences_identify_openness_reservations_and_text_presence_separately() {
    use hew_codec::contract::compare_shape;
    let mut old = tree();
    let mut current = old.clone();
    record(&mut current).reserved.clear();
    let diff = current.compare(&old, Comparison::Against).unwrap_err();
    assert_eq!(diff.reason, "removed a reservation in `Tree` for @2");
    let empty = |open| {
        Shape::Enum(Table {
            tagged: true,
            version: None,
            open,
            reserved: vec![],
            members: vec![],
        })
    };
    let diff =
        compare_shape("Event", &empty(true), &empty(false), Comparison::Against).unwrap_err();
    assert_eq!(diff.reason, "changed openness of `Event`");
    let text = record(&mut old);
    text.tagged = false;
    text.reserved.clear();
    text.members = vec![Member {
        key: Key::Text("note".into()),
        label: "note".into(),
        flags: hew_codec::Member::ACCEPT_ABSENT,
        value: "Option<string>".into(),
    }];
    let mut removed = text.clone();
    removed.members.clear();
    let diff = compare_shape(
        "Note",
        &Shape::Record(text.clone()),
        &Shape::Record(removed),
        Comparison::Against,
    )
    .unwrap_err();
    assert_eq!(diff.reason, "removed optional field `Note.note`");
}

#[test]
fn admission_refuses_same_typed_members_that_exchange_numbers() {
    use hew_codec::contract::compare_shape;
    fn member<T>(label: &str, tag: u64, value: T) -> Member<T> {
        Member {
            label: label.into(),
            key: Key::Tag(tag),
            flags: 0,
            value,
        }
    }
    fn table<T>(mut members: Vec<Member<T>>) -> Table<T> {
        members.sort_by(|a, b| a.key.cmp(&b.key));
        Table {
            tagged: true,
            open: false,
            version: None,
            reserved: vec![],
            members,
        }
    }
    let field = |label, tag| member(label, tag, String::from("string"));
    let fields =
        |first, second| Shape::Record(table(vec![field("first", first), field("second", second)]));
    let variants = |low, high| {
        Shape::Enum(table(vec![
            member("Low", low, Payload::Unit),
            member("High", high, Payload::Unit),
        ]))
    };
    for (name, current, swapped) in [
        ("Pair", fields(1, 2), fields(2, 1)),
        ("Level", variants(0, 1), variants(1, 0)),
    ] {
        for mode in [Comparison::Admission, Comparison::Against] {
            for (old, new) in [(&current, &swapped), (&swapped, &current)] {
                let issue = compare_shape(name, old, new, mode).unwrap_err();
                assert!(issue.reason.contains("changed tag"), "{issue:?}");
            }
        }
        compare_shape(name, &current, &current.clone(), Comparison::Admission).unwrap();
    }
    // A rename that keeps each number is still admitted.
    let renamed = Shape::Record(table(vec![field("given", 1), field("family", 2)]));
    compare_shape("Pair", &fields(1, 2), &renamed, Comparison::Admission).unwrap();
}

#[test]
fn descriptors_refuse_missing_or_repeated_member_names() {
    for label in ["", "children"] {
        let mut contract = tree();
        let table = record(&mut contract);
        table.reserved.clear();
        table.members[0].label = label.into();
        let mut second = table.members[0].clone();
        second.key = Key::Tag(2);
        table.members.push(second);
        assert!(!contract.valid(), "{label:?}");
        assert!(Contract::decode(&rmp_serde::to_vec(&contract).unwrap()).is_err());
    }
}
