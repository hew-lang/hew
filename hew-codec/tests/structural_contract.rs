//! Contract validation and comparison without a transport.
use hew_codec::contract::{
    Comparison, Contract, Key, Member, Shape, Signature, Table, MAX_BYTES, MAX_OPERATIONS,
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
    record(&mut current).members[0].label = "branches".into();
    assert_eq!(old, current);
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
    let encoded = String::from_utf8(tree().encode().unwrap()).unwrap();
    let duplicate=encoded.replace(r#""operations":{"#,
        r#""operations":{"tree.Store.put":{"arguments":[],"request":[],"reply":"unit","fails":false},"#);
    assert!(Contract::decode(duplicate.as_bytes()).is_err());
    assert!(Contract::decode(format!("{encoded} ").as_bytes()).is_err());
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
            let signature = c.operations["tree.Store.put"].clone();
            for i in 0..MAX_OPERATIONS {
                c.operations
                    .insert(format!("tree.Store.put{i}"), signature.clone());
            }
        },
    ] {
        let mut contract = tree();
        corrupt(&mut contract);
        assert!(Contract::decode(&serde_json::to_vec(&contract).unwrap()).is_err());
    }
}
