use hew_types::error::TypeErrorKind;
use hew_types::{
    module_registry::ModuleRegistry, CallTarget, Checker, HashMapMethod, HashSetMethod,
    MethodTargetFamily, SpanKey, Ty, TypeCheckOutput,
};

fn check(source: &str) -> TypeCheckOutput {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "parse: {:#?}", parsed.errors);
    Checker::new(ModuleRegistry::new(Vec::new())).check_program(&parsed.program)
}

fn check_ok(source: &str) -> TypeCheckOutput {
    let output = check(source);
    assert!(output.errors.is_empty(), "checker: {:#?}", output.errors);
    output
}

#[test]
fn unbounded_element_cannot_escape_through_the_private_cursor_read() {
    let result = check("fn read<T>(items: Vec<T>) -> T { items.cursor_read(0) }");
    assert!(
        result
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UndefinedMethod
                && error.message.contains("cursor_read")),
        "{:?}",
        result.errors
    );
}

#[test]
fn only_std_builtins_can_access_physical_collection_slots() {
    for (ty, constructor, method) in [
        ("Vec<i64>", "[]", "cursor_is_unique()"),
        ("Vec<i64>", "[]", "cursor_read(0)"),
        ("HashSet<i64>", "HashSet.new()", "cursor_next(0)"),
        ("HashMap<i64, i64>", "HashMap.new()", "cursor_next(0)"),
        ("HashMap<i64, i64>", "HashMap.new()", "try_open_slot(0)"),
        ("HashMap<i64, i64>", "HashMap.new()", "refill_slot(0, 1, 2)"),
    ] {
        let result = check(&format!(
            "fn main() {{ var items: {ty} = {constructor}; items.{method}; }}"
        ));
        assert!(
            result
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::UndefinedMethod),
            "private slot operation {ty}.{method} must be hidden: {:?}",
            result.errors
        );
    }
}

#[test]
fn set_snapshot_has_the_canonical_element_result_and_dispatch() {
    let source = r#"type Member {
    name: string;
    rank: i64;
}

fn main() -> i64 {
    var members: HashSet<Member> = HashSet.new();
    members.insert(Member { name: "kept", rank: 7 });
    let snapshot: Vec<Member> = members.to_vec();
    members.clear();
    snapshot.len()
}
"#;
    let output = check_ok(source);
    let start = source.find("members.to_vec()").unwrap();
    let site = SpanKey::in_module(&(start..start + "members.to_vec()".len()), 0);
    assert_eq!(
        output.resolved_calls[&site].target,
        CallTarget::RuntimeCollection(MethodTargetFamily::HashSet(HashSetMethod::ToVec))
    );
    assert_eq!(
        output.expr_types[&site],
        Ty::builtin_named(
            hew_types::BuiltinType::Vec,
            vec![Ty::named_in(&output.defs, "Member", vec![])]
        )
    );
    assert!(
        !output.method_call_rewrites.contains_key(&site),
        "the existing typed collection dispatch must be the sole method authority"
    );
}

#[test]
fn set_snapshot_checks_arity_and_result_type() {
    for source in [
        "fn main() { let values: HashSet<i64> = HashSet.new(); values.to_vec(1); }",
        "fn main() { let values: HashSet<i64> = HashSet.new(); let snapshot: Vec<string> = values.to_vec(); }",
    ] {
        let output = check(source);
        assert!(!output.errors.is_empty(), "invalid snapshot call was admitted");
        assert!(
            !output.errors.iter().any(|error| error.kind == TypeErrorKind::UndefinedMethod),
            "to_vec must resolve before checking its arguments and result: {:#?}",
            output.errors
        );
    }
}

const MUTATIONS: &[(&str, &str, &str)] = &[
    ("Vec<i64>", "Vec.new()", "push(1)"),
    ("Vec<i64>", "Vec.new()", "pop()"),
    ("Vec<i64>", "Vec.new()", "clear()"),
    ("HashMap<i64, i64>", "HashMap.new()", "insert(1, 2)"),
    ("HashMap<i64, i64>", "HashMap.new()", "remove(1)"),
    ("HashMap<i64, i64>", "HashMap.new()", "clear()"),
    ("HashSet<i64>", "HashSet.new()", "insert(1)"),
    ("HashSet<i64>", "HashSet.new()", "remove(1)"),
    ("HashSet<i64>", "HashSet.new()", "clear()"),
];

#[test]
fn mutating_collections_require_var_and_count_as_binding_writes() {
    for (ty, constructor, mutation) in MUTATIONS {
        let source = format!(
            "fn main() -> i64 {{ var values: {ty} = {constructor}; values.{mutation}; values.len() }}"
        );
        let output = check_ok(&source);
        assert!(
            !output
                .warnings
                .iter()
                .any(|warning| warning.kind == TypeErrorKind::UnusedMut),
            "{ty}.{mutation} must write the receiver: {:#?}",
            output.warnings
        );
        let immutable = source.replace("var values:", "let values:");
        let output = check(&immutable);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::MutabilityError),
            "{ty}.{mutation} must obey the same immutability policy: {:#?}",
            output.errors
        );
    }
}

#[test]
fn collection_reads_do_not_count_as_binding_writes() {
    for (ty, constructor) in [
        ("Vec<i64>", "Vec.new()"),
        ("HashMap<i64, i64>", "HashMap.new()"),
        ("HashSet<i64>", "HashSet.new()"),
    ] {
        let output = check_ok(&format!(
            "fn main() -> i64 {{ var values: {ty} = {constructor}; values.len() }}"
        ));
        assert!(output
            .warnings
            .iter()
            .any(|warning| warning.kind == TypeErrorKind::UnusedMut));
    }
}

#[test]
fn collection_field_mutation_tracks_the_containing_binding() {
    for (ty, constructor, mutation) in MUTATIONS {
        let source = format!(
            "type Holder {{ values: {ty}; }} fn main() -> i64 {{ var holder = Holder {{ values: {constructor} }}; holder.values.{mutation}; holder.values.len() }}"
        );
        let output = check_ok(&source);
        assert!(
            !output
                .warnings
                .iter()
                .any(|warning| warning.kind == TypeErrorKind::UnusedMut),
            "{ty}.{mutation} must write the containing binding: {:#?}",
            output.warnings
        );
        let output = check(&source.replace("var holder", "let holder"));
        assert!(output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::MutabilityError));
    }
}

#[test]
fn permanent_map_and_set_mutations_do_not_warn_about_unused_mutability() {
    for source in [
        include_str!("../../tests/core-acceptance/cases/map-value-copy.hew"),
        include_str!("../../tests/core-acceptance/cases/map-owned-projections.hew"),
        include_str!("../../tests/core-acceptance/cases/map-scalar-growth-remove.hew"),
        include_str!("../../tests/core-acceptance/cases/map-record-key.hew"),
        include_str!("../../tests/core-acceptance/cases/map-index-fault.hew"),
        include_str!("../../tests/core-acceptance/cases/set-value-copy.hew"),
    ] {
        let output = check_ok(source);
        assert!(
            !output
                .warnings
                .iter()
                .any(|warning| warning.kind == TypeErrorKind::UnusedMut),
            "permanent source mutations must be recognised: {:#?}",
            output.warnings
        );
    }
}

#[test]
fn map_emptiness_resolves_to_a_composed_typed_method() {
    let source = r"
        fn inspect() -> bool {
            let values: HashMap<string, Vec<string>> = HashMap.new();
            let empty = values.is_empty();
            empty
        }
        fn main() -> i64 { if inspect() { 1 } else { 0 } }
    ";
    let output = check_ok(source);
    let start = source.find("values.is_empty()").unwrap();
    let site = SpanKey::in_module(&(start..start + "values.is_empty()".len()), 0);
    assert_eq!(output.expr_types[&site], Ty::Bool);
    assert_eq!(
        output.resolved_calls[&site].target,
        CallTarget::RuntimeCollection(MethodTargetFamily::HashMap(HashMapMethod::IsEmpty))
    );
    assert!(output.resolved_calls[&site]
        .method_target
        .symbol_name
        .is_empty());
    assert!(hew_types::runtime_call::MapValueOp::from_method(HashMapMethod::IsEmpty).is_none());
    let invalid = check(&source.replace("values.is_empty()", "values.is_empty(1)"));
    assert!(invalid
        .errors
        .iter()
        .any(|error| error.kind == TypeErrorKind::ArityMismatch));
}

#[test]
fn map_snapshots_admit_nested_ordinary_values_and_owned_keys() {
    for value in [
        "Vec<string>",
        "Payload",
        "Vec<Payload>",
        "Option<Result<Payload, string>>",
        "HashMap<Key, Vec<Payload>>",
        "HashSet<Key>",
        "Rc<Payload>",
    ] {
        let source = format!(
            r"
            type Key {{ name: string; rank: i64; }}
            enum Payload {{ Empty; Text(string); Children(Vec<Payload>); }}
            fn main() -> i64 {{
                let values: HashMap<Key, {value}> = HashMap.new();
                let keys: Vec<Key> = values.keys();
                let snapshot: Vec<{value}> = values.values();
                let entries: Vec<(Key, {value})> = values.entries();
                keys.len() + snapshot.len() + entries.len()
            }}
        "
        );
        check_ok(&source);
    }
}

#[test]
fn map_iteration_uses_the_same_recursive_snapshot_admission() {
    check_ok(
        r"enum Carrier<T> {
    Leaf(T);
    Branches(Vec<Entry<T>>);
}

type Entry<T> {
    value: Carrier<T>;
}

fn main() -> i64 {
    let values: HashMap<string, Carrier<string>> = HashMap.new();
    var count = 0;
    for (key, value) in values {
        count += key.len();
    }
    var cursor = values.into_iter();
    match cursor.next() {
        .Some((key, value)) => count + key.len(),
        .None => count,
    }
}
",
    );
}

#[test]
fn map_snapshots_preserve_resource_and_function_value_refusals() {
    // A bare callable value has no map ingress at all, so its refusal is the
    // shape's, not a projection's. Every other clone-free value is stored and
    // refused only where an operation copies it out.
    for (declarations, value, reason, keys_ok) in [
        ("#[resource]\ntype Token {\n    id: i64;\n}\n\nimpl Token {\n    fn close(consume self) {}\n}\n", "Token", "has no copy operation", true),
        ("#[resource]\ntype Token {\n    id: i64;\n}\n\nimpl Token {\n    fn close(consume self) {}\n}\n\ntype Holder {\n    token: Token;\n}\n", "Holder", "has no copy operation", true),
        ("#[resource]\ntype Token {\n    id: i64;\n}\n\nimpl Token {\n    fn close(consume self) {}\n}\n", "Vec<Token>", "has no copy operation", true),
        ("", "fn(i64) -> i64", "no map ingress", false),
        ("type Holder {\n    callback: fn(i64) -> i64;\n}\n", "Holder", "has no copy operation", true),
        ("", "Vec<fn(i64) -> i64>", "has no copy operation", true),
    ] {
        for projection in ["values", "entries", "into_iter"] {
            let source = format!(
                "{declarations} fn main() {{ let values: HashMap<string, {value}> = HashMap.new(); values.{projection}(); }}"
            );
            let output = check(&source);
            assert!(
                output.errors.iter().any(|error| {
                    if projection == "into_iter" && keys_ok {
                        error.kind == TypeErrorKind::BoundsNotSatisfied && error.message.contains("Clone")
                    } else {
                        error.kind == TypeErrorKind::InvalidOperation && error.message.contains(reason)
                    }
                }),
                "{value}.{projection} must refuse an unavailable copy operation: {:#?}",
                output.errors
            );
        }
        // `keys()` projects only the keys, so it copies no value.
        if keys_ok {
            check_ok(&format!(
                "{declarations} fn main() {{ let values: HashMap<string, {value}> = HashMap.new(); values.keys(); }}"
            ));
        }
    }
}

#[test]
fn generic_key_uses_its_substituted_semantic_capabilities() {
    for collection in ["HashMap<Key<i64>, string>", "HashSet<Key<i64>>"] {
        let (constructor, insert) = if collection.starts_with("HashMap") {
            ("HashMap", "values.insert(Key { value: 7 }, \"kept\");")
        } else {
            ("HashSet", "values.insert(Key { value: 7 });")
        };
        check_ok(&format!(
            "type Key<T> {{ value: T; }}
             impl<T> Hash for Key<T> {{ fn hash(self) -> i64 {{ 1 }} }}
             fn main() -> i64 {{
                 var values: {collection} = {constructor}.new();
                 {insert}
                 values.len()
             }}"
        ));
    }
}

#[test]
fn generic_keys_keep_owned_values_and_projection_types() {
    check_ok(
        r#"type Key<T> {
    value: T;
}

impl<T> Hash for Key<T> {
    fn hash(self) -> i64 {
        1
    }
}

type Payload<T> {
    value: T;
}

fn main() -> i64 {
    var values: HashMap<Key<string>, Vec<Payload<string>>> = HashMap.new();
    values.insert(Key { value: "key" }, Vec.new());
    let keys: Vec<Key<string>> = values.keys();
    let payloads: Vec<Vec<Payload<string>>> = values.values();
    let entries: Vec<(Key<string>, Vec<Payload<string>>)> = values.entries();
    keys.len() + payloads.len() + entries.len()
}
"#,
    );
}

#[test]
fn key_hash_override_does_not_invent_eq_or_resource_copy() {
    for (declarations, key) in [
        (
            "#[resource]\ntype Token {\n    id: i64;\n}\n\nimpl Token {\n    fn close(consume self) {}\n}\n",
            "Token",
        ),
        ("type Key<T> {\n    value: T;\n}\n", "Key<fn(i64) -> i64>"),
        (
            "indirect enum Tree {\n    Leaf;\n    Node(Tree, Tree);\n}\n",
            "Tree",
        ),
    ] {
        for collection in [format!("HashMap<{key}, i64>"), format!("HashSet<{key}>")] {
            let source = format!("{declarations} fn inspect(values: {collection}) -> i64 {{ values.len() }} fn main() {{}}");
            let output = check(&source);
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied),
                "unsupported key {collection} must fail semantic capability admission: {:#?}",
                output.errors
            );
        }
    }
    let output = check("type Key<T> {\n    value: T;\n}\n\nimpl<T> Hash for Key<T> {\n    fn hash(self) -> i64 {\n        1\n    }\n}\n\nfn main() {\n    let values: HashMap<Key<fn(i64) -> i64>, string> = HashMap.new();\n}\n");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied
                && error.message.contains("Eq")),
        "Hash override must not imply Eq: {:#?}",
        output.errors
    );
}

#[test]
fn forward_declared_map_values_are_checked_after_registration() {
    for declarations in [
        "type First {\n    values: HashMap<string, Second>;\n}\n\ntype Second {\n    name: string;\n}\n",
        "type Second {\n    name: string;\n}\n\ntype First {\n    values: HashMap<string, Second>;\n}\n",
    ] {
        check_ok(&format!(
            "{declarations} fn main() {{ let value = First {{ values: HashMap.new() }}; }}"
        ));
    }
    // A map of a clone-free value is an ordinary type: it is read by borrow and
    // drained by removal, so only an operation that copies its values refuses.
    for declarations in [
        "type First {\n    values: HashMap<string, Second>;\n}\n\n#[resource]\ntype Second {\n    id: i64;\n}\n\nimpl Second {\n    fn close(consume self) {}\n}\n",
        "#[resource]\ntype Second {\n    id: i64;\n}\n\nimpl Second {\n    fn close(consume self) {}\n}\n\ntype First {\n    values: HashMap<string, Second>;\n}\n",
    ] {
        check_ok(&format!("{declarations} fn main() {{}}"));
        let output = check(&format!(
            "{declarations} fn main() {{ var values: HashMap<string, Second> = HashMap.new(); values.values(); }}"
        ));
        assert!(output.errors.iter().any(|error| error.kind == TypeErrorKind::InvalidOperation && error.message.contains("has no copy operation")), "a forward resource value must refuse the copying projection: {:#?}", output.errors);
    }
}

#[test]
fn abstract_map_key_does_not_hide_a_forward_resource_value() {
    // The value obligation belongs to the operation that copies values out, and
    // an abstract key must not hide it there.
    let output = check("#[resource]\ntype Second {\n    id: i64;\n}\n\nimpl Second {\n    fn close(consume self) {}\n}\n\nfn snap<K: Hash + Eq>(values: HashMap<K, Second>) {\n    values.entries();\n}\n\nfn main() {}\n");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::InvalidOperation
                && error.message.contains("has no copy operation")),
        "an abstract key must not bypass the copying projection's value admission: {:#?}",
        output.errors
    );
}

#[test]
fn bounded_collection_parameter_keeps_its_template_capabilities() {
    check_ok("fn inspect<T: Hash + Eq>(values: HashSet<T>) -> i64 { values.len() } fn main() -> i64 { let values: HashSet<i64> = HashSet.new(); inspect(values) }");
    check_ok("fn inspect<K: Hash + Eq, V>(values: HashMap<K, V>) -> i64 { values.len() } fn main() -> i64 { let values: HashMap<i64, string> = HashMap.new(); inspect(values) }");
    let output = check("fn inspect<T>(values: HashSet<T>) -> i64 { values.len() } fn main() {}");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied),
        "an unbounded template parameter has no key capabilities: {:#?}",
        output.errors
    );
}

#[test]
fn shared_generic_type_graph_preserves_collection_and_clone_admission() {
    use std::fmt::Write;

    let mut declarations = String::from("type Node0<T> { value: T; }\n");
    for level in 1..=24 {
        writeln!(
            declarations,
            "type Node{level}<T> {{ left: Node{}<T>; right: Node{}<T>; }}",
            level - 1,
            level - 1,
        )
        .unwrap();
    }
    check_ok(&format!(
        "{declarations}\n\
         fn inspect(value: Node24<i64>) {{\n\
             let copy = value.clone();\n\
             let shared = Rc.new(copy);\n\
             let values: Vec<Node24<i64>> = Vec.new();\n\
         }}\n\
         fn main() {{}}"
    ));

    let output = check(&format!(
        "{declarations}\n\
         fn inspect() {{\n\
             let values: Vec<Node24<fn() -> i64>> = Vec.new();\n\
         }}\n\
         fn main() {{}}"
    ));
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("contains a function")),
        "generic substitutions must retain the embedded callable refusal: {:#?}",
        output.errors,
    );
}

#[test]
fn only_map_indices_on_the_writable_path_avoid_the_copy_requirement() {
    let source = r"
#[resource]
type Ticket { id: i64; }
impl Ticket { fn close(consume self) {} }
type Row { ticket: Ticket; count: i64; values: Vec<i64>; }
fn main() {
    var rows: HashMap<i64, Row> = HashMap.new();
    rows[0].count += 1;
    rows[0].values.push(2);
    rows[0].values.push(rows[1].count);
}
";
    let output = check(source);
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    let error = &output.errors[0];
    assert!(error.message.contains("E_ELEMENT_NO_COPY"), "{error:?}");
    assert_eq!(&source[error.span.clone()], "rows[1]");
    check_ok("fn read<V: Clone>(rows: HashMap<i64, V>) -> V { rows[0] } fn main() {}");
}
