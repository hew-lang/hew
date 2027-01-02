#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

fn codec_rewrites(output: &TypeCheckOutput) -> Vec<(Codec, String)> {
    let mut found: Vec<(Codec, String)> = super::root_values(&output.method_call_rewrites)
        .filter_map(|rewrite| match rewrite {
            MethodCallRewrite::Codec { codec, value_ty } => {
                Some((*codec, value_ty.user_facing().to_string()))
            }
            _ => None,
        })
        .collect();
    found.sort();
    found
}

#[test]
fn every_format_records_encode_and_decode_codecs() {
    let output = check_wire_program(
        r"
        import std.encoding.cbor;
        import std.encoding.json;
        import std.encoding.yaml;
        import std.encoding.toml;
        import std.encoding.msgpack;
        import std.encoding.wire;

        #[wire]
        type Point {
            x: i64 @1;
            y: i64 @2;
        }

        fn main() {
            let p = Point { x: 1, y: 2 };
            let _c: bytes = cbor.encode(p);
            let _cb: Result<Point, wire.DecodeError> = cbor.decode(_c);
            let _j: string = json.encode(p);
            let _jb: Result<Point, wire.DecodeError> = json.decode(_j);
            let _y: string = yaml.encode(p);
            let _yb: Result<Point, wire.DecodeError> = yaml.decode(_y);
            let _t: string = toml.encode(p);
            let _tb: Result<Point, wire.DecodeError> = toml.decode(_t);
            let _m: bytes = msgpack.encode(p);
            let _mb: Result<Point, wire.DecodeError> = msgpack.decode(_m);
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let mut want = Vec::new();
    for format in [
        CodecFormat::Cbor,
        CodecFormat::Json,
        CodecFormat::Yaml,
        CodecFormat::Toml,
        CodecFormat::Msgpack,
    ] {
        for direction in [CodecDirection::Encode, CodecDirection::Decode] {
            want.push((Codec { format, direction }, "Point".to_string()));
        }
    }
    want.sort();
    assert_eq!(codec_rewrites(&output), want);
}

#[test]
fn per_type_wire_codec_methods_are_gone() {
    let output = check_wire_program(
        r#"
        #[wire]
        type Point {
            x: i64 @1;
        }

        fn main() {
            let p = Point { x: 1 };
            let _b = p.encode();
            let _j = p.to_json();
            let _r = Point.from_json("{}");
        }
        "#,
    );
    for method in ["encode", "to_json", "from_json"] {
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.message.contains(method)),
            "`{method}` must no longer resolve on a #[wire] type: {:#?}",
            output.errors
        );
    }
    assert!(codec_rewrites(&output).is_empty());
}

#[test]
fn format_codec_admits_owned_key_and_element_shapes() {
    let output = check_wire_program(
        r#"import std.encoding.json;
import std.encoding.wire;

#[wire]
type Key {
    id: i64 @1;
}

fn main() {
    let _record_keyed: Result<HashMap<Key, string>, wire.DecodeError> = json.decode("[]");
    let _vec_bytes: Result<Vec<bytes>, wire.DecodeError> = json.decode("[]");
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "record-keyed maps and Vec<bytes> share ordinary native value ownership: {:?}",
        output.errors
    );
}

fn check_wire_program(source: &str) -> TypeCheckOutput {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "source must parse: {:?}",
        parsed.errors
    );
    Checker::new(test_registry()).check_program(&parsed.program)
}

fn codec_value_types(output: &TypeCheckOutput) -> Vec<String> {
    codec_rewrites(output)
        .into_iter()
        .map(|(_, ty)| ty)
        .collect()
}

#[test]
fn format_codec_admits_bare_wire_type() {
    let output = check_wire_program(
        r#"import std.encoding.json;

#[wire]
type Config {
    name: string @1;
    port: i64 @2;
}

fn main() {
    let c = Config { name: "svc", port: 80 };
    let _text = json.encode(c);
    let _back = json.decode<Config>("{}");
}
"#,
    );
    assert!(
        output.errors.is_empty(),
        "a #[wire] type is Serializable: {:#?}",
        output.errors
    );
    assert_eq!(codec_value_types(&output), ["Config", "Config"]);
}

#[test]
fn format_codec_records_literal_value_type_after_defaulting() {
    let output = check_wire_program(
        r"
        import std.encoding.json;

        fn main() {
            let _text = json.encode([1, 2, 3]);
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert_eq!(codec_value_types(&output), ["Vec<i64>"]);
}

#[test]
fn format_codec_named_import_records_codec_rewrite() {
    let output = check_wire_program(
        r"
        import std.encoding.json.{encode};

        fn main() {
            let _text = encode([true]);
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert_eq!(codec_value_types(&output), ["Vec<bool>"]);
}

#[test]
fn format_codec_admits_data_and_refuses_the_rest_with_a_path() {
    for (value_ty, value, refused) in [
        ("Plain", "Plain { a: 1 }", false),
        ("Vec<Plain>", "[Plain { a: 1 }]", false),
        ("(i64, string)", r#"(1, "a")"#, false),
        ("Outer", "Outer { p: Plain { a: 1 } }", false),
        ("Tree", "Tree { v: 1, kids: [] }", false),
        ("Option<Option<i64>>", "Some(Some(1))", true),
        ("Handle", "Handle { fd: 3 }", true),
        ("Vec<Holder>", "[Holder { h: Handle { fd: 3 } }]", true),
    ] {
        let output = check_wire_program(&format!(
            r"
            import std.encoding.json;

            type Plain {{ a: i64; }}

            #[wire]
            type Outer {{ p: Plain @1; }}

            #[wire]
            type Tree {{ v: i64 @1; kids: Vec<Tree> @2; }}

            #[resource]
            type Handle {{ fd: i64; }}

            impl Handle {{
                fn close(consume self) {{}}
            }}

            type Holder {{ h: Handle; }}

            fn main() {{
                let v: {value_ty} = {value};
                let _text = json.encode(v);
            }}
            "
        ));
        if !refused {
            assert!(
                output.errors.is_empty(),
                "`{value_ty}` is data: {:#?}",
                output.errors
            );
            continue;
        }
        assert!(
            output.errors.iter().any(|error| {
                error.kind == TypeErrorKind::BoundsNotSatisfied
                    && error.message.starts_with("E_NOT_SERIALIZABLE: ")
                    && error.message.contains(&format!(
                        "type `{value_ty}` does not implement trait `Serializable`"
                    ))
                    && !error.suggestions.is_empty()
            }),
            "`{value_ty}` is not data and must be refused at check time: {:#?}",
            output.errors
        );
    }
}

#[test]
fn format_codec_bounded_type_param_is_serializable() {
    let output = check_wire_program(
        r"
        import std.encoding.json;

        fn show<T: Serializable>(values: Vec<T>) -> string {
            json.encode(values)
        }

        fn show_any<T>(values: Vec<T>) -> string {
            json.encode(values)
        }

        fn main() {}
        ",
    );
    assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
    assert!(
        output.errors[0]
            .message
            .contains("type `Vec<T>` does not implement trait `Serializable`"),
        "only the unbounded parameter is refused: {:#?}",
        output.errors
    );
}

#[test]
fn format_decode_without_a_value_type_is_refused() {
    let output = check_wire_program(
        r#"
        import std.encoding.json;

        fn main() {
            let _r = json.decode("[1]");
        }
        "#,
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::InferenceFailed
                && error.message.starts_with("E_TYPE_ANNOTATION_NEEDED")),
        "an unsettled codec value type is a check-time error: {:#?}",
        output.errors
    );
    assert!(codec_value_types(&output).is_empty());
}

#[test]
fn format_codec_is_not_a_function_value() {
    let output = check_wire_program(
        r"
        import std.encoding.json;

        fn main() {
            let _f = json.encode;
        }
        ",
    );
    assert!(
        output.errors.iter().any(|error| error
            .message
            .contains("is a compiler codec and cannot be used as a value")),
        "{:#?}",
        output.errors
    );
}

const TOML_PRELUDE: &str = r"
import std.encoding.toml;
import std.encoding.wire;

type Plain { a: i64; b: string; }

#[wire]
type Settings {
    host: string @1;
    port: i64 @2;
    tag: Option<string> @3 optional;
}

#[wire]
type Required {
    host: string @1;
    tag: Option<string> @2;
}

#[wire]
type WithSkip {
    host: string @1;
    #[serial(skip)]
    cached: Option<string> @2;
}

#[wire]
type OuterRequired {
    inner: Required @1;
}

#[wire]
type WithVecOpt {
    tags: Vec<Option<string>> @1;
}

#[wire]
type WithUnit {
    empty: () @1;
}
";

fn toml_errors(body: &str) -> Vec<String> {
    check_wire_program(&format!("{TOML_PRELUDE}\nfn main() {{\n{body}\n}}\n"))
        .errors
        .iter()
        .map(|error| error.message.clone())
        .collect()
}

#[test]
fn toml_refuses_values_it_cannot_represent() {
    let scalar = toml_errors("let _t = toml.encode(42);");
    assert!(
        scalar
            .iter()
            .any(|m| m.starts_with("E_FORMAT_CANNOT_REPRESENT")),
        "{scalar:?}"
    );
    let required = toml_errors(r#"let _t = toml.encode(Required { host: "h", tag: .None });"#);
    assert!(
        required
            .iter()
            .any(|m| m.starts_with("E_FORMAT_CANNOT_REPRESENT") && m.contains("tag")),
        "{required:?}"
    );
    let decode = toml_errors("let _r: Result<Required, wire.DecodeError> = toml.decode(\"\");");
    assert!(
        decode
            .iter()
            .any(|m| m.starts_with("E_FORMAT_CANNOT_REPRESENT")),
        "{decode:?}"
    );
    let nested_required =
        toml_errors("let _r: Result<OuterRequired, wire.DecodeError> = toml.decode(\"\");");
    assert!(
        nested_required
            .iter()
            .any(|m| m.starts_with("E_FORMAT_CANNOT_REPRESENT") && m.contains("tag")),
        "{nested_required:?}"
    );
    let vec_opt = toml_errors("let _r: Result<WithVecOpt, wire.DecodeError> = toml.decode(\"\");");
    assert!(
        vec_opt
            .iter()
            .any(|m| m.starts_with("E_FORMAT_CANNOT_REPRESENT")),
        "{vec_opt:?}"
    );
    let unit_field = toml_errors("let _r: Result<WithUnit, wire.DecodeError> = toml.decode(\"\");");
    assert!(
        unit_field
            .iter()
            .any(|m| m.starts_with("E_FORMAT_CANNOT_REPRESENT")),
        "{unit_field:?}"
    );
    let int_map =
        toml_errors("let _r: Result<HashMap<i64, string>, wire.DecodeError> = toml.decode(\"\");");
    assert!(
        int_map
            .iter()
            .any(|m| m.starts_with("E_FORMAT_CANNOT_REPRESENT")),
        "{int_map:?}"
    );
    let opt_map = toml_errors(
        "let _r: Result<HashMap<string, Option<i64>>, wire.DecodeError> = toml.decode(\"\");",
    );
    assert!(
        opt_map
            .iter()
            .any(|m| m.starts_with("E_FORMAT_CANNOT_REPRESENT")),
        "{opt_map:?}"
    );
}

#[test]
fn toml_admits_tables_and_optional_fields() {
    // Negative controls for `toml_refuses_values_it_cannot_represent`.
    for body in [
        r#"let _t = toml.encode(Settings { host: "h", port: 1, tag: .None });"#,
        r#"let _t = toml.encode(Plain { a: 1, b: "x" });"#,
        "let _r: Result<Settings, wire.DecodeError> = toml.decode(\"\");",
        r#"let _t = toml.encode(WithSkip { host: "h", cached: .Some("x") });"#,
        "let _r: Result<WithSkip, wire.DecodeError> = toml.decode(\"\");",
        "let _r: Result<HashMap<string, i64>, wire.DecodeError> = toml.decode(\"\");",
    ] {
        let errors = toml_errors(body);
        assert!(errors.is_empty(), "{body}: {errors:?}");
    }
}

#[test]
fn wire_text_name_collisions_fail_at_declaration() {
    let explicit = check_source(
        r#"#[wire]
type Cfg {
    #[serial(key = "x")]
    a: string @1;
    #[serial(key = "x")]
    b: string @2;
}
"#,
    );
    assert!(
        explicit.errors.iter().any(|error| {
            error.kind == TypeErrorKind::SerialKeyCollision && error.message.contains("`x`")
        }),
        "{:?}",
        explicit.errors
    );

    let cased = check_source(
        r#"#[wire]
#[serial(case = "camelCase")]
type Cfg {
    foo_bar: string @1;
    fooBar: string @2;
}
"#,
    );
    assert!(
        cased.errors.iter().any(|error| {
            error.kind == TypeErrorKind::SerialKeyCollision && error.message.contains("`fooBar`")
        }),
        "{:?}",
        cased.errors
    );
}

#[test]
fn wire_optional_field_requires_semantic_option_type() {
    let source = r"#[wire]
type Invalid {
    value: string @1 optional;
}

#[wire]
type RequiredValue {
    value: string @1;
}

#[wire]
type RequiredOption {
    value: Option<string> @1;
}

#[wire]
type OptionalOption {
    value: Option<string> @1 optional;
}
";
    let output = check_source(source);
    let error = output
        .errors
        .iter()
        .find(|error| error.kind == TypeErrorKind::WireOptionalFieldRequiresOption)
        .expect("bare optional field must be rejected");

    assert_eq!(
        error.message,
        "E_WIRE_OPTIONAL_REQUIRES_OPTION: wire field `value` is marked `optional` but must have type `Option<T>`"
    );
    assert_eq!(&source[error.span.clone()], "string ");
    assert_eq!(
        output
            .errors
            .iter()
            .filter(|error| error.kind == TypeErrorKind::WireOptionalFieldRequiresOption)
            .count(),
        1,
        "required T, required Option<T>, and optional Option<T> are counterfactual controls: {:#?}",
        output.errors
    );
}

#[test]
fn wire_optional_field_accepts_option_alias_after_resolution() {
    let output = check_source(
        r"type MaybeText = Option<string>;

#[wire]
type Message {
    body: MaybeText @1 optional;
}
",
    );

    assert!(
        !output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::WireOptionalFieldRequiresOption),
        "an alias resolving to Option<T> must be admitted: {:#?}",
        output.errors
    );
}

#[test]
fn wire_actor_codec_refusal_uses_the_first_source_site() {
    let source = include_str!(
        "../../../../../tests/vertical-slice/reject/actor_local_pid_remote_nonserializable.hew"
    );
    let output = check_wire_program(source);
    let refusals: Vec<_> = output
        .errors
        .iter()
        .filter(|error| {
            error.kind == TypeErrorKind::BoundsNotSatisfied
                && error.message
                    == "E_NOT_SERIALIZABLE: wire handler `Holder.take` reaches `Holder`, not data"
        })
        .collect();
    assert_eq!(refusals.len(), 1, "{:?}", output.errors);
    let call = "peer.export(target)";
    let start = source.find(call).expect("authenticated export call");
    assert_eq!(
        refusals[0].span,
        start..start + call.len(),
        "the nested Export<Holder> result and Holder argument select one canonical source site"
    );
}

#[test]
fn generic_wire_members_are_checked_at_concrete_codec_uses() {
    let output = check_wire_program(
        r#"
        import std.encoding.cbor;
        #[wire]
        type Envelope<T> { value: T; maybe: Option<T> optional; }
        #[wire]
        enum Choice<T> { Empty; Value(T); }
        fn main() {
            let text: Envelope<string> = Envelope { value: "owned", maybe: .Some("present") };
            let number: Envelope<i64> = Envelope { value: 7, maybe: .None };
            let choice: Choice<Envelope<string>> = .Value(text);
            let _text = cbor.encode(text);
            let _number = cbor.encode(number);
            let _choice = cbor.encode(choice);
        }
        "#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert_eq!(codec_rewrites(&output).len(), 3);
}

#[test]
fn generic_wire_payloads_keep_concrete_encoding_refusals() {
    for body in [
        r"actor Worker { receive fn ping() {} }
        fn main() {
            let worker = spawn Worker;
            let value: Envelope<Worker> = Envelope { value: worker };
            let _encoded = cbor.encode(value);
            stop(worker);
        }",
        r"fn main() {
            let value: Envelope<Option<Option<i64>>> = Envelope { value: .Some(.Some(7)) };
            let _encoded = cbor.encode(value);
        }",
        r"fn item() -> i64 { 7 }
        fn main() {
            let value: Envelope<fn() -> i64> = Envelope { value: item };
            let _encoded = cbor.encode(value);
        }",
        r"#[resource] type Handle { id: i64; }
        impl Handle { fn close(consume self) {} }
        fn main() {
            let value: Envelope<Handle> = Envelope { value: Handle { id: 7 } };
            let _encoded = cbor.encode(value);
        }",
    ] {
        let output = check_wire_program(&format!(
            "import std.encoding.cbor; #[wire] type Envelope<T> {{ value: T; }} {body}"
        ));
        assert!(
            output.errors.iter().any(|error| {
                error.kind == TypeErrorKind::BoundsNotSatisfied
                    && error.message.starts_with("E_NOT_SERIALIZABLE: ")
                    && error.message.contains("Serializable")
                    && !error.suggestions.is_empty()
            }),
            "a concrete handle, nested option, callable or resource must stay outside codec admission: {:#?}",
            output.errors
        );
    }
}

#[test]
fn service_export_projects_wire_handlers_but_import_requires_the_public_view() {
    let source = r"
        import std.net;
        actor Mixed {
            #[wire]
            receive fn shared(x: i64) -> i64 { x }
            receive fn local_only(x: i64) -> i64 { x }
            receive fn also_local() {}
        }
        fn offer(peer: net.PeerSession, target: Mixed) {
            let _export = peer.export(target);
        }
        fn acquire(peer: net.PeerSession) {
            let _mixed = peer.receive_service<Mixed>();
        }
        fn main() {}
    ";
    let output = check_wire_program(source);
    let [refusal] = output.errors.as_slice() else {
        panic!("only the import needs all handlers: {:?}", output.errors);
    };
    assert_eq!(refusal.kind, TypeErrorKind::ServiceWire);
    assert!(refusal.message.contains("local_only") && refusal.message.contains("also_local"));
    let call = "peer.receive_service<Mixed>()";
    let start = source.find(call).expect("import call");
    assert_eq!(refusal.span, start..start + call.len());
}

#[test]
fn publication_admits_local_only_actors_and_lookup_accepts_an_interface() {
    let output = check_wire_program(
        r#"
        actor Local { receive fn ping() {} }
        interface Reader { receive fn read() -> i64; }
        fn probe(target: Local) {
            let publication = Node.publish("local", target, visibility: .Local).expect("publish");
            let local: Result<Local, LookupError> = Node.lookup<Local>("local");
            let remote: Result<Reader, LookupError> = Node.lookup<Reader>("reader");
            publication.close();
        }
        fn main() {}
        "#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn service_offer_refuses_an_actor_without_handlers() {
    let output = check_wire_program(
        r"
        import std.net;
        actor Silent { var n: i64 = 0; }
        fn offer(peer: net.PeerSession, target: Silent) {
            let _export = peer.export(target);
        }
        fn main() {}
        ",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::ServiceWire && !error.suggestions.is_empty()),
        "{:#?}",
        output.errors
    );
}

#[test]
fn service_offer_admits_an_all_wire_actor() {
    let output = check_wire_program(
        r"
        import std.net;
        actor Counter {
            var n: i64 = 0;
            #[wire]
            receive fn add(x: i64) -> i64 { n = n + x; n }
            #[wire]
            receive fn poke() {}
        }
        fn offer(peer: net.PeerSession, target: Counter) {
            let _export = peer.export(target);
            let _import = peer.receive_service<Counter>();
        }
        fn main() {}
        ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

fn wire_receivers<'a>(
    output: &'a TypeCheckOutput,
    actor: &str,
) -> &'a [crate::actor_protocol::ActorRemoteReceiver] {
    let (_, descriptor) = output
        .actor_protocol_descriptors
        .iter()
        .find(|(name, _)| crate::short_name(name) == actor)
        .expect("actor protocol descriptor");
    &descriptor
        .handlers
        .iter()
        .find(|handler| handler.wire)
        .expect("a wire handler")
        .remote_receivers
}

#[test]
fn generic_service_sites_admit_every_instantiation_of_their_binders() {
    let output = check_wire_program(
        r"
        import std.net;
        actor Lane<T: Send> {
            #[wire]
            receive fn take(n: i64) -> i64 { n }
        }
        fn acquire<T: Send>(peer: net.PeerSession) {
            let _lane = peer.receive_service<Lane<T>>();
        }
        fn main() {}
        ",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let receivers = wire_receivers(&output, "Lane");
    assert_eq!(receivers.len(), 1, "{receivers:#?}");
    assert_eq!(receivers[0].parameters.len(), 1, "{receivers:#?}");
    assert!(receivers[0].matches(&[ResolvedTy::I64]));
    assert!(receivers[0].matches(&[ResolvedTy::String]));
}

#[test]
fn generic_service_sites_need_wire_payloads_but_local_generic_use_does_not() {
    let source = r"
        import std.net;
        actor Slot<T: Send> {
            #[wire]
            receive fn put(value: T) {}
        }
        fn keep<T: Send>(slot: Slot<T>) {
            let _ = slot;
        }
        fn offer<T: Send>(peer: net.PeerSession, slot: Slot<T>) {
            let _export = peer.export(slot);
        }
        fn main() {}
    ";
    let output = check_wire_program(source);
    let refusals: Vec<_> = output
        .errors
        .iter()
        .filter(|error| error.message.starts_with("E_NOT_SERIALIZABLE"))
        .collect();
    assert_eq!(refusals.len(), 1, "{:#?}", output.errors);
    let call = "peer.export(slot)";
    let start = source.find(call).expect("export call");
    assert_eq!(refusals[0].span, start..start + call.len());
    assert!(wire_receivers(&output, "Slot").is_empty());
}

#[test]
fn service_wire_owner_follows_the_composed_interface() {
    let output = check_wire_program(
        r#"
        interface Reader { receive fn read() -> i64; }
        #[wire(owner = "inventory.Store")]
        interface Store: Reader { receive fn put(n: i64); }
        actor Database: Store {
            receive fn put(value: i64) {}
            receive fn read() -> i64 { 42 }
            receive fn local() {}
        }
    "#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for name in ["Store", "Database"] {
        let view = &output.actor_protocol_descriptors[name];
        assert_eq!(view.wire_owner.as_deref(), Some("inventory.Store"));
        let mut operations: Vec<_> = view
            .handlers
            .iter()
            .filter(|h| h.wire)
            .map(|h| h.wire_declaration.as_str())
            .collect();
        operations.sort_unstable();
        assert_eq!(operations, ["inventory.Store.put", "inventory.Store.read"]);
    }
}

#[test]
fn service_interface_selects_only_the_composed_operations() {
    let output = check_wire_program(
        r"
        interface Read<T> { receive fn read() -> T; }
        interface Write { receive fn put(n: i64); }
        interface Store: Read<i64> + Write {}
        trait Maintenance { fn reset(); }
        actor Database: Maintenance + Store {
            receive fn reset() {}
            receive fn put(value: i64) {}
            receive fn read() -> i64 { 42 }
        }
        fn main() {}
    ",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let provider = &output.actor_protocol_descriptors["Database"];
    assert_eq!(
        provider
            .handlers
            .iter()
            .filter(|h| h.wire)
            .map(|h| h.wire_declaration.as_str())
            .collect::<Vec<_>>(),
        ["Store.put", "Store.read"]
    );
}

#[test]
fn service_interface_refuses_construction_and_incomplete_providers() {
    let reader = "interface Reader { receive fn read() -> i64; }";
    let output = check_wire_program(&format!(
        "{reader} fn main() {{ let handle = spawn Reader; }}"
    ));
    assert!(output
        .errors
        .iter()
        .any(|e| e.message.contains("cannot spawn interface")));

    for (source, expected) in [
        ("actor Empty: Reader {}", TypeErrorKind::ServiceHandler),
        ("interface Store: Reader {} actor Local: Store { fn read() -> i64 { 1 } }", TypeErrorKind::ServiceHandler),
        ("actor Bad: Reader { receive fn read() -> string { \"bad\" } }", TypeErrorKind::ServiceHandler),
        ("actor Bad: Reader { receive fn read(n: i64) -> i64 { n } }", TypeErrorKind::ServiceHandler),
        ("actor Bad: Missing { receive fn read() -> i64 { 1 } }", TypeErrorKind::UndefinedType),
        ("actor Bad: Reader<Item = i64> {}", TypeErrorKind::ServiceInterface),
        ("type Data { n: i64; } actor Bad: Data {}", TypeErrorKind::ServiceInterface),
        ("interface Other { receive fn run(); } actor Bad: Reader + Other { receive fn read() -> i64 { 1 } receive fn run() {} }", TypeErrorKind::ServiceInterface),
    ] {
        let output = check_wire_program(&format!("{reader} {source} fn main() {{}}"));
        assert!(output.errors.iter().any(|e| e.kind == expected), "{source}: {:?}", output.errors);
    }
}

#[test]
fn serialization_requires_optional_skipped_fields_and_wire_tags() {
    for (source, expected) in [
        (
            "type T { #[serial(skip)] n: i64; }",
            TypeErrorKind::SerialSkip,
        ),
        ("enum State { Idle @1; }", TypeErrorKind::WireVariantTag),
    ] {
        let output = check_source(source);
        assert!(
            output.errors.iter().any(|e| e.kind == expected),
            "{source}: {:?}",
            output.errors
        );
    }
}
