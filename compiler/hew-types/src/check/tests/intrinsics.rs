#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

#[test]
fn intrinsic_in_floor_module_is_accepted() {
    // `std.math` is the canonical floor module for math intrinsics; the
    // bodyless `#[intrinsic("math.sqrt")]` declaration must register cleanly.
    let output = check_source_in_canonical_std_module(
        r#"#[intrinsic("math.sqrt")] pub fn sqrt(x: f64) -> f64;"#,
        &["std".to_string(), "math".to_string()],
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::IntrinsicOutsideFloor { .. })),
        "intrinsic declared in floor module `std.math` must be accepted, got: {:?}",
        output.errors
    );
}

#[test]
fn intrinsic_in_user_root_module_is_rejected() {
    // A user program declaring `#[intrinsic]` at the root module must be
    // rejected with `E_UNKNOWN_ATTRIBUTE` per HEW-SPEC-2026 §12.6.
    let output = check_source_allowing_prelude_redeclaration(
        r#"#[intrinsic("math.sqrt")] pub fn sqrt(x: f64) -> f64;"#,
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::UnknownAttribute { name } if name == "intrinsic"
        ) && e.kind.as_kind_str() == "E_UNKNOWN_ATTRIBUTE"),
        "root-module `#[intrinsic]` declaration must be rejected with E_UNKNOWN_ATTRIBUTE, got: {:?}",
        output.errors
    );
    assert!(output.intrinsic_declarations.is_empty());
}

#[test]
fn intrinsic_in_non_floor_module_is_rejected() {
    // A non-stdlib user `app` module is rejected with `E_UNKNOWN_ATTRIBUTE`.
    let output = check_source_in_module_allowing_prelude_redeclaration(
        r#"#[intrinsic("math.sqrt")] pub fn sqrt(x: f64) -> f64;"#,
        vec!["app".to_string()],
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::UnknownAttribute { name } if name == "intrinsic"
        ) && e.kind.as_kind_str() == "E_UNKNOWN_ATTRIBUTE"),
        "user module `app` declaring `#[intrinsic]` must be rejected with E_UNKNOWN_ATTRIBUTE, got: {:?}",
        output.errors
    );
    assert!(output.intrinsic_declarations.is_empty());
}

#[test]
fn intrinsic_in_canonical_non_floor_std_module_is_rejected_as_outside_floor() {
    // Inside canonical `std/`, substrate attributes are recognized, but a
    // non-floor stdlib module (`std.io`) still triggers `E_INTRINSIC_OUTSIDE_FLOOR`.
    let output = check_source_in_canonical_std_module(
        r#"#[intrinsic("math.sqrt")] pub fn sqrt(x: f64) -> f64;"#,
        &["std".to_string(), "io".to_string()],
    );
    let hit = output.errors.iter().find_map(|e| match &e.kind {
        TypeErrorKind::IntrinsicOutsideFloor {
            intrinsic_key,
            module,
        } => Some((intrinsic_key.clone(), module.clone())),
        _ => None,
    });
    let (key, module) =
        hit.expect("non-floor canonical stdlib module must emit IntrinsicOutsideFloor");
    assert_eq!(key, "math.sqrt");
    assert_eq!(module, "std.io");
    assert!(output.intrinsic_declarations.is_empty());
}

#[test]
fn std_math_spelling_without_canonical_source_is_rejected() {
    let output = check_source_in_module_allowing_prelude_redeclaration(
        r#"#[intrinsic("math.sqrt")] pub fn sqrt(x: f64) -> f64;"#,
        vec!["std".to_string(), "math".to_string()],
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::UnknownAttribute { name } if name == "intrinsic"
        )),
        "a user module merely named std.math must not acquire compiler-intrinsic authority, got: {:?}",
        output.errors
    );
    assert!(output.intrinsic_declarations.is_empty());
}

#[test]
fn normal_function_does_not_trip_intrinsic_gate() {
    // Functions without `#[intrinsic]` are never touched by the floor gate,
    // even in a user module.
    let output = check_source("pub fn add(a: i64, b: i64) -> i64 { a + b }");
    assert!(
        !output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::IntrinsicOutsideFloor { .. })),
        "non-intrinsic function must not trip the floor gate, got: {:?}",
        output.errors
    );
}

#[test]
fn intrinsic_on_impl_method_in_floor_module_is_rejected() {
    // `#[intrinsic]` on an impl method inside std.math must be REJECTED even
    // though std.math is an allowlisted floor module.  Only top-level free
    // functions in floor modules are valid intrinsic declarations; method
    // dispatch slots are never wired to compiler intrinsics.
    //
    // The test asserts both legs of the fail-closed guarantee:
    //   1. The method-keyed entry does NOT appear in `intrinsic_declarations`.
    //   2. An `IntrinsicOnMethod` diagnostic IS emitted naming the key and
    //      the intrinsic catalog key.
    let source = r#"
type MathHelper {}
impl MathHelper {
    #[intrinsic("math.sqrt")] pub fn sqrt(x: f64) -> f64;
}
"#;
    let output =
        check_source_in_canonical_std_module(source, &["std".to_string(), "math".to_string()]);

    // Leg 1: must NOT be in intrinsic_declarations.
    let method_key_present = output
        .intrinsic_declarations
        .keys()
        .any(|k| k.contains("::"));
    assert!(
        !method_key_present,
        "impl-method intrinsic must not be inserted into intrinsic_declarations; \
         got: {:?}",
        output.intrinsic_declarations
    );

    // Leg 2: must emit IntrinsicOnMethod naming both the catalog key and the
    // method key.
    let hit = output.errors.iter().find_map(|e| match &e.kind {
        TypeErrorKind::IntrinsicOnMethod {
            intrinsic_key,
            method_key,
        } => Some((intrinsic_key.clone(), method_key.clone())),
        _ => None,
    });
    let (catalog_key, method_key) = hit.expect(
        "impl-method `#[intrinsic]` in a floor module must emit IntrinsicOnMethod diagnostic",
    );
    assert_eq!(
        catalog_key, "math.sqrt",
        "IntrinsicOnMethod diagnostic must name the intrinsic catalog key"
    );
    assert!(
        method_key.contains("::"),
        "IntrinsicOnMethod diagnostic must carry the method-shaped key (contains `::`);\
         got: {method_key:?}"
    );
}

// ── memory-intrinsic floor (`mem.*`) placement gate ──────────────────
//
// `std.mem` joins `std.math` on the `INTRINSIC_FLOOR_MODULES` allowlist. The
// same gate that governs math intrinsics must accept `mem.*` declarations
// inside `std.mem` and reject them everywhere else, fail-closed.

#[test]
fn mem_intrinsic_in_floor_module_is_accepted() {
    // All five `mem.*` floor intrinsics must register cleanly inside the
    // canonical `std.mem` floor module (no IntrinsicOutsideFloor), and each
    // must land in `intrinsic_declarations` keyed by its qualified name.
    let source = r#"
#[intrinsic("mem.alloc")] pub fn alloc(size: u64, align: u64) -> *mut u8;
#[intrinsic("mem.realloc")] pub fn realloc(ptr: *mut u8, old_size: u64, new_size: u64, align: u64) -> *mut u8;
#[intrinsic("mem.dealloc")] pub fn dealloc(ptr: *mut u8, size: u64, align: u64);
#[intrinsic("mem.ptr_offset")] pub fn ptr_offset(ptr: *mut u8, byte_offset: u64) -> *mut u8;
#[intrinsic("mem.ptr_copy")] pub fn ptr_copy(dst: *mut u8, src: *mut u8, byte_count: u64);
"#;
    let output =
        check_source_in_canonical_std_module(source, &["std".to_string(), "mem".to_string()]);
    assert!(
        !output
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::IntrinsicOutsideFloor { .. })),
        "mem intrinsics declared in floor module `std.mem` must be accepted, got: {:?}",
        output.errors
    );
    for key in [
        "std.mem.alloc",
        "std.mem.realloc",
        "std.mem.dealloc",
        "std.mem.ptr_offset",
        "std.mem.ptr_copy",
    ] {
        assert!(
            output.intrinsic_declarations.contains_key(key),
            "intrinsic_declarations must record `{key}`; got: {:?}",
            output.intrinsic_declarations
        );
    }
}

#[test]
fn mem_intrinsic_in_user_root_module_is_rejected() {
    // A user program declaring a `mem.*` intrinsic at the root module must be
    // rejected with `E_UNKNOWN_ATTRIBUTE` per HEW-SPEC-2026 §12.6.
    let output = check_source(
        r#"#[intrinsic("mem.alloc")] pub fn alloc(size: u64, align: u64) -> *mut u8;"#,
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::UnknownAttribute { name } if name == "intrinsic"
        ) && e.kind.as_kind_str() == "E_UNKNOWN_ATTRIBUTE"),
        "root-module `#[intrinsic(\"mem.alloc\")]` declaration must be rejected with E_UNKNOWN_ATTRIBUTE, got: {:?}",
        output.errors
    );
    // Fail-closed: a rejected declaration must NOT leak into the live
    // intrinsic dispatch table.
    assert!(
        output.intrinsic_declarations.is_empty(),
        "rejected mem intrinsic must not be recorded as a dispatch target; got: {:?}",
        output.intrinsic_declarations
    );
}

#[test]
fn mem_intrinsic_in_non_floor_module_is_rejected() {
    // A non-stdlib `app` module is rejected with `E_UNKNOWN_ATTRIBUTE`.
    let output = check_source_in_module(
        r#"#[intrinsic("mem.dealloc")] pub fn dealloc(ptr: *mut u8, size: u64, align: u64);"#,
        vec!["app".to_string()],
    );
    assert!(
        output.errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::UnknownAttribute { name } if name == "intrinsic"
        ) && e.kind.as_kind_str() == "E_UNKNOWN_ATTRIBUTE"),
        "non-stdlib module `app` must be rejected with E_UNKNOWN_ATTRIBUTE, got: {:?}",
        output.errors
    );
    assert!(output.intrinsic_declarations.is_empty());
}

#[test]
fn canonical_utf8_functions_publish_exact_runtime_targets() {
    let parsed = hew_parser::parse(
        r"
        import std.encoding.utf8;

        fn exercise(data: bytes) {
            let validating = utf8.decode(data);
            let lossy = utf8.decode_lossy(data);
        }
        ",
    );
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let output = Checker::new(test_registry()).check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "type errors: {:#?}",
        output.errors
    );

    for expected in [
        crate::runtime_call::RuntimeCallFamily::BytesDecodeUtf8,
        crate::runtime_call::RuntimeCallFamily::BytesDecodeUtf8Lossy,
    ] {
        assert!(
            super::root_values(&output.method_call_rewrites).any(|rewrite| matches!(
                rewrite,
                MethodCallRewrite::RewriteModuleQualifiedToFunction {
                    target: crate::check::dispatch::CallTarget::Runtime(family),
                    ..
                } if *family == expected
            )),
            "canonical UTF-8 call must publish {expected:?}: {:#?}",
            output.method_call_rewrites
        );
    }
}

#[test]
fn ordinary_decode_lookalike_remains_a_user_call() {
    let output = check_source(
        r#"
        fn decode(data: bytes) -> string { "user" }
        fn call(data: bytes) -> string { decode(data) }
        "#,
    );
    assert!(
        output.errors.is_empty(),
        "type errors: {:#?}",
        output.errors
    );
    assert!(
        super::root_values(&output.direct_call_targets)
            .any(|target| matches!(target, crate::check::dispatch::CallTarget::User(_))),
        "ordinary same-leaf function must retain user declaration identity: {:#?}",
        output.direct_call_targets
    );
    assert!(
        !super::root_values(&output.direct_call_targets)
            .any(|target| matches!(target, crate::check::dispatch::CallTarget::Runtime(_))),
        "ordinary same-leaf function must never acquire runtime authority"
    );
}

#[test]
fn malformed_canonical_utf8_decode_signature_is_not_admitted() {
    let output = check_source_in_canonical_std_module(
        r#"pub type Utf8Error {
    valid_up_to: i64;
    error_len: Option<i64>;
}

#[intrinsic("utf8.decode")]
pub fn decode(data: string) -> string {
}
"#,
        &[
            "std".to_string(),
            "encoding".to_string(),
            "utf8".to_string(),
        ],
    );
    assert!(output.errors.iter().any(|error| matches!(
        &error.kind,
        TypeErrorKind::IntrinsicSignatureMismatch { intrinsic_key }
            if intrinsic_key == "utf8.decode"
    )));
    assert!(
        !output
            .intrinsic_declarations
            .contains_key("std.encoding.utf8.decode"),
        "malformed canonical declaration must not become a runtime target"
    );
}

#[test]
fn utf8_import_aliases_preserve_runtime_targets_and_nominal_result() {
    for (imports, validating, lossy) in [
        (
            "import std.encoding.utf8 as text;",
            "text.decode",
            "text.decode_lossy",
        ),
        (
            "import std.encoding.utf8.{decode as read, decode_lossy as repair};",
            "read",
            "repair",
        ),
        (
            "import std.encoding.utf8.{decode, decode_lossy};",
            "decode",
            "decode_lossy",
        ),
    ] {
        let parsed = hew_parser::parse(&format!(
            "{imports}\nfn exercise(data: bytes) {{ let valid = {validating}(data); let lossy = {lossy}(data); }}"
        ));
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = Checker::new(test_registry()).check_program(&parsed.program);
        assert!(output.errors.is_empty(), "{imports}: {:?}", output.errors);
        for family in [
            crate::runtime_call::RuntimeCallFamily::BytesDecodeUtf8,
            crate::runtime_call::RuntimeCallFamily::BytesDecodeUtf8Lossy,
        ] {
            assert!(
                super::root_values(&output.direct_call_targets).any(|target| matches!(
                    target, crate::check::dispatch::CallTarget::Runtime(actual) if *actual == family
                )) || super::root_values(&output.method_call_rewrites).any(|rewrite| matches!(
                    rewrite, MethodCallRewrite::RewriteModuleQualifiedToFunction {
                        target: crate::check::dispatch::CallTarget::Runtime(actual), ..
                    } if *actual == family
                )),
                "{imports}: {:?}",
                output.direct_call_targets
            );
        }
        assert!(
            output
                .expr_types
                .values()
                .filter_map(|ty| crate::ResolvedTy::from_ty(ty).ok())
                .any(|ty| {
                    crate::runtime_call::RuntimeVariantResultKind::Utf8Decode
                        .matches(&output.defs, &ty)
                }),
            "the validating result must retain the canonical nominal error through an alias"
        );
    }
}

#[test]
fn utf8_floor_rejects_wrong_signatures_and_declaration_identities() {
    for (module, declaration) in [
        (
            "utf8",
            "pub fn decode(data: string) -> string fails Utf8Error;",
        ),
        ("utf8", "pub fn decode() -> string fails Utf8Error;"),
        (
            "utf8",
            "pub fn decode(data: bytes, extra: i64) -> string fails Utf8Error;",
        ),
        (
            "utf8",
            "pub fn decode(data: bytes) -> bytes fails Utf8Error;",
        ),
        ("utf8", "pub fn decode(data: bytes) -> string;"),
        (
            "utf8",
            "pub fn decode<T>(data: bytes) -> string fails Utf8Error;",
        ),
        ("utf8", "pub gen fn decode(data: bytes) -> string;"),
        (
            "utf8",
            "pub fn decode(consume data: bytes) -> string fails Utf8Error;",
        ),
        (
            "utf8",
            "pub fn renamed(data: bytes) -> string fails Utf8Error;",
        ),
        (
            "math",
            "pub fn decode(data: bytes) -> string fails Utf8Error;",
        ),
    ] {
        let path = if module == "utf8" {
            vec!["std", "encoding", "utf8"]
        } else {
            vec!["std", "math"]
        };
        let source =
            format!("pub type Utf8Error {{}}\n#[intrinsic(\"utf8.decode\")] {declaration}");
        let output = check_source_in_canonical_std_module(
            &source,
            &path.into_iter().map(str::to_string).collect::<Vec<_>>(),
        );
        assert!(
            output.errors.iter().any(|error| matches!(
                error.kind,
                TypeErrorKind::IntrinsicSignatureMismatch { .. }
            )),
            "{source}: {:?}",
            output.errors
        );
        assert!(
            !output
                .intrinsic_declarations
                .values()
                .any(|key| key == "utf8.decode"),
            "invalid declaration acquired runtime authority: {source}"
        );
    }
    for declaration in [
        "pub fn decode_lossy(data: string) -> string;",
        "pub fn decode_lossy(data: bytes) -> bytes;",
        "pub fn decode_lossy(data: bytes) -> string fails Utf8Error;",
    ] {
        let source =
            format!("pub type Utf8Error {{}}\n#[intrinsic(\"utf8.decode_lossy\")] {declaration}");
        let output = check_source_in_canonical_std_module(
            &source,
            &[
                "std".to_string(),
                "encoding".to_string(),
                "utf8".to_string(),
            ],
        );
        assert!(
            output.errors.iter().any(|error| matches!(
                error.kind,
                TypeErrorKind::IntrinsicSignatureMismatch { .. }
            )),
            "{source}: {:?}",
            output.errors
        );
        assert!(output.intrinsic_declarations.is_empty());
    }
}

#[test]
fn utf8_spelling_without_canonical_source_is_rejected() {
    for module in [
        vec![],
        vec![
            "std".to_string(),
            "encoding".to_string(),
            "utf8".to_string(),
        ],
    ] {
        let source =
            r#"#[intrinsic("utf8.decode_lossy")] pub fn decode_lossy(data: bytes) -> string;"#;
        let output = if module.is_empty() {
            check_source(source)
        } else {
            check_source_in_module(source, module)
        };
        assert!(
            output.errors.iter().any(|error| matches!(
                &error.kind,
                TypeErrorKind::UnknownAttribute { name } if name == "intrinsic"
            )),
            "{:?}",
            output.errors
        );
        assert!(output.intrinsic_declarations.is_empty());
    }
}

#[test]
fn utf8_decode_result_does_not_unify_with_a_foreign_same_leaf_error() {
    let parsed = hew_parser::parse(
        r"
        import std.encoding.utf8;
        type Utf8Error {}
        fn sample(data: bytes) -> Result<string, Utf8Error> { utf8.decode(data) }
    ",
    );
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let output = Checker::new(test_registry()).check_program(&parsed.program);
    assert!(
        output
            .errors
            .iter()
            .any(|error| matches!(error.kind, TypeErrorKind::Mismatch { .. })),
        "{:?}",
        output.errors
    );
}

#[test]
fn utf8_module_with_another_floors_source_path_is_rejected() {
    let parsed = hew_parser::parse(
        r#"
        #[intrinsic("utf8.decode_lossy")] pub fn decode_lossy(data: bytes) -> string;
    "#,
    );
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let root = ModulePath::root();
    let utf8 = ModulePath::new(["std", "encoding", "utf8"]);
    let mut graph = ModuleGraph::new(root.clone());
    graph
        .add_module(Module {
            id: utf8.clone(),
            items: parsed.program.items.into(),
            imports: vec![],
            doc: None,
            source_paths: vec![std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .ancestors()
                .nth(2)
                .unwrap()
                .join("std/math/math.hew")],
        })
        .unwrap();
    graph.topo_order = vec![utf8, root];
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: Some(graph),
        items: vec![],
        module_doc: None,
    };
    let output = Checker::new(test_registry()).check_program(&program);
    assert!(
        output.errors.iter().any(|error| matches!(
            &error.kind,
            TypeErrorKind::UnknownAttribute { name } if name == "intrinsic"
        )),
        "{:?}",
        output.errors
    );
    assert!(output.intrinsic_declarations.is_empty());
}

#[test]
fn substrate_attributes_outside_std_are_rejected_with_unknown_attribute() {
    let cases = [
        (
            "lang_item",
            r#"#[lang_item("custom_item")] type FakeType { x: i64; }"#,
        ),
        (
            "lang_item",
            r#"#[lang_item("custom_trait")] trait FakeTrait { #[lang_item("custom_method")] fn f(self) -> i64; }"#,
        ),
        (
            "intrinsic",
            r#"#[intrinsic("math.sqrt")] pub fn my_sqrt(x: f64) -> f64;"#,
        ),
        (
            "runtime_capability",
            r#"extern "C" { #[runtime_capability(ambient)] fn my_ext(); }"#,
        ),
        (
            "runtime",
            "type Holder {} impl Holder { #[runtime(family = BytesLen)] fn measure(self) -> i64 { 0 } }",
        ),
    ];

    for (expected_name, source) in cases {
        let output = check_source(source);
        assert!(
            output.errors.iter().any(|error| matches!(
                &error.kind,
                TypeErrorKind::UnknownAttribute { name } if name == expected_name
            ) && error.kind.as_kind_str() == "E_UNKNOWN_ATTRIBUTE"),
            "root source `{source}` must emit E_UNKNOWN_ATTRIBUTE for `#[{expected_name}]`, got: {:?}",
            output.errors
        );
        assert!(
            output.lang_items.get("custom_item").is_none()
                && output.lang_items.get("custom_trait").is_none()
                && output.lang_items.get("custom_method").is_none(),
            "non-std lang_item must not pollute lang_items registry"
        );

        let user_mod_output = check_source_in_module(source, vec!["app".to_string()]);
        assert!(
            user_mod_output.errors.iter().any(|error| matches!(
                &error.kind,
                TypeErrorKind::UnknownAttribute { name } if name == expected_name
            ) && error.kind.as_kind_str() == "E_UNKNOWN_ATTRIBUTE"),
            "user module source `{source}` must emit E_UNKNOWN_ATTRIBUTE for `#[{expected_name}]`, got: {:?}",
            user_mod_output.errors
        );

        let fake_std_output =
            check_source_in_module(source, vec!["std".to_string(), "builtins".to_string()]);
        assert!(
            fake_std_output.errors.iter().any(|error| matches!(
                &error.kind,
                TypeErrorKind::UnknownAttribute { name } if name == expected_name
            ) && error.kind.as_kind_str() == "E_UNKNOWN_ATTRIBUTE"),
            "spoofed std.builtins module `{source}` must emit E_UNKNOWN_ATTRIBUTE for `#[{expected_name}]`, got: {:?}",
            fake_std_output.errors
        );
    }
}

#[test]
fn watch_state_views_require_the_private_read_owner_declaration() {
    let module = ["std".to_owned(), "machine".to_owned(), "watch".to_owned()];
    for (declaration, accepted) in [
        ("fn state_reader<T>(source: Stream<T>) -> Stream<T>;", true),
        (
            "pub fn state_reader<T>(source: Stream<T>) -> Stream<T>;",
            false,
        ),
        ("fn state_reader<T>(source: Sink<T>) -> Stream<T>;", false),
        (
            "fn state_reader<T>(source: Stream<T>) -> Stream<i64>;",
            false,
        ),
    ] {
        let source = format!(r#"#[intrinsic("machine.watch.state_reader")] {declaration}"#);
        let output = check_source_in_canonical_std_module(&source, &module);
        assert_eq!(
            output
                .intrinsic_declarations
                .values()
                .any(|key| key == "machine.watch.state_reader"),
            accepted,
            "{declaration}: {:?}",
            output.errors
        );
    }
}
