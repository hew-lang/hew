#[allow(
    clippy::wildcard_imports,
    reason = "checker tests share private helpers"
)]
use super::*;
use crate::traits::TraitRegistry;
use crate::{CloneKind, SendFact, ValueCapability, ValueClass, ValueMethodPlan};

const VALUE_SOURCE: &str = "#[opaque] pub type Value {}";

#[test]
fn encoding_values_cross_local_receives_with_their_owned_layouts() {
    let source = format!(
        "{VALUE_SOURCE}\n\
         type Wrapped {{ value: Value; nested: Vec<Option<Value>>; }}\n\
         actor Inbox {{\n\
             receive fn direct(value: Value) {{}}\n\
             receive fn wrapped(value: Wrapped) {{}}\n\
         }}"
    );
    for format in ["json", "yaml", "toml"] {
        let module = ["std", "encoding", format].map(str::to_string);
        let output = check_source_in_canonical_std_module(&source, &module);
        assert!(output.errors.is_empty(), "{format}: {:?}", output.errors);

        let wire = check_source_in_canonical_std_module(
            &format!(
                "{VALUE_SOURCE}\n\
                 fn require_wire<T: Serializable>(value: T) {{}}\n\
                 fn remote_payload(value: Value) {{ require_wire(value); }}"
            ),
            &module,
        );
        assert!(wire.errors.iter().any(|error| {
            error.kind == TypeErrorKind::BoundsNotSatisfied
                && error.message.contains("Serializable")
        }));

        let lookalike = check_source_in_module(&source, module.to_vec());
        assert!(lookalike
            .errors
            .iter()
            .any(|error| matches!(error.kind, TypeErrorKind::OpaqueMessagePayload { .. })));
    }
}

fn encoding_ty(kind: BuiltinType) -> Ty {
    Ty::Named {
        args: vec![],
        head: crate::TypeHead::Builtin(kind),
    }
}

fn parsed_items(source: &str) -> Vec<Spanned<Item>> {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    parsed.program.items
}

#[test]
fn encoding_values_require_shipped_source_and_have_semantic_copy_facts() {
    for (format, kind) in [
        ("json", BuiltinType::JsonValue),
        ("yaml", BuiltinType::YamlValue),
        ("toml", BuiltinType::TomlValue),
    ] {
        let source = format!("{VALUE_SOURCE}\npub fn identity(value: Value) -> Value {{ value }}");
        let module: Vec<String> = ["std", "encoding", format].map(str::to_string).into();
        let output = check_source_in_canonical_std_module(&source, &module);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        let ty = &output.sigs()[&format!("std.encoding.{format}.identity")].return_type;
        assert_eq!(ty, &encoding_ty(kind));
        let declaration = &output.type_fact_context.declarations()
            [&output.defs.builtin_declaration(kind).unwrap()];
        assert_eq!(declaration.builtin, Some(kind));
        assert!(declaration.is_opaque);
        assert_ne!(
            ty_is_eq_eligible(ty, output.types()),
            EqEligibility::Eligible
        );
        let resolved = ResolvedTy::from_ty(ty).unwrap();
        let facts = output.type_facts[&resolved];
        assert_eq!(
            (facts.class, facts.clone),
            (ValueClass::CowValue, CloneKind::DeepCopy)
        );
        assert_eq!(facts.send, SendFact::Known(true));
        assert!(!facts.eq && !facts.hash);
        let mut service = TypeFactService::new(output.type_fact_context, output.type_facts);
        for capability in [ValueCapability::Eq, ValueCapability::Hash] {
            assert!(service
                .capability_plan(&resolved, capability)
                .unwrap()
                .is_none());
        }

        let lookalike = check_source_in_module(&source, module.clone());
        assert!(lookalike.errors.is_empty(), "{:?}", lookalike.errors);
        let ty = &lookalike.sigs()[&format!("std.encoding.{format}.identity")].return_type;
        assert!(matches!(
            ty,
            Ty::Named {
                head: crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_),
                ..
            }
        ));
        assert_eq!(
            lookalike.type_fact_context.declarations()[&lookalike
                .defs
                .lookup_path(kind.canonical_name())
                .map(crate::NominalId::of_declaration)
                .unwrap()]
                .builtin,
            None
        );

        let comparison = check_source_in_canonical_std_module(
            &format!("{source}\nfn compare(left: Value, right: Value) -> bool {{ left == right }}"),
            &module,
        );
        assert!(
            comparison.errors.iter().any(|error| {
                error.kind == TypeErrorKind::NotComparable
                    && error.message.contains("no selected Eq implementation")
            }),
            "{:?}",
            comparison.errors
        );
    }
}

#[test]
fn encoding_values_select_only_explicit_eq_methods() {
    for (format, kind) in [
        ("json", BuiltinType::JsonValue),
        ("yaml", BuiltinType::YamlValue),
        ("toml", BuiltinType::TomlValue),
    ] {
        let source = format!(
            "{VALUE_SOURCE}\nimpl Eq for Value {{ fn eq(self, other: Value) -> bool {{ true }} }}\n\
             pub fn compare(left: Vec<Value>, right: Vec<Value>) -> bool {{ left == right }}"
        );
        let module: Vec<String> = ["std", "encoding", format].map(str::to_string).into();
        let output = check_source_in_canonical_std_module(&source, &module);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        let module = output
            .defs
            .module_for_path(&format!("std.encoding.{format}"));
        let expected = output
            .fn_sigs
            .keys()
            .copied()
            .find(|id| output.defs.module(*id) == module && output.defs.name(*id).as_str() == "eq")
            .expect("the source Eq method keeps its declaration");
        let mut service = TypeFactService::new(output.type_fact_context, output.type_facts);
        for opaque in [false, true] {
            let mut resolved = ResolvedTy::from_ty(&encoding_ty(kind)).unwrap();
            let ResolvedTy::Named { is_opaque, .. } = &mut resolved else {
                unreachable!()
            };
            *is_opaque = opaque;
            let selected = service
                .capability_plan(&resolved, ValueCapability::Eq)
                .unwrap()
                .unwrap();
            assert_eq!(
                selected.plan(),
                &ValueMethodPlan::User {
                    method: expected,
                    type_args: vec![]
                }
            );
            assert!(service
                .capability_plan(&resolved, ValueCapability::Hash)
                .unwrap()
                .is_none());
        }
    }
}

#[test]
fn generic_equality_preserves_opaque_encoding_type_arguments() {
    for (format, kind) in [
        ("json", BuiltinType::JsonValue),
        ("yaml", BuiltinType::YamlValue),
        ("toml", BuiltinType::TomlValue),
    ] {
        let source = format!(
            r"
            {VALUE_SOURCE}
            type Holder<T> {{ value: T; }}
            impl<T> Eq for Holder<T> {{ fn eq(self, other: Holder<T>) -> bool {{ true }} }}
        "
        );
        let module: Vec<String> = ["std", "encoding", format].map(str::to_string).into();
        let output = check_source_in_canonical_std_module(&source, &module);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        let mut service = TypeFactService::new(output.type_fact_context, output.type_facts);
        let value = ResolvedTy::Named {
            args: vec![],
            head: crate::TypeHead::Builtin(kind),
            is_opaque: true,
        };
        for argument in [
            value.clone(),
            ResolvedTy::named_builtin(BuiltinType::Option, vec![value]),
        ] {
            let receiver = ResolvedTy::named_head(
                crate::TypeHead::of_declaration(
                    service.defs(),
                    service
                        .defs()
                        .lookup_path(&format!("std.encoding.{format}.Holder"))
                        .map(crate::NominalId::of_declaration)
                        .unwrap(),
                ),
                vec![argument.clone()],
            );
            let selection = service
                .capability_plan(&receiver, ValueCapability::Eq)
                .unwrap()
                .unwrap();
            let ValueMethodPlan::User { type_args, .. } = selection.plan() else {
                panic!("expected explicit generic equality")
            };
            assert_eq!(type_args, &[argument]);
        }
    }
}

#[test]
fn encoding_value_markers_come_from_owned_tree_contract() {
    let registry = TraitRegistry::new();
    for kind in [
        BuiltinType::JsonValue,
        BuiltinType::YamlValue,
        BuiltinType::TomlValue,
    ] {
        let ty = encoding_ty(kind);
        for marker in [
            MarkerTrait::Clone,
            MarkerTrait::Drop,
            MarkerTrait::Send,
            MarkerTrait::Sync,
        ] {
            assert!(
                registry.implements_marker(&ty, marker),
                "{kind:?}: {marker:?}"
            );
        }
        for marker in [
            MarkerTrait::Copy,
            MarkerTrait::Resource,
            MarkerTrait::Eq,
            MarkerTrait::Hash,
        ] {
            assert!(
                !registry.implements_marker(&ty, marker),
                "{kind:?}: {marker:?}"
            );
        }
    }
}

#[test]
fn encoding_value_names_do_not_grant_catalogue_authority() {
    for name in [
        "Value",
        "JsonValue",
        "YamlValue",
        "TomlValue",
        "json.Value",
        "yaml.Value",
        "toml.Value",
        "alias.Value",
        "std.encoding.json.Value",
        "std.encoding.yaml.Value",
        "std.encoding.toml.Value",
    ] {
        assert_eq!(crate::lookup_builtin_type(name), None, "{name}");
        assert_eq!(
            Checker::default().resolved_builtin_type(name),
            None,
            "{name}"
        );
    }
    let output = check_source(
        "#[resource] #[opaque] type Value {}\nimpl Value { fn close(consume self) {} }\nfn identity(consume value: Value) -> Value { value }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let ty = &output.sigs()["identity"].return_type;
    assert!(matches!(
        ty,
        Ty::Named {
            head: crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_),
            ..
        }
    ));
    let facts = output.type_facts[&ResolvedTy::from_ty(ty).unwrap()];
    assert_eq!(
        (facts.class, facts.clone),
        (ValueClass::AffineResource, CloneKind::None)
    );
}

#[test]
fn encoding_value_import_aliases_preserve_identity_inside_generics() {
    for (format, kind) in [
        ("json", BuiltinType::JsonValue),
        ("yaml", BuiltinType::YamlValue),
        ("toml", BuiltinType::TomlValue),
    ] {
        for import_source in [
            format!("import std.encoding.{format} as encoded;"),
            format!("import std.encoding.{format}.{{Value as Selected}};"),
        ] {
            let mut items = parsed_items(&import_source);
            let Item::Import(import) = &mut items[0].0 else {
                panic!("import fixture")
            };
            import.resolved_items = Some(parsed_items(VALUE_SOURCE).into());
            let source_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .parent()
                .unwrap()
                .join(format!("std/encoding/{format}/{format}.hew"));
            import.resolved_source_paths = vec![source_path];
            let spelling = if import.module_alias.is_some() {
                "encoded.Value"
            } else {
                "Selected"
            };
            items.extend(parsed_items(&format!(
                "type Value {{ number: i64; }}\n\
                 type Envelope<T> {{ payload: T; }}\n\
                 fn identity(value: Envelope<Option<{spelling}>>) -> Envelope<Option<{spelling}>> {{ value }}"
            )));

            // The import names the checkout's shipped source, so the checkout
            // is the std root this check is given.
            let output = Checker::new(test_registry()).check_program(&Program {
                expansions: hew_parser::macro_syntax::ExpansionMap::default(),
                module_graph: None,
                items,
                module_doc: None,
            });
            assert!(
                output.errors.is_empty(),
                "{import_source}: {:?}",
                output.errors
            );
            let expected = Ty::named_in(
                &output.defs,
                "Envelope",
                vec![Ty::option(encoding_ty(kind))],
            );
            assert_eq!(output.sigs()["identity"].return_type, expected);
            let resolved = ResolvedTy::from_ty(&expected).unwrap();
            let facts = output.type_facts[&resolved];
            assert_eq!(
                (facts.class, facts.clone),
                (ValueClass::CowValue, CloneKind::FieldWise)
            );
        }
    }
}

#[test]
fn encoding_value_reexported_signature_preserves_original_owner() {
    let relay_path = std::path::PathBuf::from("encoding-value-relay.hew");
    let mut relay = parsed_items("import std.encoding.json as data; pub fn round_trip(value: Vec<data.Value>) -> Vec<data.Value> { value }");
    let Item::Import(import) = &mut relay[0].0 else {
        panic!("import fixture")
    };
    import.resolved_items = Some(parsed_items(VALUE_SOURCE).into());
    import.resolved_source_paths = vec![std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .join("std/encoding/json/json.hew")];
    let mut items = parsed_items("import relay.{round_trip as forward};");
    let Item::Import(import) = &mut items[0].0 else {
        panic!("import fixture")
    };
    import.resolved_items = Some(relay.clone().into());
    import.resolved_item_source_paths = vec![relay_path.clone(); relay.len()];
    import.resolved_source_paths = vec![relay_path.clone()];
    let root = ModulePath::root();
    let json = ModulePath::new(["std", "encoding", "json"]);
    let relay_id = ModulePath::new(["relay"]);
    let mut graph = ModuleGraph::new(root.clone());
    graph
        .add_module(Module {
            id: json.clone(),
            items: parsed_items(VALUE_SOURCE).into(),
            imports: vec![],
            source_paths: vec![std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .parent()
                .unwrap()
                .join("std/encoding/json/json.hew")],
            doc: None,
        })
        .unwrap();
    graph
        .add_module(Module {
            id: relay_id.clone(),
            items: relay.into(),
            imports: vec![],
            source_paths: vec![relay_path],
            doc: None,
        })
        .unwrap();
    graph
        .add_module(Module {
            id: root.clone(),
            items: items.clone().into(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .unwrap();
    graph.topo_order = vec![json, relay_id, root];
    let output = Checker::new(test_registry()).check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items,
        module_graph: Some(graph),
        module_doc: None,
    });
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(
        output
            .sigs()
            .test_entry(&output.import_fn_name_aliases[&(None, 0, "forward".to_string())])
            .expect("signature")
            .return_type,
        Ty::Named {
            args: vec![encoding_ty(BuiltinType::JsonValue)],
            head: crate::TypeHead::Builtin(BuiltinType::Vec)
        }
    );
}

#[test]
fn encoding_value_import_alias_cannot_promote_a_same_named_user_resource() {
    let mut items = parsed_items("import user.format as json;");
    let Item::Import(import) = &mut items[0].0 else {
        panic!("import fixture")
    };
    import.resolved_items = Some(
        parsed_items(
            "#[resource] #[opaque] pub type Value {}\nimpl Value { pub fn close(consume self) {} }",
        )
        .into(),
    );
    items.extend(parsed_items(
        "fn identity(consume value: json.Value) -> json.Value { value }",
    ));
    let output = check_items(items);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let ty = &output.sigs()["identity"].return_type;
    assert_eq!(ty, &Ty::named_in(&output.defs, "user.format.Value", vec![]));
    let facts = output.type_facts[&ResolvedTy::from_ty(ty).unwrap()];
    assert_eq!(
        (facts.class, facts.clone),
        (ValueClass::AffineResource, CloneKind::None)
    );
}

#[test]
fn encoding_extern_calls_require_the_exact_shipped_declaration_and_signature() {
    use crate::{EncodingFormat, EncodingOp, RuntimeCallFamily};
    for (format, encoding) in [
        ("json", EncodingFormat::Json),
        ("yaml", EncodingFormat::Yaml),
        ("toml", EncodingFormat::Toml),
    ] {
        let source = format!(
            r#"
            {VALUE_SOURCE}
            extern "C" {{
                fn hew_{format}_parse(text: string) -> Value;
                fn hew_{format}_object_set(parent: Value, key: string, consume child: Value);
                fn hew_{format}_get_int(value: Value) -> i64;
                fn hew_{format}_eq(left: Value, right: Value) -> i32;
            }}
            pub fn probe(text: string, parent: Value) -> i64 {{
                let parsed = unsafe {{ hew_{format}_parse(text) }};
                unsafe {{ hew_{format}_object_set(parent, text, parsed); }}
                let _ = unsafe {{ hew_{format}_eq(parent, parent) }};
                unsafe {{ hew_{format}_get_int(parent) }}
            }}
        "#
        );
        let module = ["std", "encoding", format].map(str::to_string).to_vec();
        let (canonical, canonical_idx) =
            super::check_source_in_canonical_std_module_with_index(&source, &module);
        assert!(canonical.errors.is_empty(), "{:?}", canonical.errors);
        for op in [
            EncodingOp::Parse,
            EncodingOp::ObjectSet,
            EncodingOp::GetInt,
            EncodingOp::Eq,
        ] {
            assert!(
                super::module_values(&canonical.direct_call_targets, canonical_idx).any(|target| {
                    *target
                        == CallTarget::Runtime(RuntimeCallFamily::Encoding {
                            format: encoding,
                            op,
                        })
                }),
                "missing {op:?}: {:?}",
                canonical.direct_call_targets
            );
        }
        let (lookalike, lookalike_idx) = super::check_source_in_module_with_index(&source, module);
        assert!(lookalike.errors.is_empty(), "{:?}", lookalike.errors);
        assert!(
            super::module_values(&lookalike.direct_call_targets, lookalike_idx).all(
                |target| !matches!(
                    target,
                    CallTarget::Runtime(RuntimeCallFamily::Encoding { .. })
                )
            )
        );

        // A malformed shipped ABI is rejected at its declaration.
        let malformed = source
            .replace("-> i64;", "-> i32;")
            .replace("-> i64 {", "-> i32 {");
        let (wrong, wrong_idx) = super::check_source_in_canonical_std_module_with_index(
            &malformed,
            &["std".into(), "encoding".into(), format.into()],
        );
        assert!(
            wrong.errors.iter().any(|error| error.kind
                == crate::error::TypeErrorKind::MalformedStdSource
                && error
                    .message
                    .contains("does not match the runtime signature")),
            "{:?}",
            wrong.errors
        );
        assert!(
            !super::module_values(&wrong.direct_call_targets, wrong_idx).any(|target| *target
                == CallTarget::Runtime(RuntimeCallFamily::Encoding {
                    format: encoding,
                    op: EncodingOp::GetInt
                }))
        );
    }
}

#[test]
fn user_extern_with_canonical_value_arguments_never_gains_encoding_authority() {
    let mut items = parsed_items("import std.encoding.json as data;");
    let Item::Import(import) = &mut items[0].0 else {
        panic!("import fixture")
    };
    import.resolved_items = Some(parsed_items(VALUE_SOURCE).into());
    import.resolved_source_paths = vec![std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .join("std/encoding/json/json.hew")];
    items.extend(parsed_items(
        r#"
        extern "C" { fn hew_json_get_int(value: data.Value) -> i64; }
        fn probe(value: data.Value) -> i64 { unsafe { hew_json_get_int(value) } }
    "#,
    ));
    let output = check_items(items);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(super::root_values(&output.direct_call_targets).any(|target| matches!(target,
        CallTarget::Extern { endpoint, trusted_compiled_stdlib: false, .. } if endpoint == "hew_json_get_int")));
    assert!(
        super::root_values(&output.direct_call_targets).all(|target| !matches!(
            target,
            CallTarget::Runtime(crate::RuntimeCallFamily::Encoding { .. })
        ))
    );
}

#[test]
#[allow(
    clippy::too_many_lines,
    reason = "one cross-module fixture and its identity assertions"
)]
fn selected_encoding_import_preserves_result_and_option_try_payload_identity() {
    for (format, kind) in [
        ("json", BuiltinType::JsonValue),
        ("yaml", BuiltinType::YamlValue),
        ("toml", BuiltinType::TomlValue),
    ] {
        let source = format!(
            r#"
            import std.encoding.{format}.{{self, Value}};
            fn required_field(obj: Value, key: string) -> Result<Value, string> {{
                match obj.get_field(key) {{
                    .Ok(.Some(value)) => .Ok(value),
                    .Ok(.None) => .Err("missing field"),
                    .Err(error) => .Err(error),
                }}
            }}
            fn result_probe(obj: Value) -> Value fails string {{
                let child = required_field(obj, "field")?;
                child
            }}
            fn optional_field(obj: Value) -> Option<Value> {{ .Some(obj) }}
            fn option_probe(obj: Value) -> Option<Value> {{
                let child = optional_field(obj)?;
                .Some(child)
            }}
        "#
        );
        let mut items = parsed_items(&source);
        let Item::Import(import) = &mut items[0].0 else {
            panic!("import fixture")
        };
        let imported = parsed_items(&format!(
            r"
            {VALUE_SOURCE}
            impl Value {{
                pub fn get_field(self, key: string) -> Result<Option<Value>, string> {{
                    .Ok(.Some(self))
                }}
            }}
        "
        ));
        import.resolved_items = Some(imported.clone().into());
        import.resolved_source_paths = vec![std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .unwrap()
            .join(format!("std/encoding/{format}/{format}.hew"))];
        let source_paths = import.resolved_source_paths.clone();
        let root = ModulePath::root();
        let module = ModulePath::new([
            "std".to_string(),
            "encoding".to_string(),
            format.to_string(),
        ]);
        let mut graph = ModuleGraph::new(root.clone());
        for node in [
            Module {
                id: module.clone(),
                items: imported.into(),
                imports: vec![],
                source_paths,
                doc: None,
            },
            Module {
                id: root.clone(),
                items: items.clone().into(),
                imports: vec![],
                source_paths: vec![],
                doc: None,
            },
        ] {
            graph.add_module(node).unwrap();
        }
        graph.topo_order = vec![module, root];
        let output = Checker::new(test_registry()).check_program(&Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            items,
            module_graph: Some(graph),
            module_doc: None,
        });
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        let expected = encoding_ty(kind);
        for (call, function, container) in [
            (
                "required_field(obj, \"field\")",
                "required_field",
                Ty::result(expected.clone(), Ty::String),
            ),
            (
                "optional_field(obj)",
                "optional_field",
                Ty::option(expected.clone()),
            ),
        ] {
            assert_eq!(output.sigs()[function].return_type, container);
            let start = source.rfind(call).unwrap();
            let end = start + call.len();
            assert_eq!(
                output.expr_types[&SpanKey::in_module(&(start..end), 0)],
                container
            );
            assert_eq!(
                output.expr_types[&SpanKey::in_module(&(start..end + 1), 0)],
                expected
            );
        }
    }
}
