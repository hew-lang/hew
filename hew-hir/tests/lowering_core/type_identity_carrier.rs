//! Tests for the type/record defining-module identity carrier.
//!
//! Type identity is `(defining-module, name)`: a `pub type` lowered from a
//! package module carries `defining_module = Some(module_short)` on its
//! `HirTypeDecl`, while a root-program type carries `None`. The carrier is what
//! lets MIR layout keys and codegen symbol synthesis distinguish two same-named
//! types from different modules; these tests pin the population site and the
//! derived qualified key, including the root → bare mapping that keeps
//! single-module programs free of layout/symbol churn. Mirrors
//! `actor_identity_carrier.rs` for the type/record path.

use hew_hir::{dump_hir, lower_program_host_target, HirItem, HirTypeDecl, ResolutionCtx};
use hew_parser::ast::{Item, Program};
use hew_parser::module::{Module, ModuleGraph, ModulePath};
use hew_types::{module_registry::ModuleRegistry, Checker, ResolvedTy, TypeCheckOutput};

/// Build a `Program` containing a non-root module `bank` with arbitrary
/// source. Mirrors the imported-free-fn / actor-carrier harness shape.
fn build_program_with_imported_module(imported_src: &str, root_src: &str) -> Program {
    let imported = hew_parser::parse(imported_src);
    assert!(
        imported.errors.is_empty(),
        "imported parse errors: {:?}",
        imported.errors
    );
    let root = hew_parser::parse(root_src);
    assert!(
        root.errors.is_empty(),
        "root parse errors: {:?}",
        root.errors
    );

    let imported_id = ModulePath::new(["bank"]);
    let root_id = ModulePath::root();

    let imported_items: Vec<_> = imported
        .program
        .items
        .iter()
        .filter(|(item, _)| !matches!(item, Item::Import(_)))
        .cloned()
        .collect();

    // A root `import bank;` names the imported module's items, as the
    // module-graph builder resolves them.
    let mut root_items = root.program.items.clone();
    for (item, _) in &mut root_items {
        if let Item::Import(decl) = item {
            decl.resolved_items = Some(imported_items.clone().into());
        }
    }
    let imported_module = Module {
        id: imported_id.clone(),
        items: imported_items.into(),
        imports: Vec::new(),
        source_paths: Vec::new(),
        doc: None,
    };
    let root_module = Module {
        id: root_id.clone(),
        items: root_items.clone().into(),
        imports: Vec::new(),
        source_paths: Vec::new(),
        doc: None,
    };

    let mut graph = ModuleGraph::new(root_id.clone());
    graph.add_module(imported_module).expect("add imported");
    graph.add_module(root_module).expect("add root");
    graph.topo_order = vec![imported_id, root_id];

    Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root_items,
        module_graph: Some(graph),
        ..root.program
    }
}

fn lower_with_checker(program: &Program) -> (hew_hir::LowerOutput, TypeCheckOutput) {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let tco = checker.check_program(program);
    let output = lower_program_host_target(program, &tco, &ResolutionCtx);
    (output, tco)
}

fn find_type<'a>(output: &'a hew_hir::LowerOutput, name: &str) -> &'a HirTypeDecl {
    output
        .module
        .items
        .iter()
        .find_map(|item| {
            if let HirItem::TypeDecl(decl) = item {
                (decl.name == name).then_some(decl)
            } else {
                None
            }
        })
        .unwrap_or_else(|| {
            let names: Vec<&str> = output
                .module
                .items
                .iter()
                .filter_map(|item| {
                    if let HirItem::TypeDecl(decl) = item {
                        Some(decl.name.as_str())
                    } else {
                        None
                    }
                })
                .collect();
            panic!("missing type `{name}`; types present: {names:?}")
        })
}

/// A `pub type` lowered from a package module carries its defining module; a
/// root-program type carries `None`. The decl `name` stays bare in both cases
/// — qualification lives in the carrier, not the name.
#[test]
fn imported_type_carries_defining_module_and_root_type_carries_none() {
    let program = build_program_with_imported_module(
        "pub type Widget {\n    count: i64;\n}\n",
        "type Local {\n    total: i64;\n}\n\nfn main() -> i64 {\n    0\n}\n",
    );
    let (output, tco) = lower_with_checker(&program);
    assert!(tco.errors.is_empty(), "type errors: {:#?}", tco.errors);

    let imported = find_type(&output, "Widget");
    assert_eq!(
        imported.defining_module.as_deref(),
        Some("bank"),
        "package-module type must carry its defining module"
    );
    assert_eq!(imported.name, "Widget", "decl name stays bare");

    let local = find_type(&output, "Local");
    assert_eq!(
        local.defining_module, None,
        "root-program type identity is the root namespace"
    );
}

/// The qualified key derives dotted (`bank.Widget`) for module types and bare
/// for root types, and the symbol mangle of the bare form is the identity
/// mapping — the zero-churn guarantee for single-module programs.
#[test]
fn type_qualified_name_derives_dotted_for_module_and_bare_for_root() {
    let program = build_program_with_imported_module(
        "pub type Widget {\n    count: i64;\n}\n",
        "type Local {\n    total: i64;\n}\n\nfn main() -> i64 {\n    0\n}\n",
    );
    let (output, tco) = lower_with_checker(&program);
    assert!(tco.errors.is_empty(), "type errors: {:#?}", tco.errors);

    let imported = find_type(&output, "Widget");
    assert_eq!(imported.qualified_name(&output.module.defs), "bank.Widget");
    assert_eq!(
        hew_hir::mangle_dotted_name(&imported.qualified_name(&output.module.defs)),
        "bank$Widget",
        "module-type symbols mangle through the dotted-name authority"
    );

    let local = find_type(&output, "Local");
    assert_eq!(local.qualified_name(&output.module.defs), "Local");
    assert_eq!(
        hew_hir::mangle_dotted_name(&local.qualified_name(&output.module.defs)),
        "Local",
        "root-type qualified key mangles to the bare name unchanged"
    );
}

/// The HIR dump surfaces the qualified identity on imported type decls and
/// stays silent for root types — the human-readable proving signal for the
/// Stage-1 carrier.
#[test]
fn hir_dump_shows_qualified_identity_only_for_imported_types() {
    let program = build_program_with_imported_module(
        "pub type Widget {\n    count: i64;\n}\n",
        "type Local {\n    total: i64;\n}\n\nfn main() -> i64 {\n    0\n}\n",
    );
    let (output, tco) = lower_with_checker(&program);
    assert!(tco.errors.is_empty(), "type errors: {:#?}", tco.errors);

    let dump = dump_hir(&output.module);
    assert!(
        dump.contains("defining-module bank qualified=bank.Widget"),
        "imported type must show its qualified identity in the dump; dump:\n{dump}"
    );
    // The root type's line is `defining-module`-free — qualification only
    // appears for module-exported identities.
    assert!(
        !dump.contains("defining-module bank qualified=bank.Local"),
        "root type must not carry a defining-module line; dump:\n{dump}"
    );
}

/// A module-qualified user-type annotation (`bank.Widget`) must lower to a
/// `ResolvedTy::Named` that KEEPS the `{module}.{name}` qualifier. Without this
/// the HIR `resolve_named_type_ref` strips the module prefix to the bare short
/// name, and two same-bare-name types from different packages collapse to one
/// MIR layout key — the i8-vs-i64 `Widget` collision. The stamping is what lets
/// the layout/field-order lookup reach the correct per-module layout. Bare
/// references (single-module programs) keep their short name and are unaffected.
#[test]
fn qualified_user_type_annotation_keeps_module_qualifier_in_hir() {
    let program = build_program_with_imported_module(
        "pub type Widget {\n    v: i64;\n}\n",
        "import bank;\n\
         fn read(w: bank.Widget) -> i64 { w.v }\n\
         fn main() -> i64 { 0 }",
    );
    let (output, tco) = lower_with_checker(&program);
    assert!(tco.errors.is_empty(), "type errors: {:#?}", tco.errors);

    let read_fn = output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Function(f) if f.name == "read" => Some(f),
            _ => None,
        })
        .expect("root `read` function must lower");
    let param = read_fn.params.first().expect("read has one param");
    match &param.ty {
        ResolvedTy::Named {
            head: name_head, ..
        } => assert_eq!(
            name_head.spelling(),
            "bank.Widget",
            "qualified annotation must keep its module qualifier into HIR, not strip to bare"
        ),
        other => panic!("expected ResolvedTy::Named, got {other:?}"),
    }
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "one fixture row per encoding carrier keeps every format's identity visible"
)]
fn checked_member_types_preserve_nominal_opacity_through_hir() {
    use hew_types::BuiltinType;
    let option = |inner| ResolvedTy::named_builtin(BuiltinType::Option, vec![inner]);
    let vector = |inner| ResolvedTy::named_builtin(BuiltinType::Vec, vec![inner]);

    for (definition, name, builtin) in [
        ("#[opaque] type Handle {}", "Handle", None),
        (
            "import std.encoding.json;",
            "json.Value",
            Some(BuiltinType::JsonValue),
        ),
        (
            "import std.encoding.yaml;",
            "yaml.Value",
            Some(BuiltinType::YamlValue),
        ),
        (
            "import std.encoding.toml;",
            "toml.Value",
            Some(BuiltinType::TomlValue),
        ),
    ] {
        let source = format!(
            r"{definition}
            type Value {{ count: i64; }}
            type Envelope {{
                value: {name};
                nested: (Option<{name}>, Vec<{name}>);
                callback: fn({name}) -> {name};
                ordinary: Value;
            }}
            enum Payload {{
                Direct({name});
                Nested {{ value: Option<Vec<{name}>>; }}
            }}
            fn main() -> i64 {{ 0 }}"
        );
        let parsed = hew_parser::parse(&source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .unwrap()
            .to_path_buf();
        let checked = Checker::new(ModuleRegistry::new(vec![root])).check_program(&parsed.program);
        let head = match builtin {
            Some(builtin) => hew_types::TypeHead::Builtin(builtin),
            None => hew_types::TypeHead::Nominal(hew_types::NominalHead::new(
                checked
                    .defs
                    .lookup_path("Handle")
                    .map(hew_types::NominalId::of_declaration)
                    .expect("Handle declaration"),
                "Handle",
            )),
        };
        let expected = ResolvedTy::Named {
            head,
            args: Vec::new(),
            is_opaque: true,
        };
        let hir = lower_program_host_target(&parsed.program, &checked, &ResolutionCtx);
        assert!(checked.errors.is_empty(), "{:?}", checked.errors);
        assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
        let fields = &find_type(&hir, "Envelope").fields;
        let published = &checked.type_fact_context.declarations()[&checked
            .defs
            .lookup_path("Envelope")
            .map(hew_types::NominalId::of_declaration)
            .unwrap()]
            .members;
        assert_eq!(
            published,
            &fields
                .iter()
                .map(|field| field.ty.clone())
                .collect::<Vec<_>>()
        );
        assert_eq!(published[0], expected);
        assert_eq!(
            published[1],
            ResolvedTy::Tuple(vec![option(expected.clone()), vector(expected.clone()),])
        );
        let ResolvedTy::Function { params, ret, .. } = &published[2] else {
            panic!("expected callable member");
        };
        assert_eq!(
            params,
            &[hew_types::CallableParameter::borrowed(expected.clone())]
        );
        assert_eq!(ret.as_ref(), &expected);
        assert_eq!(
            published[3],
            ResolvedTy::named_head(
                hew_types::TypeHead::of_declaration(
                    &checked.defs,
                    checked
                        .defs
                        .lookup_path("Value")
                        .map(hew_types::NominalId::of_declaration)
                        .unwrap()
                ),
                vec![]
            )
        );

        let payload = find_type(&hir, "Payload");
        let mut variants: Vec<_> = payload.variants.iter().collect();
        variants.sort_by_key(|variant| &variant.name);
        let payloads: Vec<_> = variants
            .into_iter()
            .flat_map(hew_hir::HirVariant::field_tys)
            .collect();
        assert_eq!(
            checked.type_fact_context.declarations()[&checked
                .defs
                .lookup_path("Payload")
                .map(hew_types::NominalId::of_declaration)
                .unwrap()]
                .members,
            payloads
        );
        assert_eq!(payloads, vec![expected.clone(), option(vector(expected))]);
    }
}
