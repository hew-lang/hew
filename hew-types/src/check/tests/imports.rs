#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

fn selected_import(names: &[&str]) -> ImportSpec {
    ImportSpec::Names(
        names
            .iter()
            .map(|name| ImportName {
                name: Ident::new(name),
                alias: None,
            })
            .collect(),
    )
}

fn parsed_import_items(source: &str) -> Vec<Spanned<Item>> {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "import fixture parse errors: {:#?}",
        parsed.errors
    );
    parsed.program.items
}

fn selected_actor_import(path: &[&str], alias: Option<&str>, actor_source: &str) -> ImportDecl {
    make_user_import(
        path,
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Worker"),
            alias: alias.map(Ident::new),
        }])),
        parsed_import_items(actor_source),
    )
}

fn test_type_def<'a>(checker: &'a Checker, path: &str) -> Option<&'a TypeDef> {
    checker.type_defs.iter().find_map(|(id, definition)| {
        (checker.defs.path(id.declaration()) == path).then_some(definition)
    })
}

#[test]
fn selective_self_keeps_real_import_collisions() {
    let import = |module: &[&str], names: &[&str]| {
        Item::Import(make_user_import(
            module,
            Some(selected_import(names)),
            parsed_import_items("pub fn read() -> i64 { 1 }"),
        ))
    };
    for (imports, binding) in [
        (vec![(import(&["pool"], &["self", "self"]), 0..25)], "pool"),
        (
            vec![
                (import(&["pool"], &["self", "read"]), 0..25),
                (import(&["portable"], &["self", "read"]), 26..54),
            ],
            "read",
        ),
        (
            vec![
                (import(&["left", "pool"], &["self"]), 0..24),
                (import(&["right", "pool"], &["self"]), 25..51),
            ],
            "pool",
        ),
    ] {
        let output = check_items(imports);
        let errors = output
            .errors
            .iter()
            .filter(|error| error.kind == TypeErrorKind::ImportBindingCollision)
            .collect::<Vec<_>>();
        assert_eq!(errors.len(), 1, "{:#?}", output.errors);
        assert!(
            errors[0].message.contains(&format!("`{binding}`")),
            "{errors:#?}"
        );
    }
}

#[test]
fn colliding_import_publishes_none_of_its_other_bindings() {
    let first = make_user_import(
        &["left"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("first"),
            alias: Some(Ident::new("shared")),
        }])),
        vec![(Item::Function(make_pub_fn("first", vec![], None)), 0..5)],
    );
    let second = make_user_import(
        &["right"],
        Some(ImportSpec::Names(vec![
            ImportName {
                name: Ident::new("second"),
                alias: Some(Ident::new("shared")),
            },
            ImportName {
                name: Ident::new("only_second"),
                alias: None,
            },
        ])),
        vec![
            (Item::Function(make_pub_fn("second", vec![], None)), 0..6),
            (
                Item::Function(make_pub_fn("only_second", vec![], None)),
                7..18,
            ),
        ],
    );
    let output = check_items(vec![
        (Item::Import(first), 0..20),
        (Item::Import(second), 21..50),
    ]);

    assert!(output
        .errors
        .iter()
        .any(|error| error.kind == TypeErrorKind::ImportBindingCollision));
    assert!(output
        .import_fn_name_aliases
        .contains_key(&(None, 0, "shared".to_string())));
    assert!(!output
        .import_fn_name_aliases
        .contains_key(&(None, 0, "only_second".to_string())));
}

#[test]
fn prelude_collision_rejects_the_entire_import() {
    let import = make_user_import(
        &["user", "helpers"],
        Some(ImportSpec::Names(vec![
            ImportName {
                name: Ident::new("custom_print"),
                alias: Some(Ident::new("Iterator")),
            },
            ImportName {
                name: Ident::new("safe_helper"),
                alias: None,
            },
        ])),
        vec![
            (
                Item::Function(make_pub_fn("custom_print", vec![], None)),
                0..12,
            ),
            (
                Item::Function(make_pub_fn("safe_helper", vec![], None)),
                13..24,
            ),
        ],
    );
    let output = check_items(vec![(Item::Import(import), 0..40)]);

    assert!(output
        .errors
        .iter()
        .any(|error| error.kind == TypeErrorKind::ImportPreludeCollision));
    assert!(!output.sigs().contains("safe_helper"));
}

#[test]
fn peer_files_resolve_same_module_alias_from_their_own_imports() {
    let alpha = hew_parser::parse("pub fn value() -> i64 { 7 }");
    let beta = hew_parser::parse("pub fn value() -> bool { true }");
    let mut left =
        hew_parser::parse("import alpha as util; pub fn from_left() -> i64 { util.value() }");
    let mut right =
        hew_parser::parse("import beta as util; pub fn from_right() -> bool { util.value() }");
    for parsed in [&alpha, &beta, &left, &right] {
        assert!(
            parsed.errors.is_empty(),
            "fixture parse: {:?}",
            parsed.errors
        );
    }
    for (program, resolved) in [
        (&mut left.program, alpha.program.items),
        (&mut right.program, beta.program.items),
    ] {
        let import = program
            .items
            .iter_mut()
            .find_map(|(item, _)| match item {
                Item::Import(import) => Some(import),
                _ => None,
            })
            .expect("peer import");
        import.resolved_items = Some(resolved.into());
    }

    let root_id = ModulePath::root();
    let shared_id = ModulePath::new(["shared"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    let mut shared_items = left.program.items;
    let left_count = shared_items.len();
    shared_items.extend(right.program.items);
    graph
        .add_module(Module {
            id: shared_id.clone(),
            items: shared_items,
            imports: vec![],
            source_paths: vec!["shared/left.hew".into(), "shared/right.hew".into()],
            doc: None,
        })
        .expect("shared module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: vec![],
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("root module");
    graph.item_sources.insert(
        "shared".to_string(),
        std::iter::repeat_n("shared/left.hew".into(), left_count)
            .chain(std::iter::repeat_n(
                "shared/right.hew".into(),
                graph.modules[&shared_id].items.len() - left_count,
            ))
            .collect(),
    );
    graph.topo_order = vec![shared_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_graph: Some(graph),
        module_doc: None,
    });
    assert!(
        output.errors.is_empty(),
        "peer imports must remain file-local: {:#?}",
        output.errors
    );
    let owners: HashSet<_> = output
        .module_import_bindings
        .iter()
        .filter(|((module, _, binding), _)| {
            module.as_deref() == Some("shared") && binding == "util"
        })
        .map(|(_, owner)| owner.as_str())
        .collect();
    assert_eq!(owners, HashSet::from(["alpha", "beta"]));
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "the regression constructs a multi-file module graph with an early import seed"
)]
fn early_lifecycle_seed_uses_the_importing_peer_file_index() {
    let failure_path: std::path::PathBuf = "std/failure.hew".into();
    let first_peer: std::path::PathBuf = "consumer/first.hew".into();
    let second_peer: std::path::PathBuf = "consumer/second.hew".into();
    let failure = hew_parser::parse("pub enum CrashKind {\n    Crashed;\n}\n");
    let first = hew_parser::parse("pub fn untouched() {}");
    let mut second = hew_parser::parse(
        "import std.failure.{CrashKind as Kind};\n\npub type Holder {\n    kind: Kind;\n}\n",
    );
    for parsed in [&failure, &first, &second] {
        assert!(
            parsed.errors.is_empty(),
            "fixture parse: {:?}",
            parsed.errors
        );
    }
    let import = second
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("peer import");
    import.resolved_items = Some(failure.program.items.clone().into());
    import.resolved_item_source_paths =
        std::iter::repeat_n(failure_path.clone(), failure.program.items.len()).collect();
    import.resolved_source_paths = vec![failure_path.clone()];

    let root_id = ModulePath::root();
    let failure_id = ModulePath::new(["std", "failure"]);
    let consumer_id = ModulePath::new(["consumer"]);
    let mut consumer_items = first.program.items;
    let first_count = consumer_items.len();
    consumer_items.extend(second.program.items);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: failure_id.clone(),
            items: failure.program.items,
            imports: vec![],
            source_paths: vec![failure_path],
            doc: None,
        })
        .expect("failure module");
    graph
        .add_module(Module {
            id: consumer_id.clone(),
            items: consumer_items,
            imports: vec![hew_parser::module::ModuleImport {
                target: failure_id.clone(),
                spec: Some(ImportSpec::Names(vec![ImportName {
                    name: Ident::new("CrashKind"),
                    alias: Some(Ident::new("Kind")),
                }])),
                span: 0..45,
            }],
            source_paths: vec![first_peer.clone(), second_peer.clone()],
            doc: None,
        })
        .expect("consumer module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: vec![],
            imports: vec![],
            source_paths: vec!["main.hew".into()],
            doc: None,
        })
        .expect("root module");
    graph.item_sources.insert(
        "consumer".to_string(),
        std::iter::repeat_n(first_peer, first_count)
            .chain(std::iter::repeat_n(
                second_peer.clone(),
                graph.modules[&consumer_id].items.len() - first_count,
            ))
            .collect(),
    );
    graph.topo_order = vec![failure_id, consumer_id, root_id];
    let second_file_idx = graph
        .file_span_indices()
        .path_index(&second_peer)
        .expect("second peer index");

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_graph: Some(graph),
        module_doc: None,
    });
    assert_eq!(
        output.import_type_name_aliases.get(&(
            Some("consumer".to_string()),
            second_file_idx,
            "Kind".to_string(),
        )),
        Some(&"std.failure.CrashKind".to_string())
    );
    assert!(
        !output.import_type_name_aliases.contains_key(&(
            Some("consumer".to_string()),
            0,
            "Kind".to_string(),
        )),
        "a non-root import must never publish under root file index 0: {:#?}",
        output.import_type_name_aliases
    );
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "the regression constructs a complete three-module graph with source attribution"
)]
fn resolved_module_copy_reenters_declaring_file_import_scope() {
    let color_path: std::path::PathBuf = "pkgs/aliassrc.hew".into();
    let consumer_path: std::path::PathBuf = "pkgs/deepalias.hew".into();
    let mut color = hew_parser::parse("pub enum Color {\n    Blue(i64);\n}\n");
    let mut consumer = hew_parser::parse(
        r"import hew.aliassrc.{Color as Hue};

pub type AliasBox {
    item: Hue;
}

pub enum AliasWrap {
    Has(Hue);
}

pub fn make() -> Hue {
    Hue.Blue(7)
}

pub fn score() -> i64 {
    let boxed: AliasBox = AliasBox { item: make() };
    let wrapped: AliasWrap = AliasWrap.Has(boxed.item);
    match wrapped {
        AliasWrap.Has(color) => match color {
            Hue.Blue(value) => value,
            _ => 0,
        }
    }
}
",
    );
    let mut root = hew_parser::parse("import hew.deepalias;");
    for parsed in [&color, &consumer, &root] {
        assert!(
            parsed.errors.is_empty(),
            "fixture parse: {:?}",
            parsed.errors
        );
    }

    let color_item_count = color.program.items.len();
    let consumer_import = consumer
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("consumer import");
    consumer_import.resolved_items = Some(color.program.items.clone().into());
    consumer_import.resolved_item_source_paths =
        std::iter::repeat_n(color_path.clone(), color_item_count).collect();
    consumer_import.resolved_source_paths = vec![color_path.clone()];

    let consumer_item_count = consumer.program.items.len();
    let root_import = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("root import");
    root_import.resolved_items = Some(consumer.program.items.clone().into());
    root_import.resolved_item_source_paths =
        std::iter::repeat_n(consumer_path.clone(), consumer_item_count).collect();
    root_import.resolved_source_paths = vec![consumer_path.clone()];

    let root_id = ModulePath::root();
    let color_id = ModulePath::new(["hew", "aliassrc"]);
    let consumer_id = ModulePath::new(["hew", "deepalias"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: color_id.clone(),
            items: std::mem::take(&mut color.program.items),
            imports: vec![],
            source_paths: vec![color_path.clone()],
            doc: None,
        })
        .expect("color module");
    graph
        .add_module(Module {
            id: consumer_id.clone(),
            items: consumer.program.items.clone(),
            imports: vec![],
            source_paths: vec![consumer_path.clone()],
            doc: None,
        })
        .expect("consumer module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: vec![],
            imports: vec![],
            source_paths: vec!["main.hew".into()],
            doc: None,
        })
        .expect("root module");
    graph.item_sources.insert(
        "hew.aliassrc".to_string(),
        std::iter::repeat_n(color_path, color_item_count).collect(),
    );
    graph.item_sources.insert(
        "hew.deepalias".to_string(),
        std::iter::repeat_n(consumer_path, consumer_item_count).collect(),
    );
    graph.topo_order = vec![color_id, consumer_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(graph),
        module_doc: None,
    });
    assert!(
        output.errors.is_empty(),
        "resolved module copies must keep their source-file imports: {:#?}",
        output.errors
    );
    assert_eq!(
        output
            .sigs()
            .test_entry("hew.deepalias.make")
            .map(|sig| &sig.return_type),
        Some(&Ty::named_for_test("hew.aliassrc.Color", vec![]))
    );
}

#[test]
fn failed_member_lookup_explains_lexical_module_shadowing() {
    let mut root =
        hew_parser::parse("import helper as util; fn probe(util: i64) { util.missing(); }");
    assert!(root.errors.is_empty(), "fixture parse: {:?}", root.errors);
    let import = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("fixture import");
    import.resolved_items = Some(vec![].into());

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&root.program);
    let error = output
        .errors
        .iter()
        .find(|error| error.kind == TypeErrorKind::UndefinedMethod)
        .expect("lexical receiver should fail as an ordinary value method lookup");
    assert!(error
        .notes
        .iter()
        .any(|(_, note, _)| note.contains("shadows the imported module")));
}

#[test]
fn should_import_name_bare_import_returns_false() {
    assert!(!Checker::should_import_name("helper", &None));
}

fn check_resolved_testffi_import(root_source: &str) -> (Checker, TypeCheckOutput) {
    let module = hew_parser::parse(include_str!(
        "../../../../tests/pkg-import/pkgs/testffi/testffi.hew"
    ));
    assert!(module.errors.is_empty(), "parse: {:?}", module.errors);
    let mut root = hew_parser::parse(root_source);
    assert!(root.errors.is_empty(), "parse: {:?}", root.errors);
    let import = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("fixture import");
    import.resolved_items = Some(module.program.items.into());

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&root.program);
    (checker, output)
}

/// Resolve the two same-leaf package fixtures exactly as the package loader
/// does: imports retain their lexical bindings while declarations retain their
/// full source owners (`hew.closableerr` and `hew.closableerr2`).
fn check_resolved_closableerr_import(
    root_source: &str,
    include_second_owner: bool,
) -> (Checker, TypeCheckOutput) {
    let primary = hew_parser::parse(include_str!(
        "../../../../tests/pkg-import/pkgs/closableerr/closableerr.hew"
    ));
    assert!(primary.errors.is_empty(), "parse: {:?}", primary.errors);
    let secondary = hew_parser::parse(include_str!(
        "../../../../tests/pkg-import/pkgs/closableerr2/closableerr2.hew"
    ));
    assert!(secondary.errors.is_empty(), "parse: {:?}", secondary.errors);
    let mut root = hew_parser::parse(root_source);
    assert!(root.errors.is_empty(), "parse: {:?}", root.errors);

    for (item, _) in &mut root.program.items {
        let Item::Import(import) = item else {
            continue;
        };
        match import.path.to_string().as_str() {
            "hew.closableerr" => {
                import.resolved_items = Some(primary.program.items.clone().into());
            }
            "hew.closableerr2" if include_second_owner => {
                import.resolved_items = Some(secondary.program.items.clone().into());
            }
            _ => {}
        }
    }

    // A resolved import surface alone records the declarations, but a trait
    // method signature is collected from its declaring module. Mirror the
    // package loader's graph so the conformance check reads
    // `hew.closableerr.Closable::close`, never an importer-local placeholder.
    let root_id = ModulePath::root();
    let primary_id = ModulePath::new(["hew", "closableerr"]);
    let secondary_id = ModulePath::new(["hew", "closableerr2"]);
    let mut module_graph = ModuleGraph::new(root_id.clone());
    module_graph
        .add_module(Module {
            id: primary_id.clone(),
            items: primary.program.items,
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("add primary fixture module");
    if include_second_owner {
        module_graph
            .add_module(Module {
                id: secondary_id.clone(),
                items: secondary.program.items,
                imports: vec![],
                source_paths: vec![],
                doc: None,
            })
            .expect("add second fixture module");
    }
    module_graph
        .add_module(Module {
            id: root_id.clone(),
            items: root.program.items.clone(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("add root fixture module");
    module_graph.topo_order = std::iter::once(primary_id)
        .chain(include_second_owner.then_some(secondary_id))
        .chain(std::iter::once(root_id))
        .collect();

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(module_graph),
        module_doc: None,
    });
    (checker, output)
}

#[test]
fn qualified_nested_trait_signature_uses_source_owner_and_credits_module_binding() {
    let (checker, output) = check_resolved_closableerr_import(
        include_str!("../../../../tests/pkg-import/qualified_trait_sig.hew"),
        false,
    );

    assert!(
        output.errors.is_empty(),
        "qualified nested trait signature must typecheck: {:#?}",
        output.errors
    );
    assert!(
        !output.warnings.iter().any(|warning| {
            warning.kind == TypeErrorKind::UnusedImport && warning.message.contains("closableerr")
        }),
        "the lexical whole-module binding must be marked used: {:#?}",
        output.warnings
    );
    assert_eq!(
        output
            .sigs()
            .test_entry("ClosableHandle::close")
            .map(|sig| &sig.return_type),
        Some(&Ty::result(
            Ty::Unit,
            Ty::named_for_test("hew.closableerr.CloseError", vec![]),
        )),
        "the nested impl return must retain the exact source owner"
    );
    assert!(
        test_type_def(&checker, "hew.closableerr.CloseError").is_some(),
        "source declaration must be registered under its canonical owner"
    );
}

#[test]
fn selective_trait_import_keeps_module_qualifier_for_exact_sibling_identity() {
    let (_, output) = check_resolved_closableerr_import(
        include_str!("../../../../tests/pkg-import/aliased_trait_sig.hew"),
        false,
    );

    assert!(
        output.errors.is_empty(),
        "a selective trait alias must retain its source module for sibling types: {:#?}",
        output.errors
    );
    assert_eq!(
        output
            .module_import_bindings
            .get(&(None, 0, "closableerr".to_string()))
            .map(String::as_str),
        Some("hew.closableerr"),
        "the lexical `closableerr` qualifier must retain the exact owner even \
         when only `Closable as C` was selectively imported"
    );
    assert_eq!(
        output
            .sigs()
            .test_entry("ClosableHandle::close")
            .map(|sig| &sig.return_type),
        Some(&Ty::result(
            Ty::Unit,
            Ty::named_for_test("hew.closableerr.CloseError", vec![]),
        )),
        "the qualified sibling must resolve through its source owner"
    );
    assert!(
        !output.warnings.iter().any(|warning| {
            warning.kind == TypeErrorKind::UnusedImport && warning.message.contains("closableerr")
        }),
        "using the selective trait alias and its sibling qualifier must credit the import: {:#?}",
        output.warnings
    );
}

#[test]
fn aliased_trait_rejects_same_leaf_nested_type_from_different_source_owner() {
    let (_, output) = check_resolved_closableerr_import(
        include_str!("../../../../tests/pkg-import/aliased_trait_cross_module_sig_reject.hew"),
        true,
    );

    assert!(
        output.errors.iter().any(|error| {
            matches!(
                &error.kind,
                TypeErrorKind::TraitImplSignatureMismatch {
                    detail: "return type",
                    ..
                }
            )
        }),
        "a trait alias must not collapse `hew.closableerr.CloseError` with \
         `hew.closableerr2.CloseError`: {:#?}",
        output.errors,
    );
}

#[test]
fn imported_actor_i32_uses_exact_module_binding_and_owner() {
    let (checker, output) = check_resolved_testffi_import(include_str!(
        "../../../../tests/pkg-import/imported_actor_ask_i32.hew"
    ));

    assert!(
        output.errors.is_empty(),
        "imported i32 actor ask must typecheck: {:#?}",
        output.errors
    );
    assert!(test_type_def(&checker, "hew.testffi.Db").is_some());
    assert!(checker
        .module_type_exports
        .get("hew.testffi")
        .is_some_and(|exports| exports.contains("Db")));
    assert!(!checker.module_type_exports.contains_key("testffi"));
    assert_eq!(
        output
            .module_import_bindings
            .iter()
            .find(|((_, _, binding), _)| binding == "testffi")
            .map(|(_, owner)| owner.as_str()),
        Some("hew.testffi"),
    );
    assert_eq!(
        output
            .sigs()
            .test_entry("hew.testffi.Db::count32")
            .map(|sig| &sig.return_type),
        Some(&Ty::I32)
    );
}

#[test]
fn resolved_service_alias_cannot_be_spawned_or_supervised() {
    for (source, expected) in [
        (
            "fn main() { let w = spawn Remote; }",
            "cannot spawn interface",
        ),
        (
            "supervisor App { child w: Remote restart: temporary; }",
            "a supervisor needs a concrete actor",
        ),
    ] {
        let import = selected_actor_import(
            &["services", "workers"],
            Some("Remote"),
            "pub interface Worker { receive fn identify() -> i64; }",
        );
        let mut items = vec![(Item::Import(import), 0..1)];
        items.extend(parsed_import_items(source));
        let output = check_items(items);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.message.contains(expected)),
            "{:?}",
            output.errors
        );
    }
}

#[test]
fn supervisor_actor_named_and_aliased_imports_publish_exact_identity() {
    for (alias, binding) in [(None, "Worker"), (Some("Renamed"), "Renamed")] {
        let import = selected_actor_import(
            &["services", "workers"],
            alias,
            "pub actor Worker { receive fn identify() -> i64 { 17 } }",
        );
        let supervisor = hew_parser::parse(&format!(
            "supervisor App {{ child worker: {binding} restart: temporary; }}"
        ));
        assert!(supervisor.errors.is_empty(), "{:#?}", supervisor.errors);
        let mut items = vec![(Item::Import(import), 0..1)];
        items.extend(supervisor.program.items);
        let output = check_items(items);

        assert!(
            output.errors.is_empty(),
            "`{binding}` supervisor child must typecheck: {:#?}",
            output.errors
        );
        assert_eq!(
            output
                .import_type_name_aliases
                .iter()
                .find(|((_, _, published), _)| published == binding)
                .map(|(_, identity)| identity.as_str()),
            Some("services.workers.Worker"),
            "the actor import binding must publish its declaration-owned identity"
        );
    }
}

#[test]
fn supervisor_actor_whole_module_import_uses_exact_identity() {
    let import = make_user_import(
        &["support", "worker"],
        None,
        parsed_import_items("pub actor Worker { receive fn identify() -> i64 { 17 } }"),
    );
    let supervisor = hew_parser::parse(
        "supervisor App {\n    child worker: worker.Worker restart: temporary;\n}\n",
    );
    assert!(supervisor.errors.is_empty(), "{:#?}", supervisor.errors);
    let mut items = vec![(Item::Import(import), 0..1)];
    items.extend(supervisor.program.items);
    let output = check_items(items);

    assert!(
        output.errors.is_empty(),
        "a whole-module binding must authorize its exact actor: {:#?}",
        output.errors
    );
}

#[test]
fn selected_actor_alias_does_not_authorize_unbound_canonical_path() {
    let import = selected_actor_import(
        &["support", "worker"],
        Some("Renamed"),
        "pub actor Worker { receive fn identify() -> i64 { 17 } }",
    );
    let supervisor = hew_parser::parse(
        "supervisor App {\n    child worker: support.worker.Worker restart: temporary;\n}\n",
    );
    assert!(supervisor.errors.is_empty(), "{:#?}", supervisor.errors);
    let mut items = vec![(Item::Import(import), 0..1)];
    items.extend(supervisor.program.items);
    let output = check_items(items);

    assert_eq!(
        output.errors.len(),
        1,
        "the unsupported spelling must stop at one checker diagnostic: {:#?}",
        output.errors
    );
    let error = &output.errors[0];
    assert!(matches!(
        error.kind,
        TypeErrorKind::SupervisorError {
            subkind: SupervisorErrorKind::UnknownChildActor
        }
    ));
    assert!(error
        .message
        .starts_with("E_SUPERVISOR_UNKNOWN_CHILD_ACTOR:"));
    assert!(
        !output.errors.iter().any(|error| matches!(
            error.kind,
            TypeErrorKind::SupervisorError {
                subkind: SupervisorErrorKind::ChildNotSupervisable
            }
        )),
        "an unbound module root is unknown, not an alternate declaration: {:#?}",
        output.errors
    );
}

#[test]
fn local_actor_shadows_same_leaf_import_for_supervisor_child() {
    let import = selected_actor_import(
        &["foreign", "workers"],
        None,
        "pub actor Worker {\n    let label: string;\n}\n",
    );
    let root = hew_parser::parse(
        "actor Worker {\n    receive fn identify() -> i64 {\n        9\n    }\n}\n\nsupervisor App {\n    child worker: Worker;\n}\n",
    );
    assert!(root.errors.is_empty(), "{:#?}", root.errors);
    let mut items = vec![(Item::Import(import), 0..1)];
    items.extend(root.program.items);
    let output = check_items(items);

    assert!(
        output.errors.is_empty(),
        "the local actor must win over the imported same-leaf binding: {:#?}",
        output.errors
    );
}

#[test]
fn local_non_actor_shadow_is_not_replaced_by_imported_actor() {
    let import = selected_actor_import(
        &["foreign", "workers"],
        None,
        "pub actor Worker { receive fn identify() -> i64 { 17 } }",
    );
    let root = hew_parser::parse(
        "type Worker {\n    value: i64;\n}\n\nsupervisor App {\n    child worker: Worker;\n}\n",
    );
    assert!(root.errors.is_empty(), "{:#?}", root.errors);
    let mut items = vec![(Item::Import(import), 0..1)];
    items.extend(root.program.items);
    let output = check_items(items);

    assert!(output.errors.iter().any(|error| matches!(
        error.kind,
        TypeErrorKind::SupervisorError {
            subkind: SupervisorErrorKind::ChildNotSupervisable
        }
    )));
    assert!(!output.errors.iter().any(|error| matches!(
        error.kind,
        TypeErrorKind::SupervisorError {
            subkind: SupervisorErrorKind::UnknownChildActor
        }
    )));
}

#[test]
fn colliding_actor_import_bindings_stop_before_supervisor_lowering() {
    let left = selected_actor_import(
        &["left", "workers"],
        None,
        "pub actor Worker { receive fn identify() -> i64 { 1 } }",
    );
    let right = selected_actor_import(
        &["right", "workers"],
        None,
        "pub actor Worker { receive fn identify() -> i64 { 2 } }",
    );
    let supervisor = hew_parser::parse("supervisor App {\n    child worker: Worker;\n}\n");
    assert!(supervisor.errors.is_empty(), "{:#?}", supervisor.errors);
    let mut items = vec![(Item::Import(left), 0..1), (Item::Import(right), 2..3)];
    items.extend(supervisor.program.items);
    let output = check_items(items);

    assert!(output
        .errors
        .iter()
        .any(|error| error.kind == TypeErrorKind::ImportBindingCollision));
    assert!(!output.errors.iter().any(|error| {
        matches!(
            error.kind,
            TypeErrorKind::SupervisorError {
                subkind: SupervisorErrorKind::UnknownChildActor
            }
        )
    }));
}

#[test]
fn unknown_supervisor_child_actor_is_rejected_before_mir() {
    let output = check_source("supervisor App {\n    child missing: Missing;\n}\n");
    assert!(output.errors.iter().any(|error| matches!(
        error.kind,
        TypeErrorKind::SupervisorError {
            subkind: SupervisorErrorKind::UnknownChildActor
        }
    )));
}

#[test]
fn imported_actor_record_impl_and_extern_share_exact_owner() {
    let (checker, output) = check_resolved_testffi_import(include_str!(
        "../../../../tests/pkg-import/imported_actor_ask_record.hew"
    ));

    let result_ty = Ty::named_in(&output.defs, "hew.testffi.TestResult", vec![]);
    assert!(
        checker.registry.has_type_markers(result_ty.head().unwrap()),
        "canonical record marker metadata must be published"
    );
    assert!(
        checker
            .registry
            .implements_marker(&result_ty, crate::traits::MarkerTrait::Send),
        "canonical i64-only TestResult must derive Send"
    );
    assert!(
        output.errors.is_empty(),
        "imported record actor ask must typecheck: {:#?}",
        output.errors
    );
    assert_eq!(
        output
            .sigs()
            .test_entry("hew.testffi.Db::query")
            .map(|sig| &sig.return_type),
        Some(&result_ty)
    );
    assert_eq!(
        output
            .sigs()
            .test_entry("hew.testffi.hew_testffi_query")
            .map(|sig| &sig.return_type),
        Some(&result_ty)
    );
    let method = output
        .dispatched_method_sig(&result_ty, Symbol::intern("echo_len"))
        .expect("imported record keeps its impl method");
    let echo_id = method
        .impl_method
        .expect("source impl provenance")
        .declaration;
    assert!(output
        .defs
        .path(echo_id)
        .starts_with("hew.testffi.TestResult::<impl "));
}

#[test]
fn module_private_extern_call_publishes_exact_executable_target() {
    let output = check_source_in_module(
        include_str!("../../../../tests/pkg-import/pkgs/testffi/testffi.hew"),
        vec!["hew".to_string(), "testffi".to_string()],
    );
    assert!(
        output.errors.is_empty(),
        "type errors: {:#?}",
        output.errors
    );
    assert!(
        output.direct_call_targets.values().any(|target| {
            matches!(
                target,
                crate::check::dispatch::CallTarget::Extern {
                    declaration,
                    endpoint,
                    ..
                } if output.defs.path(*declaration) == "hew.testffi.hew_testffi_query"
                    && endpoint == "hew_testffi_query"
            )
        }),
        "direct targets: {:?}",
        output.direct_call_targets
    );
}

#[test]
fn same_leaf_impl_methods_publish_distinct_full_declaration_ids() {
    let left = hew_parser::parse(
        r"pub type CollisionResult {
    left: i64;
}

impl CollisionResult {
    fn echo(self) -> i64 {
        self.left
    }
}
",
    );
    let right = hew_parser::parse(
        r"pub type CollisionResult {
    right: string;
}

impl CollisionResult {
    fn echo(self) -> string {
        self.right
    }
}
",
    );
    assert!(left.errors.is_empty());
    assert!(right.errors.is_empty());
    let mut root = hew_parser::parse(
        r"
        import left.render as left_render;
        import right.render as right_render;
        fn main() {}
        ",
    );
    assert!(root.errors.is_empty());
    for (item, _) in &mut root.program.items {
        let Item::Import(import) = item else {
            continue;
        };
        import.resolved_items = Some(
            if import
                .path
                .segments
                .first()
                .is_some_and(|part| part.0.name.as_str() == "left")
            {
                left.program.items.clone()
            } else {
                right.program.items.clone()
            }
            .into(),
        );
    }

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&root.program);
    assert!(
        output.errors.is_empty(),
        "type errors: {:#?}",
        output.errors
    );
    let left_id = output
        .impl_method_declaration_ids
        .get("left.render.CollisionResult::echo")
        .expect("left emitted impl symbol");
    let right_id = output
        .impl_method_declaration_ids
        .get("right.render.CollisionResult::echo")
        .expect("right emitted impl symbol");
    assert_ne!(left_id, right_id);
    assert!(output
        .defs
        .path(*left_id)
        .starts_with("left.render.CollisionResult::<impl "));
    assert!(output
        .defs
        .path(*right_id)
        .starts_with("right.render.CollisionResult::<impl "));
}

/// A user module laid out like the shipped channel keeps its own declarations:
/// its `Sender` and `Receiver` are source nominals under the importer's owner,
/// never the builtin channel types the shipped module publishes.
#[test]
fn user_channel_lookalike_keeps_its_own_sender_and_receiver_identity() {
    let user_module = hew_parser::parse(
        r"pub type Sender {
    marker: i64;
}

pub type Receiver {
    marker: i64;
}
",
    );
    assert!(
        user_module.errors.is_empty(),
        "parse: {:#?}",
        user_module.errors
    );

    let mut root = hew_parser::parse(
        r"
        import std.channel as ch;
        fn probe(tx: ch.Sender, rx: ch.Receiver) {}
        ",
    );
    assert!(root.errors.is_empty(), "parse: {:#?}", root.errors);
    let user_source = std::path::PathBuf::from("/user/project/std/channel/channel.hew");
    let import = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("fixture import");
    import.resolved_items = Some(user_module.program.items.into());
    import.resolved_source_paths = vec![user_source.clone()];
    import.resolved_item_source_paths = vec![user_source; 2];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&root.program);
    assert!(
        output.errors.is_empty(),
        "type errors: {:#?}",
        output.errors
    );
    let params = &output.sigs()["probe"].params;
    assert!(matches!(
        &params[0].ty,
        Ty::Named { head: head @ crate::TypeHead::Nominal(_), args }
            if head.spelling() == "std.channel.Sender" && args.is_empty()
    ));
    assert!(matches!(
        &params[1].ty,
        Ty::Named { head: head @ crate::TypeHead::Nominal(_), args }
            if head.spelling() == "std.channel.Receiver" && args.is_empty()
    ));
}

#[test]
fn should_import_name_named_match() {
    let spec = Some(ImportSpec::Names(vec![
        ImportName {
            name: Ident::new("helper"),
            alias: None,
        },
        ImportName {
            name: Ident::new("parse"),
            alias: None,
        },
    ]));
    assert!(Checker::should_import_name("helper", &spec));
    assert!(Checker::should_import_name("parse", &spec));
    assert!(!Checker::should_import_name("other", &spec));
}

// -- Bare import: qualified only --

#[test]
fn bare_import_registers_qualified_name() {
    let helper = make_pub_fn(
        "helper",
        vec![],
        Some(TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
            type_args: None,
        }),
    );
    let import = make_user_import(
        &["myapp", "utils"],
        None, // bare import
        vec![(Item::Function(helper), 0..0)],
    );
    let output = check_items(vec![(Item::Import(import), 0..0)]);

    let declaration = output
        .defs
        .lookup_path("myapp.utils.helper")
        .expect("bare import registers the source declaration");
    assert!(output.fn_sigs.contains_key(&declaration));
    assert!(
        !output.sigs().contains("helper"),
        "bare import should NOT register unqualified name 'helper'"
    );
}

// -- C2 qualified-by-default import surface (types + machines) --
//
// These mirror the function-arm gate (`bare_import_registers_qualified_name`)
// for the type/machine arms. A plain `import m;` publishes only the qualified
// binding; bare publication is opt-in via `::{ Name }` or glob. The source
// module's own bare `type_defs` entry is always kept (the qualified alias copy
// reads it) — what the gate controls is the *importer-scope* binding recorded
// in `unqualified_to_module` / `known_types`.

/// Helper: build a single-field public struct `TypeDecl`.
fn make_pub_struct(name: &str, field: &str) -> TypeDecl {
    TypeDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        visibility: Visibility::Pub,
        kind: TypeDeclKind::Struct,
        name: Ident::new(name),
        type_params: None,
        where_clause: None,
        body: vec![TypeBodyItem::Field {
            private_span: None,
            name: Ident::new(field),
            ty: (
                TypeExpr::Named {
                    path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i64"), 0..0),
                    type_args: None,
                },
                0..0,
            ),
            attributes: Vec::new(),
            doc_comment: None,
            span: 0..0,
        }],
        doc_comment: None,
        wire: None,
        is_indirect: false,
        resource_marker: hew_parser::ast::ResourceMarker::None,
        serial_case: None,
        is_opaque: false,
        repr_c: false,
        lang_item: None,
    }
}

/// P1 — a bare `import m;` of a `pub type` publishes only its full source
/// owner; the importer-scope bare binding is NOT recorded.
#[test]
fn bare_import_type_registers_qualified_only() {
    let reply = make_pub_struct("Reply", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        None, // bare import
        vec![(Item::TypeDecl(reply), 0..0)],
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..0)],
        module_doc: None,
    });

    // Full-owner authority is always published; the lexical module spelling
    // remains a resolver binding, not a second TypeDef identity.
    assert!(
        output.type_def_at_path("myapp.mod_a.Reply").is_some(),
        "bare import should register the canonical type `myapp.mod_a.Reply`"
    );
    assert!(output.type_def_at_path("mod_a.Reply").is_none());
    assert!(output.type_def_at_path("Reply").is_none());
    // The importer-scope binding is not published.
    assert!(
        !checker
            .unqualified_to_module
            .contains_key(&(None, 0, "Reply".to_string())),
        "bare import must NOT publish the importer-scope bare binding for `Reply`"
    );
    assert!(
        !checker.known_types.contains("Reply"),
        "bare import must NOT publish bare `Reply` into the importer's known types"
    );
}

/// P3 — an explicit `import m.{ Reply };` restores the bare binding.
#[test]
fn named_import_type_publishes_bare_binding() {
    let reply = make_pub_struct("Reply", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Reply"),
            alias: None,
        }])),
        vec![(Item::TypeDecl(reply), 0..0)],
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..0)],
        module_doc: None,
    });

    assert!(
        output.type_def_at_path("myapp.mod_a.Reply").is_some(),
        "named import should still register the exact source-qualified type"
    );
    assert!(
        checker
            .unqualified_to_module
            .contains_key(&(None, 0, "Reply".to_string())),
        "named import must publish the importer-scope bare binding for `Reply`"
    );
    assert!(
        checker.known_types.contains("Reply"),
        "named import must publish bare `Reply` into the importer's known types"
    );
}

/// P3-alias — a named import alias publishes under the aliased name only.
#[test]
fn named_import_type_alias_publishes_alias_binding() {
    let reply = make_pub_struct("Reply", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Reply"),
            alias: Some(Ident::new("R")),
        }])),
        vec![(Item::TypeDecl(reply), 0..0)],
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..0)],
        module_doc: None,
    });

    assert!(
        checker
            .unqualified_to_module
            .contains_key(&(None, 0, "R".to_string())),
        "aliased named import must publish the alias binding `R`"
    );
    assert!(
        !checker
            .unqualified_to_module
            .contains_key(&(None, 0, "Reply".to_string())),
        "aliased named import must NOT publish the source name `Reply`"
    );
}

/// P3-alias-identity — an aliased opt-in (`import m.{ Reply as R }`) makes the
/// bare binding `R` resolve to the SOURCE identity `myapp.mod_a.Reply`, not a
/// phantom `myapp.mod_a.R`. This is the resolver half of the aliased-import fix: the published-bare
/// map carries the owner-qualified source name, so `published_bare_type_qualified`
/// returns the type `m` actually exports under `Reply`.
#[test]
fn alias_import_resolves_bare_binding_to_source_identity() {
    let reply = make_pub_struct("Reply", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Reply"),
            alias: Some(Ident::new("R")),
        }])),
        vec![(Item::TypeDecl(reply), 0..0)],
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..0)],
        module_doc: None,
    });

    assert!(output.errors.is_empty(), "{:?}", output.errors);

    assert_eq!(
        checker.published_bare_type_qualified("R"),
        Some("myapp.mod_a.Reply".to_string()),
        "aliased binding `R` must resolve to the full source identity `myapp.mod_a.Reply`, not `myapp.mod_a.R`"
    );
    // The reconstructed `myapp.mod_a.R` must never exist as a registered def — the bug
    // was binding it (or failing closed) instead of the real source type.
    assert!(
        test_type_def(&checker, "myapp.mod_a.R").is_none(),
        "no `myapp.mod_a.R` def should exist; the alias binds the source `Reply`"
    );
}

/// P3-alias-no-conflation — `import m.{ Reply as Other }` where `m` ALSO exports
/// a DISTINCT `Other` must bind the alias to the SOURCE `m.Reply`, never the
/// same-named export `m.Other`. Source-name matching opts in only `Reply`; the
/// real `Other` is not opted in by the alias, and the published-bare map records
/// the source identity so the binding cannot conflate the two nominal types.
#[test]
fn alias_import_does_not_conflate_with_same_named_export() {
    let reply = make_pub_struct("Reply", "code");
    let other = make_pub_struct("Other", "tag");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Reply"),
            alias: Some(Ident::new("Other")),
        }])),
        vec![(Item::TypeDecl(reply), 0..0), (Item::TypeDecl(other), 0..0)],
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..0)],
        module_doc: None,
    });

    // Both distinct source types keep their own qualified identity.
    assert!(
        output.type_def_at_path("myapp.mod_a.Reply").is_some(),
        "source `Reply` must register its qualified identity"
    );
    assert!(
        output.type_def_at_path("myapp.mod_a.Other").is_some(),
        "the distinct source `Other` must register its own qualified identity"
    );
    // The bare binding `Other` denotes the ALIASED source
    // `myapp.mod_a.Reply`, NOT the same-named export `myapp.mod_a.Other`.
    assert_eq!(
        checker.published_bare_type_qualified("Other"),
        Some("myapp.mod_a.Reply".to_string()),
        "aliased binding `Other` must resolve to `myapp.mod_a.Reply`, not the same-named export `myapp.mod_a.Other`"
    );
    // The real `Other` export is not opted in by the alias, so it is not itself
    // published under its own bare name.
    assert!(
        !checker
            .unqualified_to_module
            .contains_key(&(None, 0, "Reply".to_string())),
        "the source name `Reply` is not published bare (only the alias binding `Other` is)"
    );
}

/// P7 — a glob import publishes every exported type bare (intentional opt-in).
#[test]
fn glob_import_type_publishes_bare_binding() {
    let reply = make_pub_struct("Reply", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(selected_import(&["Reply"])),
        vec![(Item::TypeDecl(reply), 0..0)],
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..0)],
        module_doc: None,
    });

    assert!(
        output.type_def_at_path("myapp.mod_a.Reply").is_some(),
        "glob import should still register the qualified type"
    );
    assert!(
        checker
            .unqualified_to_module
            .contains_key(&(None, 0, "Reply".to_string())),
        "glob import must publish the importer-scope bare binding for `Reply`"
    );
}

// -- Finding 2: stdlib Hew-source imports obey the same bare-publication gate --
//
// A C-backed stdlib module that also ships Hew source registers through
// `register_stdlib_hew_items`. A plain `import std::…` must NOT expose its
// types bare (so `Server` is reached only as `websocket.Server`), exactly like
// a user-package import; a named opt-in publishes the bare binding; and the
// compiled-in `Prelude` bootstrap surfaces (always-in-scope) keep publishing
// bare unconditionally. The qualified alias + module export are always
// recorded so the qualified spelling and the use-time "exported by module X"
// diagnostic work regardless of the gate.

/// A plain stdlib import (`Import(&None)`) registers the qualified authority
/// but does NOT publish the bare binding — closing the asymmetry where stdlib
/// types slipped past the qualified-by-default gate.
#[test]
fn stdlib_plain_import_does_not_publish_bare_type() {
    let server = make_pub_struct("Server", "fd");
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.modules.insert("websocket".to_string());
    checker.register_stdlib_hew_items(
        "websocket",
        "std.net.websocket",
        &[(Item::TypeDecl(server), 0..0)],
        StdlibBarePublication::Import(&None),
    );

    assert!(
        test_type_def(&checker, "std.net.websocket.Server").is_some(),
        "plain stdlib import must register the canonical type `std.net.websocket.Server`"
    );
    assert!(test_type_def(&checker, "websocket.Server").is_none());
    assert!(test_type_def(&checker, "Server").is_none());
    assert!(
        checker
            .module_type_exports
            .get("websocket")
            .is_some_and(|s| s.contains("Server")),
        "plain stdlib import must record the module export so the use-time gate names it"
    );
    assert!(
        !checker
            .unqualified_to_module
            .contains_key(&(None, 0, "Server".to_string())),
        "plain stdlib import must NOT publish bare `Server` (qualified-by-default)"
    );
}

/// A named stdlib opt-in (`Import(&Some(Names))`) publishes the bare binding.
#[test]
fn stdlib_named_import_publishes_bare_type() {
    let server = make_pub_struct("Server", "fd");
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.modules.insert("websocket".to_string());
    checker.register_stdlib_hew_items(
        "websocket",
        "std.net.websocket",
        &[(Item::TypeDecl(server), 0..0)],
        StdlibBarePublication::Import(&Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Server"),
            alias: None,
        }]))),
    );

    assert!(
        checker
            .unqualified_to_module
            .contains_key(&(None, 0, "Server".to_string())),
        "named stdlib opt-in must publish bare `Server`"
    );
}

#[test]
fn stdlib_const_uses_full_registry_owner() {
    let parsed = hew_parser::parse("pub const MAX_READS: i64 = 4096;");
    assert!(parsed.errors.is_empty(), "parse: {:?}", parsed.errors);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.modules.insert("codec".to_string());
    checker.module_import_bindings.insert(
        (None, 0, "codec".to_string()),
        "std.net.http.codec".to_string(),
    );

    checker.register_stdlib_hew_items(
        "codec",
        "std.net.http.codec",
        &parsed.program.items,
        StdlibBarePublication::Import(&None),
    );

    assert!(
        checker
            .defs
            .lookup_path("std.net.http.codec.MAX_READS")
            .is_some_and(|id| checker.source_constants.contains_key(&id)),
        "the constant key must match the exact owner behind the lexical module binding"
    );
    assert!(checker.defs.lookup_path("codec.MAX_READS").is_none());
}

#[test]
fn stdlib_type_binding_is_republished_for_each_importer_after_declaration_dedup() {
    let connection = make_pub_struct("Connection", "fd");
    let resolved_items = vec![(Item::TypeDecl(connection), 0..0)];
    let plain_decl = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&["std", "net"]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: None,
        resolved_items: Some(resolved_items.clone().into()),
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: Vec::new(),
    };
    let named_spec = Some(ImportSpec::Names(vec![ImportName {
        name: Ident::new("Connection"),
        alias: None,
    }]));
    let named_decl = ImportDecl {
        spec: named_spec.clone(),
        ..plain_decl.clone()
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.current_module = Some("transitive".to_string());
    checker.register_resolved_stdlib_hew_source(
        &plain_decl,
        "std::net",
        "net",
        "std.net",
        &resolved_items,
        StdlibBarePublication::Import(&None),
    );

    checker.current_module = None;
    checker.register_resolved_stdlib_hew_source(
        &named_decl,
        "std::net",
        "net",
        "std.net",
        &resolved_items,
        StdlibBarePublication::Import(&named_spec),
    );

    assert!(
        checker
            .unqualified_to_module
            .contains_key(&(None, 0, "Connection".to_string())),
        "the root's named import must publish Connection even when a transitive importer registered std::net first"
    );
    assert_eq!(
        checker
            .import_type_name_aliases
            .get(&(None, 0, "Connection".to_string()))
            .map(String::as_str),
        Some("std.net.Connection"),
        "HIR must receive the root import's exact source identity"
    );
}

#[test]
fn canonical_stdlib_source_signature_replaces_registry_surface_signature() {
    let parsed = hew_parser::parse(
        "pub enum NetError {\n    Failed(i64);\n}\n\npub fn net_error() -> NetError {\n    NetError.Failed(1)\n}\n",
    );
    assert!(parsed.errors.is_empty(), "parse: {:?}", parsed.errors);

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    // This is the shape a legacy registry wrapper publishes before the parsed
    // `std::net` source is registered: the surface module name is not a
    // declaration identity. Source publication must replace it regardless of
    // registration order.
    checker.test_fn_sig(
        "std.net.net_error",
        FnSig {
            return_type: Ty::named_for_test("net.NetError", vec![]),
            ..FnSig::default()
        },
    );

    checker.register_stdlib_hew_items(
        "net",
        "std.net",
        &parsed.program.items,
        StdlibBarePublication::Import(&None),
    );

    let signature = checker
        .sigs()
        .test_entry("std.net.net_error")
        .expect("source declaration must publish its canonical signature");
    assert!(matches!(
        signature.return_type,
        Ty::Named { head, .. } if head.spelling() == "std.net.NetError"
    ));
}

/// A compiled-in `Prelude` bootstrap surface publishes its bare binding
/// unconditionally — these are always-in-scope and have no user import.
#[test]
fn stdlib_prelude_publishes_bare_type() {
    let crash_info = make_pub_struct("CrashInfo", "code");
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.modules.insert("failure".to_string());
    checker.register_stdlib_hew_items(
        "failure",
        "std.failure",
        &[(Item::TypeDecl(crash_info), 0..0)],
        StdlibBarePublication::Prelude,
    );

    assert!(
        checker
            .unqualified_to_module
            .contains_key(&(None, 0, "CrashInfo".to_string())),
        "prelude bootstrap surface must publish bare `CrashInfo` unconditionally"
    );
}

#[test]
fn stdlib_nested_private_local_bare_type_uses_full_module_identity() {
    let mut private_wrap = make_pub_struct("Wrap", "value");
    private_wrap.visibility = Visibility::Private;
    let holder = TypeDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        visibility: Visibility::Pub,
        kind: TypeDeclKind::Struct,
        name: Ident::new("Holder"),
        type_params: None,
        where_clause: None,
        body: vec![TypeBodyItem::Field {
            private_span: None,
            name: Ident::new("wrap"),
            ty: (
                TypeExpr::Named {
                    path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("Wrap"), 0..0),
                    type_args: None,
                },
                0..0,
            ),
            attributes: Vec::new(),
            doc_comment: None,
            span: 0..0,
        }],
        doc_comment: None,
        wire: None,
        is_indirect: false,
        resource_marker: hew_parser::ast::ResourceMarker::None,
        serial_case: None,
        is_opaque: false,
        repr_c: false,
        lang_item: None,
    };
    let items = vec![
        (Item::TypeDecl(private_wrap.clone()), 0..0),
        (Item::TypeDecl(holder), 0..0),
    ];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.current_module = Some("std.net.tls".to_string());
    checker.register_stdlib_hew_items(
        "tls",
        "std.net.tls",
        &items,
        StdlibBarePublication::Import(&None),
    );

    assert!(
        checker.errors.is_empty(),
        "a private type referenced bare within its nested declaring module must be accessible: {:?}",
        checker.errors
    );
    let holder = test_type_def(&checker, "std.net.tls.Holder")
        .expect("canonical Holder definition must be registered");
    match holder.fields.get("wrap") {
        Some(Ty::Named { head, .. }) => assert_eq!(
            head.spelling(),
            "std.net.tls.Wrap",
            "the private local member must retain its exact source-qualified type identity"
        ),
        other => panic!("Holder.wrap must be a named type, got {other:?}"),
    }
}

/// P2 — the canonical definition published for a bare import carries the
/// source definition's fields after temporary registration keys are retired.
#[test]
fn bare_import_type_qualified_alias_has_fields() {
    let reply = make_pub_struct("Reply", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        None,
        vec![(Item::TypeDecl(reply), 0..0)],
    );
    let output = check_items(vec![(Item::Import(import), 0..0)]);

    let qualified = output
        .type_def_at_path("myapp.mod_a.Reply")
        .expect("canonical type `myapp.mod_a.Reply` must be registered");
    assert!(
        qualified.fields.contains_key("code"),
        "qualified alias must carry the source def's fields (alias-copy ordering)"
    );
}

fn assert_same_leaf_canonical_type_defs_keep_distinct_shapes(left_first: bool) {
    let left = make_user_import(
        &["pkg", "left"],
        None,
        vec![(Item::TypeDecl(make_pub_struct("Shared", "left_only")), 0..0)],
    );
    let right = make_user_import(
        &["pkg", "right"],
        None,
        vec![(
            Item::TypeDecl(make_pub_struct("Shared", "right_only")),
            0..0,
        )],
    );
    let imports = if left_first {
        vec![(Item::Import(left), 0..0), (Item::Import(right), 0..0)]
    } else {
        vec![(Item::Import(right), 0..0), (Item::Import(left), 0..0)]
    };
    let output = check_items(imports);

    let left_def = output
        .type_def_at_path("pkg.left.Shared")
        .unwrap_or_else(|| {
            panic!(
                "left module must retain its canonical Shared definition; keys: {:?}",
                output.type_defs.keys().collect::<Vec<_>>()
            )
        });
    let right_def = output
        .type_def_at_path("pkg.right.Shared")
        .expect("right module must retain its canonical Shared definition");
    assert!(left_def.fields.contains_key("left_only"));
    assert!(!left_def.fields.contains_key("right_only"));
    assert!(right_def.fields.contains_key("right_only"));
    assert!(!right_def.fields.contains_key("left_only"));
}

#[test]
fn same_leaf_type_defs_keep_distinct_full_owners_in_both_orders() {
    assert_same_leaf_canonical_type_defs_keep_distinct_shapes(true);
    assert_same_leaf_canonical_type_defs_keep_distinct_shapes(false);
}

#[test]
fn canonical_module_variants_shadow_builtin_variants() {
    let output = check_source_in_module(
        r"pub enum AppErr {
    NotFound(string);
    Timeout;
}

pub fn payload(msg: string) -> AppErr {
    .NotFound(msg)
}

pub fn unit() -> AppErr {
    .Timeout
}
",
        vec!["shadow".to_string()],
    );

    assert!(
        output.errors.is_empty(),
        "type errors: {:#?}",
        output.errors
    );
}

#[test]
fn same_leaf_named_imports_publish_one_resolved_ty_spelling_per_owner() {
    let selected = |alias: &str| {
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Shared"),
            alias: Some(Ident::new(alias)),
        }]))
    };
    let left = make_user_import(
        &["pkg", "left"],
        selected("LeftShared"),
        vec![(Item::TypeDecl(make_pub_struct("Shared", "left_only")), 0..0)],
    );
    let right = make_user_import(
        &["pkg", "right"],
        selected("RightShared"),
        vec![(
            Item::TypeDecl(make_pub_struct("Shared", "right_only")),
            0..0,
        )],
    );
    let parsed = hew_parser::parse(
        "fn keep_left(value: LeftShared) -> LeftShared { value }\n\
         fn keep_right(value: RightShared) -> RightShared { value }",
    );
    assert!(
        parsed.errors.is_empty(),
        "fixture parse: {:?}",
        parsed.errors
    );
    let mut items = vec![(Item::Import(left), 0..0), (Item::Import(right), 0..0)];
    items.extend(parsed.program.items);

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items,
        module_graph: None,
        module_doc: None,
    });
    assert!(output.errors.is_empty(), "typecheck: {:?}", output.errors);

    for (function, expected) in [
        ("keep_left", "pkg.left.Shared"),
        ("keep_right", "pkg.right.Shared"),
    ] {
        let signature = output
            .sigs()
            .test_entry(function)
            .expect("function signature");
        assert!(matches!(
            signature.params.as_slice(),
            [crate::CallableParameter { ty: Ty::Named { head: head @ crate::TypeHead::Nominal(_), .. }, .. }] if head.spelling() == expected
        ));
        assert!(matches!(
            &signature.return_type,
            Ty::Named { head: head @ crate::TypeHead::Nominal(_), .. } if head.spelling() == expected
        ));
    }

    let resolved_names: HashSet<&str> = output
        .resolved_expr_types
        .values()
        .filter_map(|ty| match ty {
            ResolvedTy::Named {
                head: head @ crate::TypeHead::Nominal(_),
                ..
            } => Some(head.spelling()),
            _ => None,
        })
        .collect();
    assert!(resolved_names.contains("pkg.left.Shared"));
    assert!(resolved_names.contains("pkg.right.Shared"));
    assert!(resolved_names
        .iter()
        .all(|name| !matches!(*name, "Shared" | "LeftShared" | "RightShared")));

    for alias in [
        "Shared",
        "LeftShared",
        "RightShared",
        "left.Shared",
        "right.Shared",
    ] {
        assert!(
            output.type_def_at_path(alias).is_none(),
            "TypeDef alias survived: {alias}"
        );
        assert!(
            !checker.type_def_spans.contains_key(alias),
            "declaration-span alias survived: {alias}"
        );
    }
    for canonical in ["pkg.left.Shared", "pkg.right.Shared"] {
        assert!(output.type_def_at_path(canonical).is_some());
        assert!(checker.type_def_spans.contains_key(canonical));
        assert!(checker
            .registry
            .has_type_markers(checker.test_named(canonical, vec![]).head().unwrap()));
    }
}

// (The machine arm is structurally identical to the type arm; its gate is
// proven end-to-end by the `import-qual-c2` probe corpus and the examples
// cutover ratchet rather than a hand-built `MachineDecl` literal.)

// -- Pub visibility enforcement --

#[test]
fn non_pub_functions_registered_for_enforcement_but_not_bare() {
    // Private functions ARE registered in fn_sigs under their qualified name so
    // the reference-site enforcement check can produce a precise E_VISIBILITY
    // diagnostic instead of a generic "unknown function" error.  They must NOT
    // receive an unqualified (bare) binding even when the import is a glob.
    let priv_fn = make_priv_fn("secret");
    let pub_fn = make_pub_fn(
        "visible",
        vec![],
        Some(TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
            type_args: None,
        }),
    );
    let import = make_user_import(
        &["myapp", "utils"],
        Some(selected_import(&["secret", "visible"])),
        vec![
            (Item::Function(priv_fn), 0..0),
            (Item::Function(pub_fn), 0..0),
        ],
    );
    let output = check_items(vec![(Item::Import(import), 0..0)]);

    assert!(
        output.sigs().contains("myapp.utils.secret"),
        "private function must be registered under its exact source-qualified name for enforcement"
    );
    assert!(
        !output
            .import_fn_name_aliases
            .contains_key(&(None, 0, "secret".to_string())),
        "private function must NOT receive an unqualified (bare) binding"
    );
    assert!(output.sigs().contains("myapp.utils.visible"));
    assert!(output
        .import_fn_name_aliases
        .contains_key(&(None, 0, "visible".to_string())));
}

// -- User module const registration --

#[test]
fn user_module_registers_pub_consts() {
    use hew_parser::ast::ConstDecl;

    let pub_const = ConstDecl {
        visibility: Visibility::Pub,
        name: Ident::new("MAX_SIZE"),
        ty: (
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
                type_args: None,
            },
            0..0,
        ),
        value: make_int_literal(100, 0..3),
        doc_comment: None,
    };
    let priv_const = ConstDecl {
        visibility: Visibility::Private,
        name: Ident::new("INTERNAL"),
        ty: (
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
                type_args: None,
            },
            0..0,
        ),
        value: make_int_literal(42, 0..2),
        doc_comment: None,
    };
    let import = make_user_import(
        &["myapp", "config"],
        Some(selected_import(&["MAX_SIZE", "INTERNAL"])),
        vec![
            (Item::Const(pub_const), 0..0),
            (Item::Const(priv_const), 0..0),
        ],
    );

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..0)],
        module_doc: None,
    };
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let _output = checker.check_program(&program);

    assert!(
        checker
            .defs
            .lookup_path("myapp.config.MAX_SIZE")
            .is_some_and(|id| checker.source_constants.contains_key(&id)),
        "pub const should be registered under its exact source owner"
    );
    assert!(
        checker
            .constant_declaration(Ident::new("MAX_SIZE"))
            .is_some(),
        "selected public constant should be available unqualified"
    );
    assert!(
        checker
            .constant_declaration(Ident::new("INTERNAL"))
            .is_none(),
        "private constant should not be imported unqualified"
    );
}

#[test]
fn user_module_const_bare_import_qualified_only() {
    use hew_parser::ast::ConstDecl;

    let pub_const = ConstDecl {
        visibility: Visibility::Pub,
        name: Ident::new("LIMIT"),
        ty: (
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
                type_args: None,
            },
            0..0,
        ),
        value: make_int_literal(50, 0..2),
        doc_comment: None,
    };
    let import = make_user_import(
        &["myapp", "config"],
        None, // bare import
        vec![(Item::Const(pub_const), 0..0)],
    );

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..0)],
        module_doc: None,
    };
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let _output = checker.check_program(&program);

    assert!(
        checker
            .defs
            .lookup_path("myapp.config.LIMIT")
            .is_some_and(|id| checker.source_constants.contains_key(&id)),
        "pub const should be registered under its exact source owner"
    );
    assert!(
        checker.constant_declaration(Ident::new("LIMIT")).is_none(),
        "bare import should not publish a constant unqualified"
    );
}

// -- Module-qualified const field access --

/// `module.CONST` resolves to the const's declared type without an
/// "undefined variable" diagnostic.  This covers the `check_field_access`
/// pre-dispatch added to fix R2 (module-scope const binding).
#[test]
fn module_qualified_const_field_access_resolves() {
    use hew_parser::ast::ConstDecl;

    let pub_const = ConstDecl {
        visibility: Visibility::Pub,
        name: Ident::new("LIMIT"),
        ty: (
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i64"), 0..0),
                type_args: None,
            },
            0..0,
        ),
        value: make_int_literal(50, 0..2),
        doc_comment: None,
    };
    // Parse a function that references the const via qualified access.
    let mut root = hew_parser::parse(
        r"
import myapp.config;

fn caller() -> i64 {
    config.LIMIT
}
",
    );
    assert!(
        root.errors.is_empty(),
        "program should parse cleanly, got: {:#?}",
        root.errors
    );
    // Inject resolved items into the import so the checker sees the const.
    let import_decl = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(imp) => Some(imp),
            _ => None,
        })
        .expect("import decl should exist");
    import_decl.resolved_items = Some(vec![(Item::Const(pub_const), 0..0)].into());

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&root.program);
    assert!(
        output.errors.is_empty(),
        "module-qualified const access should resolve cleanly, got: {:#?}",
        output.errors
    );
}

/// Accessing a non-existent const via `module.NONEXISTENT` should produce a
/// targeted "module has no exported constant" diagnostic rather than the leaky
/// "undefined variable `module`" error.
#[test]
fn module_qualified_const_undefined_emits_targeted_diagnostic() {
    use hew_parser::ast::ConstDecl;

    let pub_const = ConstDecl {
        visibility: Visibility::Pub,
        name: Ident::new("LIMIT"),
        ty: (
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i64"), 0..0),
                type_args: None,
            },
            0..0,
        ),
        value: make_int_literal(50, 0..2),
        doc_comment: None,
    };
    let mut root = hew_parser::parse(
        r"
import myapp.config;

fn caller() -> i64 {
    config.NONEXISTENT
}
",
    );
    assert!(
        root.errors.is_empty(),
        "program should parse cleanly, got: {:#?}",
        root.errors
    );
    let import_decl = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(imp) => Some(imp),
            _ => None,
        })
        .expect("import decl should exist");
    import_decl.resolved_items = Some(vec![(Item::Const(pub_const), 0..0)].into());

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&root.program);
    assert!(
        output.errors.iter().any(|err| {
            err.kind == TypeErrorKind::PathMemberNotFound
                && err
                    .message
                    .contains("module `config` has no exported value `NONEXISTENT`")
        }),
        "expected targeted 'no exported constant' diagnostic, got: {:#?}",
        output.errors
    );
    // Must NOT produce the leaky "undefined variable `config`" error.
    assert!(
        !output
            .errors
            .iter()
            .any(|err| err.message.contains("undefined variable `config`")),
        "must not emit 'undefined variable `config`' leak, got: {:#?}",
        output.errors
    );
}

// -- User module type registration --

#[test]
fn user_module_registers_types() {
    let struct_decl = TypeDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        visibility: Visibility::Pub,
        kind: TypeDeclKind::Struct,
        name: Ident::new("Config"),
        type_params: None,
        where_clause: None,
        body: vec![TypeBodyItem::Field {
            private_span: None,
            name: Ident::new("value"),
            ty: (
                TypeExpr::Named {
                    path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
                    type_args: None,
                },
                0..0,
            ),
            attributes: Vec::new(),
            doc_comment: None,
            span: 0..0,
        }],
        doc_comment: None,
        wire: None,
        is_indirect: false,
        resource_marker: hew_parser::ast::ResourceMarker::None,
        serial_case: None,
        is_opaque: false,
        repr_c: false,
        lang_item: None,
    };
    let import = make_user_import(
        &["myapp", "config"],
        None, // bare import
        vec![(Item::TypeDecl(struct_decl), 0..0)],
    );
    let output = check_items(vec![(Item::Import(import), 0..0)]);

    assert!(
        output.type_def_at_path("myapp.config.Config").is_some(),
        "user module type should be registered under its full owner"
    );
    assert!(output.type_def_at_path("Config").is_none());
    assert!(output.type_def_at_path("config.Config").is_none());
}

// -- user_modules set --

#[test]
fn user_modules_set_populated() {
    let helper = make_pub_fn(
        "helper",
        vec![],
        Some(TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
            type_args: None,
        }),
    );
    let import = make_user_import(
        &["myapp", "utils"],
        None,
        vec![(Item::Function(helper), 0..0)],
    );
    let output = check_items(vec![(Item::Import(import), 0..0)]);

    assert!(
        output.user_modules.contains("utils"),
        "user_modules should contain the module short name"
    );
}

#[test]
fn stdlib_not_in_user_modules() {
    // A stdlib import should NOT appear in user_modules
    let import = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&["std", "fs"]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: None,
        resolved_items: None,
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: Vec::new(),
    };
    let output = check_items(vec![(Item::Import(import), 0..0)]);

    assert!(
        !output.user_modules.contains("fs"),
        "stdlib module should NOT be in user_modules"
    );
}

// -- Function signature correctness --

#[test]
fn user_module_fn_sig_has_correct_types() {
    let helper = make_pub_fn(
        "add",
        vec![
            Param {
                default: None,
                default_provider: None,
                name: Ident::new("a"),
                name_span: 0..0,
                ty: (
                    TypeExpr::Named {
                        path: hew_parser::ast::Path::single(
                            hew_parser::ast::Ident::new("i32"),
                            0..0,
                        ),
                        type_args: None,
                    },
                    0..0,
                ),
                is_mutable: false,
                is_consume: false,
                is_receiver: false,
            },
            Param {
                default: None,
                default_provider: None,
                name: Ident::new("b"),
                name_span: 0..0,
                ty: (
                    TypeExpr::Named {
                        path: hew_parser::ast::Path::single(
                            hew_parser::ast::Ident::new("i32"),
                            0..0,
                        ),
                        type_args: None,
                    },
                    0..0,
                ),
                is_mutable: false,
                is_consume: false,
                is_receiver: false,
            },
        ],
        Some(TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
            type_args: None,
        }),
    );
    let import = make_user_import(
        &["mylib", "math"],
        None,
        vec![(Item::Function(helper), 0..0)],
    );
    let output = check_items(vec![(Item::Import(import), 0..0)]);

    let declaration = output.defs.lookup_path("mylib.math.add").unwrap();
    let sig = &output.fn_sigs[&declaration];
    assert_eq!(sig.params.len(), 2, "should have 2 params");
    assert_eq!(sig.params[0].ty, Ty::I32);
    assert_eq!(sig.params[1].ty, Ty::I32);
    assert_eq!(sig.return_type, Ty::I32);
    assert_eq!(sig.param_names, vec!["a", "b"]);
}

// -- Multiple modules don't collide --

#[test]
fn two_modules_same_fn_name_no_collision() {
    let helper_a = make_pub_fn(
        "run",
        vec![],
        Some(TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
            type_args: None,
        }),
    );
    let helper_b = make_pub_fn(
        "run",
        vec![],
        Some(TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("string"), 0..0),
            type_args: None,
        }),
    );
    let import_a = make_user_import(
        &["pkg", "alpha"],
        None,
        vec![(Item::Function(helper_a), 0..0)],
    );
    let import_b = make_user_import(
        &["pkg", "beta"],
        None,
        vec![(Item::Function(helper_b), 0..0)],
    );
    let output = check_items(vec![
        (Item::Import(import_a), 0..0),
        (Item::Import(import_b), 0..0),
    ]);

    let alpha = output.defs.lookup_path("pkg.alpha.run").unwrap();
    let beta = output.defs.lookup_path("pkg.beta.run").unwrap();
    assert_eq!(output.fn_sigs[&alpha].return_type, Ty::I32);
    assert_eq!(output.fn_sigs[&beta].return_type, Ty::String);
}

// -- Import with no resolved items (stdlib) still works --

#[test]
fn import_without_resolved_items_emits_unresolved_error() {
    // An import with resolved_items = None and no stdlib match (empty registry)
    // must now emit an UnresolvedImport error rather than silently dropping.
    let import = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&["unknown", "pkg"]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: None,
        resolved_items: None,
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: Vec::new(),
    };
    let output = check_items(vec![(Item::Import(import), 0..0)]);
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::UnresolvedImport),
        "expected UnresolvedImport error, got: {errors:?}",
        errors = output.errors
    );
    assert!(!output.user_modules.contains("pkg"));
}

#[test]
fn import_with_resolved_items_no_error() {
    // When resolved_items is provided the user-module path is taken and no
    // UnresolvedImport diagnostic should be emitted.
    let import = make_user_import(&["myapp", "util"], None, vec![]);
    let output = check_items(vec![(Item::Import(import), 0..0)]);
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::UnresolvedImport),
        "unexpected UnresolvedImport error for user module with resolved_items"
    );
    assert!(output.user_modules.contains("util"));
}

#[test]
fn stdlib_import_keeps_stream_open_stream_typed_after_fs_import() {
    let stream_import = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&["std", "stream"]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: None,
        resolved_items: None,
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: Vec::new(),
    };
    let fs_import = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&["std", "fs"]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: None,
        resolved_items: None,
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: Vec::new(),
    };
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![
            (Item::Import(stream_import), 0..0),
            (Item::Import(fs_import), 0..0),
        ],
        module_doc: None,
    };

    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&program);
    let stream_open = output
        .sigs()
        .test_entry("std.stream.open")
        .expect("expected std::stream import to register std.stream.open");
    assert!(
        !output.sigs().contains("stream.open"),
        "the stdlib function registry must not retain a leaf-qualified declaration identity"
    );

    let io_error_id = crate::NominalId::of_declaration(
        output
            .defs
            .lookup_path("std.fs.IoError")
            .expect("std.fs.IoError should be declared in stdlib"),
    );

    // The element type is the bare builtin identity: `Stream<bytes>` is
    // written unqualified inside its own declaring module, unlike a
    // user-declared type, which always carries its module owner.
    assert_eq!(
        stream_open.return_type,
        Ty::result(
            Ty::Named {
                args: vec![Ty::Bytes],
                head: crate::TypeHead::Builtin(BuiltinType::Stream)
            },
            Ty::named_head(
                crate::TypeHead::Nominal(crate::NominalHead::new(io_error_id, "std.fs.IoError")),
                vec![],
            ),
        ),
        "std::stream import should keep open() typed as Result<std.stream.Stream<bytes>, std.fs.IoError>"
    );
}

#[test]
fn file_import_without_resolved_items_emits_unresolved_error() {
    let import = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&[]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: Some("missing.hew".to_string()),
        resolved_items: None,
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: Vec::new(),
    };
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import), 0..20)],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    let error = output
        .errors
        .iter()
        .find(|e| e.kind == TypeErrorKind::UnresolvedImport)
        .expect("expected UnresolvedImport error for unresolved file import");

    assert!(
        error.message.contains("missing.hew"),
        "unresolved file import should mention the missing file path: {error:?}"
    );
}

#[test]
fn merged_file_import_duplicate_pub_name_rejects_the_whole_import() {
    let shared_decl = make_pub_fn(
        "shared",
        vec![],
        Some(TypeExpr::Named {
            path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i32"), 0..0),
            type_args: None,
        }),
    );
    let import = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&[]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: Some("pkg.hew".to_string()),
        resolved_items: Some(
            vec![
                (Item::Function(shared_decl.clone()), 0..5),
                (Item::Function(shared_decl), 10..15),
            ]
            .into(),
        ),
        resolved_item_source_paths: vec![
            std::path::PathBuf::from("pkg/pkg.hew"),
            std::path::PathBuf::from("pkg/helpers.hew"),
        ],
        resolved_source_paths: vec![
            std::path::PathBuf::from("pkg/pkg.hew"),
            std::path::PathBuf::from("pkg/helpers.hew"),
        ],
    };
    let output = check_items(vec![(Item::Import(import), 0..20)]);
    let error = output
        .errors
        .iter()
        .find(|e| e.kind == TypeErrorKind::ImportBindingCollision)
        .expect("merged file import should fail closed on duplicate pub names");

    assert!(
        error.message.contains("shared"),
        "duplicate pub name error should mention the colliding binding: {error:?}"
    );
    assert!(
        !output.sigs().contains("shared"),
        "an internally-colliding import must publish none of its declarations"
    );
}

#[test]
fn repeated_flat_file_import_with_same_resolved_source_does_not_reregister_items() {
    let shared_source = std::path::PathBuf::from("pkg/pkg.hew");
    let import = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&[]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: Some("pkg.hew".to_string()),
        resolved_items: Some(
            vec![(
                Item::Function(make_pub_fn(
                    "shared",
                    vec![],
                    Some(TypeExpr::Named {
                        path: hew_parser::ast::Path::single(
                            hew_parser::ast::Ident::new("i32"),
                            0..0,
                        ),
                        type_args: None,
                    }),
                )),
                0..5,
            )]
            .into(),
        ),
        resolved_item_source_paths: vec![shared_source.clone()],
        resolved_source_paths: vec![shared_source],
    };
    let output = check_items(vec![
        (Item::Import(import.clone()), 0..5),
        (Item::Import(import), 10..15),
    ]);

    assert!(
        output.errors.is_empty(),
        "same resolved flat file import should stay idempotent: {:?}",
        output.errors
    );
    assert!(
        output
            .import_fn_name_aliases
            .contains_key(&(None, 0, "shared".to_string())),
        "flat file import should still register the imported function"
    );
}

#[test]
fn flat_file_imported_pub_fn_publishes_root_call_target() {
    let helper_path = std::path::PathBuf::from("helper.hew");
    let helper = hew_parser::parse("pub fn double(value: i64) -> i64 { value * 2 }");
    let mut root = hew_parser::parse(
        r#"
        import "helper.hew";
        fn main() -> i64 { double(21) }
        "#,
    );
    assert!(
        helper.errors.is_empty(),
        "helper parse: {:?}",
        helper.errors
    );
    assert!(root.errors.is_empty(), "root parse: {:?}", root.errors);

    let import = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("root file import");
    import.resolved_items = Some(helper.program.items.clone().into());
    import.resolved_item_source_paths =
        std::iter::repeat_n(helper_path.clone(), helper.program.items.len()).collect();
    import.resolved_source_paths = vec![helper_path.clone()];

    let root_id = ModulePath::root();
    let helper_id = ModulePath::new(["helper"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    graph
        .add_module(Module {
            id: helper_id.clone(),
            items: helper.program.items,
            imports: vec![],
            source_paths: vec![helper_path.clone()],
            doc: None,
        })
        .expect("helper module");
    graph
        .add_module(Module {
            id: root_id.clone(),
            items: vec![],
            imports: vec![],
            source_paths: vec!["main.hew".into()],
            doc: None,
        })
        .expect("root module");
    graph.item_sources.insert(
        "helper".to_string(),
        std::iter::repeat_n(helper_path, graph.modules[&helper_id].items.len()).collect(),
    );
    graph.topo_order = vec![helper_id, root_id];

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(graph),
        module_doc: None,
    });
    assert!(
        output.errors.is_empty(),
        "flat imported call must typecheck: {:#?}",
        output.errors
    );
    assert!(
        output.direct_call_targets.values().any(|target| matches!(
            target,
            crate::check::dispatch::CallTarget::User(declaration)
                if output.defs.path(*declaration) == "helper.double"
        )),
        "flat imported bare call must retain helper.double: {:#?}",
        output.direct_call_targets
    );
}

#[test]
fn repeated_stdlib_import_does_not_duplicate_hew_items() {
    let repo_root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .to_path_buf();
    let fs_path = repo_root.join("std/fs.hew");
    let source = std::fs::read_to_string(&fs_path).expect("std/fs.hew should exist");
    let parsed = hew_parser::parse(&source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors in std/fs.hew: {:?}",
        parsed.errors
    );

    let import = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&["std", "fs"]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: None,
        resolved_items: Some(parsed.program.items.into()),
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: vec![fs_path],
    };
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![
            (Item::Import(import.clone()), 0..0),
            (Item::Import(import), 0..0),
        ],
        module_doc: None,
    };

    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&program);

    assert!(
        output.errors.is_empty(),
        "unexpected errors for repeated stdlib import: {:?}",
        output.errors
    );
    assert!(
        output.type_def_at_path("std.fs.IoError").is_some(),
        "expected std::fs Hew items to remain registered"
    );
    assert!(output.type_def_at_path("IoError").is_none());
}

// -- Empty module import --

#[test]
fn empty_module_import_no_crash() {
    let import = make_user_import(&["myapp", "empty"], None, vec![]);
    let output = check_items(vec![(Item::Import(import), 0..0)]);
    assert!(output.user_modules.contains("empty"));
    assert!(output.errors.is_empty());
}

// -- Import alias binding --

// -- #2202: import alias in type-declaration MEMBER position --
//
// A bare import alias used as a record/struct field type or an enum-variant
// payload type is resolved in Pass 1 (`collect_types`) BEFORE imports are
// processed in Pass 2 (`collect_functions`). The Pass 1.5 re-resolution
// (`reresolve_member_types_after_imports`) upgrades the frozen bare alias to its
// canonical source identity once the alias maps are live, so the stored member
// type matches what the construction site (Pass 3) resolves it to.

/// Build a single-field public struct whose field has the given Named type.
fn make_struct_with_field_ty(name: &str, field: &str, field_type: &str) -> TypeDecl {
    TypeDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        visibility: Visibility::Pub,
        kind: TypeDeclKind::Struct,
        name: Ident::new(name),
        type_params: None,
        where_clause: None,
        body: vec![TypeBodyItem::Field {
            private_span: None,
            name: Ident::new(field),
            ty: (
                TypeExpr::Named {
                    path: hew_parser::ast::Path::from_spellings(
                        &field_type.split('.').collect::<Vec<_>>(),
                    ),
                    type_args: None,
                },
                0..0,
            ),
            attributes: Vec::new(),
            doc_comment: None,
            span: 0..0,
        }],
        doc_comment: None,
        wire: None,
        is_indirect: false,
        resource_marker: hew_parser::ast::ResourceMarker::None,
        serial_case: None,
        is_opaque: false,
        repr_c: false,
        lang_item: None,
    }
}

#[test]
fn import_alias_in_record_field_resolves_to_source_identity() {
    // mod_a exports `pub type Payload { code: i64 }`; root imports it as `Tag`
    // and declares `pub type Boxed { item: Tag }`. The stored field type must be
    // the canonical `myapp.mod_a.Payload`, not the frozen bare alias `Tag` — otherwise
    // the field freezes mismatched against the construction site (#2202).
    let payload = make_pub_struct("Payload", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Payload"),
            alias: Some(Ident::new("Tag")),
        }])),
        vec![(Item::TypeDecl(payload), 0..0)],
    );
    let boxed = make_struct_with_field_ty("Boxed", "item", "Tag");
    let output = check_items(vec![
        (Item::Import(import), 0..0),
        (Item::TypeDecl(boxed), 0..0),
    ]);

    let boxed_def = output
        .type_def_at_path("Boxed")
        .expect("`Boxed` must be registered");
    assert_eq!(
        boxed_def.fields.get("item"),
        Some(&Ty::named_in(&output.defs, "myapp.mod_a.Payload", vec![])),
        "field `item: Tag` must resolve to the canonical source identity \
         `myapp.mod_a.Payload`, not the frozen bare alias `Tag`"
    );
}

#[test]
fn import_alias_in_enum_payload_resolves_to_source_identity() {
    // Root declares `pub enum Wrap { Has(Tag) }`; the variant payload AND its
    // constructor `fn_sig` must both upgrade to the canonical `myapp.mod_a.Payload`.
    let payload = make_pub_struct("Payload", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Payload"),
            alias: Some(Ident::new("Tag")),
        }])),
        vec![(Item::TypeDecl(payload), 0..0)],
    );
    let wrap = TypeDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        visibility: Visibility::Pub,
        kind: TypeDeclKind::Enum,
        name: Ident::new("Wrap"),
        type_params: None,
        where_clause: None,
        body: vec![TypeBodyItem::Variant(hew_parser::ast::VariantDecl {
            implicit_fields: Vec::new(),
            name: Ident::new("Has"),
            tag: None,
            tag_explicit: false,
            kind: VariantKind::Tuple(vec![(
                TypeExpr::Named {
                    path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("Tag"), 0..0),
                    type_args: None,
                },
                0..0,
            )]),
            doc_comment: None,
            span: 0..0,
        })],
        doc_comment: None,
        wire: None,
        is_indirect: false,
        resource_marker: hew_parser::ast::ResourceMarker::None,
        serial_case: None,
        is_opaque: false,
        repr_c: false,
        lang_item: None,
    };
    let output = check_items(vec![
        (Item::Import(import), 0..0),
        (Item::TypeDecl(wrap), 0..0),
    ]);

    let wrap_def = output
        .type_def_at_path("Wrap")
        .expect("`Wrap` must be registered");
    assert_eq!(
        wrap_def.variants.get("Has"),
        Some(&VariantDef::Tuple(vec![Ty::named_in(
            &output.defs,
            "myapp.mod_a.Payload",
            vec![]
        )])),
        "enum variant payload `Has(Tag)` must resolve to `myapp.mod_a.Payload`"
    );
    let wrap = output.defs.lookup_path("Wrap").unwrap();
    let has = output
        .defs
        .member_of_kind(wrap, Symbol::intern("Has"), crate::DeclarationKind::Variant)
        .unwrap();
    assert_eq!(
        output.fn_sigs.get(&has).map(|sig| sig
            .params
            .iter()
            .map(|parameter| parameter.ty.clone())
            .collect::<Vec<_>>()),
        Some(vec![Ty::named_in(
            &output.defs,
            "myapp.mod_a.Payload",
            vec![]
        )]),
        "the variant constructor `Has` must take `myapp.mod_a.Payload`"
    );
}

#[test]
fn imported_enum_payload_keeps_its_defining_module_identity() {
    // A module may declare an enum payload whose leaf collides with a prelude
    // type. The payload belongs to the declaration module, even when a root
    // program imports only the enclosing enum through its module namespace.
    let delivery = make_pub_struct("Delivery", "payload");
    let receive = TypeDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        visibility: Visibility::Pub,
        kind: TypeDeclKind::Enum,
        name: Ident::new("Receive"),
        type_params: None,
        where_clause: None,
        body: vec![TypeBodyItem::Variant(hew_parser::ast::VariantDecl {
            implicit_fields: Vec::new(),
            name: Ident::new("Message"),
            tag: None,
            tag_explicit: false,
            kind: VariantKind::Tuple(vec![(
                TypeExpr::Named {
                    path: hew_parser::ast::Path::single(
                        hew_parser::ast::Ident::new("Delivery"),
                        0..0,
                    ),
                    type_args: None,
                },
                0..0,
            )]),
            doc_comment: None,
            span: 0..0,
        })],
        doc_comment: None,
        wire: None,
        is_indirect: false,
        resource_marker: hew_parser::ast::ResourceMarker::None,
        serial_case: None,
        is_opaque: false,
        repr_c: false,
        lang_item: None,
    };
    let import = make_user_import(
        &["pkg"],
        None,
        vec![
            (Item::TypeDecl(delivery), 0..0),
            (Item::TypeDecl(receive), 0..0),
        ],
    );
    let neighbour = make_user_import(
        &["neighbour"],
        None,
        vec![(Item::TypeDecl(make_pub_struct("Delivery", "other")), 0..0)],
    );
    let output = check_items(vec![
        (Item::Import(import), 0..0),
        (Item::Import(neighbour), 0..0),
    ]);

    assert_eq!(
        output.type_def_at_path("pkg.Receive")
            .and_then(|receive| receive.variants.get("Message")),
        Some(&VariantDef::Tuple(vec![Ty::named_in(&output.defs, "pkg.Delivery", vec![])])),
        "an imported enum payload must retain its defining-module identity, not a same-leaf neighbour or the prelude"
    );
}

#[test]
fn local_type_shadows_import_alias_in_member_position() {
    // Root declares BOTH a local `type Tag { code: i64 }` and imports
    // `Payload as Tag`. The unqualified `Tag` in member position must bind the
    // LOCAL type (local-shadows-imported), never the import's `mod_a.Payload`.
    let payload = make_pub_struct("Payload", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Payload"),
            alias: Some(Ident::new("Tag")),
        }])),
        vec![(Item::TypeDecl(payload), 0..0)],
    );
    let local_tag = make_pub_struct("Tag", "code");
    let boxed = make_struct_with_field_ty("Boxed", "item", "Tag");
    let output = check_items(vec![
        (Item::Import(import), 0..0),
        (Item::TypeDecl(local_tag), 0..0),
        (Item::TypeDecl(boxed), 0..0),
    ]);

    let boxed_def = output
        .type_def_at_path("Boxed")
        .expect("`Boxed` must be registered");
    assert_eq!(
        boxed_def.fields.get("item"),
        Some(&Ty::named_in(&output.defs, "Tag", vec![])),
        "a local `type Tag` must shadow the import alias `Tag` in member position; \
         the field must NOT upgrade to `mod_a.Payload`"
    );
}

#[test]
fn aliased_member_matches_qualified_member_type() {
    // The aliased member (`item: Tag`) and the qualified member
    // (`item: mod_a.Payload`) must resolve to the SAME stored field type, so
    // every member-derived fact (Send/Copy/Frozen markers) is
    // identical regardless of which spelling the user wrote (Risk #1).
    let payload = make_pub_struct("Payload", "code");
    let import = make_user_import(
        &["myapp", "mod_a"],
        Some(ImportSpec::Names(vec![ImportName {
            name: Ident::new("Payload"),
            alias: Some(Ident::new("Tag")),
        }])),
        vec![(Item::TypeDecl(payload), 0..0)],
    );
    let aliased = make_struct_with_field_ty("AliasedBox", "item", "Tag");
    let qualified = make_struct_with_field_ty("QualifiedBox", "item", "mod_a.Payload");
    let output = check_items(vec![
        (Item::Import(import), 0..0),
        (Item::TypeDecl(aliased), 0..0),
        (Item::TypeDecl(qualified), 0..0),
    ]);

    let aliased_field = output
        .type_def_at_path("AliasedBox")
        .and_then(|d| d.fields.get("item"));
    let qualified_field = output
        .type_def_at_path("QualifiedBox")
        .and_then(|d| d.fields.get("item"));
    assert_eq!(
        aliased_field,
        Some(&Ty::named_in(&output.defs, "myapp.mod_a.Payload", vec![])),
        "the aliased member must resolve to the canonical `myapp.mod_a.Payload`"
    );
    assert_eq!(
        aliased_field, qualified_field,
        "aliased member `Tag` and qualified member `mod_a.Payload` must resolve to \
         the identical stored field type"
    );
}

// -- Trait import from module --

#[test]
fn import_selected_trait_from_module() {
    use hew_parser::ast::{TraitDecl, TraitItem, TraitMethod};

    let trait_decl = TraitDecl {
        visibility: Visibility::Pub,
        name: Ident::new("Renderable"),
        type_params: None,
        super_traits: None,
        items: vec![TraitItem::Method(TraitMethod {
            attributes: vec![],
            consumes_self: false,
            suspends: false,
            name: Ident::new("display"),
            type_params: None,
            params: vec![],
            return_type: None,
            where_clause: None,
            body: None,
            span: 0..0,
            doc_comment: None,
            lang_item: None,
        })],
        doc_comment: None,
        lang_item: None,
    };
    let import = make_user_import(
        &["mylib", "fmt"],
        Some(selected_import(&["Renderable"])),
        vec![(Item::Trait(trait_decl), 0..0)],
    );
    let output = check_items(vec![(Item::Import(import), 0..0)]);

    assert!(
        output.errors.is_empty(),
        "importing a pub trait should not produce errors: {:?}",
        output.errors
    );
    // The module should be registered as a user module
    assert!(
        output.user_modules.contains("fmt"),
        "module 'fmt' should be in user_modules"
    );
}

#[test]
fn import_private_trait_not_registered() {
    use hew_parser::ast::{TraitDecl, TraitItem, TraitMethod};

    let private_trait = TraitDecl {
        visibility: Visibility::Private,
        name: Ident::new("Internal"),
        type_params: None,
        super_traits: None,
        items: vec![TraitItem::Method(TraitMethod {
            attributes: vec![],
            consumes_self: false,
            suspends: false,
            name: Ident::new("internal_op"),
            type_params: None,
            params: vec![],
            return_type: None,
            where_clause: None,
            body: None,
            span: 0..0,
            doc_comment: None,
            lang_item: None,
        })],
        doc_comment: None,
        lang_item: None,
    };
    let import = make_user_import(
        &["mylib", "internals"],
        Some(selected_import(&["Internal"])),
        vec![(Item::Trait(private_trait), 0..0)],
    );
    // Should complete without errors; private trait is simply ignored
    let output = check_items(vec![(Item::Import(import), 0..0)]);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
}

#[test]
fn test_file_import_private_items_not_visible() {
    use hew_parser::ast::{
        Block, ConstDecl, Expr, FnDecl, ImportDecl, Item, Literal, Program, Spanned, TypeDecl,
        TypeDeclKind, TypeExpr,
    };

    let private_fn = Item::Function(FnDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        attributes: vec![],
        is_generator: false,
        visibility: Visibility::Private,
        name: Ident::new("private_func"),
        type_params: None,
        params: vec![],
        return_type: None,
        where_clause: None,
        body: Block {
            stmts: vec![],
            trailing_expr: None,
        },
        doc_comment: None,
        decl_span: 0..0,
        fn_span: 0..0,
        intrinsic: None,
        consumes_self: false,
    });

    let private_const = Item::Const(ConstDecl {
        visibility: Visibility::Private,
        name: Ident::new("PRIVATE_CONST"),
        ty: (
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i64"), 0..0),
                type_args: None,
            },
            0..0,
        ),
        value: (
            Expr::Literal(Literal::Integer {
                value: 42,
                radix: hew_parser::ast::IntRadix::Decimal,
            }),
            0..0,
        ),
        doc_comment: None,
    });

    let private_type = Item::TypeDecl(TypeDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        visibility: Visibility::Private,
        kind: TypeDeclKind::Struct,
        name: Ident::new("PrivateType"),
        type_params: None,
        where_clause: None,
        body: vec![],
        doc_comment: None,
        wire: None,
        is_indirect: false,
        resource_marker: hew_parser::ast::ResourceMarker::None,
        serial_case: None,
        is_opaque: false,
        repr_c: false,
        lang_item: None,
    });

    let resolved: Vec<Spanned<Item>> = vec![
        (private_fn, 0..0),
        (private_const, 0..0),
        (private_type, 0..0),
    ];

    let import_decl = ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&[]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: Some("private_lib.hew".to_string()),
        resolved_items: Some(resolved.into()),
        resolved_item_source_paths: Vec::new(),
        resolved_source_paths: Vec::new(),
    };

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Import(import_decl), 0..0)],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);

    assert!(
        !output.sigs().contains("private_func"),
        "private function must not be registered from file import"
    );
    assert!(
        checker.env.lookup(Ident::new("PRIVATE_CONST")).is_none(),
        "private const must not be registered from file import"
    );
    assert!(
        !checker.known_types.contains("PrivateType"),
        "private type must not be registered from file import"
    );
}

/// Harness for the qualified-variant-under-expected-nominal rule: a module
/// `m` exporting `enum Mode` + `fn pick(m: Mode)`, checked from a root that
/// reaches `Mode` only through the call's expected parameter type.
fn check_qualified_variant_root(root_source: &str) -> TypeCheckOutput {
    let module = hew_parser::parse(
        "pub enum Mode {\n    A;\n    B;\n    Present(i64);\n    Named { value: i64;  }\n}\n\npub type Box<T> {\n    value: T;\n}\n\nimpl<T> Box<T> {\n    pub fn make(value: T) -> Box<T> {\n        Box<T> { value: value }\n    }\n}\n\npub type Factory {\n    marker: i64;\n}\n\nimpl Factory {\n    pub fn make(value: i64) -> i64 {\n        value\n    }\n}\n\npub fn pick(m: Mode) -> i64 {\n    match m {\n        Mode.A => 1,\n        Mode.B => 2,\n        Mode.Present(value) => value,\n        Mode.Named { value } => value,\n    }\n}\n\n#[test]\nfn module_local_unit_variant() {\n    assert(Mode.A == Mode.A);\n}\n",
    );
    assert!(module.errors.is_empty(), "parse: {:?}", module.errors);
    let mut root = hew_parser::parse(root_source);
    assert!(root.errors.is_empty(), "parse: {:?}", root.errors);
    for (item, _) in &mut root.program.items {
        if let Item::Import(import) = item {
            if import.path.to_string() == "m" {
                import.resolved_items = Some(module.program.items.clone().into());
            }
        }
    }
    let root_id = ModulePath::root();
    let m_id = ModulePath::new(["m"]);
    let mut module_graph = ModuleGraph::new(root_id.clone());
    module_graph
        .add_module(Module {
            id: m_id.clone(),
            items: module.program.items,
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("add module m");
    module_graph
        .add_module(Module {
            id: root_id.clone(),
            items: root.program.items.clone(),
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("add root");
    module_graph.topo_order = vec![m_id, root_id];
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(module_graph),
        module_doc: None,
    })
}

#[test]
fn bare_variants_require_a_visible_owner_and_respect_value_bindings() {
    let output = check_qualified_variant_root(
        "import m.{ pick }; fn main() { let A = 42; let Present = |n: i64| n; println(Present(A) + pick(m.Mode.A)); }",
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let hidden = check_qualified_variant_root("import m; fn main() { let _ = A; }");
    assert!(
        hidden
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UndefinedVariable),
        "{:#?}",
        hidden.errors
    );
    let visible = check_qualified_variant_root(
        "import m.{ Mode as Local }; fn main() { let _ = A; let _ = Present(5); }",
    );
    let suggestions: Vec<_> = visible
        .errors
        .iter()
        .filter(|error| error.kind == TypeErrorKind::BareVariantExpr)
        .flat_map(|error| &error.suggestions)
        .collect();
    for name in ["A", "Present"] {
        assert!(
            suggestions
                .iter()
                .any(|help| help.contains(&format!("Local.{name}"))),
            "{suggestions:?}"
        );
    }
}

#[test]
fn sibling_bare_and_selected_imports_credit_the_binding_used() {
    for imports in [
        "import m;\nimport m.{ Mode };",
        "import m.{ Mode };\nimport m;",
    ] {
        let source = format!(
            "{imports}\nfn main() {{ let value: m.Mode = m.Mode.Present(42); assert(m.pick(value) == 42); }}"
        );
        let output = check_qualified_variant_root(&source);
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        let root = output.defs.root_module().expect("root module");
        assert!(output
            .used_imports
            .iter()
            .any(|site| site.file == root && site.start == source.find("import m;").unwrap()));
        assert!(output
            .used_imports
            .iter()
            .all(|site| site.file != root
                || site.start != source.find("import m.{ Mode };").unwrap()));
        let unused: Vec<_> = output
            .warnings
            .iter()
            .filter(|warning| warning.kind == TypeErrorKind::UnusedImport)
            .collect();
        assert_eq!(unused.len(), 1, "{:#?}", output.warnings);
        assert_eq!(
            unused[0].span.start,
            source.find("import m.{ Mode };").unwrap()
        );
    }

    let source = "import m;\nimport m.{ Mode };\nfn main() { let value: Mode = Mode.Present(42); }";
    let output = check_qualified_variant_root(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let root = output.defs.root_module().expect("root module");
    assert!(output
        .used_imports
        .iter()
        .any(|site| site.file == root && site.start == source.find("import m.{ Mode };").unwrap()));
    assert!(output
        .used_imports
        .iter()
        .all(|site| site.file != root || site.start != source.find("import m;").unwrap()));
    let unused: Vec<_> = output
        .warnings
        .iter()
        .filter(|warning| warning.kind == TypeErrorKind::UnusedImport)
        .collect();
    assert_eq!(unused.len(), 1, "{:#?}", output.warnings);
    assert_eq!(unused[0].span.start, source.find("import m;").unwrap());

    let shadowed = "import m;\nfn main() { let m = 1; assert(m == 1); }";
    let output = check_qualified_variant_root(shadowed);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let root = output.defs.root_module().expect("root module");
    assert!(output
        .used_imports
        .iter()
        .all(|site| site.file != root || site.start != shadowed.find("import m;").unwrap()));
    assert!(output.warnings.iter().any(|warning| {
        warning.kind == TypeErrorKind::UnusedImport
            && warning.span.start == shadowed.find("import m;").unwrap()
    }));
}

/// A selected import publishes a bare type spelling while its declaration is
/// retained only under the module-owned key. Dotted construction must follow
/// that exact binding to the canonical enum rather than probing a retired leaf
/// entry or scanning for a matching final segment.
#[test]
fn imported_bare_enum_dotted_constructor_uses_canonical_owner() {
    let output = check_qualified_variant_root(
        "import m.{ Mode };\n\nfn main() {\n    let value: Mode = Mode.Present(42);\n    let x = m.pick(value);\n    print(\"{x}\");\n}\n",
    );
    assert!(
        output.errors.is_empty(),
        "selected imported enum constructor must resolve canonically: {:?}",
        output.errors
    );
}

/// A plain module import keeps both the module and nominal segments in the
/// expression path. The checker must continue through the export-proven type
/// identity instead of treating `m.Mode` as a value receiver.
#[test]
fn module_qualified_enum_dotted_constructor_uses_canonical_owner() {
    let output = check_qualified_variant_root(
        "import m;\n\nfn main() {\n    let value: m.Mode = m.Mode.Present(42);\n    let x = m.pick(value);\n    print(\"{x}\");\n}\n",
    );
    assert!(
        output.errors.is_empty(),
        "module-qualified enum constructor must resolve canonically: {:?}",
        output.errors
    );
}

#[test]
fn imported_dotted_struct_variants_use_canonical_owner() {
    let selected = check_qualified_variant_root(
        "import m.{ Mode };\n\nfn main() {\n    let value: Mode = Mode.Named { value: 7 };\n    assert(m.pick(value) == 7);\n}\n",
    );
    assert!(
        selected.errors.is_empty(),
        "selected imported struct variant must resolve canonically: {:?}",
        selected.errors
    );

    let qualified = check_qualified_variant_root(
        "import m;\n\nfn main() {\n    let value: m.Mode = m.Mode.Named { value: 7 };\n    assert(m.pick(value) == 7);\n}\n",
    );
    assert!(
        qualified.errors.is_empty(),
        "module-qualified struct variant must resolve canonically: {:?}",
        qualified.errors
    );
}

#[test]
fn dotted_struct_variant_roots_obey_lexical_value_precedence() {
    let module_shadow = check_qualified_variant_root(
        "import m;\n\nfn build(m: i64) -> i64 {\n    let selected: m.Mode = m.Mode.Named { value: 7 };\n    0\n}\n",
    );
    assert!(
        module_shadow.errors.iter().any(|error| {
            error.kind == TypeErrorKind::UndefinedType && error.message.contains("m.Mode.Named")
        }),
        "a parameter named `m` must block module-path struct construction: {:?}",
        module_shadow.errors
    );

    let type_shadow = check_qualified_variant_root(
        "import m.{ Mode };\n\nfn build() -> i64 {\n    let Mode: i64 = 0;\n    let selected: m.Mode = Mode.Named { value: 7 };\n    0\n}\n",
    );
    assert!(
        type_shadow.errors.iter().any(|error| {
            error.kind == TypeErrorKind::UndefinedType && error.message.contains("Mode.Named")
        }),
        "a binding named `Mode` must block selected-type struct construction: {:?}",
        type_shadow.errors
    );
}

#[test]
fn imported_associated_calls_use_canonical_owner() {
    let selected = check_qualified_variant_root(
        "import m.{ Box, Factory };\n\nfn main() {\n    let inferred: Box<i64> = Box.make(42);\n    let explicit: Box<i64> = Box<i64>.make(42);\n    let plain = Factory.make(42);\n    assert(inferred.value == explicit.value);\n    assert(plain == 42);\n}\n",
    );
    assert!(
        selected.errors.is_empty(),
        "selected imported associated calls must resolve canonically: {:?}",
        selected.errors
    );
    assert!(
        !selected
            .warnings
            .iter()
            .any(|warning| warning.kind == TypeErrorKind::UnusedImport),
        "selected generic and non-generic associated calls must credit their imports: {:?}",
        selected.warnings
    );

    let qualified = check_qualified_variant_root(
        "import m;\n\nfn main() {\n    let inferred: m.Box<i64> = m.Box.make(42);\n    let explicit: m.Box<i64> = m.Box<i64>.make(42);\n    assert(inferred.value == explicit.value);\n}\n",
    );
    assert!(
        qualified.errors.is_empty(),
        "module-qualified associated calls must resolve canonically: {:?}",
        qualified.errors
    );
}

fn check_prelude_impl_import_route(root_source: &str, via_facade: bool) -> TypeCheckOutput {
    let provider = hew_parser::parse("impl NodeConfig { pub fn load() -> i64 { 42 } }");
    let facade = hew_parser::parse("import provider;");
    let unused = hew_parser::parse("");
    let mut root = hew_parser::parse(root_source);
    for parsed in [&provider, &facade, &unused, &root] {
        assert!(parsed.errors.is_empty(), "parse: {:?}", parsed.errors);
    }

    if via_facade {
        for (item, _) in &mut root.program.items {
            if let Item::Import(import) = item {
                if import.path.to_string() == "facade" {
                    import.resolved_items = Some(facade.program.items.clone().into());
                }
            }
        }
    }
    for (item, _) in &mut root.program.items {
        if let Item::Import(import) = item {
            if import.path.to_string() == "provider" {
                import.resolved_items = Some(provider.program.items.clone().into());
            } else if import.path.to_string() == "unused" {
                import.resolved_items = Some(unused.program.items.clone().into());
            }
        }
    }
    let mut facade_items = facade.program.items;
    for (item, _) in &mut facade_items {
        if let Item::Import(import) = item {
            if import.path.to_string() == "provider" {
                import.resolved_items = Some(provider.program.items.clone().into());
            }
        }
    }

    let root_id = ModulePath::root();
    let provider_id = ModulePath::new(["provider"]);
    let facade_id = ModulePath::new(["facade"]);
    let unused_id = ModulePath::new(["unused"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    let mut modules = vec![(provider_id.clone(), provider.program.items)];
    if via_facade {
        modules.push((facade_id.clone(), facade_items));
    }
    modules.push((unused_id.clone(), unused.program.items));
    modules.push((root_id.clone(), root.program.items.clone()));
    for (id, items) in modules {
        graph
            .add_module(Module {
                id,
                items,
                imports: vec![],
                source_paths: vec![],
                doc: None,
            })
            .expect("add import route module");
    }
    graph.topo_order = if via_facade {
        vec![provider_id, facade_id, unused_id, root_id]
    } else {
        vec![provider_id, unused_id, root_id]
    };
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: root.program.items,
        module_graph: Some(graph),
        module_doc: None,
    })
}

#[test]
fn selected_associated_provider_credits_direct_and_facade_imports() {
    for (via_facade, import) in [(false, "provider"), (true, "facade")] {
        let source = format!(
            "import {import};\nimport unused;\nfn main() {{ assert(NodeConfig.load() == 42); }}"
        );
        let output = check_prelude_impl_import_route(&source, via_facade);
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        assert!(output.used_imports.iter().any(|site| site.start == 0));
        assert!(output
            .used_imports
            .iter()
            .all(|site| site.start != source.find("import unused;").unwrap()));
        if via_facade {
            let facade = output.defs.module_for_path("facade").unwrap();
            assert!(output
                .used_imports
                .iter()
                .any(|site| site.file == facade && site.start == 0));
        }
        let unused: Vec<_> = output
            .warnings
            .iter()
            .filter(|warning| warning.kind == TypeErrorKind::UnusedImport)
            .collect();
        assert_eq!(unused.len(), 1, "{:#?}", output.warnings);
    }

    let control =
        check_prelude_impl_import_route("import unused;\nfn main() { assert(true); }", false);
    assert!(control.errors.is_empty(), "{:#?}", control.errors);
    assert_eq!(
        control
            .warnings
            .iter()
            .filter(|warning| warning.kind == TypeErrorKind::UnusedImport)
            .count(),
        1,
        "a genuinely unused import must still be diagnosed: {:#?}",
        control.warnings
    );
}

#[test]
fn public_facade_credits_external_impl_provider_without_local_call() {
    let provider = hew_parser::parse("impl NodeConfig { pub fn load() -> i64 { 42 } }");
    let unused = hew_parser::parse("");
    let mut facade = hew_parser::parse("import provider;\nimport unused;");
    assert!(provider.errors.is_empty(), "parse: {:?}", provider.errors);
    assert!(unused.errors.is_empty(), "parse: {:?}", unused.errors);
    assert!(facade.errors.is_empty(), "parse: {:?}", facade.errors);
    let provider_span = facade.program.items[0].1.clone();
    let unused_span = facade.program.items[1].1.clone();

    for (item, _) in &mut facade.program.items {
        if let Item::Import(import) = item {
            match import.path.to_string().as_str() {
                "provider" => {
                    import.resolved_items = Some(provider.program.items.clone().into());
                }
                "unused" => {
                    import.resolved_items = Some(unused.program.items.clone().into());
                }
                _ => {}
            }
        }
    }

    let root_id = ModulePath::root();
    let provider_id = ModulePath::new(["provider"]);
    let facade_id = ModulePath::new(["facade"]);
    let unused_id = ModulePath::new(["unused"]);
    let mut graph = ModuleGraph::new(root_id.clone());
    for (id, items) in [
        (provider_id.clone(), provider.program.items),
        (facade_id.clone(), facade.program.items),
        (unused_id.clone(), unused.program.items),
        (root_id.clone(), Vec::new()),
    ] {
        graph
            .add_module(Module {
                id,
                items,
                imports: vec![],
                source_paths: vec![],
                doc: None,
            })
            .expect("add import route module");
    }
    graph.topo_order = vec![provider_id, facade_id, unused_id, root_id];
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        items: vec![],
        module_graph: Some(graph),
        module_doc: None,
    });

    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let facade = output.defs.module_for_path("facade").unwrap();
    assert!(output
        .used_imports
        .contains(&super::super::scope::ImportSite::new(
            facade,
            &provider_span
        )));
    assert!(!output
        .used_imports
        .contains(&super::super::scope::ImportSite::new(facade, &unused_span)));
    let unused: Vec<_> = output
        .warnings
        .iter()
        .filter(|warning| warning.kind == TypeErrorKind::UnusedImport)
        .collect();
    assert_eq!(unused.len(), 1, "{:#?}", output.warnings);
}

#[test]
fn explicit_generic_module_path_obeys_lexical_value_precedence() {
    let output = check_qualified_variant_root(
        "import m;\n\nfn build(m: i64) -> i64 {\n    let boxed: m.Box<i64> = m.Box<i64>.make(42);\n    boxed.value\n}\n",
    );
    assert!(
        !output.errors.is_empty(),
        "a parameter named `m` must block explicit generic module dispatch"
    );
    assert!(
        output
            .method_call_rewrites
            .keys()
            .all(|key| key.module_idx != 0),
        "a shadowed explicit generic path must publish no executable rewrite: {:?}",
        output.method_call_rewrites
    );
}

/// A qualified unit-variant expression (`Mode::A`) in a position whose
/// expected type is the module-owned nominal resolves through that expected
/// identity — mirroring pattern position — without requiring the bare name
/// to be published by the plain `import`.
#[test]
fn qualified_variant_expression_resolves_through_expected_nominal_identity() {
    let output = check_qualified_variant_root(
        "import m;\n\nfn main() {\n    let x = m.pick(Mode.A);\n    print(\"{x}\");\n}\n",
    );
    assert!(
        output.errors.is_empty(),
        "expected-nominal authority must resolve `Mode::A`; errors: {:?}",
        output.errors
    );
}

/// A root-local enum with the same leaf claims the spelling: `Mode::A` then
/// denotes the LOCAL nominal, which is distinct from `m.Mode` — the pairing
/// stays a type mismatch (no false merge through the expected type).
#[test]
fn local_same_leaf_enum_does_not_merge_with_expected_module_nominal() {
    let output = check_qualified_variant_root(
        "import m;\n\nenum Mode {\n    A;\n    Z;\n}\n\nfn main() {\n    let x = m.pick(Mode.A);\n    print(\"{x}\");\n}\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("type mismatch")),
        "local `Mode` is a distinct nominal; errors: {:?}",
        output.errors
    );
}

/// A wrong owner prefix (`Other::A`) is never folded into the expected
/// nominal, even though the variant name matches.
#[test]
fn wrong_owner_variant_prefix_is_rejected_against_expected_nominal() {
    let output = check_qualified_variant_root(
        "import m;\n\nenum Other {\n    A;\n}\n\nfn main() {\n    let x = m.pick(Other.A);\n    print(\"{x}\");\n}\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("type mismatch")),
        "`Other` must not fold into `m.Mode`; errors: {:?}",
        output.errors
    );
}

fn check_struct_variant_module_root(root_source: &str) -> TypeCheckOutput {
    let module = hew_parser::parse(
        "pub enum Boxed<T> {\n    First { value: T; }\n    Item { value: T; }\n}\n\nenum Secret<T> {\n    Hidden { value: T; }\n}\n",
    );
    assert!(module.errors.is_empty(), "parse: {:?}", module.errors);
    let mut root = hew_parser::parse(root_source);
    assert!(root.errors.is_empty(), "parse: {:?}", root.errors);
    for (item, _) in &mut root.program.items {
        if let Item::Import(import) = item {
            if import.path.to_string() == "m" {
                import.resolved_items = Some(module.program.items.clone().into());
            }
        }
    }
    let root_id = ModulePath::root();
    let m_id = ModulePath::new(["m"]);
    let mut module_graph = ModuleGraph::new(root_id.clone());
    module_graph
        .add_module(Module {
            id: m_id.clone(),
            items: module.program.items,
            imports: vec![],
            source_paths: vec![],
            doc: None,
        })
        .expect("add module m");
    module_graph
        .add_module(Module {
            id: root_id.clone(),
            items: root.program.items.clone(),
            imports: vec![hew_parser::module::ModuleImport {
                target: m_id.clone(),
                spec: None,
                span: 0..8,
            }],
            source_paths: vec![],
            doc: None,
        })
        .expect("add root module");
    module_graph.topo_order = vec![m_id, root_id];
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.check_program(&Program {
        expansions: root.program.expansions,
        items: root.program.items,
        module_graph: Some(module_graph),
        module_doc: None,
    })
}

#[test]
fn module_qualified_generic_struct_variant_tracks_import_and_publishes_resolutions() {
    let source = "import m;\n\nfn make() -> m.Boxed<i64> {\n    m.Boxed.Item { value: 42 }\n}\n";
    let output = check_struct_variant_module_root(source);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    assert!(
        !output
            .warnings
            .iter()
            .any(|warning| warning.kind == TypeErrorKind::UnusedImport),
        "using `m.Boxed.Item` must count `import m;` as used: {:#?}",
        output.warnings
    );
    assert!(
        !output.used_imports.is_empty(),
        "expected `import m;` to be recorded in `used_imports`"
    );
    let call_start = source.find("m.Boxed.Item").expect("variant init start");
    let item_start = call_start + "m.Boxed.".len();
    assert!(
        matches!(
            output
                .resolutions
                .get(&SpanKey::in_module(&(item_start..item_start + 4), 0)),
            Some(super::super::scope::Resolution::Variant(_, 1))
        ),
        "expected variant resolution published on `Item`; resolutions: {:#?}",
        output.resolutions
    );
}

#[test]
fn expected_generic_struct_variant_rejects_unimported_private_and_shadowed_paths() {
    let unimported = check_struct_variant_module_root(
        "import m;\n\nfn accept(b: m.Boxed<i64>) {}\nfn main() {\n    accept(Boxed.Item { value: 1 });\n}\n",
    );
    assert!(
        !unimported.errors.is_empty(),
        "unimported bare `Boxed.Item` must not resolve through expected type"
    );

    let private = check_struct_variant_module_root(
        "import m;\n\nfn main() -> m.Boxed<i64> {\n    m.Secret.Hidden { value: 1 }\n}\n",
    );
    assert!(
        private
            .errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::VisibilityViolationPrivate { .. })),
        "private enum variant must emit VisibilityViolationPrivate: {:#?}",
        private.errors
    );

    let shadowed = check_struct_variant_module_root(
        "import m;\n\nfn main() -> m.Boxed<i64> {\n    let Boxed = 7;\n    Boxed.Item { value: 1 }\n}\n",
    );
    assert!(
        !shadowed.errors.is_empty(),
        "local `let Boxed = 7` must shadow unimported/value paths cleanly"
    );
}

#[test]
fn struct_variant_rejects_record_update_and_duplicate_fields_on_named_and_context_forms() {
    for source in [
        "enum Boxed<T> { Item { value: T; } }\nfn bad(other: Boxed<i64>) -> Boxed<i64> { Boxed.Item { value: 1, ..other } }",
        "enum Boxed<T> { Item { value: T; } }\nfn bad(other: Boxed<i64>) -> Boxed<i64> { .Item { value: 1, ..other } }",
        "enum Plain { Item { value: i64; } }\nfn bad(other: Plain) -> Plain { .Item { value: 1, ..other } }",
    ] {
        let output = check_source(source);
        assert!(
            output.errors.iter().any(|e| {
                e.kind == TypeErrorKind::InvalidOperation
                    && e.message
                        .contains("enum variant constructors do not support record update syntax")
            }),
            "expected record-update refusal for `{source}`; got: {:#?}",
            output.errors
        );
    }

    for source in [
        "enum Boxed<T> { Item { value: T; } }\nfn bad() -> Boxed<i64> { Boxed.Item { value: 1, value: 2 } }",
        "enum Boxed<T> { Item { value: T; } }\nfn bad() -> Boxed<i64> { .Item { value: 1, value: 2 } }",
    ] {
        let output = check_source(source);
        assert!(
            output.errors.iter().any(|e| {
                e.kind == TypeErrorKind::DuplicateField
                    && e.message.contains("more than once")
            }),
            "expected duplicate-field error for `{source}`; got: {:#?}",
            output.errors
        );
    }

    let bogus_src =
        "enum Boxed<T> { Item { value: T; } }\nfn bad() -> Boxed<i64> { Boxed.Item { valu: 1 } }";
    let bogus_out = check_source(bogus_src);
    let bogus_start = bogus_src.rfind("valu").expect("bogus field");
    assert!(
        bogus_out.errors.iter().any(|e| {
            e.kind == TypeErrorKind::UndefinedField
                && e.fixes.iter().any(|fix| {
                    fix.edits
                        .iter()
                        .any(|edit| edit.span == (bogus_start..bogus_start + 4).into())
                })
        }),
        "expected UndefinedField fix span pointing at `valu`; got: {:#?}",
        bogus_out.errors
    );

    let ctx_bogus_src =
        "enum Plain { First; Second { value: i64; } }\nfn bad() -> Plain { .Second { valu: 1 } }";
    let ctx_bogus_out = check_source(ctx_bogus_src);
    let ctx_bogus_start = ctx_bogus_src.rfind("valu").expect("bogus field");
    assert!(
        ctx_bogus_out.errors.iter().any(|e| {
            e.kind == TypeErrorKind::UndefinedField
                && e.fixes.iter().any(|fix| {
                    fix.edits
                        .iter()
                        .any(|edit| edit.span == (ctx_bogus_start..ctx_bogus_start + 4).into())
                })
        }),
        "expected UndefinedField fix span pointing at `valu` in context variant; got: {:#?}",
        ctx_bogus_out.errors
    );

    let ctx_ok_src =
        "enum Plain { First; Second { value: i64; } }\nfn ok() -> Plain { .Second { value: 1 } }";
    let ctx_ok_out = check_source(ctx_ok_src);
    assert!(ctx_ok_out.errors.is_empty(), "{:#?}", ctx_ok_out.errors);
    // The variant's name, without its `.`, carries the identity.
    let second_start = ctx_ok_src.find(".Second").expect("second variant") + 1;
    assert!(
        matches!(
            ctx_ok_out.resolutions.get(&SpanKey::in_module(
                &(second_start..second_start + "Second".len()),
                0
            )),
            Some(super::super::scope::Resolution::Variant(_, 1))
        ),
        "expected true variant ordinal `1` on `.Second`; resolutions: {:#?}",
        ctx_ok_out.resolutions
    );
}

#[test]
fn user_import_registers_type_alias_and_publishes_bindings() {
    let module_items = parsed_import_items(
        "pub type PairAlias = LocalPair;\npub type IdAlias = i64;\npub type LocalPair {\n    x: i64;\n}\n",
    );
    let import = make_user_import(
        &["mylib", "aliases"],
        Some(ImportSpec::Names(vec![
            ImportName {
                name: Ident::new("IdAlias"),
                alias: Some(Ident::new("UserId")),
            },
            ImportName {
                name: Ident::new("PairAlias"),
                alias: None,
            },
            ImportName {
                name: Ident::new("LocalPair"),
                alias: None,
            },
        ])),
        module_items,
    );
    let mut items = vec![(Item::Import(import), 0..0)];
    items.extend(parsed_import_items(
        "fn use_aliases(id: UserId, p: PairAlias) -> i64 {\n    id + p.x\n}\n",
    ));
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items,
        module_doc: None,
    });
    assert!(
        output.errors.is_empty(),
        "imported user type aliases must register and expand cleanly: {:#?}",
        output.errors
    );
    let exports = checker
        .module_type_exports
        .get("mylib.aliases")
        .expect("mylib.aliases exports recorded");
    assert!(exports.contains("IdAlias"), "exports: {exports:?}");
    assert!(exports.contains("PairAlias"), "exports: {exports:?}");
    assert_eq!(
        output
            .import_type_name_aliases
            .get(&(None, 0, "UserId".to_string())),
        Some(&"mylib.aliases.IdAlias".to_string())
    );
    assert_eq!(
        checker
            .published_bare_type_owners
            .get(&(None, 0, "UserId".to_string())),
        Some(&std::collections::BTreeSet::from([
            "mylib.aliases.IdAlias".to_string()
        ]))
    );
    assert_eq!(
        checker
            .published_bare_type_owners
            .get(&(None, 0, "PairAlias".to_string())),
        Some(&std::collections::BTreeSet::from([
            "mylib.aliases.PairAlias".to_string()
        ]))
    );
    let sigs = output.sigs();
    let sig = sigs.test_entry("use_aliases").expect("use_aliases sig");
    assert_eq!(sig.params.first().map(|p| &p.ty), Some(&Ty::I64));
    assert!(
        matches!(
            sig.params.get(1).map(|p| &p.ty),
            Some(Ty::Named { head, .. }) if head.receiver_path(&output.defs) == "mylib.aliases.LocalPair"
        ),
        "PairAlias parameter must expand to mylib.aliases.LocalPair, got {:?}",
        sig.params
    );
    assert_eq!(
        checker
            .unqualified_to_module
            .get(&(None, 0, "UserId".to_string())),
        Some(&"mylib.aliases".to_string())
    );
    assert_eq!(
        checker
            .unqualified_to_module
            .get(&(None, 0, "PairAlias".to_string())),
        Some(&"mylib.aliases".to_string())
    );
}

#[test]
fn user_whole_module_import_records_type_alias_exports() {
    let import = make_user_import(
        &["pkg", "whole_aliases"],
        None,
        parsed_import_items("pub type WholeId = i64;\n"),
    );
    let mut items = vec![(Item::Import(import), 0..0)];
    items.extend(parsed_import_items(
        "fn take_id(id: whole_aliases.WholeId) -> i64 {\n    id\n}\n",
    ));
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items,
        module_doc: None,
    });
    assert!(
        output.errors.is_empty(),
        "qualified imported user type alias must resolve cleanly: {:#?}",
        output.errors
    );
    assert!(checker
        .module_type_exports
        .get("pkg.whole_aliases")
        .is_some_and(|exports| exports.contains("WholeId")));
    assert!(checker
        .module_type_exports
        .get("whole_aliases")
        .is_some_and(|exports| exports.contains("WholeId")));
}

fn flat_file_import(file_path: &str, function: &str) -> ImportDecl {
    let source = std::path::PathBuf::from(file_path);
    ImportDecl {
        path: hew_parser::ast::Path::from_spellings(&[]),
        spec: None,
        selection_trailing_comma: false,
        module_alias: None,
        file_path: Some(file_path.to_string()),
        resolved_items: Some(
            vec![(Item::Function(make_pub_fn(function, vec![], None)), 0..5)].into(),
        ),
        resolved_item_source_paths: vec![source.clone()],
        resolved_source_paths: vec![source],
    }
}

#[test]
fn flat_file_imports_that_share_a_stem_sit_side_by_side() {
    // Both files publish their items bare; neither claims `base64.` alone.
    let output = check_items(vec![
        (
            Item::Import(flat_file_import("app/base64.hew", "encode")),
            0..20,
        ),
        (
            Item::Import(flat_file_import("vendor/base64.hew", "decode")),
            30..50,
        ),
    ]);
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ImportBindingCollision),
        "same-stem files are distinct and both usable: {:?}",
        output.errors
    );
}

#[test]
fn flat_file_import_stem_collides_with_a_module_qualifier() {
    // `import "app/base64.hew";` answers to `base64.`, and so does an aliased
    // file import bound to `base64`, so `base64.name` would be ambiguous.
    let mut aliased = flat_file_import("vendor/codec.hew", "decode");
    aliased.module_alias = Some(hew_parser::ast::Ident::new("base64"));
    let output = check_items(vec![
        (Item::Import(aliased), 0..20),
        (
            Item::Import(flat_file_import("app/base64.hew", "encode")),
            30..50,
        ),
    ]);
    let error = output
        .errors
        .iter()
        .find(|e| e.kind == TypeErrorKind::ImportBindingCollision)
        .expect("a file stem must not silently take over a module qualifier");
    assert!(
        error.message.contains("`base64`"),
        "the collision names the shared qualifier: {error:?}"
    );
    assert_eq!(error.span, 30..50, "the later import is the one refused");
}

#[test]
fn flat_file_import_with_an_item_named_like_its_stem_is_one_binding() {
    let output = check_items(vec![(
        Item::Import(flat_file_import("lib/greet.hew", "greet")),
        0..20,
    )]);
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ImportBindingCollision),
        "a file's own item named like the file is not a second claim: {:?}",
        output.errors
    );
}
