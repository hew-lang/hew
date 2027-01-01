use super::*;

#[test]
fn goto_def_receive_method() {
    let source = "actor Counter {\n    let count: i32;\n    receive fn increment(n: i32) {\n        count = count + n;\n    }\n}\n\nfn main() {\n    let c = spawn Counter { count: 0 };\n    c.increment(1);\n}\n";
    let parse_result = hew_parser::parse(source);
    let lo = compute_line_offsets(source);
    let call_offset = source.rfind("increment").unwrap();
    let word = word_at_offset(source, call_offset).unwrap();
    // word_at_offset returns the dot-qualified form "c.increment"
    assert_eq!(word, "c.increment");
    // find_definition_in_ast doesn't find the full dot-qualified name...
    assert!(find_definition_in_ast(source, &lo, &parse_result, &word).is_none());
    // ...but the method part alone finds the receive method definition.
    let method = hew_types::short_name(&word);
    let found = find_definition_in_ast(source, &lo, &parse_result, method);
    assert!(found.is_some(), "should find receive method definition");
}

#[test]
fn goto_def_resolves_checked_local_binding() {
    let source = "fn main() {\n    let result = 41;\n    result + 1\n}";
    let doc = make_typed_doc(source);
    let offset = source.rfind("result + 1").unwrap();
    let word = word_at_offset(source, offset).unwrap();

    assert!(find_definition_in_ast(source, &doc.line_offsets, &doc.parse_result, &word).is_none());

    let uri = make_test_uri("/identity-local.hew");
    let range =
        super::super::navigation::identity_definition_location(&uri, &doc, offset, &DashMap::new())
            .expect("checker should resolve local binding")
            .range;
    let expected_start = source.find("let result").unwrap() + 4;
    let expected = offset_range_to_lsp(
        source,
        &doc.line_offsets,
        expected_start,
        expected_start + "result".len(),
    );
    assert_eq!(range, expected);
}

#[test]
fn goto_def_resolves_checked_struct_field_access() {
    let source =
        "type Point {\n    x: i32;\n    y: i32;\n}\n\nfn main() {\n    let p = Point { x: 1, y: 2 };\n    p.x\n}\n";
    let doc = make_typed_doc(source);
    let offset = source.rfind("p.x").unwrap() + 2;
    let word = word_at_offset(source, offset).unwrap();

    assert_eq!(word, "p.x");
    assert!(find_definition_in_ast(source, &doc.line_offsets, &doc.parse_result, &word).is_none());

    let uri = make_test_uri("/identity-field.hew");
    let range =
        super::super::navigation::identity_definition_location(&uri, &doc, offset, &DashMap::new())
            .expect("checker should resolve field access")
            .range;
    let expected_start = source.find("x: i32").unwrap();
    let expected = offset_range_to_lsp(
        source,
        &doc.line_offsets,
        expected_start,
        expected_start + "x".len(),
    );
    assert_eq!(range, expected);
}

#[test]
fn checked_field_navigation_and_references_keep_nominal_owners_distinct() {
    let source = "type A {\n    x: i64;\n}\n\ntype B {\n    x: i64;\n}\n\nfn main() {\n    let a = A { x: 1 };\n    let b = B { x: 2 };\n    println(a.x);\n    println(b.x);\n}\n";
    let doc = make_typed_doc(source);
    let uri = make_test_uri("/identity-fields.hew");
    let a_use = source.find("a.x").unwrap() + 2;
    let b_use = source.find("b.x").unwrap() + 2;
    let expected_b = source.find("type B {\n    x:").unwrap() + "type B {\n    ".len();
    let location =
        super::super::navigation::identity_definition_location(&uri, &doc, b_use, &DashMap::new())
            .expect("B.x must resolve through checker identity");
    assert_eq!(location.uri, uri);
    assert_eq!(
        location.range,
        offset_range_to_lsp(source, &doc.line_offsets, expected_b, expected_b + 1)
    );
    let at_declaration = super::super::navigation::identity_definition_location(
        &uri,
        &doc,
        expected_b,
        &DashMap::new(),
    )
    .expect("B.x declaration keeps its checker owner");
    assert_eq!(at_declaration, location);
    let refs = super::super::navigation::identity_reference_locations(
        &uri,
        &doc,
        b_use,
        true,
        &DashMap::new(),
    )
    .expect("checked B.x references");
    assert!(refs.iter().any(|site| site.range == location.range));
    assert!(
        refs.iter()
            .any(|site| site.range
                == offset_range_to_lsp(source, &doc.line_offsets, b_use, b_use + 1))
    );
    assert!(
        !refs
            .iter()
            .any(|site| site.range
                == offset_range_to_lsp(source, &doc.line_offsets, a_use, a_use + 1))
    );
}

#[test]
fn checked_var_navigation_uses_only_the_name_token() {
    let source = "fn main() { var value = 1; println(value); }";
    let doc = make_typed_doc(source);
    let uri = make_test_uri("/identity-var.hew");
    let declared = source.find("var value").unwrap() + 4;
    let used = source.rfind("value").unwrap();
    let expected = offset_range_to_lsp(source, &doc.line_offsets, declared, declared + 5);
    for offset in [declared, used] {
        let location = super::super::navigation::identity_definition_location(
            &uri,
            &doc,
            offset,
            &DashMap::new(),
        )
        .expect("var binding should resolve to its name token");
        assert_eq!(location.range, expected);
        let refs = super::super::navigation::identity_reference_locations(
            &uri,
            &doc,
            offset,
            true,
            &DashMap::new(),
        )
        .expect("var references should use token spans");
        assert_eq!(refs.len(), 2);
        assert!(refs
            .iter()
            .all(|reference| reference.range.end.character - reference.range.start.character == 5));
    }
    let initializer = source.find("= 1").unwrap() + 2;
    assert!(
        super::super::navigation::identity_definition_location(
            &uri,
            &doc,
            initializer,
            &DashMap::new(),
        )
        .is_none(),
        "initializer is not the var binder"
    );
}

#[test]
fn checked_method_navigation_selects_second_impl() {
    let source = "type A {\n    x: i64;\n}\n\nimpl A {\n    fn get(self) -> i64 {\n        self.x\n    }\n}\n\ntype B {\n    x: i64;\n}\n\nimpl B {\n    fn get(self) -> i64 {\n        self.x\n    }\n}\n\nfn main() {\n    let b = B { x: 2 };\n    println(b.get());\n}\n";
    let doc = make_typed_doc(source);
    let uri = make_test_uri("/identity-methods.hew");
    let call = source.rfind("b.get").unwrap() + 2;
    let expected = source.rfind("fn get").unwrap() + 3;
    let location =
        super::super::navigation::identity_definition_location(&uri, &doc, call, &DashMap::new())
            .expect("B.get must resolve through checker identity");
    assert_eq!(
        location.range,
        offset_range_to_lsp(source, &doc.line_offsets, expected, expected + 3)
    );
}

#[test]
fn checked_trait_bound_call_navigates_to_trait_method() {
    let source = include_str!("../../../tests/fixtures/v05_trait_bounds.hew");
    let doc = make_typed_doc(source);
    let uri = make_test_uri("/identity-trait-bound.hew");
    let call = source.find("item.describe()").unwrap() + "item.".len();
    let declared = source.find("fn describe(self) -> string;").unwrap() + "fn ".len();
    let location =
        super::super::navigation::identity_definition_location(&uri, &doc, call, &DashMap::new())
            .expect("bounded call should resolve to its trait method");
    assert_eq!(
        location.range,
        offset_range_to_lsp(
            source,
            &doc.line_offsets,
            declared,
            declared + "describe".len()
        )
    );
}

#[test]
fn checked_imported_type_navigation_uses_its_source_module() {
    let main_source =
        "import ma;\nimport mb;\nfn main() { let shape = ma.Shape { x: 1 }; println(shape.x); }";
    let imported_source = "pub type Shape {\n    x: i64;\n}\n";
    let other_source = "pub type Shape {\n    x: bool;\n}\n";
    let main_uri = make_test_uri("/fake/identity/main.hew");
    let imported_uri = make_test_uri("/fake/identity/ma.hew");
    let other_uri = make_test_uri("/fake/identity/mb.hew");
    let documents = DashMap::new();
    documents.insert(imported_uri.clone(), make_doc(imported_source));
    documents.insert(other_uri.clone(), make_doc(other_source));
    let doc = analyze_document(&main_uri, main_source, &documents, &[]);
    let errors = published_errors(&doc, &main_uri);
    assert!(errors.is_empty(), "imported type should check: {errors:?}");
    let offset = main_source.find("ma.Shape").unwrap() + 3;
    let location =
        super::super::navigation::identity_definition_location(&main_uri, &doc, offset, &documents)
            .expect("ma.Shape must resolve through checker identity");
    let expected = imported_source.find("Shape").unwrap();
    assert_eq!(location.uri, imported_uri);
    assert_eq!(
        location.range,
        offset_range_to_lsp(
            imported_source,
            &compute_line_offsets(imported_source),
            expected,
            expected + 5
        )
    );
    let field_use = main_source.find("shape.x").unwrap() + "shape.".len();
    let refs = super::super::navigation::identity_reference_locations(
        &main_uri, &doc, field_use, true, &documents,
    )
    .expect("imported field references should be checker-owned");
    let field_decl = imported_source.find("x:").unwrap();
    assert!(refs.iter().any(|reference| reference.uri == imported_uri
        && reference.range
            == offset_range_to_lsp(
                imported_source,
                &compute_line_offsets(imported_source),
                field_decl,
                field_decl + 1
            )));
    assert!(refs.iter().any(|reference| reference.uri == main_uri
        && reference.range
            == offset_range_to_lsp(main_source, &doc.line_offsets, field_use, field_use + 1)));
    assert!(!refs.iter().any(|reference| reference.uri == other_uri));
}

#[test]
fn goto_def_resolves_nominal_type_name_to_declaration_span() {
    let source =
        "type Point {\n    x: i64;\n    y: i64;\n}\n\nfn origin() -> Point {\n    Point { x: 0, y: 0 }\n}\n";
    let doc = make_typed_doc(source);
    let offset = source.find("-> Point").unwrap() + "-> ".len();

    let uri = make_test_uri("/identity-nominal.hew");
    let range =
        super::super::navigation::identity_definition_location(&uri, &doc, offset, &DashMap::new())
            .expect("checker should resolve nominal type use")
            .range;
    let start = source.find("Point").unwrap();
    let expected = offset_range_to_lsp(source, &doc.line_offsets, start, start + "Point".len());
    assert_eq!(range, expected);
}

#[test]
fn goto_def_resolves_checked_param() {
    let source = "fn add(value: i32) -> i32 {\n    value + 1\n}";
    let doc = make_typed_doc(source);
    let offset = source.rfind("value + 1").unwrap();
    let word = word_at_offset(source, offset).unwrap();

    assert!(find_definition_in_ast(source, &doc.line_offsets, &doc.parse_result, &word).is_none());

    let uri = make_test_uri("/identity-param.hew");
    let range =
        super::super::navigation::identity_definition_location(&uri, &doc, offset, &DashMap::new())
            .expect("checker should resolve parameter")
            .range;
    let expected_start = source.find("value: i32").unwrap();
    let expected = offset_range_to_lsp(
        source,
        &doc.line_offsets,
        expected_start,
        expected_start + "value".len(),
    );
    assert_eq!(range, expected);
}

#[test]
fn find_definition_includes_extern_functions_and_associated_types() {
    let source =
        "extern \"C\" { fn c_abs(x: i32) -> i32; }\ntrait Iter { type Item; fn next() -> i32; }";
    let parse_result = hew_parser::parse(source);
    let lo = compute_line_offsets(source);
    assert!(
        parse_result.errors.is_empty(),
        "parse errors: {:?}",
        parse_result.errors
    );
    assert!(find_definition_in_ast(source, &lo, &parse_result, "c_abs").is_some());
    assert!(find_definition_in_ast(source, &lo, &parse_result, "Item").is_some());
}

#[test]
fn find_refs_scope_aware_separates_same_name_locals() {
    let source = "fn foo(x: i64) { println(x); }\nfn bar(x: i64) { println(x); }";
    let parse_result = hew_parser::parse(source);
    // Cursor on `x` in foo's println(x) — should only find refs in foo scope
    let foo_x_offset = source.find("println(x").unwrap() + 9;
    let result = hew_analysis::references::find_all_references(source, &parse_result, foo_x_offset);
    assert!(result.is_some());
    let (name, spans) = result.unwrap();
    assert_eq!(name, "x");
    // Should only find x usages within foo, not bar
    // foo has: `println(x)` — 1 usage reference (no param decl span in AST)
    assert_eq!(spans.len(), 1, "expected 1 ref in foo, got {}", spans.len());
}

#[test]
fn find_refs_top_level_finds_all() {
    let source = "fn helper() -> i64 { 42 }\nfn main() { helper(); }";
    let parse_result = hew_parser::parse(source);
    // Cursor on `helper` in main's call
    let call_offset = source.rfind("helper").unwrap();
    let result = hew_analysis::references::find_all_references(source, &parse_result, call_offset);
    assert!(result.is_some());
    let (name, spans) = result.unwrap();
    assert_eq!(name, "helper");
    // Should find the call in main (top-level name = global search)
    assert!(!spans.is_empty(), "expected refs for helper");
}

// ── count_all_references tests ──────────────────────────────────

#[test]
fn count_all_references_basic() {
    let source = "fn helper() -> i32 { 42 }\nfn main() { helper() }";
    let parse_result = hew_parser::parse(source);
    let counts = count_all_references(&parse_result);
    let helper_count = counts.get("helper").copied().unwrap_or(0);
    assert!(
        helper_count >= 1,
        "expected at least 1 reference to 'helper', got {helper_count}"
    );
}

#[test]
fn cross_file_references_include_named_importer_and_imported_open_document() {
    let main_source =
        "import util.{ greet };\nfn first() -> i32 { greet() }\nfn second() -> i32 { greet() }";
    let util_source = "pub fn greet() -> i32 { 1 }\nfn wrapper() -> i32 { greet() }";

    let main_uri = make_test_uri("/project/main.hew");
    let util_uri = make_test_uri("/project/util.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("greet").unwrap();
    let locations = build_reference_locations(&util_uri, &util_doc, offset, true, &documents);

    assert_eq!(
        locations.len(),
        5,
        "expected importer + imported references"
    );
    assert_eq!(
        locations
            .iter()
            .filter(|location| location.uri == main_uri)
            .count(),
        3,
        "expected import site plus two main.hew call sites"
    );
    assert_eq!(
        locations
            .iter()
            .filter(|location| location.uri == util_uri)
            .count(),
        2,
        "expected greet definition plus wrapper() call in util.hew"
    );
}

#[test]
fn cross_file_references_from_named_import_usage_include_imported_open_document() {
    let main_source =
        "import util.{ greet };\nfn first() -> i32 { greet() }\nfn second() -> i32 { greet() }";
    let util_source = "pub fn greet() -> i32 { 1 }\nfn wrapper() -> i32 { greet() }";

    let main_uri = make_test_uri("/project/main.hew");
    let util_uri = make_test_uri("/project/util.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(util_uri.clone(), make_doc(util_source));

    let main_doc = documents.get(&main_uri).unwrap();
    let offset = main_source.rfind("greet").unwrap();
    let locations = build_reference_locations(&main_uri, &main_doc, offset, true, &documents);

    assert_eq!(
        locations.len(),
        5,
        "expected importer + imported references"
    );
    assert_eq!(
        locations
            .iter()
            .filter(|location| location.uri == main_uri)
            .count(),
        3,
        "expected import site plus two main.hew call sites"
    );
    assert_eq!(
        locations
            .iter()
            .filter(|location| location.uri == util_uri)
            .count(),
        2,
        "expected greet definition plus wrapper() call in util.hew"
    );
}

#[test]
fn cross_file_references_from_named_import_usage_include_other_open_importers() {
    let main_source = "import util.{ greet };\nfn main() -> i32 { greet() }";
    let helper_source = "import util.{ greet };\nfn helper() -> i32 { greet() }";
    let util_source = "pub fn greet() -> i32 { 1 }\nfn wrapper() -> i32 { greet() }";

    let main_uri = make_test_uri("/project/main.hew");
    let helper_uri = make_test_uri("/project/helper.hew");
    let util_uri = make_test_uri("/project/util.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(helper_uri.clone(), make_doc(helper_source));
    documents.insert(util_uri.clone(), make_doc(util_source));

    let main_doc = documents.get(&main_uri).unwrap();
    let offset = main_source.rfind("greet").unwrap();
    let locations = build_reference_locations(&main_uri, &main_doc, offset, true, &documents);

    assert_eq!(
        locations.len(),
        6,
        "expected both importers plus imported references"
    );
    assert_eq!(
        locations
            .iter()
            .filter(|location| location.uri == main_uri)
            .count(),
        2,
        "expected import site plus usage in main.hew"
    );
    assert_eq!(
        locations
            .iter()
            .filter(|location| location.uri == helper_uri)
            .count(),
        2,
        "expected import site plus usage in helper.hew"
    );
    assert_eq!(
        locations
            .iter()
            .filter(|location| location.uri == util_uri)
            .count(),
        2,
        "expected definition plus wrapper() call in util.hew"
    );
}

#[test]
fn cross_file_references_shadowed_local_usage_stays_local() {
    let main_source = "import util.{ greet };\nfn imported() -> i32 { greet() }\nfn shadowed() -> i32 { let greet = 0; greet }";
    let util_source = "pub fn greet() -> i32 { 1 }\nfn wrapper() -> i32 { greet() }";

    let main_uri = make_test_uri("/project/main.hew");
    let util_uri = make_test_uri("/project/util.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(util_uri.clone(), make_doc(util_source));

    let main_doc = documents.get(&main_uri).unwrap();
    let offset = main_source.rfind("greet").unwrap();
    let locations = build_reference_locations(&main_uri, &main_doc, offset, true, &documents);

    assert!(
        locations.len() >= 2,
        "expected at least the local shadow binding references"
    );
    assert!(
        locations.iter().all(|location| location.uri == main_uri),
        "shadowed local references must stay within main.hew"
    );
}

#[test]
fn cross_file_references_top_level_collision_stays_local() {
    let main_source =
        "import util.{ greet };\nfn greet() -> i32 { 0 }\nfn main() -> i32 { greet() }";
    let util_source = "pub fn greet() -> i32 { 1 }\nfn wrapper() -> i32 { greet() }";

    let main_uri = make_test_uri("/project/main.hew");
    let util_uri = make_test_uri("/project/util.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(util_uri.clone(), make_doc(util_source));

    let main_doc = documents.get(&main_uri).unwrap();
    let offset = main_source.rfind("greet").unwrap();
    let locations = build_reference_locations(&main_uri, &main_doc, offset, true, &documents);

    assert_eq!(
        locations.len(),
        2,
        "expected only the local top-level symbol"
    );
    assert!(locations.iter().all(|location| location.uri == main_uri));
}

#[test]
fn cross_file_goto_named_import_resolves_to_open_document() {
    // `main.hew` imports `Counter` from `counter.hew` (open in the editor).
    let main_source = "import counter.{ Counter };\nfn main() {}";
    let counter_source = "type Counter {\n    value: i32;\n}\n";

    let main_uri = make_test_uri("/project/main.hew");
    let counter_uri = make_test_uri("/project/counter.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(counter_uri.clone(), make_doc(counter_source));

    let imports = collect_imports(main_source);
    let result = find_cross_file_definition(&main_uri, &imports, "Counter", &documents, &[]);

    assert!(result.is_some(), "should resolve Counter to counter.hew");
    let (uri, _range) = result.unwrap();
    assert_eq!(uri, counter_uri, "should point to counter.hew");
}

#[test]
fn goto_definition_handler_named_import_usage_jumps_to_imported_file_not_import_line() {
    // Goes through the `goto_definition` handler, which the helper-level test
    // above bypasses: from a usage of `Counter` in `main()`, the handler must
    // chase the import to the defining file rather than stop at the import.
    let main_source = "import counter.{ Counter };\nfn main() -> Counter { Counter { value: 1 } }";
    let counter_source = "type Counter {\n    value: i32;\n}\n";

    let main_uri = make_test_uri("/project/main.hew");
    let counter_uri = make_test_uri("/project/counter.hew");

    // Build a real `HewLanguageServer` via `tower_lsp::LspService::new`,
    // the same construction path production code uses (`main.rs`). This
    // is the harness-free route the original bug report noted was
    // missing: `Client` has no public constructor of its own, but
    // `LspService::new(init)` hands a real one to `init` and `.inner()`
    // gives back the constructed server for direct, non-async calls into
    // the handler.
    let (service, _socket) = tower_lsp_server::LspService::new(|client| {
        HewLanguageServer::new_with_options(client, Vec::new())
    });
    let server = service.inner();
    server
        .documents
        .insert(main_uri.clone(), make_doc(main_source));
    server
        .documents
        .insert(counter_uri.clone(), make_doc(counter_source));

    // Cursor on the *usage* `Counter` in the return type, not the import.
    let usage_offset = main_source.rfind("-> Counter").unwrap() + "-> ".len();
    let doc = server.documents.get(&main_uri).unwrap();
    let position =
        offset_range_to_lsp(main_source, &doc.line_offsets, usage_offset, usage_offset).start;
    drop(doc);

    let params = GotoDefinitionParams {
        text_document_position_params: tower_lsp_server::ls_types::TextDocumentPositionParams {
            text_document: TextDocumentIdentifier {
                uri: main_uri.clone(),
            },
            position,
        },
        work_done_progress_params: WorkDoneProgressParams::default(),
        partial_result_params: PartialResultParams::default(),
    };

    let response = handlers::navigation::goto_definition(server, &params)
        .expect("goto_definition should resolve the imported Counter usage");
    let GotoDefinitionResponse::Scalar(location) = response else {
        panic!("expected a scalar goto-definition response, got {response:?}");
    };

    assert_eq!(
        location.uri, counter_uri,
        "goto-definition on a named-import usage must jump to the imported \
             file's real definition, not stay on the import statement in the \
             importing file (got uri={:?}, range={:?})",
        location.uri, location.range
    );
}

#[test]
fn cross_file_goto_aliased_import_resolves_by_alias() {
    // `import counter::{ Counter as Cnt }` — cursor on `Cnt` in usage.
    let main_source = "import counter.{ Counter as Cnt };\nfn main() {}";
    let counter_source = "type Counter {\n    value: i32;\n}\n";

    let main_uri = make_test_uri("/project/main.hew");
    let counter_uri = make_test_uri("/project/counter.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(counter_uri.clone(), make_doc(counter_source));

    let imports = collect_imports(main_source);
    // The visible name in the current file is `Cnt` (the alias).
    let result = find_cross_file_definition(&main_uri, &imports, "Cnt", &documents, &[]);

    assert!(result.is_some(), "should resolve alias Cnt to counter.hew");
    let (uri, _range) = result.unwrap();
    assert_eq!(uri, counter_uri, "should point to counter.hew");
}

#[test]
fn selective_self_and_each_selected_type_navigate_to_their_own_module() {
    let main = make_test_uri("/project/main.hew");
    let pool = make_test_uri("/project/pool.hew");
    let portable = make_test_uri("/project/portable.hew");
    let source = "import pool.{self, Job};
import portable.{self, Transform};
fn run(j: Job, t: Transform) { pool.read(j); portable.read(t); }";
    let (service, _socket) = tower_lsp_server::LspService::new(|client| {
        HewLanguageServer::new_with_options(client, Vec::new())
    });
    let server = service.inner();
    server.documents.insert(main.clone(), make_doc(source));
    server.documents.insert(
        pool.clone(),
        make_doc("pub type Job { id: i64; }\npub fn read(j: Job) {}"),
    );
    server.documents.insert(
        portable.clone(),
        make_doc("pub type Transform { factor: i64; }\npub fn read(t: Transform) {}"),
    );
    let offsets = compute_line_offsets(source);
    for (token, target) in [
        ("self, Job", &pool),
        ("self, Transform", &portable),
        ("pool.read", &pool),
        ("portable.read", &portable),
        ("Job,", &pool),
        ("Transform)", &portable),
    ] {
        let at = source.find(token).unwrap();
        let params = GotoDefinitionParams {
            text_document_position_params: tower_lsp_server::ls_types::TextDocumentPositionParams {
                text_document: TextDocumentIdentifier { uri: main.clone() },
                position: offset_range_to_lsp(source, &offsets, at, at).start,
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        };
        let Some(GotoDefinitionResponse::Scalar(location)) =
            handlers::navigation::goto_definition(server, &params)
        else {
            panic!("missing definition for {token}");
        };
        assert_eq!(&location.uri, target, "{token}");
    }
}

#[test]
fn cross_file_goto_absent_name_returns_none() {
    // `NotDefined` is not in counter.hew.
    let main_source = "import counter.{ Counter };\nfn main() {}";
    let counter_source = "type Counter {\n    value: i32;\n}\n";

    let main_uri = make_test_uri("/project/main.hew");
    let counter_uri = make_test_uri("/project/counter.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(counter_uri.clone(), make_doc(counter_source));

    let imports = collect_imports(main_source);
    let result = find_cross_file_definition(&main_uri, &imports, "NotDefined", &documents, &[]);
    assert!(result.is_none(), "should return None for unknown name");
}

#[test]
fn cross_file_goto_name_not_in_explicit_imports_returns_none() {
    // `Bar` is not in the explicit import list even though counter.hew defines it.
    let main_source = "import counter.{ Counter };\nfn main() {}";
    let counter_source = "type Counter {\n    value: i32;\n}\n\ntype Bar {\n    x: i32;\n}\n";

    let main_uri = make_test_uri("/project/main.hew");
    let counter_uri = make_test_uri("/project/counter.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(counter_uri.clone(), make_doc(counter_source));

    let imports = collect_imports(main_source);
    let result = find_cross_file_definition(&main_uri, &imports, "Bar", &documents, &[]);
    assert!(
        result.is_none(),
        "Bar was not imported, should not be found"
    );
}

#[test]
fn cross_file_goto_transitive_import_resolves_one_hop_deeper() {
    let main_source = "import middle.{ Counter };\nfn main() {}";
    let middle_source = "import leaf.{ Counter };\nfn helper() {}";
    let leaf_source = "type Counter {\n    value: i32;\n}\n";

    let main_uri = make_test_uri("/project/main.hew");
    let middle_uri = make_test_uri("/project/middle.hew");
    let leaf_uri = make_test_uri("/project/leaf.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(middle_uri, make_doc(middle_source));
    documents.insert(leaf_uri.clone(), make_doc(leaf_source));

    let imports = collect_imports(main_source);
    let result = find_cross_file_definition(&main_uri, &imports, "Counter", &documents, &[]);

    assert!(
        result.is_some(),
        "transitive import should resolve Counter through middle.hew"
    );
    let (uri, _range) = result.unwrap();
    assert_eq!(uri, leaf_uri, "should point to leaf.hew");
}

#[test]
fn cross_file_goto_transitive_cycle_returns_none() {
    let main_source = "import middle.{ Counter };\nfn main() {}";
    let middle_source = "import main.{ Counter };\nfn helper() {}";

    let main_uri = make_test_uri("/project/main.hew");
    let middle_uri = make_test_uri("/project/middle.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(middle_uri, make_doc(middle_source));

    let imports = collect_imports(main_source);
    let result = find_cross_file_definition(&main_uri, &imports, "Counter", &documents, &[]);

    assert!(
        result.is_none(),
        "cycle should terminate and report no definition"
    );
}

#[test]
fn cross_file_goto_multiple_imports_from_same_file_do_not_leak_seen() {
    let main_source = "import middle.{ Timer };\nimport middle.{ Counter };\nfn main() {}";
    let middle_source = "type Counter {\n    value: i32;\n}\n\ntype Timer {\n    ticks: i32;\n}\n";

    let main_uri = make_test_uri("/project/main.hew");
    let middle_uri = make_test_uri("/project/middle.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    documents.insert(middle_uri.clone(), make_doc(middle_source));

    let imports = collect_imports(main_source);
    let result = find_cross_file_definition(&main_uri, &imports, "Counter", &documents, &[]);

    assert!(
        result.is_some(),
        "later imports from the same file should still be evaluated"
    );
    let (uri, _range) = result.unwrap();
    assert_eq!(uri, middle_uri, "should still point to middle.hew");
}

#[test]
fn cross_file_navigation_and_document_links_propagate_extra_pkg_path() {
    let base = std::env::temp_dir().join(format!(
        "hew-lsp-nav-pkg-path-{}-{:?}",
        std::process::id(),
        std::thread::current().id()
    ));
    let _ = std::fs::remove_dir_all(&base);
    let app_dir = base.join("app");
    let pkg_root = base.join("packages");
    let pkg_dir = pkg_root.join("my_pkg");
    std::fs::create_dir_all(&app_dir).expect("create app dir");
    std::fs::create_dir_all(&pkg_dir).expect("create pkg dir");

    let main_path = app_dir.join("main.hew");
    let pkg_path = pkg_dir.join("my_pkg.hew");
    let main_source = "import my_pkg.{ Widget };\nfn main() {}\n";
    let pkg_source = "pub type Widget {\n    id: i64;\n}\n";
    std::fs::write(&main_path, main_source).expect("write main.hew");
    std::fs::write(&pkg_path, pkg_source).expect("write my_pkg.hew");

    let main_uri = url::Url::from_file_path(&main_path)
        .expect("main file url")
        .as_str()
        .parse::<Url>()
        .expect("lsp url");
    // A closed package source keeps the importer's spelling of their shared
    // ancestors, so a symlinked temporary directory (macOS `/var`) stays as
    // the editor wrote it.
    let expected_uri = url::Url::from_file_path(&pkg_path)
        .expect("pkg file url")
        .as_str()
        .parse::<Url>()
        .expect("lsp url");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(main_uri.clone(), make_doc(main_source));
    let imports = collect_imports(main_source);

    // Without extra_pkg_paths, navigation cannot resolve the out-of-tree package.
    assert!(
        find_cross_file_definition(&main_uri, &imports, "Widget", &documents, &[]).is_none(),
        "out-of-tree package should not resolve without extra_pkg_paths"
    );

    // With extra_pkg_paths, both go-to-definition and document links resolve it.
    let extra_pkg_paths = vec![pkg_root];
    let (resolved_uri, _) =
        find_cross_file_definition(&main_uri, &imports, "Widget", &documents, &extra_pkg_paths)
            .expect("extra_pkg_paths must resolve Widget in my_pkg.hew");
    assert_eq!(resolved_uri, expected_uri);

    let main_doc = documents.get(&main_uri).expect("main doc");
    let links = build_document_links(
        &main_uri,
        &main_doc.source,
        &main_doc.line_offsets,
        &main_doc.parse_result,
        &extra_pkg_paths,
    );
    assert_eq!(links.len(), 1, "expected 1 document link: {links:?}");
    assert_eq!(links[0].target.as_ref(), Some(&expected_uri));

    let _ = std::fs::remove_dir_all(&base);
}

#[tokio::test]
async fn navigation_waits_for_open_and_changed_buffers() {
    use tower_lsp_server::ls_types::{
        DidChangeTextDocumentParams, DidOpenTextDocumentParams, TextDocumentContentChangeEvent,
        TextDocumentItem, VersionedTextDocumentIdentifier,
    };
    let (service, _socket) = tower_lsp_server::LspService::new(|client| {
        HewLanguageServer::new_with_options(client, Vec::new())
    });
    let server = service.inner();
    let uri = make_test_uri("/project/mission.hew");
    let document = TextDocumentIdentifier { uri: uri.clone() };
    let source = "fn decide() {}\nfn main() { /* 🌱 */ decide(); }";
    server
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: uri.clone(),
                language_id: "hew".into(),
                version: 1,
                text: source.into(),
            },
        })
        .await;
    let call = TextDocumentPositionParams {
        text_document: document,
        position: Position::new(1, 22),
    };
    let definition = server
        .goto_definition(GotoDefinitionParams {
            text_document_position_params: call.clone(),
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .unwrap();
    let Some(GotoDefinitionResponse::Scalar(found)) = definition else {
        panic!("first lookup after open: {definition:?}");
    };
    assert_eq!(found.range.start.line, 0);

    server
        .did_change(DidChangeTextDocumentParams {
            text_document: VersionedTextDocumentIdentifier { uri, version: 2 },
            content_changes: vec![TextDocumentContentChangeEvent {
                range: None,
                range_length: None,
                text: format!("\n{source}"),
            }],
        })
        .await;
    let mut call = call;
    call.position.line += 1;
    let locations = server
        .references(ReferenceParams {
            text_document_position: call,
            context: ReferenceContext {
                include_declaration: true,
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .unwrap()
        .expect("references after edit");
    let mut lines: Vec<_> = locations.iter().map(|loc| loc.range.start.line).collect();
    lines.sort_unstable();
    assert_eq!(lines, [1, 2]);
}

#[test]
fn references_include_qualified_calls_and_methods_from_other_files() {
    let root = make_temp_workspace_dir(&[("hew.toml", "")]);
    let write = |name: &str, source: &str| {
        let path = root.join(name);
        std::fs::write(&path, source).unwrap();
        Url::from_checked_file_path(&path).unwrap()
    };
    write(
        "hew.toml",
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    );
    let shapes = "pub fn area(side: i64) -> i64 { side }\n\
                  pub type Box { side: i64; }\n\
                  impl Box { pub fn size(self) -> i64 { area(self.side) } }\n";
    // The local `area` only shares the function's spelling.
    let main = "import app.shapes;\n\
                fn main() { println(shapes.area(2)); }\n\
                fn other() { let area = shapes.Box { side: 3 }; println(area.size()); }\n";
    let shapes_uri = write("shapes.hew", shapes);
    let main_uri = write("main.hew", main);
    let (service, _socket) = tower_lsp_server::LspService::new(|client| {
        HewLanguageServer::new_with_options(client, Vec::new())
    });
    let server = service.inner();
    for (uri, source) in [(&shapes_uri, shapes), (&main_uri, main)] {
        let document = analyze_document(uri, source, &DashMap::new(), &[]);
        server.documents.insert(uri.clone(), document);
    }
    let references = |uri: &Url, line: u32, character: u32| -> Vec<(bool, u32, u32)> {
        handlers::navigation::references(
            server,
            &ReferenceParams {
                text_document_position: TextDocumentPositionParams {
                    text_document: TextDocumentIdentifier { uri: uri.clone() },
                    position: Position::new(line, character),
                },
                work_done_progress_params: WorkDoneProgressParams::default(),
                partial_result_params: PartialResultParams::default(),
                context: ReferenceContext {
                    include_declaration: true,
                },
            },
        )
        .unwrap_or_default()
        .into_iter()
        .map(|found| {
            (
                found.uri == main_uri,
                found.range.start.line,
                found.range.start.character,
            )
        })
        .collect()
    };
    let sorted = |mut found: Vec<(bool, u32, u32)>| {
        found.sort_unstable();
        found
    };
    let area = vec![(false, 0, 7), (false, 2, 38), (true, 1, 27)];
    assert_eq!(sorted(references(&shapes_uri, 0, 7)), area);
    assert_eq!(sorted(references(&main_uri, 1, 27)), area);
    let size = vec![(false, 2, 18), (true, 2, 61)];
    assert_eq!(sorted(references(&shapes_uri, 2, 18)), size);
    assert_eq!(sorted(references(&main_uri, 2, 61)), size);
}

/// Only shapes.hew is open: the answers in the other files come from disk.
#[tokio::test(flavor = "multi_thread")]
async fn references_reach_files_that_are_not_open() {
    check_references_in_closed_files(
        Path::to_path_buf,
        "impl Sized for Box { fn size(self) -> i64 { self.side } }",
        &[15],
    )
    .await;
}

/// An empty impl uses the type's own method, so the trait's method and its
/// calls belong with that one.
#[tokio::test(flavor = "multi_thread")]
async fn references_follow_an_own_method_that_an_impl_uses() {
    check_references_in_closed_files(
        Path::to_path_buf,
        "impl Box { pub fn size(self) -> i64 { self.side } } impl Sized for Box {}",
        &[5, 67],
    )
    .await;
}

/// The editor and the disk then disagree on where each file is.
#[cfg(unix)]
#[tokio::test(flavor = "multi_thread")]
async fn references_reach_closed_files_of_a_project_behind_a_link() {
    check_references_in_closed_files(
        |root| {
            let link = root.with_extension("link");
            std::os::unix::fs::symlink(root, &link).unwrap();
            link
        },
        "impl Sized for Box { fn size(self) -> i64 { self.side } }",
        &[15],
    )
    .await;
}

const CLOSED_MANIFEST: &str =
    "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n";
const CLOSED_MAIN: &str = "import app.shapes.{self, Sized};\n\
    type Crate { size: i64; }\n\
    fn main() { println(shapes.Box { side: 3 }.size()); }\n\
    fn any<T: Sized>(it: T) -> i64 { it.size() + Crate { size: 1 }.size }\n";
const CLOSED_TEST: &str = "#[test]\nfn sizes() { assert(Box { side: 2 }.size() == 2); }\n";

/// `method` declares `Box.size` on one line, naming `Box` in these columns.
/// The editor opens the workspace at the path that `spell` makes of its root.
async fn check_references_in_closed_files(
    spell: fn(&Path) -> PathBuf,
    method: &str,
    boxes: &[u32],
) {
    use tower_lsp_server::ls_types::TextDocumentItem;

    let saved = &format!(
        "pub type Box {{ side: i64; }}\n\
         pub trait Sized {{ fn size(self) -> i64; }}\n\
         {method}\n"
    );
    let size = u32::try_from(method.find("size").unwrap()).unwrap();
    let root = spell(&make_temp_workspace_dir(&[
        ("hew.toml", CLOSED_MANIFEST),
        ("shapes.hew", saved),
        ("main.hew", CLOSED_MAIN),
        ("shapes_test.hew", CLOSED_TEST),
    ]));
    let uri = Url::from_checked_file_path(root.join("shapes.hew")).unwrap();
    let (service, _socket) = tower_lsp_server::LspService::new(|client| {
        HewLanguageServer::new_with_options(client, Vec::new())
    });
    let server = service.inner();
    *server.workspace_roots.write().unwrap() = vec![root.clone()];
    // The unsaved line moves every declaration down by one.
    let edited = format!("// Not saved yet.\n{saved}");
    server
        .did_open(DidOpenTextDocumentParams {
            text_document: TextDocumentItem {
                uri: uri.clone(),
                language_id: "hew".into(),
                version: 1,
                text: edited.clone(),
            },
        })
        .await;
    let references = async |at: &str, include_declaration: bool| {
        let offset = edited.find(at).unwrap();
        let mut found: Vec<_> = server
            .references(ReferenceParams {
                text_document_position: TextDocumentPositionParams {
                    text_document: TextDocumentIdentifier { uri: uri.clone() },
                    position: offset_range_to_lsp(
                        &edited,
                        &compute_line_offsets(&edited),
                        offset,
                        offset,
                    )
                    .start,
                },
                work_done_progress_params: WorkDoneProgressParams::default(),
                partial_result_params: PartialResultParams::default(),
                context: ReferenceContext {
                    include_declaration,
                },
            })
            .await
            .unwrap()
            .unwrap_or_default()
            .into_iter()
            .map(|found| {
                let file = found.uri.to_checked_file_path().unwrap();
                assert!(file.starts_with(&root), "{}", file.display());
                (
                    file.file_stem().unwrap().to_str().unwrap().to_string(),
                    found.range.start.line,
                    found.range.start.character,
                )
            })
            .collect();
        found.sort();
        found
    };
    let place = |file: &str, line, character| (file.to_string(), line, character);

    let uses = [
        place("main", 2, 43),
        place("main", 3, 36),
        place("shapes_test", 1, 36),
    ];
    // A trait's method comes with what implements it and with every call.
    let mut slot = uses.to_vec();
    slot.extend([place("shapes", 2, 21), place("shapes", 3, size)]);
    slot.sort();
    assert_eq!(references("size(self) -> i64;", true).await, slot);
    assert_eq!(references("size(self) -> i64;", false).await, uses);
    // The implementation is one of the methods a generic call can reach.
    assert_eq!(
        references("size(self) -> i64 {", true).await,
        [
            place("main", 2, 43),
            place("shapes", 3, size),
            place("shapes_test", 1, 36)
        ]
    );
    let mut uses = vec![
        place("main", 2, 27),
        place("shapes", 1, 9),
        place("shapes_test", 1, 20),
    ];
    uses.extend(boxes.iter().map(|column| place("shapes", 3, *column)));
    uses.sort();
    assert_eq!(references("Box", true).await, uses);
    assert_eq!(server.documents.len(), 1, "closed files stay closed");
}

#[tokio::test(flavor = "multi_thread")]
async fn rename_leaves_no_uses_behind() {
    check_rename_leaves_no_uses(|root| root).await;
}

/// The editor names files below the link; the compiler resolves them.
#[cfg(unix)]
#[tokio::test(flavor = "multi_thread")]
async fn rename_in_a_linked_workspace_leaves_no_uses() {
    check_rename_leaves_no_uses(|root| {
        let link = root.with_extension("link");
        std::os::unix::fs::symlink(&root, &link).unwrap();
        link
    })
    .await;
}

async fn check_rename_leaves_no_uses(
    open_as: impl FnOnce(std::path::PathBuf) -> std::path::PathBuf,
) {
    use tower_lsp_server::ls_types::TextDocumentItem;

    let shapes = "pub type Box { side: i64; }\n\
                  impl Box { pub fn size(self) -> i64 { self.side } }\n\
                  pub trait Shown { fn show(self) -> i64; }\n\
                  impl Shown for Box { fn show(self) -> i64 { 1 } }\n\
                  pub type Private { depth: i64; }\n\
                  impl Private { fn deep(self) -> i64 { self.depth } }\n\
                  fn inner(p: Private) -> i64 { p.deep() }\n";
    let main = "import app.shapes;\n\
                fn main() { let b = shapes.Box { side: 3 }; println(b.size()); }\n\
                fn other() { let deep = 1; println(deep); }\n";
    let root = make_temp_workspace_dir(&[
        (
            "hew.toml",
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
        ),
        ("shapes.hew", shapes),
        ("main.hew", main),
    ]);
    let root = open_as(root);
    let shapes_uri = Url::from_checked_file_path(root.join("shapes.hew")).unwrap();
    let main_uri = Url::from_checked_file_path(root.join("main.hew")).unwrap();
    let (service, _socket) = tower_lsp_server::LspService::new(|client| {
        HewLanguageServer::new_with_options(client, Vec::new())
    });
    let server = service.inner();
    *server.workspace_roots.write().unwrap() = vec![root];
    let rename = async |uri: &Url, text: &str, at: &str| {
        let offset = text.find(at).unwrap();
        server
            .did_open(DidOpenTextDocumentParams {
                text_document: TextDocumentItem {
                    uri: uri.clone(),
                    language_id: "hew".into(),
                    version: 1,
                    text: text.into(),
                },
            })
            .await;
        server
            .rename(RenameParams {
                text_document_position: TextDocumentPositionParams {
                    text_document: TextDocumentIdentifier { uri: uri.clone() },
                    position: offset_range_to_lsp(
                        text,
                        &compute_line_offsets(text),
                        offset,
                        offset,
                    )
                    .start,
                },
                new_name: "renamed".into(),
                work_done_progress_params: WorkDoneProgressParams::default(),
            })
            .await
    };

    // main.hew is closed for the first requests.
    for (at, in_shapes, in_main) in [
        ("Box", 3, 1),
        ("side", 2, 1),
        ("size", 1, 1),
        ("show", 2, 0),
    ] {
        let edit = rename(&shapes_uri, shapes, at).await.unwrap().unwrap();
        let changes = edit.changes.unwrap();
        assert_eq!(changes[&shapes_uri].len(), in_shapes, "{at}");
        assert_eq!(changes.get(&main_uri).map_or(0, Vec::len), in_main, "{at}");
    }
    // The local `deep` in main.hew is another name.
    let edit = rename(&shapes_uri, shapes, "deep").await.unwrap().unwrap();
    let changes = edit.changes.unwrap();
    assert_eq!(changes.len(), 1);
    assert_eq!(changes[&shapes_uri].len(), 2);

    // A use takes its declaration along.
    let edit = rename(&main_uri, main, "size").await.unwrap().unwrap();
    assert_eq!(edit.changes.unwrap().len(), 2);
}

#[test]
fn an_unnamed_field_is_defined_where_its_type_stands() {
    let source = "type Span(i64, string);\nfn main() { let s = Span(1, \"a\"); println(s.1); }\n";
    let doc = make_typed_doc(source);
    let uri = make_test_uri("/unnamed-field.hew");
    let offset = source.find("s.1").unwrap() + 2;
    let range =
        super::super::navigation::identity_definition_location(&uri, &doc, offset, &DashMap::new())
            .expect("a position resolves to its declaration")
            .range;
    let declared = source.find("string").unwrap();
    assert_eq!(
        range,
        offset_range_to_lsp(
            source,
            &doc.line_offsets,
            declared,
            declared + "string".len()
        )
    );
}
