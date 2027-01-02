use hew_compile::display_path;

use super::*;

// ── Code lens tests ─────────────────────────────────────────────

fn request_lenses(server: &HewLanguageServer, uri: Url) -> Vec<CodeLens> {
    handlers::workspace::code_lens(
        server,
        &CodeLensParams {
            text_document: TextDocumentIdentifier { uri },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        },
    )
    .unwrap_or_default()
}

#[test]
fn reference_lenses_skip_implicit_calls() {
    let source = r"fn main() { helper(); }
#[test]
#[ignore]
fn checks() {}
#[bench]
fn measure(b: bench.Bencher) {}
fn helper() {}
fn unused() {}
actor Clock {
    #[on(start)]
    fn boot() {}
    #[every(1s)]
    receive fn tick() {}
    receive fn read() {}
}
";
    let uri = make_test_uri("/sample.hew");
    let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
    let server = service.inner();
    let doc = make_doc(source);
    assert!(
        doc.parse_result.errors.is_empty(),
        "{:?}",
        doc.parse_result.errors
    );
    server.documents.insert(uri.clone(), doc);
    let lenses = request_lenses(server, uri);
    let mut references = Vec::new();
    let mut runs = Vec::new();
    for lens in lenses {
        let command = lens.command.unwrap();
        if command.command == RUN_TEST_COMMAND {
            runs.push(extract_run_test_name(&command.arguments.unwrap()).unwrap());
        } else {
            let count = command
                .title
                .split_whitespace()
                .next()
                .unwrap()
                .parse::<usize>()
                .unwrap();
            references.push((lens.range.start.line, count));
        }
    }
    assert_eq!(runs.len(), 2);
    assert!(runs[0].ends_with("sample.hew"));
    assert_eq!(runs[1], format!("{}::checks", runs[0]));
    // The called and unused helpers, the actor and its ordinary handler.
    references.sort_unstable();
    assert_eq!(references, [(6, 1), (7, 0), (8, 0), (13, 0)]);
}

#[test]
fn failed_test_event_uses_fault_site_operands_and_seed_lens() {
    let source = "#[test]\nfn fails() { assert(1 == 2); }\n";
    let dir = TestDir::new("fault-site");
    let file = dir.path().canonicalize().unwrap().join("sample.hew");
    let uri = Url::from_checked_file_path(&file).unwrap();
    let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
    let server = service.inner();
    server.documents.insert(uri.clone(), make_doc(source));
    let event = json!({
        "event": "test_finished",
        "selector": format!("{}::fails", display_path(&file)),
        "outcome": "failed",
        "kind": "assertion",
        "message": "assertion failed",
        "report": {
            "site": { "file": file.file_name().unwrap().to_str().unwrap(), "line": 2, "col": 14 },
            "seed": "18446744073709551615",
            "assertion": { "operator": "==", "left": "1", "right": "2" }
        }
    });
    let failure = TestFailureBatch::default()
        .failure_from_event(&event, &server.documents)
        .expect("test failure diagnostic");
    assert_eq!(failure.uri, uri);
    assert_eq!(failure.diagnostic.range.start.line, 1);
    assert_eq!(failure.diagnostic.range.start.character, 13);
    assert_eq!(failure.diagnostic.source.as_deref(), Some("hew test"));
    assert!(failure.diagnostic.message.contains("left: 1\nright: 2"));
    assert_eq!(failure.seed.as_deref(), Some("18446744073709551615"));

    server
        .test_seeds
        .insert(failure.selector, failure.seed.unwrap());
    let lenses = request_lenses(server, uri);
    assert_eq!(lenses.len(), 3);
    assert!(lenses
        .iter()
        .all(|lens| lens.command.as_ref().unwrap().command == RUN_TEST_COMMAND));
    assert!(lenses.iter().any(|lens| {
        let args = lens.command.as_ref().unwrap().arguments.as_ref().unwrap();
        args[0]["seed"] == "18446744073709551615"
    }));
}

#[cfg(unix)]
#[test]
fn workspace_index_finds_unsaved_files_under_an_aliased_missing_root() {
    let dir = TestDir::new("unsaved-workspace");
    let alias = dir.path().join("editor");
    std::os::unix::fs::symlink(dir.path(), &alias).unwrap();
    let root = alias.join("new-project");
    let uri = Url::from_checked_file_path(root.join("main.hew")).unwrap();
    let index = WorkspaceIndex::new();
    index.upsert_open_document(&uri, "fn helper() {}\n", std::slice::from_ref(&uri));

    let (definition, _) = index
        .find_definition_in_root(
            &root,
            "helper",
            &HashSet::default(),
            std::slice::from_ref(&uri),
        )
        .expect("an unsaved definition under the editor’s workspace root");
    assert_eq!(definition, uri);
}

#[test]
fn test_inventory_uses_open_document_and_exact_identity() {
    let temp = std::fs::canonicalize(std::env::temp_dir()).unwrap();
    let root = temp.join("hew-lsp-inventory-project");
    let file = root.join("cart_test.hew");
    let uri = Url::from_checked_file_path(&file).unwrap();
    let documents = DashMap::new();
    documents.insert(uri.clone(), make_doc("#[test]\nfn totals() {}\n"));
    let entries = test_inventory(&documents, &[root], Some(&uri));
    assert_eq!(entries.len(), 1);
    assert_eq!(entries[0]["identity"], "cart_test.hew::totals");
    assert_eq!(
        entries[0]["selector"],
        format!("{}::totals", display_path(&file))
    );
    assert_eq!(entries[0]["uri"], uri.as_str());
    assert_eq!(entries[0]["ignored"], false);
}

#[test]
fn test_inventory_keeps_same_named_tests_in_two_roots_distinct() {
    let temp = std::fs::canonicalize(std::env::temp_dir()).unwrap();
    let first_root = temp.join("hew-lsp-inventory-first");
    let second_root = temp.join("hew-lsp-inventory-second");
    let first_file = first_root.join("cart_test.hew");
    let second_file = second_root.join("cart_test.hew");
    let first = Url::from_checked_file_path(&first_file).unwrap();
    let second = Url::from_checked_file_path(&second_file).unwrap();
    let documents = DashMap::new();
    documents.insert(first.clone(), make_doc("#[test]\nfn totals() {}\n"));
    documents.insert(second.clone(), make_doc("#[test]\nfn totals() {}\n"));
    let roots = [first_root, second_root];
    let left = test_inventory(&documents, &roots, Some(&first));
    let right = test_inventory(&documents, &roots, Some(&second));
    assert_eq!(
        left[0]["selector"],
        format!("{}::totals", display_path(&first_file))
    );
    assert_eq!(
        right[0]["selector"],
        format!("{}::totals", display_path(&second_file))
    );
    assert_ne!(left[0]["selector"], right[0]["selector"]);
    assert_eq!(left[0]["identity"], "cart_test.hew::totals");
    assert_eq!(
        right[0]["identity"],
        format!("{}::totals", display_path(&second_file)).replace('\\', "/")
    );
}

#[test]
fn initialize_advertises_run_test_execute_command() {
    let capabilities = build_server_capabilities();
    let commands = capabilities
        .execute_command_provider
        .expect("execute command support should be advertised")
        .commands;
    assert_eq!(
        commands,
        vec![RUN_TEST_COMMAND.to_string(), GENERATE_COMMAND.to_string()]
    );
}

#[test]
fn initialize_surfaces_capability_decode_errors() {
    let err = build_initialize_result_from_caps_json(serde_json::json!(42))
        .expect_err("invalid capability payload should surface an initialize error");
    assert!(
        err.message
            .contains("failed to decode LSP server capabilities"),
        "expected decode error, got: {err:?}"
    );
}

#[test]
fn extract_run_test_name_accepts_legacy_and_object_args() {
    assert_eq!(
        extract_run_test_name(&[Value::String("test_add".to_string())]),
        Some("test_add".to_string())
    );
    assert_eq!(
        extract_run_test_name(&[json!({ "name": "test_subtract" })]),
        Some("test_subtract".to_string())
    );
}

#[test]
fn build_run_test_invocation_uses_cli_test_runner() {
    let (program, args) = build_run_test_invocation("/workspace-root/cart_test.hew::test_add");
    assert!(program.ends_with(Path::new(&format!("hew{}", std::env::consts::EXE_SUFFIX))));
    assert_eq!(
        args,
        vec![
            "test".to_string(),
            "/workspace-root/cart_test.hew::test_add".to_string(),
            "--format".to_string(),
            "json".to_string(),
        ]
    );
}

#[test]
fn code_action_capabilities_advertise_remove_unused_imports_kind() {
    let capabilities = build_server_capabilities();
    let kinds = match capabilities.code_action_provider {
        Some(tower_lsp_server::ls_types::CodeActionProviderCapability::Options(options)) => options
            .code_action_kinds
            .expect("code action kinds should be advertised"),
        _ => panic!("expected code action options"),
    };
    assert!(kinds.contains(&CodeActionKind::QUICKFIX));
    assert!(kinds.contains(&CodeActionKind::SOURCE));
    assert!(kinds.contains(&remove_unused_imports_kind()));
}

// ── Workspace symbol tests ──────────────────────────────────────

#[test]
fn workspace_symbols_finds_functions_and_types() {
    let source = "fn compute() -> i32 {\n    0\n}\n\ntype Widget {\n    w: i32;\n}\n\nconst MAX: i32 = 100;\n";
    let parse_result = hew_parser::parse(source);
    assert!(
        parse_result.errors.is_empty(),
        "parse errors: {:?}",
        parse_result.errors
    );
    let lo = compute_line_offsets(source);
    let uri = Url::parse("file:///test.hew").unwrap();
    let analysis_symbols = hew_analysis::symbols::build_document_symbols(source, &parse_result);
    let symbols = collect_workspace_symbols(&uri, source, &lo, &analysis_symbols, "");
    let names: Vec<&str> = symbols.iter().map(|s| s.name.as_str()).collect();
    assert!(
        names.contains(&"compute"),
        "should find function, got: {names:?}"
    );
    assert!(
        names.contains(&"Widget"),
        "should find type, got: {names:?}"
    );
    assert!(
        names.contains(&"MAX"),
        "should find constant, got: {names:?}"
    );
}

#[test]
fn workspace_symbols_filters_by_query() {
    let source = "fn compute() -> i32 {\n    0\n}\n\nfn render() -> i32 {\n    0\n}\n\ntype Widget {\n    w: i32;\n}\n";
    let parse_result = hew_parser::parse(source);
    let lo = compute_line_offsets(source);
    let uri = Url::parse("file:///test.hew").unwrap();
    let analysis_symbols = hew_analysis::symbols::build_document_symbols(source, &parse_result);
    let symbols = collect_workspace_symbols(&uri, source, &lo, &analysis_symbols, "comp");
    assert_eq!(symbols.len(), 1, "query 'comp' should match only compute");
    assert_eq!(symbols[0].name, "compute");
}

#[test]
fn workspace_symbols_case_insensitive() {
    let source = "fn ComputeValue() -> i32 { 0 }";
    let parse_result = hew_parser::parse(source);
    let lo = compute_line_offsets(source);
    let uri = Url::parse("file:///test.hew").unwrap();
    let analysis_symbols = hew_analysis::symbols::build_document_symbols(source, &parse_result);
    let symbols = collect_workspace_symbols(&uri, source, &lo, &analysis_symbols, "compute");
    assert_eq!(symbols.len(), 1, "case-insensitive match should work");
}

#[test]
fn workspace_symbols_includes_actor_and_receive_methods() {
    let source = "actor Counter { receive fn increment(n: i32) { n } }";
    let parse_result = hew_parser::parse(source);
    let lo = compute_line_offsets(source);
    let uri = Url::parse("file:///test.hew").unwrap();
    let analysis_symbols = hew_analysis::symbols::build_document_symbols(source, &parse_result);
    let symbols = collect_workspace_symbols(&uri, source, &lo, &analysis_symbols, "");
    let names: Vec<&str> = symbols.iter().map(|s| s.name.as_str()).collect();
    assert!(
        names.contains(&"Counter"),
        "should find actor, got: {names:?}"
    );
    assert!(
        names.contains(&"increment"),
        "should find receive method, got: {names:?}"
    );
    // The receive method should have the actor as container
    let recv_sym = symbols.iter().find(|s| s.name == "increment").unwrap();
    assert_eq!(recv_sym.container_name.as_deref(), Some("Counter"));
}

#[test]
fn workspace_symbols_includes_trait() {
    let source = "trait Drawable { fn draw() -> i32; }";
    let parse_result = hew_parser::parse(source);
    let lo = compute_line_offsets(source);
    let uri = Url::parse("file:///test.hew").unwrap();
    let analysis_symbols = hew_analysis::symbols::build_document_symbols(source, &parse_result);
    let symbols = collect_workspace_symbols(&uri, source, &lo, &analysis_symbols, "");
    let names: Vec<&str> = symbols.iter().map(|s| s.name.as_str()).collect();
    assert!(
        names.contains(&"Drawable"),
        "should find trait, got: {names:?}"
    );
    let trait_sym = symbols.iter().find(|s| s.name == "Drawable").unwrap();
    assert_eq!(trait_sym.kind, SymbolKind::INTERFACE);
}

#[test]
fn workspace_symbols_include_fields_states_and_events() {
    let source = r"type Point {
    x: i32;
}

machine Traffic {
    events {
        Start;
    }

    state Idle;
    on Start: Idle => .Idle;
}
";
    let parse_result = hew_parser::parse(source);
    let lo = compute_line_offsets(source);
    let uri = Url::parse("file:///test.hew").unwrap();
    let analysis_symbols = hew_analysis::symbols::build_document_symbols(source, &parse_result);
    let symbols = collect_workspace_symbols(&uri, source, &lo, &analysis_symbols, "");

    let field = symbols.iter().find(|symbol| symbol.name == "x").unwrap();
    assert_eq!(field.kind, SymbolKind::FIELD);
    assert_eq!(field.container_name.as_deref(), Some("Point"));

    let event = symbols
        .iter()
        .find(|symbol| symbol.name == "Start")
        .unwrap();
    assert_eq!(event.kind, SymbolKind::EVENT);
    assert_eq!(event.container_name.as_deref(), Some("Traffic"));

    let state = symbols.iter().find(|symbol| symbol.name == "Idle").unwrap();
    assert_eq!(state.kind, SymbolKind::ENUM_MEMBER);
    assert_eq!(state.container_name.as_deref(), Some("Traffic"));
}

#[test]
fn workspace_symbols_scan_workspace_roots() {
    let test_dir = TestDir::new("workspace-symbols");
    let root = test_dir.path();
    let nested = root.join("pkg");
    std::fs::create_dir_all(&nested).unwrap();
    std::fs::write(
        root.join("main.hew"),
        "fn open_buffer() -> i32 { 0 }\nconst ROOT: i32 = 1;\n",
    )
    .unwrap();
    std::fs::write(
        nested.join("worker.hew"),
        "fn hidden_worker() -> i32 { 0 }\n",
    )
    .unwrap();

    let documents = DashMap::new();
    let symbols = collect_project_workspace_symbols(&documents, &[root.to_path_buf()], "hidden");

    assert_eq!(symbols.len(), 1, "should find unopened workspace file");
    assert_eq!(symbols[0].name, "hidden_worker");
}

#[test]
fn workspace_symbols_scan_repository_style_std_and_examples() {
    let test_dir = TestDir::new("workspace-symbols-repo-layout");
    let root = test_dir.path();
    let std_dir = root.join("std").join("demo");
    let examples_dir = root.join("examples");
    std::fs::create_dir_all(&std_dir).unwrap();
    std::fs::create_dir_all(&examples_dir).unwrap();
    std::fs::write(
        std_dir.join("stdlib_probe.hew"),
        "fn stdlib_probe() -> i32 { 0 }\n",
    )
    .unwrap();
    std::fs::write(
        examples_dir.join("example_probe.hew"),
        "fn example_probe() -> i32 { 0 }\n",
    )
    .unwrap();

    let documents = DashMap::new();
    let symbols = collect_project_workspace_symbols(&documents, &[root.to_path_buf()], "probe");
    let names: Vec<&str> = symbols.iter().map(|symbol| symbol.name.as_str()).collect();

    assert!(names.contains(&"stdlib_probe"), "symbols: {names:?}");
    assert!(names.contains(&"example_probe"), "symbols: {names:?}");
}
