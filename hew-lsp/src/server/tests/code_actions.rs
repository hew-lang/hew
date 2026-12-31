use std::io;
use std::io::Write;
use std::sync::Mutex;

use super::*;

#[derive(Clone, Default)]
struct SharedLogWriter {
    buffer: Arc<Mutex<Vec<u8>>>,
}

impl SharedLogWriter {
    fn contents(&self) -> String {
        String::from_utf8(self.buffer.lock().unwrap().clone()).unwrap()
    }
}

struct SharedLogGuard(Arc<Mutex<Vec<u8>>>);

impl Write for SharedLogGuard {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        self.0.lock().unwrap().extend_from_slice(buf);
        Ok(buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

impl<'a> tracing_subscriber::fmt::MakeWriter<'a> for SharedLogWriter {
    type Writer = SharedLogGuard;

    fn make_writer(&'a self) -> Self::Writer {
        SharedLogGuard(self.buffer.clone())
    }
}

fn capture_logs<T>(f: impl FnOnce() -> T) -> (T, String) {
    let writer = SharedLogWriter::default();
    let subscriber = tracing_subscriber::fmt()
        .with_writer(writer.clone())
        .with_ansi(false)
        .without_time()
        .finish();
    let result = tracing::subscriber::with_default(subscriber, f);
    (result, writer.contents())
}

// ── Code action tests ───────────────────────────────────────────

fn diagnostic_with_fixes(uri: &Url, source: &str, kind: &str) -> Diagnostic {
    analyzed_diagnostics(uri, source)
        .into_iter()
        .find(|diagnostic| {
            diagnostic
                .data
                .as_ref()
                .and_then(|data| data.get("kind"))
                .and_then(Value::as_str)
                == Some(kind)
        })
        .unwrap_or_else(|| panic!("missing {kind} diagnostic"))
}

fn action_edit(action: &CodeActionOrCommand) -> &tower_lsp_server::ls_types::TextDocumentEdit {
    let CodeActionOrCommand::CodeAction(action) = action else {
        panic!("expected code action")
    };
    let Some(tower_lsp_server::ls_types::DocumentChanges::Edits(edits)) = action
        .edit
        .as_ref()
        .and_then(|edit| edit.document_changes.as_ref())
    else {
        panic!("expected versioned document edit")
    };
    assert_eq!(edits.len(), 1);
    &edits[0]
}

#[test]
fn code_actions_use_producer_spans_and_utf16_versions() {
    let source = "fn main() -> i32 { let counter = 42; let _ = \"😀\"; counte }";
    let uri = Url::parse("file:///test.hew").unwrap();
    let doc = make_doc(source);
    let diagnostic = diagnostic_with_fixes(&uri, source, "E_UNDEFINED_VARIABLE");
    let info = serde_json::from_value::<hew_analysis::code_actions::DiagnosticInfo>(
        diagnostic.data.clone().unwrap(),
    )
    .unwrap();
    let producer = hew_analysis::code_actions::build_code_actions(source, &[info]);
    let actions = lsp_code_actions_for_diagnostics(
        &uri,
        &doc,
        std::slice::from_ref(&diagnostic),
        None,
        Some(7),
    );
    assert_eq!(actions.len(), producer.len());
    let edit = action_edit(&actions[0]);
    assert_eq!(edit.text_document.version, Some(7));
    let OneOf::Left(text) = &edit.edits[0] else {
        panic!("expected text edit")
    };
    let authored = &producer[0].edits[0];
    assert_eq!(
        position_to_offset(source, &doc.line_offsets, text.range.start),
        authored.span.start
    );
    assert_eq!(
        position_to_offset(source, &doc.line_offsets, text.range.end),
        authored.span.end
    );
    assert_eq!(text.new_text, authored.new_text);
    assert_eq!(&source[authored.span.start..authored.span.end], "counte");
}

#[test]
fn code_actions_for_non_exhaustive_match_preserve_placeholder_choice() {
    let source = "enum Colour { Red; Blue; } fn label(colour: Colour) -> string { match colour { .Red => \"red\" } }";
    let uri = Url::parse("file:///test.hew").unwrap();
    let diagnostic = diagnostic_with_fixes(&uri, source, "E_NON_EXHAUSTIVE_MATCH");
    let info = serde_json::from_value::<hew_analysis::code_actions::DiagnosticInfo>(
        diagnostic.data.unwrap(),
    )
    .unwrap();
    assert!(hew_analysis::code_actions::machine_applicable_edits(
        source,
        std::slice::from_ref(&info)
    )
    .unwrap()
    .is_empty());
    let actions = hew_analysis::code_actions::build_code_actions(source, &[info]);
    assert_eq!(actions.len(), 1);
    assert_eq!(actions[0].title, "Add missing match arms");
    let updated = hew_analysis::code_actions::apply_edits(source, &actions[0].edits).unwrap();
    assert!(updated.contains(".Blue"));
    assert!(hew_parser::parse(&updated).errors.is_empty(), "{updated}");
    assert!(
        !analyzed_diagnostics(&uri, &updated)
            .iter()
            .any(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR)),
        "{updated}"
    );
}

async fn request_actions(
    uri: &Url,
    source: &str,
    diagnostics: Vec<Diagnostic>,
    only: Option<Vec<CodeActionKind>>,
) -> CodeActionResponse {
    let (service, _socket) = tower_lsp_server::LspService::new(|client| {
        HewLanguageServer::new_with_options(client, Vec::new())
    });
    let server = service.inner();
    server.documents.insert(uri.clone(), make_doc(source));
    server.open_documents.write().unwrap().insert(
        uri.clone(),
        OpenDocument {
            source: source.into(),
            version: 7,
        },
    );
    server
        .code_action(CodeActionParams {
            text_document: TextDocumentIdentifier { uri: uri.clone() },
            range: diagnostics[0].range,
            context: CodeActionContext {
                diagnostics,
                only,
                trigger_kind: None,
            },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .unwrap()
        .unwrap()
}

fn apply_action(source: &str, action: &CodeActionOrCommand) -> String {
    let edit = action_edit(action);
    assert_eq!(edit.text_document.version, Some(7));
    let offsets = compute_line_offsets(source);
    let mut updated = source.to_owned();
    let mut end = source.len();
    let mut edits: Vec<_> = edit
        .edits
        .iter()
        .map(|edit| {
            let OneOf::Left(text) = edit else {
                panic!("expected text edit")
            };
            text
        })
        .collect();
    edits.sort_by_key(|text| text.range.start);
    for text in edits.into_iter().rev() {
        let start = position_to_offset(source, &offsets, text.range.start);
        let stop = position_to_offset(source, &offsets, text.range.end);
        assert!(stop <= end, "overlapping edits: {edit:?}");
        updated.replace_range(start..stop, &text.new_text);
        end = start;
    }
    updated
}

async fn check_import_actions(
    source: &str,
    expected: &str,
    quick_title: &str,
    quick_results: &[&str],
    edit_count: usize,
) {
    let uri = make_test_uri("/test.hew");
    let diagnostics = analyzed_diagnostics(&uri, source);
    assert_eq!(diagnostics.len(), quick_results.len(), "{diagnostics:?}");
    let actions = request_actions(&uri, source, diagnostics.clone(), None).await;
    let (combined, quick): (Vec<_>, Vec<_>) = actions.into_iter().partition(|item| {
        matches!(item, CodeActionOrCommand::CodeAction(action) if action.kind == Some(remove_unused_imports_kind()))
    });
    assert_eq!(combined.len(), 1, "{source}");
    let CodeActionOrCommand::CodeAction(action) = &combined[0] else {
        panic!("expected source action")
    };
    assert_eq!(action.title, "Remove unused imports");
    assert_eq!(action.diagnostics.as_ref(), Some(&diagnostics));
    assert_eq!(action_edit(&combined[0]).edits.len(), edit_count);
    assert_eq!(apply_action(source, &combined[0]), expected);

    assert_eq!(quick.len(), diagnostics.len());
    for ((item, diag), result) in quick.iter().zip(&diagnostics).zip(quick_results) {
        let CodeActionOrCommand::CodeAction(action) = item else {
            panic!("expected quick fix")
        };
        assert_eq!(action.kind, Some(CodeActionKind::QUICKFIX));
        assert_eq!(action.title, quick_title);
        assert_eq!(
            action.diagnostics.as_deref(),
            Some(std::slice::from_ref(diag))
        );
        assert_eq!(apply_action(source, item), *result);
    }

    for (kind, matching) in [
        (remove_unused_imports_kind(), combined),
        (CodeActionKind::QUICKFIX, quick),
    ] {
        let filtered = request_actions(&uri, source, diagnostics.clone(), Some(vec![kind])).await;
        assert_eq!(filtered, matching);
    }
}

#[tokio::test]
async fn unused_import_names_share_one_source_edit() {
    let expected = "import std.math.{pi};\nfn main() { println(pi()); }\n";
    check_import_actions(
        "import std.math.{pi, sqrt, sin};\nfn main() { println(pi()); }\n",
        expected,
        "Remove unused names from import",
        &[expected, expected],
        1,
    )
    .await;
}

#[tokio::test]
async fn unused_imports_share_one_document_version() {
    check_import_actions(
        "import std.math;\nimport std.string;\nfn main() {}\n",
        "\n\nfn main() {}\n",
        "Remove unused import",
        &[
            "\nimport std.string;\nfn main() {}\n",
            "import std.math;\n\nfn main() {}\n",
        ],
        2,
    )
    .await;
}

#[tokio::test]
async fn unused_import_action_covers_only_current_import_diagnostics() {
    let uri = make_test_uri("/test.hew");
    let source = "import std.math.{pi, sqrt};\nfn main() { let unused = pi(); }\n";
    let mut diagnostics = analyzed_diagnostics(&uri, source);
    let import = diagnostics
        .iter()
        .find(|diagnostic| {
            diagnostic
                .data
                .as_ref()
                .is_some_and(|data| data["kind"] == "UnusedImport")
        })
        .unwrap()
        .clone();
    diagnostics.push(diagnostic_with_fixes(
        &uri,
        "import std.string;\nfn main() {}\n",
        "UnusedImport",
    ));
    let actions = request_actions(&uri, source, diagnostics, None).await;
    let expected = "import std.math.{pi};\nfn main() { let unused = pi(); }\n";
    let mut quick = 0;
    let mut combined = 0;
    for item in &actions {
        let CodeActionOrCommand::CodeAction(action) = item else {
            panic!("expected code action")
        };
        if action.kind == Some(remove_unused_imports_kind()) {
            combined += 1;
        } else if action.diagnostics.as_deref() == Some(std::slice::from_ref(&import)) {
            assert_eq!(action.title, "Remove unused name from import");
            quick += 1;
        } else {
            continue;
        }
        assert_eq!(
            action.diagnostics.as_deref(),
            Some(std::slice::from_ref(&import))
        );
        assert_eq!(apply_action(source, item), expected);
    }
    assert_eq!((quick, combined), (1, 1));
}

#[tokio::test]
async fn unused_import_source_action_refuses_conflicting_edits() {
    let uri = make_test_uri("/test.hew");
    let source = "import std.math;\nimport std.string;\nfn main() {}\n";
    let mut diagnostics = analyzed_diagnostics(&uri, source);
    diagnostics[1].data.as_mut().unwrap()["fixes"][0]["edits"][0]["span"]["start"] = json!(1);
    let actions = request_actions(
        &uri,
        source,
        diagnostics,
        Some(vec![remove_unused_imports_kind()]),
    )
    .await;
    assert!(actions.is_empty(), "{actions:?}");
}

#[test]
fn code_actions_refuse_stale_foreign_and_malformed_facts() {
    let source = "fn main() -> i32 { let counter = 42; counte }";
    let uri = Url::parse("file:///test.hew").unwrap();
    let diagnostic = diagnostic_with_fixes(&uri, source, "E_UNDEFINED_VARIABLE");
    assert!(lsp_code_actions_for_diagnostics(
        &uri,
        &make_doc(&format!("// shift\n{source}")),
        std::slice::from_ref(&diagnostic),
        None,
        Some(2)
    )
    .is_empty());
    let other = Url::parse("file:///other.hew").unwrap();
    assert!(lsp_code_actions_for_diagnostics(
        &other,
        &make_doc(source),
        std::slice::from_ref(&diagnostic),
        None,
        Some(2)
    )
    .is_empty());
    let mut malformed = diagnostic;
    malformed.data.as_mut().unwrap()["fixes"] = json!("broken");
    let (actions, logs) = capture_logs(|| {
        lsp_code_actions_for_diagnostics(&uri, &make_doc(source), &[malformed], None, Some(2))
    });
    assert!(actions.is_empty());
    assert!(
        logs.contains("invalid structured diagnostic fixes"),
        "{logs}"
    );
}

#[test]
fn code_action_response_uses_current_authored_buffer_and_version() {
    let source = "fn main() -> i32 { let counter = 42; counte }";
    let uri = Url::parse("file:///test.hew").unwrap();
    let diagnostic = diagnostic_with_fixes(&uri, source, "E_UNDEFINED_VARIABLE");
    let documents = DashMap::new();
    documents.insert(uri.clone(), make_doc(source));
    let params = CodeActionParams {
        text_document: TextDocumentIdentifier { uri: uri.clone() },
        range: diagnostic.range,
        context: CodeActionContext {
            diagnostics: vec![diagnostic],
            only: None,
            trigger_kind: None,
        },
        work_done_progress_params: WorkDoneProgressParams::default(),
        partial_result_params: PartialResultParams::default(),
    };
    let mut open = HashMap::from_iter([(
        uri.clone(),
        OpenDocument {
            source: source.into(),
            version: 9,
        },
    )]);
    let actions = code_action_response(&documents, &open, &params);
    assert!(!actions.is_empty());
    assert_eq!(action_edit(&actions[0]).text_document.version, Some(9));
    open.get_mut(&uri).unwrap().source = format!("// pending authored edit\n{source}");
    open.get_mut(&uri).unwrap().version = 10;
    assert!(code_action_response(&documents, &open, &params).is_empty());
}

#[tokio::test]
async fn code_action_refuses_did_change_before_debounced_analysis() {
    let source = "fn main() -> i32 { let counter = 42; counte }";
    let uri = Url::parse("file:///test.hew").unwrap();
    let diagnostic = diagnostic_with_fixes(&uri, source, "E_UNDEFINED_VARIABLE");
    let (service, _socket) = tower_lsp_server::LspService::new(|client| {
        HewLanguageServer::new_with_options(client, Vec::new())
    });
    let server = service.inner();
    server.documents.insert(uri.clone(), make_doc(source));
    server.open_documents.write().unwrap().insert(
        uri.clone(),
        OpenDocument {
            source: source.into(),
            version: 1,
        },
    );
    let params = CodeActionParams {
        text_document: TextDocumentIdentifier { uri: uri.clone() },
        range: diagnostic.range,
        context: CodeActionContext {
            diagnostics: vec![diagnostic],
            only: None,
            trigger_kind: None,
        },
        work_done_progress_params: WorkDoneProgressParams::default(),
        partial_result_params: PartialResultParams::default(),
    };
    let actions = handlers::language_features::code_action(server, &params);
    assert_eq!(action_edit(&actions[0]).text_document.version, Some(1));
    handlers::text_sync::did_change(
        server,
        tower_lsp_server::ls_types::DidChangeTextDocumentParams {
            text_document: tower_lsp_server::ls_types::VersionedTextDocumentIdentifier {
                uri,
                version: 2,
            },
            content_changes: vec![tower_lsp_server::ls_types::TextDocumentContentChangeEvent {
                range: None,
                range_length: None,
                text: format!("// shifted\n{source}"),
            }],
        },
    )
    .await;
    assert!(handlers::language_features::code_action(server, &params).is_empty());
}

#[test]
fn code_action_unknown_document_warns_but_empty_request_is_quiet() {
    let uri = Url::parse("file:///test.hew").unwrap();
    let params = CodeActionParams {
        text_document: TextDocumentIdentifier { uri: uri.clone() },
        range: Range::default(),
        context: CodeActionContext {
            diagnostics: vec![],
            only: None,
            trigger_kind: None,
        },
        work_done_progress_params: WorkDoneProgressParams::default(),
        partial_result_params: PartialResultParams::default(),
    };
    let (actions, logs) =
        capture_logs(|| code_action_response(&DashMap::new(), &HashMap::default(), &params));
    assert!(actions.is_empty());
    assert!(logs.contains("unknown document"));
    let source = "fn main() {}";
    let documents = DashMap::new();
    documents.insert(uri.clone(), make_doc(source));
    let open = HashMap::from_iter([(
        uri,
        OpenDocument {
            source: source.into(),
            version: 1,
        },
    )]);
    let (actions, logs) = capture_logs(|| code_action_response(&documents, &open, &params));
    assert!(actions.is_empty());
    assert!(logs.is_empty(), "{logs}");
}

#[test]
fn repeated_detach_offers_the_checked_map_edit_in_utf16() {
    let source = r#"fn main() {
        var m: HashMap<i64, Vec<i64>> = HashMap.new();
        let k = 7;
        m.insert(k, [3]);
        for x in 0..4 {
            println("🍁"); var xs = m[k]; xs.push(x); m.insert(k, xs);
        }
        println(m[k].len());
    }"#;
    let uri = Url::parse("file:///test.hew").unwrap();
    let doc = make_doc(source);
    let diagnostic = diagnostic_with_fixes(&uri, source, "repeated_detach");
    let actions = lsp_code_actions_for_diagnostics(
        &uri,
        &doc,
        std::slice::from_ref(&diagnostic),
        None,
        Some(9),
    );
    assert_eq!(actions.len(), 1);
    let edit = action_edit(&actions[0]);
    assert_eq!(edit.text_document.version, Some(9));
    let OneOf::Left(text) = &edit.edits[0] else {
        panic!("expected text edit")
    };
    let start = position_to_offset(source, &doc.line_offsets, text.range.start);
    let end = position_to_offset(source, &doc.line_offsets, text.range.end);
    assert_eq!(
        &source[start..end],
        "var xs = m[k]; xs.push(x); m.insert(k, xs);"
    );
    assert_eq!(text.new_text, "m[k].push(x);");
}

#[tokio::test]
async fn len_zero_quick_fix_preserves_the_receiver_after_unicode() {
    let source = r#"type Batch { names: Vec<string>; }
pub fn ready(batch: Batch) -> bool { println("🍁"); 0 < batch.names.len() }"#;
    let uri = Url::parse("file:///test.hew").unwrap();
    let diagnostic = diagnostic_with_fixes(&uri, source, "len_zero_comparison");
    let actions = request_actions(
        &uri,
        source,
        vec![diagnostic],
        Some(vec![CodeActionKind::QUICKFIX]),
    )
    .await;
    let [action] = actions.as_slice() else {
        panic!("expected one emptiness test edit: {actions:?}")
    };
    let updated = apply_action(source, action);
    assert_eq!(
        updated,
        source.replace("0 < batch.names.len()", "!batch.names.is_empty()")
    );
    assert!(analyzed_diagnostics(&uri, &updated).is_empty());
}

#[test]
fn an_unknown_name_can_be_fixed_by_importing_its_module() {
    let dir = TestDir::new("import-fix");
    let file = dir.path().join("app.hew");
    std::fs::write(
        dir.path().join("orders.hew"),
        "pub type Order { id: i64; }\n",
    )
    .unwrap();
    let source = "import std.fs;\n\nfn id(order: orders.Order) -> i64 { order.id }\n\nfn main() {\n    let now = datetime.now();\n    let lost = nowhere.now();\n    let gone = fs.nothing;\n    println(id);\n}\n";
    std::fs::write(&file, source).unwrap();
    let uri = Url::from_checked_file_path(file).unwrap();
    let diagnostics = analyzed_diagnostics(&uri, source);
    let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
    let server = service.inner();
    server.documents.insert(uri.clone(), make_doc(source));
    server.open_documents.write().unwrap().insert(
        uri.clone(),
        OpenDocument {
            source: source.into(),
            version: 1,
        },
    );
    let imports = |only: Option<Vec<CodeActionKind>>| {
        let actions = handlers::language_features::code_action(
            server,
            &CodeActionParams {
                text_document: TextDocumentIdentifier { uri: uri.clone() },
                range: Range::default(),
                context: CodeActionContext {
                    diagnostics: diagnostics.clone(),
                    only,
                    trigger_kind: None,
                },
                work_done_progress_params: WorkDoneProgressParams::default(),
                partial_result_params: PartialResultParams::default(),
            },
        );
        let mut titles: Vec<_> = actions
            .iter()
            .filter_map(|action| match action {
                CodeActionOrCommand::CodeAction(action) => Some(action.title.clone()),
                CodeActionOrCommand::Command(_) => None,
            })
            .filter(|title| title.starts_with("Import"))
            .collect();
        titles.sort();
        titles
    };
    assert_eq!(
        imports(None),
        ["Import `orders`", "Import `std.time.datetime`"],
        "{diagnostics:?}"
    );
    assert!(imports(Some(vec![CodeActionKind::SOURCE])).is_empty());
}
