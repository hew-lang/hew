use std::collections::HashMap;
use std::path::PathBuf;

use serde_json::Value;
use tower_lsp_server::jsonrpc::Result;
use tower_lsp_server::ls_types::{
    DidChangeConfigurationParams, DidChangeTextDocumentParams, DidCloseTextDocumentParams,
    DidOpenTextDocumentParams, DidSaveTextDocumentParams, InitializeParams, InitializeResult,
    MessageType, ServerCapabilities, Uri as Url,
};

use super::super::uri::FileUriExt;
use super::super::{
    build_server_capabilities, close_document_and_dependents, HewLanguageServer, OpenDocument,
};

/// Roots keep the editor's spelling: every URI the server reports for a file
/// found under a root is built from it. Containment and identity checks
/// resolve both sides physically where they compare.
fn extract_workspace_roots(params: &InitializeParams) -> Vec<PathBuf> {
    let mut roots = Vec::with_capacity(params.workspace_folders.as_ref().map_or(1, Vec::len));
    if let Some(folders) = &params.workspace_folders {
        for folder in folders {
            if let Some(path) = folder.uri.to_checked_file_path() {
                roots.push(path.into_owned());
            }
        }
    }
    if roots.is_empty() {
        #[allow(
            deprecated,
            reason = "root_uri remains the LSP fallback for older clients"
        )]
        {
            if let Some(root_uri) = &params.root_uri {
                if let Some(path) = root_uri.to_checked_file_path() {
                    roots.push(path.into_owned());
                }
            }
        }
    }
    #[expect(deprecated, reason = "LSP root_path is a fallback for older clients")]
    if roots.is_empty() {
        if let Some(root_path) = &params.root_path {
            roots.push(PathBuf::from(root_path));
        }
    }
    roots.sort();
    roots.dedup();
    roots
}

fn decode_server_capabilities(caps_json: Value) -> std::result::Result<ServerCapabilities, String> {
    serde_json::from_value(caps_json).map_err(|error| error.to_string())
}

fn build_initialize_result(capabilities: &ServerCapabilities) -> Result<InitializeResult> {
    use tower_lsp_server::jsonrpc::{Error, ErrorCode};

    // Serialize to Value so that the test helper `build_initialize_result_from_caps_json`
    // can share the decode path.  The `experimental.typeHierarchyProvider` field set in
    // `experimental` is a standard `ServerCapabilities` field in ls-types,
    // so the type hierarchy advertisement survives this round-trip.
    let caps_json = serde_json::to_value(capabilities).map_err(|error| Error {
        code: ErrorCode::InternalError,
        message: format!("failed to encode LSP server capabilities: {error}").into(),
        data: None,
    })?;
    build_initialize_result_from_caps_json(caps_json)
}

pub(crate) fn build_initialize_result_from_caps_json(caps_json: Value) -> Result<InitializeResult> {
    use tower_lsp_server::jsonrpc::{Error, ErrorCode};

    let capabilities = decode_server_capabilities(caps_json).map_err(|error| Error {
        code: ErrorCode::InternalError,
        message: format!("failed to decode LSP server capabilities: {error}").into(),
        data: None,
    })?;

    Ok(InitializeResult {
        capabilities,
        ..Default::default()
    })
}

/// Extract the canonical `hew.inlayHints.costs` boolean setting from either
/// `initialize.initializationOptions` or `workspace/didChangeConfiguration`.
///
/// Accepts the workspace configuration shape `{ "hew": { "inlayHints": { "costs": bool } } }`
/// as well as the section-scoped `{ "inlayHints": { "costs": bool } }` object.
fn extract_cost_inlay_hints_setting(value: &Value) -> Option<bool> {
    if let Some(enabled) = value
        .get("hew")
        .and_then(|hew| hew.get("inlayHints"))
        .and_then(|hints| hints.get("costs"))
        .and_then(Value::as_bool)
    {
        return Some(enabled);
    }
    value
        .get("inlayHints")
        .and_then(|hints| hints.get("costs"))
        .and_then(Value::as_bool)
}

pub(crate) fn initialize(
    server: &HewLanguageServer,
    params: &InitializeParams,
) -> Result<InitializeResult> {
    server.progress.supported.store(
        params
            .capabilities
            .window
            .as_ref()
            .and_then(|window| window.work_done_progress)
            .unwrap_or(false),
        std::sync::atomic::Ordering::Relaxed,
    );
    if let Ok(mut supported) = server.watched_files_supported.write() {
        *supported = params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.did_change_watched_files.as_ref())
            .and_then(|watching| watching.dynamic_registration)
            .unwrap_or(false);
    }
    let extracted_roots = extract_workspace_roots(params);
    if let Ok(mut roots) = server.workspace_roots.write() {
        roots.clone_from(&extracted_roots);
    }
    server.workspace_index.set_roots(&extracted_roots);
    if let Ok(mut supported) = server.rename_document_changes.write() {
        *supported = params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.workspace_edit.as_ref())
            .and_then(|edit| edit.document_changes)
            .unwrap_or(false);
    }
    if let Ok(mut supported) = server.diagnostic_refresh_supported.write() {
        *supported = params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.diagnostics.as_ref())
            .and_then(|diagnostics| diagnostics.refresh_support)
            .unwrap_or(false);
    }
    if let Ok(mut supported) = server.inlay_hint_refresh_supported.write() {
        *supported = params
            .capabilities
            .workspace
            .as_ref()
            .and_then(|workspace| workspace.inlay_hint.as_ref())
            .and_then(|hints| hints.refresh_support)
            .unwrap_or(false);
    }
    if let Some(enabled) = params
        .initialization_options
        .as_ref()
        .and_then(extract_cost_inlay_hints_setting)
    {
        server
            .cost_inlay_hints
            .store(enabled, std::sync::atomic::Ordering::Relaxed);
    }
    let capabilities = build_server_capabilities();
    build_initialize_result(&capabilities)
}

pub(crate) async fn initialized(server: &HewLanguageServer) {
    let supported = server
        .watched_files_supported
        .read()
        .is_ok_and(|supported| *supported);
    if supported {
        let registration = tower_lsp_server::ls_types::Registration {
            id: "hew-compilation-inputs".into(),
            method: "workspace/didChangeWatchedFiles".into(),
            register_options: Some(serde_json::json!({ "watchers": [{ "globPattern": "**/*" }] })),
        };
        if let Err(error) = server.client.register_capability(vec![registration]).await {
            server
                .client
                .log_message(
                    MessageType::WARNING,
                    format!("Cannot watch compilation inputs: {error}"),
                )
                .await;
        }
    }
    server
        .client
        .log_message(MessageType::INFO, "Hew language server initialized")
        .await;
}

pub(crate) fn shutdown(_: &HewLanguageServer) {}

/// Record what an editor event says the open documents are. A handler calls
/// this before it first waits, so a request that follows the event on the wire
/// reads the new text even while an analysis holds `analysis_jobs`.
fn update_open_documents(
    server: &HewLanguageServer,
    update: impl FnOnce(&mut HashMap<Url, OpenDocument>),
) -> Vec<Url> {
    let Ok(mut open) = server.open_documents.write() else {
        return Vec::new();
    };
    update(&mut open);
    server.advance_open_generation();
    open.keys().cloned().collect()
}

fn record_open_text(server: &HewLanguageServer, uri: &Url, source: &str, version: i32) {
    let document = OpenDocument {
        source: source.to_owned(),
        version,
    };
    let open_uris = update_open_documents(server, |open| {
        open.insert(uri.clone(), document);
    });
    server
        .workspace_index
        .upsert_open_document(uri, source, &open_uris);
}

pub(crate) async fn did_open(server: &HewLanguageServer, params: DidOpenTextDocumentParams) {
    let document = params.text_document;
    record_open_text(server, &document.uri, &document.text, document.version);
    let _analysis = server.analysis_jobs.lock().await;
    server.suspend_context_source(&document.uri);
    server.reanalyze(&document.uri, &document.text, false);
}

pub(crate) async fn did_change(server: &HewLanguageServer, params: DidChangeTextDocumentParams) {
    let document = params.text_document;
    if let Some(change) = params.content_changes.into_iter().last() {
        record_open_text(server, &document.uri, &change.text, document.version);
        if let Some(mut existing) = server.documents.get_mut(&document.uri) {
            existing.cost_report = None;
        }
        let _analysis = server.analysis_jobs.lock().await;
        server.reanalyze(&document.uri, &change.text, false);
    }
}

pub(crate) async fn did_change_configuration(
    server: &HewLanguageServer,
    params: DidChangeConfigurationParams,
) {
    if let Some(enabled) = extract_cost_inlay_hints_setting(&params.settings) {
        server
            .cost_inlay_hints
            .store(enabled, std::sync::atomic::Ordering::Relaxed);
        if server.supports_inlay_refresh() {
            let _ = server.client.inlay_hint_refresh().await;
        }
    }
}

pub(crate) fn did_save(server: &HewLanguageServer, params: DidSaveTextDocumentParams) {
    let uri = params.text_document.uri;
    let (is_open, open_uris) = server.open_documents.read().map_or_else(
        |_| (false, Vec::new()),
        |open| (open.contains_key(&uri), open.keys().cloned().collect()),
    );
    server
        .workspace_index
        .did_save(&uri, params.text.as_deref(), is_open, &open_uris);
}

pub(crate) async fn did_close(server: &HewLanguageServer, params: DidCloseTextDocumentParams) {
    let open_uris = update_open_documents(server, |open| {
        open.remove(&params.text_document.uri);
    });
    server
        .workspace_index
        .close_document(&params.text_document.uri, &open_uris);
    let analysis = server.analysis_jobs.lock().await;
    // Retain a monotonically increasing generation across close/reopen so a
    // sleeping task from a previous open cannot match the reopened document.
    if let Some(mut generation) = server.analysis_versions.get_mut(&params.text_document.uri) {
        *generation += 1;
        server
            .pending_analysis
            .send_if_modified(|pending| pending.remove(&params.text_document.uri));
    }
    if let Ok(mut reports) = server.diagnostic_reports.write() {
        reports.remove(&params.text_document.uri);
    }
    server.test_diagnostics.remove(&params.text_document.uri);
    let published =
        if let Some((generated, source)) = server.context_source(&params.text_document.uri) {
            if generated != params.text_document.uri {
                server.documents.remove(&params.text_document.uri);
            }
            let mut published = super::super::analysis::refresh_document_and_dependents(
                &generated,
                &source,
                &server.documents,
                &server.extra_pkg_paths,
            );
            if generated != params.text_document.uri {
                published.push((params.text_document.uri.clone(), Vec::new()));
            }
            published
        } else {
            close_document_and_dependents(
                &params.text_document.uri,
                &server.documents,
                &server.extra_pkg_paths,
            )
        };
    let refresh_hints = server.supports_inlay_refresh()
        && published
            .iter()
            .any(|(uri, _)| server.documents.contains_key(uri));
    for (updated_uri, diagnostics) in
        super::super::with_test_diagnostics(published, &server.test_diagnostics)
    {
        server
            .client
            .publish_diagnostics(updated_uri, diagnostics, None)
            .await;
    }
    drop(analysis);
    tokio::join!(server.refresh_pull_diagnostics(), async {
        if refresh_hints {
            let _ = server.client.inlay_hint_refresh().await;
        }
    });
}

#[cfg(test)]
mod tests {
    use std::collections::HashSet;
    use std::future::Future;
    use std::pin::pin;
    use std::task::{Context, Waker};

    use serde_json::json;

    use super::*;

    /// Run a handler up to the analysis lock the test holds.
    macro_rules! run_to_lock {
        ($handler:expr) => {
            assert!(pin!($handler)
                .as_mut()
                .poll(&mut Context::from_waker(Waker::noop()))
                .is_pending())
        };
    }

    #[tokio::test(flavor = "current_thread")]
    async fn document_events_are_readable_while_an_analysis_runs() {
        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let root = std::env::temp_dir().join("hew-lsp-document-events");
        let uri = Url::from_checked_file_path(root.join("main.hew")).unwrap();
        let defines = |word| {
            server
                .workspace_index
                .find_definition_in_root(&root, word, &HashSet::new(), &[])
                .is_some()
        };

        let _analysis = server.analysis_jobs.lock().await;
        run_to_lock!(did_open(
            server,
            serde_json::from_value(json!({"textDocument": {
                "uri": uri, "languageId": "hew", "version": 1, "text": "fn first() {}\n",
            }}))
            .unwrap(),
        ));
        assert!(defines("first"));

        run_to_lock!(did_change(
            server,
            serde_json::from_value(json!({
                "textDocument": {"uri": uri, "version": 2},
                "contentChanges": [{"text": "fn second() {}\n"}],
            }))
            .unwrap(),
        ));
        assert!(defines("second") && !defines("first"));
        assert_eq!(server.open_documents.read().unwrap()[&uri].version, 2);

        run_to_lock!(did_close(
            server,
            serde_json::from_value(json!({"textDocument": {"uri": uri}})).unwrap(),
        ));
        assert!(!defines("second"));
        assert!(server.open_documents.read().unwrap().is_empty());
    }

    #[tokio::test(flavor = "current_thread")]
    async fn formatting_reads_the_new_text_while_an_analysis_runs() {
        use tower_lsp_server::LanguageServer as _;

        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let path = std::env::temp_dir().join("hew-lsp-formatting/main.hew");
        let uri = Url::from_checked_file_path(path).unwrap();

        let _analysis = server.analysis_jobs.lock().await;
        run_to_lock!(did_open(
            server,
            serde_json::from_value(json!({"textDocument": {
                "uri": uri, "languageId": "hew", "version": 1, "text": "fn  first(){}\n",
            }}))
            .unwrap(),
        ));
        let formatting = server.formatting(
            serde_json::from_value(json!({
                "textDocument": {"uri": uri},
                "options": {"tabSize": 4, "insertSpaces": true},
            }))
            .unwrap(),
        );
        let std::task::Poll::Ready(edits) = pin!(formatting)
            .as_mut()
            .poll(&mut Context::from_waker(Waker::noop()))
        else {
            panic!("formatting waited for the analysis");
        };
        assert_eq!(edits.unwrap().unwrap()[0].new_text, "fn first() {}\n");
    }

    #[test]
    fn cost_inlay_hints_setting_uses_canonical_path() {
        assert_eq!(
            extract_cost_inlay_hints_setting(
                &json!({ "hew": { "inlayHints": { "costs": true } } })
            ),
            Some(true)
        );
        assert_eq!(
            extract_cost_inlay_hints_setting(
                &json!({ "hew": { "inlayHints": { "costs": false } } })
            ),
            Some(false)
        );
        assert_eq!(
            extract_cost_inlay_hints_setting(&json!({ "inlayHints": { "costs": true } })),
            Some(true)
        );
        assert_eq!(
            extract_cost_inlay_hints_setting(&json!({ "costInlayHints": true })),
            None
        );
        assert_eq!(extract_cost_inlay_hints_setting(&json!({})), None);
    }
}
