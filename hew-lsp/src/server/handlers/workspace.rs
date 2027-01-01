use std::path::{Path, PathBuf};

use serde_json::Value;
use tower_lsp_server::jsonrpc::Result;
use tower_lsp_server::ls_types::{
    CodeLens, CodeLensParams, ExecuteCommandParams, MessageType, SymbolInformation,
    WorkspaceSymbolParams,
};

use super::super::test_runner::{is_valid_test_seed, is_valid_test_selector};
use super::super::uri::FileUriExt;
use super::super::workspace::build_code_lenses_with_seeds;
use super::super::workspace::normalize_workspace_path;
use super::super::{
    collect_project_workspace_symbols, non_empty, HewLanguageServer, GENERATE_COMMAND,
    RUN_TEST_COMMAND,
};

pub(crate) fn extract_run_test_name(arguments: &[Value]) -> Option<String> {
    let first = arguments.first()?;
    let name = match first {
        Value::String(name) => name.as_str(),
        Value::Object(map) => map.get("name").and_then(Value::as_str)?,
        _ => return None,
    };
    is_valid_test_selector(name).then(|| name.to_string())
}

fn extract_run_test_seed(arguments: &[Value]) -> std::result::Result<Option<&str>, ()> {
    let Some(seed_value) = arguments.first().and_then(|first| first.get("seed")) else {
        return Ok(None);
    };
    let Some(seed) = seed_value.as_str() else {
        return Err(());
    };
    if is_valid_test_seed(seed) {
        Ok(Some(seed))
    } else {
        Err(())
    }
}

fn validate_generate_root(
    root: &str,
    workspace_roots: &[PathBuf],
) -> std::result::Result<PathBuf, tower_lsp_server::jsonrpc::Error> {
    if root.is_empty() || root.starts_with('-') || root.contains('\0') {
        return Err(tower_lsp_server::jsonrpc::Error::invalid_params(
            "invalid generator package directory",
        ));
    }
    let canonical_root = std::fs::canonicalize(Path::new(root)).map_err(|_| {
        tower_lsp_server::jsonrpc::Error::invalid_params(
            "generator package directory does not exist",
        )
    })?;
    let in_workspace = workspace_roots
        .iter()
        .filter_map(|ws_root| std::fs::canonicalize(ws_root).ok())
        .any(|ws_root| canonical_root.starts_with(&ws_root));
    if !in_workspace {
        return Err(tower_lsp_server::jsonrpc::Error::invalid_params(
            "generator package directory is outside workspace roots",
        ));
    }
    Ok(canonical_root)
}

pub(crate) fn code_lens(
    server: &HewLanguageServer,
    params: &CodeLensParams,
) -> Option<Vec<CodeLens>> {
    let uri = &params.text_document.uri;
    let doc = server.documents.get(uri)?;

    let path = uri.to_checked_file_path()?;
    let file = normalize_workspace_path(&path).display().to_string();
    let lenses = build_code_lenses_with_seeds(
        &doc.source,
        &doc.line_offsets,
        &doc.parse_result,
        doc.expanded_program.as_deref(),
        &file,
        Some(&server.test_seeds),
    );
    non_empty(lenses)
}

pub(crate) fn symbol(
    server: &HewLanguageServer,
    params: &WorkspaceSymbolParams,
) -> Option<Vec<SymbolInformation>> {
    let roots = server
        .workspace_roots
        .read()
        .map_or_else(|_| Vec::new(), |roots| roots.clone());
    let symbols = collect_project_workspace_symbols(&server.documents, &roots, &params.query);
    non_empty(symbols)
}

pub(crate) async fn execute_command(
    server: &HewLanguageServer,
    params: ExecuteCommandParams,
) -> Result<Option<Value>> {
    match params.command.as_str() {
        GENERATE_COMMAND => {
            let Some(root) = params.arguments.first().and_then(Value::as_str) else {
                return Err(tower_lsp_server::jsonrpc::Error::invalid_params(
                    "missing generator package directory",
                ));
            };
            let canonical_root = {
                let roots = server
                    .workspace_roots
                    .read()
                    .map_or_else(|_| Vec::new(), |roots| roots.clone());
                validate_generate_root(root, &roots)?
            };
            let mut command = tokio::process::Command::new(super::super::hew_cli_executable());
            command
                .args(["generate", "--"])
                .arg(&canonical_root)
                .kill_on_drop(true);
            let output = tokio::time::timeout(std::time::Duration::from_mins(10), command.output())
                .await
                .map_err(|_| super::super::internal_error("generation command timed out"))?
                .map_err(|error| {
                    super::super::internal_error(format!("cannot run generation: {error}"))
                })?;
            let message = format!(
                "{}{}",
                String::from_utf8_lossy(&output.stdout),
                String::from_utf8_lossy(&output.stderr)
            );
            server
                .client
                .show_message(
                    if output.status.success() {
                        MessageType::INFO
                    } else {
                        MessageType::ERROR
                    },
                    message,
                )
                .await;
            if output.status.success() {
                let _analysis = server.analysis_jobs.lock().await;
                let documents = server
                    .documents
                    .iter()
                    .map(|document| (document.key().clone(), document.source.clone()))
                    .collect::<Vec<_>>();
                for (uri, source) in documents {
                    server.reanalyze(&uri, &source, true);
                }
            }
            Ok(Some(
                serde_json::json!({ "success": output.status.success() }),
            ))
        }
        RUN_TEST_COMMAND => {
            let Some(test_name) = extract_run_test_name(&params.arguments) else {
                server
                    .client
                    .show_message(
                        MessageType::ERROR,
                        "Cannot run Hew test: missing or invalid test name argument.",
                    )
                    .await;
                return Ok(None);
            };
            let Ok(seed) = extract_run_test_seed(&params.arguments) else {
                server
                    .client
                    .show_message(
                        MessageType::ERROR,
                        "Cannot run Hew test: invalid seed argument.",
                    )
                    .await;
                return Ok(None);
            };
            server.run_test_command(&test_name, seed).await
        }
        other => {
            server
                .client
                .log_message(
                    MessageType::WARNING,
                    format!("Unsupported command `{other}`"),
                )
                .await;
            Ok(None)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn validate_generate_root_accepts_workspace_subdir_and_rejects_escapes_and_flags() {
        let tmp = crate::server::analysis::tests::make_temp_workspace_dir(&[]);
        let workspace = tmp.join("workspace");
        let pkg = workspace.join("pkg");
        let outside = tmp.join("outside");
        std::fs::create_dir_all(&pkg).unwrap();
        std::fs::create_dir_all(&outside).unwrap();

        let canonical_pkg = std::fs::canonicalize(&pkg).unwrap();
        assert_eq!(
            validate_generate_root(pkg.to_str().unwrap(), std::slice::from_ref(&workspace))
                .unwrap(),
            canonical_pkg
        );

        // Rejects empty workspace roots.
        assert!(validate_generate_root(pkg.to_str().unwrap(), &[]).is_err());

        // Rejects paths outside workspace roots.
        assert!(validate_generate_root(
            outside.to_str().unwrap(),
            std::slice::from_ref(&workspace)
        )
        .is_err());

        // Rejects flag-shaped arguments even if a directory with that name exists.
        assert!(validate_generate_root("--check", std::slice::from_ref(&workspace)).is_err());
        assert!(validate_generate_root("-h", std::slice::from_ref(&workspace)).is_err());
        assert!(validate_generate_root("", std::slice::from_ref(&workspace)).is_err());

        // Rejects symlinks inside the workspace that point outside it.
        #[cfg(unix)]
        {
            let link = workspace.join("escape");
            std::os::unix::fs::symlink(&outside, &link).unwrap();
            assert!(validate_generate_root(link.to_str().unwrap(), &[workspace]).is_err());
        }

        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[test]
    fn extract_run_test_name_and_seed_reject_flag_shaped_values() {
        assert_eq!(
            extract_run_test_name(&[serde_json::json!("cart_test.hew::test_add")]),
            Some("cart_test.hew::test_add".to_string())
        );
        assert_eq!(
            extract_run_test_name(&[serde_json::json!("--filter")]),
            None
        );
        assert_eq!(extract_run_test_name(&[serde_json::json!("-h")]), None);
        assert_eq!(
            extract_run_test_name(&[serde_json::json!({ "name": "--no-capture" })]),
            None
        );

        assert_eq!(
            extract_run_test_seed(&[serde_json::json!({ "name": "t", "seed": "42" })]),
            Ok(Some("42"))
        );
        assert_eq!(
            extract_run_test_seed(&[serde_json::json!({ "name": "t", "seed": "0xdeadbeef" })]),
            Ok(Some("0xdeadbeef"))
        );
        assert_eq!(
            extract_run_test_seed(&[serde_json::json!({ "name": "t", "seed": "--help" })]),
            Err(())
        );
        assert_eq!(
            extract_run_test_seed(&[serde_json::json!({ "name": "t", "seed": 123 })]),
            Err(())
        );
    }
}
