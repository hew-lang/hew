use rustc_hash::FxHashSet as HashSet;
use std::path::{Path, PathBuf};

use dashmap::DashMap;
use hew_analysis::references::count_all_references;
use hew_analysis::symbols::build_document_symbols;
use hew_analysis::test_discovery::{discover_benchmarks, discover_tests};
use hew_analysis::{util::compute_line_offsets, SymbolInfo};
use hew_compile::display_path;
use hew_parser::ast::{Item, Program};
use tower_lsp_server::ls_types::{CodeLens, Command, Location, SymbolInformation, Uri as Url};

use super::analysis::{frontend_options, open_document_uri, source_for_path};
use super::convert::analysis_symbol_kind_to_lsp;
use super::uri::{resolved_physical_path, FileUriExt};
use super::{offset_range_to_lsp, span_to_range, DocumentState};

// ── Code lens helpers ───────────────────────────────────────────────

pub(super) fn build_code_lenses(
    doc: &DocumentState,
    path: &Path,
    seeds: &DashMap<String, String>,
) -> Vec<CodeLens> {
    let source = &doc.source;
    let lo = &doc.line_offsets;
    let parse_result = &doc.parse_result;
    let ref_counts = count_all_references(parse_result);
    let mut lenses = Vec::new();
    let file = display_path(path);

    let ref_lens = |range, name: &str| -> CodeLens {
        let count = ref_counts.get(name).copied().unwrap_or(0);
        CodeLens {
            range,
            command: Some(Command {
                title: format!("{count} reference{}", if count == 1 { "" } else { "s" }),
                command: String::new(),
                arguments: None,
            }),
            data: None,
        }
    };

    let program = doc
        .expanded_program
        .as_deref()
        .unwrap_or(&parse_result.program);
    let tests = discover_tests(program);
    if !tests.is_empty() {
        lenses.push(CodeLens {
            range: offset_range_to_lsp(source, lo, 0, 0),
            command: Some(Command {
                title: "\u{25b6} Run file".to_string(),
                command: "hew.runTest".to_string(),
                arguments: Some(vec![serde_json::Value::String(file.clone())]),
            }),
            data: None,
        });
    }
    // The runner calls these declarations. Match their authored spans because
    // the run lenses use the expanded program and reference lenses use the parse.
    let mut runner_entries: HashSet<_> = discover_benchmarks(program)
        .iter()
        .map(|bench| authored_test_span(program, bench, path))
        .collect();
    for declaration in tests {
        let selector = format!("{file}::{}", declaration.name);
        let span = authored_test_span(program, &declaration, path);
        let range = span_to_range(source, lo, &span);
        runner_entries.insert(span);
        lenses.push(CodeLens {
            range,
            command: Some(Command {
                title: "\u{25b6} Run test".to_string(),
                command: "hew.runTest".to_string(),
                arguments: Some(vec![serde_json::Value::String(selector.clone())]),
            }),
            data: None,
        });
        if let Some(seed) = seeds.get(&selector) {
            let display = seed
                .parse::<u64>()
                .map_or_else(|_| seed.to_string(), |seed| format!("{seed:#x}"));
            lenses.push(CodeLens {
                range,
                command: Some(Command {
                    title: format!("\u{25b6} Rerun with seed {display}"),
                    command: "hew.runTest".to_string(),
                    arguments: Some(vec![
                        serde_json::json!({ "name": selector, "seed": seed.as_str() }),
                    ]),
                }),
                data: None,
            });
        }
    }

    for (item, item_span) in &parse_result.program.items {
        match item {
            Item::Function(f) => {
                let name = f.name.name.as_str();
                if name == "main" || runner_entries.contains(item_span) {
                    continue;
                }
                lenses.push(ref_lens(span_to_range(source, lo, item_span), name));
            }
            Item::Actor(a) => {
                let range = span_to_range(source, lo, item_span);
                lenses.push(ref_lens(range, a.name.name.as_str()));
                for recv in &a.receive_fns {
                    if recv.attributes.iter().any(|attr| attr.name == "every") {
                        continue;
                    }
                    let recv_range = if recv.span.is_empty() {
                        range
                    } else {
                        span_to_range(source, lo, &recv.span)
                    };
                    lenses.push(ref_lens(recv_range, recv.name.name.as_str()));
                }
            }
            _ => {}
        }
    }
    lenses
}

// ── Workspace symbol helpers ────────────────────────────────────────

pub(super) fn collect_workspace_symbols(
    uri: &Url,
    source: &str,
    lo: &[usize],
    analysis_symbols: &[SymbolInfo],
    query: &str,
) -> Vec<SymbolInformation> {
    let mut symbols = Vec::new();
    let query_lower = query.to_lowercase();
    collect_symbol_matches(
        uri,
        source,
        lo,
        analysis_symbols,
        &query_lower,
        None,
        &mut symbols,
    );
    symbols
}

pub(super) fn collect_project_workspace_symbols(
    documents: &DashMap<Url, DocumentState>,
    workspace_roots: &[PathBuf],
    query: &str,
) -> Vec<SymbolInformation> {
    let mut symbols = Vec::new();
    let mut seen_paths = HashSet::default();

    for path in workspace_symbol_paths(documents, workspace_roots) {
        if !seen_paths.insert(normalize_workspace_path(&path)) {
            continue;
        }
        let Some(uri) = editor_uri(&path, documents) else {
            continue;
        };

        if let Some(doc) = documents.get(&uri) {
            let analysis_symbols = build_document_symbols(&doc.source, &doc.parse_result);
            symbols.extend(collect_workspace_symbols(
                &uri,
                &doc.source,
                &doc.line_offsets,
                &analysis_symbols,
                query,
            ));
            continue;
        }

        let Some(source) = source_for_path(&path, documents) else {
            continue;
        };
        let parse_result = hew_parser::parse(&source);
        let line_offsets = compute_line_offsets(&source);
        let analysis_symbols = build_document_symbols(&source, &parse_result);
        symbols.extend(collect_workspace_symbols(
            &uri,
            &source,
            &line_offsets,
            &analysis_symbols,
            query,
        ));
    }

    symbols
}

/// Discover test identities and source ranges for the editor test protocol.
pub(super) fn test_inventory(
    documents: &DashMap<Url, DocumentState>,
    workspace_roots: &[PathBuf],
    requested: Option<&Url>,
) -> Vec<serde_json::Value> {
    let paths = requested.map_or_else(
        || workspace_symbol_paths(documents, workspace_roots),
        |uri| {
            uri.to_checked_file_path()
                .map_or_else(Vec::new, |path| vec![path.into_owned()])
        },
    );
    let roots: Vec<_> = workspace_roots
        .iter()
        .map(|root| normalize_workspace_path(root))
        .collect();
    let mut inventory = Vec::new();
    let mut seen = HashSet::default();
    for spelled in paths {
        let path = normalize_workspace_path(&spelled);
        if !seen.insert(path.clone()) {
            continue;
        }
        let Some(uri) = editor_uri(&spelled, documents) else {
            continue;
        };
        if let Some(doc) = documents.get(&uri) {
            append_test_items(
                &mut inventory,
                &roots,
                &path,
                &uri,
                &doc.source,
                &doc.line_offsets,
                doc.expanded_program
                    .as_deref()
                    .unwrap_or(&doc.parse_result.program),
            );
        } else if let Some(source) = source_for_path(&path, documents) {
            let options = hew_compile::FrontendOptions {
                no_typecheck: true,
                ..frontend_options(&path, &source, documents, &[])
            };
            let state = hew_compile::run_document_frontend(&path.to_string_lossy(), &options);
            let lines = compute_line_offsets(&source);
            append_test_items(
                &mut inventory,
                &roots,
                &path,
                &uri,
                &source,
                &lines,
                &state.program,
            );
        }
    }
    inventory
}

#[allow(
    clippy::too_many_arguments,
    reason = "source and parse state are borrowed as one document"
)]
fn append_test_items(
    inventory: &mut Vec<serde_json::Value>,
    roots: &[PathBuf],
    path: &Path,
    uri: &Url,
    source: &str,
    lines: &[usize],
    program: &Program,
) {
    let relative = roots
        .first()
        .and_then(|root| path.strip_prefix(root).ok())
        .unwrap_or(path);
    let file = relative.to_string_lossy().replace('\\', "/");
    for test in discover_tests(program) {
        let span = authored_test_span(program, &test, path);
        inventory.push(serde_json::json!({
            "identity": format!("{file}::{}", test.name),
            "selector": format!("{}::{}", display_path(path), test.name),
            "uri": uri,
            "range": span_to_range(source, lines, &span),
            "ignored": test.ignored,
            "real_time": test.real_time,
        }));
    }
}

fn authored_test_span(
    program: &Program,
    test: &hew_analysis::test_discovery::TestDeclaration,
    source: &Path,
) -> hew_parser::ast::Span {
    let source = program
        .module_graph
        .as_ref()
        .and_then(|graph| {
            graph
                .item_source(&graph.root, test.item_ordinal)
                .or_else(|| graph.modules.get(&graph.root)?.source_paths.first())
        })
        .map_or(source, PathBuf::as_path);
    program
        .expansions
        .invocation_origin(source, &test.span)
        .map_or_else(|| test.span.clone(), |(_, span)| span)
}

#[expect(
    deprecated,
    reason = "SymbolInformation::deprecated field is deprecated in ls-types"
)]
fn collect_symbol_matches(
    uri: &Url,
    source: &str,
    lo: &[usize],
    symbols: &[SymbolInfo],
    query_lower: &str,
    container_name: Option<&str>,
    out: &mut Vec<SymbolInformation>,
) {
    for symbol in symbols {
        if query_lower.is_empty() || symbol.name.to_lowercase().contains(query_lower) {
            out.push(SymbolInformation {
                name: symbol.name.clone(),
                kind: analysis_symbol_kind_to_lsp(symbol.kind),
                tags: None,
                deprecated: None,
                location: Location {
                    uri: uri.clone(),
                    range: offset_range_to_lsp(
                        source,
                        lo,
                        symbol.selection_span.start,
                        symbol.selection_span.end,
                    ),
                },
                container_name: container_name.map(str::to_string),
            });
        }
        collect_symbol_matches(
            uri,
            source,
            lo,
            &symbol.children,
            query_lower,
            Some(&symbol.name),
            out,
        );
    }
}

pub(super) fn workspace_symbol_paths(
    documents: &DashMap<Url, DocumentState>,
    workspace_roots: &[PathBuf],
) -> Vec<PathBuf> {
    let mut paths = Vec::with_capacity(workspace_roots.len().saturating_add(documents.len()));

    if workspace_roots.is_empty() {
        paths.extend(open_document_paths(documents));
        paths.sort();
        return paths;
    }

    for root in workspace_roots {
        paths.extend(collect_hew_files(root));
    }
    paths.extend(
        open_document_paths(documents)
            .into_iter()
            .filter(|path| path_is_under_workspace_root(path, workspace_roots)),
    );
    paths.sort();
    paths
}

fn open_document_paths(documents: &DashMap<Url, DocumentState>) -> Vec<PathBuf> {
    let mut paths: Vec<PathBuf> = documents
        .iter()
        .filter_map(|entry| {
            entry
                .key()
                .to_checked_file_path()
                .map(std::borrow::Cow::into_owned)
        })
        .collect();
    paths.sort();
    paths
}

pub(super) fn collect_hew_files(root: &Path) -> Vec<PathBuf> {
    // This is a best-effort walk: I/O errors on any single entry are silently
    // skipped so that one unreadable subtree does not truncate the result.
    // It intentionally does NOT delegate to for_each_hew_file, which aborts on
    // the first error — aborting mid-walk would silently omit everything popped
    // from the stack after the failing entry.
    //
    // Symlink handling: the workspace root itself is allowed to be a symlink
    // (entry point); intra-tree symlinks are skipped to prevent cycles
    // (matches for_each_hew_file behaviour).
    let mut files = Vec::new();
    let mut stack = vec![root.to_path_buf()];
    let mut first = true;

    while let Some(path) = stack.pop() {
        // For the root (first iteration), follow symlinks to get the actual directory.
        // For all other paths, use symlink_metadata to avoid following intra-tree
        // symlinks (which could cause cycles).
        let metadata = if first {
            match std::fs::metadata(&path) {
                Ok(m) => m,
                Err(_) => continue,
            }
        } else {
            match std::fs::symlink_metadata(&path) {
                Ok(m) => m,
                Err(_) => continue,
            }
        };

        // Skip symlinks encountered during traversal (but not the root itself,
        // which was the entry point). This prevents directory cycles.
        if !first && metadata.is_symlink() {
            first = false;
            continue;
        }
        first = false;

        if metadata.is_file() {
            if path.extension().and_then(|ext| ext.to_str()) == Some("hew") {
                files.push(path);
            }
            continue;
        }

        if !metadata.is_dir() {
            continue;
        }

        if should_skip_workspace_dir(&path) {
            continue;
        }

        let Ok(entries) = std::fs::read_dir(&path) else {
            continue;
        };
        let mut children: Vec<PathBuf> = entries.flatten().map(|entry| entry.path()).collect();
        children.sort();
        for child in children.into_iter().rev() {
            stack.push(child);
        }
    }

    files
}

pub(super) fn should_skip_workspace_dir(path: &Path) -> bool {
    matches!(
        path.file_name().and_then(|name| name.to_str()),
        Some(".git" | "target" | ".worktree" | ".worktrees" | "worktrees")
    )
}

/// Find the workspace root for a URI: the nearest ancestor directory that
/// contains a `std/` subdirectory.  Returns `None` if no such ancestor exists.
pub(super) fn find_workspace_root_for_uri(uri: &Url) -> Option<PathBuf> {
    let mut dir = uri
        .to_checked_file_path()
        .and_then(|p| p.parent().map(Path::to_path_buf));
    while let Some(d) = dir {
        if d.join("std").is_dir() {
            return Some(d);
        }
        dir = d.parent().map(Path::to_path_buf);
    }
    None
}

/// Walk every `*.hew` file under `root`, calling `f` for each one.
///
/// Traversal rules:
/// - The workspace `root` itself is allowed to be a symlink (the entry
///   point) and will be traversed; `root` is canonicalized once at entry
///   to detect cycles by canonical inode. Any symlinks encountered *within*
///   the traversal are skipped to prevent directory cycles.
/// - Applies `should_skip_workspace_dir` to prune `.git`, `target`,
///   `.worktree`, `.worktrees`, and `worktrees` directories.
/// - I/O errors on `read_dir` or `symlink_metadata` are propagated as
///   `E` via `From<(PathBuf, io::Error)>`, carrying the path that
///   triggered the error so the caller can include it in the user-visible
///   message.
///
/// Returns `Ok(())` when all reachable files have been visited without
/// error, or `Err(e)` on the first I/O or visitor error.
pub(super) fn for_each_hew_file<E, F>(root: &Path, mut f: F) -> Result<(), E>
where
    E: From<(PathBuf, std::io::Error)>,
    F: FnMut(&Path) -> Result<(), E>,
{
    use rustc_hash::FxHashSet as VisitedSet;

    // Canonicalize the root once so we can detect cycles by canonical inode.
    // If canonicalization fails (e.g., root doesn't exist), use the original
    // path and rely on symlink_metadata to fail later.
    let canonical_root = std::fs::canonicalize(root).unwrap_or_else(|_| root.to_path_buf());

    let mut stack = vec![root.to_path_buf()];
    let mut visited: VisitedSet<std::path::PathBuf> = VisitedSet::default();
    visited.insert(canonical_root.clone());
    let mut first = true;

    while let Some(path) = stack.pop() {
        // For the root (first iteration), follow symlinks to get the actual directory.
        // For all other paths, use symlink_metadata to avoid following intra-tree
        // symlinks (which could cause cycles).
        let metadata = if first {
            std::fs::metadata(&path).map_err(|e| E::from((path.clone(), e)))?
        } else {
            std::fs::symlink_metadata(&path).map_err(|e| E::from((path.clone(), e)))?
        };

        // Skip symlinks encountered during traversal (but not the root itself,
        // which was the entry point). This prevents directory cycles.
        if !first && metadata.is_symlink() {
            first = false;
            continue;
        }
        first = false;

        if metadata.is_file() {
            if path.extension().and_then(|ext| ext.to_str()) == Some("hew") {
                f(&path)?;
            }
            continue;
        }

        if !metadata.is_dir() {
            continue;
        }

        if should_skip_workspace_dir(&path) {
            continue;
        }

        let entries = std::fs::read_dir(&path).map_err(|e| E::from((path.clone(), e)))?;
        let mut children: Vec<PathBuf> = Vec::new();
        for entry in entries {
            match entry {
                Ok(e) => children.push(e.path()),
                Err(e) => return Err(E::from((path.clone(), e))),
            }
        }
        children.sort();
        // Push in reverse so we pop in sorted order (deterministic, mirrors
        // the existing collect_hew_files stack order).
        for child in children.into_iter().rev() {
            // Skip symlinks to prevent cycles and avoid re-visiting real directories
            // via alternate symlink paths. Check is_symlink() before canonicalizing,
            // since canonicalize() will follow the symlink.
            if let Ok(child_metadata) = std::fs::symlink_metadata(&child) {
                if child_metadata.is_symlink() {
                    // Skip this symlink; we will visit the real directory when we
                    // encounter it at its real path.
                    continue;
                }
            }

            // Only descend into directories we haven't visited yet (by canonical path).
            if let Ok(canonical_child) = std::fs::canonicalize(&child) {
                if !visited.contains(&canonical_child) {
                    visited.insert(canonical_child);
                    stack.push(child);
                }
            } else {
                // If canonicalization fails, push anyway and let symlink_metadata
                // or read_dir report the actual error.
                stack.push(child);
            }
        }
    }

    Ok(())
}

fn path_is_under_workspace_root(path: &Path, workspace_roots: &[PathBuf]) -> bool {
    let normalized_path = normalize_workspace_path(path);
    workspace_roots
        .iter()
        .any(|root| normalized_path.starts_with(normalize_workspace_path(root)))
}

/// The URI the editor uses for `path`: an open view of the same file keeps its
/// own spelling, and a closed file keeps the spelling it was reached by.
fn editor_uri(path: &Path, documents: &DashMap<Url, DocumentState>) -> Option<Url> {
    Url::from_checked_file_path(path).map(|uri| open_document_uri(&uri, documents))
}

pub(super) fn normalize_workspace_path(path: &Path) -> PathBuf {
    resolved_physical_path(path).unwrap_or_else(|_| path.to_path_buf())
}
