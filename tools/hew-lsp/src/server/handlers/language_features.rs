use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::fmt::Write as _;

use dashmap::DashMap;
use hew_analysis::code_actions::{build_code_actions, machine_applicable_edits, DiagnosticInfo};
use hew_analysis::util::compute_line_offsets;
use tower_lsp_server::jsonrpc::Result;
use tower_lsp_server::ls_types::{
    CodeAction, CodeActionKind, CodeActionOrCommand, CodeActionParams, CodeActionResponse,
    CompletionItem, CompletionItemKind, CompletionItemLabelDetails, CompletionParams,
    CompletionResponse, Diagnostic, DocumentChanges, DocumentFormattingParams, DocumentLink,
    DocumentLinkParams, DocumentSymbol, DocumentSymbolParams, DocumentSymbolResponse,
    Documentation, FoldingRange, FoldingRangeKind, FoldingRangeParams, Hover, HoverContents,
    HoverParams, InlayHint, InlayHintKind, InlayHintLabel, InlayHintParams, InlayHintTooltip,
    InsertTextFormat, MarkupContent, MarkupKind, OneOf, OptionalVersionedTextDocumentIdentifier,
    ParameterInformation, ParameterLabel, Position, SemanticTokens, SemanticTokensParams,
    SemanticTokensResult, SignatureHelp, SignatureHelpParams, SignatureInformation,
    TextDocumentEdit, TextEdit, Uri as Url, WorkspaceEdit,
};
use tracing::warn;

use super::super::uri::FileUriExt as _;
use super::super::{
    analysis_tokens_to_lsp, build_document_links, internal_error, non_empty, offset_range_to_lsp,
    offset_to_line_col, position_to_offset, symbol_info_to_doc_symbol, to_lsp_completion,
    DocumentState, HewLanguageServer,
};

pub(crate) fn remove_unused_imports_kind() -> CodeActionKind {
    CodeActionKind::from(super::super::REMOVE_UNUSED_IMPORTS_KIND)
}

fn code_action_kind_matches_filter(
    kind: &CodeActionKind,
    requested_kinds: Option<&[CodeActionKind]>,
) -> bool {
    let Some(requested_kinds) = requested_kinds else {
        return true;
    };
    requested_kinds.iter().any(|requested| {
        kind.as_str() == requested.as_str()
            || (kind.as_str().starts_with(requested.as_str())
                && kind.as_str().as_bytes().get(requested.as_str().len()) == Some(&b'.'))
    })
}

pub(crate) fn lsp_inlay_hint_from_analysis(
    source: &str,
    line_offsets: &[usize],
    hint: hew_analysis::InlayHint,
) -> InlayHint {
    let (line, col) = offset_to_line_col(source, line_offsets, hint.offset);
    let tooltip = hint.label.clone();
    InlayHint {
        position: Position::new(
            u32::try_from(line).expect("line offsets fit in u32"),
            u32::try_from(col).expect("column offsets fit in u32"),
        ),
        label: InlayHintLabel::String(hint.label),
        kind: Some(match hint.kind {
            hew_analysis::InlayHintKind::Type => InlayHintKind::TYPE,
            hew_analysis::InlayHintKind::Parameter => InlayHintKind::PARAMETER,
        }),
        text_edits: None,
        tooltip: Some(InlayHintTooltip::String(tooltip)),
        padding_left: if hint.padding_left { Some(true) } else { None },
        padding_right: None,
        data: None,
    }
}

pub(crate) fn lsp_signature_help_from_analysis(
    result: hew_analysis::SignatureHelpResult,
) -> SignatureHelp {
    let active_parameter = result.active_parameter;
    let active_signature = result.active_signature;
    let signatures = result
        .signatures
        .into_iter()
        .map(|sig| {
            let params = sig
                .parameters
                .into_iter()
                .map(|p| ParameterInformation {
                    label: ParameterLabel::LabelOffsets([p.label_start, p.label_end]),
                    documentation: None,
                })
                .collect();
            let documentation = sig.documentation.map(|doc| {
                Documentation::MarkupContent(MarkupContent {
                    kind: MarkupKind::Markdown,
                    value: doc,
                })
            });
            SignatureInformation {
                label: sig.label,
                documentation,
                parameters: Some(params),
                active_parameter,
            }
        })
        .collect();
    SignatureHelp {
        signatures,
        active_signature,
        active_parameter,
    }
}

fn regenerate_action(diag: &Diagnostic) -> Option<CodeActionOrCommand> {
    if diag.code
        != Some(tower_lsp_server::ls_types::NumberOrString::String(
            "W_GENERATE_STALE".into(),
        ))
    {
        return None;
    }
    let root = diag.data.as_ref()?.get("generateRoot")?.as_str()?;
    Some(CodeActionOrCommand::CodeAction(CodeAction {
        title: "Regenerate Hew sources".into(),
        kind: Some(CodeActionKind::QUICKFIX),
        diagnostics: Some(vec![diag.clone()]),
        command: Some(tower_lsp_server::ls_types::Command {
            title: "Regenerate Hew sources".into(),
            command: super::super::GENERATE_COMMAND.into(),
            arguments: Some(vec![serde_json::json!(root)]),
        }),
        ..CodeAction::default()
    }))
}

fn diagnostic_info(uri: &Url, diag: &Diagnostic) -> Option<DiagnosticInfo> {
    let data = diag.data.as_ref()?;
    if data.get("sourceUri")?.as_str()? != uri.as_str() {
        return None;
    }
    serde_json::from_value(data.clone()).map_err(|error| {
        warn!(target: "hew-lsp", %error, "invalid structured diagnostic fixes; returning no actions");
    }).ok()
}

fn workspace_edit(
    uri: &Url,
    doc: &DocumentState,
    version: Option<i32>,
    edits: &[hew_analysis::RenameEdit],
) -> WorkspaceEdit {
    let edits = edits
        .iter()
        .map(|edit| OneOf::Left(lsp_text_edit(doc, edit)))
        .collect();
    WorkspaceEdit {
        document_changes: Some(DocumentChanges::Edits(vec![TextDocumentEdit {
            text_document: OptionalVersionedTextDocumentIdentifier {
                uri: uri.clone(),
                version,
            },
            edits,
        }])),
        ..WorkspaceEdit::default()
    }
}

fn lsp_text_edit(doc: &DocumentState, edit: &hew_analysis::RenameEdit) -> TextEdit {
    TextEdit {
        range: offset_range_to_lsp(
            &doc.source,
            &doc.line_offsets,
            edit.span.start,
            edit.span.end,
        ),
        new_text: edit.new_text.clone(),
    }
}

pub(crate) fn lsp_code_actions_for_diagnostics(
    uri: &Url,
    doc: &DocumentState,
    diagnostics: &[Diagnostic],
    requested_kinds: Option<&[CodeActionKind]>,
    version: Option<i32>,
) -> CodeActionResponse {
    let quick = code_action_kind_matches_filter(&CodeActionKind::QUICKFIX, requested_kinds);
    let remove_imports =
        code_action_kind_matches_filter(&remove_unused_imports_kind(), requested_kinds);
    let mut actions = Vec::new();
    let mut imports = Vec::new();
    let mut covered = Vec::new();
    for diag in diagnostics {
        if quick {
            if let Some(action) = regenerate_action(diag) {
                actions.push(action);
                continue;
            }
        }
        let unused = remove_imports
            && diag
                .data
                .as_ref()
                .and_then(|data| data.get("kind"))
                .and_then(serde_json::Value::as_str)
                == Some("UnusedImport");
        if !quick && !unused {
            continue;
        }
        let Some(info) = diagnostic_info(uri, diag) else {
            continue;
        };
        let fixes = build_code_actions(&doc.source, std::slice::from_ref(&info));
        if unused
            && info.fixes.len() == 1
            && matches!(fixes.as_slice(), [fix] if !fix.edits.is_empty()
            && fix.applicability == hew_parser::diagnostic::Applicability::MachineApplicable)
        {
            imports.push(info);
            covered.push(diag.clone());
        }
        if quick {
            for fix in fixes {
                actions.push(CodeActionOrCommand::CodeAction(CodeAction {
                    title: fix.title,
                    kind: Some(CodeActionKind::QUICKFIX),
                    diagnostics: Some(vec![diag.clone()]),
                    edit: Some(workspace_edit(uri, doc, version, &fix.edits)),
                    ..CodeAction::default()
                }));
            }
        }
    }

    // One versioned change for the whole request. As in hew fix, coalesce
    // shared edits and refuse the batch if distinct replacements overlap.
    if !imports.is_empty() {
        if let Ok(edits) = machine_applicable_edits(&doc.source, &imports) {
            actions.push(CodeActionOrCommand::CodeAction(CodeAction {
                title: "Remove unused imports".into(),
                kind: Some(remove_unused_imports_kind()),
                diagnostics: Some(covered),
                edit: Some(workspace_edit(uri, doc, version, &edits)),
                ..CodeAction::default()
            }));
        }
    }
    actions
}

pub(crate) fn completion(
    server: &HewLanguageServer,
    params: &CompletionParams,
) -> CompletionResponse {
    let uri = &params.text_document_position.text_document.uri;
    let position = params.text_document_position.position;
    let items = match server.documents.get(uri) {
        Some(doc) => {
            let offset = position_to_offset(&doc.source, &doc.line_offsets, position);
            if let Some(items) = import_completions(server, uri, &doc.source, offset)
                .or_else(|| selection_completions(server, uri, &doc.source, offset))
            {
                return CompletionResponse::Array(items);
            }
            let analysis_items = hew_analysis::completions::complete(
                &doc.source,
                &doc.parse_result,
                doc.type_output.as_ref(),
                offset,
            );
            let mut items: Vec<_> = analysis_items.into_iter().map(to_lsp_completion).collect();
            // Statement snippets belong only in the general keyword list.
            if items
                .iter()
                .any(|item| item.kind == Some(CompletionItemKind::KEYWORD))
            {
                append_concurrency_snippets(&mut items, &doc.source, offset);
            }
            if hew_analysis::completions::can_name_a_module(&doc.source, offset) {
                append_modules_to_import(server, uri, &doc, &mut items);
            }
            items
        }
        None => vec![],
    };
    CompletionResponse::Array(items)
}

/// Offer the modules the file could import, each adding its import. They come
/// after everything in scope, and none hides a name that is.
fn append_modules_to_import(
    server: &HewLanguageServer,
    uri: &Url,
    doc: &DocumentState,
    items: &mut Vec<CompletionItem>,
) {
    let in_scope: HashSet<_> = items.iter().map(|item| item.label.clone()).collect();
    // A list with neither statements nor types is for one construct's members.
    if !in_scope.contains("let") && !in_scope.contains("Vec") {
        return;
    }
    let Some(importer) = uri.to_checked_file_path() else {
        return;
    };
    for module in hew_compile::importable_modules(&importer, &module_options(server)) {
        let name = module.rsplit('.').next().unwrap_or(&module);
        // Importing a program's entry file is never what is meant.
        if name == "main"
            || in_scope.contains(name)
            || hew_analysis::completions::imports_name(&doc.parse_result, name)
        {
            continue;
        }
        items.push(CompletionItem {
            label: name.to_string(),
            label_details: Some(CompletionItemLabelDetails {
                detail: None,
                description: Some(format!("import {module}")),
            }),
            detail: Some(format!("import {module};")),
            kind: Some(CompletionItemKind::MODULE),
            sort_text: Some(format!("9_{name}")),
            additional_text_edits: Some(vec![lsp_text_edit(doc, &import_edit(doc, &module))]),
            ..CompletionItem::default()
        });
    }
}

fn import_edit(doc: &DocumentState, module: &str) -> hew_analysis::RenameEdit {
    let (offset, before, after) =
        hew_analysis::completions::import_insertion(&doc.source, &doc.parse_result);
    hew_analysis::RenameEdit {
        span: hew_analysis::OffsetSpan {
            start: offset,
            end: offset,
        },
        new_text: format!("{before}import {module};{after}"),
    }
}

/// An import for each unknown name in `diagnostics` that a module answers to.
fn import_actions(
    server: &HewLanguageServer,
    uri: &Url,
    doc: &DocumentState,
    diagnostics: &[Diagnostic],
    version: i32,
) -> CodeActionResponse {
    let unknown: Vec<_> = diagnostics
        .iter()
        .filter(|diagnostic| {
            diagnostic
                .data
                .as_ref()
                .and_then(|data| data.get("kind"))
                .and_then(serde_json::Value::as_str)
                .is_some_and(|kind| matches!(kind, "E_UNDEFINED_VARIABLE" | "E_UNDEFINED_TYPE"))
        })
        .filter_map(|diagnostic| {
            let start = position_to_offset(&doc.source, &doc.line_offsets, diagnostic.range.start);
            let written = doc.source.get(start..)?;
            let end = written
                .find(|c: char| !c.is_alphanumeric() && c != '_')
                .unwrap_or(written.len());
            let name = &written[..end];
            (!hew_analysis::completions::imports_name(&doc.parse_result, name))
                .then_some((diagnostic, name))
        })
        .collect();
    if unknown.is_empty() {
        return vec![];
    }
    let Some(importer) = uri.to_checked_file_path() else {
        return vec![];
    };
    let modules = hew_compile::importable_modules(&importer, &module_options(server));
    let mut actions = Vec::new();
    for (diagnostic, name) in unknown {
        for module in &modules {
            if module.rsplit('.').next() == Some(name) {
                actions.push(CodeActionOrCommand::CodeAction(CodeAction {
                    title: format!("Import `{module}`"),
                    kind: Some(CodeActionKind::QUICKFIX),
                    diagnostics: Some(vec![diagnostic.clone()]),
                    edit: Some(workspace_edit(
                        uri,
                        doc,
                        Some(version),
                        &[import_edit(doc, module)],
                    )),
                    ..CodeAction::default()
                }));
            }
        }
    }
    actions
}

fn module_options(server: &HewLanguageServer) -> hew_compile::FrontendOptions {
    hew_compile::FrontendOptions {
        pkg_path: server.extra_pkg_paths.first().cloned(),
        ..hew_compile::FrontendOptions::default()
    }
}

/// The modules that can continue the import path being typed at `offset`.
fn import_completions(
    server: &HewLanguageServer,
    uri: &Url,
    source: &str,
    offset: usize,
) -> Option<Vec<CompletionItem>> {
    let line = source[..offset].rsplit('\n').next()?.trim_start();
    let typed = line
        .strip_prefix("pub ")
        .unwrap_or(line)
        .trim_start()
        .strip_prefix("import ")?
        .trim_start();
    if !typed
        .chars()
        .all(|character| character.is_alphanumeric() || matches!(character, '_' | '.'))
    {
        return None;
    }
    let prefix = typed
        .rsplit_once('.')
        .map_or_else(Vec::new, |(prefix, _)| prefix.split('.').collect());
    let importer = uri.to_checked_file_path()?;
    Some(
        hew_compile::importable_segments(&importer, &prefix, &module_options(server))
            .into_iter()
            .map(|label| CompletionItem {
                label,
                kind: Some(CompletionItemKind::MODULE),
                ..CompletionItem::default()
            })
            .collect(),
    )
}

/// The public names of the module whose import selection `offset` is in, as in
/// `import orders.{Order, `, without the ones it lists already.
fn selection_completions(
    server: &HewLanguageServer,
    uri: &Url,
    source: &str,
    offset: usize,
) -> Option<Vec<CompletionItem>> {
    let (before, listed) = source[..offset].rsplit_once('{')?;
    if listed.contains(['}', ';']) {
        return None;
    }
    let path = before
        .rsplit('\n')
        .next()?
        .trim_start()
        .trim_start_matches("pub ")
        .trim_start()
        .strip_prefix("import ")?
        .trim()
        .strip_suffix('.')?;
    let parsed = hew_parser::parse(&format!("import {path};"));
    let [(hew_parser::ast::Item::Import(import), _)] = parsed.program.items.as_slice() else {
        return None;
    };
    let entry = super::super::navigation::compute_import_uri(
        uri,
        import,
        server.documents.iter().map(|entry| entry.key().clone()),
        &server.extra_pkg_paths,
    )?
    .to_checked_file_path()?
    .into_owned();
    // The files beside a directory module's entry are part of it.
    let directory = entry.parent()?;
    let mut files = vec![entry.clone()];
    if directory.file_name() == entry.file_stem() {
        files.extend(
            std::fs::read_dir(directory)
                .into_iter()
                .flatten()
                .flatten()
                .map(|file| file.path())
                .filter(|file| {
                    let name = file.file_stem().and_then(std::ffi::OsStr::to_str);
                    *file != entry
                        && file.extension().is_some_and(|extension| extension == "hew")
                        && name.is_some_and(|name| !name.ends_with("_test"))
                }),
        );
    }
    let mut offered: HashSet<_> = listed
        .rsplit_once(',')
        .map_or("", |(names, _)| names)
        .split(',')
        .filter_map(|name| name.split_whitespace().next())
        .map(str::to_string)
        .collect();
    let mut items = Vec::new();
    for file in files {
        let Some(text) = super::super::analysis::source_for_path(&file, &server.documents) else {
            continue;
        };
        items.extend(
            hew_analysis::completions::public_items(&hew_parser::parse(&text))
                .into_iter()
                .filter(|item| offered.insert(item.label.clone()))
                .map(to_lsp_completion),
        );
    }
    Some(items)
}

pub(super) fn append_concurrency_snippets(
    items: &mut Vec<CompletionItem>,
    source: &str,
    offset: usize,
) {
    if !should_offer_concurrency_snippets(source, offset) {
        return;
    }
    for (label, insert_text, detail) in [
        (
            "stream.pipe...",
            "let (${1:tx}, ${2:rx}): (stream.Sink<${3:string}>, stream.Stream<${3:string}>) = match stream.pipe(${4:capacity}) { .Ok(pair) => pair, .Err(error) => panic(to_string(error)), };",
            "let (tx, rx) = match stream.pipe(capacity) { .Ok(pair) => pair, .Err(error) => panic(to_string(error)), };",
        ),
        (
            "rx.recv...",
            "match ${1:rx}.recv() {\n\t.Some(${2:value}) => ${3:expr},\n\t.None => ${0:closed_expr},\n}",
            "rx.recv()",
        ),
        (
            "select rx.recv...",
            "select {\n\t${1:item} from ${2:rx}.recv() => ${3:expr},\n\tafter ${4:duration} => ${0:timeout_expr},\n}",
            "select { item from rx.recv() => ..., after duration => ... }",
        ),
    ] {
        if items.iter().any(|item| item.label == label) {
            continue;
        }
        items.push(CompletionItem {
            label: label.to_string(),
            kind: Some(CompletionItemKind::SNIPPET),
            detail: Some(detail.to_string()),
            insert_text: Some(insert_text.to_string()),
            insert_text_format: Some(InsertTextFormat::SNIPPET),
            sort_text: Some(format!("5_{label}")),
            ..Default::default()
        });
    }
}

fn should_offer_concurrency_snippets(source: &str, offset: usize) -> bool {
    if offset > source.len() {
        return false;
    }
    let mut offset = offset;
    while offset > 0 && !source.is_char_boundary(offset) {
        offset -= 1;
    }

    let line_start = source[..offset].rfind('\n').map_or(0, |idx| idx + 1);
    let prefix = &source[line_start..offset];
    let mut in_string = false;
    let mut escaped = false;
    let mut chars = prefix.chars().peekable();
    while let Some(ch) = chars.next() {
        if in_string {
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == '"' {
                in_string = false;
            }
            continue;
        }
        if ch == '"' {
            in_string = true;
            continue;
        }
        if ch == '/' && chars.peek() == Some(&'/') {
            return false;
        }
    }
    if in_string {
        return false;
    }

    let trimmed = prefix.trim_end();
    let mut boundary = trimmed.len();
    while boundary > 0 {
        let ch = trimmed[..boundary]
            .chars()
            .next_back()
            .expect("boundary is not empty");
        if ch == '_' || ch.is_ascii_alphanumeric() {
            boundary -= ch.len_utf8();
        } else {
            break;
        }
    }

    trimmed[..boundary]
        .chars()
        .next_back()
        .is_none_or(|ch| ch != '.')
}

pub(crate) fn hover(server: &HewLanguageServer, params: &HoverParams) -> Option<Hover> {
    let uri = &params.text_document_position_params.text_document.uri;
    let position = params.text_document_position_params.position;

    let doc = server.documents.get(uri)?;
    let offset = position_to_offset(&doc.source, &doc.line_offsets, position);

    let read =
        |path: &std::path::Path| super::super::analysis::source_for_path(path, &server.documents);
    let result = hew_analysis::hover::hover_in_project(
        &doc.source,
        &doc.parse_result,
        doc.type_output.as_ref(),
        offset,
        Some(&read),
    );
    let generated = super::super::navigation::generated_expansion_at(uri, &doc, offset);
    let cost_matches = matching_cost_events(doc.cost_report.as_ref(), offset);
    if result.is_none() && generated.is_none() && cost_matches.is_empty() {
        return None;
    }
    let range = result
        .as_ref()
        .and_then(|result| result.span)
        .or_else(|| {
            cost_matches
                .first()
                .and_then(|event| event.byte_span.as_ref())
                .map(|span| hew_analysis::OffsetSpan {
                    start: span.start,
                    end: span.end,
                })
        })
        .map(|s| offset_range_to_lsp(&doc.source, &doc.line_offsets, s.start, s.end));
    let mut contents = result.map_or_else(String::new, |result| result.contents);
    if let Some(expansion) = generated {
        use super::super::uri::FileUriExt;
        use hew_parser::macro_syntax::Origin;
        let (Origin::Caller { file, span } | Origin::Template { file, span }) =
            &expansion.definition;
        let source = super::super::analysis::source_for_path(file, &server.documents)?;
        let line = one_based_line_for_offset(&source, span.start);
        let target = tower_lsp_server::ls_types::Uri::from_checked_file_path(file)?;
        let _ = write!(
            contents,
            "\n\nGenerated by [`{}!`]({}#L{line}).",
            expansion.name,
            target.as_str()
        );
    }
    if !cost_matches.is_empty() {
        if !contents.is_empty() {
            contents.push_str("\n\n---\n\n");
        }
        contents.push_str("**Compiler costs:**");
        let mut shown = HashSet::default();
        for line in cost_matches.into_iter().map(cost_hover_line) {
            if shown.insert(line.clone()) {
                let _ = write!(contents, "\n- {line}");
            }
        }
    }
    Some(Hover {
        contents: HoverContents::Markup(MarkupContent {
            kind: MarkupKind::Markdown,
            value: contents,
        }),
        range,
    })
}

pub(crate) fn document_symbol(
    server: &HewLanguageServer,
    params: &DocumentSymbolParams,
) -> Option<DocumentSymbolResponse> {
    let uri = &params.text_document.uri;
    let doc = server.documents.get(uri)?;

    let analysis_symbols =
        hew_analysis::symbols::build_document_symbols(&doc.source, &doc.parse_result);
    let symbols: Vec<DocumentSymbol> = analysis_symbols
        .into_iter()
        .map(|s| symbol_info_to_doc_symbol(&doc.source, &doc.line_offsets, s))
        .collect();
    Some(DocumentSymbolResponse::Nested(symbols))
}

pub(crate) fn semantic_tokens_full(
    server: &HewLanguageServer,
    params: &SemanticTokensParams,
) -> Result<Option<SemanticTokensResult>> {
    let uri = &params.text_document.uri;
    let Some(doc) = server.documents.get(uri) else {
        return Ok(None);
    };
    let analysis_tokens = hew_analysis::semantic_tokens::build_semantic_tokens_with_analysis(
        &doc.source,
        &doc.parse_result,
        doc.type_output.as_ref(),
    );
    let tokens = analysis_tokens_to_lsp(&doc.source, &doc.line_offsets, &analysis_tokens)
        .map_err(|error| internal_error(error.message()))?;
    Ok(Some(SemanticTokensResult::Tokens(SemanticTokens {
        result_id: None,
        data: tokens,
    })))
}

pub(crate) fn document_link(
    server: &HewLanguageServer,
    params: &DocumentLinkParams,
) -> Option<Vec<DocumentLink>> {
    let uri = &params.text_document.uri;
    let doc = server.documents.get(uri)?;

    let links = build_document_links(
        uri,
        &doc.source,
        &doc.line_offsets,
        &doc.parse_result,
        &server.extra_pkg_paths,
    );
    non_empty(links)
}

pub(crate) fn inlay_hint(
    server: &HewLanguageServer,
    params: &InlayHintParams,
) -> Option<Vec<InlayHint>> {
    let uri = &params.text_document.uri;
    let doc = server.documents.get(uri)?;
    let tc = doc.type_output.as_ref()?;

    let analysis_hints =
        hew_analysis::inlay_hints::build_inlay_hints(&doc.source, &doc.parse_result, tc);
    let mut lsp_hints: Vec<InlayHint> = analysis_hints
        .into_iter()
        .map(|hint| lsp_inlay_hint_from_analysis(&doc.source, &doc.line_offsets, hint))
        .filter(|hint| position_in_range(hint.position, params.range))
        .collect();
    if server
        .cost_inlay_hints
        .load(std::sync::atomic::Ordering::Relaxed)
    {
        if let Some(report) = &doc.cost_report {
            for event in &report.events {
                if let Some(hint) = lsp_cost_inlay_hint(&doc.source, &doc.line_offsets, event) {
                    if position_in_range(hint.position, params.range) {
                        lsp_hints.push(hint);
                    }
                }
            }
        }
    }
    non_empty(lsp_hints)
}

fn position_in_range(position: Position, range: tower_lsp_server::ls_types::Range) -> bool {
    (position.line > range.start.line
        || (position.line == range.start.line && position.character >= range.start.character))
        && (position.line < range.end.line
            || (position.line == range.end.line && position.character < range.end.character))
}

/// The costs of the smallest piece of code at the cursor that has any. What an
/// enclosing statement costs says nothing about the word there.
fn matching_cost_events(
    report: Option<&hew_compile::CostReport>,
    offset: usize,
) -> Vec<&hew_compile::CostEvent> {
    let events = |at_end: bool| {
        report
            .into_iter()
            .flat_map(|report| &report.events)
            .filter_map(move |event| {
                let span = event.byte_span.as_ref()?;
                let holds = span.start <= offset
                    && (offset < span.end || offset == span.start || at_end && offset == span.end);
                holds.then_some((span.end - span.start, event))
            })
            .collect::<Vec<_>>()
    };
    let mut found = events(false);
    if found.is_empty() {
        found = events(true);
    }
    let narrowest = found.iter().map(|(length, _)| *length).min();
    found
        .into_iter()
        .filter(|(length, _)| Some(*length) == narrowest)
        .map(|(_, event)| event)
        .collect()
}

fn cost_inlay_label(event: &hew_compile::CostEvent) -> String {
    match (&event.subject, event.category_kind) {
        (Some(subject), hew_compile::CostCategory::Copy | hew_compile::CostCategory::Close) => {
            format!("[{} {subject}: {}]", event.category, event.detail)
        }
        _ => format!("[{}: {}]", event.category, event.detail),
    }
}

fn cost_hover_line(event: &hew_compile::CostEvent) -> String {
    let head = match (&event.subject, event.category_kind) {
        (Some(subject), hew_compile::CostCategory::Copy | hew_compile::CostCategory::Close) => {
            format!("`{} {subject}`", event.category)
        }
        _ => format!("`{}`", event.category),
    };
    if event.generic_args.is_empty() {
        format!("{head} — {} (`{}`)", event.detail, event.action)
    } else {
        format!(
            "{head} — {} (`{}`, `[{}]`)",
            event.detail,
            event.action,
            event.generic_args.join(", ")
        )
    }
}

fn lsp_cost_inlay_hint(
    source: &str,
    line_offsets: &[usize],
    event: &hew_compile::CostEvent,
) -> Option<InlayHint> {
    let span = event.byte_span.as_ref()?;
    let (line, col) = offset_to_line_col(source, line_offsets, span.start);
    Some(InlayHint {
        position: Position::new(
            u32::try_from(line).expect("line offsets fit in u32"),
            u32::try_from(col).expect("column offsets fit in u32"),
        ),
        label: InlayHintLabel::String(cost_inlay_label(event)),
        kind: None,
        text_edits: None,
        tooltip: Some(InlayHintTooltip::String(cost_hover_line(event))),
        padding_left: None,
        padding_right: Some(true),
        data: None,
    })
}

pub(crate) fn signature_help(
    server: &HewLanguageServer,
    params: &SignatureHelpParams,
) -> Option<SignatureHelp> {
    let uri = &params.text_document_position_params.text_document.uri;
    let position = params.text_document_position_params.position;
    let doc = server.documents.get(uri)?;
    let tc = doc.type_output.as_ref()?;
    let offset = position_to_offset(&doc.source, &doc.line_offsets, position);
    let result = hew_analysis::signature_help::build_signature_help(&doc.source, tc, offset)?;
    Some(lsp_signature_help_from_analysis(result))
}

pub(crate) fn code_action(
    server: &HewLanguageServer,
    params: &CodeActionParams,
) -> CodeActionResponse {
    let Ok(open) = server.open_documents.read() else {
        return vec![];
    };
    let mut actions = code_action_response(&server.documents, &open, params);
    let uri = &params.text_document.uri;
    let only = params.context.only.as_deref();
    if code_action_kind_matches_filter(&CodeActionKind::QUICKFIX, only) {
        if let (Some(doc), Some(authored)) = (server.documents.get(uri), open.get(uri)) {
            if authored.source == doc.source {
                let diagnostics = &params.context.diagnostics;
                actions.extend(import_actions(
                    server,
                    uri,
                    &doc,
                    diagnostics,
                    authored.version,
                ));
            }
        }
    }
    actions
}

pub(crate) fn code_action_response(
    documents: &DashMap<Url, DocumentState>,
    open: &HashMap<Url, super::super::OpenDocument>,
    params: &CodeActionParams,
) -> CodeActionResponse {
    let uri = &params.text_document.uri;
    let Some(doc) = documents.get(uri) else {
        warn!(
            target: "hew-lsp",
            uri = uri.as_str(),
            "code action requested for unknown document; returning empty response"
        );
        return vec![];
    };

    let Some(authored) = open
        .get(uri)
        .filter(|authored| authored.source == doc.source)
    else {
        return vec![];
    };
    lsp_code_actions_for_diagnostics(
        uri,
        &doc,
        &params.context.diagnostics,
        params.context.only.as_deref(),
        Some(authored.version),
    )
}

pub(crate) fn folding_range(
    server: &HewLanguageServer,
    params: &FoldingRangeParams,
) -> Option<Vec<FoldingRange>> {
    let uri = &params.text_document.uri;
    let doc = server.documents.get(uri)?;

    let analysis_ranges = hew_analysis::folding::build_folding_ranges_with_offsets(
        &doc.parse_result,
        &doc.line_offsets,
    );
    let lsp_ranges: Vec<FoldingRange> = analysis_ranges
        .into_iter()
        .map(|r| FoldingRange {
            start_line: r.start_line,
            start_character: None,
            end_line: r.end_line,
            end_character: None,
            kind: Some(match r.kind {
                hew_analysis::FoldingKind::Region => FoldingRangeKind::Region,
                hew_analysis::FoldingKind::Imports => FoldingRangeKind::Imports,
                hew_analysis::FoldingKind::Comment => FoldingRangeKind::Comment,
            }),
            collapsed_text: None,
        })
        .collect();
    non_empty(lsp_ranges)
}

/// Format the document as one whole-document edit. `Err` carries the
/// message to show when the formatter refuses to rewrite the document, so
/// the refusal reaches the user instead of passing silently.
///
/// Editors format on save under a short deadline, and formatting needs only
/// the text, so this parses the open buffer instead of waiting for analysis.
pub(crate) fn formatting(
    server: &HewLanguageServer,
    params: &DocumentFormattingParams,
) -> std::result::Result<Option<Vec<TextEdit>>, String> {
    let uri = &params.text_document.uri;
    let open = server
        .open_documents
        .read()
        .ok()
        .and_then(|open| Some(open.get(uri)?.source.clone()));
    let Some(source) = open else {
        return Ok(None);
    };
    if hew_pkg::generate::is_generated(&source) {
        return Ok(Some(vec![]));
    }
    let program = hew_parser::parse(&source).program;
    let formatted = hew_parser::fmt::format_checked(&source, &program)
        .map_err(|e| format!("hew fmt left the file unchanged: {e}"))?;
    if formatted == source {
        // Already canonical: signal success with an empty edit list.
        return Ok(Some(vec![]));
    }
    // Whole-document replacement. Use offset_range_to_lsp — not source.len() as raw bytes —
    // so that the LSP Position::character field is UTF-16 code units, as the spec requires.
    let range = offset_range_to_lsp(&source, &compute_line_offsets(&source), 0, source.len());
    Ok(Some(vec![TextEdit {
        range,
        new_text: formatted,
    }]))
}

/// Count 1-based line number at `offset` using raw bytes so mid-character
/// UTF-8 or out-of-range offsets never panic.
#[expect(
    clippy::naive_bytecount,
    reason = "hover prefix scan does not warrant an extra bytecount dependency"
)]
fn one_based_line_for_offset(source: &str, offset: usize) -> usize {
    source.as_bytes()[..offset.min(source.len())]
        .iter()
        .filter(|&&byte| byte == b'\n')
        .count()
        + 1
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn concurrency_snippets_cover_pipe_recv_and_select_surfaces() {
        let mut items = Vec::new();
        append_concurrency_snippets(&mut items, "", 0);

        let labels: Vec<_> = items.iter().map(|item| item.label.as_str()).collect();
        assert!(labels.contains(&"stream.pipe..."));
        assert!(labels.contains(&"rx.recv..."));
        assert!(labels.contains(&"select rx.recv..."));

        let snippets: Vec<_> = items
            .iter()
            .map(|item| item.insert_text.as_deref().unwrap_or_default())
            .collect();
        assert!(snippets.iter().any(|text| text.contains("stream.pipe(")));
        assert!(snippets
            .iter()
            .any(|text| text.contains("match ${1:rx}.recv()")));
        assert!(snippets
            .iter()
            .any(|text| text.contains("from ${2:rx}.recv()")));

        let original_len = items.len();
        append_concurrency_snippets(&mut items, "", 0);
        assert_eq!(items.len(), original_len, "snippets must not duplicate");
    }

    #[test]
    fn concurrency_snippets_skip_member_string_and_comment_contexts() {
        for (source, offset) in [
            ("fn main() { rx. }", "fn main() { rx.".len()),
            ("fn main() { rx.rec }", "fn main() { rx.rec".len()),
            ("fn main() { \"rx", "fn main() { \"rx".len()),
            ("fn main() { // rx", "fn main() { // rx".len()),
        ] {
            let mut items = Vec::new();
            append_concurrency_snippets(&mut items, source, offset);
            assert!(
                items.is_empty(),
                "concurrency snippets should be gated out at offset {offset} in {source:?}"
            );
        }
    }

    #[test]
    fn one_based_line_for_offset_handles_mid_utf8_and_oob() {
        let source = "café\n—\n🦀";
        for offset in 0..=source.len() + 5 {
            let line = one_based_line_for_offset(source, offset);
            assert!((1..=3).contains(&line));
        }
        assert_eq!(one_based_line_for_offset(source, 0), 1);
        let crab = source.find('🦀').expect("emoji present");
        assert_eq!(one_based_line_for_offset(source, crab + 2), 3);
        assert_eq!(one_based_line_for_offset(source, source.len() + 100), 3);
    }

    #[test]
    fn should_offer_concurrency_snippets_handles_mid_utf8_offsets() {
        let source = "fn main() { /* café — 🦀 */ ";
        for offset in 0..=source.len() + 4 {
            let _ = should_offer_concurrency_snippets(source, offset);
        }
    }
}
