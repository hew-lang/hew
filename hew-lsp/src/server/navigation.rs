use std::collections::{HashMap, HashSet};
use std::path::PathBuf;

use dashmap::DashMap;
use hew_analysis::util::compute_line_offsets;
use hew_parser::ast::{ImportDecl, Item, Span};
use hew_parser::ParseResult;
use tower_lsp_server::ls_types::{
    DocumentLink, Location, PrepareRenameResponse, Range, TextEdit, Uri as Url, WorkspaceEdit,
};

use super::uri::{resolved_physical_path, same_source_file, source_file_key, FileUriExt};
use super::workspace_index::WorkspaceIndex;
use super::{offset_range_to_lsp, span_to_range, DocumentState};

// ── Helpers ──────────────────────────────────────────────────────────

/// Load source code from a URI, returning a `RenameError::Io` on any I/O or
/// URI-conversion failure. Encapsulates the "could not convert URI to file path"
/// and "could not read source file" error patterns.
fn read_source_or_io_error(uri: &Url) -> Result<String, hew_analysis::RenameError> {
    let path = uri
        .to_checked_file_path()
        .ok_or_else(|| hew_analysis::RenameError::Io {
            path: uri.as_str().to_string(),
            message: "could not convert URI to file path".to_string(),
        })?;
    std::fs::read_to_string(&path).map_err(|e| hew_analysis::RenameError::Io {
        path: path.display().to_string(),
        message: e.to_string(),
    })
}

// ── Go-to-definition ─────────────────────────────────────────────────

pub(super) fn macro_definition_locations(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    documents: &DashMap<Url, DocumentState>,
) -> Option<Vec<Location>> {
    use hew_parser::macro_syntax::Origin;
    let program = doc.expanded_program.as_ref()?;
    let map = &program.expansions;
    let location = |origin: &Origin| -> Option<Location> {
        let (Origin::Caller { file, span } | Origin::Template { file, span }) = origin;
        let (file, span) = map
            .source_origin(file, span)
            .unwrap_or_else(|| (file.clone(), span.clone()));
        let target_uri = Url::from_checked_file_path(&file)?;
        let source = super::analysis::source_for_path(&file, documents)?;
        let lines = compute_line_offsets(&source);
        Some(Location {
            uri: target_uri,
            range: offset_range_to_lsp(&source, &lines, span.start, span.end),
        })
    };
    for expansion in &map.expansions {
        let (Origin::Caller { file, span } | Origin::Template { file, span }) = &expansion.callee;
        if span.contains(&offset)
            && Url::from_checked_file_path(file)
                .is_some_and(|target| same_source_file(uri, &target))
        {
            return location(&expansion.definition).map(|target| vec![target]);
        }
    }
    if let Some(expansion) = generated_expansion_at(uri, doc, offset) {
        let mut locations = Vec::new();
        if let Some(invocation) = location(&expansion.invocation) {
            locations.push(invocation);
        }
        if let Some(definition) = location(&expansion.definition) {
            if !locations.contains(&definition) {
                locations.push(definition);
            }
        }
        return (!locations.is_empty()).then_some(locations);
    }
    None
}

pub(super) fn generated_expansion_at<'a>(
    uri: &Url,
    doc: &'a DocumentState,
    offset: usize,
) -> Option<&'a hew_parser::macro_syntax::Expansion> {
    let map = &doc.expanded_program.as_ref()?.expansions;
    let output = doc.type_output.as_ref()?;
    let resolution = hew_analysis::identity::resolution_at(output, 0, offset)
        .map(|(_, resolution)| resolution)
        .or_else(|| {
            output
                .resolutions
                .iter()
                .filter_map(|(key, resolution)| {
                    let source =
                        source_file_key(&source_uri_for_module_idx(uri, doc, key.module_idx)?);
                    let source = source.to_checked_file_path()?;
                    let (file, span) = map.source_origin(&source, &(key.start..key.end))?;
                    (span.contains(&offset)
                        && Url::from_checked_file_path(&file)
                            .is_some_and(|target| same_source_file(uri, &target)))
                    .then_some((span.len(), *resolution))
                })
                .min_by_key(|(length, _)| *length)
                .map(|(_, resolution)| resolution)
        })?;
    let target = hew_analysis::identity::declaration_target(output, resolution)?;
    let span = target.occurrence.span();
    let source = target.source.as_deref()?;
    map.expansions
        .iter()
        .find(|expansion| expansion.file == source && expansion.synthetic.contains(&span.start))
}

fn checked_resolution_at(
    doc: &DocumentState,
    offset: usize,
) -> Option<(
    hew_analysis::OffsetSpan,
    hew_types::check::scope::Resolution,
)> {
    let output = doc.type_output.as_ref()?;
    hew_analysis::identity::resolution_at(output, 0, offset)
        .filter(|(span, resolution)| {
            !matches!(resolution, hew_types::check::scope::Resolution::Local(_))
                || hew_analysis::identity::is_identifier_span(&doc.source, *span)
        })
        .or_else(|| {
            hew_analysis::identity::declaration_at(output, &doc.source, &doc.parse_result, offset)
                .filter(|(_, resolution)| {
                    matches!(resolution, hew_types::check::scope::Resolution::Field(_, _))
                        || hew_analysis::identity::is_actor_method(output, *resolution)
                })
        })
}

/// Resolve a checked source segment to its declaration. The checker carries
/// both the declaration identity and source module, so equal spellings and
/// equal byte offsets in imported files cannot redirect this lookup.
pub(super) fn identity_definition_location(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    documents: &DashMap<Url, DocumentState>,
) -> Option<Location> {
    let output = doc.type_output.as_ref()?;
    let (selected_span, resolution) = checked_resolution_at(doc, offset)?;
    if let hew_types::check::scope::Resolution::Local(_) = resolution {
        let spelling = doc.source.get(selected_span.start..selected_span.end)?;
        let span = hew_analysis::identity::reference_spans(output, 0, resolution)
            .into_iter()
            .find(|span| doc.source.get(span.start..span.end) == Some(spelling))?;
        return Some(Location {
            uri: uri.clone(),
            range: offset_range_to_lsp(&doc.source, &doc.line_offsets, span.start, span.end),
        });
    }
    let target = hew_analysis::identity::declaration_target(output, resolution)?;
    declaration_location(uri, doc, &target, documents)
}

/// Map a checker-owned declaration through the current buffer or its source file.
pub(super) fn declaration_location(
    uri: &Url,
    doc: &DocumentState,
    target: &hew_analysis::identity::DeclarationTarget,
    documents: &DashMap<Url, DocumentState>,
) -> Option<Location> {
    let target_uri = target
        .source
        .as_deref()
        .and_then(Url::from_checked_file_path)
        .unwrap_or_else(|| uri.clone());
    if same_source_file(&target_uri, uri) {
        let span =
            hew_analysis::identity::declaration_name_span(&doc.source, &doc.parse_result, target)?;
        return Some(Location {
            uri: uri.clone(),
            range: offset_range_to_lsp(&doc.source, &doc.line_offsets, span.start, span.end),
        });
    }
    let target_uri = super::analysis::open_document_uri(&target_uri, documents);
    if let Some(target_doc) = documents.get(&target_uri) {
        let span = hew_analysis::identity::declaration_name_span(
            &target_doc.source,
            &target_doc.parse_result,
            target,
        )?;
        return Some(Location {
            uri: target_uri,
            range: offset_range_to_lsp(
                &target_doc.source,
                &target_doc.line_offsets,
                span.start,
                span.end,
            ),
        });
    }
    let source = std::fs::read_to_string(target.source.as_ref()?).ok()?;
    let parsed = hew_parser::parse(&source);
    let span = hew_analysis::identity::declaration_name_span(&source, &parsed, target)?;
    let offsets = hew_analysis::util::compute_line_offsets(&source);
    Some(Location {
        uri: target_uri,
        range: offset_range_to_lsp(&source, &offsets, span.start, span.end),
    })
}

/// Use the checker's identity for occurrences in the current source unit.
/// Other files retain the import-aware workspace path until their checker
/// module indices and unsaved buffers are joined by one project analysis.
pub(super) fn identity_reference_locations(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    include_declaration: bool,
    documents: &DashMap<Url, DocumentState>,
) -> Option<Vec<Location>> {
    let output = doc.type_output.as_ref()?;
    let (selected_span, resolution) = checked_resolution_at(doc, offset)?;
    if !matches!(
        resolution,
        hew_types::check::scope::Resolution::Field(_, _)
            | hew_types::check::scope::Resolution::Local(_)
    ) && !hew_analysis::identity::is_actor_method(output, resolution)
    {
        return None;
    }
    let declaration = identity_definition_location(uri, doc, offset, documents);
    let mut locations = Vec::new();
    let local_spelling = matches!(resolution, hew_types::check::scope::Resolution::Local(_))
        .then(|| doc.source.get(selected_span.start..selected_span.end))
        .flatten();
    let occurrences = hew_analysis::identity::all_reference_spans(output, resolution)
        .into_iter()
        .chain(hew_analysis::identity::all_shorthand_label_spans(
            output, resolution,
        ));
    for (module_idx, span) in occurrences {
        let Some(source_uri) = source_uri_for_module_idx(uri, doc, module_idx) else {
            continue;
        };
        let source = if source_uri == *uri {
            doc.source.clone()
        } else {
            let Some(path) = source_uri.to_checked_file_path() else {
                continue;
            };
            let Some(source) = super::analysis::source_for_path(&path, documents) else {
                continue;
            };
            source
        };
        if local_spelling.is_some_and(|spelling| source.get(span.start..span.end) != Some(spelling))
        {
            continue;
        }
        let line_offsets = hew_analysis::util::compute_line_offsets(&source);
        let location = Location {
            uri: source_uri,
            range: offset_range_to_lsp(&source, &line_offsets, span.start, span.end),
        };
        if !include_declaration && declaration.as_ref() == Some(&location) {
            continue;
        }
        locations.push(location);
    }
    if include_declaration {
        if let Some(location) = declaration {
            locations.push(location);
        }
    }
    sort_and_dedup_locations(&mut locations);
    Some(locations)
}

fn source_uri_for_module_idx(uri: &Url, doc: &DocumentState, module_idx: u32) -> Option<Url> {
    if module_idx == 0 {
        return Some(uri.clone());
    }
    let graph = doc.parse_result.program.module_graph.as_ref()?;
    let indices = &doc.type_output.as_ref()?.file_span_indices;
    graph
        .modules
        .values()
        .flat_map(|module| &module.source_paths)
        .find(|path| indices.path_index(path) == Some(module_idx))
        .and_then(Url::from_checked_file_path)
}

/// Search for a definition matching `word` in the AST, returning an LSP `Range`.
pub(super) fn find_definition_in_ast(
    source: &str,
    lo: &[usize],
    parse_result: &ParseResult,
    word: &str,
) -> Option<Range> {
    let span = hew_analysis::definition::find_definition(source, parse_result, word)?;
    Some(offset_range_to_lsp(source, lo, span.start, span.end))
}

// ── Import path resolution ────────────────────────────────────────────

/// Resolve the source physically, then retain its editor-facing URI spelling.
/// Open documents keep their exact URI; closed sources share the importing
/// document's authored ancestors. File imports may name unsaved files.
pub(super) fn compute_import_uri(
    uri: &Url,
    import: &ImportDecl,
    open: impl IntoIterator<Item = Url>,
    extra_pkg_paths: &[PathBuf],
) -> Option<Url> {
    let importer = uri.to_checked_file_path()?;
    let open: Vec<_> = open.into_iter().collect();
    let resolved = if let Some(file) = &import.file_path {
        importer.parent()?.join(file)
    } else {
        let mut options = hew_compile::FrontendOptions {
            pkg_path: extra_pkg_paths.first().cloned(),
            ..hew_compile::FrontendOptions::default()
        };
        for uri in &open {
            if let Some(path) = uri.to_checked_file_path() {
                // Resolution reads which files exist, never their text.
                if let Ok(path) = resolved_physical_path(&path) {
                    options.documents.insert(path, String::new());
                }
            }
        }
        hew_compile::resolve_module_import(&importer, &import.path, &options)?
    };
    let resolved = resolved_physical_path(&resolved).ok()?;
    if let Some(uri) = open.into_iter().find(|uri| {
        uri.to_checked_file_path()
            .is_some_and(|path| resolved_physical_path(&path).is_ok_and(|path| path == resolved))
    }) {
        return Some(uri);
    }
    let mut ancestor_uri = url::Url::parse(uri.as_str()).ok()?;
    ancestor_uri.path_segments_mut().ok()?.pop();
    for spelled in importer.parent()?.ancestors() {
        let relative = spelled
            .canonicalize()
            .ok()
            .and_then(|physical| resolved.strip_prefix(physical).ok());
        if let Some(relative) = relative {
            let segments = relative
                .iter()
                .map(|part| part.to_str())
                .collect::<Option<Vec<_>>>()?;
            ancestor_uri.path_segments_mut().ok()?.extend(segments);
            return ancestor_uri.as_str().parse().ok();
        }
        ancestor_uri.path_segments_mut().ok()?.pop();
    }
    Url::from_checked_file_path(resolved)
}

pub(super) fn collect_import_items(parse_result: &ParseResult) -> Vec<(ImportDecl, Span)> {
    let mut imports = Vec::with_capacity(parse_result.program.items.len());
    for (item, span) in &parse_result.program.items {
        if let Item::Import(import) = item {
            imports.push((import.clone(), span.clone()));
        }
    }
    imports
}

pub(super) fn is_identifier_char(ch: char) -> bool {
    ch.is_alphanumeric() || ch == '_'
}

pub(super) fn find_identifier_span_in_range(
    source: &str,
    range: std::ops::Range<usize>,
    ident: &str,
) -> Option<hew_analysis::OffsetSpan> {
    if ident.is_empty() {
        return None;
    }

    let slice = source.get(range.clone())?;
    let mut search_start = 0;
    while let Some(relative_start) = slice[search_start..].find(ident) {
        let start = range.start + search_start + relative_start;
        let end = start + ident.len();
        let prev_is_ident = source[..start]
            .chars()
            .next_back()
            .is_some_and(is_identifier_char);
        let next_is_ident = source[end..].chars().next().is_some_and(is_identifier_char);
        if !prev_is_ident && !next_is_ident {
            return Some(hew_analysis::OffsetSpan { start, end });
        }
        search_start += relative_start + ident.len();
    }

    None
}

pub(super) fn find_named_import_spans(
    source: &str,
    item_span: &Span,
    import_name: &hew_parser::ast::ImportName,
) -> Option<(hew_analysis::OffsetSpan, hew_analysis::OffsetSpan)> {
    let item_text = source.get(item_span.clone())?;
    let open_brace = item_text.find('{')?;
    let close_brace = item_text.rfind('}')?;
    if open_brace >= close_brace {
        return None;
    }

    let names_start = item_span.start + open_brace + 1;
    let tokens: Vec<_> = hew_lexer::lex(source.get(names_start..item_span.start + close_brace)?)
        .into_iter()
        .filter(|(token, _)| !matches!(token, hew_lexer::Token::DocComment(_)))
        .collect();
    let (index, (_, imported)) = tokens.iter().enumerate().find(|(index, (token, _))| {
        matches!(token, hew_lexer::Token::Identifier(name) if *name == import_name.name.name.as_str())
            && (*index == 0 || matches!(tokens[*index - 1].0, hew_lexer::Token::Comma))
    })?;
    let import_name_span = hew_analysis::OffsetSpan {
        start: names_start + imported.start,
        end: names_start + imported.end,
    };
    let visible_name_span = match &import_name.alias {
        Some(alias) => {
            if !matches!(tokens.get(index + 1)?.0, hew_lexer::Token::As) {
                return None;
            }
            let (token, span) = tokens.get(index + 2)?;
            if !matches!(token, hew_lexer::Token::Identifier(name) if *name == alias.name.as_str())
            {
                return None;
            }
            hew_analysis::OffsetSpan {
                start: names_start + span.start,
                end: names_start + span.end,
            }
        }
        None => import_name_span,
    };

    Some((import_name_span, visible_name_span))
}

/// Cross-file references and rename match explicit named imports between
/// documents, backed by [`WorkspaceIndex`] for unopened workspace importers.
#[derive(Debug, Clone)]
pub(super) struct NamedImportMatch {
    pub(super) importer_uri: Url,
    pub(super) imported_uri: Url,
    pub(super) imported_name: String,
    pub(super) visible_name: String,
    pub(super) import_name_span: hew_analysis::OffsetSpan,
    pub(super) visible_name_span: hew_analysis::OffsetSpan,
    pub(super) has_alias: bool,
}

impl NamedImportMatch {
    fn is_aliased(&self) -> bool {
        self.has_alias
    }
}

type NamedImporterIndex = HashMap<(Url, String), Vec<NamedImportMatch>>;

fn build_named_importer_index(
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[PathBuf],
) -> NamedImporterIndex {
    let mut index: NamedImporterIndex = HashMap::new();

    for entry in documents {
        let importer_uri = entry.key().clone();
        let doc = entry.value();

        for (import, item_span) in collect_import_items(&doc.parse_result) {
            let Some(spec) = &import.spec else {
                continue;
            };
            let Some(resolved_uri) = compute_import_uri(
                &importer_uri,
                &import,
                documents.iter().map(|entry| entry.key().clone()),
                extra_pkg_paths,
            ) else {
                continue;
            };

            for import_name in spec.items() {
                let Some((import_name_span, visible_name_span)) =
                    find_named_import_spans(&doc.source, &item_span, import_name)
                else {
                    continue;
                };
                let visible_name = import_name
                    .alias
                    .map_or(import_name.name.name.as_str(), |ident| ident.name.as_str())
                    .to_string();
                index
                    .entry((source_file_key(&resolved_uri), import_name.name.to_string()))
                    .or_default()
                    .push(NamedImportMatch {
                        importer_uri: importer_uri.clone(),
                        imported_uri: resolved_uri.clone(),
                        imported_name: import_name.name.to_string(),
                        visible_name,
                        import_name_span,
                        visible_name_span,
                        has_alias: import_name.alias.is_some(),
                    });
            }
        }
    }

    index
}

fn indexed_named_importers<'a>(
    index: &'a NamedImporterIndex,
    target_uri: &Url,
    target_name: &str,
) -> impl Iterator<Item = &'a NamedImportMatch> {
    index
        .get(&(source_file_key(target_uri), target_name.to_string()))
        .into_iter()
        .flat_map(|matches| matches.iter())
}

pub(super) fn collect_importer_fanout_spans(
    parse_result: &ParseResult,
    importer: &NamedImportMatch,
) -> Vec<hew_analysis::OffsetSpan> {
    let mut spans = Vec::with_capacity(1);
    spans.push(importer.import_name_span);
    if importer.is_aliased() {
        return spans;
    }

    let reference_spans = hew_analysis::references::find_import_binding_references(
        parse_result,
        &importer.visible_name,
    );
    spans.reserve(reference_spans.len());
    spans.extend(reference_spans);
    spans
}

pub(super) fn find_named_import_match(
    current_uri: &Url,
    source: &str,
    parse_result: &ParseResult,
    word: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[PathBuf],
) -> Option<NamedImportMatch> {
    for (import, item_span) in collect_import_items(parse_result) {
        let Some(spec) = &import.spec else {
            continue;
        };
        let Some(imported_uri) = compute_import_uri(
            current_uri,
            &import,
            documents.iter().map(|entry| entry.key().clone()),
            extra_pkg_paths,
        ) else {
            continue;
        };

        for import_name in spec.items() {
            let visible_name = import_name
                .alias
                .map_or(import_name.name.name.as_str(), |ident| ident.name.as_str());
            if visible_name != word {
                continue;
            }

            // Check if the definition exists in the imported file.
            // Try the open-documents path first (fast), then fall back to disk (slow).
            let has_definition = if let Some(target_doc) = documents.get(&imported_uri) {
                hew_analysis::definition::find_definition(
                    &target_doc.source,
                    &target_doc.parse_result,
                    import_name.name.name.as_str(),
                )
                .is_some()
            } else {
                // File not open; check on disk (degrades gracefully on I/O error).
                if let Some(file_path) = imported_uri.to_checked_file_path() {
                    if let Ok(file_source) = std::fs::read_to_string(&file_path) {
                        let file_parse = hew_parser::parse(&file_source);
                        hew_analysis::definition::find_definition(
                            &file_source,
                            &file_parse,
                            import_name.name.name.as_str(),
                        )
                        .is_some()
                    } else {
                        false
                    }
                } else {
                    false
                }
            };

            if !has_definition {
                continue;
            }

            let Some((import_name_span, visible_name_span)) =
                find_named_import_spans(source, &item_span, import_name)
            else {
                continue;
            };
            return Some(NamedImportMatch {
                importer_uri: current_uri.clone(),
                imported_uri,
                imported_name: import_name.name.to_string(),
                visible_name: visible_name.to_string(),
                import_name_span,
                visible_name_span,
                has_alias: import_name.alias.is_some(),
            });
        }
    }

    None
}

pub(super) fn span_contains_offset(span: hew_analysis::OffsetSpan, offset: usize) -> bool {
    span.start <= offset && offset < span.end
}

pub(super) fn find_resolved_named_import_match(
    current_uri: &Url,
    doc: &DocumentState,
    offset: usize,
    word: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[PathBuf],
) -> Option<(NamedImportMatch, Vec<hew_analysis::OffsetSpan>)> {
    let import_match = find_named_import_match(
        current_uri,
        &doc.source,
        &doc.parse_result,
        word,
        documents,
        extra_pkg_paths,
    )?;
    let usage_spans = hew_analysis::references::find_import_binding_references(
        &doc.parse_result,
        &import_match.visible_name,
    );

    if span_contains_offset(import_match.visible_name_span, offset)
        || usage_spans
            .iter()
            .any(|span| span_contains_offset(*span, offset))
    {
        Some((import_match, usage_spans))
    } else {
        None
    }
}

pub(super) fn find_definition_name_span(
    source: &str,
    parse_result: &ParseResult,
    name: &str,
) -> Option<hew_analysis::OffsetSpan> {
    let item_span = hew_analysis::definition::find_definition(source, parse_result, name)?;
    find_identifier_span_in_range(source, item_span.start..item_span.end, name)
}

pub(super) fn push_location_for_span(
    locations: &mut Vec<Location>,
    uri: &Url,
    source: &str,
    line_offsets: &[usize],
    span: hew_analysis::OffsetSpan,
) {
    locations.push(Location {
        uri: uri.clone(),
        range: offset_range_to_lsp(source, line_offsets, span.start, span.end),
    });
}

pub(super) fn collect_local_reference_locations(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    include_declaration: bool,
) -> Vec<Location> {
    let mut locations = Vec::new();

    if let Some((_name, spans)) =
        hew_analysis::references::find_all_references(&doc.source, &doc.parse_result, offset)
    {
        for span in spans {
            push_location_for_span(&mut locations, uri, &doc.source, &doc.line_offsets, span);
        }
    }

    if include_declaration {
        if let Some((name, _)) = hew_analysis::util::simple_word_at_offset(&doc.source, offset) {
            if let Some(def_span) =
                hew_analysis::definition::find_definition(&doc.source, &doc.parse_result, &name)
            {
                push_location_for_span(
                    &mut locations,
                    uri,
                    &doc.source,
                    &doc.line_offsets,
                    def_span,
                );
            }
        }
    }

    locations
}

pub(super) fn build_prepare_rename_response(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[PathBuf],
) -> Option<PrepareRenameResponse> {
    if doc.type_output.is_some() {
        if let Some((span, hew_types::check::scope::Resolution::Field(_, _))) =
            checked_resolution_at(doc, offset)
        {
            let range = offset_range_to_lsp(&doc.source, &doc.line_offsets, span.start, span.end);
            return Some(PrepareRenameResponse::Range(range));
        }
    }
    let span = if let Some((name, span)) =
        hew_analysis::util::simple_word_at_offset(&doc.source, offset)
    {
        if find_resolved_named_import_match(uri, doc, offset, &name, documents, extra_pkg_paths)
            .is_some()
        {
            span
        } else {
            hew_analysis::rename::prepare_rename(&doc.source, &doc.parse_result, offset)?
        }
    } else {
        hew_analysis::rename::prepare_rename(&doc.source, &doc.parse_result, offset)?
    };
    let range = offset_range_to_lsp(&doc.source, &doc.line_offsets, span.start, span.end);
    Some(PrepareRenameResponse::Range(range))
}

pub(super) fn sort_and_dedup_locations(locations: &mut Vec<Location>) {
    locations.sort_by(|left, right| {
        left.uri
            .as_str()
            .cmp(right.uri.as_str())
            .then(left.range.start.line.cmp(&right.range.start.line))
            .then(left.range.start.character.cmp(&right.range.start.character))
            .then(left.range.end.line.cmp(&right.range.end.line))
            .then(left.range.end.character.cmp(&right.range.end.character))
    });
    locations.dedup_by(|left, right| left.uri == right.uri && left.range == right.range);
}

pub(super) fn collect_local_rename_edits(
    doc: &DocumentState,
    offset: usize,
    new_name: &str,
) -> Result<Vec<hew_analysis::RenameEdit>, hew_analysis::RenameError> {
    match &doc.type_output {
        Some(output) => hew_analysis::rename::plan_rename_with_output(
            &doc.source,
            &doc.parse_result,
            output,
            offset,
            new_name,
        ),
        None => hew_analysis::rename::plan_rename(&doc.source, &doc.parse_result, offset, new_name),
    }
}

pub(super) fn sort_and_dedup_rename_edits(edits: &mut Vec<hew_analysis::RenameEdit>) {
    edits.sort_by(|left, right| {
        left.span
            .start
            .cmp(&right.span.start)
            .then(left.span.end.cmp(&right.span.end))
            .then_with(|| left.new_text.cmp(&right.new_text))
    });
    edits.dedup_by(|left, right| left.span == right.span && left.new_text == right.new_text);
}

pub(super) fn rename_edit_to_text_edit(
    doc: &DocumentState,
    edit: hew_analysis::RenameEdit,
) -> TextEdit {
    TextEdit {
        range: offset_range_to_lsp(
            &doc.source,
            &doc.line_offsets,
            edit.span.start,
            edit.span.end,
        ),
        new_text: edit.new_text,
    }
}

pub(super) fn workspace_edit_from_changes(
    uri: &Url,
    doc: &DocumentState,
    documents: &DashMap<Url, DocumentState>,
    mut changes: HashMap<Url, Vec<hew_analysis::RenameEdit>>,
) -> Result<Option<WorkspaceEdit>, hew_analysis::RenameError> {
    for edits in changes.values_mut() {
        sort_and_dedup_rename_edits(edits);
    }
    changes.retain(|_, edits| !edits.is_empty());

    if changes.is_empty() {
        return Ok(None);
    }

    let mut lsp_changes = HashMap::new();
    for (target_uri, edits) in changes {
        let text_edits = if target_uri == *uri {
            edits
                .into_iter()
                .map(|edit| rename_edit_to_text_edit(doc, edit))
                .collect()
        } else if let Some(target_doc) = documents.get(&target_uri) {
            edits
                .into_iter()
                .map(|edit| rename_edit_to_text_edit(&target_doc, edit))
                .collect()
        } else {
            // File is not open; load from disk to generate edits.
            // If disk read/parse fails, return an error to reject the rename entirely.
            let target_source = read_source_or_io_error(&target_uri)?;
            let target_line_offsets = hew_analysis::util::compute_line_offsets(&target_source);
            edits
                .into_iter()
                .map(|edit| TextEdit {
                    range: offset_range_to_lsp(
                        &target_source,
                        &target_line_offsets,
                        edit.span.start,
                        edit.span.end,
                    ),
                    new_text: edit.new_text,
                })
                .collect()
        };
        lsp_changes.insert(target_uri, text_edits);
    }

    Ok(Some(WorkspaceEdit {
        changes: Some(lsp_changes),
        ..Default::default()
    }))
}

#[expect(
    clippy::too_many_lines,
    reason = "reference collection dispatches identity, named-import, top-level, and workspace paths"
)]
pub(super) fn build_reference_locations(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    include_declaration: bool,
    documents: &DashMap<Url, DocumentState>,
    workspace_index: &WorkspaceIndex,
) -> Vec<Location> {
    if let Some(locations) =
        identity_reference_locations(uri, doc, offset, include_declaration, documents)
    {
        return locations;
    }
    let importer_index = build_named_importer_index(documents, workspace_index.extra_pkg_paths());
    let Some((name, _)) = hew_analysis::util::simple_word_at_offset(&doc.source, offset) else {
        return Vec::new();
    };

    if let Some((import_match, usage_spans)) = find_resolved_named_import_match(
        uri,
        doc,
        offset,
        &name,
        documents,
        workspace_index.extra_pkg_paths(),
    ) {
        let mut locations = Vec::with_capacity(1 + usage_spans.len());
        push_location_for_span(
            &mut locations,
            &import_match.importer_uri,
            &doc.source,
            &doc.line_offsets,
            import_match.visible_name_span,
        );
        for span in usage_spans {
            push_location_for_span(
                &mut locations,
                &import_match.importer_uri,
                &doc.source,
                &doc.line_offsets,
                span,
            );
        }

        if let Some(target_doc) = documents.get(&import_match.imported_uri) {
            if let Some(def_span) = find_definition_name_span(
                &target_doc.source,
                &target_doc.parse_result,
                &import_match.imported_name,
            ) {
                locations.extend(collect_local_reference_locations(
                    &import_match.imported_uri,
                    &target_doc,
                    def_span.start,
                    include_declaration,
                ));
            }
        }

        for importer in indexed_named_importers(
            &importer_index,
            &import_match.imported_uri,
            &import_match.imported_name,
        ) {
            if importer.importer_uri == import_match.importer_uri {
                continue;
            }
            if let Some(importer_doc) = documents.get(&importer.importer_uri) {
                for span in collect_importer_fanout_spans(&importer_doc.parse_result, importer) {
                    push_location_for_span(
                        &mut locations,
                        &importer.importer_uri,
                        &importer_doc.source,
                        &importer_doc.line_offsets,
                        span,
                    );
                }
            }
        }

        sort_and_dedup_locations(&mut locations);
        return locations;
    }

    let mut locations = collect_local_reference_locations(uri, doc, offset, include_declaration);

    if hew_analysis::references::is_top_level_name(&doc.parse_result, &name) {
        for importer in indexed_named_importers(&importer_index, uri, &name) {
            if let Some(importer_doc) = documents.get(&importer.importer_uri) {
                for span in collect_importer_fanout_spans(&importer_doc.parse_result, importer) {
                    push_location_for_span(
                        &mut locations,
                        &importer.importer_uri,
                        &importer_doc.source,
                        &importer_doc.line_offsets,
                        span,
                    );
                }
            }
        }
    } else {
        // The name is not a top-level definition in this file.  It may be a
        // stdlib builtin (e.g. `println`) that is always in scope without an
        // explicit import.  Walk the whole workspace to collect occurrences —
        // but only when the name is not locally bound or parameter-scoped.
        // Locals and params are fully handled by collect_local_reference_locations
        // above; workspace scan must not contaminate them with same-named tokens
        // from other files.
        let is_local_or_param = hew_analysis::definition::find_local_binding_definition(
            &doc.source,
            &doc.parse_result,
            &name,
            offset,
        )
        .is_some()
            || hew_analysis::definition::find_param_definition(&doc.parse_result, &name, offset)
                .is_some();

        if !is_local_or_param {
            let workspace_locs = collect_workspace_references(
                uri,
                &name,
                include_declaration,
                documents,
                workspace_index,
            );
            locations.extend(workspace_locs);
        }
    }

    sort_and_dedup_locations(&mut locations);
    locations
}

#[expect(
    clippy::too_many_lines,
    reason = "cross-file rename handles local, imported-definition, and importer fanout paths"
)]
pub(super) fn build_workspace_edit(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    new_name: &str,
    documents: &DashMap<Url, DocumentState>,
    workspace_index: &WorkspaceIndex,
) -> Result<Option<WorkspaceEdit>, hew_analysis::RenameError> {
    let importer_index = build_named_importer_index(documents, workspace_index.extra_pkg_paths());
    let (name, _) = hew_analysis::util::simple_word_at_offset(&doc.source, offset).ok_or(
        hew_analysis::RenameError::InvalidIdentifier {
            name: String::new(),
            message: "cursor not on a valid identifier".to_string(),
        },
    )?;

    if let Some((import_match, usage_spans)) = find_resolved_named_import_match(
        uri,
        doc,
        offset,
        &name,
        documents,
        workspace_index.extra_pkg_paths(),
    ) {
        let mut changes: HashMap<Url, Vec<hew_analysis::RenameEdit>> = HashMap::new();
        let mut importer_edits: Vec<_> = usage_spans
            .into_iter()
            .map(|span| hew_analysis::RenameEdit {
                span,
                new_text: new_name.to_string(),
            })
            .collect();
        importer_edits.push(hew_analysis::RenameEdit {
            span: import_match.visible_name_span,
            new_text: new_name.to_string(),
        });
        changes.insert(uri.clone(), importer_edits);

        if !import_match.is_aliased() {
            if let Some(target_doc) = documents.get(&import_match.imported_uri) {
                if let Some(def_span) = find_definition_name_span(
                    &target_doc.source,
                    &target_doc.parse_result,
                    &import_match.imported_name,
                ) {
                    let target_edits =
                        collect_local_rename_edits(&target_doc, def_span.start, new_name)?;
                    if !target_edits.is_empty() {
                        changes
                            .entry(import_match.imported_uri.clone())
                            .or_default()
                            .extend(target_edits);
                    }
                }
            } else {
                // Definition file is closed; load from disk and compute edits.
                let target_source = read_source_or_io_error(&import_match.imported_uri)?;
                let target_parse = hew_parser::parse(&target_source);
                if let Some(def_span) = find_definition_name_span(
                    &target_source,
                    &target_parse,
                    &import_match.imported_name,
                ) {
                    let target_edits = hew_analysis::rename::plan_rename(
                        &target_source,
                        &target_parse,
                        def_span.start,
                        new_name,
                    )?;
                    if !target_edits.is_empty() {
                        changes
                            .entry(import_match.imported_uri.clone())
                            .or_default()
                            .extend(target_edits);
                    }
                }
            }

            for importer in indexed_named_importers(
                &importer_index,
                &import_match.imported_uri,
                &import_match.imported_name,
            ) {
                if importer.importer_uri == *uri {
                    continue;
                }
                if let Some(importer_doc) = documents.get(&importer.importer_uri) {
                    let importer_edits: Vec<_> =
                        collect_importer_fanout_spans(&importer_doc.parse_result, importer)
                            .into_iter()
                            .map(|span| hew_analysis::RenameEdit {
                                span,
                                new_text: new_name.to_string(),
                            })
                            .collect();
                    if !importer_edits.is_empty() {
                        changes
                            .entry(importer.importer_uri.clone())
                            .or_default()
                            .extend(importer_edits);
                    }
                }
            }

            // Include edits for unopened sibling importers (parallel to the conflict
            // scan in plan_workspace_rename). For aliased imports we still rewrite
            // the `import_name` token (matching the open-importer path) but leave the
            // alias binding and its usages alone.
            if let Some(root) = workspace_index.resolve_root_for_uri(&import_match.imported_uri) {
                let open_uris: HashSet<Url> = documents.iter().map(|e| e.key().clone()).collect();
                // Propagate I/O errors from unopened-importer discovery so the caller
                // can refuse the rename if a disk scan fails, matching the policy
                // used in plan_workspace_rename (#1288).
                let unopened_importers = collect_unopened_sibling_importers_for_edits(
                    &import_match.imported_uri,
                    &import_match.imported_name,
                    &root,
                    &open_uris,
                    workspace_index,
                )?;
                for unopened in unopened_importers {
                    changes
                        .entry(unopened.importer_uri.clone())
                        .or_default()
                        .push(hew_analysis::RenameEdit {
                            span: unopened.import_name_span,
                            new_text: new_name.to_string(),
                        });

                    // Load the unopened file and compute edits for import-binding references.
                    // Skip reference walk for aliased imports (same constraint as open-importer loop at L715-717).
                    let unopened_source = read_source_or_io_error(&unopened.importer_uri)?;
                    let unopened_parse = hew_parser::parse(&unopened_source);
                    let unopened_edits: Vec<_> =
                        collect_importer_fanout_spans(&unopened_parse, &unopened)
                            .into_iter()
                            .skip(1)
                            .map(|span| hew_analysis::RenameEdit {
                                span,
                                new_text: new_name.to_string(),
                            })
                            .collect();
                    if !unopened_edits.is_empty() {
                        changes
                            .entry(unopened.importer_uri.clone())
                            .or_default()
                            .extend(unopened_edits);
                    }
                }
            }
        }

        return workspace_edit_from_changes(uri, doc, documents, changes);
    }

    let mut changes: HashMap<Url, Vec<hew_analysis::RenameEdit>> = HashMap::new();
    let local_edits = collect_local_rename_edits(doc, offset, new_name)?;
    if !local_edits.is_empty() {
        changes.insert(uri.clone(), local_edits);
    }

    if hew_analysis::references::is_top_level_name(&doc.parse_result, &name) {
        for importer in indexed_named_importers(&importer_index, uri, &name) {
            if let Some(importer_doc) = documents.get(&importer.importer_uri) {
                let importer_edits: Vec<_> =
                    collect_importer_fanout_spans(&importer_doc.parse_result, importer)
                        .into_iter()
                        .map(|span| hew_analysis::RenameEdit {
                            span,
                            new_text: new_name.to_string(),
                        })
                        .collect();
                if !importer_edits.is_empty() {
                    changes
                        .entry(importer.importer_uri.clone())
                        .or_default()
                        .extend(importer_edits);
                }
            }
        }

        // Include edits for unopened sibling importers (symmetric to the
        // import-originated path above). Definition-file renaming should also
        // update unopened importers.
        if let Some(root) = workspace_index.resolve_root_for_uri(uri) {
            let open_uris: HashSet<Url> = documents.iter().map(|e| e.key().clone()).collect();
            // Propagate I/O errors from unopened-importer discovery (#1288).
            let unopened_importers = collect_unopened_sibling_importers_for_edits(
                uri,
                &name,
                &root,
                &open_uris,
                workspace_index,
            )?;
            for unopened in unopened_importers {
                changes
                    .entry(unopened.importer_uri.clone())
                    .or_default()
                    .push(hew_analysis::RenameEdit {
                        span: unopened.import_name_span,
                        new_text: new_name.to_string(),
                    });

                // Load the unopened file and compute edits for import-binding references.
                // Skip reference walk for aliased imports (same constraint as open-importer loop at L715-717).
                let unopened_source = read_source_or_io_error(&unopened.importer_uri)?;
                let unopened_parse = hew_parser::parse(&unopened_source);
                let unopened_edits: Vec<_> =
                    collect_importer_fanout_spans(&unopened_parse, &unopened)
                        .into_iter()
                        .skip(1)
                        .map(|span| hew_analysis::RenameEdit {
                            span,
                            new_text: new_name.to_string(),
                        })
                        .collect();
                if !unopened_edits.is_empty() {
                    changes
                        .entry(unopened.importer_uri.clone())
                        .or_default()
                        .extend(unopened_edits);
                }
            }
        }
    }

    workspace_edit_from_changes(uri, doc, documents, changes)
}

fn collect_import_originated_rename_conflicts(
    uri: &Url,
    import_match: &NamedImportMatch,
    new_name: &str,
    documents: &DashMap<Url, DocumentState>,
    importer_index: &NamedImporterIndex,
    workspace_index: &WorkspaceIndex,
    cross_file_conflicts: &mut Vec<hew_analysis::RenameConflict>,
) -> Result<(), hew_analysis::RenameError> {
    if import_match.is_aliased() {
        return Ok(());
    }

    if let Some(target_doc) = documents.get(&import_match.imported_uri) {
        collect_cross_file_conflict(
            &target_doc,
            new_name,
            &import_match.imported_name,
            cross_file_conflicts,
        );

        if let Some(def_span) = hew_analysis::definition::find_definition(
            &target_doc.source,
            &target_doc.parse_result,
            &import_match.imported_name,
        ) {
            if let Err(hew_analysis::RenameError::Conflicts { conflicts }) =
                hew_analysis::rename::plan_rename(
                    &target_doc.source,
                    &target_doc.parse_result,
                    def_span.start,
                    new_name,
                )
            {
                cross_file_conflicts.extend(conflicts);
            }
        }
    } else {
        let source = read_source_or_io_error(&import_match.imported_uri)?;
        let parse_result = hew_parser::parse(&source);
        collect_cross_file_conflict_raw(
            &source,
            &parse_result,
            new_name,
            &import_match.imported_name,
            cross_file_conflicts,
        );

        if let Some(def_span) = hew_analysis::definition::find_definition(
            &source,
            &parse_result,
            &import_match.imported_name,
        ) {
            if let Err(hew_analysis::RenameError::Conflicts { conflicts }) =
                hew_analysis::rename::plan_rename(&source, &parse_result, def_span.start, new_name)
            {
                cross_file_conflicts.extend(conflicts);
            }
        }
    }

    for importer in indexed_named_importers(
        importer_index,
        &import_match.imported_uri,
        &import_match.imported_name,
    ) {
        if importer.importer_uri == *uri {
            continue;
        }
        if let Some(importer_doc) = documents.get(&importer.importer_uri) {
            collect_cross_file_conflict(
                &importer_doc,
                new_name,
                &importer.visible_name,
                cross_file_conflicts,
            );
        }
    }

    if let Some(root) = workspace_index.resolve_root_for_uri(&import_match.imported_uri) {
        let open_uris: HashSet<Url> = documents.iter().map(|e| e.key().clone()).collect();
        scan_disk_importers_for_conflicts(
            &import_match.imported_uri,
            &import_match.imported_name,
            new_name,
            &root,
            &open_uris,
            workspace_index,
            cross_file_conflicts,
        )?;
    }

    Ok(())
}

fn collect_definition_originated_rename_conflicts(
    uri: &Url,
    name: &str,
    new_name: &str,
    documents: &DashMap<Url, DocumentState>,
    importer_index: &NamedImporterIndex,
    workspace_index: &WorkspaceIndex,
    cross_file_conflicts: &mut Vec<hew_analysis::RenameConflict>,
) -> Result<(), hew_analysis::RenameError> {
    for importer in indexed_named_importers(importer_index, uri, name) {
        if importer.is_aliased() {
            continue;
        }
        if let Some(importer_doc) = documents.get(&importer.importer_uri) {
            collect_cross_file_conflict(
                &importer_doc,
                new_name,
                &importer.visible_name,
                cross_file_conflicts,
            );
        }
    }

    if let Some(root) = workspace_index.resolve_root_for_uri(uri) {
        let open_uris: HashSet<Url> = documents.iter().map(|e| e.key().clone()).collect();
        scan_disk_importers_for_conflicts(
            uri,
            name,
            new_name,
            &root,
            &open_uris,
            workspace_index,
            cross_file_conflicts,
        )?;
    }

    Ok(())
}

fn dedup_cross_file_conflicts(
    conflicts: Vec<hew_analysis::RenameConflict>,
) -> Vec<hew_analysis::RenameConflict> {
    let mut deduped = Vec::with_capacity(conflicts.len());
    for conflict in conflicts {
        if !deduped
            .iter()
            .any(|existing: &hew_analysis::RenameConflict| {
                existing.existing_span == conflict.existing_span
                    && existing.offending_span == conflict.offending_span
                    && existing.kind == conflict.kind
            })
        {
            deduped.push(conflict);
        }
    }
    deduped
}

/// Plan a rename with cross-file conflict detection.
///
/// Returns:
/// - `Ok(Some(edit))` when the rename can be applied; `edit` is the
///   same `WorkspaceEdit` [`build_workspace_edit`] would produce.
/// - `Ok(None)` when the cursor is not on a valid rename target.
/// - `Err(RenameError)` when the rename is refused — the new name is
///   a keyword, is not a valid identifier, or would clash
///   with an existing binding in any file that would be edited.
///
/// Unlike [`hew_analysis::rename::plan_rename`] (which validates a
/// single file's own edits), this function additionally walks all files
/// that would be modified across the workspace to check that `new_name`
/// does not clash with top-level or imported names in any of them. For
/// non-aliased imports, the check includes both the definition file and
/// all other open files that import the same name.
pub(super) fn plan_workspace_rename(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    new_name: &str,
    documents: &DashMap<Url, DocumentState>,
    workspace_index: &WorkspaceIndex,
) -> Result<Option<WorkspaceEdit>, hew_analysis::RenameError> {
    if let Some(result) = plan_checked_field_rename(uri, doc, offset, new_name, documents) {
        return result;
    }
    let importer_index = build_named_importer_index(documents, workspace_index.extra_pkg_paths());

    let edits = collect_local_rename_edits(doc, offset, new_name)?;
    let in_this_file = |resolution| {
        matches!(resolution, hew_types::check::scope::Resolution::Local(_))
            || doc
                .type_output
                .as_ref()
                .is_some_and(|output| hew_analysis::identity::is_actor_method(output, resolution))
    };
    if checked_resolution_at(doc, offset).is_some_and(|(_, resolution)| in_this_file(resolution)) {
        return workspace_edit_from_changes(
            uri,
            doc,
            documents,
            HashMap::from([(uri.clone(), edits)]),
        );
    }

    let mut cross_file_conflicts: Vec<hew_analysis::RenameConflict> = Vec::new();
    let Some((name, _)) = hew_analysis::util::simple_word_at_offset(&doc.source, offset) else {
        return Ok(None);
    };

    if name == new_name {
        return Ok(None);
    }

    if let Some((import_match, _)) = find_resolved_named_import_match(
        uri,
        doc,
        offset,
        &name,
        documents,
        workspace_index.extra_pkg_paths(),
    ) {
        collect_import_originated_rename_conflicts(
            uri,
            &import_match,
            new_name,
            documents,
            &importer_index,
            workspace_index,
            &mut cross_file_conflicts,
        )?;
    } else if hew_analysis::references::is_top_level_name(&doc.parse_result, &name) {
        collect_definition_originated_rename_conflicts(
            uri,
            &name,
            new_name,
            documents,
            &importer_index,
            workspace_index,
            &mut cross_file_conflicts,
        )?;
    }

    cross_file_conflicts = dedup_cross_file_conflicts(cross_file_conflicts);

    if !cross_file_conflicts.is_empty() {
        return Err(hew_analysis::RenameError::Conflicts {
            conflicts: cross_file_conflicts,
        });
    }

    build_workspace_edit(uri, doc, offset, new_name, documents, workspace_index)
}

fn checked_field_index(index: usize, uri: &Url) -> Result<u32, hew_analysis::RenameError> {
    u32::try_from(index).map_err(|_| hew_analysis::RenameError::Io {
        path: uri.as_str().to_string(),
        message: "field index exceeds the supported range".to_string(),
    })
}

/// Rename a checked field through its nominal owner and declaration index.
/// The current compilation supplies exact uses in the root source. A request
/// involving other source modules is refused until the workspace can prove a
/// complete identity index for every consumer of that field.
fn plan_checked_field_rename(
    uri: &Url,
    doc: &DocumentState,
    offset: usize,
    new_name: &str,
    documents: &DashMap<Url, DocumentState>,
) -> Option<Result<Option<WorkspaceEdit>, hew_analysis::RenameError>> {
    use hew_types::check::scope::Resolution;

    let output = doc.type_output.as_ref()?;
    let (_, resolution @ Resolution::Field(owner, index)) = checked_resolution_at(doc, offset)?
    else {
        return None;
    };
    Some((|| {
        hew_analysis::rename::validate_new_name(new_name)?;
        let definition =
            output
                .type_defs
                .get(&owner)
                .ok_or_else(|| hew_analysis::RenameError::Io {
                    path: uri.as_str().to_string(),
                    message: "checked field owner is missing".to_string(),
                })?;
        let old_name = definition.field_order.get(index as usize).ok_or_else(|| {
            hew_analysis::RenameError::Io {
                path: uri.as_str().to_string(),
                message: "checked field index is missing".to_string(),
            }
        })?;
        if old_name == new_name {
            return Ok(None);
        }
        let target =
            hew_analysis::identity::declaration_target(output, resolution).ok_or_else(|| {
                hew_analysis::RenameError::Io {
                    path: uri.as_str().to_string(),
                    message: "checked field has no source declaration".to_string(),
                }
            })?;
        let shorthand = hew_analysis::identity::all_shorthand_label_spans(output, resolution);
        if target
            .source
            .as_deref()
            .and_then(Url::from_checked_file_path)
            .is_some_and(|source_uri| source_uri != *uri)
            || hew_analysis::identity::all_reference_spans(output, resolution)
                .iter()
                .chain(&shorthand)
                .any(|(module_idx, _)| *module_idx != 0)
        {
            return Err(hew_analysis::RenameError::Io {
                path: uri.as_str().to_string(),
                message: "field rename across source modules requires a complete workspace identity index".to_string(),
            });
        }
        let declaration =
            hew_analysis::identity::declaration_name_span(&doc.source, &doc.parse_result, &target)
                .ok_or_else(|| hew_analysis::RenameError::Io {
                    path: uri.as_str().to_string(),
                    message: "checked field declaration has no name span".to_string(),
                })?;
        if let Some(other_index) = definition
            .field_order
            .iter()
            .position(|field| field == new_name)
        {
            let mut other = target.clone();
            other.field_index = Some(checked_field_index(other_index, uri)?);
            other.name = new_name.to_string();
            let existing = hew_analysis::identity::declaration_name_span(
                &doc.source,
                &doc.parse_result,
                &other,
            )
            .unwrap_or(declaration);
            return Err(hew_analysis::RenameError::Conflicts {
                conflicts: vec![hew_analysis::RenameConflict {
                    kind: hew_analysis::RenameConflictKind::ShadowsField,
                    existing_span: existing,
                    offending_span: declaration,
                    message: format!(
                        "renaming would clash with existing field '{new_name}' in this type"
                    ),
                }],
            });
        }
        let mut spans = hew_analysis::identity::reference_spans(output, 0, resolution);
        spans.push(declaration);
        spans.sort_by_key(|span| (span.start, span.end));
        spans.dedup();
        let shorthand: Vec<_> = shorthand.into_iter().map(|(_, span)| span).collect();
        let edits = checked_field_rename_edits(uri, doc, spans, shorthand, old_name, new_name)?;
        workspace_edit_from_changes(uri, doc, documents, HashMap::from([(uri.clone(), edits)]))
    })())
}

/// The edits renaming a checked field at its declaration, written labels and
/// projections (`spans`), and shorthand initializer labels (`shorthand`).
fn checked_field_rename_edits(
    uri: &Url,
    doc: &DocumentState,
    spans: Vec<hew_analysis::OffsetSpan>,
    shorthand: Vec<hew_analysis::OffsetSpan>,
    old_name: &str,
    new_name: &str,
) -> Result<Vec<hew_analysis::RenameEdit>, hew_analysis::RenameError> {
    for span in spans.iter().chain(&shorthand) {
        if doc.source.get(span.start..span.end) != Some(old_name) {
            return Err(hew_analysis::RenameError::Io {
                path: uri.as_str().to_string(),
                message: "checked field source span does not match its declaration".to_string(),
            });
        }
    }
    // A shorthand label is also a use of the binding it names, so the label
    // is written out and the token keeps reading the binding: `Point { x }`
    // becomes `Point { y: x }`.
    Ok(spans
        .into_iter()
        .map(|span| hew_analysis::RenameEdit {
            span,
            new_text: new_name.to_string(),
        })
        .chain(shorthand.into_iter().map(|span| hew_analysis::RenameEdit {
            span: hew_analysis::OffsetSpan {
                start: span.start,
                end: span.start,
            },
            new_text: format!("{new_name}: "),
        }))
        .collect())
}

/// Inspect another file's document for a pre-existing top-level item,
/// imported name, or local variable/parameter equal to `new_name`. If
/// found, push a conflict whose `offending_span` points at
/// `offending_visible_name`'s binding in that file (the name the
/// cross-file compositor would rewrite).
fn collect_cross_file_conflict(
    other_doc: &DocumentState,
    new_name: &str,
    offending_visible_name: &str,
    conflicts: &mut Vec<hew_analysis::RenameConflict>,
) {
    collect_cross_file_conflict_raw(
        &other_doc.source,
        &other_doc.parse_result,
        new_name,
        offending_visible_name,
        conflicts,
    );
}

/// Core conflict-detection logic over raw `(source, parse_result)`.  Called
/// from both `collect_cross_file_conflict` (open docs) and the disk-importer
/// scanner (#1285).
fn collect_cross_file_conflict_raw(
    source: &str,
    parse_result: &ParseResult,
    new_name: &str,
    offending_visible_name: &str,
    conflicts: &mut Vec<hew_analysis::RenameConflict>,
) {
    if hew_analysis::references::is_top_level_name(parse_result, new_name) {
        if let Some(existing) =
            hew_analysis::definition::find_definition(source, parse_result, new_name)
        {
            let offending = hew_analysis::definition::find_definition(
                source,
                parse_result,
                offending_visible_name,
            )
            .unwrap_or(existing);
            conflicts.push(hew_analysis::RenameConflict {
                kind: hew_analysis::RenameConflictKind::ShadowsTopLevel,
                existing_span: existing,
                offending_span: offending,
                message: format!(
                    "renaming would clash with existing top-level '{new_name}' in another file"
                ),
            });
        }
    } else if let Some(existing) =
        hew_analysis::definition::find_matching_import(parse_result, new_name)
    {
        let offending =
            hew_analysis::definition::find_definition(source, parse_result, offending_visible_name)
                .unwrap_or(existing);
        conflicts.push(hew_analysis::RenameConflict {
            kind: hew_analysis::RenameConflictKind::ShadowsImport,
            existing_span: existing,
            offending_span: offending,
            message: format!("renaming would clash with imported '{new_name}' in another file"),
        });
    }

    // Check every usage site of the imported binding in this file: if
    // `new_name` is already a local variable or parameter in scope at any
    // usage, renaming would silently shadow it there.
    let usage_spans = hew_analysis::references::find_import_binding_references(
        parse_result,
        offending_visible_name,
    );
    for usage in usage_spans {
        if let Some(existing) = hew_analysis::definition::find_local_binding_definition(
            source,
            parse_result,
            new_name,
            usage.start,
        ) {
            // Deduplicate on (existing, offending): many usages may share
            // the same in-scope local, and we only need one conflict per pair.
            if !conflicts
                .iter()
                .any(|c| c.existing_span == existing && c.offending_span == usage)
            {
                conflicts.push(hew_analysis::RenameConflict {
                    kind: hew_analysis::RenameConflictKind::ShadowsLocal,
                    existing_span: existing,
                    offending_span: usage,
                    message: format!(
                        "renaming would shadow local '{new_name}' at a usage site in another file"
                    ),
                });
            }
            continue;
        }
        if let Some(existing) =
            hew_analysis::definition::find_param_definition(parse_result, new_name, usage.start)
        {
            if !conflicts
                .iter()
                .any(|c| c.existing_span == existing && c.offending_span == usage)
            {
                conflicts.push(hew_analysis::RenameConflict {
                    kind: hew_analysis::RenameConflictKind::ShadowsLocal,
                    existing_span: existing,
                    offending_span: usage,
                    message: format!(
                        "renaming would shadow parameter '{new_name}' at a usage site in another file"
                    ),
                });
            }
        }
    }
}

// ── Indexed unopened-importer lookup (#1285, #1287, #1288, #1290) ────

/// Query the cached [`WorkspaceIndex`] importer graph for unopened disk files
/// under `root` that import `renamed_name` non-aliased from `definition_uri`,
/// and run `collect_cross_file_conflict_raw` against only those matching
/// importers.
///
/// The index skips intra-tree symlinked directories (#1290), prunes `.git`,
/// `target`, and worktree directories, and propagates filesystem I/O errors as
/// `RenameError::Io` (#1288).
fn scan_disk_importers_for_conflicts(
    definition_uri: &Url,
    renamed_name: &str,
    new_name: &str,
    root: &std::path::Path,
    open_uris: &HashSet<Url>,
    workspace_index: &WorkspaceIndex,
    conflicts: &mut Vec<hew_analysis::RenameConflict>,
) -> Result<(), hew_analysis::RenameError> {
    let importers = workspace_index.unopened_conflict_importers(
        root,
        definition_uri,
        renamed_name,
        open_uris,
    )?;
    for importer in importers {
        let source = std::fs::read_to_string(&importer.path)
            .map_err(|e| hew_analysis::RenameError::from((importer.path.clone(), e)))?;
        let parse_result = hew_parser::parse(&source);
        collect_cross_file_conflict_raw(&source, &parse_result, new_name, renamed_name, conflicts);
    }
    Ok(())
}

/// Query the cached [`WorkspaceIndex`] importer graph for unopened files on
/// disk that import `renamed_name` from `definition_uri`.
///
/// Used to extend the edit set in [`build_workspace_edit`] for unopened sibling
/// importers. I/O errors propagate as `RenameError::Io` (#1288).
fn collect_unopened_sibling_importers_for_edits(
    definition_uri: &Url,
    renamed_name: &str,
    root: &std::path::Path,
    open_uris: &HashSet<Url>,
    workspace_index: &WorkspaceIndex,
) -> Result<Vec<NamedImportMatch>, hew_analysis::RenameError> {
    workspace_index.unopened_named_importers(root, definition_uri, renamed_name, open_uris)
}

// ── Cross-file go-to-definition ───────────────────────────────────────

/// Search for the definition of `word` in the files imported by the current
/// file's `parse_result`.
///
/// Resolution order for each matching import:
/// 1. Open documents already held by the server (no disk I/O).
/// 2. The file on disk (parsed on demand).
///
/// Returns `(target_uri, range)` for the first match found, or `None`.
pub(super) fn find_cross_file_definition(
    current_uri: &Url,
    imports: &[hew_parser::ast::ImportDecl],
    word: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[PathBuf],
) -> Option<(Url, Range)> {
    const MAX_TRANSITIVE_IMPORT_HOPS: usize = 1;

    let mut seen = HashSet::from([current_uri.clone()]);
    find_cross_file_definition_impl(
        current_uri,
        imports,
        word,
        documents,
        extra_pkg_paths,
        &mut seen,
        MAX_TRANSITIVE_IMPORT_HOPS,
    )
}

fn find_cross_file_definition_impl(
    current_uri: &Url,
    imports: &[hew_parser::ast::ImportDecl],
    word: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[PathBuf],
    seen: &mut HashSet<Url>,
    remaining_hops: usize,
) -> Option<(Url, Range)> {
    for import in imports {
        let Some(target_uri) = compute_import_uri(
            current_uri,
            import,
            documents.iter().map(|entry| entry.key().clone()),
            extra_pkg_paths,
        ) else {
            continue;
        };
        let path = target_uri.to_checked_file_path()?;

        // Selections retain the same module qualifier as whole imports.
        if import
            .module_binding()
            .is_some_and(|binding| binding.name.as_str() == word)
            && (documents.contains_key(&target_uri) || path.exists())
        {
            return Some((target_uri, Range::default()));
        }
        let Some(spec) = &import.spec else { continue };
        let Some(entry) = spec
            .items()
            .find(|name| name.alias.unwrap_or(name.name).name.as_str() == word)
        else {
            continue;
        };
        let search_name = entry.name.name.as_str();
        if !seen.insert(target_uri.clone()) {
            continue;
        }

        let result = if let Some(doc) = documents.get(&target_uri) {
            if let Some(range) = find_definition_in_ast(
                &doc.source,
                &doc.line_offsets,
                &doc.parse_result,
                search_name,
            ) {
                Some((target_uri.clone(), range))
            } else if remaining_hops == 0 {
                None
            } else {
                let nested_imports = collect_import_items(&doc.parse_result)
                    .into_iter()
                    .map(|(import, _)| import)
                    .collect::<Vec<_>>();
                find_cross_file_definition_impl(
                    &target_uri,
                    &nested_imports,
                    search_name,
                    documents,
                    extra_pkg_paths,
                    seen,
                    remaining_hops - 1,
                )
            }
        } else {
            load_navigation_target(&path).and_then(|(source, line_offsets, parse_result)| {
                if let Some(range) =
                    find_definition_in_ast(&source, &line_offsets, &parse_result, search_name)
                {
                    return Some((target_uri.clone(), range));
                }

                if remaining_hops == 0 {
                    return None;
                }

                let nested_imports = collect_import_items(&parse_result)
                    .into_iter()
                    .map(|(import, _)| import)
                    .collect::<Vec<_>>();

                find_cross_file_definition_impl(
                    &target_uri,
                    &nested_imports,
                    search_name,
                    documents,
                    extra_pkg_paths,
                    seen,
                    remaining_hops - 1,
                )
            })
        };

        seen.remove(&target_uri);

        if result.is_some() {
            return result;
        }
    }
    None
}

fn load_navigation_target(path: &std::path::Path) -> Option<(String, Vec<usize>, ParseResult)> {
    if path.exists() {
        if let Ok(source) = std::fs::read_to_string(path) {
            let parse_result = hew_parser::parse(&source);
            let line_offsets = compute_line_offsets(&source);
            return Some((source, line_offsets, parse_result));
        }
    }

    None
}

// ── Stdlib / workspace-wide navigation ───────────────────────────────

/// Look up a definition of `word` in the cached [`WorkspaceIndex`] without
/// requiring an explicit `import` declaration in the caller.
///
/// This covers builtin functions defined in `std/builtins.hew` (e.g. `println`)
/// that are always in scope but never imported. It falls back gracefully when
/// no workspace root exists or when the symbol is a Rust-registered type-method
/// builtin with no `.hew` source.
pub(super) fn find_stdlib_definition(
    current_uri: &Url,
    imports: &[hew_parser::ast::ImportDecl],
    word: &str,
    documents: &DashMap<Url, DocumentState>,
    workspace_index: &WorkspaceIndex,
) -> Option<(Url, Range)> {
    workspace_index.sync_untracked_open_documents(documents);
    let root = workspace_index.resolve_root_for_uri(current_uri)?;
    let open_uris: Vec<Url> = documents.iter().map(|entry| entry.key().clone()).collect();

    // Exclude the current file and any files already searched by the
    // import-gated path so we do not return a duplicate target.
    let mut excluded_keys: HashSet<Url> = HashSet::from([source_file_key(current_uri)]);
    for import in imports {
        if let Some(target_uri) = compute_import_uri(
            current_uri,
            import,
            open_uris.iter().cloned(),
            workspace_index.extra_pkg_paths(),
        ) {
            excluded_keys.insert(source_file_key(&target_uri));
        }
    }

    workspace_index.find_definition_in_root(&root, word, &excluded_keys, &open_uris)
}

/// Collect all occurrences of `name` across workspace files indexed under the
/// current root, using [`WorkspaceIndex`]'s inverted identifier index so only
/// files mentioning `name` are inspected.
///
/// Used by `build_reference_locations` when `name` is a stdlib/builtin symbol
/// not found via the import-gated path.
fn collect_workspace_references(
    current_uri: &Url,
    name: &str,
    include_declaration: bool,
    documents: &DashMap<Url, DocumentState>,
    workspace_index: &WorkspaceIndex,
) -> Vec<Location> {
    workspace_index.sync_untracked_open_documents(documents);
    let Some(root) = workspace_index.resolve_root_for_uri(current_uri) else {
        return Vec::new();
    };
    let open_uris: Vec<Url> = documents.iter().map(|entry| entry.key().clone()).collect();
    let candidates = workspace_index.reference_candidates_in_root(&root, name, &open_uris);
    let mut locations = Vec::new();

    for candidate in candidates {
        if include_declaration {
            if let Some(range) = candidate.definition_range {
                locations.push(Location {
                    uri: candidate.uri.clone(),
                    range,
                });
            }
        }

        if let Some(doc) = documents.get(&candidate.uri) {
            if candidate
                .open_source
                .as_deref()
                .is_none_or(|open_src| open_src == doc.source)
            {
                let ref_spans = hew_analysis::references::find_all_name_occurrences(
                    &doc.source,
                    &doc.parse_result,
                    name,
                );
                for span in ref_spans {
                    push_location_for_span(
                        &mut locations,
                        &candidate.uri,
                        &doc.source,
                        &doc.line_offsets,
                        span,
                    );
                }
                continue;
            }
        }

        if let Some(open_source) = &candidate.open_source {
            let parse_result = hew_parser::parse(open_source);
            let line_offsets = compute_line_offsets(open_source);
            let ref_spans = hew_analysis::references::find_all_name_occurrences(
                open_source,
                &parse_result,
                name,
            );
            for span in ref_spans {
                push_location_for_span(
                    &mut locations,
                    &candidate.uri,
                    open_source,
                    &line_offsets,
                    span,
                );
            }
        } else if let Some(path) = &candidate.path {
            if let Some((source, line_offsets, parse_result)) = load_navigation_target(path) {
                let ref_spans = hew_analysis::references::find_all_name_occurrences(
                    &source,
                    &parse_result,
                    name,
                );
                for span in ref_spans {
                    push_location_for_span(
                        &mut locations,
                        &candidate.uri,
                        &source,
                        &line_offsets,
                        span,
                    );
                }
            }
        }
    }

    locations
}

// ── Document links ──────────────────────────────────────────────────

pub(super) fn build_document_links(
    uri: &Url,
    source: &str,
    lo: &[usize],
    parse_result: &ParseResult,
    extra_pkg_paths: &[PathBuf],
) -> Vec<DocumentLink> {
    let mut links = Vec::new();

    for (item, span) in &parse_result.program.items {
        if let Item::Import(import) = item {
            let Some(target_uri) =
                compute_import_uri(uri, import, std::iter::empty(), extra_pkg_paths)
            else {
                continue;
            };
            let Some(path) = target_uri.to_checked_file_path() else {
                continue;
            };
            if !path.exists() {
                continue;
            }
            let tooltip = format!(
                "Open {}",
                path.file_name().unwrap_or_default().to_string_lossy()
            );
            links.push(DocumentLink {
                range: span_to_range(source, lo, span),
                target: Some(target_uri),
                tooltip: Some(tooltip),
                data: None,
            });
        }
    }
    links
}

#[cfg(test)]
mod tests {
    use super::*;

    fn make_doc(source: &str) -> DocumentState {
        DocumentState {
            expanded_program: None,
            source: source.to_string(),
            line_offsets: compute_line_offsets(source),
            parse_result: hew_parser::parse(source),
            type_output: None,
            dependency_uris: None,
            diagnostics_by_uri: HashMap::new(),
        }
    }

    fn make_test_uri(posix_path: &str) -> Url {
        #[cfg(windows)]
        let path = std::path::PathBuf::from(format!("C:{posix_path}"));
        #[cfg(not(windows))]
        let path = std::path::PathBuf::from(posix_path);
        Url::from_checked_file_path(path).expect("test path should be an absolute file path")
    }

    fn first_named_import_match(
        source: &str,
        source_uri: &Url,
        target_uri: &Url,
    ) -> NamedImportMatch {
        let parse_result = hew_parser::parse(source);
        let (import, span) = collect_import_items(&parse_result)
            .into_iter()
            .next()
            .expect("expected import item");
        let Some(hew_parser::ast::ImportSpec::Names(names)) = import.spec else {
            panic!("expected named import");
        };
        let import_name = names.first().expect("expected imported name");
        let (import_name_span, visible_name_span) =
            find_named_import_spans(source, &span, import_name).expect("expected import spans");
        NamedImportMatch {
            importer_uri: source_uri.clone(),
            imported_uri: target_uri.clone(),
            imported_name: import_name.name.to_string(),
            visible_name: import_name
                .alias
                .map_or(import_name.name.name.as_str(), |ident| ident.name.as_str())
                .to_string(),
            import_name_span,
            visible_name_span,
            has_alias: import_name.alias.is_some(),
        }
    }

    #[test]
    fn importer_fanout_helper_includes_usage_spans_for_non_aliased_imports() {
        let source = "import util.{ greet };\nfn main() -> i32 { greet() }";
        let source_uri = make_test_uri("/project/main.hew");
        let target_uri = make_test_uri("/project/util.hew");
        let importer = first_named_import_match(source, &source_uri, &target_uri);
        let parse_result = hew_parser::parse(source);

        let spans = collect_importer_fanout_spans(&parse_result, &importer);
        assert_eq!(spans.len(), 2, "expected import token + usage span");
        assert_eq!(spans[0], importer.import_name_span);
        assert!(spans[1].start > importer.import_name_span.end);
    }

    #[test]
    fn importer_fanout_helper_skips_usage_spans_for_aliased_imports() {
        let source = "import util.{ greet as hello };\nfn main() -> i32 { hello() }";
        let source_uri = make_test_uri("/project/main.hew");
        let target_uri = make_test_uri("/project/util.hew");
        let importer = first_named_import_match(source, &source_uri, &target_uri);
        let parse_result = hew_parser::parse(source);

        let spans = collect_importer_fanout_spans(&parse_result, &importer);
        assert_eq!(spans, vec![importer.import_name_span]);
    }

    #[test]
    fn import_originated_rename_conflicts_detect_definition_file_clash() {
        let main_source = "import util.{ greet };\nfn main() -> i32 { greet() }";
        let util_source = "pub fn greet() -> i32 { 1 }\npub fn hello() -> i32 { 2 }";
        let main_uri = make_test_uri("/project/main.hew");
        let util_uri = make_test_uri("/project/util.hew");
        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(main_uri.clone(), make_doc(main_source));
        documents.insert(util_uri.clone(), make_doc(util_source));

        let main_doc = documents.get(&main_uri).expect("main doc");
        let (import_match, _) = find_resolved_named_import_match(
            &main_uri,
            &main_doc,
            main_source.find("greet").expect("import token"),
            "greet",
            &documents,
            &[],
        )
        .expect("expected resolved import match");
        let importer_index = build_named_importer_index(&documents, &[]);
        let workspace_index = WorkspaceIndex::new();
        let mut conflicts = Vec::new();

        collect_import_originated_rename_conflicts(
            &main_uri,
            &import_match,
            "hello",
            &documents,
            &importer_index,
            &workspace_index,
            &mut conflicts,
        )
        .expect("helper should complete");

        assert!(conflicts.iter().any(|conflict| {
            conflict.kind == hew_analysis::RenameConflictKind::ShadowsTopLevel
        }));
    }

    // ── stdlib navigation tests ───────────────────────────────────────────────

    /// Build a temporary workspace with the given (`relative_path`, content) pairs.
    /// Returns the workspace root and the list of file URIs.
    fn make_temp_workspace(files: &[(&str, &str)]) -> (std::path::PathBuf, Vec<Url>) {
        static COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let (secs, nanos) = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map_or((0u64, 0u32), |d| (d.as_secs(), d.subsec_nanos()));
        let root = std::env::temp_dir().join(format!(
            "hew-nav-test-{:x}-{:x}-{}-{}",
            secs,
            nanos,
            std::process::id(),
            COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed),
        ));
        let mut uris = Vec::new();
        for (rel, content) in files {
            let path = root.join(rel);
            if let Some(parent) = path.parent() {
                std::fs::create_dir_all(parent).expect("create dir");
            }
            std::fs::write(&path, content).expect("write file");
            uris.push(Url::from_checked_file_path(&path).expect("valid path"));
        }
        (root, uris)
    }

    #[test]
    fn goto_def_stdlib_returns_location_in_builtins() {
        // Workspace: main.hew uses println (no import needed — it's a stdlib builtin)
        // std/builtins.hew defines println
        let main_src = "fn main() {\n    println(42);\n}\n";
        let builtins_src = "pub fn println(value: dyn Display) {}\n";

        let (root, uris) =
            make_temp_workspace(&[("std/builtins.hew", builtins_src), ("main.hew", main_src)]);
        let main_uri = &uris[1];

        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(main_uri.clone(), make_doc(main_src));

        // offset of `println` in main_src: "fn main() {\n    " = 17 chars, then `println`
        let offset = main_src.find("println").expect("println in source");
        let word = "println";
        let imports: Vec<hew_parser::ast::ImportDecl> = Vec::new(); // no imports

        let result =
            find_stdlib_definition(main_uri, &imports, word, &documents, &WorkspaceIndex::new());

        std::fs::remove_dir_all(&root).ok();

        let (target_uri, _range) = result.expect("should find println in stdlib");
        assert!(
            target_uri.as_str().contains("builtins"),
            "expected builtins.hew, got: {target_uri:?}"
        );
        let _ = offset; // used to verify the test setup
    }

    #[test]
    fn find_references_stdlib_println_returns_cross_file_locations() {
        // Workspace: main.hew + other.hew both call println, std/builtins.hew defines it
        let main_src = "fn main() {\n    println(1);\n    println(2);\n}\n";
        let other_src = "fn run() {\n    println(3);\n}\n";
        let builtins_src = "pub fn println(value: dyn Display) {}\n";

        let (root, uris) = make_temp_workspace(&[
            ("std/builtins.hew", builtins_src),
            ("main.hew", main_src),
            ("other.hew", other_src),
        ]);
        let main_uri = &uris[1];
        let other_uri = &uris[2];

        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(main_uri.clone(), make_doc(main_src));
        documents.insert(other_uri.clone(), make_doc(other_src));

        // offset of first `println` in main_src
        let offset = main_src.find("println").expect("println in source");
        let main_doc = documents.get(main_uri).expect("main doc");

        let locations = build_reference_locations(
            main_uri,
            &main_doc,
            offset,
            true,
            &documents,
            &WorkspaceIndex::new(),
        );

        drop(main_doc);
        std::fs::remove_dir_all(&root).ok();

        // Must have at least 2 cross-file locations (main.hew + other.hew)
        assert!(
            locations.len() >= 2,
            "expected >=2 locations for stdlib println, got {}: {locations:?}",
            locations.len()
        );
        let uris_found: Vec<_> = locations.iter().map(|l| l.uri.as_str()).collect();
        let has_cross_file = uris_found
            .iter()
            .any(|u| u.contains("other") || u.contains("builtins"));
        assert!(
            has_cross_file,
            "expected at least one cross-file location, got: {uris_found:?}"
        );
    }

    // ── local/param isolation tests (real workspace, not fake URI) ────────────

    #[test]
    fn references_local_variable_not_contaminated_by_workspace() {
        // Two files each define a local `x`.  References on `x` in a.hew must
        // return only locations inside a.hew — the workspace scan must not
        // bleed into b.hew.
        let a_src = "fn a() -> i32 { let x = 1; x }\n";
        let b_src = "fn b() -> i32 { let x = 2; x }\n";
        let builtins_src = "pub fn println(value: dyn Display) {}\n";

        let (root, uris) = make_temp_workspace(&[
            ("std/builtins.hew", builtins_src),
            ("a.hew", a_src),
            ("b.hew", b_src),
        ]);
        let a_uri = &uris[1];
        let b_uri = &uris[2];

        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(a_uri.clone(), make_doc(a_src));
        documents.insert(b_uri.clone(), make_doc(b_src));

        // offset of the `x` usage (after the binding) in a_src
        let offset = a_src.rfind('x').expect("x usage in a_src");
        let a_doc = documents.get(a_uri).expect("a doc");

        let locations = build_reference_locations(
            a_uri,
            &a_doc,
            offset,
            true,
            &documents,
            &WorkspaceIndex::new(),
        );

        drop(a_doc);
        std::fs::remove_dir_all(&root).ok();

        // Every returned location must be inside a.hew — none in b.hew.
        for loc in &locations {
            assert!(
                loc.uri == *a_uri,
                "expected only a.hew locations, got: {:?}",
                loc.uri
            );
        }
        assert!(
            !locations.is_empty(),
            "expected at least the declaration + usage of x in a.hew"
        );
    }

    #[test]
    fn references_param_not_contaminated_by_workspace() {
        // Two files each have a parameter named `x`.  References on the param
        // usage in a.hew must not include b.hew locations.
        let a_src = "fn a(x: i32) -> i32 { x }\n";
        let b_src = "fn b(x: i32) -> i32 { x }\n";
        let builtins_src = "pub fn println(value: dyn Display) {}\n";

        let (root, uris) = make_temp_workspace(&[
            ("std/builtins.hew", builtins_src),
            ("a.hew", a_src),
            ("b.hew", b_src),
        ]);
        let a_uri = &uris[1];
        let b_uri = &uris[2];

        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(a_uri.clone(), make_doc(a_src));
        documents.insert(b_uri.clone(), make_doc(b_src));

        // offset of the `x` usage (body) in a_src
        let offset = a_src.rfind('x').expect("x usage in a_src");
        let a_doc = documents.get(a_uri).expect("a doc");

        let locations = build_reference_locations(
            a_uri,
            &a_doc,
            offset,
            true,
            &documents,
            &WorkspaceIndex::new(),
        );

        drop(a_doc);
        std::fs::remove_dir_all(&root).ok();

        // Every returned location must be inside a.hew — none in b.hew.
        for loc in &locations {
            assert!(
                loc.uri == *a_uri,
                "expected only a.hew locations, got: {:?}",
                loc.uri
            );
        }
        assert!(
            !locations.is_empty(),
            "expected at least the param declaration + usage of x in a.hew"
        );
    }

    #[test]
    fn definition_originated_rename_conflicts_detect_importer_shadow() {
        let util_source = "pub fn foo() -> i32 { 1 }";
        let main_source =
            "import util.{ foo };\nimport other.{ bar };\nfn main() -> i32 { foo() + bar() }";
        let other_source = "pub fn bar() -> i32 { 2 }";
        let util_uri = make_test_uri("/project/util.hew");
        let main_uri = make_test_uri("/project/main.hew");
        let other_uri = make_test_uri("/project/other.hew");
        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(util_uri.clone(), make_doc(util_source));
        documents.insert(main_uri.clone(), make_doc(main_source));
        documents.insert(other_uri, make_doc(other_source));

        let importer_index = build_named_importer_index(&documents, &[]);
        let workspace_index = WorkspaceIndex::new();
        let mut conflicts = Vec::new();
        collect_definition_originated_rename_conflicts(
            &util_uri,
            "foo",
            "bar",
            &documents,
            &importer_index,
            &workspace_index,
            &mut conflicts,
        )
        .expect("helper should complete");

        assert!(conflicts
            .iter()
            .any(|conflict| { conflict.kind == hew_analysis::RenameConflictKind::ShadowsImport }));
    }

    // ── goto-def guard test (real workspace) ──────────────────────────────────

    #[test]
    fn goto_def_local_not_jumping_to_unrelated_top_level() {
        // main.hew has a local `x`; other.hew has a top-level `pub fn x()`.
        // Without the guard, find_stdlib_definition returns the other.hew
        // location.  The goto_definition handler must suppress that via the
        // is_local_or_param check before calling find_stdlib_definition.
        //
        // This test verifies both legs of the guard:
        //   (a) find_local_binding_definition returns Some for `x` → guard fires.
        //   (b) find_stdlib_definition *would* find `x` in other.hew → confirming
        //       the contamination is real and the guard is necessary.
        let main_src = "fn main() { let x = 1; x }\n";
        let other_src = "pub fn x() -> i32 { 99 }\n";
        let builtins_src = "pub fn println(value: dyn Display) {}\n";

        let (root, uris) = make_temp_workspace(&[
            ("std/builtins.hew", builtins_src),
            ("main.hew", main_src),
            ("other.hew", other_src),
        ]);
        let main_uri = &uris[1];
        let other_uri = &uris[2];

        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(main_uri.clone(), make_doc(main_src));
        documents.insert(other_uri.clone(), make_doc(other_src));

        // offset of the `x` usage (after `let x = 1;`) in main_src
        let offset = main_src.rfind('x').expect("x usage in main_src");
        let main_doc = documents.get(main_uri).expect("main doc");

        // (a) Guard fires: x is locally bound at this offset.
        let local_def = hew_analysis::definition::find_local_binding_definition(
            &main_doc.source,
            &main_doc.parse_result,
            "x",
            offset,
        );
        let param_def =
            hew_analysis::definition::find_param_definition(&main_doc.parse_result, "x", offset);
        let is_local_or_param = local_def.is_some() || param_def.is_some();
        drop(main_doc);

        // (b) Contamination is real: without the guard, find_stdlib_definition
        //     would resolve `x` to other.hew.
        let imports: Vec<hew_parser::ast::ImportDecl> = Vec::new();
        let stdlib_result =
            find_stdlib_definition(main_uri, &imports, "x", &documents, &WorkspaceIndex::new());

        std::fs::remove_dir_all(&root).ok();

        assert!(
            is_local_or_param,
            "expected x to be recognised as a local binding at its usage offset"
        );
        let (contamination_uri, _) = stdlib_result
            .expect("find_stdlib_definition should find pub fn x() in other.hew without the guard");
        assert!(
            contamination_uri.as_str().contains("other"),
            "expected contamination target to be other.hew, got: {contamination_uri:?}"
        );
        // The goto_definition handler's guard (is_local_or_param == true) would
        // skip calling find_stdlib_definition, so no location in other.hew
        // is returned.  This test documents that both the guard and the
        // contamination path are real.
    }

    #[test]
    fn workspace_index_caches_queries_and_tracks_open_close_and_disk_updates() {
        let builtins_src = "pub fn println(value: dyn Display) {}\n";
        let main_src = "fn main() {\n    println(1);\n    helper_v1();\n}\n";
        let helper_disk_src = "pub fn helper_v1() -> i64 { 1 }\n";

        let (root, uris) = make_temp_workspace(&[
            ("std/builtins.hew", builtins_src),
            ("main.hew", main_src),
            ("helper.hew", helper_disk_src),
        ]);
        let builtins_uri = &uris[0];
        let main_uri = &uris[1];
        let helper_uri = &uris[2];
        let helper_path = root.join("helper.hew");

        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(main_uri.clone(), make_doc(main_src));

        let index = WorkspaceIndex::new();
        let imports = Vec::new();

        // 1. Lazy initial population on first goto-def query.
        let (target_uri, _) =
            find_stdlib_definition(main_uri, &imports, "println", &documents, &index)
                .expect("should resolve println from std/builtins.hew");
        assert!(same_source_file(&target_uri, builtins_uri));
        let parses_after_warmup = index.stats().disk_parses;
        assert_eq!(
            parses_after_warmup, 2,
            "only unopened disk files are parsed"
        );

        // 2. Cache hit: repeated goto-def and references do zero disk re-parses.
        let (helper_target, _) =
            find_stdlib_definition(main_uri, &imports, "helper_v1", &documents, &index)
                .expect("should resolve helper_v1 from helper.hew");
        assert!(same_source_file(&helper_target, helper_uri));
        let main_doc = documents.get(main_uri).expect("main doc");
        let refs = build_reference_locations(
            main_uri,
            &main_doc,
            main_src.find("println").expect("println offset"),
            true,
            &documents,
            &index,
        );
        drop(main_doc);
        assert!(
            refs.iter()
                .any(|loc| same_source_file(&loc.uri, builtins_uri)),
            "references should include std/builtins.hew declaration: {refs:?}"
        );
        assert_eq!(
            index.stats().disk_parses,
            parses_after_warmup,
            "cache hits must not re-parse unchanged disk files"
        );

        // 3. Incremental open buffer edit overrides disk without touching disk.
        let helper_live_src = "pub fn helper_live() -> i64 { 2 }\n";
        documents.insert(helper_uri.clone(), make_doc(helper_live_src));
        index.upsert_open_document(
            helper_uri,
            helper_live_src,
            &[main_uri.clone(), helper_uri.clone()],
        );
        assert!(
            find_stdlib_definition(main_uri, &imports, "helper_live", &documents, &index).is_some(),
            "incremental open buffer edit must be visible immediately"
        );
        assert!(
            find_stdlib_definition(main_uri, &imports, "helper_v1", &documents, &index).is_none(),
            "replaced disk symbol must not be returned while open buffer removes it"
        );
        assert_eq!(
            index.stats().disk_parses,
            parses_after_warmup,
            "open buffer update must not re-parse disk files"
        );

        // 4. Closing the unsaved buffer falls back cleanly to the disk file.
        documents.remove(helper_uri);
        index.close_document(helper_uri, std::slice::from_ref(main_uri));
        assert!(
            find_stdlib_definition(main_uri, &imports, "helper_v1", &documents, &index).is_some(),
            "closing unsaved buffer must restore disk definition"
        );
        assert!(
            find_stdlib_definition(main_uri, &imports, "helper_live", &documents, &index).is_none()
        );

        // 5. External disk edit (same length, no watcher event) invalidates only that file.
        let parses_before_external = index.stats().disk_parses;
        std::fs::write(&helper_path, "pub fn helper_v2() -> i64 { 1 }\n")
            .expect("externally overwrite helper.hew");
        let (updated_target, _) =
            find_stdlib_definition(main_uri, &imports, "helper_v2", &documents, &index)
                .expect("external disk edit must be picked up by staleness check");
        assert!(same_source_file(&updated_target, helper_uri));
        assert!(
            find_stdlib_definition(main_uri, &imports, "helper_v1", &documents, &index).is_none()
        );
        assert_eq!(
            index.stats().disk_parses,
            parses_before_external + 1,
            "external edit to one file must re-parse only that file"
        );

        let _ = std::fs::remove_dir_all(&root);
    }

    #[test]
    fn workspace_index_rename_conflicts_track_cached_and_externally_edited_importers() {
        let util_src = "pub fn greet() -> i64 { 1 }\n";
        let importer_clean = "import util.{ greet };\nfn run() -> i64 { greet() }\n";
        let importer_clash = "import util.{ greet };\npub fn hello() -> i64 { greet() }\n";

        let (root, uris) = make_temp_workspace(&[
            (
                "std/builtins.hew",
                "pub fn println(value: dyn Display) {}\n",
            ),
            ("util.hew", util_src),
            ("importer.hew", importer_clean),
        ]);
        let util_uri = &uris[1];
        let importer_path = root.join("importer.hew");

        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(util_uri.clone(), make_doc(util_src));
        let index = WorkspaceIndex::new();

        let util_doc = documents.get(util_uri).expect("util doc");
        let offset = util_src.find("greet").expect("greet offset");

        // First rename plan succeeds and warms the importer index.
        let edit = plan_workspace_rename(util_uri, &util_doc, offset, "hello", &documents, &index)
            .expect("clean importer should allow rename")
            .expect("rename should produce workspace edit");
        assert!(edit.changes.as_ref().is_some_and(|c| c.len() == 2));
        let parses_after_first = index.stats().disk_parses;

        // Second identical plan hits cache without re-parsing unchanged files.
        let _ = plan_workspace_rename(util_uri, &util_doc, offset, "salute", &documents, &index)
            .expect("second rename plan should succeed");
        assert_eq!(index.stats().disk_parses, parses_after_first);

        // External disk edit introduces a top-level `hello` clash in importer.hew.
        std::fs::write(&importer_path, importer_clash).expect("introduce clash on disk");
        let err = plan_workspace_rename(util_uri, &util_doc, offset, "hello", &documents, &index)
            .expect_err("external disk clash must be detected by staleness sync");
        assert!(
            matches!(err, hew_analysis::RenameError::Conflicts { ref conflicts }
                if conflicts.iter().any(|c| c.kind == hew_analysis::RenameConflictKind::ShadowsTopLevel)),
            "expected ShadowsTopLevel conflict, got {err:?}"
        );
        assert_eq!(index.stats().disk_parses, parses_after_first + 1);

        drop(util_doc);
        let _ = std::fs::remove_dir_all(&root);
    }
}
