use std::borrow::Cow;
use std::cell::OnceCell;
use std::collections::{HashMap, HashSet, VecDeque};
use std::rc::Rc;

use dashmap::DashMap;
use hew_analysis::util::compute_line_offsets;
#[cfg(test)]
use hew_hir::verify_hir;
use hew_hir::{lower_program_host_target, HirDiagnostic, HirDiagnosticKind, ResolutionCtx};
use hew_parser::ParseDiagnosticKind;
use hew_types::error::{Severity, TypeErrorKind};
use hew_types::{LintId, TypeCheckOutput};
use tower_lsp_server::ls_types::{
    CodeDescription, Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, DiagnosticTag,
    Location, NumberOrString, Uri as Url,
};

use super::uri::{same_source_file, source_file_key, FileUriExt};
#[cfg(test)]
use super::UriParse;
use super::{DiagnosticMap, DocumentState};

// ── In-memory module resolution ──────────────────────────────────────

/// Keep the URI under which the editor opened a source, even when the compiler
/// reports its canonical filesystem path. Exact spellings take precedence.
pub(super) fn open_document_uri(uri: &Url, documents: &DashMap<Url, DocumentState>) -> Url {
    if documents.contains_key(uri) {
        return uri.clone();
    }
    documents
        .iter()
        .filter(|entry| same_source_file(uri, entry.key()))
        .map(|entry| entry.key().clone())
        .min_by(|left, right| left.as_str().cmp(right.as_str()))
        .unwrap_or_else(|| uri.clone())
}

/// Return the source text for a file, preferring open editor buffers over disk
/// so unsaved edits to an imported module are visible to its importers.
pub(super) fn source_for_path(
    path: &std::path::Path,
    documents: &DashMap<Url, DocumentState>,
) -> Option<String> {
    if let Some(url) = Url::from_checked_file_path(path) {
        if let Some(doc) = documents.get(&open_document_uri(&url, documents)) {
            return Some(doc.source.clone());
        }
    }
    std::fs::read_to_string(path).ok()
}

pub(super) fn merge_diagnostics(into: &mut DiagnosticMap, from: &DiagnosticMap) {
    for (uri, diagnostics) in from {
        into.entry(uri.clone())
            .or_default()
            .extend(diagnostics.iter().cloned());
    }
}

pub(super) fn sort_and_dedup_diagnostics(diagnostics: &mut Vec<Diagnostic>) {
    diagnostics.sort_by(|left, right| {
        left.range
            .start
            .line
            .cmp(&right.range.start.line)
            .then(left.range.start.character.cmp(&right.range.start.character))
            .then(left.range.end.line.cmp(&right.range.end.line))
            .then(left.range.end.character.cmp(&right.range.end.character))
            .then(
                left.source
                    .as_deref()
                    .unwrap_or("")
                    .cmp(right.source.as_deref().unwrap_or("")),
            )
            .then(left.message.cmp(&right.message))
    });

    let mut seen = HashSet::new();
    diagnostics.retain(|diagnostic| seen.insert(format!("{diagnostic:?}")));
}

pub(super) fn collect_published_diagnostics(
    documents: &DashMap<Url, DocumentState>,
    publish_uris: HashSet<Url>,
) -> Vec<(Url, Vec<Diagnostic>)> {
    let mut diagnostics_by_uri = DiagnosticMap::new();
    for entry in documents {
        merge_diagnostics(&mut diagnostics_by_uri, &entry.value().diagnostics_by_uri);
    }

    for uri in publish_uris {
        diagnostics_by_uri.entry(uri).or_default();
    }

    let mut published: Vec<_> = diagnostics_by_uri.into_iter().collect();
    published.sort_by(|left, right| left.0.cmp(&right.0));
    for (_, diagnostics) in &mut published {
        sort_and_dedup_diagnostics(diagnostics);
    }
    published.sort_by(|(left_uri, _), (right_uri, _)| left_uri.as_str().cmp(right_uri.as_str()));
    published
}

/// The shared frontend's view of one open document.
///
/// Every source read consults the open buffers first, so an unsaved edit to an
/// imported module is visible to the importing file, and the root document's
/// own text overrides whatever is on disk for it.
fn document_set(
    root_path: &std::path::Path,
    root_source: &str,
    documents: &DashMap<Url, DocumentState>,
) -> hew_compile::SourceSet {
    let mut set = hew_compile::SourceSet::new();
    for entry in documents {
        if let Some(path) = entry.key().to_checked_file_path() {
            set.insert(path.into_owned(), entry.value().source.clone());
        }
    }
    set.insert(root_path.to_path_buf(), root_source.to_string());
    set
}

pub(super) fn frontend_options(
    root_path: &std::path::Path,
    root_source: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[std::path::PathBuf],
) -> hew_compile::FrontendOptions {
    hew_compile::FrontendOptions {
        pkg_path: extra_pkg_paths.first().cloned(),
        documents: document_set(root_path, root_source, documents),
        check_recovered_parse: true,
        ..hew_compile::FrontendOptions::default()
    }
}

/// The files the resolved program depends on, for the open-importer index.
/// `None` when resolution did not complete, so the set is unknown.
fn dependency_uris(
    program: &hew_parser::ast::Program,
    type_output: Option<&hew_types::TypeCheckOutput>,
) -> Option<Vec<Url>> {
    let module_graph = program.module_graph.as_ref()?;
    let mut uris: Vec<Url> = module_graph
        .modules
        .values()
        .flat_map(|module| module.source_paths.iter())
        .filter_map(Url::from_checked_file_path)
        .collect();
    if let Some(output) = type_output {
        uris.extend(
            output
                .inputs
                .iter()
                .filter_map(|input| Url::from_checked_file_path(&input.path)),
        );
    }
    uris.sort_by(|left, right| left.as_str().cmp(right.as_str()));
    uris.dedup();
    Some(uris)
}

pub(super) fn analyze_document(
    uri: &Url,
    source: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[std::path::PathBuf],
) -> DocumentState {
    analyze_document_with_batch(uri, source, documents, extra_pkg_paths, None)
}

pub(super) fn analyze_document_with_batch(
    uri: &Url,
    source: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[std::path::PathBuf],
    batch: Option<&mut hew_compile::SourceAnalysisBatch>,
) -> DocumentState {
    analyze_buffer(uri, source, documents, extra_pkg_paths, batch, None)
}

type RenameCapture<'a> = (
    &'a std::sync::Mutex<Option<super::project_rename::EditorCheck>>,
    u64,
);

#[expect(
    clippy::too_many_lines,
    reason = "one document pass retains checked source provenance through diagnostic publication"
)]
fn analyze_buffer(
    uri: &Url,
    source: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[std::path::PathBuf],
    batch: Option<&mut hew_compile::SourceAnalysisBatch>,
    capture: Option<RenameCapture<'_>>,
) -> DocumentState {
    let line_offsets = compute_line_offsets(source);
    // An untitled buffer has no file to anchor module resolution, so it is
    // checked as a standalone source under the server's working directory.
    // Its own text is what the driver reads either way, so both kinds of
    // document take the same run.
    let root_path = uri.to_checked_file_path().map_or_else(
        || std::path::PathBuf::from("./untitled.hew"),
        std::borrow::Cow::into_owned,
    );

    let label = root_path.display().to_string();
    let mut state = if let Some(batch) = batch {
        batch.run_source_frontend(source, &label)
    } else {
        let options = frontend_options(&root_path, source, documents, extra_pkg_paths);
        if let Some((slot, generation)) = capture {
            let mut batch = hew_compile::SourceAnalysisBatch::new(options);
            let state = batch.run_source_frontend(source, &label);
            if let Ok(mut cached) = slot.lock() {
                *cached = super::project_rename::EditorCheck::capture(&state, batch, generation);
            }
            state
        } else {
            hew_compile::run_source_frontend(source, &label, &options)
        }
    };
    let parse_result = state
        .parse_result
        .take()
        .expect("the document frontend parses the root buffer");

    let mut diagnostics_by_uri = build_frontend_diagnostics_by_uri(
        uri,
        source,
        &line_offsets,
        &state.diagnostics,
        state.stopped.as_ref(),
    );
    diagnostics_by_uri
        .entry(uri.clone())
        .or_default()
        .extend(super::generation::diagnostics(&root_path));

    let (mut type_output, admitted_sources) = state
        .typecheck_result
        .take()
        .map_or((None, None), |result| (result.tco, Some(result.sources)));
    let document_file = type_output.as_ref().and_then(|output| {
        let path = root_path
            .canonicalize()
            .unwrap_or_else(|_| root_path.clone());
        output.file_span_indices.path_index(&path)
    });

    // HIR and semantic diagnostics below read the checker's own indices; only
    // the stored copy that position queries use is re-keyed afterwards.
    // HIR lowering and ownership-SIR verification run only on a program the
    // checker accepted: a module already rejected upstream is not worth
    // lowering, and the upstream errors are the actionable signal. A program
    // the parser recovered was checked for its facts alone.
    let parse_recovered = parse_result
        .errors
        .iter()
        .any(|error| error.severity == hew_parser::Severity::Error);
    let mut cost_report = None;
    if let Some(tco) = type_output
        .as_ref()
        .filter(|tco| tco.errors.is_empty() && !parse_recovered)
    {
        let admitted_sources = admitted_sources.as_ref().expect("checked source context");
        let lower_output = lower_program_host_target(&state.program, tco, &ResolutionCtx);
        let analysis = hew_hir::analyze_hir(&lower_output.module);
        let hir_diagnostics =
            dedup_hir_diagnostics(lower_output.diagnostics, analysis.diagnostics().to_vec());
        let frontend_findings =
            hew_compile::hir_diagnostics_to_frontend(hir_diagnostics, admitted_sources);
        merge_diagnostics(
            &mut diagnostics_by_uri,
            &build_frontend_diagnostics_by_uri(
                uri,
                source,
                &line_offsets,
                &frontend_findings,
                None,
            ),
        );
        if frontend_findings.is_empty() {
            let (semantic_diags, report) = build_semantic_lsp_diagnostics(
                uri,
                source,
                &line_offsets,
                &state.program,
                analysis,
                tco,
                admitted_sources,
                document_file,
            );
            merge_diagnostics(&mut diagnostics_by_uri, &semantic_diags);
            cost_report = report;
        }
    }

    // Apply editor identity after all compiler stages, including their related
    // locations, so source provenance stays intact while publication uses the
    // same URI as the open buffer.
    let editor_uri = |target: &Url| {
        if same_source_file(target, uri) {
            uri.clone()
        } else {
            open_document_uri(target, documents)
        }
    };
    let mut editor_diagnostics = DiagnosticMap::new();
    for (target, mut diagnostics) in diagnostics_by_uri {
        for diagnostic in &mut diagnostics {
            link_error_reference(diagnostic);
            if let Some(notes) = &mut diagnostic.related_information {
                for note in notes {
                    note.location.uri = editor_uri(&note.location.uri);
                }
            }
        }
        editor_diagnostics
            .entry(editor_uri(&target))
            .or_default()
            .extend(diagnostics);
    }

    if let (Some(tco), Some(file)) = (type_output.as_mut(), document_file) {
        hew_analysis::identity::focus_file(tco, file);
    }

    let dependency_uris = dependency_uris(&state.program, type_output.as_ref());
    DocumentState {
        expanded_program: (!state.program.expansions.is_empty()).then(|| Box::new(state.program)),
        source: source.to_string(),
        line_offsets,
        parse_result,
        type_output,
        dependency_uris,
        diagnostics_by_uri: editor_diagnostics,
        cost_report,
    }
}

/// Map each file to the open documents whose resolved module graph reaches it.
fn build_reverse_importer_index(documents: &DashMap<Url, DocumentState>) -> HashMap<Url, Vec<Url>> {
    let mut index: HashMap<Url, Vec<Url>> = HashMap::with_capacity(documents.len());

    for entry in documents {
        let importer_uri = entry.key().clone();
        let Some(dependencies) = entry.value().dependency_uris.as_ref() else {
            continue;
        };
        let importer_key = source_file_key(&importer_uri);
        for dependency_uri in dependencies {
            let dependency_key = source_file_key(dependency_uri);
            if dependency_key == importer_key {
                continue;
            }
            index
                .entry(dependency_key)
                .or_default()
                .push(importer_uri.clone());
        }
    }

    index
}

pub(super) fn refresh_open_importers(
    target_uri: &Url,
    documents: &DashMap<Url, DocumentState>,
    publish_uris: &mut HashSet<Url>,
    extra_pkg_paths: &[std::path::PathBuf],
) {
    // BFS over the open-document importer graph so transitive importers
    // (A -> B -> C when C changes) are re-analyzed; `visited` guards against
    // diamonds and cycles.
    let reverse_importer_index = build_reverse_importer_index(documents);
    // Sources stay fixed throughout this refresh wave: replacing analysis below
    // changes checker facts, never authored text. Reuse only the shared
    // frontend's exact dependency checkpoints; each importer retains its real
    // root and fresh mutable checker state. A later edit gets a new batch.
    let mut sources = hew_compile::SourceSet::new();
    for entry in documents {
        if let Some(path) = entry.key().to_checked_file_path() {
            sources.insert(path.into_owned(), entry.value().source.clone());
        }
    }
    // A dependency already rejected by the checker cannot seed its importers.
    // Keep the ordinary path rather than paying for a doomed bootstrap first.
    let rejected = documents.get(target_uri).is_some_and(|document| {
        document
            .type_output
            .as_ref()
            .is_some_and(|output| !output.errors.is_empty())
    });
    let mut batch = (!rejected).then(|| {
        hew_compile::SourceAnalysisBatch::new(hew_compile::FrontendOptions {
            pkg_path: extra_pkg_paths.first().cloned(),
            documents: sources,
            check_recovered_parse: true,
            ..hew_compile::FrontendOptions::default()
        })
    });
    let mut visited: HashSet<Url> = HashSet::from([target_uri.clone()]);
    let mut queue: VecDeque<Url> = VecDeque::from([target_uri.clone()]);

    // A document whose frontend stopped has no resolved module graph to index,
    // so this edit may be the one that resolves it.
    let mut unresolved: Vec<Url> = documents
        .iter()
        .filter(|entry| entry.value().dependency_uris.is_none())
        .map(|entry| entry.key().clone())
        .collect();

    while let Some(current) = queue.pop_front() {
        let dependents: Vec<_> = reverse_importer_index
            .get(&source_file_key(&current))
            .into_iter()
            .flat_map(|uris| uris.iter())
            .cloned()
            .chain(std::mem::take(&mut unresolved))
            .filter_map(|importer_uri| {
                if visited.contains(&importer_uri) {
                    return None;
                }
                let importer = documents.get(&importer_uri)?;
                Some((
                    importer_uri.clone(),
                    importer.source.clone(),
                    importer
                        .diagnostics_by_uri
                        .keys()
                        .cloned()
                        .collect::<Vec<_>>(),
                ))
            })
            .collect();

        for (importer_uri, importer_source, previous_diagnostic_uris) in dependents {
            visited.insert(importer_uri.clone());
            publish_uris.insert(importer_uri.clone());
            publish_uris.extend(previous_diagnostic_uris);
            let document = analyze_document_with_batch(
                &importer_uri,
                &importer_source,
                documents,
                extra_pkg_paths,
                batch.as_mut(),
            );
            documents.insert(importer_uri.clone(), document);
            queue.push_back(importer_uri);
        }
    }
}

pub(super) fn refresh_document_and_dependents(
    uri: &Url,
    source: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[std::path::PathBuf],
) -> Vec<(Url, Vec<Diagnostic>)> {
    refresh_with_rename(uri, source, documents, extra_pkg_paths, None)
}

pub(super) fn refresh_with_rename(
    uri: &Url,
    source: &str,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[std::path::PathBuf],
    capture: Option<RenameCapture<'_>>,
) -> Vec<(Url, Vec<Diagnostic>)> {
    let mut publish_uris = HashSet::from([uri.clone()]);
    if let Some(previous) = documents.get(uri) {
        publish_uris.extend(previous.diagnostics_by_uri.keys().cloned());
    }

    let document = analyze_buffer(uri, source, documents, extra_pkg_paths, None, capture);
    documents.insert(uri.clone(), document);

    refresh_open_importers(uri, documents, &mut publish_uris, extra_pkg_paths);

    collect_published_diagnostics(documents, publish_uris)
}

pub(super) fn close_document_and_dependents(
    uri: &Url,
    documents: &DashMap<Url, DocumentState>,
    extra_pkg_paths: &[std::path::PathBuf],
) -> Vec<(Url, Vec<Diagnostic>)> {
    let Some((_removed_uri, removed_document)) = documents.remove(uri) else {
        return vec![];
    };

    let mut publish_uris = HashSet::from([uri.clone()]);
    publish_uris.extend(removed_document.diagnostics_by_uri.keys().cloned());

    refresh_open_importers(uri, documents, &mut publish_uris, extra_pkg_paths);

    collect_published_diagnostics(documents, publish_uris)
}

// ── Diagnostics ──────────────────────────────────────────────────────

/// Where the error code reference publishes the page for each `E_` code.
const ERROR_REFERENCE_URL: &str = "https://docs.hew.sh/err/";

/// Link a coded diagnostic to its error code page, so an editor can open the
/// explanation from the code it shows.
fn link_error_reference(diagnostic: &mut Diagnostic) {
    if diagnostic.code_description.is_some() {
        return;
    }
    let Some(NumberOrString::String(code)) = &diagnostic.code else {
        return;
    };
    if !code.starts_with("E_") {
        return;
    }
    if let Ok(href) = format!("{ERROR_REFERENCE_URL}{code}").parse::<Url>() {
        diagnostic.code_description = Some(CodeDescription { href });
    }
}

pub(super) fn insert_diagnostic(
    diagnostics_by_uri: &mut DiagnosticMap,
    uri: Url,
    diagnostic: Diagnostic,
) {
    diagnostics_by_uri.entry(uri).or_default().push(diagnostic);
}

/// Source text, positions and fix identity for one publication snapshot.
struct DiagnosticSnapshot<'a> {
    source: &'a str,
    line_offsets: Cow<'a, [usize]>,
    source_hash: OnceCell<String>,
}

struct DiagnosticTarget<'a> {
    uri: Url,
    snapshot: Rc<DiagnosticSnapshot<'a>>,
}

impl DiagnosticTarget<'_> {
    fn range(&self, span: &hew_parser::ast::Span) -> tower_lsp_server::ls_types::Range {
        super::span_to_range(self.snapshot.source, &self.snapshot.line_offsets, span)
    }
}

/// Reuse source-derived facts within one immutable diagnostic publication.
/// A filename may carry distinct snapshots, so its text also selects the entry.
struct DiagnosticSources<'a> {
    root_uri: &'a Url,
    root: Rc<DiagnosticSnapshot<'a>>,
    files: HashMap<Url, Vec<Rc<DiagnosticSnapshot<'a>>>>,
}

impl<'a> DiagnosticSources<'a> {
    fn new(root_uri: &'a Url, source: &'a str, line_offsets: &'a [usize]) -> Self {
        Self {
            root_uri,
            root: Rc::new(DiagnosticSnapshot {
                source,
                line_offsets: Cow::Borrowed(line_offsets),
                source_hash: OnceCell::new(),
            }),
            files: HashMap::new(),
        }
    }

    fn target(&mut self, filename: Option<&str>, text: Option<&'a str>) -> DiagnosticTarget<'a> {
        let uri = filename
            .map(std::path::Path::new)
            .and_then(Url::from_checked_file_path)
            .unwrap_or_else(|| self.root_uri.clone());
        self.target_at(uri, text)
    }

    fn target_at(&mut self, mut uri: Url, text: Option<&'a str>) -> DiagnosticTarget<'a> {
        if same_source_file(&uri, self.root_uri) {
            uri = self.root_uri.clone();
        }
        let source = text.unwrap_or(self.root.source);
        let snapshot = if std::ptr::eq(source, self.root.source) || source == self.root.source {
            Rc::clone(&self.root)
        } else {
            let snapshots = self.files.entry(uri.clone()).or_default();
            if let Some(snapshot) = snapshots
                .iter()
                .find(|snapshot| std::ptr::eq(snapshot.source, source) || snapshot.source == source)
            {
                Rc::clone(snapshot)
            } else {
                let snapshot = Rc::new(DiagnosticSnapshot {
                    source,
                    line_offsets: Cow::Owned(compute_line_offsets(source)),
                    source_hash: OnceCell::new(),
                });
                snapshots.push(Rc::clone(&snapshot));
                snapshot
            }
        };
        DiagnosticTarget { uri, snapshot }
    }
}

fn type_related_information<'a>(
    diagnostic: &hew_types::TypeError,
    note_sources: &'a [Option<(std::sync::Arc<str>, String)>],
    target: &DiagnosticTarget<'a>,
    sources: &mut DiagnosticSources<'a>,
) -> Option<Vec<DiagnosticRelatedInformation>> {
    (!diagnostic.notes.is_empty()).then(|| {
        diagnostic
            .notes
            .iter()
            .enumerate()
            .map(|(index, (note_span, note_msg, _))| {
                let note_target = note_sources.get(index).and_then(Option::as_ref).and_then(
                    |(text, filename)| {
                        let uri = Url::from_checked_file_path(std::path::Path::new(filename))?;
                        Some(sources.target_at(uri, Some(text)))
                    },
                );
                let note_target = note_target.as_ref().unwrap_or(target);
                DiagnosticRelatedInformation {
                    location: Location {
                        uri: note_target.uri.clone(),
                        range: note_target.range(note_span),
                    },
                    message: note_msg.clone(),
                }
            })
            .collect()
    })
}

/// The code and message an editor shows, as in the compiler's own output; a
/// diagnostic without a stable code shows its kind.
fn reported_code(kind: &str, message: &str) -> (String, String) {
    let (code, message) = hew_types::error::reported_code(kind, message);
    (code.unwrap_or_else(|| kind.to_string()), message)
}

fn parse_lsp_diagnostic(
    error: &hew_parser::ParseError,
    target: &DiagnosticTarget<'_>,
) -> Diagnostic {
    let (code, message) = reported_code(error.kind.as_kind_str(), &error.message);
    Diagnostic {
        range: target.range(&error.span),
        severity: Some(match error.severity {
            hew_parser::Severity::Error => DiagnosticSeverity::ERROR,
            hew_parser::Severity::Warning => DiagnosticSeverity::WARNING,
        }),
        code: Some(NumberOrString::String(code)),
        source: Some("hew-parser".to_string()),
        message: error.hint.as_ref().map_or_else(
            || message.clone(),
            |hint| format!("{message}\n\nhint: {hint}"),
        ),
        data: Some(bind_diagnostic_fixes(
            parse_diagnostic_data(&error.kind),
            target,
            &error.fixes,
        )),
        ..Default::default()
    }
}

fn type_lsp_diagnostic<'a>(
    error: &hew_types::TypeError,
    note_sources: &'a [Option<(std::sync::Arc<str>, String)>],
    target: &DiagnosticTarget<'a>,
    sources: &mut DiagnosticSources<'a>,
) -> Diagnostic {
    let (code, message) = reported_code(error.kind.as_kind_str(), &error.message);
    Diagnostic {
        range: target.range(&error.span),
        severity: Some(severity_to_lsp(error.severity)),
        code: Some(NumberOrString::String(code)),
        tags: unnecessary_diagnostic_tags(&error.kind),
        source: Some("hew-types".to_string()),
        message: if error.suggestions.is_empty() {
            message
        } else {
            format!(
                "{message}\n\n{}",
                hew_types::error::help_lines(&error.suggestions).join("\n")
            )
        },
        related_information: type_related_information(error, note_sources, target, sources),
        data: Some(bind_diagnostic_fixes(
            diagnostic_data(&error.kind, &error.suggestions),
            target,
            &error.fixes,
        )),
        ..Default::default()
    }
}

fn message_lsp_diagnostic<'a>(
    message: &'a hew_compile::FrontendMessageDiagnostic,
    target: &DiagnosticTarget<'a>,
    sources: &mut DiagnosticSources<'a>,
) -> Diagnostic {
    let source_stage = message.stage.as_source_str();
    Diagnostic {
        range: message
            .span
            .as_ref()
            .map_or_else(zero_range, |span| target.range(span)),
        severity: Some(DiagnosticSeverity::ERROR),
        code: Some(NumberOrString::String(message.code.clone())),
        source: Some(source_stage.to_string()),
        message: if message.help.is_empty() {
            message.message.clone()
        } else {
            format!("{}\n\n{}", message.message, message.help.join("\n"))
        },
        related_information: (!message.notes.is_empty()).then(|| {
            message
                .notes
                .iter()
                .map(|note| {
                    let note_target = sources.target(Some(&note.filename), Some(&note.source));
                    DiagnosticRelatedInformation {
                        location: Location {
                            uri: note_target.uri.clone(),
                            range: note_target.range(&note.span),
                        },
                        message: note.message.clone(),
                    }
                })
                .collect()
        }),
        data: Some(serde_json::json!({
            "kind": message.code,
            "channel": message.channel.as_json_str(),
            "source": source_stage,
        })),
        ..Default::default()
    }
}

/// Route the shared frontend's diagnostics to the files they belong to.
///
/// The LSP publishes exactly what `hew check` reports for the same source,
/// including the message-level import and manifest failures that stop the
/// pipeline before the checker runs.
fn build_frontend_diagnostics_by_uri(
    root_uri: &Url,
    root_source: &str,
    root_line_offsets: &[usize],
    diagnostics: &[hew_compile::FrontendDiagnostic],
    stopped: Option<&hew_compile::FrontendFailure>,
) -> DiagnosticMap {
    use hew_compile::FrontendDiagnosticKind;

    let mut diagnostics_by_uri = DiagnosticMap::new();
    let mut sources = DiagnosticSources::new(root_uri, root_source, root_line_offsets);

    for diagnostic in diagnostics {
        let inline_source = match &diagnostic.kind {
            FrontendDiagnosticKind::Message(message) => message.source.as_deref(),
            _ => diagnostic.source.as_deref(),
        };
        let target = sources.target(diagnostic.filename.as_deref(), inline_source);

        let lsp_diagnostic = match &diagnostic.kind {
            FrontendDiagnosticKind::Parse(error) => parse_lsp_diagnostic(error, &target),
            FrontendDiagnosticKind::Type(error) => {
                type_lsp_diagnostic(error, &diagnostic.note_sources, &target, &mut sources)
            }
            FrontendDiagnosticKind::Message(message) => {
                message_lsp_diagnostic(message, &target, &mut sources)
            }
            FrontendDiagnosticKind::Hir(error) => {
                hir_lsp_diagnostic(error, &target, diagnostic.source.is_none())
            }
        };

        insert_diagnostic(&mut diagnostics_by_uri, target.uri, lsp_diagnostic);
    }

    // A stage failure with nothing to point at still has to reach the editor.
    if let Some(failure) = stopped.filter(|failure| failure.diagnostics.is_empty()) {
        insert_diagnostic(
            &mut diagnostics_by_uri,
            root_uri.clone(),
            Diagnostic {
                range: zero_range(),
                severity: Some(DiagnosticSeverity::ERROR),
                code: Some(NumberOrString::String("E_FRONTEND".to_string())),
                source: Some("hew-compile".to_string()),
                message: failure.message.clone(),
                ..Default::default()
            },
        );
    }

    diagnostics_by_uri
}

/// Render shared semantic-boundary errors for an editor document.
/// Target-independent ownership checks use the same resolved roots as native
/// compilation; source-lint presentation remains separate.
#[expect(
    clippy::too_many_arguments,
    reason = "semantic lowering and compact per-document cost caching share one session pass"
)]
fn build_semantic_lsp_diagnostics(
    root_uri: &Url,
    root_source: &str,
    root_line_offsets: &[usize],
    program: &hew_parser::ast::Program,
    analysis: hew_hir::HirAnalysis<'_>,
    tco: &TypeCheckOutput,
    admitted_sources: &hew_compile::SourceSnapshot,
    document_file: Option<u32>,
) -> (DiagnosticMap, Option<hew_compile::CostReport>) {
    // The LSP has no target selector, so it uses the same native target facts
    // as a default `hew build`. The session fixes the check set to Build.
    let session = hew_compile::Session::new(
        hew_compile::SessionTarget::native(),
        hew_compile::DiagnosticPolicy::default(),
    );
    let result = hew_compile::Session::source_roots(program, tco)
        .and_then(|roots| session.lower_analyzed_hir(analysis, tco, &roots));
    match result {
        Ok(output) => {
            let report = match output.cost_report_with_sources(admitted_sources) {
                Ok(report) => Some(report.compact_for_file(document_file.unwrap_or(0))),
                Err(error) => {
                    tracing::warn!(error = %error, "failed to project LSP cost report");
                    None
                }
            };
            (DiagnosticMap::new(), report)
        }
        Err(error) => {
            let findings = hew_compile::session_error_to_frontend(error, admitted_sources);
            (
                build_frontend_diagnostics_by_uri(
                    root_uri,
                    root_source,
                    root_line_offsets,
                    &findings,
                    None,
                ),
                None,
            )
        }
    }
}

fn dedup_hir_diagnostics(
    mut lower_diagnostics: Vec<HirDiagnostic>,
    verifier_diagnostics: Vec<HirDiagnostic>,
) -> Vec<HirDiagnostic> {
    for diagnostic in verifier_diagnostics {
        let already_present = lower_diagnostics
            .iter()
            .any(|existing| existing.kind == diagnostic.kind && existing.span == diagnostic.span);
        if !already_present {
            lower_diagnostics.push(diagnostic);
        }
    }
    lower_diagnostics
}

fn hir_lsp_diagnostic(
    diagnostic: &HirDiagnostic,
    target: &DiagnosticTarget<'_>,
    unavailable: bool,
) -> Diagnostic {
    let unavailable_source = diagnostic.source_module.as_ref().filter(|_| unavailable);
    let base_message = hir_diagnostic_message(&diagnostic.kind, &diagnostic.note);
    let message = unavailable_source.map_or(base_message.clone(), |module| {
        format!("[module '{module}' source unavailable] {base_message}")
    });
    let range = if unavailable_source.is_some() {
        zero_range()
    } else {
        target.range(&diagnostic.span)
    };
    let related_information = (!diagnostic.secondary_spans.is_empty()).then(|| {
        diagnostic
            .secondary_spans
            .iter()
            .map(|(span, label)| DiagnosticRelatedInformation {
                location: Location {
                    uri: target.uri.clone(),
                    range: if unavailable_source.is_some() {
                        zero_range()
                    } else {
                        target.range(span)
                    },
                },
                message: label.clone(),
            })
            .collect()
    });
    Diagnostic {
        range,
        severity: Some(DiagnosticSeverity::ERROR),
        code: Some(NumberOrString::String(diagnostic.kind.code().to_string())),
        source: Some("hew-hir".to_string()),
        message,
        related_information,
        data: Some(hir_diagnostic_data(&diagnostic.kind)),
        ..Default::default()
    }
}

fn hir_diagnostic_message(kind: &HirDiagnosticKind, note: &str) -> String {
    let base = kind.code();

    if note.is_empty() {
        base.to_string()
    } else {
        format!("{base}\n\nnote: {note}")
    }
}

fn hir_diagnostic_data(kind: &HirDiagnosticKind) -> serde_json::Value {
    serde_json::json!({
        "kind": kind.code(),
        "channel": kind.channel().as_json_str(),
        "source": "hir",
    })
}

fn zero_range() -> tower_lsp_server::ls_types::Range {
    tower_lsp_server::ls_types::Range::new(
        tower_lsp_server::ls_types::Position::new(0, 0),
        tower_lsp_server::ls_types::Position::new(0, 0),
    )
}

/// Convert a type-checker `Severity` to an LSP `DiagnosticSeverity`. The
/// severity was decided at emit time, so it is not re-derived from the kind.
pub(super) fn severity_to_lsp(severity: Severity) -> DiagnosticSeverity {
    match severity {
        Severity::Error => DiagnosticSeverity::ERROR,
        Severity::Warning => DiagnosticSeverity::WARNING,
    }
}

fn bind_diagnostic_fixes(
    mut data: serde_json::Value,
    target: &DiagnosticTarget<'_>,
    fixes: &[hew_parser::diagnostic::DiagnosticFix],
) -> serde_json::Value {
    data["sourceUri"] = serde_json::json!(target.uri.as_str());
    data["source_hash"] = serde_json::json!(target
        .snapshot
        .source_hash
        .get_or_init(|| hew_analysis::code_actions::source_hash(target.snapshot.source)));
    data["fixes"] = serde_json::json!(fixes);
    data
}

/// Encode a `TypeErrorKind` discriminant and suggestions as JSON for `Diagnostic.data`.
pub(super) fn diagnostic_data(kind: &TypeErrorKind, suggestions: &[String]) -> serde_json::Value {
    serde_json::json!({
        "kind": kind.as_kind_str(),
        "channel": kind.channel().as_json_str(),
        "suggestions": suggestions,
    })
}

/// Encode a `ParseDiagnosticKind` discriminant as JSON for `Diagnostic.data`.
///
/// The shape mirrors `diagnostic_data` so editor extensions can handle both
/// parse and type errors with the same `data` consumer.
pub(super) fn parse_diagnostic_data(kind: &ParseDiagnosticKind) -> serde_json::Value {
    serde_json::json!({
        "kind": kind.as_kind_str(),
        "channel": hew_types::error::DiagChannel::User.as_json_str(),
    })
}

fn unnecessary_diagnostic_tags(kind: &TypeErrorKind) -> Option<Vec<DiagnosticTag>> {
    match kind {
        TypeErrorKind::UnusedVariable
        | TypeErrorKind::UnusedMut
        | TypeErrorKind::UnusedImport
        | TypeErrorKind::UnreachableCode
        | TypeErrorKind::Lint(LintId::DeadCode) => Some(vec![DiagnosticTag::UNNECESSARY]),
        _ => None,
    }
}

#[cfg(test)]
pub(super) mod tests {
    #[test]
    fn coded_diagnostics_link_to_their_error_page() {
        let mut coded = Diagnostic {
            code: Some(NumberOrString::String("E_OWN_USE_AFTER_MOVE".into())),
            ..Diagnostic::default()
        };
        super::link_error_reference(&mut coded);
        assert_eq!(
            coded.code_description.map(|link| link.href.to_string()),
            Some("https://docs.hew.sh/err/E_OWN_USE_AFTER_MOVE".to_string())
        );
        let mut kind = Diagnostic {
            code: Some(NumberOrString::String("Shadowing".into())),
            ..Diagnostic::default()
        };
        super::link_error_reference(&mut kind);
        assert!(kind.code_description.is_none());
    }

    struct DiagnosticSource {
        uri: Url,
        source: String,
    }

    fn build_hir_lsp_diagnostics(
        root_uri: &Url,
        root_source: &str,
        root_lines: &[usize],
        modules: &HashMap<String, DiagnosticSource>,
        findings: &[HirDiagnostic],
    ) -> DiagnosticMap {
        let findings: Vec<_> = findings
            .iter()
            .map(|finding| {
                let (source, filename) = match finding.source_module.as_ref() {
                    None => (Some(root_source.into()), None),
                    Some(module) => modules.get(module).map_or((None, None), |entry| {
                        (
                            Some(entry.source.as_str().into()),
                            entry
                                .uri
                                .to_checked_file_path()
                                .map(|path| path.display().to_string()),
                        )
                    }),
                };
                hew_compile::FrontendDiagnostic {
                    source,
                    filename,
                    note_sources: Vec::new(),
                    kind: hew_compile::FrontendDiagnosticKind::Hir(finding.clone()),
                }
            })
            .collect();
        build_frontend_diagnostics_by_uri(root_uri, root_source, root_lines, &findings, None)
    }

    use hew_hir::{HirItem, HirModule, HirNodeId};
    use hew_parser::ast::Span;
    use tower_lsp_server::ls_types::{Position, Range};

    use super::*;

    #[test]
    fn refresh_wave_rechecks_generic_bodies_effects_and_cleanup() {
        let root = std::env::temp_dir().join("hew-lsp-refresh-wave");
        let library_uri = Url::from_checked_file_path(root.join("greeting.hew")).unwrap();
        let library = "pub fn identity<T>(value: T) -> T { value }\n";
        let documents = DashMap::new();
        super::refresh_document_and_dependents(&library_uri, library, &documents, &[]);
        let numeric = "import greeting; fn main() { let xs: Vec<i64> = [1, 2]; let ys = xs.iter().map(|x: i64| greeting.identity(x)).collect(); println(f\"{ys[0]}\"); }";
        let strings = "import greeting; fn main() { let xs: Vec<string> = [\"one\"]; let ys = xs.iter().map(|x: string| greeting.identity(x)).collect(); println(ys[0]); }";
        let consumers: Vec<_> = [("numeric", numeric), ("strings", strings)]
            .into_iter()
            .map(|(name, source)| {
                let uri = Url::from_checked_file_path(root.join(format!("{name}.hew"))).unwrap();
                super::refresh_document_and_dependents(&uri, source, &documents, &[]);
                (uri, source)
            })
            .collect();
        let cleanup = "#[resource] type Lease {} impl Lease { fn close(consume self) {} } pub fn identity<T>(value: T) -> T { let lease = Lease {}; value }";
        for (source, expect_error) in [
            (library.to_owned(), false),
            (library.replace("{ value }", "{ value + true }"), true),
            (library.to_owned(), false),
            (library.replace("{ value }", "{ sleep(1ms); value }"), true),
            (library.to_owned(), false),
            (cleanup.to_owned(), false),
            (
                cleanup.replace(
                    "fn close(consume self) {}",
                    "fn close(consume self) { sleep(1ms); }",
                ),
                true,
            ),
            (library.to_owned(), false),
        ] {
            super::refresh_document_and_dependents(&library_uri, &source, &documents, &[]);
            for (uri, consumer) in &consumers {
                let refreshed = documents.get(uri).unwrap();
                let fresh = analyze_document(uri, consumer, &documents, &[]);
                let diagnostics = |document: &DocumentState| {
                    let mut messages: Vec<_> = document
                        .diagnostics_by_uri
                        .iter()
                        .flat_map(|(uri, diagnostics)| {
                            diagnostics.iter().map(move |diagnostic| {
                                format!(
                                    "{uri:?}:{}:{:?}:{:?}",
                                    diagnostic.message, diagnostic.severity, diagnostic.range
                                )
                            })
                        })
                        .collect();
                    messages.sort();
                    messages
                };
                assert_eq!(diagnostics(&refreshed), diagnostics(&fresh));
                assert_eq!(
                    refreshed
                        .diagnostics_by_uri
                        .values()
                        .flatten()
                        .any(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR)),
                    expect_error,
                    "{uri:?}: {source}: {:?}",
                    diagnostics(&refreshed)
                );
            }
        }
    }

    #[test]
    fn hir_error_retains_its_source_note() {
        let message = hir_diagnostic_message(
            &HirDiagnosticKind::UnresolvedSymbol {
                name: "missing".to_string(),
            },
            "undefined symbol `missing`",
        );
        assert_eq!(
            message,
            "UnresolvedSymbol\n\nnote: undefined symbol `missing`"
        );
    }

    #[test]
    fn frontend_diagnostics_keep_distinct_text_snapshots_for_one_uri() {
        let path = std::env::temp_dir().join("hew-lsp-diagnostic-shared.hew");
        let uri = Url::from_checked_file_path(&path).unwrap();
        let filename = path.to_string_lossy().into_owned();
        let root_source = "fn main() {}";
        let first = "😀x\n";
        let second = "line\n😀x\n";
        let diagnostics = vec![
            hew_compile::FrontendDiagnostic {
                source: Some(first.into()),
                filename: Some(filename.clone()),
                note_sources: vec![Some((second.into(), filename.clone()))],
                kind: hew_compile::FrontendDiagnosticKind::Type(
                    hew_types::TypeError::new(TypeErrorKind::ReturnTypeMismatch, 4..5, "first")
                        .with_note(9..10, "other snapshot"),
                ),
            },
            hew_compile::FrontendDiagnostic {
                source: Some(second.into()),
                filename: Some(filename.clone()),
                note_sources: Vec::new(),
                kind: hew_compile::FrontendDiagnosticKind::Type(hew_types::TypeError::new(
                    TypeErrorKind::ReturnTypeMismatch,
                    9..10,
                    "second",
                )),
            },
        ];
        let published = build_frontend_diagnostics_by_uri(
            &uri,
            root_source,
            &compute_line_offsets(root_source),
            &diagnostics,
            None,
        );
        let rows = &published[&uri];
        assert_eq!(
            rows[0].range,
            Range::new(Position::new(0, 2), Position::new(0, 3))
        );
        assert_eq!(
            rows[1].range,
            Range::new(Position::new(1, 2), Position::new(1, 3))
        );
        let related = &rows[0].related_information.as_ref().unwrap()[0].location;
        assert_eq!(related.uri, uri);
        assert_eq!(related.range, rows[1].range);
        for (row, source) in rows.iter().zip([first, second]) {
            let data = row.data.as_ref().unwrap();
            assert_eq!(data["sourceUri"], uri.as_str());
            assert_eq!(
                data["source_hash"],
                hew_analysis::code_actions::source_hash(source)
            );
        }
    }

    #[test]
    fn hir_root_diagnostics_render_to_root_uri() {
        let source = "fn main() {}\n";
        let line_offsets = compute_line_offsets(source);
        let uri = Url::parse("file:///test.hew").unwrap();
        let diagnostics = vec![HirDiagnostic::new(
            HirDiagnosticKind::TaskCannotEscape,
            3..7,
            "task handles must stay inside fork bodies",
        )];

        let by_uri =
            build_hir_lsp_diagnostics(&uri, source, &line_offsets, &HashMap::new(), &diagnostics);
        let rendered = by_uri
            .get(&uri)
            .expect("root diagnostics must stay on the root URI");
        let diagnostic = rendered.first().expect("expected one HIR diagnostic");

        assert_eq!(diagnostic.source.as_deref(), Some("hew-hir"));
        assert_eq!(diagnostic.severity, Some(DiagnosticSeverity::ERROR));
        assert_eq!(diagnostic.range.start, Position::new(0, 3));
        assert_eq!(diagnostic.range.end, Position::new(0, 7));
        assert_eq!(
            diagnostic
                .data
                .as_ref()
                .and_then(|data| data.get("kind"))
                .and_then(serde_json::Value::as_str),
            Some("TaskCannotEscape")
        );
    }

    #[test]
    fn hir_non_root_diagnostics_route_to_imported_uri() {
        let root_uri = test_document_uri();
        let helper_path = root_uri
            .to_checked_file_path()
            .unwrap()
            .with_file_name("helper.hew");
        let helper_uri = Url::from_checked_file_path(helper_path).unwrap();
        let root_source = "fn main() {}\n";
        let helper_source = "fn helper() { bogus }\n";
        let diagnostics = vec![HirDiagnostic::new(
            HirDiagnosticKind::UnresolvedSymbol {
                name: "bogus".to_string(),
            },
            14..19,
            "imported helper body references an unresolved name",
        )
        .with_source_module(Some("helper".to_string()))];
        let module_sources = HashMap::from([(
            "helper".to_string(),
            DiagnosticSource {
                uri: helper_uri.clone(),
                source: helper_source.to_string(),
            },
        )]);

        let by_uri = build_hir_lsp_diagnostics(
            &root_uri,
            root_source,
            &compute_line_offsets(root_source),
            &module_sources,
            &diagnostics,
        );
        let helper_diags = by_uri
            .get(&helper_uri)
            .expect("imported-module HIR diagnostics must route to the imported URI");
        let diagnostic = helper_diags
            .first()
            .expect("expected one imported-module diagnostic");

        assert_eq!(diagnostic.range.start, Position::new(0, 14));
        assert_eq!(diagnostic.range.end, Position::new(0, 19));
    }

    #[test]
    fn hir_source_map_miss_fails_closed_to_root_zero_range() {
        let root_uri = Url::parse("file:///project/main.hew").unwrap();
        let root_source = "fn main() {}\n";
        let diagnostics = vec![HirDiagnostic::new(
            HirDiagnosticKind::UnresolvedSymbol {
                name: "phantom".to_string(),
            },
            99..120,
            "phantom import body references an unresolved name",
        )
        .with_source_module(Some("phantom".to_string()))];

        let by_uri = build_hir_lsp_diagnostics(
            &root_uri,
            root_source,
            &compute_line_offsets(root_source),
            &HashMap::new(),
            &diagnostics,
        );
        let root_diags = by_uri
            .get(&root_uri)
            .expect("source-map miss must still publish a diagnostic on the root URI");
        let diagnostic = root_diags
            .first()
            .expect("expected one fail-closed diagnostic");

        assert_eq!(diagnostic.range, zero_range());
        assert!(diagnostic
            .message
            .starts_with("[module 'phantom' source unavailable]"));
    }

    #[test]
    fn hir_secondary_spans_render_as_related_information() {
        let root_uri = Url::parse("file:///project/main.hew").unwrap();
        let root_source = "fn main() { abc }\nfn helper() {}\n";
        let diagnostic = HirDiagnostic::new(
            HirDiagnosticKind::UnresolvedSymbol {
                name: "abc".to_string(),
            },
            12..15,
            "identifier has no binding in resolved HIR",
        )
        .with_secondary_spans(vec![(21..27, "declared here".to_string())]);

        let by_uri = build_hir_lsp_diagnostics(
            &root_uri,
            root_source,
            &compute_line_offsets(root_source),
            &HashMap::new(),
            &[diagnostic],
        );
        let rendered = by_uri
            .get(&root_uri)
            .and_then(|diagnostics| diagnostics.first())
            .expect("expected one root diagnostic");
        let related = rendered
            .related_information
            .as_ref()
            .expect("secondary spans should render as related information");

        assert_eq!(related.len(), 1);
        assert_eq!(related[0].location.uri, root_uri);
        assert_eq!(related[0].location.range.start, Position::new(1, 3));
    }

    #[test]
    fn verifier_only_hir_diagnostics_are_rendered() {
        let source = "fn main() -> i64 { 1 }\n";
        let line_offsets = compute_line_offsets(source);
        let uri = Url::parse("file:///test.hew").unwrap();
        let span = 19..20;

        let combined = dedup_hir_diagnostics(
            Vec::new(),
            verify_hir(&duplicate_node_module(span.clone()).0),
        );
        assert_eq!(combined.len(), 1, "expected one verifier-only diagnostic");

        let by_uri =
            build_hir_lsp_diagnostics(&uri, source, &line_offsets, &HashMap::new(), &combined);
        let rendered = by_uri
            .get(&uri)
            .and_then(|diagnostics| diagnostics.first())
            .expect("verifier-only HIR diagnostic should render to LSP");

        assert_eq!(rendered.source.as_deref(), Some("hew-hir"));
        assert_eq!(
            rendered
                .data
                .as_ref()
                .and_then(|data| data.get("kind"))
                .and_then(serde_json::Value::as_str),
            Some("DuplicateNodeId")
        );
    }

    #[test]
    fn duplicate_verifier_hir_diagnostics_are_suppressed_by_kind_and_span() {
        let span = 19..20;
        // `DuplicateNodeId` carries the id inside the kind, so the id
        // participates in the suppression key. Take it from the module that
        // duplicated it rather than pinning a lowering-internal counter value.
        let (module, duplicated) = duplicate_node_module(span.clone());
        let lower_diagnostic = HirDiagnostic::new(
            HirDiagnosticKind::DuplicateNodeId { id: duplicated },
            span.clone(),
            "lowering already reported duplicate HIR node id",
        );

        let combined = dedup_hir_diagnostics(vec![lower_diagnostic.clone()], verify_hir(&module));

        assert_eq!(
            combined.len(),
            1,
            "duplicate verifier diagnostic should be suppressed"
        );
        assert_eq!(combined[0], lower_diagnostic);
    }

    /// The manifest that makes a fixture a package, which directory modules
    /// belong to (HEW-SPEC-2026 §3.5.1).
    const PACKAGE: &str = "[package]\nname = \"app\"\n";

    /// An open peer of a directory module is analyzed with its entry and
    /// siblings, so names they declare resolve, and an error in the open
    /// buffer still reaches that buffer. Outside a package the same file is a
    /// module of its own, exactly as `hew check` sees it.
    #[test]
    fn analyze_document_checks_a_directory_module_peer_with_its_module() {
        const ENTRY: &str = "pub type Config {\n    timeout: i64;\n}\n\npub fn describe(config: Config) -> i64 {\n    doubled(config)\n}\n";
        const PEER: &str = "pub fn doubled(config: Config) -> i64 {\n    config.timeout * 2\n}\n";
        let root = make_temp_workspace_dir(&[
            ("hew.toml", PACKAGE),
            ("forge/forge.hew", ENTRY),
            ("forge/ado.hew", PEER),
        ]);
        let peer_uri = Url::from_file_path(root.join("forge/ado.hew")).expect("absolute path");

        let document = analyze_document(&peer_uri, PEER, &DashMap::new(), &[]);
        let errors = document
            .diagnostics_by_uri
            .values()
            .flatten()
            .filter(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR))
            .collect::<Vec<_>>();
        assert!(errors.is_empty(), "the peer sees its module: {errors:?}");

        let broken = format!("{PEER}\nfn wrong() -> i64 {{\n    \"text\"\n}}\n");
        let document = analyze_document(&peer_uri, &broken, &DashMap::new(), &[]);
        let peer_errors = document
            .diagnostics_by_uri
            .get(&peer_uri)
            .map_or(0, |diagnostics| {
                diagnostics
                    .iter()
                    .filter(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR))
                    .count()
            });
        assert_eq!(peer_errors, 1, "{:?}", document.diagnostics_by_uri);

        let loose = make_temp_workspace_dir(&[("forge/forge.hew", ENTRY), ("forge/ado.hew", PEER)]);
        let loose_uri = Url::from_file_path(loose.join("forge/ado.hew")).expect("absolute path");
        let document = analyze_document(&loose_uri, PEER, &DashMap::new(), &[]);
        assert!(
            document
                .diagnostics_by_uri
                .values()
                .flatten()
                .any(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR)),
            "a loose peer does not see the entry's `Config`: {:?}",
            document.diagnostics_by_uri
        );
    }

    /// Position queries on an open module entry still read that file's own
    /// checker facts once the module is analyzed as a whole.
    #[test]
    fn hover_on_a_directory_module_entry_reads_its_own_facts() {
        const ENTRY: &str = "pub type Config {\n    timeout: i64;\n}\n\npub fn describe(config: Config) -> i64 {\n    let limit = config.timeout;\n    limit + doubled(config)\n}\n";
        const PEER: &str = "pub fn doubled(config: Config) -> i64 {\n    config.timeout * 2\n}\n";
        let root = make_temp_workspace_dir(&[
            ("hew.toml", PACKAGE),
            ("forge/forge.hew", ENTRY),
            ("forge/ado.hew", PEER),
        ]);
        let entry_uri = Url::from_file_path(root.join("forge/forge.hew")).expect("absolute path");

        let document = analyze_document(&entry_uri, ENTRY, &DashMap::new(), &[]);
        let hover = surface_hover(&document, ENTRY, "\n    limit");
        assert!(hover.contains("i64"), "hover on `limit`: {hover:?}");
    }

    #[test]
    fn hover_on_a_directory_module_peer_reads_its_own_facts() {
        const ENTRY: &str = "pub type Config {\n    timeout: i64;\n}\n\npub fn describe(config: Config) -> i64 {\n    doubled(config)\n}\n";
        const PEER: &str = "pub fn doubled(config: Config) -> i64 {\n    let twice = config.timeout * 2;\n    twice\n}\n";
        let root = make_temp_workspace_dir(&[
            ("hew.toml", PACKAGE),
            ("forge/forge.hew", ENTRY),
            ("forge/ado.hew", PEER),
        ]);
        let peer_uri = Url::from_file_path(root.join("forge/ado.hew")).expect("absolute path");

        let document = analyze_document(&peer_uri, PEER, &DashMap::new(), &[]);
        let hover = surface_hover(&document, PEER, "\n    twice");
        assert!(hover.contains("i64"), "hover on `twice`: {hover:?}");
    }

    /// A machine in an imported module shares its name, states and event
    /// with the root's. Each file's transition heads lead to that file's own
    /// declarations, colour as their declarations, and rename within it.
    #[test]
    fn machine_heads_in_same_leaf_modules_keep_their_own_identities() {
        use crate::server::offset_range_to_lsp;
        const MAIN: &str = "import gates.door;\n\nmachine Gate {\n    events {\n        Open;\n    }\n    state Closed;\n    state Opened;\n    on Open: Closed => Opened;\n    default { state }\n}\n\nfn main() {\n    var g: Gate = .Closed;\n    let _ = g.step(.Open);\n    var other = door.start();\n    let _ = other.step(.Open);\n}\n";
        const DOOR: &str = "pub machine Gate {\n    events {\n        Open;\n    }\n    state Closed;\n    state Opened;\n    on Open: Closed => Opened;\n    default { state }\n}\n\npub fn start() -> Gate {\n    .Closed\n}\n";
        let root = make_temp_workspace_dir(&[("main.hew", MAIN), ("gates/door.hew", DOOR)]);
        let main_uri = Url::from_file_path(root.join("main.hew")).expect("absolute path");
        let door_uri = Url::from_file_path(root.join("gates/door.hew")).expect("absolute path");
        let documents: DashMap<Url, DocumentState> = DashMap::new();
        documents.insert(
            main_uri.clone(),
            analyze_document(&main_uri, MAIN, &DashMap::new(), &[]),
        );
        documents.insert(
            door_uri.clone(),
            analyze_document(&door_uri, DOOR, &DashMap::new(), &[]),
        );
        for (uri, source) in [(&main_uri, MAIN), (&door_uri, DOOR)] {
            let doc = documents.get(uri).unwrap();
            let output = doc.type_output.as_ref().expect("checked");
            let tokens = hew_analysis::semantic_tokens::build_semantic_tokens_with_analysis(
                source,
                &doc.parse_result,
                Some(output),
            );
            for (head, name, declaration) in [
                ("Open: Closed", "Open", "        Open;"),
                ("Closed => Opened", "Closed", "state Closed"),
                ("=> Opened", "Opened", "state Opened"),
            ] {
                let at = source.find(head).unwrap() + head.find(name).unwrap();
                let (span, _) = hew_analysis::identity::resolution_at(output, 0, at)
                    .unwrap_or_else(|| panic!("{uri:?}: no identity for {head}"));
                assert_eq!(span.start..span.end, at..at + name.len());
                let token = tokens.iter().find(|token| token.start == at).unwrap();
                assert_eq!(token.token_type, hew_analysis::token_types::VARIABLE);
                let location = super::super::navigation::identity_definition_location(
                    uri, &doc, at, &documents,
                )
                .unwrap_or_else(|| panic!("{uri:?}: no definition for {head}"));
                let expected = source.find(declaration).unwrap() + declaration.find(name).unwrap();
                assert_eq!(&location.uri, uri, "{head}");
                assert_eq!(
                    location.range,
                    offset_range_to_lsp(source, &doc.line_offsets, expected, expected + name.len()),
                    "{head}"
                );
            }
            let at = source.find("Closed =>").unwrap();
            let edit = super::super::navigation::plan_workspace_rename(
                uri,
                &doc,
                at,
                "Shut",
                &documents,
                &super::super::workspace_index::WorkspaceIndex::new(),
            )
            .expect("a free name")
            .expect("edits");
            let changes = edit.changes.expect("text edits");
            let other = if uri == &main_uri {
                &door_uri
            } else {
                &main_uri
            };
            assert!(!changes.contains_key(other), "{uri:?}: {changes:?}");
            let mut edits = changes[uri].clone();
            edits.sort_by_key(|edit| edit.range.start);
            let expected: Vec<_> = source
                .match_indices("Closed")
                .map(|(start, _)| {
                    offset_range_to_lsp(source, &doc.line_offsets, start, start + "Closed".len())
                })
                .collect();
            assert_eq!(
                edits.iter().map(|edit| edit.range).collect::<Vec<_>>(),
                expected,
                "{uri:?}"
            );
        }
    }

    #[test]
    fn analyze_document_checks_an_uninstantiated_confined_library() {
        const WORKER: &str = include_str!(
            "../../../tests/core-acceptance/fixtures/construction-capabilities/worker.hew"
        );
        let uri = Url::parse("file:///confined-worker.hew").unwrap();
        let document = analyze_document(&uri, WORKER, &DashMap::new(), &[]);
        let errors: Vec<_> = document
            .diagnostics_by_uri
            .values()
            .flatten()
            .filter(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR))
            .collect();
        assert!(errors.is_empty(), "confined library: {errors:?}");

        let source = format!("{WORKER}\nimport std.fs;\n#[confined]\npub fn unused<I: OrderInput>(input: I) {{ let _ = fs.open_read(\"ungranted\"); }}\n");
        let document = analyze_document(&uri, &source, &DashMap::new(), &[]);
        assert!(
            document
                .diagnostics_by_uri
                .values()
                .flatten()
                .any(|diagnostic| { diagnostic.message.contains("ambient authority acquisition") }),
            "unused generic acquisition: {:?}",
            document.diagnostics_by_uri
        );
    }

    #[test]
    fn analyze_document_skips_hir_when_typecheck_fails() {
        let uri = Url::parse("file:///test.hew").unwrap();
        let document = analyze_document(&uri, "fn main() -> i32 { missing }", &DashMap::new(), &[]);

        let root_diags = document
            .diagnostics_by_uri
            .get(&uri)
            .expect("root document should always have a diagnostics entry");

        assert!(
            root_diags
                .iter()
                .all(|diagnostic| diagnostic.source.as_deref() != Some("hew-hir")),
            "HIR diagnostics must not run when type checking reports errors: {root_diags:?}"
        );
    }

    #[test]
    fn analyze_document_publishes_hir_diagnostics_after_successful_typecheck() {
        let main_uri = Url::parse("file:///project/main.hew").unwrap();
        let document = analyze_document(
            &main_uri,
            "fn main() { let xs: Vec<()> = []; let _: () = xs[0]; }\n",
            &DashMap::new(),
            &[],
        );
        let root_diags = document
            .diagnostics_by_uri
            .get(&main_uri)
            .expect("root document should always have a diagnostics entry");

        assert!(
            root_diags
                .iter()
                .any(|diagnostic| diagnostic.source.as_deref() == Some("hew-hir")),
            "expected HIR diagnostics after successful typecheck: {root_diags:?}"
        );
    }

    #[test]
    fn analyze_document_reports_comment_text_direction_lint() {
        let uri = Url::parse("file:///project/main.hew").unwrap();
        let document = analyze_document(&uri, "// \u{202E}\nfn main() {}\n", &DashMap::new(), &[]);
        let root_diags = document
            .diagnostics_by_uri
            .get(&uri)
            .expect("root document should always have diagnostics");

        assert!(
            root_diags.iter().any(|diagnostic| {
                diagnostic.source.as_deref() == Some("hew-types")
                    && diagnostic.severity == Some(DiagnosticSeverity::ERROR)
                    && diagnostic.code
                        == Some(NumberOrString::String(
                            "text_direction_codepoint_in_comment".to_string(),
                        ))
            }),
            "expected text_direction_codepoint_in_comment diagnostic: {root_diags:?}"
        );
    }

    #[test]
    fn analyze_document_honours_comment_lint_allow_directive() {
        let uri = Url::parse("file:///project/main.hew").unwrap();
        let source =
            "// hew:allow(text_direction_codepoint_in_comment)\n// \u{202E}\nfn main() {}\n";
        let document = analyze_document(&uri, source, &DashMap::new(), &[]);
        let root_diags: &[Diagnostic] = document
            .diagnostics_by_uri
            .get(&uri)
            .map_or(&[], Vec::as_slice);

        assert!(
            !root_diags.iter().any(|diagnostic| {
                diagnostic.code
                    == Some(NumberOrString::String(
                        "text_direction_codepoint_in_comment".to_string(),
                    ))
            }),
            "allow directive must suppress the source lint: {root_diags:?}"
        );
    }

    fn duplicate_node_module(span: Span) -> (HirModule, HirNodeId) {
        let source = "fn main() -> i64 { 1 }\n";
        let parse_result = hew_parser::parse(source);
        let mut checker =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]));
        let type_output = checker.check_program(&parse_result.program);
        let mut module =
            lower_program_host_target(&parse_result.program, &type_output, &ResolutionCtx).module;
        let HirItem::Function(function) = module.items.first_mut().expect("expected one function")
        else {
            panic!("expected a function item")
        };
        function.body.span = span.clone();
        if let Some(tail) = function.body.tail.as_mut() {
            tail.node = function.body.node;
            tail.span = span;
        }
        let duplicated = function.body.node;
        (module, duplicated)
    }

    // ── Diagnostic.code tests ────────────────────────────────────────────

    /// Analyze an in-memory buffer through the shared frontend and return the
    /// diagnostics published for the document itself.
    fn analyzed_diagnostics(source: &str) -> Vec<Diagnostic> {
        let uri = test_document_uri();
        let mut document = analyze_document(&uri, source, &DashMap::new(), &[]);
        document.diagnostics_by_uri.remove(&uri).unwrap_or_default()
    }

    fn test_document_uri() -> Url {
        #[cfg(windows)]
        let path = std::path::PathBuf::from("C:/hew-lsp-test/main.hew");
        #[cfg(not(windows))]
        let path = std::path::PathBuf::from("/hew-lsp-test/main.hew");
        Url::from_checked_file_path(path).expect("test path is absolute")
    }

    #[test]
    fn type_diagnostic_code_is_set_to_kind_string() {
        let diagnostics = analyzed_diagnostics("fn main() { missing_name }\n");
        let type_diag = diagnostics
            .iter()
            .find(|d| d.source.as_deref() == Some("hew-types"))
            .expect("expected at least one hew-types diagnostic");

        assert!(
            type_diag.code.is_some(),
            "type diagnostic must carry a code; got None"
        );
        let code_str = match &type_diag.code {
            Some(NumberOrString::String(s)) => s.as_str(),
            other => panic!("expected NumberOrString::String, got {other:?}"),
        };
        assert_eq!(code_str, "E_UNDEFINED_VARIABLE");
    }

    #[test]
    fn parse_diagnostic_code_is_set_to_kind_string() {
        // Missing expression after `=`.
        let diagnostics = analyzed_diagnostics("fn main() { let x = ; }\n");
        let parse_diag = diagnostics
            .iter()
            .find(|d| d.source.as_deref() == Some("hew-parser"))
            .expect("expected at least one hew-parser diagnostic");

        assert!(
            parse_diag.code.is_some(),
            "parse diagnostic must carry a code; got None"
        );
        assert!(
            matches!(&parse_diag.code, Some(NumberOrString::String(_))),
            "parse diagnostic code must be a string variant"
        );
    }

    #[test]
    fn hir_diagnostic_code_is_set_to_kind_string() {
        let source = "fn main() {}\n";
        let lo = compute_line_offsets(source);
        let uri = Url::parse("file:///test.hew").unwrap();
        let diagnostics = vec![HirDiagnostic::new(
            HirDiagnosticKind::TaskCannotEscape,
            3..7,
            "",
        )];

        let by_uri = build_hir_lsp_diagnostics(&uri, source, &lo, &HashMap::new(), &diagnostics);
        let rendered = by_uri.get(&uri).expect("root diagnostic expected");
        let diag = rendered.first().expect("expected one HIR diagnostic");

        assert!(
            diag.code.is_some(),
            "HIR diagnostic must carry a code; got None"
        );
        match &diag.code {
            Some(NumberOrString::String(s)) => {
                assert_eq!(s, "TaskCannotEscape");
            }
            other => panic!("expected NumberOrString::String, got {other:?}"),
        }
    }

    // ── Imported-stdlib method tooling ──────────────────────────────────
    //
    // Hover, inlay hints, signature help, completion and the absence of false
    // "no method" diagnostics for methods on imported stdlib types, which
    // depend on std-module inlining in `populate_user_module_imports`.

    /// Anchor a synthetic document at the repository root so tier-2 module
    /// search resolves the in-worktree `std/` tree (no env mutation, so the
    /// test is parallel-safe).
    fn analyze_repo_rooted(file_stem: &str, source: &str) -> DocumentState {
        let repo_root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("hew-lsp has a parent (repo root)")
            .to_path_buf();
        let path = repo_root.join(format!("{file_stem}.hew"));
        let uri = Url::from_checked_file_path(&path).expect("repo-rooted path is absolute");
        let docs: DashMap<Url, DocumentState> = DashMap::new();
        analyze_document(&uri, source, &docs, &[])
    }

    fn surface_hover(doc: &DocumentState, source: &str, needle: &str) -> String {
        let off = source.find(needle).expect("needle present") + needle.len() - 1;
        hew_analysis::hover::hover(
            &doc.source,
            &doc.parse_result,
            doc.type_output.as_ref(),
            off,
        )
        .map(|h| h.contents)
        .unwrap_or_default()
    }

    fn surface_sighelp(doc: &DocumentState, source: &str, call: &str) -> Vec<String> {
        let cp = source.find(call).expect("call present");
        let paren = cp + source[cp..].find('(').expect("call has open paren") + 1;
        hew_analysis::signature_help::build_signature_help(
            &doc.source,
            doc.type_output.as_ref().expect("type output present"),
            paren,
        )
        .map(|s| s.signatures.into_iter().map(|x| x.label).collect())
        .unwrap_or_default()
    }

    fn surface_completions(doc: &DocumentState, source: &str, receiver_dot: &str) -> Vec<String> {
        let cp = source.find(receiver_dot).expect("receiver present");
        let dot = cp + source[cp..].find('.').expect("receiver has dot") + 1;
        hew_analysis::completions::complete(
            &doc.source,
            &doc.parse_result,
            doc.type_output.as_ref(),
            dot,
        )
        .into_iter()
        .map(|i| i.label)
        .collect()
    }

    fn surface_inlays(doc: &DocumentState) -> Vec<String> {
        hew_analysis::inlay_hints::build_inlay_hints(
            &doc.source,
            &doc.parse_result,
            doc.type_output.as_ref().expect("type output present"),
        )
        .into_iter()
        .map(|h| h.label)
        .collect()
    }

    fn hard_type_diagnostic(doc: &DocumentState) -> Option<String> {
        doc.type_output.as_ref().and_then(|tc| {
            tc.errors
                .iter()
                .find(|e| e.severity == Severity::Error)
                .map(|e| e.message.clone())
        })
    }

    #[test]
    fn coverage_regex_captures_surface() {
        // `captures` returns the stdlib `CaptureMatches` type and lives only in
        // the impl block, not the ModuleRegistry handle table.
        let source = "import std.text.regex;\n\
                      fn probe(s: string) {\n\
                      \x20   let one = regex.new(\"a\").expect(\"valid pattern\");\n\
                      \x20   let caps = one.captures(s);\n\
                      \x20   one.close();\n\
                      }\n";
        let doc = analyze_repo_rooted("lsp_cov_regex", source);

        assert_eq!(
            hard_type_diagnostic(&doc),
            None,
            "regex.Pattern.captures must not raise a hard type diagnostic",
        );
        assert!(
            surface_hover(&doc, source, "one.captures").contains("CaptureMatches"),
            "hover over captures() should report the CaptureMatches return type",
        );
        let sig = surface_sighelp(&doc, source, "one.captures");
        assert!(
            sig.iter()
                .any(|s| s.contains("captures(input: string)") && s.contains("CaptureMatches")),
            "signature help should label captures(input: string) -> CaptureMatches, got: {sig:?}",
        );
        let completions = surface_completions(&doc, source, "one.captures");
        for expected in [
            "captures",
            "capture",
            "find_all",
            "find_all_submatch",
            "find",
        ] {
            assert!(
                completions.contains(&expected.to_string()),
                "completion on regex.Pattern should include `{expected}`, got: {completions:?}",
            );
        }
        assert!(
            surface_inlays(&doc)
                .iter()
                .any(|l| l.contains("CaptureMatches")),
            "inlay hint for `caps` should show CaptureMatches",
        );
    }

    #[test]
    fn coverage_http_accept_surface() {
        // `listener.accept()` on the imported `net.Listener`.
        let source = "import std.net;\n\
                      fn probe(addr: string) {\n\
                      \x20   let ln = match net.listen(addr) { .Ok(value) => value, .Err(_) => panic(\"network setup failed\"), };\n\
                      \x20   let conn = ln.accept();\n\
                      }\n";
        let doc = analyze_repo_rooted("lsp_cov_net", source);

        assert_eq!(hard_type_diagnostic(&doc), None);
        assert!(
            surface_hover(&doc, source, "ln.accept").contains("Connection"),
            "hover over accept() should report the Connection return type",
        );
        let sig = surface_sighelp(&doc, source, "ln.accept");
        assert!(
            sig.iter()
                .any(|s| s.contains("accept(timeout: duration)") && s.contains("Connection")),
            "signature help should include the accept deadline and connection type, got: {sig:?}",
        );
        let completions = surface_completions(&doc, source, "ln.accept");
        for expected in ["accept", "close"] {
            assert!(
                completions.contains(&expected.to_string()),
                "completion on net.Listener should include `{expected}`, got: {completions:?}",
            );
        }
        assert!(
            surface_inlays(&doc)
                .iter()
                .any(|l| l.contains("Connection")),
            "inlay hint for `conn` should show the Connection type",
        );
    }

    #[test]
    fn coverage_tls_ffi_result_surface() {
        // The checked stream method retains its result in editor surfaces.
        let source = "import std.net.tls;\n\
                      fn probe() {\n\
                      \x20   let stream = tls.connect(\"h\", 443, tls.options()).expect(\"c\");\n\
                      \x20   let chunk = stream.read(16);\n\
                      }\n";
        let doc = analyze_repo_rooted("lsp_cov_tls", source);

        assert_eq!(hard_type_diagnostic(&doc), None);
        let hover = surface_hover(&doc, source, "stream.read");
        assert!(
            hover.contains("Result<bytes,") && hover.contains("NetError"),
            "hover over stream.read should report Result<bytes, net.NetError>, got: {hover}",
        );
        let sig = surface_sighelp(&doc, source, "stream.read");
        assert!(
            sig.iter()
                .any(|s| s.contains("read(") && s.contains("Result<bytes,")),
            "signature help should label stream.read -> Result<bytes, net.NetError>, got: {sig:?}",
        );
        assert!(
            surface_inlays(&doc)
                .iter()
                .any(|l| l.contains("Result<bytes,") && l.contains("NetError")),
            "inlay hint for `chunk` should show the Result<bytes, net.NetError> type",
        );
    }

    #[test]
    fn coverage_text_template_surface() {
        let source = "import std.text.template;\n\
                      fn probe(ctx: template.Ctx) {\n\
                      \x20   let out = template.render(\"hi\", ctx);\n\
                      }\n";
        let doc = analyze_repo_rooted("lsp_cov_template", source);

        assert_eq!(hard_type_diagnostic(&doc), None);
        let sig = surface_sighelp(&doc, source, "template.render");
        assert!(
            sig.iter()
                .any(|s| s.contains("render(") && s.contains("TemplateError")),
            "signature help should label template.render's TemplateError failure, got: {sig:?}",
        );
        assert!(
            surface_inlays(&doc)
                .iter()
                .any(|l| l.contains("Result<string,")),
            "inlay hint for `out` should show the Result<string, template.TemplateError> type",
        );
    }

    #[test]
    fn coverage_char_unicode_surface() {
        let source = "fn probe(cp: char) { let up = cp.is_upper(); }";
        let doc = analyze_repo_rooted("lsp_cov_unicode", source);

        assert_eq!(hard_type_diagnostic(&doc), None);
        let sig = surface_sighelp(&doc, source, "cp.is_upper");
        assert!(
            sig.iter()
                .any(|s| s.contains("is_upper(") && s.contains("bool")),
            "signature help should label cp.is_upper -> bool, got: {sig:?}",
        );
        assert!(
            surface_inlays(&doc).iter().any(|l| l.contains("bool")),
            "inlay hint for `up` should show the bool type",
        );
    }

    #[test]
    fn coverage_typed_stream_recv_surface() {
        // `stream.recv()` over Stream<bytes>: the Stream/Sink surface is
        // builtin and needs no std inlining.
        let source = "fn probe(s: Stream<bytes>) {\n\
                      \x20   let item = s.recv();\n\
                      }\n";
        let doc = analyze_repo_rooted("lsp_cov_stream", source);

        assert_eq!(hard_type_diagnostic(&doc), None);
        assert!(
            surface_hover(&doc, source, "s.recv").contains("Option<bytes>"),
            "hover over s.recv() should report Option<bytes>",
        );
        let sig = surface_sighelp(&doc, source, "s.recv");
        assert!(
            sig.iter()
                .any(|s| s.contains("recv()") && s.contains("Option<bytes>")),
            "signature help should label recv() -> Option<bytes>, got: {sig:?}",
        );
        let completions = surface_completions(&doc, source, "s.recv");
        for expected in ["recv", "try_recv"] {
            assert!(
                completions.contains(&expected.to_string()),
                "completion on Stream<bytes> should include `{expected}`, got: {completions:?}",
            );
        }
        assert!(
            surface_inlays(&doc)
                .iter()
                .any(|l| l.contains("Option<bytes>")),
            "inlay hint for `item` should show Option<bytes>",
        );
    }

    #[test]
    fn coverage_pipe_recv_surface() {
        let source = "import std.stream;\n\
                      actor Worker {\n\
                      \x20   receive fn run(unused: i64) {\n\
                      \x20       let (tx, rx): (stream.Sink<string>, stream.Stream<string>) = match stream.pipe(4) { .Ok(pair) => pair, .Err(error) => panic(to_string(error)), };\n\
                      \x20       tx.send(\"ping\").expect(\"send\");\n\
                      \x20       tx.close();\n\
                      \x20       let item = rx.recv();\n\
                      \x20   }\n\
                      }\n";
        let doc = analyze_repo_rooted("lsp_cov_pipe_recv", source);

        assert_eq!(hard_type_diagnostic(&doc), None);
        assert!(
            surface_hover(&doc, source, "rx.recv").contains("Option<string>"),
            "hover over rx.recv() should report Option<string>",
        );
        let sig = surface_sighelp(&doc, source, "rx.recv");
        assert!(
            sig.iter()
                .any(|s| s.contains("recv()") && s.contains("Option<string>")),
            "signature help should label recv() -> Option<string>, got: {sig:?}",
        );
        let completions = surface_completions(&doc, source, "rx.recv");
        for expected in ["recv", "try_recv", "close"] {
            assert!(
                completions.contains(&expected.to_string()),
                "completion on stream.Stream<string> should include `{expected}`, got: {completions:?}",
            );
        }
        assert!(
            surface_inlays(&doc)
                .iter()
                .any(|l| l.contains("Option<string>")),
            "inlay hint for `item` should show Option<string>",
        );
    }

    #[test]
    fn coverage_actor_completion_surface() {
        let source = "#[wire]\ntype Job {\n    n: i32 @1;\n}\n\nactor Worker {\n    #[wire]\n    receive fn run(job: Job) -> i64 {\n        21\n    }\n    receive fn notify(job: Job) {}\n}\n\nactor Caller {\n    receive fn inspect(peer: Worker) {\n        let result = peer.run(Job { n: 9 });\n        let inbox = mailbox(peer, on_full: .Reject);\n        let submission = inbox.notify(Job { n: 10 });\n    }\n}\n";
        let doc = analyze_repo_rooted("lsp_cov_actor_completion", source);
        assert_eq!(hard_type_diagnostic(&doc), None);
        let hover = surface_hover(&doc, source, "peer.run");
        assert!(
            hover.contains("Result<i64,") && hover.contains("ActorError"),
            "actor completion hover must expose its typed outcome: {hover}",
        );
        let sig = surface_sighelp(&doc, source, "peer.run");
        assert!(
            sig.iter().any(|s| s.contains("run(") && s.contains("Job") && s.contains("Result<i64,") && s.contains("ActorError")),
            "actor completion signature must expose its handler, payload and typed outcome: {sig:?}",
        );
        let submission_sig = surface_sighelp(&doc, source, "inbox.notify");
        assert!(
            submission_sig.iter().any(|s| s.contains("notify(")
                && s.contains("Job")
                && s.contains("Result<Delivery,")
                && s.contains("ActorError")),
            "mailbox signature must expose its checked submission result: {submission_sig:?}",
        );
        let completions = surface_completions(&doc, source, "peer.run");
        assert!(completions.contains(&"run".to_string()), "{completions:?}");
        assert!(
            surface_inlays(&doc)
                .iter()
                .any(|l| l.contains("Result<i64,") && l.contains("ActorError")),
            "actor completion inlay must expose its typed outcome",
        );
    }

    #[test]
    fn coverage_scanner_surface() {
        let source = "import std.io.scanner;\n\
                      fn probe() {\n\
                      \x20   var sc = scanner.from_string(\"one two\");\n\
                      \x20   sc = scanner.with_split(sc, SplitMode.SplitWords);\n\
                      \x20   sc = scanner.scan(sc);\n\
                      \x20   let ok = scanner.has_next(sc);\n\
                      \x20   let token = scanner.text(sc);\n\
                      \x20   let words = scanner.words(\"one two\");\n\
                      \x20   let mode = scanner.SplitMode.SplitWords;\n\
                      }\n";
        let doc = analyze_repo_rooted("lsp_cov_scanner", source);

        assert_eq!(hard_type_diagnostic(&doc), None);
        assert!(
            surface_hover(&doc, source, "scanner.from_string").contains("Scanner"),
            "hover over scanner.from_string should report Scanner",
        );
        let sig = surface_sighelp(&doc, source, "scanner.with_split");
        assert!(
            sig.iter()
                .any(|s| s.contains("with_split(") && s.contains("Scanner")),
            "signature help should label with_split(...) -> Scanner, got: {sig:?}",
        );
        let completions = surface_completions(&doc, source, "scanner.from_string");
        for expected in [
            "from_string",
            "scan",
            "has_next",
            "text",
            "words",
            "SplitMode",
        ] {
            assert!(
                completions.contains(&expected.to_string()),
                "completion on std::io::scanner should include `{expected}`, got: {completions:?}",
            );
        }
        assert!(
            !completions.contains(&"SplitWords".to_string()),
            "enum variants require their type before the variant name"
        );
        let variant_offset =
            source.find("scanner.SplitMode.SplitWords").unwrap() + "scanner.SplitMode.".len();
        let variants = hew_analysis::completions::complete(
            &doc.source,
            &doc.parse_result,
            doc.type_output.as_ref(),
            variant_offset,
        );
        assert!(variants.iter().any(|item| item.label == "SplitWords"));
        let inlays = surface_inlays(&doc);
        for expected in ["bool", "string", "Vec<string>"] {
            assert!(
                inlays.iter().any(|l| l.contains(expected)),
                "scanner inlays should include {expected}, got: {inlays:?}",
            );
        }
    }

    // ── LSP-vs-compiler resolver agreement (fail-closed on ambiguity) ────

    /// Build a uniquely-named temporary workspace from (relative-path,
    /// content) pairs and return its root.
    pub(in crate::server) fn make_temp_workspace_dir(files: &[(&str, &str)]) -> std::path::PathBuf {
        static COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let (secs, nanos) = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map_or((0u64, 0u32), |d| (d.as_secs(), d.subsec_nanos()));
        let root = std::env::temp_dir().join(format!(
            "hew-lsp-ambig-{:x}-{:x}-{}-{}",
            secs,
            nanos,
            std::process::id(),
            COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed),
        ));
        for (rel, content) in files {
            let path = root.join(rel);
            if let Some(parent) = path.parent() {
                std::fs::create_dir_all(parent).expect("create workspace dir");
            }
            std::fs::write(&path, content).expect("write workspace file");
        }
        root
    }

    /// An untitled buffer has no file behind it, and it still gets checked:
    /// the editor offers types, hovers and errors before the first save.
    #[test]
    fn an_untitled_buffer_is_still_type_checked() {
        let uri = Url::parse("untitled:Untitled-1").expect("untitled uri parses");
        let source = "fn main() {\n    let wrong: i32 = \"text\";\n    println(wrong);\n}\n";

        let document = analyze_document(&uri, source, &DashMap::new(), &[]);
        let type_output = document
            .type_output
            .as_ref()
            .expect("an untitled buffer still reaches the checker");
        assert!(
            !type_output.errors.is_empty(),
            "the deliberate mismatch must be reported"
        );
        assert!(
            document
                .diagnostics_by_uri
                .get(&uri)
                .is_some_and(|diagnostics| diagnostics
                    .iter()
                    .any(|d| d.severity == Some(DiagnosticSeverity::ERROR))),
            "the error must be published against the buffer's own uri, got: {:?}",
            document.diagnostics_by_uri
        );
    }

    /// The editor and `hew check` report the same thing for the same file.
    ///
    /// Both sides run the shared driver, so what this pins is that the LSP
    /// hands it the same configuration the CLI does - project discovery from
    /// the manifest, the same module search paths, the same lint levels - and
    /// that the conversion to LSP diagnostics loses no code, position or
    /// severity. The fixture carries a regex literal (the implicit
    /// `std.text.regex` import), a type error and a lint warning so both
    /// severities and a resolved import are in the compared set.
    #[test]
    fn editor_diagnostics_equal_hew_check_for_the_same_file() {
        const SOURCE: &str = "fn probe() -> i32 {\n\
             let unused = 1;\n\
             let pattern = re\"a+\";\n\
             if pattern.is_match(\"aaa\") { 1 } else { 0 }\n\
             }\n\
             \n\
             fn main() {\n\
             let wrong: i32 = \"text\";\n\
             println(probe());\n\
             println(wrong);\n\
             }\n";

        let root = make_temp_workspace_dir(&[
            (
                "hew.toml",
                "[package]\nname = \"fixture\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
            ),
            ("main.hew", SOURCE),
        ]);
        let path = root.join("main.hew");
        let uri = Url::from_checked_file_path(&path).expect("workspace path is absolute");

        let failure = hew_compile::check_file(
            &path.display().to_string(),
            &hew_compile::FrontendOptions::default(),
        )
        .expect_err("the fixture has a deliberate type error");

        let line_offsets = compute_line_offsets(SOURCE);
        let expected = build_frontend_diagnostics_by_uri(
            &uri,
            SOURCE,
            &line_offsets,
            &failure.diagnostics,
            Some(&failure),
        );
        let published = analyze_document(&uri, SOURCE, &DashMap::new(), &[]).diagnostics_by_uri;

        let identities = |map: &DiagnosticMap| {
            let mut rows: Vec<String> = map
                .iter()
                .flat_map(|(uri, diagnostics)| {
                    diagnostics.iter().map(move |diagnostic| {
                        format!(
                            "{uri:?} {:?} {:?} {:?}",
                            diagnostic.code, diagnostic.range, diagnostic.severity
                        )
                    })
                })
                .collect();
            rows.sort();
            rows
        };

        let expected_rows = identities(&expected);
        assert!(
            !expected_rows.is_empty(),
            "the fixture must produce diagnostics for the comparison to mean anything"
        );
        assert!(
            expected
                .values()
                .flatten()
                .any(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::ERROR))
                && expected
                    .values()
                    .flatten()
                    .any(|diagnostic| diagnostic.severity == Some(DiagnosticSeverity::WARNING)),
            "the fixture must exercise both severities, got: {expected_rows:?}"
        );
        assert_eq!(
            identities(&published),
            expected_rows,
            "editor diagnostics must match `hew check` for the same file"
        );

        let _ = std::fs::remove_dir_all(&root);
    }

    /// Diagnostics the LSP publishes for `uri` after analyzing `source`.
    fn published_for(
        uri: &Url,
        source: &str,
        extra_pkg_paths: &[std::path::PathBuf],
    ) -> Vec<Diagnostic> {
        let mut document = analyze_document(uri, source, &DashMap::new(), extra_pkg_paths);
        document.diagnostics_by_uri.remove(uri).unwrap_or_default()
    }

    fn messages(diagnostics: &[Diagnostic]) -> Vec<&str> {
        diagnostics.iter().map(|d| d.message.as_str()).collect()
    }

    #[cfg(unix)]
    #[test]
    fn missing_import_diagnostics_preserve_open_symlink_uri() {
        let source = "import missing.widgets;\nfn main() {}\n";
        let root = make_temp_workspace_dir(&[("main.hew", source)]);
        let alias = root.join("open.hew");
        std::os::unix::fs::symlink(root.join("main.hew"), &alias).unwrap();
        let uri = Url::from_checked_file_path(&alias).unwrap();
        let diagnostics = published_for(&uri, source, &[]);
        assert!(
            diagnostics.iter().any(|d| d.message.contains("not found")),
            "the editor must receive the missing import on its open URI: {:?}",
            messages(&diagnostics)
        );
        std::fs::remove_dir_all(root).unwrap();
    }

    /// A dotted import that resolves to more than one module fails closed in
    /// the compiler, so the editor must show that refusal rather than offer
    /// tooling for a module `hew check` will not bind.
    #[test]
    fn ambiguous_import_fails_closed_like_compiler() {
        let lib = "pub fn val() -> i64 { 1 }\n";
        let main_src = "import a.b;\n\nfn main() -> i64 { 0 }\n";
        let root = make_temp_workspace_dir(&[
            ("hew.toml", "[package]\nname = \"app\"\n"),
            ("a/b/b.hew", lib),
            ("a/b.hew", lib),
            ("main.hew", main_src),
        ]);
        let main_uri =
            Url::from_checked_file_path(root.join("main.hew")).expect("workspace path is absolute");

        let diagnostics = published_for(&main_uri, main_src, &[]);
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("ambiguous") && d.message.contains("a.b")),
            "expected a fail-closed ambiguity diagnostic for `a.b`, got: {:?}",
            messages(&diagnostics)
        );

        let _ = std::fs::remove_dir_all(&root);
    }

    /// Negative control for the rule above: one candidate form is unambiguous
    /// and must analyze clean.
    #[test]
    fn unambiguous_import_resolves_without_failing_closed() {
        let lib = "pub fn val() -> i64 { 1 }\n";
        let main_src = "import a.b;\n\nfn main() -> i64 { 0 }\n";
        let root = make_temp_workspace_dir(&[("a/b.hew", lib), ("main.hew", main_src)]);
        let main_uri =
            Url::from_checked_file_path(root.join("main.hew")).expect("workspace path is absolute");

        let diagnostics = published_for(&main_uri, main_src, &[]);
        assert!(
            !diagnostics.iter().any(|d| d.message.contains("ambiguous")),
            "a single-candidate import must not be flagged ambiguous, got: {:?}",
            messages(&diagnostics)
        );

        let _ = std::fs::remove_dir_all(&root);
    }

    /// String-literal file imports resolve local-only. A file that exists only
    /// under a search root must stay unfound, exactly as `hew check` reports
    /// it, instead of the editor pretending it resolved.
    #[test]
    fn file_import_resolves_local_only_not_from_search_root() {
        let lib = "pub fn val() -> i64 { 1 }\n";
        let main_src = "import \"lib.hew\";\n\nfn main() -> i64 { 0 }\n";
        let local = make_temp_workspace_dir(&[("main.hew", main_src)]);
        let root = make_temp_workspace_dir(&[("lib.hew", lib)]);
        let main_uri = Url::from_checked_file_path(local.join("main.hew"))
            .expect("workspace path is absolute");

        let diagnostics = published_for(&main_uri, main_src, std::slice::from_ref(&root));
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("imported file `lib.hew` not found")),
            "a file import missing locally must be reported unfound, got: {:?}",
            messages(&diagnostics)
        );

        let _ = std::fs::remove_dir_all(&local);
        let _ = std::fs::remove_dir_all(&root);
    }

    /// Complement of the rule above: a file import present both locally and
    /// under a search root binds the local file with no ambiguity.
    #[test]
    fn file_import_local_shadow_is_not_ambiguous() {
        let local_lib = "pub fn val() -> i64 { 1 }\n";
        let root_lib = "pub fn val() -> i64 { 2 }\n";
        let main_src = "import \"lib.hew\";\n\nfn main() -> i64 { val() }\n";
        let local = make_temp_workspace_dir(&[("main.hew", main_src), ("lib.hew", local_lib)]);
        let root = make_temp_workspace_dir(&[("lib.hew", root_lib)]);
        let main_uri = Url::from_checked_file_path(local.join("main.hew"))
            .expect("workspace path is absolute");

        let diagnostics = published_for(&main_uri, main_src, std::slice::from_ref(&root));
        assert!(
            diagnostics.is_empty(),
            "a local file import shadowing a search-root copy must analyze clean, got: {:?}",
            messages(&diagnostics)
        );

        let _ = std::fs::remove_dir_all(&local);
        let _ = std::fs::remove_dir_all(&root);
    }

    /// `hew.pkgPath` resolves an import the default search roots do not carry,
    /// mirroring `hew check --pkg-path DIR`.
    #[test]
    fn extra_pkg_path_resolves_import_from_added_search_root() {
        let pkg_source = "pub fn widget_fn() -> i64 { 42 }\n";
        let main_src = "import acme.widgets;\nfn main() -> i64 { widgets.widget_fn() }\n";
        let pkg_dir = make_temp_workspace_dir(&[("acme/widgets.hew", pkg_source)]);
        let project_dir = make_temp_workspace_dir(&[("main.hew", main_src)]);
        let main_uri = Url::from_checked_file_path(project_dir.join("main.hew"))
            .expect("project path is absolute");

        // Negative control: without the package path there is nowhere to find it.
        let without = published_for(&main_uri, main_src, &[]);
        assert!(
            without.iter().any(|d| d.message.contains("not found")),
            "without a package path the import must not resolve, got: {:?}",
            messages(&without)
        );

        let with = published_for(&main_uri, main_src, std::slice::from_ref(&pkg_dir));
        assert!(
            with.is_empty(),
            "with the package path `acme.widgets` must resolve, got: {:?}",
            messages(&with)
        );

        let _ = std::fs::remove_dir_all(&pkg_dir);
        let _ = std::fs::remove_dir_all(&project_dir);
    }

    /// `import hew.template` resolves against a package path by stripping the
    /// `hew` segment, the same candidate `hew check --pkg-path DIR` tries.
    #[test]
    fn extra_pkg_path_resolves_hew_prefixed_import_with_prefix_stripping() {
        let template_src = "pub fn apply() -> i64 { 1 }\n";
        let main_src = "import hew.template;\nfn main() -> i64 { template.apply() }\n";
        let pkg_dir = make_temp_workspace_dir(&[("template/template.hew", template_src)]);
        let project_dir = make_temp_workspace_dir(&[("main.hew", main_src)]);
        let main_uri = Url::from_checked_file_path(project_dir.join("main.hew"))
            .expect("project path is absolute");

        let without = published_for(&main_uri, main_src, &[]);
        assert!(
            without.iter().any(|d| d.message.contains("not found")),
            "without a package path there is no local template tree, got: {:?}",
            messages(&without)
        );

        let with = published_for(&main_uri, main_src, std::slice::from_ref(&pkg_dir));
        assert!(
            with.is_empty(),
            "with the package path `hew.template` must resolve, got: {:?}",
            messages(&with)
        );

        let _ = std::fs::remove_dir_all(&pkg_dir);
        let _ = std::fs::remove_dir_all(&project_dir);
    }

    /// A textbook accumulator loop where every store is read.
    const SEMANTIC_AGREEMENT_SOURCE: &str = "fn sum(n: i64) -> i64 {\nvar total = 0;\nfor i in 0..n {\ntotal = total + i;\n}\ntotal\n}\nfn main() {\nlet _ = sum(3);\n}\n";

    /// Two functions that each change a collection their `for` loop holds.
    const TWO_REFUSALS_SOURCE: &str = "#[resource]
type Seat { number: i64; }
impl Seat { fn close(consume self) { println(f\"close {self.number}\"); } }
fn push_while_walking() -> i64 {
    var seats: Vec<Seat> = [Seat { number: 2 }];
    var t = 0;
    for s in seats { t = t + s.number; seats.push(Seat { number: 9 }); }
    t
}
fn replace_while_walking() -> i64 {
    var seats: Vec<Seat> = [Seat { number: 2 }];
    var t = 0;
    for s in seats { t = t + s.number; seats = [Seat { number: 70 }]; }
    t
}
fn main() { println(push_while_walking() + replace_while_walking()); }
";

    /// Coded diagnostics with their ranges, in report order.
    type CodedRanges = Vec<(String, Range)>;

    /// The codes and ranges the editor and a build report for `source`.
    fn semantic_reports(source: &str) -> (CodedRanges, CodedRanges) {
        let uri = Url::parse("file:///session_agreement.hew").unwrap();
        let parse_result = hew_parser::parse(source);
        let checked = hew_compile::typecheck_program(
            &parse_result.program,
            source,
            "/session_agreement.hew",
            &hew_compile::FrontendOptions::default(),
        )
        .unwrap();
        let tco = checked.tco.as_ref().unwrap();
        let lower_output = lower_program_host_target(&parse_result.program, tco, &ResolutionCtx);
        let module = lower_output.module;
        let analysis = hew_hir::analyze_hir(&module);
        let hir_diagnostics =
            dedup_hir_diagnostics(lower_output.diagnostics, analysis.diagnostics().to_vec());
        assert!(hir_diagnostics.is_empty(), "fixture must lower cleanly");

        let line_offsets = compute_line_offsets(source);
        let roots = hew_compile::Session::source_roots(&parse_result.program, tco).unwrap();
        let build = match hew_compile::Session::new(
            hew_compile::SessionTarget::native(),
            hew_compile::DiagnosticPolicy::default(),
        )
        .lower_hir_module(&module, tco, &roots)
        {
            Ok(_) => Vec::new(),
            Err(error) => hew_compile::session_error_to_frontend(error, &checked.sources)
                .into_iter()
                .map(|diagnostic| {
                    let range = diagnostic.span().map_or_else(zero_range, |span| {
                        super::super::span_to_range(source, &line_offsets, &span)
                    });
                    (diagnostic.code().to_string(), range)
                })
                .collect(),
        };
        let (lsp_diags, _) = build_semantic_lsp_diagnostics(
            &uri,
            source,
            &line_offsets,
            &parse_result.program,
            analysis,
            tco,
            &checked.sources,
            None,
        );
        let lsp = lsp_diags
            .get(&uri)
            .map(Vec::as_slice)
            .unwrap_or_default()
            .iter()
            .filter_map(|diagnostic| match &diagnostic.code {
                Some(NumberOrString::String(code)) => Some((code.clone(), diagnostic.range)),
                _ => None,
            })
            .collect();
        (lsp, build)
    }

    #[test]
    fn lsp_and_build_session_report_the_same_semantic_diagnostics() {
        let (lsp, build) = semantic_reports(SEMANTIC_AGREEMENT_SOURCE);
        assert!(lsp.is_empty(), "{lsp:?}");
        assert_eq!(lsp, build);

        // Each refused function is reported at its own step.
        let (lsp, build) = semantic_reports(TWO_REFUSALS_SOURCE);
        let at = |line: u32, character: u32| Position { line, character };
        assert_eq!(
            lsp.iter()
                .map(|(code, range)| (code.as_str(), range.start))
                .collect::<Vec<_>>(),
            [
                ("E_OWN_CONSUME_BORROWED", at(6, 39)),
                ("E_OWN_CONSUME_BORROWED", at(12, 39)),
            ]
        );
        assert_eq!(lsp, build);
    }

    #[test]
    fn every_session_error_and_hir_kind_preserves_code_channel_source_and_span_in_lsp() {
        use hew_compile::{
            session_error_to_frontend, DiagnosticSource, FrontendDiagnostic,
            FrontendDiagnosticKind, FrontendMessageDiagnostic, SessionError, SourceSnapshot,
            SESSION_DIAGNOSTIC_DOCS,
        };
        use hew_hir::{HirDiagnostic, HirDiagnosticKind};

        let source = "fn main() {\n    let x = 1;\n}\n";
        let line_offsets = compute_line_offsets(source);
        let uri = Url::parse("file:///session_totality.hew").unwrap();
        let sources = SourceSnapshot::root_only(source, "/session_totality.hew");

        let mut findings: Vec<FrontendDiagnostic> = HirDiagnosticKind::all_sample_variants()
            .into_iter()
            .flat_map(|kind| {
                session_error_to_frontend(
                    SessionError::Hir(vec![HirDiagnostic::new(kind, 16..26, "hir probe")]),
                    &sources,
                )
            })
            .collect();
        findings.extend(session_error_to_frontend(
            SessionError::Selection("no selectable root".into()),
            &sources,
        ));
        for doc in SESSION_DIAGNOSTIC_DOCS {
            findings.push(FrontendDiagnostic {
                source: Some(std::sync::Arc::from(source)),
                filename: Some("/session_totality.hew".to_string()),
                note_sources: Vec::new(),
                kind: FrontendDiagnosticKind::Message(FrontendMessageDiagnostic {
                    code: doc.code.to_string(),
                    channel: doc.channel,
                    stage: doc.stage,
                    message: doc.summary.to_string(),
                    span: Some(16..26),
                    source: Some(std::sync::Arc::from(source)),
                    notes: Vec::new(),
                    help: Vec::new(),
                }),
            });
        }
        findings.push(FrontendDiagnostic {
            source: Some(std::sync::Arc::from(source)),
            filename: Some("/session_totality.hew".to_string()),
            note_sources: Vec::new(),
            kind: FrontendDiagnosticKind::Message(FrontendMessageDiagnostic {
                code: "E_OWN_CONSUME_BORROWED".to_string(),
                channel: hew_types::error::DiagChannel::User,
                stage: DiagnosticSource::Sir,
                message: "borrowed value cannot be consumed".to_string(),
                span: Some(16..26),
                source: Some(std::sync::Arc::from(source)),
                notes: Vec::new(),
                help: Vec::new(),
            }),
        });

        for expected in &findings {
            let by_uri = build_frontend_diagnostics_by_uri(
                &uri,
                source,
                &line_offsets,
                std::slice::from_ref(expected),
                None,
            );
            let lsp_diags = by_uri.get(&uri).expect("expected LSP diagnostic at root");
            assert_eq!(lsp_diags.len(), 1);
            let lsp = &lsp_diags[0];
            assert_eq!(
                lsp.code,
                Some(NumberOrString::String(expected.code().to_string()))
            );
            assert_eq!(lsp.source.as_deref(), Some(expected.source_stage()));
            let data = lsp.data.as_ref().expect("LSP diagnostic data");
            assert_eq!(data["kind"], expected.code());
            assert_eq!(data["channel"], expected.channel().as_json_str());
            let expected_range = expected.span().map_or_else(zero_range, |span| {
                super::super::span_to_range(source, &line_offsets, &span)
            });
            assert_eq!(lsp.range, expected_range);
        }
    }

    #[test]
    fn analyze_document_reports_specialization_limits_at_the_originating_stage() {
        let deep = format!("{}i64{}", "Vec<".repeat(65), ">".repeat(65));
        let deep_local = format!("fn f() -> i64 {{\n    let v: {deep} = [];\n    v.len()\n}}\nfn main() {{ println(f()); }}\n");
        let cases = [
            (
                "fn f<T>(x: T, n: i64) -> i64 {\n    if n == 0 { return 0; }\n    f((x, x), n - 1)\n}\nfn main() { println(f(1, 3)); }\n",
                "hew-types",
                // The checker reports the call that requested the specialization.
                Range::new(Position::new(4, 20), Position::new(4, 27)),
            ),
            (
                deep_local.as_str(),
                "hew-sir",
                // Lowering reports the declaration that builds the type.
                Range::new(Position::new(0, 0), Position::new(3, 1)),
            ),
        ];

        for (source, expected_source, expected_range) in cases {
            let diagnostics = analyzed_diagnostics(source);
            let [diag] = diagnostics.as_slice() else {
                panic!("expected one specialization diagnostic, got {diagnostics:#?}");
            };
            assert_eq!(
                diag.code,
                Some(NumberOrString::String("E_LIMIT_SPECIALIZATION".into()))
            );
            assert_eq!(diag.source.as_deref(), Some(expected_source));
            assert_eq!(
                diag.data.as_ref().and_then(|d| d["channel"].as_str()),
                Some("limitation")
            );
            assert_eq!(diag.range, expected_range);
        }
    }
}
