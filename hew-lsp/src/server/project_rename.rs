//! Atomic project edits for exported top-level functions.
//!
//! Each frontend run mints its own IDs. Only the physical source and exact
//! declaration occurrence cross that boundary; rendered names never identify
//! references. The proposed overlay is checked again to detect binding capture.
//!
//! Every other declaration is renamed within the files the editor-level plan
//! reaches. [`proof`] refuses that plan when it would leave a use behind or
//! change what some name means.

mod proof;
mod traits;

use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, OnceLock};

use hew_analysis::{OffsetSpan, RenameEdit, RenameError};
use hew_parser::ast::{ImportDecl, Item};
use hew_types::check::scope::Resolution;
use hew_types::{DeclarationKind, TypeCheckOutput};
use tower_lsp_server::ls_types::{
    DocumentChanges, OneOf, OptionalVersionedTextDocumentIdentifier, Position,
    PrepareRenameResponse, TextDocumentEdit, Uri, WorkspaceEdit,
};

use super::navigation::find_named_import_spans;
use super::unexplained::{reference_leaf, TokenRole};
use super::uri::{resolved_physical_path, FileUriExt};
use super::{offset_range_to_lsp, DocumentState, HewLanguageServer, OpenDocument};

#[derive(Debug, Clone, PartialEq, Eq)]
struct Function {
    source: PathBuf,
    item: std::ops::Range<usize>,
    ordinal: u32,
    name: String,
}

fn physical_path(path: &Path) -> PathBuf {
    resolved_physical_path(path).unwrap_or_else(|_| path.to_path_buf())
}

/// Declaration tokens are not expressions and need not have a resolution.
fn selected_function(uri: &Uri, checked: &Checked, offset: usize) -> Option<Function> {
    let doc = &checked.doc;
    let output = doc.type_output.as_ref()?;
    let (_, word) = hew_analysis::util::simple_word_at_offset(&doc.source, offset)?;
    if let Some((span, resolution)) = resolution_for_token(output, word) {
        if let Some(target) = checked.function(resolution) {
            // Renaming a named import's visible alias remains a local operation.
            let span = reference_leaf(&checked.tokens, span)?;
            if span.start <= offset
                && offset <= span.end
                && doc.source.get(span.start..span.end) == Some(target.name.as_str())
            {
                return Some(target.clone());
            }
        }
    }
    let query_path = resolved_physical_path(&uri.to_checked_file_path()?).ok()?;
    for (_, id) in output.defs.declarations() {
        let resolution = Resolution::Def(id);
        let Some(target) = checked.function(resolution) else {
            continue;
        };
        if query_path != target.source {
            continue;
        }
        let declaration = hew_analysis::identity::declaration_target(output, resolution)?;
        let Some(span) = hew_analysis::identity::declaration_name_span(
            &doc.source,
            &doc.parse_result,
            &declaration,
        ) else {
            continue;
        };
        if span.start <= offset && offset <= span.end {
            return Some(target.clone());
        }
    }
    None
}

/// Resolve the complete authored token, preferring its exact checker fact.
/// Prelude signature facts can share root index 0 and overlap only part of a
/// user's token. A containing offset alone must not select those foreign facts.
/// Exact local/field facts still win over a surrounding function callee, so
/// same-typed binding capture remains a refusal.
fn resolution_for_token(
    output: &TypeCheckOutput,
    token: OffsetSpan,
) -> Option<(OffsetSpan, Resolution)> {
    let exact = hew_types::check::SpanKey {
        start: token.start,
        end: token.end,
        module_idx: 0,
    };
    if let Some(resolution) = output.resolutions.get(&exact) {
        return Some((token, *resolution));
    }
    output
        .resolutions
        .iter()
        .filter(|(key, _)| key.module_idx == 0 && key.start <= token.start && token.end <= key.end)
        .min_by_key(|(key, _)| (key.end - key.start, key.start, key.end))
        .map(|(key, resolution)| {
            (
                OffsetSpan {
                    start: key.start,
                    end: key.end,
                },
                *resolution,
            )
        })
}

#[derive(Debug, Clone)]
struct Source {
    uri: Uri,
    path: PathBuf,
    text: String,
}

fn refused(path: &Path, message: impl Into<String>) -> RenameError {
    RenameError::Io {
        path: path.display().to_string(),
        message: message.into(),
    }
}

struct Checked {
    checkpoint: Option<hew_compile::SourceAnalysisBatch>,
    doc: DocumentState,
    imports: Vec<(ImportDecl, hew_parser::ast::Span)>,
    imports_complete: bool,
    functions: OnceLock<HashMap<hew_types::DefId, Function>>,
    /// Every token, those inside f-string interpolations included.
    tokens: Vec<(TokenRole, OffsetSpan)>,
    dependencies: Arc<[PathBuf]>,
    failure: Option<String>,
    errors: usize,
    resolved: bool,
}

impl Checked {
    // Only the exported function planner needs the graph's function index.
    fn functions(&self) -> &HashMap<hew_types::DefId, Function> {
        self.functions.get_or_init(|| {
            let Some(output) = &self.doc.type_output else {
                return HashMap::new();
            };
            // All declarations from a single source share its physical
            // identity. Resolve that path just once in this checked graph.
            let mut paths = HashMap::new();
            output
                .defs
                .declarations()
                .filter_map(|(_, id)| {
                    if output.defs.kind(id) != DeclarationKind::Function
                        || !output.defs.visibility(id).is_pub()
                    {
                        return None;
                    }
                    let target =
                        hew_analysis::identity::declaration_target(output, Resolution::Def(id))?;
                    let path = paths
                        .entry(target.source?)
                        .or_insert_with_key(|path| physical_path(path));
                    Some((
                        id,
                        Function {
                            source: path.clone(),
                            item: target.occurrence.span(),
                            ordinal: target.occurrence.ordinal(),
                            name: target.name,
                        },
                    ))
                })
                .collect()
        })
    }

    fn function(&self, resolution: Resolution) -> Option<&Function> {
        let (Resolution::Def(id) | Resolution::Member(id)) = resolution else {
            return None;
        };
        self.functions().get(&id)
    }
}

/// Recover authored imports through their physical graph provenance.
fn checked_imports(
    source: &Source,
    program: &hew_parser::ast::Program,
    parse_result: &hew_parser::ParseResult,
) -> (Vec<(ImportDecl, hew_parser::ast::Span)>, bool) {
    let raw_imports = super::navigation::collect_import_items(parse_result);
    let imports: Vec<_> = raw_imports
        .iter()
        .filter_map(|(raw, span)| {
            let matching = |item: &Item, resolved_span: &hew_parser::ast::Span| {
                if let Item::Import(import) = item {
                    if resolved_span == span
                        && import.path == raw.path
                        && import.file_path == raw.file_path
                    {
                        return Some((import.clone(), span.clone()));
                    }
                }
                None
            };
            program
                .module_graph
                .as_ref()
                .and_then(|graph| {
                    graph.modules.iter().find_map(|(id, module)| {
                        module.items.iter().enumerate().find_map(
                            |(index, (item, resolved_span))| {
                                let matched = matching(item, resolved_span)?;
                                let item_source = graph
                                    .item_source(id, index)
                                    .or_else(|| module.source_paths.first())?;
                                (physical_path(item_source) == source.path).then_some(matched)
                            },
                        )
                    })
                })
                .or_else(|| {
                    program
                        .items
                        .iter()
                        .find_map(|(item, resolved_span)| matching(item, resolved_span))
                })
        })
        .collect();
    let imports_complete = imports.len() == raw_imports.len();
    (imports, imports_complete)
}

/// Keep one editor analysis, before file focusing and lowering. Never retain
/// a second workspace of checked consumers. Changes to the authored buffers
/// invalidate the generation even before their diagnostics arrive.
#[derive(Debug)]
pub(super) struct EditorCheck {
    generation: u64,
    label: String,
    source: Arc<str>,
    program: hew_parser::ast::Program,
    inputs: Vec<hew_types::compile_time::CompilationInput>,
    output: TypeCheckOutput,
    errors: usize,
    failure: Option<String>,
    batch: hew_compile::SourceAnalysisBatch,
}

impl EditorCheck {
    fn standard_library(&self, key: &hew_compile::StdKey) -> Arc<hew_compile::CheckedStd> {
        self.batch.standard_library(key)
    }

    fn capture(
        state: &hew_compile::DocumentFrontendState,
        batch: hew_compile::SourceAnalysisBatch,
        generation: u64,
    ) -> Option<Self> {
        let result = state.typecheck_result.as_ref()?;
        // A recovered parse supplies hover facts only. Rename uses strict
        // parsing and retains its ordinary syntax-only recovery on failure.
        if state
            .parse_result
            .as_ref()?
            .errors
            .iter()
            .any(|e| e.severity == hew_parser::Severity::Error)
        {
            return None;
        }
        let (errors, failure) = findings(state);
        Some(Self {
            generation,
            label: result.sources.root().1.to_owned(),
            source: Arc::clone(&state.source),
            program: state.program.clone(),
            inputs: result.sources.inputs(),
            output: result.tco.clone()?,
            errors,
            failure,
            batch,
        })
    }

    /// Keep the check of the newest text for the next rename.
    pub(super) fn retain(
        slot: &std::sync::Mutex<Option<Self>>,
        state: &hew_compile::DocumentFrontendState,
        batch: hew_compile::SourceAnalysisBatch,
        generation: u64,
    ) {
        let checked = Self::capture(state, batch, generation);
        if let Ok(mut kept) = slot.lock() {
            if kept
                .as_ref()
                .is_none_or(|kept| kept.generation <= generation)
            {
                *kept = checked;
            }
        }
    }

    fn reuse(
        &self,
        source: &Source,
        options: &hew_compile::FrontendOptions,
        label: &str,
    ) -> Option<Checked> {
        if label != self.label || source.text != self.source.as_ref() {
            return None;
        }
        // Resolve again, including directory membership, manifests, failed
        // reads and shadowing by a newly created module. An extra checker
        // input that admission cannot reproduce forces a full check.
        let mut state = hew_compile::run_source_frontend(
            &source.text,
            label,
            &hew_compile::FrontendOptions {
                no_typecheck: true,
                ..options.clone()
            },
        );
        let inputs = state.typecheck_result.as_ref()?.sources.inputs();
        if state.stopped.is_some() || inputs != self.inputs || state.program != self.program {
            return None;
        }
        state.typecheck_result.as_mut()?.tco = Some(self.output.clone());
        let mut checked = checked_frontend(source, state);
        checked.errors = self.errors;
        checked.failure.clone_from(&self.failure);
        checked.checkpoint = Some(self.batch.for_edits(options.documents.clone()));
        Some(checked)
    }
}

fn check(
    source: &Source,
    overlay: &hew_compile::SourceSet,
    pkg_paths: &[PathBuf],
    editor: Option<&EditorCheck>,
) -> Checked {
    let mut options = frontend_options(overlay, pkg_paths);
    if let Some(editor) = editor {
        options.use_std(|key| editor.standard_library(key));
    }
    let label = source.path.display().to_string();
    if let Some(checked) = editor.and_then(|cached| cached.reuse(source, &options, &label)) {
        return checked;
    }
    let mut batch = hew_compile::SourceAnalysisBatch::new(options);
    let mut checked = checked_frontend(source, batch.run_source_frontend(&source.text, &label));
    checked.checkpoint = Some(batch);
    checked
}

fn frontend_options(
    overlay: &hew_compile::SourceSet,
    pkg_paths: &[PathBuf],
) -> hew_compile::FrontendOptions {
    hew_compile::FrontendOptions {
        documents: overlay.clone(),
        pkg_path: pkg_paths.first().cloned(),
        ..Default::default()
    }
}

/// Checks against one immutable rename overlay. The frontend checks a
/// directory entry and its peers through the same synthetic import. Keep
/// that result unfocused while visiting the directory in source path order.
/// Retaining just one graph bounds memory even for a large workspace.
struct Checks {
    batch: hew_compile::SourceAnalysisBatch,
    directory: Option<DirectoryCheck>,
}

struct DirectoryCheck {
    entry: PathBuf,
    state: hew_compile::DocumentFrontendState,
    dependencies: Arc<[PathBuf]>,
}

impl Checks {
    fn new(
        overlay: &hew_compile::SourceSet,
        pkg_paths: &[PathBuf],
        checkpoint: Option<&hew_compile::SourceAnalysisBatch>,
    ) -> Self {
        Self {
            batch: checkpoint.map_or_else(
                || hew_compile::SourceAnalysisBatch::new(frontend_options(overlay, pkg_paths)),
                |batch| batch.for_edits(overlay.clone()),
            ),
            directory: None,
        }
    }

    fn check(&mut self, source: &Source) -> Checked {
        let options = self.batch.options();
        // Only share checks when the source override leaves the overlay intact.
        let directory = hew_compile::module_membership(&source.path, options).filter(|module| {
            module.checks_as_directory_module()
                && options.documents.get(&source.path) == Some(source.text.as_str())
        });
        let label = source.path.display().to_string();
        let Some(module) = directory else {
            return checked_frontend(source, self.batch.run_source_frontend(&source.text, &label));
        };
        let checked = match &mut self.directory {
            Some(checked) if checked.entry == module.entry => checked,
            slot => {
                let state = self.batch.run_source_frontend(&source.text, &label);
                slot.insert(DirectoryCheck {
                    entry: module.entry,
                    dependencies: dependencies(&state.program),
                    state,
                })
            }
        };
        // Every file retains its own syntax and import provenance. Focusing
        // swaps span keys, so each file starts with the original indices.
        let state = &mut checked.state;
        let parsed = state
            .parse_result
            .take()
            .unwrap_or_else(|| hew_parser::parse(&source.text));
        let output = state
            .typecheck_result
            .as_ref()
            .and_then(|result| result.tco.clone());
        checked_file(
            source,
            parsed,
            output,
            state,
            Arc::clone(&checked.dependencies),
        )
    }
}

fn message_of(diagnostic: &hew_compile::FrontendDiagnostic) -> String {
    use hew_compile::FrontendDiagnosticKind as Kind;
    match &diagnostic.kind {
        Kind::Message(error) => error.message.clone(),
        Kind::Parse(error) => error.message.clone(),
        Kind::Type(error) => error.message.clone(),
        Kind::Hir(error) => error.kind.code().to_string(),
    }
}

fn checked_frontend(source: &Source, mut state: hew_compile::DocumentFrontendState) -> Checked {
    let parsed = state
        .parse_result
        .take()
        .expect("source frontend parses its root");
    let output = state
        .typecheck_result
        .as_mut()
        .and_then(|result| result.tco.take());
    checked_file(source, parsed, output, &state, dependencies(&state.program))
}

fn dependencies(program: &hew_parser::ast::Program) -> Arc<[PathBuf]> {
    program
        .module_graph
        .iter()
        .flat_map(|graph| graph.modules.values())
        .flat_map(|module| &module.source_paths)
        .map(|path| physical_path(path))
        .collect()
}

fn findings(state: &hew_compile::DocumentFrontendState) -> (usize, Option<String>) {
    (
        state
            .diagnostics
            .iter()
            .filter(|diagnostic| !hew_compile::is_warning_diagnostic(diagnostic))
            .count(),
        state.stopped.as_ref().map(|failure| {
            state
                .diagnostics
                .iter()
                .find(|diagnostic| !hew_compile::is_warning_diagnostic(diagnostic))
                .map_or_else(|| failure.message.clone(), message_of)
        }),
    )
}

fn checked_file(
    source: &Source,
    parsed: hew_parser::ParseResult,
    mut output: Option<TypeCheckOutput>,
    state: &hew_compile::DocumentFrontendState,
    dependencies: Arc<[PathBuf]>,
) -> Checked {
    let (imports, imports_complete) = checked_imports(source, &state.program, &parsed);
    let (errors, failure) = findings(state);
    let resolved = state.typecheck_result.is_some();
    let index = output
        .as_ref()
        .and_then(|output| output.file_span_indices.path_index(&source.path));
    if let (Some(output), Some(index)) = (output.as_mut(), index) {
        hew_analysis::identity::focus_file(output, index);
    }
    if output.is_none() {
        output = Some(hew_analysis::identity::source_identities(&parsed));
    }
    let tokens = super::unexplained::tokens(&source.text);
    Checked {
        checkpoint: None,
        errors,
        failure,
        resolved,
        dependencies,
        imports,
        imports_complete,
        functions: OnceLock::new(),
        tokens,
        doc: DocumentState {
            expanded_program: None,
            source: source.text.clone(),
            line_offsets: hew_analysis::util::compute_line_offsets(&source.text),
            parse_result: parsed,
            type_output: output,
            dependency_uris: None,
            diagnostics_by_uri: HashMap::new(),
            cost_report: None,
        },
    }
}

fn imported_function(checked: &Checked, import: &ImportDecl, name: &str) -> Option<Function> {
    checked.functions().values().find_map(|target| {
        (target.name == name
            && import
                .resolved_source_paths
                .iter()
                .any(|path| physical_path(path) == target.source))
        .then(|| target.clone())
    })
}

fn selected_import_function(checked: &Checked, offset: usize) -> Option<Function> {
    for (import, span) in &checked.imports {
        let Some(spec) = &import.spec else {
            continue;
        };
        for name in spec.items() {
            let Some((imported_span, _)) = find_named_import_spans(&checked.doc.source, span, name)
            else {
                continue;
            };
            if imported_span.start <= offset && offset <= imported_span.end {
                return imported_function(checked, import, name.name.name.as_str());
            }
        }
    }
    None
}

fn within(path: &Path, roots: &[PathBuf]) -> bool {
    roots.iter().any(|root| path.starts_with(root))
}

fn editable(path: &Path, roots: &[PathBuf]) -> bool {
    roots.iter().any(|root| {
        path.strip_prefix(root).ok().is_some_and(|relative| {
            !relative.components().any(|component| {
                super::workspace::should_skip_workspace_dir(Path::new(component.as_os_str()))
            })
        })
    })
}

fn source_snapshot(
    documents: &HashMap<Uri, OpenDocument>,
) -> Result<(BTreeMap<PathBuf, Source>, hew_compile::SourceSet), RenameError> {
    let mut sources = BTreeMap::new();
    let mut overlay = hew_compile::SourceSet::new();
    let mut entries: Vec<_> = documents.iter().collect();
    entries.sort_by_key(|(uri, _)| uri.as_str());
    for (uri, document) in entries {
        if let Some(path) = uri.to_checked_file_path() {
            let physical = resolved_physical_path(&path)
                .map_err(|error| RenameError::from((path.clone().into_owned(), error)))?;
            overlay.insert(path.into_owned(), document.source.clone());
            let path = physical;
            overlay.insert(path.clone(), document.source.clone());
            if sources.contains_key(&path) {
                return Err(refused(
                    &path,
                    "multiple open URIs name the same source; close duplicate views before renaming",
                ));
            }
            sources.insert(
                path.clone(),
                Source {
                    uri: uri.clone(),
                    path,
                    text: document.source.clone(),
                },
            );
        }
    }
    Ok((sources, overlay))
}

/// Sources are keyed by physical identity, but a closed file keeps the
/// editor's spelling of its workspace root in its URI: the client names files
/// through that root, and a resolved spelling (`/private/var` for `/var`, a
/// long Windows name for an 8.3 one) would address a different document.
fn project_sources(
    root_paths: &[PathBuf],
    open: &BTreeMap<PathBuf, Source>,
    overlay: &mut hew_compile::SourceSet,
) -> Result<BTreeMap<PathBuf, Source>, RenameError> {
    let roots: Vec<_> = root_paths.iter().map(|root| physical_path(root)).collect();
    let mut sources: BTreeMap<_, _> = open
        .iter()
        .filter(|(path, _)| editable(path, &roots))
        .map(|(path, source)| (path.clone(), source.clone()))
        .collect();
    for root in root_paths {
        super::workspace::for_each_hew_file(root, |spelled| -> Result<(), RenameError> {
            let path = physical_path(spelled);
            if sources.contains_key(&path) {
                return Ok(());
            }
            let text = std::fs::read_to_string(&path)
                .map_err(|error| RenameError::from((path.clone(), error)))?;
            let uri = Uri::from_checked_file_path(spelled)
                .ok_or_else(|| refused(&path, "source path has no file URI"))?;
            overlay.insert(path.clone(), text.clone());
            sources.insert(path.clone(), Source { uri, path, text });
            Ok(())
        })?;
    }
    Ok(sources)
}

#[derive(Default)]
struct Occurrences {
    edits: Vec<RenameEdit>,
    /// Includes alias calls whose spelling is intentionally unchanged.
    references: Vec<OffsetSpan>,
}

/// Syntax only distinguishes the import binding role. The checker still owns
/// the declaration identity; a qualified member never renames an alias.
fn alias_at(checked: &Checked, target: &Function, span: OffsetSpan) -> bool {
    let token_index = checked
        .tokens
        .partition_point(|(_, token)| token.start < span.start);
    let qualified = token_index > 0 && checked.tokens[token_index - 1].0 == TokenRole::Dot;
    if qualified {
        return false;
    }
    checked.imports.iter().any(|(import, item_span)| {
        let Some(spec) = &import.spec else {
            return false;
        };
        spec.items().any(|name| {
            let Some(alias) = name.alias else {
                return false;
            };
            if imported_function(checked, import, name.name.name.as_str()).as_ref() != Some(target)
            {
                return false;
            }
            let Some((original, visible)) =
                find_named_import_spans(&checked.doc.source, item_span, name)
            else {
                return false;
            };
            if span == original {
                return false;
            }
            span == visible
                || (span.start >= item_span.end
                    && checked.doc.source.get(span.start..span.end) == Some(alias.name.as_str()))
        })
    })
}

/// The checker may publish the complete callee path as well as its member.
/// Keep its checked identity, but edit only the authored identifier at the end
/// of that path. Generic arguments follow the path and are separate tokens.
fn occurrences(checked: &Checked, target: &Function) -> Result<Occurrences, RenameError> {
    let mut found = Occurrences::default();
    let output = checked.doc.type_output.as_ref().ok_or_else(|| {
        refused(
            &target.source,
            "checker did not publish declaration identities",
        )
    })?;
    for (key, resolution) in &output.resolutions {
        if key.module_idx != 0 || checked.function(*resolution) != Some(target) {
            continue;
        }
        let raw = OffsetSpan {
            start: key.start,
            end: key.end,
        };
        let span = reference_leaf(&checked.tokens, raw).ok_or_else(|| {
            refused(
                &target.source,
                "could not locate the authored token for a checked function reference",
            )
        })?;
        found.references.push(span);
        if checked.doc.source.get(span.start..span.end) == Some(target.name.as_str())
            && !alias_at(checked, target, span)
        {
            found.edits.push(RenameEdit {
                span,
                new_text: String::new(),
            });
        }
    }
    found.references.sort_by_key(|span| (span.start, span.end));
    found.references.dedup();
    for (import, span) in &checked.imports {
        let Some(spec) = &import.spec else {
            continue;
        };
        for name in spec.items() {
            if imported_function(checked, import, name.name.name.as_str()).as_ref() != Some(target)
            {
                continue;
            }
            let (span, _) =
                find_named_import_spans(&checked.doc.source, span, name).ok_or_else(|| {
                    refused(
                        &target.source,
                        "could not locate an imported function token",
                    )
                })?;
            found.edits.push(RenameEdit {
                span,
                new_text: String::new(),
            });
        }
    }
    Ok(found)
}

fn declaration_span(checked: &Checked, target: &Function) -> Option<OffsetSpan> {
    let output = checked.doc.type_output.as_ref()?;
    output.defs.declarations().find_map(|(_, id)| {
        let resolution = Resolution::Def(id);
        if checked.function(resolution) != Some(target) {
            return None;
        }
        hew_analysis::identity::declaration_name_span(
            &checked.doc.source,
            &checked.doc.parse_result,
            &hew_analysis::identity::declaration_target(output, resolution)?,
        )
    })
}

fn apply(source: &str, edits: &[RenameEdit]) -> String {
    let mut changed = source.to_string();
    for edit in edits.iter().rev() {
        changed.replace_range(edit.span.start..edit.span.end, &edit.new_text);
    }
    changed
}

fn translated(span: OffsetSpan, edits: &[RenameEdit]) -> OffsetSpan {
    let mut start = span.start;
    let mut end = span.end;
    for edit in edits {
        if edit.span.end <= span.start {
            start = start + edit.new_text.len() - (edit.span.end - edit.span.start);
            end = end + edit.new_text.len() - (edit.span.end - edit.span.start);
        } else if edit.span == span {
            end = start + edit.new_text.len();
        }
    }
    OffsetSpan { start, end }
}

fn selected(checked: &Checked, uri: &Uri, offset: usize) -> Option<Function> {
    let target = selected_import_function(checked, offset)
        .or_else(|| selected_function(uri, checked, offset))?;
    let (_, span) = hew_analysis::util::simple_word_at_offset(&checked.doc.source, offset)?;
    (!alias_at(checked, &target, span)).then_some(target)
}

fn query_source(snapshot: &HashMap<Uri, OpenDocument>, uri: &Uri) -> Option<Source> {
    let document = snapshot.get(uri)?;
    Some(Source {
        uri: uri.clone(),
        path: uri.to_checked_file_path().map_or_else(
            || PathBuf::from("./untitled.hew"),
            |path| physical_path(&path),
        ),
        text: document.source.clone(),
    })
}

/// Single-file targets and their peers use the same fresh authored text as
/// the project planner.
fn legacy_documents(snapshot: &HashMap<Uri, OpenDocument>) -> dashmap::DashMap<Uri, DocumentState> {
    snapshot
        .iter()
        .map(|(uri, document)| {
            (
                uri.clone(),
                DocumentState {
                    expanded_program: None,
                    source: document.source.clone(),
                    line_offsets: hew_analysis::util::compute_line_offsets(&document.source),
                    parse_result: hew_parser::parse(&document.source),
                    type_output: None,
                    dependency_uris: None,
                    diagnostics_by_uri: HashMap::new(),
                    cost_report: None,
                },
            )
        })
        .collect()
}

/// A checked local or parameter has no external consumers. An incomplete
/// exported/imported target must never fall through to declaration-only edits.
fn potential_external_target(checked: &Checked, offset: usize) -> bool {
    let Some((name, word)) = hew_analysis::util::simple_word_at_offset(&checked.doc.source, offset)
    else {
        return false;
    };
    // An explicit alias is its own local binding, including a self-alias whose
    // spelling happens to equal the imported function's name.
    if checked.imports.iter().any(|(import, item_span)| {
        let Some(spec) = &import.spec else {
            return false;
        };
        spec.items().any(|name| {
            name.alias.is_some()
                && find_named_import_spans(&checked.doc.source, item_span, name)
                    .is_some_and(|(_, visible)| visible.start <= offset && offset <= visible.end)
        })
    }) {
        return false;
    }
    if let Some(output) = &checked.doc.type_output {
        if resolution_for_token(output, word)
            .and_then(|(span, resolution)| {
                checked.function(resolution).and_then(|target| {
                    reference_leaf(&checked.tokens, span)
                        .map(|leaf| alias_at(checked, target, leaf))
                })
            })
            .unwrap_or(false)
        {
            return false;
        }
    }
    if checked.doc.type_output.as_ref().is_some_and(|output| {
        matches!(resolution_for_token(output, word), Some((span, Resolution::Local(_))) if span == word)
    }) {
        return false;
    }
    if hew_analysis::rename::is_local_non_function_reference(
        &checked.doc.source,
        &checked.doc.parse_result,
        offset,
    ) {
        return false;
    }
    // A parsed non-function declaration remains eligible for single-file
    // rename even when an unrelated import could not be resolved.
    if let Some(span) = hew_analysis::definition::find_definition(
        &checked.doc.source,
        &checked.doc.parse_result,
        &name,
    ) {
        if span.start <= offset
            && offset <= span.end
            && checked
                .doc
                .parse_result
                .program
                .items
                .iter()
                .any(|(item, item_span)| {
                    item_span.start <= span.start
                        && span.end <= item_span.end
                        && !matches!(item, Item::Function(function) if function.visibility.is_pub())
                })
        {
            return false;
        }
    }
    checked
        .doc
        .parse_result
        .program
        .items
        .iter()
        .any(|(item, _)| match item {
            Item::Function(function) => {
                function.visibility.is_pub() && function.name.name.as_str() == name
            }
            Item::Import(_) => {
                !checked.resolved
                    || checked.doc.type_output.is_none()
                    || checked.failure.is_some()
                    || !checked.imports_complete
            }
            _ => false,
        })
}

/// An exported declaration cannot fall back to a syntax-only edit if checking
/// failed to identify it. The parser owns its exact name-token span.
fn exported_declaration_at(checked: &Checked, offset: usize) -> bool {
    checked
        .doc
        .parse_result
        .program
        .items
        .iter()
        .any(|(item, _)| {
            let Item::Function(function) = item else {
                return false;
            };
            function.visibility.is_pub()
                && function.decl_span.start <= offset
                && offset <= function.decl_span.end
        })
}

pub(super) fn prepare(
    server: &HewLanguageServer,
    uri: &Uri,
    position: Position,
) -> Option<PrepareRenameResponse> {
    let open = server.open_documents.read().ok()?;
    let snapshot = open.clone();
    let generation = server.open_generation.load(Ordering::Acquire);
    drop(open);
    let (_, mut overlay) = source_snapshot(&snapshot).ok()?;
    let query = query_source(&snapshot, uri)?;
    overlay.insert(query.path.clone(), query.text.clone());
    let checked = check(
        &query,
        &overlay,
        &server.extra_pkg_paths,
        server
            .rename_analysis
            .lock()
            .ok()
            .as_deref()
            .and_then(Option::as_ref)
            .filter(|cached| cached.generation == generation),
    );
    let offset = super::position_to_offset(&query.text, &checked.doc.line_offsets, position);
    if selected(&checked, uri, offset).is_some() {
        uri.to_checked_file_path()?;
        return (|| {
            let (_, span) = hew_analysis::util::simple_word_at_offset(&query.text, offset)?;
            Some(PrepareRenameResponse::Range(offset_range_to_lsp(
                &query.text,
                &checked.doc.line_offsets,
                span.start,
                span.end,
            )))
        })();
    }
    if (!checked.resolved
        || checked.doc.type_output.is_none()
        || !checked.imports_complete
        || checked.failure.is_some()
        || uri.to_checked_file_path().is_none())
        && potential_external_target(&checked, offset)
    {
        return None;
    }
    if exported_declaration_at(&checked, offset) {
        return None;
    }
    super::navigation::build_prepare_rename_response(
        uri,
        &checked.doc,
        offset,
        &legacy_documents(&snapshot),
        &server.extra_pkg_paths,
    )
}

pub(super) async fn rename(
    server: &HewLanguageServer,
    uri: &Uri,
    position: Position,
    new_name: &str,
) -> Result<Option<WorkspaceEdit>, RenameError> {
    let analysis = server.checked(uri, super::Need::Now).await;
    let (snapshot, generation) = {
        let open = server.open_documents.read().map_err(|_| {
            refused(
                Path::new("workspace"),
                "open source snapshot is unavailable",
            )
        })?;
        (open.clone(), server.open_generation.load(Ordering::Acquire))
    };
    let roots = server
        .workspace_roots
        .read()
        .map(|roots| roots.clone())
        .ok();
    // A rename that concerns only the files it edits is planned and proved
    // here. One that must check other files crosses a worker handoff, with its
    // full physical snapshot fence.
    let project = match prepare_rename(
        &snapshot,
        uri,
        position,
        new_name,
        (
            &server.extra_pkg_paths,
            server
                .rename_analysis
                .lock()
                .ok()
                .as_deref()
                .and_then(Option::as_ref)
                .filter(|cached| cached.generation == generation),
        ),
        &server.workspace_index,
        roots.as_deref(),
    )? {
        None => return Ok(None),
        Some(PreparedRename::Unchanged(planned)) => {
            return complete_rename(server, &snapshot, *planned);
        }
        Some(PreparedRename::Legacy(proof)) if proof.is_small() => {
            let planned = proof.prove(roots, &server.extra_pkg_paths, &|| true)?;
            return complete_rename(server, &snapshot, planned);
        }
        Some(PreparedRename::Legacy(proof)) => RenameJob::Legacy(proof),
        Some(PreparedRename::Project(project)) => RenameJob::Project(project),
    };
    drop(analysis);
    let roots =
        roots.ok_or_else(|| refused(Path::new("workspace"), "workspace roots are unavailable"))?;
    // Preserve the request's authored text and position even if another job
    // occupies the worker. A queued request must not select a new declaration
    // at the same position after an intervening edit.
    let permit = std::sync::Arc::clone(&server.rename_jobs)
        .acquire_owned()
        .await
        .map_err(|_| refused(Path::new("workspace"), "rename analysis is unavailable"))?;
    if *server.open_documents.read().map_err(|_| {
        refused(
            Path::new("workspace"),
            "open source snapshot is unavailable",
        )
    })? != snapshot
    {
        return Err(refused(
            Path::new("workspace"),
            "open documents changed while rename was queued; retry the request",
        ));
    }
    let pkg_paths = server.extra_pkg_paths.clone();
    let worker_name = new_name.to_owned();
    // A changed snapshot or a cancelled request can never publish this plan.
    // The worker stops at its next source rather than finishing the analysis.
    // An editor event only prompts the comparison: opening and closing an
    // unrelated document leaves the snapshot, and so the plan, valid.
    let retired = RetireOnDrop(Arc::new(AtomicBool::new(false)));
    let request_live = Arc::clone(&retired.0);
    let open_generation = Arc::clone(&server.open_generation);
    let open_documents = Arc::clone(&server.open_documents);
    let planned_snapshot = snapshot.clone();
    let current = move || {
        !request_live.load(Ordering::Relaxed)
            && (open_generation.load(Ordering::Acquire) == generation
                || open_documents
                    .read()
                    .is_ok_and(|open| *open == planned_snapshot))
    };
    let planned = spawn_rename_job(permit, move || match project {
        RenameJob::Project(project) => {
            plan_project(*project, &worker_name, roots, &pkg_paths, &current)
        }
        RenameJob::Legacy(proof) => proof.prove(Some(roots), &pkg_paths, &current),
    })
    .await
    .map_err(|_| {
        refused(
            Path::new("workspace"),
            "rename analysis could not finish; retry the request",
        )
    })??;
    let _analysis = server.analysis_jobs.lock().await;
    complete_rename(server, &snapshot, planned)
}

fn complete_rename(
    server: &HewLanguageServer,
    snapshot: &HashMap<Uri, OpenDocument>,
    PlannedRename {
        mut edit,
        roots,
        path,
        physical_snapshot,
    }: PlannedRename,
) -> Result<Option<WorkspaceEdit>, RenameError> {
    let current = server
        .open_documents
        .read()
        .map_err(|_| refused(&path, "open source snapshot is unavailable"))?;
    if &*current != snapshot {
        return Err(refused(
            &path,
            "open documents changed during rename; retry the request",
        ));
    }
    let current_roots = roots
        .as_ref()
        .map(|_| {
            server
                .workspace_roots
                .read()
                .map_err(|_| refused(&path, "workspace roots are unavailable"))
        })
        .transpose()?;
    if let (Some(roots), Some(current_roots)) = (&roots, &current_roots) {
        if **current_roots != *roots {
            return Err(refused(
                &path,
                "workspace roots changed during rename; retry the request",
            ));
        }
    }
    // The worker's final check precedes an async handoff. Recheck physical
    // sources here while the editor and root snapshots remain read-locked;
    // a closed-file change during that handoff must never publish old ranges.
    if let Some(physical_snapshot) = physical_snapshot {
        if physical_snapshot
            .root_paths
            .iter()
            .map(|root| physical_path(root))
            .collect::<Vec<_>>()
            != physical_snapshot.roots
        {
            return Err(refused(
                &path,
                "workspace root identities changed during rename; retry the request",
            ));
        }
        let (open, _) = source_snapshot(snapshot)?;
        verify_source_snapshot(
            &path,
            &physical_snapshot.sources,
            &physical_snapshot.root_paths,
            &open,
        )?;
    }
    let document_changes = *server
        .rename_document_changes
        .read()
        .map_err(|_| refused(&path, "client edit capabilities are unavailable"))?;
    if document_changes {
        if let Some(edit) = edit.as_mut() {
            version_document_edits(edit, &current);
        }
    }
    Ok(edit)
}

/// Marks a rename request finished, whether it completed or was cancelled.
struct RetireOnDrop(Arc<AtomicBool>);

impl Drop for RetireOnDrop {
    fn drop(&mut self) {
        self.0.store(true, Ordering::Relaxed);
    }
}

fn spawn_rename_job<R: Send + 'static>(
    permit: tokio::sync::OwnedSemaphorePermit,
    work: impl FnOnce() -> R + Send + 'static,
) -> tokio::task::JoinHandle<R> {
    tokio::task::spawn_blocking(move || {
        // A cancelled request must not release the gate while its blocking
        // computation remains active. The owned permit travels with the job.
        let _permit = permit;
        work()
    })
}

struct PlannedRename {
    edit: Option<WorkspaceEdit>,
    roots: Option<Vec<PathBuf>>,
    path: PathBuf,
    physical_snapshot: Option<ProjectSnapshot>,
}

struct ProjectSnapshot {
    sources: BTreeMap<PathBuf, Source>,
    roots: Vec<PathBuf>,
    root_paths: Vec<PathBuf>,
}

struct ProjectPlan {
    edit: Option<WorkspaceEdit>,
    snapshot: Option<ProjectSnapshot>,
}

enum PreparedRename {
    Project(Box<ProjectRenameInputs>),
    /// An editor-level plan, with what the proof of its edits reads.
    Legacy(Box<proof::Proof>),
    /// An editor-level plan without edits.
    Unchanged(Box<PlannedRename>),
}

/// The part of a rename that analyzes other files, on a worker.
enum RenameJob {
    Project(Box<ProjectRenameInputs>),
    Legacy(Box<proof::Proof>),
}

struct ProjectRenameInputs {
    checkpoint: Option<hew_compile::SourceAnalysisBatch>,
    query: Source,
    target: Function,
    open: BTreeMap<PathBuf, Source>,
    overlay: hew_compile::SourceSet,
}

fn prepare_rename(
    snapshot: &HashMap<Uri, OpenDocument>,
    uri: &Uri,
    position: Position,
    new_name: &str,
    (pkg_paths, editor): (&[PathBuf], Option<&EditorCheck>),
    workspace_index: &super::workspace_index::WorkspaceIndex,
    roots: Option<&[PathBuf]>,
) -> Result<Option<PreparedRename>, RenameError> {
    let (mut open, mut overlay) = source_snapshot(snapshot)?;
    let Some(query) = query_source(snapshot, uri) else {
        return Ok(None);
    };
    let path = query.path.clone();
    overlay.insert(path.clone(), query.text.clone());
    if uri.to_checked_file_path().is_some() {
        open.insert(path.clone(), query.clone());
    }
    let checked = check(&query, &overlay, pkg_paths, editor);
    let offset = super::position_to_offset(&query.text, &checked.doc.line_offsets, position);
    if (!checked.resolved
        || checked.doc.type_output.is_none()
        || !checked.imports_complete
        || checked.failure.is_some()
        || uri.to_checked_file_path().is_none())
        && potential_external_target(&checked, offset)
    {
        return Err(refused(
            &path,
            format!(
                "cannot prove rename target identity: {}",
                checked.failure.as_deref().unwrap_or("incomplete checking")
            ),
        ));
    }
    if declares_main(&checked, offset) {
        return Err(refused(
            &path,
            "a program starts at its `main`, so `main` cannot have another name",
        ));
    }
    if let Some(name) = linked_symbol(&checked, offset) {
        return Err(refused(
            &path,
            format!(
                "the linker looks up `{name}`, so it keeps its name; to call it by another, declare \
                 it with `#[extern_symbol({name})]`"
            ),
        ));
    }
    let prepared = if let Some(target) = selected(&checked, uri, offset) {
        PreparedRename::Project(Box::new(ProjectRenameInputs {
            checkpoint: checked.checkpoint,
            query,
            target,
            open,
            overlay,
        }))
    } else {
        if exported_declaration_at(&checked, offset) {
            return Err(refused(
                &path,
                "cannot prove exported function declaration identity",
            ));
        }
        let edit = super::navigation::plan_workspace_rename(
            uri,
            &checked.doc,
            offset,
            new_name,
            &legacy_documents(snapshot),
            workspace_index,
        )?;
        if edit.is_none() {
            if let Some(name) = name_at(&checked, offset).filter(|name| name != new_name) {
                return Err(refused(
                    &path,
                    format!("`{name}` cannot be renamed from here"),
                ));
            }
        }
        let planned = PlannedRename {
            edit,
            roots: None,
            path,
            physical_snapshot: None,
        };
        match proof::prepare(planned, &query, checked, offset, new_name, snapshot, roots)? {
            Ok(proof) => PreparedRename::Legacy(Box::new(proof)),
            Err(planned) => PreparedRename::Unchanged(Box::new(planned)),
        }
    };
    Ok(Some(prepared))
}

/// The identifier at `offset`.
fn name_at(checked: &Checked, offset: usize) -> Option<String> {
    let source = &checked.doc.source;
    let (name, token) = hew_analysis::util::simple_word_at_offset(source, offset)?;
    checked
        .tokens
        .iter()
        .any(|(role, span)| *role == TokenRole::Identifier && *span == token)
        .then_some(name)
}

/// The `extern` function that `offset` names, unless an attribute gives its
/// symbol separately.
fn linked_symbol(checked: &Checked, offset: usize) -> Option<String> {
    let output = checked.doc.type_output.as_ref()?;
    let doc = &checked.doc;
    let (_, resolution) =
        hew_analysis::identity::resolution_at(output, 0, offset).or_else(|| {
            hew_analysis::identity::declaration_at(output, &doc.source, &doc.parse_result, offset)
        })?;
    let Resolution::Def(id) = resolution else {
        return None;
    };
    if output.defs.kind(id) != hew_types::DeclarationKind::ExternFunction {
        return None;
    }
    let (name, _) = hew_analysis::util::simple_word_at_offset(&doc.source, offset)?;
    let renamed_symbol = doc.parse_result.program.items.iter().any(|(item, _)| {
        matches!(item, Item::ExternBlock(block)
        if block.functions.iter().any(|function| {
            function.name.name.as_str() == name
                && function
                    .attributes
                    .iter()
                    .any(|attribute| attribute.name == "extern_symbol")
        }))
    });
    (!renamed_symbol).then_some(name)
}

/// Whether the name at `offset` stands for a function `main`.
fn declares_main(checked: &Checked, offset: usize) -> bool {
    let Some(output) = &checked.doc.type_output else {
        return false;
    };
    let source = &checked.doc.source;
    hew_analysis::util::simple_word_at_offset(source, offset)
        .filter(|(name, _)| name == "main")
        .and_then(|(_, token)| {
            hew_analysis::identity::resolution_at(output, 0, offset)
                .filter(|(span, _)| *span == token)
                .or_else(|| {
                    hew_analysis::identity::declaration_at(
                        output,
                        source,
                        &checked.doc.parse_result,
                        offset,
                    )
                })
        })
        .is_some_and(|(_, resolution)| {
            matches!(resolution, Resolution::Def(id)
                if output.defs.kind(id) == hew_types::DeclarationKind::Function)
        })
}

fn plan_project(
    inputs: ProjectRenameInputs,
    new_name: &str,
    roots: Vec<PathBuf>,
    pkg_paths: &[PathBuf],
    current: &(dyn Fn() -> bool + Sync),
) -> Result<PlannedRename, RenameError> {
    let path = inputs.query.path.clone();
    let planned = plan(inputs, new_name, &roots, pkg_paths, current)?;
    Ok(PlannedRename {
        edit: planned.edit,
        roots: Some(roots),
        path,
        physical_snapshot: planned.snapshot,
    })
}

#[cfg(test)]
fn rename_snapshot(
    snapshot: &HashMap<Uri, OpenDocument>,
    uri: &Uri,
    position: Position,
    new_name: &str,
    roots: Option<Vec<PathBuf>>,
    pkg_paths: &[PathBuf],
) -> Result<Option<PlannedRename>, RenameError> {
    let workspace_index =
        super::workspace_index::WorkspaceIndex::with_pkg_paths(pkg_paths.to_vec());
    if let Some(roots) = &roots {
        workspace_index.set_roots(roots);
    }
    match prepare_rename(
        snapshot,
        uri,
        position,
        new_name,
        (pkg_paths, None),
        &workspace_index,
        roots.as_deref(),
    )? {
        Some(PreparedRename::Project(project)) => {
            let roots = roots
                .ok_or_else(|| refused(&project.query.path, "workspace roots are unavailable"))?;
            plan_project(*project, new_name, roots, pkg_paths, &|| true).map(Some)
        }
        Some(PreparedRename::Legacy(proof)) => proof.prove(roots, pkg_paths, &|| true).map(Some),
        Some(PreparedRename::Unchanged(planned)) => Ok(Some(*planned)),
        None => Ok(None),
    }
}

/// Preserve client versions while ordering the returned document edits.
fn version_document_edits(edit: &mut WorkspaceEdit, open: &HashMap<Uri, OpenDocument>) {
    let Some(changes) = edit.changes.take() else {
        return;
    };
    let mut changes: Vec<_> = changes.into_iter().collect();
    changes.sort_by(|(left, _), (right, _)| left.as_str().cmp(right.as_str()));
    edit.document_changes = Some(DocumentChanges::Edits(
        changes
            .into_iter()
            .map(|(uri, edits)| {
                let version = open.get(&uri).map(|document| document.version);
                TextDocumentEdit {
                    text_document: OptionalVersionedTextDocumentIdentifier { uri, version },
                    edits: edits.into_iter().map(OneOf::Left).collect(),
                }
            })
            .collect(),
    ));
}

#[expect(
    clippy::too_many_lines,
    reason = "atomic discover, plan and verify phases remain one transaction"
)]
fn plan(
    ProjectRenameInputs {
        checkpoint,
        query,
        target,
        open,
        mut overlay,
    }: ProjectRenameInputs,
    new_name: &str,
    workspace_roots: &[PathBuf],
    pkg_paths: &[PathBuf],
    current: &(dyn Fn() -> bool + Sync),
) -> Result<ProjectPlan, RenameError> {
    hew_analysis::rename::validate_new_name(new_name)?;
    let (query, target, open) = (&query, &target, &open);
    if target.name == new_name {
        return Ok(ProjectPlan {
            edit: None,
            snapshot: None,
        });
    }
    let mut root_paths = workspace_roots.to_vec();
    if root_paths.is_empty() {
        if let Some(root) = super::workspace::find_workspace_root_for_uri(&query.uri) {
            root_paths.push(root);
        }
    }
    let roots: Vec<_> = root_paths.iter().map(|root| physical_path(root)).collect();
    if !within(&query.path, &roots) || !within(&target.source, &roots) {
        return Err(refused(&target.source, "exported function rename requires its declaration and request inside configured workspace roots"));
    }
    let sources = project_sources(&root_paths, open, &mut overlay)?;
    // Dependency checkpoints belong to this exact original source snapshot.
    // Real roots still resolve independently and keep their physical facts.
    let originals: Vec<_> = sources.values().collect();
    let mut changes: BTreeMap<PathBuf, Occurrences> = BTreeMap::new();
    let names = proof::Names {
        old: target.name.clone(),
        new: new_name.to_string(),
    };
    let mut sighted = BTreeMap::new();
    let mut proved_edits = proof::Edits::default();
    let mut definition = None;
    proof::check_files(
        &originals,
        &overlay,
        pkg_paths,
        checkpoint.as_ref(),
        current,
        |path, checked| {
            if !checked.resolved {
                return Err(refused(
                    path,
                    format!(
                        "cannot prove rename completeness: {}",
                        checked
                            .failure
                            .as_deref()
                            .unwrap_or("incomplete import resolution")
                    ),
                ));
            }
            let relevant = path == target.source
                || checked
                    .dependencies
                    .iter()
                    .any(|path| path == &target.source);
            if !relevant {
                return Ok(());
            }
            if let Some(failure) = &checked.failure {
                return Err(refused(
                    path,
                    format!("cannot prove rename completeness in a function consumer: {failure}"),
                ));
            }
            if !checked.imports_complete {
                return Err(refused(path, "cannot prove rename completeness: resolved import source provenance is unavailable"));
            }
            let mut found = occurrences(checked, target)?;
            if path == target.source {
                let span = declaration_span(checked, target).ok_or_else(|| {
                    refused(
                        path,
                        "selected declaration no longer matches checked source",
                    )
                })?;
                found.edits.push(RenameEdit {
                    span,
                    new_text: String::new(),
                });
                definition = Some(span);
            }
            for edit in &mut found.edits {
                edit.new_text = new_name.to_string();
            }
            super::navigation::sort_and_dedup_rename_edits(&mut found.edits);
            proved_edits.insert(path.to_path_buf(), found.edits.clone());
            if names.occur_in(&checked.doc.source) {
                let sightings = proof::sightings(path, checked, &overlay, &names)?;
                sightings.refuse_unexplained(path, &names, None, &proved_edits)?;
                sighted.insert(path.to_path_buf(), sightings);
            }
            if !found.edits.is_empty() || !found.references.is_empty() {
                changes.insert(path.to_path_buf(), found);
            }
            Ok(())
        },
    )?;
    let definition = definition.ok_or_else(|| {
        refused(
            &target.source,
            "function declaration is outside the editable project",
        )
    })?;
    let mut proposed = sources.clone();
    for (path, found) in &changes {
        let source = proposed
            .get_mut(path)
            .expect("edits belong to discovered sources");
        source.text = apply(&source.text, &found.edits);
        // Missing leaves reached through a symlink cannot canonicalize in the
        // resolver. Keep its original URI lookup coherent with the physical key.
        if let Some(original) = source.uri.to_checked_file_path() {
            overlay.insert(original.into_owned(), source.text.clone());
        }
        overlay.insert(path.clone(), source.text.clone());
    }
    // Only unchanged dependency closures can match after re-resolution.
    let mut proposed_batch = Checks::new(&overlay, pkg_paths, checkpoint.as_ref());
    let new_definition = translated(definition, &changes[&target.source].edits);
    let defining_source = &proposed[&target.source];
    let checked_definition = proposed_batch.check(defining_source);
    if let Some(failure) = &checked_definition.failure {
        return Err(refused(
            &target.source,
            format!("rename would introduce a conflict: {failure}"),
        ));
    }
    let new_target = selected_function(
        &defining_source.uri,
        &checked_definition,
        new_definition.start,
    )
    .ok_or_else(|| {
        refused(
            &target.source,
            "renamed function has no checked declaration identity",
        )
    })?;
    verify_references(
        &target.source,
        &checked_definition,
        &changes[&target.source],
        &new_target,
    )?;
    let prove = |path: &Path, checked: &Checked| match sighted.get(path) {
        Some(before) => before.verify(path, checked, &overlay, &names, &proved_edits),
        None => Ok(()),
    };
    prove(&target.source, &checked_definition)?;
    let consumers: Vec<_> = sighted
        .keys()
        .filter(|path| !changes.contains_key(*path))
        .chain(changes.keys())
        .filter(|path| **path != target.source)
        .map(|path| &proposed[path])
        .collect();
    proof::check_files(
        &consumers,
        &overlay,
        pkg_paths,
        Some(&proposed_batch.batch),
        current,
        |path, checked| {
            if let Some(failure) = &checked.failure {
                return Err(refused(
                    path,
                    format!("rename would introduce a conflict: {failure}"),
                ));
            }
            verify_references(
                path,
                checked,
                changes.get(path).unwrap_or(&Occurrences::default()),
                &new_target,
            )?;
            prove(path, checked)
        },
    )?;
    // A changed or newly created closed consumer invalidates the proof too,
    // even when the first snapshot contained no references in that file.
    verify_source_snapshot(&query.path, &sources, &root_paths, open)?;
    let mut lsp_changes = HashMap::new();
    for (path, found) in changes {
        if found.edits.is_empty() {
            continue;
        }
        let source = &sources[&path];
        let offsets = hew_analysis::util::compute_line_offsets(&source.text);
        let edits = found
            .edits
            .into_iter()
            .map(|edit| tower_lsp_server::ls_types::TextEdit {
                range: offset_range_to_lsp(&source.text, &offsets, edit.span.start, edit.span.end),
                new_text: edit.new_text,
            })
            .collect();
        lsp_changes.insert(source.uri.clone(), edits);
    }
    Ok(ProjectPlan {
        edit: Some(WorkspaceEdit {
            changes: Some(lsp_changes),
            ..Default::default()
        }),
        snapshot: Some(ProjectSnapshot {
            sources,
            roots,
            root_paths,
        }),
    })
}

fn verify_source_snapshot(
    query: &Path,
    sources: &BTreeMap<PathBuf, Source>,
    root_paths: &[PathBuf],
    open: &BTreeMap<PathBuf, Source>,
) -> Result<(), RenameError> {
    for (path, source) in sources {
        let Some(uri_path) = source.uri.to_checked_file_path() else {
            return Err(refused(path, "project source has no physical file URI"));
        };
        let current = resolved_physical_path(&uri_path)
            .map_err(|error| RenameError::from((uri_path.into_owned(), error)))?;
        if &current != path {
            return Err(refused(
                path,
                "project source identity changed during rename; retry the request",
            ));
        }
    }
    let current = project_sources(root_paths, open, &mut hew_compile::SourceSet::new())?;
    if current.len() != sources.len()
        || current.iter().any(|(path, source)| {
            sources
                .get(path)
                .is_none_or(|original| source.text != original.text || source.uri != original.uri)
        })
    {
        return Err(refused(
            query,
            "project sources changed during rename; retry the request",
        ));
    }
    Ok(())
}

fn verify_references(
    path: &Path,
    checked: &Checked,
    found: &Occurrences,
    target: &Function,
) -> Result<(), RenameError> {
    let output = checked.doc.type_output.as_ref().ok_or_else(|| {
        refused(
            path,
            "renamed consumer has no checked declaration identities",
        )
    })?;
    for original in &found.references {
        let span = translated(*original, &found.edits);
        let resolved = resolution_for_token(output, span)
            .and_then(|(_, resolution)| checked.function(resolution));
        if resolved != Some(target) {
            return Err(refused(
                path,
                "rename would capture a function reference with another binding",
            ));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    async fn assert_pending<F: std::future::Future>(mut future: std::pin::Pin<&mut F>) {
        std::future::poll_fn(|context| {
            assert!(future.as_mut().poll(context).is_pending());
            std::task::Poll::Ready(())
        })
        .await;
    }

    #[tokio::test(flavor = "current_thread")]
    async fn cancelled_rename_retains_worker_slot_until_computation_finishes() {
        let jobs = std::sync::Arc::new(tokio::sync::Semaphore::new(1));
        let permit = std::sync::Arc::clone(&jobs).acquire_owned().await.unwrap();
        let (started_sender, started) = tokio::sync::oneshot::channel();
        let (release_sender, release) = std::sync::mpsc::channel();
        let computation = spawn_rename_job(permit, move || {
            let _ = started_sender.send(());
            let _ = release.recv();
        });
        started.await.unwrap();
        let request = tokio::spawn(computation);
        request.abort();
        assert!(request.await.unwrap_err().is_cancelled());
        let mut next = Box::pin(std::sync::Arc::clone(&jobs).acquire_owned());
        assert_pending(next.as_mut()).await;
        assert_eq!(jobs.available_permits(), 0);
        release_sender.send(()).unwrap();
        let next = next.await.unwrap();
        assert_eq!(jobs.available_permits(), 0);
        drop(next);
        assert_eq!(jobs.available_permits(), 1);
    }

    #[tokio::test(flavor = "current_thread")]
    async fn rename_survives_editor_events_that_leave_its_snapshot_unchanged() {
        let original = "pub fn greet() -> i32 { 7 }\n";
        let project = Project::new(&[
            ("greeting.hew", original),
            (
                "consumer.hew",
                "import greeting;\npub fn value() -> i32 { greeting.greet() }\n",
            ),
        ]);
        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let uri = Uri::from_checked_file_path(project.0.join("greeting.hew")).unwrap();
        server.open_documents.write().unwrap().insert(
            uri.clone(),
            OpenDocument {
                source: original.into(),
                version: 1,
            },
        );
        *server.workspace_roots.write().unwrap() = vec![project.0.clone()];
        let occupied = std::sync::Arc::clone(&server.rename_jobs)
            .acquire_owned()
            .await
            .unwrap();
        let mut queued = Box::pin(rename(server, &uri, Position::new(0, 8), "salute"));
        assert_pending(queued.as_mut()).await;
        // An unrelated document opened and closed again.
        server.advance_open_generation();
        server.advance_open_generation();
        drop(occupied);
        let edit = queued.await.unwrap().unwrap();
        assert_eq!(edit.changes.unwrap().len(), 2);
    }

    #[tokio::test(flavor = "current_thread")]
    async fn queued_rename_refuses_changed_text_and_fresh_retry_preserves_version() {
        let original = "pub fn greet() -> i32 { 7 }\n";
        let project = Project::new(&[
            ("greeting.hew", original),
            (
                "consumer.hew",
                "import greeting;\npub fn value() -> i32 { greeting.greet() }\n",
            ),
        ]);
        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let uri = Uri::from_checked_file_path(project.0.join("greeting.hew")).unwrap();
        server.open_documents.write().unwrap().insert(
            uri.clone(),
            OpenDocument {
                source: original.into(),
                version: 1,
            },
        );
        *server.workspace_roots.write().unwrap() = vec![project.0.clone()];
        *server.rename_document_changes.write().unwrap() = true;
        let occupied = std::sync::Arc::clone(&server.rename_jobs)
            .acquire_owned()
            .await
            .unwrap();
        let mut queued = Box::pin(rename(server, &uri, Position::new(0, 8), "salute"));
        assert_pending(queued.as_mut()).await;
        server.open_documents.write().unwrap().insert(
            uri.clone(),
            OpenDocument {
                source: format!("pub fn other() -> i32 {{ 9 }}\n{original}"),
                version: 2,
            },
        );
        drop(occupied);
        let error = queued.await.unwrap_err();
        assert!(
            matches!(error, RenameError::Io { message, .. } if message.contains("while rename was queued"))
        );
        let edit = rename(server, &uri, Position::new(1, 8), "salute")
            .await
            .unwrap()
            .unwrap();
        let Some(DocumentChanges::Edits(edits)) = edit.document_changes else {
            panic!("versioned edits required");
        };
        assert_eq!(edits.len(), 2);
        let defining = edits
            .iter()
            .find(|edit| edit.text_document.uri == uri)
            .unwrap();
        assert_eq!(defining.text_document.version, Some(2));
        assert_eq!(defining.edits.len(), 1);
        let OneOf::Left(edit) = &defining.edits[0] else {
            panic!("plain text edit required");
        };
        assert_eq!(edit.range.start.line, 1);
        assert_eq!(edit.new_text, "salute");
        assert_eq!(
            std::fs::read_to_string(project.0.join("greeting.hew")).unwrap(),
            original
        );
    }

    #[tokio::test(flavor = "current_thread")]
    async fn rename_refuses_workspace_root_changes_while_waiting_for_worker() {
        let original = "pub fn greet() -> i32 { 7 }\n";
        let project = Project::new(&[("greeting.hew", original)]);
        let other = Project::new(&[("unrelated.hew", "fn main() {}\n")]);
        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let uri = Uri::from_checked_file_path(project.0.join("greeting.hew")).unwrap();
        server.open_documents.write().unwrap().insert(
            uri.clone(),
            OpenDocument {
                source: original.into(),
                version: 1,
            },
        );
        *server.workspace_roots.write().unwrap() = vec![project.0.clone()];
        let occupied = std::sync::Arc::clone(&server.rename_jobs)
            .acquire_owned()
            .await
            .unwrap();
        let mut queued = Box::pin(rename(server, &uri, Position::new(0, 8), "salute"));
        assert_pending(queued.as_mut()).await;
        *server.workspace_roots.write().unwrap() = vec![other.0.clone()];
        drop(occupied);
        let error = queued.await.unwrap_err();
        assert!(
            matches!(error, RenameError::Io { message, .. } if message.contains("workspace roots changed during rename"))
        );
        assert_eq!(
            std::fs::read_to_string(project.0.join("greeting.hew")).unwrap(),
            original
        );
    }

    #[test]
    fn final_snapshot_refuses_changed_added_and_removed_closed_sources() {
        let project = Project::new(&[
            ("greeting.hew", "pub fn greet() -> i32 { 7 }\n"),
            (
                "consumer.hew",
                "import greeting;\npub fn value() -> i32 { greeting.greet() }\n",
            ),
        ]);
        let roots = std::slice::from_ref(&project.0);
        let open = BTreeMap::new();
        let capture = || project_sources(roots, &open, &mut hew_compile::SourceSet::new()).unwrap();
        let query = project.0.join("greeting.hew");
        let mut sources = capture();
        assert!(verify_source_snapshot(&query, &sources, roots, &open).is_ok());
        std::fs::write(
            project.0.join("consumer.hew"),
            "// 🍁 shifted bytes\nimport greeting;\npub fn value() -> i32 { greeting.greet() }\n",
        )
        .unwrap();
        let error = verify_source_snapshot(&query, &sources, roots, &open).unwrap_err();
        assert!(
            matches!(error, RenameError::Io { message, .. } if message.contains("project sources changed during rename"))
        );
        sources = capture();
        std::fs::write(
            project.0.join("new_consumer.hew"),
            "import greeting;\npub fn another() -> i32 { greeting.greet() }\n",
        )
        .unwrap();
        let error = verify_source_snapshot(&query, &sources, roots, &open).unwrap_err();
        assert!(
            matches!(error, RenameError::Io { message, .. } if message.contains("project sources changed during rename"))
        );
        sources = capture();
        std::fs::remove_file(project.0.join("consumer.hew")).unwrap();
        let error = verify_source_snapshot(&query, &sources, roots, &open).unwrap_err();
        assert!(
            matches!(error, RenameError::Io { message, .. } if message.contains("project sources changed during rename"))
        );
    }

    #[test]
    fn publication_refuses_closed_source_changes_after_worker_completion() {
        let original = "pub fn greet() -> i32 { 7 }\n";
        for change in ["changed", "added", "removed"] {
            let project = Project::new(&[
                ("greeting.hew", original),
                (
                    "consumer.hew",
                    "import greeting;\npub fn value() -> i32 { greeting.greet() }\n",
                ),
            ]);
            let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
            let server = service.inner();
            let uri = Uri::from_checked_file_path(project.0.join("greeting.hew")).unwrap();
            server.open_documents.write().unwrap().insert(
                uri.clone(),
                OpenDocument {
                    source: original.into(),
                    version: 1,
                },
            );
            *server.workspace_roots.write().unwrap() = vec![project.0.clone()];
            let snapshot = server.open_documents.read().unwrap().clone();
            let completed_worker = rename_snapshot(
                &snapshot,
                &uri,
                Position::new(0, 8),
                "salute",
                Some(vec![project.0.clone()]),
                &[],
            )
            .unwrap()
            .unwrap();
            assert!(completed_worker.edit.as_ref().is_some_and(|edit| !edit
                .changes
                .as_ref()
                .unwrap()
                .is_empty()));
            match change {
                "changed" => std::fs::write(
                    project.0.join("consumer.hew"),
                    "// 🍁 new line after proof\nimport greeting;\npub fn value() -> i32 { greeting.greet() }\n",
                ).unwrap(),
                "added" => std::fs::write(
                    project.0.join("new_consumer.hew"),
                    "import greeting;\npub fn another() -> i32 { greeting.greet() }\n",
                ).unwrap(),
                "removed" => std::fs::remove_file(project.0.join("consumer.hew")).unwrap(),
                _ => unreachable!(),
            }
            let error = complete_rename(server, &snapshot, completed_worker).unwrap_err();
            assert!(
                matches!(error, RenameError::Io { message, .. } if message.contains("project sources changed during rename")),
                "{change}"
            );
            assert_eq!(
                std::fs::read_to_string(project.0.join("greeting.hew")).unwrap(),
                original
            );
        }
    }

    #[cfg(unix)]
    #[test]
    fn publication_refuses_retargeted_open_uri_with_equal_disk_text() {
        let original = "pub fn greet() -> i32 { 7 }\n";
        let project = Project::new(&[
            ("greeting.hew", original),
            (
                "consumer.hew",
                "import greeting;\npub fn value() -> i32 { greeting.greet() }\n",
            ),
        ]);
        let outside = Project::new(&[("greeting.hew", original)]);
        let alias = project.0.join("alias.hew");
        std::os::unix::fs::symlink(project.0.join("greeting.hew"), &alias).unwrap();
        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let uri = Uri::from_checked_file_path(&alias).unwrap();
        server.open_documents.write().unwrap().insert(
            uri.clone(),
            OpenDocument {
                source: original.into(),
                version: 1,
            },
        );
        *server.workspace_roots.write().unwrap() = vec![project.0.clone()];
        let snapshot = server.open_documents.read().unwrap().clone();
        let completed_worker = rename_snapshot(
            &snapshot,
            &uri,
            Position::new(0, 8),
            "salute",
            Some(vec![project.0.clone()]),
            &[],
        )
        .unwrap()
        .unwrap();
        std::fs::remove_file(&alias).unwrap();
        std::os::unix::fs::symlink(outside.0.join("greeting.hew"), &alias).unwrap();
        let error = complete_rename(server, &snapshot, completed_worker).unwrap_err();
        assert!(
            matches!(error, RenameError::Io { message, .. } if message.contains("source identity changed during rename"))
        );
        assert_eq!(
            std::fs::read_to_string(project.0.join("greeting.hew")).unwrap(),
            original
        );
        assert_eq!(
            std::fs::read_to_string(outside.0.join("greeting.hew")).unwrap(),
            original
        );
    }

    #[cfg(unix)]
    #[test]
    fn publication_refuses_retargeted_root_with_equal_disk_text() {
        let original = "pub fn greet() -> i32 { 7 }\n";
        let project = Project::new(&[("greeting.hew", original)]);
        let outside = Project::new(&[("greeting.hew", original)]);
        let holder = Project::new(&[("holder.hew", "fn main() {}\n")]);
        let root_alias = holder.0.join("root");
        std::os::unix::fs::symlink(&project.0, &root_alias).unwrap();
        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let uri = Uri::from_checked_file_path(project.0.join("greeting.hew")).unwrap();
        server.open_documents.write().unwrap().insert(
            uri.clone(),
            OpenDocument {
                source: original.into(),
                version: 1,
            },
        );
        *server.workspace_roots.write().unwrap() = vec![root_alias.clone()];
        let snapshot = server.open_documents.read().unwrap().clone();
        let completed_worker = rename_snapshot(
            &snapshot,
            &uri,
            Position::new(0, 8),
            "salute",
            Some(vec![root_alias.clone()]),
            &[],
        )
        .unwrap()
        .unwrap();
        std::fs::remove_file(&root_alias).unwrap();
        std::os::unix::fs::symlink(&outside.0, &root_alias).unwrap();
        let error = complete_rename(server, &snapshot, completed_worker).unwrap_err();
        assert!(
            matches!(error, RenameError::Io { message, .. } if message.contains("root identities changed during rename"))
        );
        assert_eq!(
            std::fs::read_to_string(project.0.join("greeting.hew")).unwrap(),
            original
        );
        assert_eq!(
            std::fs::read_to_string(outside.0.join("greeting.hew")).unwrap(),
            original
        );
    }

    #[tokio::test(flavor = "current_thread")]
    async fn legacy_imported_type_rename_stays_synchronous_and_reads_current_disk() {
        let consumer = "import model.{ Thing };\nfn main() {}\n";
        let model = "// 🍁 moved before request\npub type Thing { value: i32; }\n";
        let project = Project::new(&[
            ("model.hew", "pub type Thing { value: i32; }\n"),
            ("consumer.hew", consumer),
        ]);
        let (service, _socket) = tower_lsp_server::LspService::new(HewLanguageServer::new);
        let server = service.inner();
        let uri = Uri::from_checked_file_path(project.0.join("consumer.hew")).unwrap();
        let model_uri = Uri::from_checked_file_path(project.0.join("model.hew")).unwrap();
        server.open_documents.write().unwrap().insert(
            uri.clone(),
            OpenDocument {
                source: consumer.into(),
                version: 1,
            },
        );
        *server.workspace_roots.write().unwrap() = vec![project.0.clone()];
        *server.rename_document_changes.write().unwrap() = true;
        let occupied = std::sync::Arc::clone(&server.rename_jobs)
            .acquire_owned()
            .await
            .unwrap();
        std::fs::write(project.0.join("model.hew"), model).unwrap();
        let character = u32::try_from(consumer.find("Thing").unwrap()).unwrap();
        let mut request = Box::pin(rename(server, &uri, Position::new(0, character), "Renamed"));
        let edit = std::future::poll_fn(|context| {
            match std::future::Future::poll(request.as_mut(), context) {
                std::task::Poll::Ready(result) => std::task::Poll::Ready(result),
                std::task::Poll::Pending => {
                    panic!("legacy planning must finish without an async handoff")
                }
            }
        })
        .await
        .unwrap()
        .unwrap();
        let Some(DocumentChanges::Edits(edits)) = edit.document_changes else {
            panic!("versioned edits required");
        };
        assert_eq!(edits.len(), 2);
        let closed = edits
            .iter()
            .find(|edit| edit.text_document.uri == model_uri)
            .unwrap();
        assert_eq!(closed.text_document.version, None);
        assert_eq!(closed.edits.len(), 1);
        let OneOf::Left(edit) = &closed.edits[0] else {
            panic!("plain text edit required");
        };
        assert_eq!(edit.range.start.line, 1);
        assert_eq!(edit.new_text, "Renamed");
        let opened = edits
            .iter()
            .find(|edit| edit.text_document.uri == uri)
            .unwrap();
        assert_eq!(opened.text_document.version, Some(1));
        assert_eq!(
            std::fs::read_to_string(project.0.join("model.hew")).unwrap(),
            model
        );
        assert_eq!(server.rename_jobs.available_permits(), 0);
        drop(occupied);
    }

    struct Project(PathBuf);
    #[test]
    fn editor_rename_reuses_checked_facts_until_a_disk_input_changes() {
        let project = Project::new(&[("freight_units.hew", "pub fn factor() -> i64 { 2 }")]);
        let path = physical_path(&project.0).join("charge.hew");
        let source = Source {
            uri: Uri::from_checked_file_path(&path).unwrap(),
            path,
            text: "import freight_units; fn cost() -> i64 { freight_units.factor() }".into(),
        };
        let label = source.path.display().to_string();
        let mut overlay = hew_compile::SourceSet::new();
        overlay.insert(source.path.clone(), source.text.clone());
        let options = frontend_options(&overlay, &[]);
        let mut batch = hew_compile::SourceAnalysisBatch::new(options.clone());
        let state = batch.run_source_frontend(&source.text, &label);
        let cache = EditorCheck::capture(&state, batch, 1).unwrap();
        let reused = cache.reuse(&source, &options, &label).expect("same inputs");
        let edited = source.text.replace("cost", "price");
        overlay.insert(source.path.clone(), edited.clone());
        let mut proof = reused.checkpoint.unwrap().for_edits(overlay);
        let result = proof.run_source_frontend(&edited, &label);
        assert!(result.stopped.is_none(), "{:?}", result.diagnostics);
        assert_eq!(proof.dependency_cache_hits(), 1);

        std::fs::write(
            project.0.join("freight_units.hew"),
            "pub fn factor() -> bool { true }",
        )
        .unwrap();
        assert!(cache.reuse(&source, &options, &label).is_none());
        assert!(proof.run_source_frontend(&edited, &label).stopped.is_some());
    }

    impl Project {
        fn new(files: &[(&str, &str)]) -> Self {
            Self(crate::server::analysis::tests::make_temp_workspace_dir(
                files,
            ))
        }

        fn rename(&self, file: &str, new_name: &str) -> Result<Option<WorkspaceEdit>, RenameError> {
            self.rename_while(file, new_name, &|| true)
        }

        fn rename_while(
            &self,
            file: &str,
            new_name: &str,
            current: &(dyn Fn() -> bool + Sync),
        ) -> Result<Option<WorkspaceEdit>, RenameError> {
            // The editor names the file through the root it opened; the
            // physical path is only the source's identity.
            let spelled = self.0.join(file);
            let path = physical_path(&spelled);
            let source = Source {
                uri: Uri::from_checked_file_path(&spelled).unwrap(),
                text: std::fs::read_to_string(&path).unwrap(),
                path: path.clone(),
            };
            let mut overlay = hew_compile::SourceSet::new();
            overlay.insert(path.clone(), source.text.clone());
            let checked = check(&source, &overlay, &[], None);
            let offset = source.text.find("fn greet").unwrap() + 3;
            let target =
                selected(&checked, &source.uri, offset).expect("checked exported function");
            let inputs = ProjectRenameInputs {
                checkpoint: checked.checkpoint,
                open: BTreeMap::from([(path, source.clone())]),
                query: source,
                target,
                overlay,
            };
            plan(
                inputs,
                new_name,
                std::slice::from_ref(&self.0),
                &[],
                current,
            )
            .map(|planned| planned.edit)
        }
    }

    impl Drop for Project {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    #[test]
    fn superseded_plan_stops_before_checking_the_next_source() {
        let project = Project::new(&[
            ("util.hew", "pub fn greet() -> i32 { 1 }\n"),
            (
                "a.hew",
                "import util;\npub fn a() -> i32 { util.greet() }\n",
            ),
            (
                "b.hew",
                "import util;\npub fn b() -> i32 { util.greet() }\n",
            ),
        ]);
        let checks = std::sync::atomic::AtomicUsize::new(0);
        let current = || checks.fetch_add(1, Ordering::Relaxed) == 0;
        assert!(matches!(
            project.rename_while("util.hew", "salute", &current),
            Err(RenameError::Io { .. })
        ));
        assert_eq!(
            checks.load(Ordering::Relaxed),
            2,
            "the plan stops at the first superseded source"
        );
        assert!(project.rename("util.hew", "salute").unwrap().is_some());
    }

    #[test]
    fn directory_peer_function_keeps_its_physical_file_identity() {
        let project = Project::new(&[
            ("hew.toml", "[package]\nname = \"app\"\n"),
            (
                "greeting/greeting.hew",
                "pub fn other() -> string { \"other\" }\n",
            ),
            ("greeting/b.hew", "pub fn greet() -> string { \"hello\" }\n"),
            (
                "main.hew",
                "import greeting;\nfn main() { println(greeting.greet()); }\n",
            ),
        ]);
        let changes = project
            .rename("greeting/b.hew", "salute")
            .unwrap()
            .unwrap()
            .changes
            .unwrap();
        assert_eq!(changes.len(), 2);
        let peer = Uri::from_checked_file_path(project.0.join("greeting/b.hew")).unwrap();
        let main = Uri::from_checked_file_path(project.0.join("main.hew")).unwrap();
        assert_eq!(changes[&peer].len(), 1);
        assert_eq!(changes[&main].len(), 1);
    }

    #[test]
    fn same_typed_parameter_capture_is_refused() {
        let project = Project::new(&[
            ("greeting.hew", "pub fn greet() -> string { \"hello\" }\n"),
            ("main.hew", "import greeting.{ greet };\nfn helper(salute: fn() -> string) -> string { greet() }\n"),
        ]);
        let error = project.rename("greeting.hew", "salute").unwrap_err();
        assert!(
            matches!(&error, RenameError::Io { message, .. } if message.contains("capture")),
            "{error:?}"
        );
    }

    #[test]
    fn unrelated_type_error_is_not_a_function_consumer() {
        let project = Project::new(&[
            ("greeting.hew", "pub fn greet() -> string { \"hello\" }\n"),
            (
                "main.hew",
                "import greeting;\nfn main() { println(greeting.greet()); }\n",
            ),
            (
                "unrelated.hew",
                "fn broken() { let answer: i64 = \"wrong\"; }\n",
            ),
        ]);
        let changes = project
            .rename("greeting.hew", "salute")
            .unwrap()
            .unwrap()
            .changes
            .unwrap();
        assert_eq!(changes.len(), 2);
    }

    #[test]
    fn imported_original_is_not_an_earlier_entries_alias() {
        let project = Project::new(&[
            ("greeting.hew", "pub fn first() -> string { \"first\" }\npub fn greet() -> string { \"hello\" }\n"),
            ("main.hew", "import greeting.{ first as greet, /* preserve this alias */ greet as other };\nfn main() { println(greet()); println(other()); }\n"),
        ]);
        let changes = project
            .rename("greeting.hew", "salute")
            .unwrap()
            .unwrap()
            .changes
            .unwrap();
        let main = Uri::from_checked_file_path(project.0.join("main.hew")).unwrap();
        let edits = &changes[&main];
        assert_eq!(edits.len(), 1);
        let source = std::fs::read_to_string(project.0.join("main.hew")).unwrap();
        let offsets = hew_analysis::util::compute_line_offsets(&source);
        let start = super::super::position_to_offset(&source, &offsets, edits[0].range.start);
        let end = super::super::position_to_offset(&source, &offsets, edits[0].range.end);
        let updated = format!(
            "{}{}{}",
            &source[..start],
            edits[0].new_text,
            &source[end..]
        );
        assert!(updated.contains("first as greet, /* preserve this alias */ salute as other"));
        assert!(updated.contains("println(greet()); println(other());"));
    }

    #[cfg(unix)]
    #[test]
    fn missing_file_identity_resolves_symlinks_and_parent_components() {
        let project = Project::new(&[("inside.hew", "fn main() {}")]);
        let outside = Project::new(&[("sentinel.hew", "fn main() {}")]);
        std::os::unix::fs::symlink(&outside.0, project.0.join("linked")).unwrap();
        // The temporary directory may itself be reached through a symlink
        // (`/var` is `/private/var` on macOS), so expectations are physical too.
        let project_dir = std::fs::canonicalize(&project.0).unwrap();
        let outside_dir = std::fs::canonicalize(&outside.0).unwrap();
        assert_eq!(
            physical_path(&project.0.join("linked/new.hew")),
            outside_dir.join("new.hew")
        );
        assert_eq!(
            physical_path(&project.0.join("missing/../new.hew")),
            project_dir.join("new.hew")
        );
        assert_eq!(
            physical_path(&project.0.join("linked/missing/../new.hew")),
            outside_dir.join("new.hew")
        );
    }

    #[cfg(unix)]
    #[test]
    fn duplicate_open_file_views_are_refused_even_with_equal_text() {
        let project = Project::new(&[("greeting.hew", "pub fn greet() -> string { \"hello\" }\n")]);
        let physical = project.0.join("greeting.hew");
        let alias = project.0.join("alias.hew");
        std::os::unix::fs::symlink(&physical, &alias).unwrap();
        let text = std::fs::read_to_string(&physical).unwrap();
        let snapshot = HashMap::from([
            (
                Uri::from_checked_file_path(&physical).unwrap(),
                OpenDocument {
                    source: text.clone(),
                    version: 2,
                },
            ),
            (
                Uri::from_checked_file_path(&alias).unwrap(),
                OpenDocument {
                    source: text,
                    version: 7,
                },
            ),
        ]);
        assert!(source_snapshot(&snapshot).is_err());
    }
}
