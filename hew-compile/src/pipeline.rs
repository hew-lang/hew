//! Shared frontend compilation drivers for files, documents, and in-memory programs.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use hew_parser::ast::{ImportDecl, Item, Program};

use crate::compile_time;
use crate::diagnostics::{
    build_module_source_map, fail_on_warning_diagnostics, is_stdlib_owned_diagnostic,
    is_warning_diagnostic, macro_type_origin, merge_prior_diagnostics, paths_name_same_file,
    retain_user_facing_diagnostics, type_diagnostic_to_frontend, CheckOutput, FrontendDiagnostic,
    FrontendFailure, SourceSnapshot, StdlibSources,
};
use crate::frontend_options::{require_host_typecheck, FrontendOptions};
use crate::host_admission;
use crate::manifest::{load_project_context, project_context_for_program, ProjectContext};
use crate::module_graph::resolve_imports_internal;
use crate::module_loader::{
    canonical_direct_stdlib_module_for_source, comparable_std_roots, file_import,
    module_membership, resolve_module_import,
};
use crate::source_set::{read_source, resolve_candidate};

#[derive(Debug)]
pub struct TypeCheckResult {
    /// Exact admitted source text and routing retained for later compiler stages.
    pub sources: Arc<SourceSnapshot>,
    pub tco: Option<hew_types::check::TypeCheckOutput>,
    pub module_registry: hew_types::module_registry::ModuleRegistry,
}

/// `true` when `input` is a compiler-owned, import-only stdlib substrate under
/// one of the active `std_roots`. Comparing canonical paths against the active
/// standard-library roots prevents lookalike external files (such as an
/// unrelated `.../std/builtins.hew`) from skipping deep verification gates.
fn is_embedded_stdlib_substrate(input: &str, source: &str, std_roots: &[PathBuf]) -> bool {
    let Ok(path) = Path::new(input).canonicalize() else {
        return false;
    };
    std_roots.iter().any(|root| {
        root.join(source)
            .canonicalize()
            .is_ok_and(|canonical| canonical == path)
    })
}

impl TypeCheckResult {
    /// Complete checking with the ownership and effect rules that depend
    /// on concrete instantiations and control flow. A build reuses the same
    /// analysis and may also request the optimized program.
    ///
    /// # Errors
    ///
    /// Returns source diagnostics with their original spans and channels.
    pub fn check_semantics(
        &self,
        program: &Program,
        input: &str,
        session_target: crate::SessionTarget,
        checks: crate::CheckSet,
    ) -> Result<Option<crate::SessionOutput>, Vec<crate::FrontendDiagnostic>> {
        // `std/builtins.hew` is compiler-embedded, while `std/prelude.hew` is an
        // import-only authority manifest. Neither has a standalone lowering
        // surface: the former is pre-registered by the checker and the latter's
        // imports are consumed by later user programs. Their type-check above is
        // authoritative, so do not lower their imported implementation bodies as
        // though they belonged to a standalone executable.
        let std_roots = self.module_registry.std_roots();
        if is_embedded_stdlib_substrate(input, "std/builtins.hew", std_roots)
            || is_embedded_stdlib_substrate(input, "std/prelude.hew", std_roots)
        {
            return Ok(None);
        }
        let Some(tco) = self.tco.as_ref() else {
            return Ok(None);
        };

        let mut session = crate::Session::new(session_target, crate::DiagnosticPolicy::default());
        session.checks = checks;
        let output = session
            .lower_program_with_sources(program, tco, Some(&self.sources))
            .map_err(|error| crate::session_error_to_frontend(error, &self.sources))?;
        // The tag budget is independent of pointer width. Check instantiated
        // enums only, so an unused declaration needs no representation.
        if !output.target().sandbox {
            for shape in &output.semantics().module.variant_shapes {
                hew_mir::physical::variant_tag_bits(
                    shape.variants.len(),
                    shape.is_indirect,
                    &shape.enum_ty,
                )
                .map_err(|error| {
                    vec![FrontendDiagnostic::stage_message(
                        "E_LIMIT_LAYOUT",
                        hew_types::error::DiagChannel::Limitation,
                        crate::diagnostics::DiagnosticSource::Frontend,
                        error.message,
                        None,
                        Vec::new(),
                        Vec::new(),
                    )]
                })?;
            }
        }
        Ok(Some(output.with_sources(Arc::clone(&self.sources))))
    }

    fn require_semantics(
        &self,
        program: &Program,
        input: &str,
        options: &FrontendOptions,
        diagnostics: &[FrontendDiagnostic],
    ) -> Result<(), FrontendFailure> {
        self.check_semantics(
            program,
            input,
            options.target.clone(),
            crate::CheckSet::Check,
        )
        .map(|_| ())
        .map_err(|errors| {
            let mut all = diagnostics.to_vec();
            all.extend(errors);
            FrontendFailure {
                message: "semantic errors found".into(),
                diagnostics: all,
                inputs: self.sources.inputs(),
            }
        })
    }
}

fn parse_source_with_diagnostics(
    source: &str,
    input: &str,
) -> Result<(Program, Vec<FrontendDiagnostic>), FrontendFailure> {
    let result = hew_parser::parse(source);
    let diagnostics = result
        .errors
        .iter()
        .cloned()
        .map(|diagnostic| FrontendDiagnostic::parse(source, input, diagnostic))
        .collect::<Vec<_>>();
    if result
        .errors
        .iter()
        .any(|error| error.severity == hew_parser::Severity::Error)
    {
        return Err(FrontendFailure::new("parsing failed", diagnostics));
    }
    Ok((result.program, diagnostics))
}

/// Parse Hew source into an AST program.
///
/// # Errors
///
/// Returns [`FrontendFailure`] when parsing reports any error-severity
/// diagnostic for the supplied source.
pub fn parse_source(source: &str, input: &str) -> Result<Program, FrontendFailure> {
    parse_source_with_diagnostics(source, input).map(|(program, _)| program)
}

fn typecheck_program_with_diagnostics(
    program: &Program,
    source: &str,
    input: &str,
    options: &FrontendOptions,
    entry_selection: Option<hew_types::DeclarationOccurrence>,
) -> (TypeCheckResult, Vec<FrontendDiagnostic>) {
    typecheck_in_mode(
        program,
        source,
        input,
        options,
        entry_selection,
        Path::new(input),
        CheckMode::Program,
    )
}

// The snapshot owns the bytes used for this request. Never reopen a file
// to decide whether to defer bodies, or trust prepared syntax in an overlay.
fn record_library_sources(
    checker: &mut hew_types::Checker,
    program: &Program,
    sources: &SourceSnapshot,
) {
    let Some(graph) = &program.module_graph else {
        return;
    };
    for module in graph.modules.values() {
        let [path] = module.source_paths.as_slice() else {
            continue;
        };
        let embedded = sources
            .documents
            .embedded
            .as_ref()
            .is_some_and(|table| table.files.contains_key(path))
            && !sources.documents.sources.contains_key(path);
        if embedded
            || (sources.documents.uses_filesystem() && sources.documents.get_bytes(path).is_none())
        {
            if let Some((text, _)) = sources.modules().get(&module.id.dotted()) {
                checker.record_disk_source(path, text);
            }
        }
    }
}

// A std directory is checked through a synthetic importer. It has the
// same obligation to check every body as a directly checked std file.
#[derive(Clone, Copy)]
enum CheckMode {
    Program,
    StdDirectory,
}

fn typecheck_in_mode(
    program: &Program,
    source: &str,
    input: &str,
    options: &FrontendOptions,
    entry_selection: Option<hew_types::DeclarationOccurrence>,
    requested: &Path,
    request: CheckMode,
) -> (TypeCheckResult, Vec<FrontendDiagnostic>) {
    // Spelled as the library inventory spells them, so that a declaration
    // gets the number of its file whichever way the folder was given.
    let std_roots = comparable_std_roots(&options.std_roots(), &options.documents);
    let module_registry = hew_types::module_registry::ModuleRegistry::new(std_roots.clone());

    let module_source_map = Arc::new(build_module_source_map(
        program,
        source,
        input,
        &options.documents,
    ));
    if options.no_typecheck {
        return (
            TypeCheckResult {
                sources: module_source_map,
                tco: None,
                module_registry,
            },
            Vec::new(),
        );
    }

    let mut checker = hew_types::Checker::new(module_registry);
    if let Some(standard) = &options.documents.standard {
        checker.set_embedded_prelude(Arc::clone(&standard.prelude));
    }
    if let Some(seed) = &options.session_type_seed {
        checker.set_session_type_seed(seed.clone());
    }
    checker.set_input_provider(Arc::new(compile_time::Inputs::new(
        input,
        options.documents.clone(),
        std_roots.clone(),
    )));
    if options.session_type_seed.is_none() && matches!(request, CheckMode::Program) {
        if let Some(graph) = &program.module_graph {
            options.documents.library_declarations(&mut checker, graph);
        }
    }
    checker.set_pointer_width(options.target.pointer_width());
    if options.target.is_wasm_target() {
        checker.enable_wasm_target();
        if options.target.wasm_module_host {
            checker.enable_wasm_module_host();
        }
    } else if options.target.sandbox {
        checker.enable_sandbox_target();
    }
    if options.repl_fragment {
        checker.set_repl_fragment();
    }
    if !options.test_entry_selections.is_empty() {
        checker.set_test_entry_selections(options.test_entry_selections.clone());
        if let Some(module) = test_module(program, requested, options) {
            checker.set_test_entry_module(module.id.clone());
        }
    } else if let Some(entry_selection) = entry_selection {
        checker.set_entry_selection(entry_selection);
    }
    checker.set_lint_levels(options.lint_levels.clone());
    checker.set_lint_sources(module_source_map.lint_sources());
    if matches!(request, CheckMode::Program) {
        record_library_sources(&mut checker, program, &module_source_map);
    }
    let tco = checker.check_program(program);
    let mut diagnostics = tco
        .errors
        .iter()
        .cloned()
        .map(|diagnostic| {
            type_diagnostic_to_frontend(
                macro_type_origin(program, &tco.defs, diagnostic),
                &module_source_map,
            )
        })
        .collect::<Vec<_>>();
    diagnostics.extend(tco.warnings.iter().cloned().map(|diagnostic| {
        type_diagnostic_to_frontend(
            macro_type_origin(program, &tco.defs, diagnostic),
            &module_source_map,
        )
    }));

    let module_registry = checker.into_module_registry();
    (
        TypeCheckResult {
            sources: module_source_map,
            tco: Some(tco),
            module_registry,
        },
        diagnostics,
    )
}

/// Type-check a parsed program after import resolution.
///
/// This is a low-level primitive that expects imports to have been resolved
/// before the call.  For a project-aware check that handles manifest
/// validation and import resolution automatically, use [`check_program`] or
/// [`check_file`].
///
/// # Errors
///
/// Returns [`FrontendFailure`] when type checking reports any hard errors.
pub fn typecheck_program(
    program: &Program,
    source: &str,
    input: &str,
    options: &FrontendOptions,
) -> Result<TypeCheckResult, FrontendFailure> {
    let mut options = options.clone();
    options.documents.insert(input, source);
    options.admit(false);
    let _ = options.documents.read_bytes(Path::new(input));
    let options = &options;
    require_host_typecheck(options)?;
    let (result, mut diagnostics) =
        typecheck_program_with_diagnostics(program, source, input, options, None);
    if type_check_failed(&result) {
        return Err(FrontendFailure::new("type errors found", diagnostics));
    }
    if let Some(output) = result.tco.as_ref() {
        let refused = host_admission::check(program, output, source, input, options);
        if !refused.is_empty() {
            diagnostics.extend(refused);
            return Err(FrontendFailure::new(
                "host operations refused by the execution profile",
                diagnostics,
            ));
        }
    }
    Ok(result)
}

/// Whether the checker reported hard errors for this run.
fn type_check_failed(result: &TypeCheckResult) -> bool {
    result
        .tco
        .as_ref()
        .is_some_and(|tco| !tco.errors.is_empty())
}

/// Resolve imports and check types, ownership and effects in a parsed program.
///
/// This is the in-memory counterpart to [`check_file`]: it runs the same
/// project-aware pipeline (manifest validation, import resolution, type
/// checking) without needing a file on disk.
///
/// Set [`FrontendOptions::project_dir`] to anchor dependency resolution and
/// manifest validation to a specific project directory.  When `None` the
/// current working directory is used and manifest validation is skipped.
///
/// # Errors
///
/// Returns [`FrontendFailure`] when manifest loading, import resolution, or
/// type checking fails.
pub fn check_program(
    mut program: Program,
    source: &str,
    source_label: &str,
    options: &FrontendOptions,
) -> Result<CheckOutput, FrontendFailure> {
    let mut options = options.clone();
    options.documents.insert(source_label, source);
    options.admit(false);
    let _ = options.documents.read_bytes(Path::new(source_label));
    let options = &options;
    require_host_typecheck(options)?;
    let project = project_context_for_program(source, options)?;
    let mut diagnostics = Vec::new();

    if let Err(failure) = resolve_imports_internal(
        &mut program,
        source,
        source_label,
        &project,
        options,
        &mut diagnostics,
    ) {
        return Err(merge_prior_diagnostics(diagnostics, failure));
    }

    let (tcr, type_diagnostics) =
        typecheck_program_with_diagnostics(&program, source, source_label, options, None);
    diagnostics.extend(type_diagnostics);
    if type_check_failed(&tcr) {
        return Err(FrontendFailure::new("type errors found", diagnostics));
    }
    if let Some(output) = tcr.tco.as_ref() {
        let refused = host_admission::check(&program, output, source, source_label, options);
        if !refused.is_empty() {
            diagnostics.extend(refused);
            return Err(FrontendFailure::new(
                "host operations refused by the execution profile",
                diagnostics,
            ));
        }
    }
    let diagnostics = fail_on_warning_diagnostics(diagnostics, options)?;
    tcr.require_semantics(&program, source_label, options, &diagnostics)?;
    let stack_hints = tcr
        .tco
        .as_ref()
        .map(|tco| tco.stack_hints.clone())
        .unwrap_or_default();
    Ok(CheckOutput {
        inputs: tcr
            .tco
            .as_ref()
            .map(|output| output.inputs.clone())
            .unwrap_or_default(),
        diagnostics,
        stack_hints,
        source: source.to_string(),
    })
}

/// How a requested file becomes the root of a frontend run.
#[derive(Clone, Copy, PartialEq, Eq)]
enum RootSelection {
    /// A directory-module entry or peer is checked as its whole module.
    Module,
    /// The file is the program root as written. A build keeps it: its root
    /// is where `main` and the compiled entry points are selected.
    AsWritten,
}

/// The label of the root that checks a directory module through an import.
/// It names no source, so it can never be the module's entry or a peer.
const DIRECTORY_MODULE_ROOT_LABEL: &str = "(directory module)";

/// Check the directory module whose entry is `entry` from a root that holds
/// nothing but a file import of that entry.
///
/// The import resolver assembles the entry and every peer into one module and
/// attributes each item to its own file, so diagnostics, deep checks and
/// migration facts are the ones any importer of the module gets. The root is
/// anchored in the module's directory, so project discovery and relative
/// imports behave as they do for the requested file. Root-only lints (unused
/// private items) do not run on an imported module.
fn run_directory_module_frontend(
    entry: &Path,
    input: &str,
    options: &FrontendOptions,
) -> DocumentFrontendState {
    let label = entry
        .with_file_name(DIRECTORY_MODULE_ROOT_LABEL)
        .display()
        .to_string();
    let empty = hew_parser::parse("");
    let mut state = DocumentFrontendState {
        source: Arc::from(""),
        program: empty.program,
        parse_result: None,
        diagnostics: Vec::new(),
        typecheck_result: None,
        stopped: None,
    };
    // The requested document keeps its own text and parse for the host; an
    // open buffer stands in for its file while the module is assembled.
    let source = match read_source(&options.documents, Path::new(input)) {
        Ok(source) => source,
        Err(error) => {
            return state.stop(FrontendFailure::message_only(format!(
                "Error: cannot read {input}: {error}"
            )));
        }
    };
    state.parse_result = Some(options.documents.parse_document(Path::new(input), &source));
    state.source = source;
    let project = match load_project_context(&label, Some(options), Some("")) {
        Ok(project) => project,
        Err(failure) => return state.stop(failure),
    };
    let Some(entry_name) = entry.file_name().and_then(|name| name.to_str()) else {
        return state.stop(FrontendFailure::message_only(format!(
            "Error: directory module entry {} has no file name",
            entry.display()
        )));
    };
    let std_module =
        canonical_direct_stdlib_module_for_source(entry, &options.std_roots(), &options.documents);
    if let Some(module) = &std_module {
        state.program.items.push((
            Item::Import(ImportDecl {
                path: hew_parser::ast::Path::from_spellings(
                    &module
                        .segments
                        .iter()
                        .map(|part| part.as_str())
                        .collect::<Vec<_>>(),
                ),
                spec: None,
                selection_trailing_comma: false,
                module_alias: None,
                file_path: None,
                resolved_items: None,
                resolved_item_source_paths: Vec::new(),
                resolved_source_paths: Vec::new(),
            }),
            0..0,
        ));
    } else {
        state
            .program
            .items
            .push(file_import(entry_name.to_string()));
    }
    let request = if std_module.is_some() {
        CheckMode::StdDirectory
    } else {
        CheckMode::Program
    };
    run_frontend_after_parse(state, &project, &label, options, None, entry, request)
}

/// State produced by [`run_file_frontend_to_typecheck`] after loading,
/// parsing, import resolution and type-checking have all succeeded.
#[allow(
    missing_debug_implementations,
    reason = "transient pipeline value; Debug not required by any current consumer"
)]
pub struct FileFrontendState {
    pub program: Program,
    pub diagnostics: Vec<FrontendDiagnostic>,
    pub typecheck_result: TypeCheckResult,
    pub source: Arc<str>,
}

#[allow(
    missing_debug_implementations,
    reason = "transient pipeline value; Debug not required by any current consumer"
)]
pub struct ProgramFrontendState {
    pub program: Program,
    pub diagnostics: Vec<FrontendDiagnostic>,
    pub typecheck_result: TypeCheckResult,
    pub source: Arc<str>,
}

/// Shared frontend driver for on-disk source files.
///
/// Runs load → parse → import-resolution → type-check and returns the
/// intermediate [`FileFrontendState`]. Current consumers are [`check_file`]
/// (stops here) and [`compile_file`] (continues into enrichment and
/// codegen-metadata assembly via `finish_compile`).
///
/// **Do not construct a divergent wrapper.** Frontend variants must route
/// through the private shared driver below; a parallel driver that duplicates
/// load → parse → import-resolution → type-check is always wrong.
///
/// # Errors
///
/// Returns [`FrontendFailure`] when project loading, parsing, import
/// resolution, or type-checking fails.
pub fn run_file_frontend_to_typecheck(
    input: &str,
    options: &FrontendOptions,
) -> Result<FileFrontendState, FrontendFailure> {
    let roots = if options.test_entry_selections.is_empty() {
        RootSelection::AsWritten
    } else {
        RootSelection::Module
    };
    run_document_frontend_from(input, None, options, roots).into_result()
}

/// The module that owns an input reached through a synthetic root.
/// Graph paths reflect the resolved import, which can differ from the
/// package-qualified spelling. Ordinary files keep their program root.
#[must_use]
pub fn test_module<'a>(
    program: &'a Program,
    input: &Path,
    options: &FrontendOptions,
) -> Option<&'a hew_parser::module::Module> {
    let graph = program.module_graph.as_ref()?;
    let file = resolve_candidate(&options.documents, input)?;
    graph
        .modules
        .values()
        .find(|module| module.id != graph.root && module.source_paths.contains(&file))
}

/// Load and expand a source file without requiring the expanded program to type-check.
///
/// # Errors
///
/// Returns the shared frontend's loading, parsing or expansion failure.
pub fn run_file_frontend_to_expansion(
    input: &str,
    options: &FrontendOptions,
) -> Result<FileFrontendState, FrontendFailure> {
    let options = FrontendOptions {
        no_typecheck: true,
        ..options.clone()
    };
    run_file_frontend_to_typecheck(input, &options)
}

/// What the shared frontend produced for one document.
///
/// The editor surfaces need the diagnostics and whatever the pipeline managed
/// to build, not a single fatal failure, so this never reports an error by
/// itself: [`Self::stopped`] carries the very [`FrontendFailure`] the fallible
/// entry points return, and the artefacts built before that point stay
/// available for hover, completion and navigation.
#[allow(
    missing_debug_implementations,
    reason = "transient pipeline value; Debug not required by any current consumer"
)]
pub struct DocumentFrontendState {
    /// The root buffer's text, from the document set or from disk.
    pub source: Arc<str>,
    /// The root buffer's parse. `None` when the host supplied an already
    /// parsed program through [`run_program_frontend_to_typecheck`].
    pub parse_result: Option<hew_parser::ParseResult>,
    /// The program after import resolution.
    pub program: Program,
    /// Every diagnostic the run produced, including those of the failure that
    /// stopped it.
    pub diagnostics: Vec<FrontendDiagnostic>,
    /// The checker output. Present whenever type-checking ran, including when
    /// it reported errors.
    pub typecheck_result: Option<TypeCheckResult>,
    /// The stage failure that ended the run, if any.
    pub stopped: Option<FrontendFailure>,
}

impl DocumentFrontendState {
    fn stop(mut self, failure: FrontendFailure) -> Self {
        let failure = merge_prior_diagnostics(std::mem::take(&mut self.diagnostics), failure);
        self.diagnostics.clone_from(&failure.diagnostics);
        self.stopped = Some(failure);
        self
    }

    pub(crate) fn into_result(self) -> Result<FileFrontendState, FrontendFailure> {
        if let Some(failure) = self.stopped {
            return Err(failure);
        }
        Ok(FileFrontendState {
            program: self.program,
            diagnostics: self.diagnostics,
            typecheck_result: self
                .typecheck_result
                .expect("a completed frontend run has a type-check result"),
            source: self.source,
        })
    }
}

/// Run the shared frontend over a document that may not match its file.
///
/// Same load → parse → import resolution → builtins preload → manifest
/// validation → type check as [`run_file_frontend_to_typecheck`]. `input`
/// names the document; every source read consults `options.documents` first,
/// so an open buffer checks against its saved siblings.
#[must_use]
pub fn run_document_frontend(input: &str, options: &FrontendOptions) -> DocumentFrontendState {
    run_document_frontend_from(input, None, options, RootSelection::Module)
}

/// [`run_document_frontend`] for a buffer with no file behind it.
///
/// `label` names the buffer in diagnostics and anchors module resolution.
#[must_use]
pub fn run_source_frontend(
    source: &str,
    label: &str,
    options: &FrontendOptions,
) -> DocumentFrontendState {
    run_document_frontend_from(label, Some(source), options, RootSelection::Module)
}

/// A batch keeps editor buffers and the standard library. Each root
/// admits fresh disk sources and owns its diagnostics and program facts.
#[derive(Debug)]
pub struct SourceAnalysisBatch {
    options: FrontendOptions,
}

impl SourceAnalysisBatch {
    #[must_use]
    pub fn new(options: FrontendOptions) -> Self {
        Self { options }
    }

    /// Keep the library while replacing the editor's document set.
    #[must_use]
    pub fn for_documents(&self, mut documents: crate::SourceSet) -> Self {
        // The next check still selects by key, so a library that the new
        // documents edit is replaced then.
        documents
            .retained_std
            .clone_from(&self.options.documents.retained_std);
        Self {
            options: FrontendOptions {
                documents,
                ..self.options.clone()
            },
        }
    }

    /// Keep the library selected by a batch derived from this one.
    pub fn retain_dependencies(&mut self, other: &Self) {
        if let Some(library) = &other.options.documents.retained_std {
            self.options.documents.retained_std = Some(Arc::clone(library));
        }
    }

    /// Check a rename overlay with the strict parser and the same library.
    #[must_use]
    pub fn for_edits(&self, documents: crate::SourceSet) -> Self {
        let mut batch = self.for_documents(documents);
        batch.options.check_recovered_parse = false;
        batch
    }

    /// Reuse the batch's immutable library in another request, including
    /// a strict rename proof. The new request supplies its own disk snapshot.
    #[must_use]
    pub fn standard_library(&self, key: &crate::StdKey) -> Arc<crate::CheckedStd> {
        self.options.selected_std(key, true)
    }

    /// The immutable frontend options governing this batch.
    #[must_use]
    pub fn options(&self) -> &FrontendOptions {
        &self.options
    }

    /// Admit fresh disk inputs and check them against this batch's frozen overlays.
    #[must_use]
    pub fn run_source_frontend(&mut self, source: &str, label: &str) -> DocumentFrontendState {
        // Select once, after installing the buffer. A std document can
        // itself be the source being checked.
        let (state, library) = check_document(
            label,
            Some(source),
            &self.options,
            RootSelection::Module,
            true,
        );
        self.options.documents.retained_std = library;
        state
    }

    /// Check `source` against this batch's frozen overlays using the same
    /// completion and warning-promotion rules as [`check_file_with_state`].
    ///
    /// # Errors
    ///
    /// Returns [`FrontendFailure`] when parsing, import resolution, type checking,
    /// or `warnings_as_errors` promotion fails.
    pub fn check_source_with_state(
        &mut self,
        source: &str,
        label: &str,
    ) -> Result<(CheckOutput, FileFrontendState), FrontendFailure> {
        let state = self.run_source_frontend(source, label);
        finalize_check_state(state, &self.options)
    }
}

fn run_document_frontend_from(
    input: &str,
    source_override: Option<&str>,
    options: &FrontendOptions,
    roots: RootSelection,
) -> DocumentFrontendState {
    check_document(input, source_override, options, roots, false).0
}

fn check_document(
    input: &str,
    source_override: Option<&str>,
    options: &FrontendOptions,
    roots: RootSelection,
    retain: bool,
) -> (DocumentFrontendState, Option<Arc<crate::CheckedStd>>) {
    let mut admitted_options = options.clone();
    if let Some(source) = source_override {
        admitted_options.documents.insert(input, source);
    }
    admitted_options.admit(retain);
    let options = &admitted_options;
    let mut state = run_admitted_document_frontend(input, source_override, options, roots);
    if let Some(failure) = &mut state.stopped {
        failure.inputs = options.documents.inputs();
    }
    (state, admitted_options.documents.standard)
}

fn run_admitted_document_frontend(
    input: &str,
    source_override: Option<&str>,
    options: &FrontendOptions,
    roots: RootSelection,
) -> DocumentFrontendState {
    if roots == RootSelection::Module {
        if let Some(membership) = module_membership(Path::new(input), options)
            .filter(|m| m.checks_as_directory_module() || m.is_package_root_module())
        {
            return run_directory_module_frontend(&membership.entry, input, options);
        }
    }
    let project = match load_project_context(input, Some(options), source_override) {
        Ok(project) => project,
        Err(failure) => {
            let empty = hew_parser::parse("");
            return DocumentFrontendState {
                source: Arc::from(""),
                program: empty.program.clone(),
                parse_result: Some(empty),
                diagnostics: Vec::new(),
                typecheck_result: None,
                stopped: None,
            }
            .stop(failure);
        }
    };

    let parse_result = options
        .documents
        .parse_document(Path::new(input), &project.source);
    let diagnostics = parse_result
        .errors
        .iter()
        .cloned()
        .map(|diagnostic| FrontendDiagnostic::parse(Arc::clone(&project.source), input, diagnostic))
        .collect::<Vec<_>>();
    let parse_failed = parse_result
        .errors
        .iter()
        .any(|error| error.severity == hew_parser::Severity::Error);
    let mut state = DocumentFrontendState {
        source: project.source.clone(),
        program: parse_result.program.clone(),
        parse_result: Some(parse_result),
        diagnostics,
        typecheck_result: None,
        stopped: None,
    };
    if parse_failed && !options.check_recovered_parse {
        return state.stop(FrontendFailure::message_only("parsing failed"));
    }

    let entry_selection = options.entry_selection;
    if let Some(companion) = implied_companion(Path::new(input), &state.program, options) {
        state
            .program
            .items
            .retain(|(item, _)| !repeats_companion(item, Path::new(input), &companion, options));
        // First, as an import written at the top of the file: the test file's
        // own declarations (a trait impl) resolve against it.
        state.program.items.insert(
            0,
            file_import(companion_import_path(Path::new(input), &companion)),
        );
    }

    let parse_diagnostics = parse_failed.then(|| state.diagnostics.clone());
    let mut state = run_frontend_after_parse(
        state,
        &project,
        input,
        options,
        entry_selection,
        Path::new(input),
        CheckMode::Program,
    );
    if let Some(diagnostics) = parse_diagnostics {
        // The checker's facts about the recovered program serve the editor;
        // its findings about text the parser skipped would only mislead.
        state.diagnostics = diagnostics;
        state.stopped = None;
        return state.stop(FrontendFailure::message_only("parsing failed"));
    }
    state
}

/// Whether `item` imports the module that a test file already compiles with,
/// adding no name of its own. `import store;` in `store/store_test.hew` means
/// what the test has anyway, so it is redundant rather than a collision.
fn repeats_companion(
    item: &Item,
    test: &Path,
    companion: &Path,
    options: &FrontendOptions,
) -> bool {
    let Item::Import(import) = item else {
        return false;
    };
    let renames = import.module_alias.is_some()
        || import
            .spec
            .iter()
            .flat_map(hew_parser::ast::ImportSpec::items)
            .any(|name| name.alias.is_some());
    !renames
        && import.file_path.is_none()
        && resolve_module_import(test, &import.path, options)
            .is_some_and(|module| paths_name_same_file(&module, companion))
}

/// The frontend stages every host shares once a program exists: import
/// resolution, the builtins preload, manifest validation and type-checking.
fn run_frontend_after_parse(
    mut state: DocumentFrontendState,
    project: &ProjectContext,
    input: &str,
    options: &FrontendOptions,
    entry_selection: Option<hew_types::DeclarationOccurrence>,
    requested: &Path,
    request: CheckMode,
) -> DocumentFrontendState {
    if let Err(failure) = require_host_typecheck(options) {
        return state.stop(failure);
    }
    let phase = hew_types::timing::Phase::start("imports");
    if let Err(failure) = resolve_imports_internal(
        &mut state.program,
        &project.source,
        input,
        project,
        options,
        &mut state.diagnostics,
    ) {
        return state.stop(failure);
    }
    crate::frontend_options::order_handlers(&mut state.program, &options.handler_order);
    drop(phase);

    let (typecheck_result, type_diagnostics) = typecheck_in_mode(
        &state.program,
        &project.source,
        input,
        options,
        entry_selection,
        requested,
        request,
    );
    state.diagnostics.extend(type_diagnostics);
    let type_check_failed = type_check_failed(&typecheck_result);
    state.typecheck_result = Some(typecheck_result);
    if type_check_failed {
        // A std source's warnings are not the user's to act on; its errors
        // stay, because they are why the check failed.
        let stdlib = StdlibSources::new(options);
        state.diagnostics.retain(|diagnostic| {
            !is_warning_diagnostic(diagnostic)
                || !is_stdlib_owned_diagnostic(input, &stdlib, diagnostic)
        });
        return state.stop(FrontendFailure::message_only("type errors found"));
    }

    if let Some(output) = state
        .typecheck_result
        .as_ref()
        .and_then(|result| result.tco.as_ref())
    {
        let _phase = hew_types::timing::Phase::start("host admission");
        let refused =
            host_admission::check(&state.program, output, &project.source, input, options);
        if !refused.is_empty() {
            state.diagnostics.extend(refused);
            return state.stop(FrontendFailure::message_only(
                "host operations refused by the execution profile",
            ));
        }
    }

    let stdlib = StdlibSources::new(options);
    retain_user_facing_diagnostics(input, &stdlib, &mut state.diagnostics);
    state
}

/// Shared frontend driver for already-parsed in-memory programs.
///
/// Runs import-resolution → type-check and returns the resolved program plus
/// checker output so non-msgpack backends can lower through HIR/MIR without
/// duplicating the frontend pipeline.
///
/// # Errors
///
/// Returns [`FrontendFailure`] when manifest loading, import resolution, or
/// type-checking fails.
pub fn run_program_frontend_to_typecheck(
    program: Program,
    source: &str,
    source_label: &str,
    options: &FrontendOptions,
) -> Result<ProgramFrontendState, FrontendFailure> {
    let state = run_program_frontend(program, source, source_label, options);
    let file_state = state.into_result()?;
    let diagnostics = fail_on_warning_diagnostics(file_state.diagnostics, options)?;
    Ok(ProgramFrontendState {
        program: file_state.program,
        diagnostics,
        typecheck_result: file_state.typecheck_result,
        source: file_state.source,
    })
}

/// [`run_program_frontend_to_typecheck`] without the fatal failure, for hosts
/// that need the diagnostics and artefacts of a run that could not complete.
#[must_use]
pub fn run_program_frontend(
    program: Program,
    source: &str,
    source_label: &str,
    options: &FrontendOptions,
) -> DocumentFrontendState {
    let mut admitted_options = options.clone();
    admitted_options.documents.insert(source_label, source);
    admitted_options.admit(false);
    let options = &admitted_options;
    let project = match project_context_for_program(source, options) {
        Ok(project) => project,
        Err(failure) => {
            return DocumentFrontendState {
                source: source.into(),
                parse_result: None,
                program,
                diagnostics: Vec::new(),
                typecheck_result: None,
                stopped: None,
            }
            .stop(failure);
        }
    };
    let state = DocumentFrontendState {
        source: source.into(),
        parse_result: None,
        program,
        diagnostics: Vec::new(),
        typecheck_result: None,
        stopped: None,
    };
    run_frontend_after_parse(
        state,
        &project,
        source_label,
        options,
        None,
        Path::new(source_label),
        CheckMode::Program,
    )
}

/// Parse, resolve imports, and type-check a Hew source file.
///
/// A directory-module entry or peer checks its whole module (see
/// [`crate::module_membership`]).
///
/// # Errors
///
/// Returns [`FrontendFailure`] when parsing, import resolution, or type
/// checking fails.
pub fn check_file(input: &str, options: &FrontendOptions) -> Result<CheckOutput, FrontendFailure> {
    let (output, state) = check_file_with_state(input, options)?;
    state.typecheck_result.require_semantics(
        &state.program,
        input,
        options,
        &output.diagnostics,
    )?;
    Ok(output)
}

/// Parse, resolve imports, type-check, and return both the public check output
/// and the frontend state needed by HIR/MIR-only consumers.
///
/// # Errors
///
/// Returns [`FrontendFailure`] when parsing, import resolution, type checking,
/// or `warnings_as_errors` promotion fails.
pub fn check_file_with_state(
    input: &str,
    options: &FrontendOptions,
) -> Result<(CheckOutput, FileFrontendState), FrontendFailure> {
    let state = run_document_frontend_from(input, None, options, RootSelection::Module);
    finalize_check_state(state, options)
}

fn finalize_check_state(
    state: DocumentFrontendState,
    options: &FrontendOptions,
) -> Result<(CheckOutput, FileFrontendState), FrontendFailure> {
    let state = state.into_result()?;
    let diagnostics = fail_on_warning_diagnostics(state.diagnostics.clone(), options).map_err(
        |mut failure| {
            failure.inputs = state.typecheck_result.sources.inputs();
            failure
        },
    )?;
    let stack_hints = state
        .typecheck_result
        .tco
        .as_ref()
        .map(|tco| tco.stack_hints.clone())
        .unwrap_or_default();
    let output = CheckOutput {
        inputs: state
            .typecheck_result
            .tco
            .as_ref()
            .map(|output| output.inputs.clone())
            .unwrap_or_default(),
        diagnostics,
        stack_hints,
        source: state.source.to_string(),
    };
    Ok((output, state))
}

/// The source `<stem>.hew` whose public items `<stem>_test.hew` sees without an
/// import. `None` when the test renames that module in an import or imports its
/// file by path: that import then decides which names it binds.
fn implied_companion(
    input: &Path,
    program: &Program,
    options: &FrontendOptions,
) -> Option<PathBuf> {
    if !input.to_str()?.ends_with("_test.hew") {
        return None;
    }
    let file = resolve_candidate(&options.documents, input)?;
    let membership = module_membership(&file, options)?;
    let companion = membership.test_companion(&file)?;
    let imported = program.items.iter().any(|(item, _)| {
        let Item::Import(import) = item else {
            return false;
        };
        if repeats_companion(item, &file, companion, options) {
            return false;
        }
        let source = match &import.file_path {
            Some(path) => resolve_candidate(
                &options.documents,
                &file.parent().unwrap_or(Path::new(".")).join(path),
            ),
            None => resolve_module_import(&file, &import.path, options),
        };
        source.as_deref() == Some(companion)
    });
    (!imported).then(|| companion.to_path_buf())
}

/// Normalize a synthetic companion import path into a POSIX-style relative or
/// non-verbatim path so canonicalized Windows paths (`\\?\P:\...`) never
/// trigger `E_IMPORT_PATH_SEPARATOR` during file-import resolution.
pub(crate) fn companion_import_path(source_file: &Path, companion: &Path) -> String {
    let normalize = |path: &Path| crate::diagnostics::display_path(path).replace('\\', "/");
    let companion_norm = normalize(companion);

    let strip_dir_prefix = |dir: &Path| -> Option<String> {
        let mut prefix = normalize(dir);
        if prefix.is_empty() || prefix == "." {
            return None;
        }
        if !prefix.ends_with('/') {
            prefix.push('/');
        }
        companion_norm.strip_prefix(&prefix).map(str::to_string)
    };

    if let Some(source_dir) = source_file.parent() {
        let source_dir = if source_dir.as_os_str().is_empty() {
            Path::new(".")
        } else {
            source_dir
        };
        if let Some(relative) = strip_dir_prefix(source_dir) {
            return relative;
        }
        if let Ok(canonical_dir) = source_dir.canonicalize() {
            if let Some(relative) = strip_dir_prefix(&canonical_dir) {
                return relative;
            }
        }
    }

    companion_norm
}

#[cfg(test)]
mod embedded_stdlib_tests {
    use super::{check_file_with_state, is_embedded_stdlib_substrate};
    use crate::{CheckSet, FrontendOptions};
    use std::path::PathBuf;

    #[test]
    fn embedded_stdlib_substrates_require_their_canonical_checkout_path() {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("hew-compile is in the workspace root")
            .to_path_buf();
        let std_roots = [root.clone()];
        assert!(is_embedded_stdlib_substrate(
            &root.join("std/builtins.hew").display().to_string(),
            "std/builtins.hew",
            &std_roots
        ));
        assert!(is_embedded_stdlib_substrate(
            &root.join("std/prelude.hew").display().to_string(),
            "std/prelude.hew",
            &std_roots
        ));
        assert!(!is_embedded_stdlib_substrate(
            &root.join("std/prelude.hew").display().to_string(),
            "std/builtins.hew",
            &std_roots
        ));
        assert!(!is_embedded_stdlib_substrate(
            &root.join("std/builtins.hew").display().to_string(),
            "std/builtins.hew",
            &[]
        ));
    }

    #[test]
    fn external_std_builtins_path_cannot_bypass_deep_verification() {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("hew-compile is in the workspace root")
            .to_path_buf();
        let temp = tempfile::tempdir().expect("create temp directory");
        let fake_std = temp.path().join("std");
        std::fs::create_dir_all(&fake_std).expect("create fake std directory");
        let fake_builtins = fake_std.join("builtins.hew");
        let fake_prelude = fake_std.join("prelude.hew");
        std::fs::write(&fake_builtins, "fn main() { println(42); }\n")
            .expect("write fake builtins.hew");
        std::fs::write(&fake_prelude, "fn main() { println(42); }\n")
            .expect("write fake prelude.hew");

        let std_roots = [root];
        assert!(
            !is_embedded_stdlib_substrate(
                &fake_builtins.display().to_string(),
                "std/builtins.hew",
                &std_roots
            ),
            "external .../std/builtins.hew must not match active std_roots"
        );
        assert!(
            !is_embedded_stdlib_substrate(
                &fake_prelude.display().to_string(),
                "std/prelude.hew",
                &std_roots
            ),
            "external .../std/prelude.hew must not match active std_roots"
        );

        let options = FrontendOptions::default();
        let input = fake_builtins.display().to_string();
        let (_output, state) =
            check_file_with_state(&input, &options).expect("type-check external builtins.hew");
        let session = state
            .typecheck_result
            .check_semantics(
                &state.program,
                &input,
                options.target.clone(),
                CheckSet::Check,
            )
            .expect("deep verification runs cleanly on valid external file");
        assert!(
            session.is_some(),
            "deep SIR/ownership/effect verification must run for an external .../std/builtins.hew"
        );

        let real_builtins = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("hew-compile is in the workspace root")
            .join("std/builtins.hew");
        let real_input = real_builtins.display().to_string();
        let (_real_output, real_state) =
            check_file_with_state(&real_input, &options).expect("type-check checkout builtins.hew");
        let real_session = real_state
            .typecheck_result
            .check_semantics(
                &real_state.program,
                &real_input,
                options.target,
                CheckSet::Check,
            )
            .expect("active stdlib substrate skips standalone lowering");
        assert!(
            real_session.is_none(),
            "active compiler-owned std/builtins.hew should still skip standalone lowering"
        );
    }
}
