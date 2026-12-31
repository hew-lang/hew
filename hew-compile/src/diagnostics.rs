//! Frontend diagnostic types, warning policy, and admitted source attribution.

use rustc_hash::FxHashMap as HashMap;
use std::fmt;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use hew_parser::ast::Program;

use crate::frontend_options::FrontendOptions;
use crate::source_set::{read_source, SourceSet};

#[derive(Debug, Clone)]
pub enum FrontendDiagnosticKind {
    Message(FrontendMessageDiagnostic),
    Parse(hew_parser::ParseError),
    Type(hew_types::TypeError),
    Hir(hew_hir::HirDiagnostic),
}

/// Compiler stage that authored a [`FrontendMessageDiagnostic`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DiagnosticSource {
    /// Frontend admission, manifest, import resolution, or source selection.
    Frontend,
    /// Semantic lowering, verification, or ownership analysis (`hew-sir`).
    Sir,
}

impl DiagnosticSource {
    /// Canonical stage identifier for CLI JSON and LSP `source` fields.
    #[must_use]
    pub const fn as_source_str(self) -> &'static str {
        match self {
            Self::Frontend => "hew-compile",
            Self::Sir => "hew-sir",
        }
    }

    /// Canonical stage identifier for WASM playground and sandbox `phase` fields.
    #[must_use]
    pub const fn as_wasm_phase(self) -> &'static str {
        match self {
            Self::Frontend => "frontend",
            Self::Sir => "sir",
        }
    }
}

/// A frontend failure that has no parser/type/HIR payload but still needs a
/// stable machine-readable identity (for example package-module resolution or
/// semantic lowering diagnostics).
///
/// `span`/`source` are `None` for the ordinary message-only sites (the code
/// carries the identity, but there is nowhere in the source to point at). A site that *does* have a location — such as
/// `E_MODULE_NOT_FOUND`, ownership refusals, or specialization limits — sets
/// both so every surface locates it instead of falling back to a zero span.
#[derive(Debug, Clone)]
pub struct FrontendMessageDiagnostic {
    pub code: String,
    pub channel: hew_types::error::DiagChannel,
    pub stage: DiagnosticSource,
    pub message: String,
    pub span: Option<Range<usize>>,
    pub source: Option<Arc<str>>,
    /// Secondary locations, each with its own file and span — an import
    /// cycle's remaining edges or an ownership refusal's provoking step.
    pub notes: Vec<FrontendMessageNote>,
    /// `= help:` lines rendered after the primary location and its notes.
    pub help: Vec<String>,
}

/// One secondary location on a [`FrontendMessageDiagnostic`] that points into
/// a *different* file than the primary span — the shape `hew-cli`'s
/// diagnostic renderer already expects for a primary/note split, but that
/// [`FrontendMessageDiagnostic`] had no way to carry until the import-cycle
/// diagnostic needed one note per remaining cycle edge.
#[derive(Debug, Clone)]
pub struct FrontendMessageNote {
    pub message: String,
    pub span: Range<usize>,
    pub source: Arc<str>,
    pub filename: String,
}

#[derive(Debug, Clone)]
pub struct FrontendDiagnostic {
    pub source: Option<Arc<str>>,
    pub filename: Option<String>,
    /// Per-note source text and filename when a secondary span belongs to a
    /// different module than the primary diagnostic.
    pub note_sources: Vec<Option<(Arc<str>, String)>>,
    pub kind: FrontendDiagnosticKind,
}

impl FrontendDiagnostic {
    /// Canonical machine-readable diagnostic code across every surface.
    #[must_use]
    pub fn code(&self) -> &str {
        match &self.kind {
            FrontendDiagnosticKind::Message(message) => &message.code,
            FrontendDiagnosticKind::Parse(error) => error.kind.as_kind_str(),
            FrontendDiagnosticKind::Type(error) => error.kind.as_kind_str(),
            FrontendDiagnosticKind::Hir(error) => error.kind.code(),
        }
    }

    /// Canonical diagnostic channel (determines exit code and text prefix).
    #[must_use]
    pub const fn channel(&self) -> hew_types::error::DiagChannel {
        match &self.kind {
            FrontendDiagnosticKind::Message(message) => message.channel,
            FrontendDiagnosticKind::Parse(_) => hew_types::error::DiagChannel::User,
            FrontendDiagnosticKind::Type(error) => error.kind.channel(),
            FrontendDiagnosticKind::Hir(error) => error.kind.channel(),
        }
    }

    /// Canonical compiler stage name (`hew-parser`, `hew-types`, `hew-hir`,
    /// `hew-sir`, or `hew-compile`).
    #[must_use]
    pub const fn source_stage(&self) -> &'static str {
        match &self.kind {
            FrontendDiagnosticKind::Message(message) => message.stage.as_source_str(),
            FrontendDiagnosticKind::Parse(_) => "hew-parser",
            FrontendDiagnosticKind::Type(_) => "hew-types",
            FrontendDiagnosticKind::Hir(_) => "hew-hir",
        }
    }

    /// What the diagnostic says, without its code, place or notes.
    #[must_use]
    pub fn text(&self) -> &str {
        match &self.kind {
            FrontendDiagnosticKind::Message(message) => &message.message,
            FrontendDiagnosticKind::Parse(error) => &error.message,
            FrontendDiagnosticKind::Type(error) => &error.message,
            FrontendDiagnosticKind::Hir(error) => &error.note,
        }
    }

    /// Primary byte span in the attributed source file, when located.
    #[must_use]
    pub fn span(&self) -> Option<Range<usize>> {
        match &self.kind {
            FrontendDiagnosticKind::Message(message) => message.span.clone(),
            FrontendDiagnosticKind::Parse(error) => Some(error.span.clone()),
            FrontendDiagnosticKind::Type(error) => Some(error.span.clone()),
            FrontendDiagnosticKind::Hir(error) => Some(error.span.clone()),
        }
    }

    pub(crate) fn coded_message(code: &str, message: impl Into<String>) -> Self {
        Self::stage_message(
            code,
            hew_types::error::DiagChannel::User,
            DiagnosticSource::Frontend,
            message,
            None,
            Vec::new(),
            Vec::new(),
        )
    }

    /// A coded message that also locates itself in source — the one shape
    /// [`FrontendMessageDiagnostic`] needs to render like a `Parse`/`Type`
    /// diagnostic instead of a zero-span message. `filename` lands on the
    /// existing outer field (the same one `parse`/`type_` already populate)
    /// rather than a new one, so the renderers' `(source, filename)` pattern
    /// keeps working unchanged.
    pub(crate) fn coded_message_at(
        code: &str,
        message: impl Into<String>,
        span: Range<usize>,
        source: impl Into<Arc<str>>,
        filename: &str,
    ) -> Self {
        Self::stage_message(
            code,
            hew_types::error::DiagChannel::User,
            DiagnosticSource::Frontend,
            message,
            Some((span, source.into(), filename.to_string())),
            Vec::new(),
            Vec::new(),
        )
    }

    /// [`Self::coded_message_at`], with secondary same-diagnostic locations
    /// (each carrying its own file) and trailing `= help:` lines.
    pub(crate) fn coded_message_with_notes(
        code: &str,
        message: impl Into<String>,
        span: Range<usize>,
        source: impl Into<Arc<str>>,
        filename: &str,
        notes: Vec<FrontendMessageNote>,
        help: Vec<String>,
    ) -> Self {
        Self::stage_message(
            code,
            hew_types::error::DiagChannel::User,
            DiagnosticSource::Frontend,
            message,
            Some((span, source.into(), filename.to_string())),
            notes,
            help,
        )
    }

    #[allow(
        clippy::too_many_arguments,
        reason = "one constructor keeps code, channel, stage, location, notes, and help coupled"
    )]
    pub(crate) fn stage_message(
        code: &str,
        channel: hew_types::error::DiagChannel,
        stage: DiagnosticSource,
        message: impl Into<String>,
        located: Option<(Range<usize>, Arc<str>, String)>,
        notes: Vec<FrontendMessageNote>,
        help: Vec<String>,
    ) -> Self {
        let (span, source, filename) = match located {
            Some((span, source, filename)) => (Some(span), Some(source), Some(filename)),
            None => (None, None, None),
        };
        Self {
            source: None,
            filename,
            note_sources: Vec::new(),
            kind: FrontendDiagnosticKind::Message(FrontendMessageDiagnostic {
                code: code.to_string(),
                channel,
                stage,
                message: message.into(),
                span,
                source,
                notes,
                help,
            }),
        }
    }

    pub(crate) fn parse(
        source: impl Into<Arc<str>>,
        filename: &str,
        diagnostic: hew_parser::ParseError,
    ) -> Self {
        Self {
            source: Some(source.into()),
            filename: Some(filename.to_string()),
            note_sources: Vec::new(),
            kind: FrontendDiagnosticKind::Parse(diagnostic),
        }
    }

    pub(crate) fn type_(
        source: Arc<str>,
        filename: &str,
        diagnostic: hew_types::TypeError,
        module_source_map: &SourceSnapshot,
    ) -> Self {
        let note_sources = diagnostic
            .notes
            .iter()
            .map(|(_, _, source_module)| match source_module.as_deref() {
                Some(hew_types::error::ROOT_NOTE_SOURCE) => Some((
                    Arc::clone(&module_source_map.root_source),
                    module_source_map.root_filename.clone(),
                )),
                Some(module) => module_source_map.source(module),
                None => None,
            })
            .collect();
        Self {
            source: Some(source),
            filename: Some(filename.to_string()),
            note_sources,
            kind: FrontendDiagnosticKind::Type(diagnostic),
        }
    }

    pub(crate) fn hir(
        source: Option<Arc<str>>,
        filename: Option<&str>,
        diagnostic: hew_hir::HirDiagnostic,
    ) -> Self {
        Self {
            source,
            filename: filename.map(str::to_string),
            note_sources: Vec::new(),
            kind: FrontendDiagnosticKind::Hir(diagnostic),
        }
    }
}

#[derive(Debug, Clone)]
pub struct FrontendFailure {
    pub message: String,
    pub diagnostics: Vec<FrontendDiagnostic>,
    /// Inputs observed before this frontend request stopped.
    pub inputs: Vec<hew_types::compile_time::CompilationInput>,
}

impl FrontendFailure {
    pub(crate) fn new(message: impl Into<String>, diagnostics: Vec<FrontendDiagnostic>) -> Self {
        Self {
            message: message.into(),
            diagnostics,
            inputs: Vec::new(),
        }
    }

    pub(crate) fn message_only(message: impl Into<String>) -> Self {
        Self::new(message, Vec::new())
    }

    pub(crate) fn coded_message(code: &str, message: impl Into<String>) -> Self {
        let message = message.into();
        Self::new(
            message.clone(),
            vec![FrontendDiagnostic::coded_message(code, message)],
        )
    }

    /// [`Self::coded_message`], with a location, secondary cross-file ones and
    /// help lines. See [`FrontendDiagnostic::coded_message_with_notes`].
    pub(crate) fn coded_message_with_notes(
        code: &str,
        message: impl Into<String>,
        span: Range<usize>,
        source: &str,
        filename: &str,
        notes: Vec<FrontendMessageNote>,
        help: Vec<String>,
    ) -> Self {
        let message = message.into();
        Self::new(
            message.clone(),
            vec![FrontendDiagnostic::coded_message_with_notes(
                code, message, span, source, filename, notes, help,
            )],
        )
    }
}

impl fmt::Display for FrontendFailure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.message.fmt(f)
    }
}

impl std::error::Error for FrontendFailure {}

/// Whether a diagnostic leaves the program accepted.
#[must_use]
pub fn is_warning_diagnostic(d: &FrontendDiagnostic) -> bool {
    match &d.kind {
        FrontendDiagnosticKind::Type(e) => e.severity == hew_types::error::Severity::Warning,
        FrontendDiagnosticKind::Parse(e) => e.severity == hew_parser::Severity::Warning,
        FrontendDiagnosticKind::Message(_) | FrontendDiagnosticKind::Hir(_) => false,
    }
}

/// Compare source paths across canonical and editor-provided spellings.
#[must_use]
pub fn paths_name_same_file(left: &Path, right: &Path) -> bool {
    left == right
        || match (std::fs::canonicalize(left), std::fs::canonicalize(right)) {
            (Ok(left), Ok(right)) => left == right,
            _ => false,
        }
}

/// The sources whose diagnostics and host operations belong to the
/// configured standard library. Classify them with the import resolver.
pub(crate) struct StdlibSources<'a> {
    roots: Vec<PathBuf>,
    documents: &'a SourceSet,
}

impl<'a> StdlibSources<'a> {
    pub(crate) fn new(options: &'a FrontendOptions) -> Self {
        Self {
            roots: options.std_roots(),
            documents: &options.documents,
        }
    }

    pub(crate) fn contains(&self, source: &Path) -> bool {
        crate::module_loader::canonical_direct_stdlib_module_for_source(
            source,
            &self.roots,
            self.documents,
        )
        .is_some()
    }

    fn same_source(&self, left: &Path, right: &Path) -> bool {
        if self.documents.uses_filesystem() {
            paths_name_same_file(left, right)
        } else {
            crate::compile_time::normalize(left) == crate::compile_time::normalize(right)
        }
    }
}

/// Remove diagnostics owned by an imported standard-library source before a
/// user-facing pipeline returns them. Users cannot act on compiler-shipped
/// implementation sites. A direct check of a file below `std/` deliberately
/// retains its diagnostics so the stdlib source gate remains authoritative.
pub(crate) fn retain_user_facing_diagnostics(
    root_filename: &str,
    stdlib: &StdlibSources<'_>,
    diagnostics: &mut Vec<FrontendDiagnostic>,
) {
    diagnostics.retain(|diagnostic| !is_stdlib_owned_diagnostic(root_filename, stdlib, diagnostic));
}

/// Whether a diagnostic belongs to an imported standard-library source rather
/// than the file being checked.
pub(crate) fn is_stdlib_owned_diagnostic(
    root_filename: &str,
    stdlib: &StdlibSources<'_>,
    diagnostic: &FrontendDiagnostic,
) -> bool {
    let Some(filename) = diagnostic.filename.as_deref() else {
        return false;
    };
    let diagnostic_path = Path::new(filename);
    !stdlib.same_source(Path::new(root_filename), diagnostic_path)
        && stdlib.contains(diagnostic_path)
}

/// If `options.warnings_as_errors` is set and `diagnostics` contains any
/// warning-severity entry, return a `FrontendFailure` that includes all
/// accumulated diagnostics.  Otherwise return `Ok(())`.
///
/// Call this in the success arm of every top-level pipeline function
/// (`check_file`, `check_program`) so the behaviour is uniform across all
/// public entry points.
pub(crate) fn fail_on_warning_diagnostics(
    diagnostics: Vec<FrontendDiagnostic>,
    options: &FrontendOptions,
) -> Result<Vec<FrontendDiagnostic>, FrontendFailure> {
    if options.warnings_as_errors && diagnostics.iter().any(is_warning_diagnostic) {
        return Err(FrontendFailure::new(
            "warnings treated as errors",
            diagnostics,
        ));
    }
    Ok(diagnostics)
}

#[derive(Debug, Clone, Default)]
pub struct CheckOutput {
    pub inputs: Vec<hew_types::compile_time::CompilationInput>,
    pub diagnostics: Vec<FrontendDiagnostic>,
    /// Diagnostic-only stack-allocation hints emitted by the checker's
    /// escape-analysis pass. Surfaced behind `hew check --show-stack-hints`.
    /// Empty when type-checking failed before the walker ran.
    pub stack_hints: Vec<hew_types::check::StackHint>,
    /// Source content of the checked file, used for line/column mapping in
    /// `hew query cow` output. Empty when type-checking is skipped.
    /// Source text of the checked file, retained so the CLI can render
    /// `--show-stack-hints` / `hew query cow` lines with `file:line:col` attribution.
    /// Empty when the input could not be loaded.
    pub source: String,
}

/// Source text and routing from one frontend admission, shared by diagnostic stages.
#[derive(Debug)]
pub struct SourceSnapshot {
    pub(crate) root_source: Arc<str>,
    pub(crate) root_filename: String,
    pub(crate) modules: HashMap<String, (Arc<str>, String)>,
    pub(crate) documents: SourceSet,
}

impl SourceSnapshot {
    /// Construct a snapshot containing only a root source unit.
    #[must_use]
    pub fn root_only(source: impl Into<Arc<str>>, filename: impl Into<String>) -> Self {
        Self {
            root_source: source.into(),
            root_filename: filename.into(),
            modules: HashMap::default(),
            documents: SourceSet::in_memory(),
        }
    }

    /// Input fingerprints observed in this admission, including failed reads.
    #[must_use]
    pub fn inputs(&self) -> Vec<hew_types::compile_time::CompilationInput> {
        self.documents.inputs()
    }

    /// What this admission asked the file system. See [`crate::Observation`].
    #[must_use]
    pub fn observations(&self) -> Vec<crate::Observation> {
        self.documents.observations()
    }

    /// The checked root text and its diagnostic label.
    #[must_use]
    pub fn root(&self) -> (&str, &str) {
        (&self.root_source, &self.root_filename)
    }

    /// Authored module and per-file aliases, all referring to admitted text.
    #[must_use]
    pub fn modules(&self) -> &HashMap<String, (Arc<str>, String)> {
        &self.modules
    }

    /// Lint directives use the same file and module aliases as diagnostics.
    pub(crate) fn lint_sources(&self) -> hew_types::LintSources {
        let mut sources = hew_types::LintSources::new();
        sources.set_root(Arc::clone(&self.root_source));
        let root = self
            .documents
            .input_identity(Path::new(&self.root_filename));
        if let Some(file) = self.documents.std_file(&root) {
            sources.set_scans(None, Arc::clone(&file.scans));
        }
        for (module, (text, filename)) in &self.modules {
            sources.set_module(module.clone(), Arc::clone(text));
            if let Some(file) = self.documents.std_file(Path::new(filename)) {
                sources.set_scans(Some(module), Arc::clone(&file.scans));
            }
        }
        sources
    }

    /// The admitted text and file name of the unit that declares a function,
    /// when it is known.
    #[must_use]
    pub fn unit_source(
        &self,
        origin: &hew_sir::FunctionSourceOrigin,
    ) -> Option<(Arc<str>, String)> {
        match origin {
            hew_sir::FunctionSourceOrigin::RootUnit => {
                Some((Arc::clone(&self.root_source), self.root_filename.clone()))
            }
            hew_sir::FunctionSourceOrigin::Foreign(module) => self.source(module),
            hew_sir::FunctionSourceOrigin::Unknown => None,
        }
    }

    pub(crate) fn source(&self, origin: &str) -> Option<(Arc<str>, String)> {
        self.modules.get(origin).cloned().or_else(|| {
            let path = Path::new(origin);
            self.documents
                .admitted_diagnostic_text(path)
                .map(|source| (source, display_path(self.documents.diagnostic_path(path))))
        })
    }
}

#[must_use]
pub fn line_map_from_source(source: &str) -> Vec<usize> {
    let mut map = vec![0usize];
    let bytes = source.as_bytes();
    for (i, &byte) in bytes.iter().enumerate() {
        if byte == b'\n' {
            map.push(i + 1);
        }
    }
    map
}

pub(crate) fn merge_prior_diagnostics(
    mut prior: Vec<FrontendDiagnostic>,
    mut failure: FrontendFailure,
) -> FrontendFailure {
    prior.extend(failure.diagnostics);
    failure.diagnostics = prior;
    failure
}

/// Strip Windows' extended-length verbatim prefix (`\\?\`, or `\\?\UNC\` for
/// a UNC share) from a path's rendered form.
///
/// `Path::canonicalize()` returns this form on Windows so a map key dedupes
/// reliably against symlinks and relative spellings, but a user never typed
/// it and a diagnostic must not show it. This only ever changes the display
/// string a caller renders; the canonical path itself remains the identity
/// key everywhere it is used for routing or lookup.
#[must_use]
pub fn display_path(path: &Path) -> String {
    let text = path.display().to_string();
    text.strip_prefix(r"\\?\UNC\")
        .map(|rest| format!(r"\\{rest}"))
        .or_else(|| text.strip_prefix(r"\\?\").map(str::to_string))
        .unwrap_or(text)
}

/// `path` as Hew suggests it to people or writes it to `hew.toml` and
/// `hew.lock`: [`display_path`] with `/` between components, which every
/// platform reads, so a suggestion can be pasted anywhere and a manifest
/// moves between hosts. Windows allows no `\` in a name, so there every
/// `\` is a separator.
#[must_use]
pub fn portable_path(path: &Path) -> String {
    let text = display_path(path);
    if cfg!(windows) {
        text.replace('\\', "/")
    } else {
        text
    }
}

pub(crate) fn build_module_source_map(
    program: &Program,
    root_source: &str,
    root_filename: &str,
    documents: &SourceSet,
) -> SourceSnapshot {
    let root_source = documents
        .read_text(Path::new(root_filename))
        .unwrap_or_else(|_| Arc::from(root_source));
    let mut snapshot = SourceSnapshot {
        root_source,
        // A fence that imports its own module needs a distinct root for
        // resolution. Its source locations still belong to the document.
        root_filename: documents
            .standalone_origin(Path::new(root_filename))
            .map_or_else(|| root_filename.to_string(), display_path),
        modules: HashMap::default(),
        documents: documents.clone(),
    };
    let Some(ref module_graph) = program.module_graph else {
        return snapshot;
    };

    let source_entry = |path: &Path| {
        let text = documents
            .admitted_text(path)
            .or_else(|| read_source(documents, path).ok())?;
        let label = documents.std_file(path).map_or_else(
            || display_path(path),
            |file| file.display.get_or_init(|| display_path(path)).clone(),
        );
        Some((text, label))
    };
    let map = &mut snapshot.modules;
    for mod_id in &module_graph.topo_order {
        if *mod_id == module_graph.root {
            continue;
        }
        let Some(module) = module_graph.modules.get(mod_id) else {
            continue;
        };
        let Some(path) = module.source_paths.first() else {
            // A prelude module attached without a search path carries its
            // compiled-in source instead.
            if let [std, leaf] = mod_id.segments.as_slice() {
                if let Some((_, text)) = hew_types::stdlib_authority::IMPLICIT_PRELUDE_STD_SOURCES
                    .iter()
                    .find(|(name, _)| std.as_str() == "std" && *name == leaf.as_str())
                {
                    map.insert(
                        mod_id.dotted(),
                        (Arc::from(*text), format!("std/{leaf}.hew")),
                    );
                }
            }
            continue;
        };
        if let Some(entry) = source_entry(path) {
            map.insert(mod_id.dotted(), entry);
        }
        // Per-file routing entries: a directory module's
        // item spans are file-relative offsets, so the checker routes a
        // diagnostic on a peer-file item by the file's own path token. Every
        // source file of every module resolves under that token. The map key
        // stays the canonical spelling (identity, joined against elsewhere);
        // only the rendered label is stripped.
        for path in &module.source_paths {
            let key = path.display().to_string();
            if map.contains_key(&key) {
                continue;
            }
            if let Some(entry) = source_entry(path) {
                map.insert(key, entry);
            }
        }
    }
    snapshot
}

pub(crate) fn macro_type_origin(
    program: &Program,
    definitions: &hew_types::DefTable,
    mut diagnostic: hew_types::TypeError,
) -> hew_types::TypeError {
    let original_file = diagnostic_source_file(definitions, diagnostic.source_module.as_deref());
    // Expansion attribution may fall back to the whole invocation. Such an
    // origin is useful for reporting, but is not an exact editable range.
    diagnostic.fixes.retain(|fix| {
        fix.edits.iter().all(|edit| {
            original_file
                .and_then(|file| {
                    program
                        .expansions
                        .source_origin(file, &(edit.span.start..edit.span.end))
                })
                .is_none()
        })
    });
    if let Some((path, span)) =
        original_file.and_then(|file| program.expansions.source_origin(file, &diagnostic.span))
    {
        diagnostic.fixes.clear();
        if let Some((invocation_path, invocation_span)) = original_file
            .and_then(|file| program.expansions.invocation_origin(file, &diagnostic.span))
        {
            diagnostic.notes.push((
                invocation_span,
                "in this macro invocation".into(),
                Some(invocation_path.display().to_string()),
            ));
        }
        diagnostic.span = span;
        diagnostic.source_module = Some(path.display().to_string());
    }
    for (span, _, source) in &mut diagnostic.notes {
        let file = source.as_deref().map_or(original_file, |source| {
            diagnostic_source_file(definitions, Some(source))
        });
        if let Some((path, original)) =
            file.and_then(|file| program.expansions.source_origin(file, span))
        {
            *span = original;
            *source = Some(path.display().to_string());
        }
    }
    diagnostic
}

fn diagnostic_source_file<'a>(
    definitions: &'a hew_types::DefTable,
    origin: Option<&str>,
) -> Option<&'a Path> {
    let module = match origin {
        Some(origin) => definitions
            .module_for_source(Path::new(origin))
            .or_else(|| definitions.module_for_path(origin)),
        None => definitions.root_module(),
    }?;
    definitions.module_source(module)
}

pub(crate) fn type_diagnostic_to_frontend(
    diagnostic: hew_types::TypeError,
    sources: &SourceSnapshot,
) -> FrontendDiagnostic {
    let (source, filename) = diagnostic
        .source_module
        .as_deref()
        .and_then(|origin| sources.source(origin))
        .unwrap_or_else(|| {
            (
                Arc::clone(&sources.root_source),
                sources.root_filename.clone(),
            )
        });
    FrontendDiagnostic::type_(source, &filename, diagnostic, sources)
}

fn hir_diagnostic_to_frontend(
    diagnostic: hew_hir::HirDiagnostic,
    sources: &SourceSnapshot,
) -> FrontendDiagnostic {
    let source = match diagnostic.source_module.as_deref() {
        None => Some((
            Arc::clone(&sources.root_source),
            sources.root_filename.clone(),
        )),
        Some(module) => sources.source(module),
    };
    match source {
        Some((source, filename)) => {
            FrontendDiagnostic::hir(Some(source), Some(&filename), diagnostic)
        }
        None => FrontendDiagnostic::hir(None, None, diagnostic),
    }
}

/// Route HIR diagnostics through the exact source context admitted by the frontend.
/// Unknown foreign origins remain unavailable rather than using the root file.
#[must_use]
pub fn hir_diagnostics_to_frontend(
    diagnostics: Vec<hew_hir::HirDiagnostic>,
    sources: &SourceSnapshot,
) -> Vec<FrontendDiagnostic> {
    diagnostics
        .into_iter()
        .map(|diagnostic| hir_diagnostic_to_frontend(diagnostic, sources))
        .collect()
}

/// Metadata row for a diagnostic code authored by [`crate::session_error_to_frontend`]
/// or the frontend admission pipeline, consumed by `xtask diagnostics-docs`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DiagnosticCodeDoc {
    pub code: &'static str,
    pub channel: hew_types::error::DiagChannel,
    pub stage: DiagnosticSource,
    pub summary: &'static str,
}

/// Non-HIR, non-`E_OWN_*` diagnostic codes emitted by [`session_error_to_frontend`].
/// Every `E_OWN_*` code comes from [`hew_sir::SirOwnershipError::ALL`], and every
/// HIR code comes from [`hew_hir::HirDiagnosticKind::code`].
pub const SESSION_DIAGNOSTIC_DOCS: &[DiagnosticCodeDoc] = &[
    DiagnosticCodeDoc {
        code: "E_LIMIT_SPECIALIZATION",
        channel: hew_types::error::DiagChannel::Limitation,
        stage: DiagnosticSource::Sir,
        summary: "Generic specialization or polymorphic recursion exceeded the finite instance, type-depth, or type-complexity cap.",
    },
    DiagnosticCodeDoc {
        code: "E_MUST_CONSUME",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Sir,
        summary: "Linear value remained unconsumed at a normal scope exit or overwrite.",
    },
    DiagnosticCodeDoc {
        code: "E_ABANDON_MOVES_SELF",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Sir,
        summary: "Abandonment action moves `self` whole instead of destructuring or borrowing it.",
    },
    DiagnosticCodeDoc {
        code: "E_RECEIVER_AMBIGUOUS",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Sir,
        summary: "Consuming method of a linear type releases a binding that may hold its receiver or another linear value.",
    },
    DiagnosticCodeDoc {
        code: "E_SOURCE_SELECTION",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Requested entry, host export, or live submission root could not be selected.",
    },
    DiagnosticCodeDoc {
        code: "E_SIR_ICE",
        channel: hew_types::error::DiagChannel::Internal,
        stage: DiagnosticSource::Sir,
        summary: "Semantic lowering encountered an internal compiler invariant violation.",
    },
    DiagnosticCodeDoc {
        code: "E_SIR_VERIFY",
        channel: hew_types::error::DiagChannel::Internal,
        stage: DiagnosticSource::Sir,
        summary: "Lowered SIR failed structural or semantic invariant verification.",
    },
];

/// Frontend module-resolution, manifest, and host-admission codes authored by `hew-compile`.
pub const FRONTEND_DIAGNOSTIC_DOCS: &[DiagnosticCodeDoc] = &[
    DiagnosticCodeDoc {
        code: "E_MODULE_NOT_FOUND",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Imported module could not be resolved on any configured search path.",
    },
    DiagnosticCodeDoc {
        code: "E_ENTRY_FILE_IMPORT",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Import named a directory module's entry file instead of the directory itself.",
    },
    DiagnosticCodeDoc {
        code: "E_PEER_IMPORT",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Import named a peer file inside a directory module directly.",
    },
    DiagnosticCodeDoc {
        code: "E_IMPORT_AMBIGUOUS",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Import path resolved to more than one candidate module file.",
    },
    DiagnosticCodeDoc {
        code: "E_IMPORT_CYCLE",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Module imports form a dependency cycle.",
    },
    DiagnosticCodeDoc {
        code: "E_IMPORT_PATH_SEPARATOR",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Quoted file import used an invalid path separator.",
    },
    DiagnosticCodeDoc {
        code: "E_PACKAGE_ROOT_MISSING",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Declared package root file or directory does not exist.",
    },
    DiagnosticCodeDoc {
        code: "E_PACKAGE_MANIFEST",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Package manifest (`hew.toml`) could not be read or validated.",
    },
    DiagnosticCodeDoc {
        code: "E_COMPILER_VERSION",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Package manifest requires a different Hew compiler version.",
    },
    DiagnosticCodeDoc {
        code: "E_INCLUDE_OUTSIDE_PACKAGE",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Compile-time include path escapes the enclosing package directory.",
    },
    DiagnosticCodeDoc {
        code: "E_INCLUDE_NOT_FOUND",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Compile-time include target file was not found.",
    },
    DiagnosticCodeDoc {
        code: "E_CONFINED_AUTHORITY",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Confined host admission refused a disallowed ambient authority.",
    },
    DiagnosticCodeDoc {
        code: "E_CONFINED_INDIRECT_CALL",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Confined host admission refused an unverified indirect call.",
    },
    DiagnosticCodeDoc {
        code: "E_GENERATE_ENTRY",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Generate-mode admission requires a valid entry declaration.",
    },
    DiagnosticCodeDoc {
        code: "E_GENERATE_EXTERN",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Generate-mode admission refused an `extern` declaration.",
    },
    DiagnosticCodeDoc {
        code: "E_GENERATE_HOST_OPERATION",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Generate-mode admission refused a host I/O or ambient operation.",
    },
    DiagnosticCodeDoc {
        code: "E_GENERATE_INDIRECT_CALL",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Generate-mode admission refused an indirect call across the host boundary.",
    },
    DiagnosticCodeDoc {
        code: "E_GENERATE_TYPECHECK_REQUIRED",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Generate-mode admission requires full type checking.",
    },
    DiagnosticCodeDoc {
        code: "E_DETERMINISTIC_ENTRY",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Deterministic host admission requires a valid entry declaration.",
    },
    DiagnosticCodeDoc {
        code: "E_DETERMINISTIC_HOST_OPERATION",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Deterministic host admission refused a non-deterministic host operation.",
    },
    DiagnosticCodeDoc {
        code: "E_DETERMINISTIC_INDIRECT_CALL",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Deterministic host admission refused an unverified indirect call.",
    },
    DiagnosticCodeDoc {
        code: "E_DETERMINISTIC_TYPECHECK_REQUIRED",
        channel: hew_types::error::DiagChannel::User,
        stage: DiagnosticSource::Frontend,
        summary: "Deterministic host admission requires full type checking.",
    },
];

/// Single authority converting any [`crate::SessionError`] into surface-ready
/// [`FrontendDiagnostic`] records carrying exact code, channel, stage, and span.
///
/// Every consumer (CLI text, CLI `--format=json`, LSP, WASM playground, WASM
/// sandbox, and live frontend) calls this conversion rather than maintaining
/// its own `SessionError` classification or `E_SIR_VERIFY` fallback.
#[must_use]
pub fn session_error_to_frontend(
    error: crate::SessionError,
    sources: &SourceSnapshot,
) -> Vec<FrontendDiagnostic> {
    use hew_sir::SirLoweringError;
    use hew_types::error::DiagChannel;

    match error {
        crate::SessionError::Hir(diagnostics) => hir_diagnostics_to_frontend(diagnostics, sources),
        crate::SessionError::Ownership(diagnostics) => {
            ownership_diagnostics_to_frontend(diagnostics, sources)
        }
        crate::SessionError::Refusals(refusals) => refusals_to_frontend(refusals, sources),
        crate::SessionError::Semantic(diagnostics) => {
            let message = crate::SessionError::Semantic(diagnostics).to_string();
            vec![FrontendDiagnostic::stage_message(
                "E_SIR_VERIFY",
                DiagChannel::Internal,
                DiagnosticSource::Sir,
                message,
                None,
                Vec::new(),
                Vec::new(),
            )]
        }
        crate::SessionError::Selection(message) => vec![FrontendDiagnostic::stage_message(
            "E_SOURCE_SELECTION",
            DiagChannel::User,
            DiagnosticSource::Frontend,
            message,
            None,
            Vec::new(),
            Vec::new(),
        )],
        crate::SessionError::Lowering { error, site, .. } => {
            let (channel, code, message, ownership_span, ownership_step, help) = match error {
                SirLoweringError::Internal(message) => (
                    DiagChannel::Internal,
                    "E_SIR_ICE",
                    message,
                    None,
                    None,
                    Vec::new(),
                ),
                SirLoweringError::Limit(message) => (
                    DiagChannel::Limitation,
                    "E_LIMIT_SPECIALIZATION",
                    message,
                    None,
                    None,
                    Vec::new(),
                ),
                SirLoweringError::Ownership {
                    kind,
                    message,
                    span,
                    detail,
                } => {
                    let detail = detail.map(|detail| *detail).unwrap_or_default();
                    (
                        DiagChannel::User,
                        kind.code(),
                        message,
                        span,
                        detail.step,
                        detail.help,
                    )
                }
            };
            let located = site.and_then(|site| {
                let (source, filename) = sources.unit_source(&site.source)?;
                let span = ownership_span.unwrap_or(site.span);
                Some((span, source, filename))
            });
            let notes = match (&located, ownership_step) {
                (Some((_, source, filename)), Some(step)) => vec![FrontendMessageNote {
                    message: step.message,
                    span: step.span,
                    source: Arc::clone(source),
                    filename: filename.clone(),
                }],
                _ => Vec::new(),
            };
            vec![FrontendDiagnostic::stage_message(
                code,
                channel,
                DiagnosticSource::Sir,
                message,
                located,
                notes,
                help,
            )]
        }
    }
}

/// Locate each ownership refusal in the file that declares its function.
#[must_use]
pub fn refusals_to_frontend(
    refusals: Vec<hew_sir::SirSourceRefusal>,
    sources: &SourceSnapshot,
) -> Vec<FrontendDiagnostic> {
    refusals
        .into_iter()
        .map(|refusal| {
            let code = refusal.kind.code();
            let located = refusal
                .span
                .zip(sources.unit_source(&refusal.source))
                .map(|(span, (source, filename))| (span, source, filename));
            let notes = match &located {
                Some((_, source, filename)) => {
                    let step = refusal.step.map(|note| FrontendMessageNote {
                        message: note.message,
                        span: note.span,
                        source: Arc::clone(source),
                        filename: filename.clone(),
                    });
                    step.into_iter().collect()
                }
                None => Vec::new(),
            };
            FrontendDiagnostic::stage_message(
                code,
                hew_types::error::DiagChannel::User,
                DiagnosticSource::Sir,
                refusal.message,
                located,
                notes,
                refusal.help,
            )
        })
        .collect()
}

/// A user-channel SIR finding located in its function's source unit.
fn sir_user_diagnostic(
    code: &'static str,
    message: String,
    span: std::ops::Range<usize>,
    source_origin: &hew_sir::FunctionSourceOrigin,
    sources: &SourceSnapshot,
) -> FrontendDiagnostic {
    let located = sources
        .unit_source(source_origin)
        .map(|(source, filename)| (span, source, filename));
    FrontendDiagnostic::stage_message(
        code,
        hew_types::error::DiagChannel::User,
        DiagnosticSource::Sir,
        message,
        located,
        Vec::new(),
        Vec::new(),
    )
}

fn unconsumed_linear_message(binding: Option<&str>, within: Option<&str>) -> String {
    let message = match binding {
        None => "linear value must be consumed before this normal exit".to_string(),
        // The stream or iterator a `for` loop owns, left with unread
        // elements by an early exit.
        Some(binding) if binding.starts_with("__hew_for_iter_") => {
            "the stream or iterator this `for` loop reads may still hold linear elements \
             at this exit; read a stream, generator or `Vec` iterator to its end, or call \
             `next` on another iterator and consume it after the loop"
                .to_string()
        }
        Some(binding) => {
            format!("linear value `{binding}` must be consumed before this normal exit")
        }
    };
    match within {
        Some(within) => format!("{message} of `{within}`"),
        None => message,
    }
}

/// Attribute ownership findings using the same admitted source text as type checking.
#[must_use]
pub fn ownership_diagnostics_to_frontend(
    diagnostics: Vec<hew_sir::SirDiagnostic>,
    sources: &SourceSnapshot,
) -> Vec<FrontendDiagnostic> {
    diagnostics
        .into_iter()
        .map(|diagnostic| match diagnostic.kind {
            hew_sir::SirDiagnosticKind::ReceiverAmbiguous {
                binding,
                span,
                source_origin,
            } => {
                let holder = binding
                    .map_or_else(|| "a binding".to_string(), |binding| format!("`{binding}`"));
                let message = format!(
                    "this method consumes its receiver, but {holder} may hold either the \
                     receiver or another linear value where a fault would release it; \
                     consume {holder} before anything can fail, or keep the receiver and \
                     the other value in separate bindings"
                );
                let located = sources
                    .unit_source(&source_origin)
                    .map(|(source, filename)| (span, source, filename));
                FrontendDiagnostic::stage_message(
                    "E_RECEIVER_AMBIGUOUS",
                    hew_types::error::DiagChannel::User,
                    DiagnosticSource::Sir,
                    message,
                    located,
                    Vec::new(),
                    Vec::new(),
                )
            }
            hew_sir::SirDiagnosticKind::AbandonMovesSelf {
                method,
                span,
                source_origin,
            } => sir_user_diagnostic(
                "E_ABANDON_MOVES_SELF",
                format!(
                    "abandonment action `{method}` cannot move `self` whole; destructure it or borrow it instead"
                ),
                span,
                &source_origin,
                sources,
            ),
            hew_sir::SirDiagnosticKind::UnconsumedLinearField {
                owner,
                field,
                method,
                span,
                source_origin,
            } => sir_user_diagnostic(
                "E_MUST_CONSUME",
                format!(
                    "linear field `{field}` of `{owner}` must be consumed before `{method}` returns"
                ),
                span,
                &source_origin,
                sources,
            ),
            hew_sir::SirDiagnosticKind::UnconsumedLinear {
                binding,
                within,
                span,
                source_origin,
                ..
            } => {
                let message = unconsumed_linear_message(binding.as_deref(), within.as_deref());
                let located = sources
                    .unit_source(&source_origin)
                    .map(|(source, filename)| (span, source, filename));
                FrontendDiagnostic::stage_message(
                    "E_MUST_CONSUME",
                    hew_types::error::DiagChannel::User,
                    DiagnosticSource::Sir,
                    message,
                    located,
                    Vec::new(),
                    vec!["on every path, call a method that takes `consume self`, pass the \
                          value on, or return it"
                        .to_string()],
                )
            }
            _ => unreachable!("SessionError::Ownership contains source ownership findings"),
        })
        .collect()
}

#[cfg(test)]
mod session_error_totality_tests {
    use rustc_hash::FxHashSet as HashSet;

    use super::*;
    use crate::SessionError;
    use hew_hir::{HirDiagnostic, HirDiagnosticKind};
    use hew_sir::{
        FunctionSourceOrigin, SirDiagnostic, SirDiagnosticKind, SirLoweringError,
        SirOwnershipError, SirRefusalNote, SirSourceRefusal, SourceSite,
    };
    use hew_types::error::DiagChannel;

    fn test_sources() -> SourceSnapshot {
        SourceSnapshot::root_only("fn main() {\n    let x = 1;\n}\n", "main.hew")
    }

    fn verify_frontend_diagnostic(
        diagnostic: &FrontendDiagnostic,
        documented_codes: &HashSet<&'static str>,
    ) {
        let code = diagnostic.code();
        assert!(!code.is_empty(), "empty diagnostic code: {diagnostic:?}");
        assert!(
            !code.chars().any(char::is_whitespace) && !code.contains('{'),
            "diagnostic code must be a canonical token: {code:?}"
        );
        assert_ne!(code, "E_HIR", "phantom E_HIR must never be produced");
        assert!(
            DiagChannel::ALL.contains(&diagnostic.channel()),
            "invalid channel for {code}"
        );
        assert!(
            matches!(
                diagnostic.source_stage(),
                "hew-parser" | "hew-types" | "hew-hir" | "hew-sir" | "hew-compile"
            ),
            "unexpected source stage {} for {code}",
            diagnostic.source_stage()
        );
        assert!(
            documented_codes.contains(code),
            "session_error_to_frontend code `{code}` is missing from generated diagnostic docs"
        );
    }

    /// Exhaustively covers every [`SessionError`] variant and every
    /// [`HirDiagnosticKind`] / [`SirOwnershipError`] sub-variant so no new
    /// failure path can silently collapse to a fallback code or skip docs.
    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive totality test exercises every SessionError variant in one pass"
    )]
    fn session_error_to_frontend_covers_every_variant_with_canonical_code_channel_and_docs() {
        let sources = test_sources();
        let documented_codes: HashSet<&'static str> = SESSION_DIAGNOSTIC_DOCS
            .iter()
            .map(|doc| doc.code)
            .chain(SirOwnershipError::ALL.iter().map(|kind| kind.code()))
            .chain(
                HirDiagnosticKind::all_sample_variants()
                    .iter()
                    .map(HirDiagnosticKind::code),
            )
            .collect();

        let root_site = SourceSite {
            span: 16..26,
            source: FunctionSourceOrigin::RootUnit,
        };
        let step = SirRefusalNote {
            span: 16..21,
            message: "value moved here".into(),
        };

        let mut cases: Vec<(SessionError, Option<Range<usize>>)> = Vec::new();

        // 1. SessionError::Hir — every HirDiagnosticKind variant.
        for kind in HirDiagnosticKind::all_sample_variants() {
            assert_ne!(
                kind.code(),
                "E_CONST_INITIALIZER",
                "HIR must not duplicate checker E_CONST_INITIALIZER"
            );
            cases.push((
                SessionError::Hir(vec![HirDiagnostic::new(kind, 16..26, "hir probe")]),
                Some(16..26),
            ));
        }

        // 2. SessionError::Ownership — UnconsumedLinear, ReceiverAmbiguous.
        cases.push((
            SessionError::Ownership(vec![SirDiagnostic {
                function: "main".into(),
                callable: None,
                kind: SirDiagnosticKind::ReceiverAmbiguous {
                    binding: Some("chosen".into()),
                    span: 16..26,
                    source_origin: FunctionSourceOrigin::RootUnit,
                },
            }]),
            Some(16..26),
        ));
        cases.push((
            SessionError::Ownership(vec![SirDiagnostic {
                function: "main".into(),
                callable: None,
                kind: SirDiagnosticKind::UnconsumedLinear {
                    binding: Some("token".into()),
                    within: None,
                    temporary: None,
                    span: 16..26,
                    source_origin: FunctionSourceOrigin::RootUnit,
                },
            }]),
            Some(16..26),
        ));
        // 3. SessionError::Refusals — every SirOwnershipError variant.
        for &kind in SirOwnershipError::ALL {
            cases.push((
                SessionError::Refusals(vec![SirSourceRefusal {
                    help: Vec::new(),
                    kind,
                    message: format!("refusal for {}", kind.code()),
                    source: FunctionSourceOrigin::RootUnit,
                    span: Some(16..26),
                    step: Some(step.clone()),
                }]),
                Some(16..26),
            ));
        }

        // 4. SessionError::Lowering — Internal, Limit, and every Ownership kind (located + unlocated).
        cases.push((
            SessionError::Lowering {
                callable: None,
                error: SirLoweringError::Internal("invariant probe".into()),
                site: Some(root_site.clone()),
            },
            Some(16..26),
        ));
        cases.push((
            SessionError::Lowering {
                callable: None,
                error: SirLoweringError::Limit("specialization cap exceeded".into()),
                site: Some(root_site.clone()),
            },
            Some(16..26),
        ));
        cases.push((
            SessionError::Lowering {
                callable: None,
                error: SirLoweringError::Limit("unlocated limit".into()),
                site: None,
            },
            None,
        ));
        for &kind in SirOwnershipError::ALL {
            cases.push((
                SessionError::Lowering {
                    callable: None,
                    error: SirLoweringError::Ownership {
                        kind,
                        message: format!("lowering ownership {}", kind.code()),
                        span: Some(16..26),
                        detail: hew_sir::SirRefusalDetail::step(
                            step.span.clone(),
                            step.message.clone(),
                        ),
                    },
                    site: Some(root_site.clone()),
                },
                Some(16..26),
            ));
        }

        // 5. SessionError::Semantic — SIR structural verification failure.
        cases.push((
            SessionError::Semantic(vec![SirDiagnostic {
                function: "main".into(),
                callable: None,
                kind: SirDiagnosticKind::DuplicateFunctionName("main".into()),
            }]),
            None,
        ));

        // 6. SessionError::Selection — entry/root selection error.
        cases.push((SessionError::Selection("no selectable root".into()), None));

        // Compile-time exhaustiveness guard over every SessionError arm.
        let mut saw = [false; 6];
        for (error, expected_span) in cases {
            match &error {
                SessionError::Hir(_) => saw[0] = true,
                SessionError::Ownership(_) => saw[1] = true,
                SessionError::Refusals(_) => saw[2] = true,
                SessionError::Lowering { .. } => saw[3] = true,
                SessionError::Semantic(_) => saw[4] = true,
                SessionError::Selection(_) => saw[5] = true,
            }
            let is_limit = matches!(
                &error,
                SessionError::Lowering {
                    error: SirLoweringError::Limit(_),
                    ..
                }
            );
            let diagnostics = session_error_to_frontend(error, &sources);
            assert_eq!(diagnostics.len(), 1);
            let diag = &diagnostics[0];
            verify_frontend_diagnostic(diag, &documented_codes);
            assert_eq!(
                diag.span(),
                expected_span,
                "span mismatch for {}",
                diag.code()
            );
            if is_limit {
                assert_eq!(diag.code(), "E_LIMIT_SPECIALIZATION");
                assert_eq!(diag.channel(), DiagChannel::Limitation);
                assert_eq!(diag.source_stage(), "hew-sir");
            }
        }
        assert!(
            saw.iter().all(|&seen| seen),
            "every SessionError variant must be exercised: {saw:?}"
        );
    }
}

#[cfg(test)]
mod portable_path_tests {
    use std::path::Path;

    use super::portable_path;

    #[test]
    fn a_suggested_path_is_spelled_with_forward_slashes() {
        let joined = Path::new("..").join("ws").join("util");
        assert_eq!(portable_path(&joined), "../ws/util");
        #[cfg(windows)]
        {
            assert_eq!(portable_path(Path::new(r"\\?\C:\src\pkg")), "C:/src/pkg");
            assert_eq!(
                portable_path(Path::new(r"\\?\UNC\host\share\pkg")),
                "//host/share/pkg"
            );
        }
    }
}
