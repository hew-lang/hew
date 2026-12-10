//! Frontend helpers for check/eval paths that still need parser/typechecker
//! diagnostics while execution subcommands are cut over to Rust codegen.

#[cfg(test)]
use std::fs;
#[cfg(test)]
use std::path::Path;
use std::path::PathBuf;

#[cfg(test)]
use std::collections::{HashMap, HashSet};

use hew_compile::{FrontendDiagnostic, FrontendDiagnosticKind, FrontendOptions};

#[cfg(test)]
use hew_compile::{
    build_module_graph as frontend_build_module_graph,
    inject_implicit_imports as frontend_inject_implicit_imports,
    line_map_from_source as frontend_line_map_from_source, parse_source as frontend_parse_source,
    typecheck_program as frontend_typecheck_program,
};
#[cfg(test)]
use hew_parser::ast::{ImportDecl, Item, Spanned};

use crate::target::TargetSpec;

#[derive(Debug, Clone, Default)]
pub struct CompileOptions {
    /// Explicit source overlays consumed by the ordinary frontend resolver.
    pub documents: hew_compile::SourceSet,
    pub opt_level: Option<hew_codegen_rs::OptLevel>,
    /// Write the shared source coverage map and instrument block entries.
    pub coverage_map: Option<PathBuf>,
    pub no_typecheck: bool,
    pub werror: bool,
    pub target: Option<String>,
    /// Override the package search directory (default: `.hew/packages/`).
    pub pkg_path: Option<PathBuf>,
    /// Anchor an in-memory compile to a specific project directory so that
    /// manifest-aware import resolution matches `compile_file` behaviour.
    pub project_dir: Option<PathBuf>,
    /// Exact standard-library and global-module roots for synthetic sources.
    pub module_search_paths: Option<Vec<PathBuf>>,
    /// Exact source occurrence selected as the process entry by `hew test`.
    pub entry_selection: Option<hew_types::DeclarationOccurrence>,
    /// Test functions selected for one shared dispatcher, in ordinal order.
    pub test_entry_selections: Vec<hew_types::DeclarationOccurrence>,
    /// Compile-time admission for entries run on the deterministic driver.
    pub host_admission: hew_compile::HostAdmission,
    /// Canonical `<stem>.hew` production peer for a selected test root.
    pub companion: Option<PathBuf>,
    /// Compile a synthetic `hew eval` REPL fragment rather than a finished
    /// program, suppressing the whole-program completeness lints. See
    /// [`hew_compile::FrontendOptions::repl_fragment`]. Only the eval paths
    /// set this; `hew check`/`hew build` leave it `false`.
    pub repl_fragment: bool,
    /// Per-lint reporting levels resolved from the CLI `--allow` / `--warn` /
    /// `--deny` flags (see [`crate::args::CommonBuildArgs`]). Threaded into
    /// [`hew_compile::FrontendOptions::lint_levels`]. Defaults to every lint's
    /// built-in level.
    pub lint_levels: hew_types::LintLevels,
    /// How a native build links the Hew runtime (`--link`, `--rpath`).
    pub link: crate::link::LinkOptions,
}

/// The source path a program's debug info names: absolute, so the compile
/// unit's directory resolves from any working directory, then rewritten by the
/// active `--trim-paths` / `--remap-path-prefix` policy.
pub(crate) fn debug_source_path(path: &std::path::Path) -> PathBuf {
    let absolute = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
    hew_compile::display_source_path(&absolute)
}

/// Each rewritten source prefix as (spelling in the debug info, real
/// directory), the pairs a debugger maps back with gdb's `set
/// substitute-path` or lldb's `target.source-map`. Empty when no prefix is
/// rewritten.
pub(crate) fn debugger_source_map() -> Vec<(PathBuf, PathBuf)> {
    let mut map: Vec<(PathBuf, PathBuf)> = Vec::new();
    for (source, display) in hew_compile::source_path_policy().prefixes() {
        // The policy holds a lexical and a canonical spelling of each root;
        // the debugger needs one real directory per rewritten prefix.
        if source.is_dir() && !map.iter().any(|(seen, _)| seen == display) {
            map.push((display.to_path_buf(), source.to_path_buf()));
        }
    }
    map
}

/// Tell the person running `hew build -g` how to point a debugger at sources
/// whose paths the build rewrote.
pub(crate) fn print_debugger_source_map() {
    for (display, real) in debugger_source_map() {
        let (display, real) = (display.display(), real.display());
        eprintln!(
            "   Sources {display} -> {real} (gdb: set substitute-path {display} {real}; \
             lldb: settings set target.source-map {display} {real})"
        );
    }
}

pub(crate) fn frontend_options(target: &TargetSpec, options: &CompileOptions) -> FrontendOptions {
    FrontendOptions {
        session_type_seed: None,
        no_typecheck: options.no_typecheck,
        warnings_as_errors: options.werror,
        target: crate::session_target(target),
        pkg_path: options.pkg_path.clone(),
        project_dir: options.project_dir.clone(),
        module_search_paths: options.module_search_paths.clone(),
        entry_selection: options.entry_selection,
        test_entry_selections: options.test_entry_selections.clone(),
        host_admission: options.host_admission.clone(),
        companion: options.companion.clone(),
        repl_fragment: options.repl_fragment,
        lint_levels: options.lint_levels.clone(),
        ignore_lockfile: false,
        check_recovered_parse: false,
        documents: options.documents.clone(),
    }
}

/// Build frontend options for a check-only invocation that does not need to
/// resolve a `TargetSpec`. The check pipeline never reaches codegen, so it
/// uses [`hew_compile::SessionTarget::native`] to match the default
/// check-mode behaviour. Exposed for the `--show-stack-hints` path in
/// `cmd_check` which calls `hew_compile::check_file` directly to retain
/// access to the source string and stack-hint side table.
pub(crate) fn frontend_options_for_check(options: &CompileOptions) -> FrontendOptions {
    FrontendOptions {
        session_type_seed: None,
        no_typecheck: options.no_typecheck,
        warnings_as_errors: options.werror,
        target: hew_compile::SessionTarget::native(),
        pkg_path: options.pkg_path.clone(),
        project_dir: options.project_dir.clone(),
        module_search_paths: options.module_search_paths.clone(),
        entry_selection: options.entry_selection,
        test_entry_selections: options.test_entry_selections.clone(),
        host_admission: options.host_admission.clone(),
        companion: options.companion.clone(),
        repl_fragment: options.repl_fragment,
        lint_levels: options.lint_levels.clone(),
        ignore_lockfile: false,
        check_recovered_parse: false,
        documents: options.documents.clone(),
    }
}

fn render_frontend_type_diagnostic(diagnostic: &FrontendDiagnostic, error: &hew_types::TypeError) {
    let source_context = diagnostic
        .source
        .as_deref()
        .zip(diagnostic.filename.as_deref());
    let notes = source_context.map_or_else(Vec::new, |(source, filename)| {
        error
            .notes
            .iter()
            .enumerate()
            .map(|(index, (span, message, _))| {
                let (note_source, note_filename) = diagnostic
                    .note_sources
                    .get(index)
                    .and_then(Option::as_ref)
                    .map_or((source, filename), |(source, filename)| {
                        (source.as_ref(), filename.as_str())
                    });
                crate::diagnostic::DiagnosticNote {
                    source: note_source,
                    filename: note_filename,
                    span,
                    message,
                }
            })
            .collect()
    });
    crate::diagnostic::render_type_diagnostic(source_context, error, &notes);
}

/// Render every frontend diagnostic and return the worst channel among them
/// (`None` when `diagnostics` is empty). Parse errors are always User; a
/// free-form `Message` diagnostic is always User (see
/// [`crate::diagnostic_json::message_diagnostic`]); a type error's channel is
/// `kind.channel()`; an HIR diagnostic's channel is `kind.channel()`. Computed
/// once here — callers propagate the returned
/// channel rather than re-deriving it from the diagnostics list.
#[allow(
    clippy::too_many_lines,
    reason = "all frontend diagnostic variants render through one channel-preserving boundary"
)]
pub(crate) fn render_frontend_diagnostics(
    diagnostics: &[FrontendDiagnostic],
) -> Option<hew_types::error::DiagChannel> {
    use hew_types::error::DiagChannel;

    crate::source_paths::register_diagnostics(diagnostics);
    let worst = diagnostics.iter().map(FrontendDiagnostic::channel).max();
    let _lines = crate::diagnostic::LineIndexScope::new();
    if crate::diagnostic_json::json_output_active() {
        push_frontend_diagnostics_json(diagnostics);
        return worst;
    }
    let is_error = |diagnostic: &FrontendDiagnostic| match &diagnostic.kind {
        FrontendDiagnosticKind::Parse(error) => error.severity == hew_parser::Severity::Error,
        FrontendDiagnosticKind::Type(error) => error.severity == hew_types::error::Severity::Error,
        FrontendDiagnosticKind::Message(_) | FrontendDiagnosticKind::Hir(_) => true,
    };
    for diagnostic in crate::diagnostic::limit_diagnostics(diagnostics, is_error) {
        match &diagnostic.kind {
            FrontendDiagnosticKind::Message(inner) => {
                let prefix = inner.channel.prefix();
                let mut help = inner.help.clone();
                if inner.channel == DiagChannel::Internal {
                    crate::diagnostic::push_lowering_invariant_notes(&mut help, None);
                }
                match (
                    &inner.span,
                    inner.source.as_deref(),
                    diagnostic.filename.as_deref(),
                ) {
                    (Some(span), Some(source), Some(filename)) if span.start < source.len() => {
                        let clamped = span.start..span.end.min(source.len());
                        let notes: Vec<crate::diagnostic::DiagnosticNote<'_>> = inner
                            .notes
                            .iter()
                            .filter(|note| note.span.end <= note.source.len())
                            .map(|note| crate::diagnostic::DiagnosticNote {
                                source: note.source.as_ref(),
                                filename: &note.filename,
                                span: &note.span,
                                message: &note.message,
                            })
                            .collect();
                        if inner.code == "E_MESSAGE" {
                            crate::diagnostic::render_diagnostic(
                                source,
                                filename,
                                &clamped,
                                &format!("{prefix}{}", inner.message),
                                &notes,
                                &help,
                            );
                        } else if (inner.stage == hew_compile::DiagnosticSource::Sir
                            || inner.channel != DiagChannel::User)
                            && !inner.code.starts_with("E_")
                        {
                            // A checker kind name (`InvalidOperation`) is not a
                            // stable code; the message stands on its own.
                            crate::diagnostic::render_diagnostic(
                                source,
                                filename,
                                &clamped,
                                &format!("{prefix}{}", inner.message),
                                &notes,
                                &help,
                            );
                        } else if inner.stage == hew_compile::DiagnosticSource::Sir
                            || inner.channel != DiagChannel::User
                        {
                            crate::diagnostic::render_coded_diagnostic(
                                source,
                                filename,
                                &clamped,
                                &inner.code,
                                &format!("{prefix}{}", inner.message),
                                &notes,
                                &help,
                            );
                        } else {
                            crate::diagnostic::render_coded_diagnostic(
                                source,
                                filename,
                                &clamped,
                                &inner.code,
                                &inner.message,
                                &notes,
                                &help,
                            );
                        }
                    }
                    _ if inner.code == "E_MESSAGE" => {
                        crate::diagnostic::emit_plain_diagnostic_line(&format!(
                            "{prefix}{}",
                            inner.message
                        ));
                    }
                    _ if inner.stage == hew_compile::DiagnosticSource::Sir
                        || inner.channel != DiagChannel::User
                        || inner.code == "E_SOURCE_SELECTION" =>
                    {
                        crate::diagnostic::emit_plain_diagnostic_line(&format!(
                            "{prefix}{}: {}",
                            inner.code, inner.message
                        ));
                        for note in &help {
                            crate::diagnostic::emit_plain_diagnostic_line(&format!(
                                "  = note: {note}"
                            ));
                        }
                    }
                    _ => crate::diagnostic::emit_plain_diagnostic_line(&format!(
                        "error[{}]: {}",
                        inner.code, inner.message
                    )),
                }
            }
            FrontendDiagnosticKind::Parse(error) => {
                let suggestions: Vec<String> = error.hint.iter().cloned().collect();
                if let (Some(source), Some(filename)) =
                    (diagnostic.source.as_deref(), diagnostic.filename.as_deref())
                {
                    match error.severity {
                        hew_parser::Severity::Warning => crate::diagnostic::render_warning(
                            source,
                            filename,
                            &error.span,
                            &error.message,
                            &[],
                            &suggestions,
                        ),
                        hew_parser::Severity::Error => crate::diagnostic::render_diagnostic(
                            source,
                            filename,
                            &error.span,
                            &error.message,
                            &[],
                            &suggestions,
                        ),
                    }
                } else {
                    let level = match error.severity {
                        hew_parser::Severity::Warning => "warning",
                        hew_parser::Severity::Error => "error",
                    };
                    crate::diagnostic::emit_plain_diagnostic_line(&format!(
                        "{level}: {}",
                        error.message
                    ));
                }
            }
            FrontendDiagnosticKind::Type(error) => {
                render_frontend_type_diagnostic(diagnostic, error);
            }
            FrontendDiagnosticKind::Hir(error) => {
                crate::diagnostic::render_hir_diagnostic(
                    diagnostic.source.as_deref(),
                    diagnostic.filename.as_deref(),
                    error,
                );
            }
        }
    }
    worst
}

/// Append every frontend diagnostic to the JSON sink, reusing the per-kind
/// converters in [`crate::diagnostic_json`]. Diagnostics that carry no source
/// context (free-form `Message`, or parse/type errors emitted before the source
/// was attached) are emitted with a zero span and the best available code.
fn push_frontend_diagnostics_json(diagnostics: &[FrontendDiagnostic]) {
    use crate::diagnostic_json::{
        from_coded_message_diagnostic, from_hir_diagnostic, from_parse_error, from_type_error,
        message_diagnostic, push_json_diagnostic,
    };
    for diagnostic in diagnostics {
        let source = diagnostic.source.as_deref();
        let filename = diagnostic.filename.as_deref();
        let json = match &diagnostic.kind {
            FrontendDiagnosticKind::Message(inner) => {
                from_coded_message_diagnostic(inner, filename)
            }
            FrontendDiagnosticKind::Parse(error) => match (source, filename) {
                (Some(source), Some(filename)) => from_parse_error(source, filename, error),
                _ => message_diagnostic(&error.message),
            },
            FrontendDiagnosticKind::Type(error) => match (source, filename) {
                (Some(source), Some(filename)) => {
                    from_type_error(source, filename, error, &diagnostic.note_sources)
                }
                _ => message_diagnostic(&error.message),
            },
            FrontendDiagnosticKind::Hir(error) => from_hir_diagnostic(source, filename, error),
        };
        push_json_diagnostic(json);
    }
}

#[cfg(test)]
type ImportResolutionContext<'a> = hew_compile::ImportResolutionContext<'a>;

#[cfg(test)]
fn line_map_from_source(source: &str) -> Vec<usize> {
    frontend_line_map_from_source(source)
}

#[cfg(test)]
fn parse_source(source: &str, input: &str) -> Result<hew_parser::ast::Program, String> {
    frontend_parse_source(source, input).map_err(|failure| failure.message)
}

#[cfg(test)]
fn build_module_graph(
    source_file: &Path,
    items: &mut Vec<Spanned<Item>>,
    module_doc: Option<String>,
    ctx: &mut ImportResolutionContext<'_>,
) -> Result<hew_parser::module::ModuleGraph, Vec<String>> {
    frontend_build_module_graph(source_file, items, module_doc, ctx)
        .map_err(|failure| vec![failure.message])
}

#[cfg(test)]
fn typecheck_program(
    program: &hew_parser::ast::Program,
    source: &str,
    input: &str,
    target: &TargetSpec,
    options: &CompileOptions,
) -> Result<hew_compile::TypeCheckResult, String> {
    frontend_typecheck_program(program, source, input, &frontend_options(target, options))
        .map_err(|failure| failure.message)
}

#[cfg(test)]
fn inject_implicit_imports(items: &mut Vec<Spanned<Item>>, source: &str) {
    frontend_inject_implicit_imports(items, source);
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_types::{error::TypeErrorKind, module_registry::ModuleRegistry};

    struct TestFixtureDir {
        path: PathBuf,
    }

    impl TestFixtureDir {
        fn new(name: &str, files: &[(&str, &str)]) -> Self {
            let path = Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("target")
                .join("compile-tests")
                .join(name);
            let _ = fs::remove_dir_all(&path);
            fs::create_dir_all(&path).expect("fixture directory should be created");
            for (relative_path, contents) in files {
                let file_path = path.join(relative_path);
                if let Some(parent) = file_path.parent() {
                    fs::create_dir_all(parent).expect("fixture parent directories should exist");
                }
                fs::write(&file_path, contents).expect("fixture file should be written");
            }
            Self { path }
        }

        fn join(&self, relative_path: &str) -> PathBuf {
            self.path.join(relative_path)
        }
    }

    impl Drop for TestFixtureDir {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.path);
        }
    }

    fn find_file_import<'a>(items: &'a [Spanned<Item>], file: &str) -> &'a ImportDecl {
        items
            .iter()
            .find_map(|(item, _)| match item {
                Item::Import(decl) if decl.file_path.as_deref() == Some(file) => Some(decl),
                _ => None,
            })
            .unwrap_or_else(|| panic!("expected file import `{file}`"))
    }

    fn implicit_import_paths_for(source: &str) -> Vec<Vec<String>> {
        let mut program = parse_source(source, "test.hew").expect("source should parse");
        inject_implicit_imports(&mut program.items, source);
        program
            .items
            .iter()
            .filter_map(|(item, _)| {
                if let Item::Import(decl) = item {
                    Some(
                        decl.path
                            .segments
                            .iter()
                            .map(|(segment, _)| segment.to_string())
                            .collect(),
                    )
                } else {
                    None
                }
            })
            .collect()
    }

    #[test]
    fn inject_implicit_imports_ignores_regex_text_in_comments_and_docstrings() {
        let source = r#"//! Module docs mentioning re"[0-9]+"
/// Function docs mentioning re"[a-z]+"
fn main() {
    // Comment mentioning re"foo"
}
"#;

        let imports = implicit_import_paths_for(source);
        assert!(
            !imports
                .iter()
                .any(|path| path == &["std".to_string(), "text".to_string(), "regex".to_string()]),
            "comments and docstrings should not trigger regex auto-imports"
        );
    }

    #[test]
    fn inject_implicit_imports_adds_regex_import_for_regex_literals() {
        let source = r#"fn main() {
    let digits = re"[0-9]+";
}
"#;

        let imports = implicit_import_paths_for(source);
        assert!(
            imports
                .iter()
                .any(|path| path == &["std".to_string(), "text".to_string(), "regex".to_string()]),
            "regex literals should still trigger regex auto-imports"
        );
    }

    #[test]
    fn test_line_map_simple() {
        let map = line_map_from_source("hello\nworld\n");
        assert_eq!(map, vec![0, 6, 12]);
    }

    #[test]
    fn test_line_map_single_line() {
        let map = line_map_from_source("no newline");
        assert_eq!(map, vec![0]);
    }

    #[test]
    fn test_line_map_empty() {
        let map = line_map_from_source("");
        assert_eq!(map, vec![0]);
    }

    #[test]
    fn typecheck_rejects_unresolved_inferred_binding_before_enrichment() {
        let source = "fn main() {\n    let values = HashMap.new();\n    let _ = values.len();\n}\n";
        let program = parse_source(source, "main.hew").expect("source should parse");
        let target = TargetSpec::from_requested(None).expect("host target");

        let err = typecheck_program(
            &program,
            source,
            "main.hew",
            &target,
            &CompileOptions::default(),
        );
        let Err(err) = err else {
            panic!("typecheck should reject unresolved inferred bindings");
        };
        assert_eq!(err, "type errors found");

        let mut checker = hew_types::Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&program);
        assert!(
            output
                .errors
                .iter()
                .any(|error| matches!(error.kind, TypeErrorKind::InferenceFailed)),
            "expected typecheck-stage InferenceFailed, got: {:?}",
            output.errors
        );
    }

    #[test]
    fn build_module_graph_reuses_resolved_file_imports_for_diamond_deps() {
        let fixture = TestFixtureDir::new(
            "diamond-file-import-cache",
            &[
                (
                    "module_diamond.hew",
                    r#"import "diamond_base.hew";
import "diamond_left.hew";
import "diamond_right.hew";

fn main() {
    let b = base_value();
    let l = left_value();
    let r = right_value();
    println(f"{b}");
    println(f"{l}");
    println(f"{r}");
    println(f"{l + r}");
}
"#,
                ),
                ("diamond_base.hew", "pub fn base_value() -> i64 { 100 }\n"),
                (
                    "diamond_left.hew",
                    "import \"diamond_base.hew\";\npub fn left_value() -> i64 { base_value() + 1 }\n",
                ),
                (
                    "diamond_right.hew",
                    "import \"diamond_base.hew\";\npub fn right_value() -> i64 { base_value() + 2 }\n",
                ),
            ],
        );
        let root_path = fixture.join("module_diamond.hew");
        let root_label = root_path.display().to_string();
        let root_source = fs::read_to_string(&root_path).expect("root fixture should be readable");
        let mut program = parse_source(&root_source, &root_label).expect("fixture should parse");
        let documents = hew_compile::SourceSet::new();
        let std_roots = hew_types::module_registry::stdlib_search_paths();
        let mut ctx = ImportResolutionContext {
            in_progress_imports: HashSet::new(),
            resolved_imports: HashMap::new(),
            manifest_deps: None,
            extra_pkg_path: None,
            locked_versions: None,
            package_name: None,
            project_dir: &fixture.path,
            std_roots: &std_roots,
            documents: &documents,
        };

        let module_graph = build_module_graph(
            &root_path,
            &mut program.items,
            program.module_doc.clone(),
            &mut ctx,
        )
        .expect("diamond fixture should build a module graph");
        program.module_graph = Some(module_graph);

        let left_import = find_file_import(&program.items, "diamond_left.hew");
        let left_items = left_import
            .resolved_items
            .as_ref()
            .expect("left import should be resolved");
        assert!(
            find_file_import(left_items, "diamond_base.hew")
                .resolved_items
                .is_some(),
            "left branch should reuse resolved diamond_base import items"
        );

        let right_import = find_file_import(&program.items, "diamond_right.hew");
        let right_items = right_import
            .resolved_items
            .as_ref()
            .expect("right import should be resolved");
        assert!(
            find_file_import(right_items, "diamond_base.hew")
                .resolved_items
                .is_some(),
            "right branch should reuse resolved diamond_base import items"
        );

        let mut checker = hew_types::Checker::new(ModuleRegistry::new(std_roots.clone()));
        let output = checker.check_program(&program);
        let unresolved: Vec<_> = output
            .errors
            .iter()
            .filter(|error| error.kind == TypeErrorKind::UnresolvedImport)
            .collect();
        assert!(
            unresolved.is_empty(),
            "diamond fixture should not produce unresolved import errors: {unresolved:?}"
        );
        assert!(
            output.errors.is_empty(),
            "diamond fixture should fully type-check: {:?}",
            output.errors
        );
    }

    #[test]
    fn build_module_graph_keeps_transitive_file_imports_visible_inside_imported_modules() {
        let fixture = TestFixtureDir::new(
            "transitive-file-import-cache",
            &[
                (
                    "module_transitive.hew",
                    r#"import "trans_mid.hew";

fn main() {
    let x = mid_fn();
    println(x);
}
"#,
                ),
                (
                    "trans_mid.hew",
                    "import \"trans_base.hew\";\npub fn mid_fn() -> i64 { base_fn() + 1 }\n",
                ),
                ("trans_base.hew", "pub fn base_fn() -> i64 { 42 }\n"),
            ],
        );
        let root_path = fixture.join("module_transitive.hew");
        let root_label = root_path.display().to_string();
        let root_source = fs::read_to_string(&root_path).expect("root fixture should be readable");
        let mut program = parse_source(&root_source, &root_label).expect("fixture should parse");
        let documents = hew_compile::SourceSet::new();
        let std_roots = hew_types::module_registry::stdlib_search_paths();
        let mut ctx = ImportResolutionContext {
            in_progress_imports: HashSet::new(),
            resolved_imports: HashMap::new(),
            manifest_deps: None,
            extra_pkg_path: None,
            locked_versions: None,
            package_name: None,
            project_dir: &fixture.path,
            std_roots: &std_roots,
            documents: &documents,
        };

        let module_graph = build_module_graph(
            &root_path,
            &mut program.items,
            program.module_doc.clone(),
            &mut ctx,
        )
        .expect("transitive fixture should build a module graph");
        program.module_graph = Some(module_graph);

        let mut checker = hew_types::Checker::new(ModuleRegistry::new(std_roots.clone()));
        let output = checker.check_program(&program);
        assert!(
            output.errors.is_empty(),
            "transitive fixture should fully type-check: {:?}",
            output.errors
        );
    }

    // ── multi-file diagnostic source routing ───────────────────────────────────
    //
    // These tests prove that type errors originating in non-root module bodies
    // carry the correct `source_module` tag AND that the shared diagnostic
    // module-source map correctly maps module names to their source files.

    /// A type error in an imported module body must have `source_module` set to
    /// the imported module's dotted name, not `None`.
    ///
    /// Regression guard for the checker→CLI diagnostic-envelope path surfacing
    /// non-root module body errors with the right origin tag.
    #[test]
    fn non_root_module_body_error_carries_source_module_tag() {
        let fixture = TestFixtureDir::new(
            "non-root-body-diag-source-module",
            &[
                ("main.hew", "import \"dep.hew\";\n\nfn main() {}\n"),
                // dep.hew: fn mistyped() -> i64 { true }  — body returns bool
                ("dep.hew", "pub fn mistyped() -> i64 { true }\n"),
            ],
        );

        let root_path = fixture.join("main.hew");
        let root_label = root_path.display().to_string();
        let root_source = fs::read_to_string(&root_path).expect("root fixture must be readable");

        let mut program = parse_source(&root_source, &root_label).expect("fixture must parse");
        let documents = hew_compile::SourceSet::new();
        let std_roots = hew_types::module_registry::stdlib_search_paths();
        let mut ctx = ImportResolutionContext {
            in_progress_imports: HashSet::new(),
            resolved_imports: HashMap::new(),
            manifest_deps: None,
            extra_pkg_path: None,
            locked_versions: None,
            package_name: None,
            project_dir: &fixture.path,
            std_roots: &std_roots,
            documents: &documents,
        };
        let module_graph = build_module_graph(
            &root_path,
            &mut program.items,
            program.module_doc.clone(),
            &mut ctx,
        )
        .expect("fixture must build a module graph");
        program.module_graph = Some(module_graph);

        let mut checker = hew_types::Checker::new(ModuleRegistry::new(std_roots.clone()));
        let tco = checker.check_program(&program);

        assert!(
            !tco.errors.is_empty(),
            "expected type errors from non-root module body; got none"
        );
        // Every error must be tagged with the dep module name, not root.
        // Module name is derived from the file path: "dep.hew" → "dep".
        for err in &tco.errors {
            assert!(
                err.source_module.is_some(),
                "error from non-root module body must carry source_module; got None for: {err:?}"
            );
            let mod_name = err.source_module.as_deref().unwrap();
            assert!(
                mod_name.contains("dep"),
                "error source_module should contain 'dep'; got {mod_name:?} for: {err:?}"
            );
        }
    }

    /// Checked source context includes imported modules for CLI diagnostics.
    #[test]
    fn build_module_source_map_populates_non_root_entries() {
        let fixture = TestFixtureDir::new(
            "source-map-populate",
            &[
                ("main.hew", "import \"util.hew\";\nfn main() {}\n"),
                ("util.hew", "pub fn helper() -> i64 { 1 }\n"),
            ],
        );

        let root_path = fixture.join("main.hew");
        let root_label = root_path.display().to_string();
        let root_source = fs::read_to_string(&root_path).expect("root fixture must be readable");

        let state = hew_compile::run_source_frontend(
            &root_source,
            &root_label,
            &hew_compile::FrontendOptions::default(),
        );
        let sources = state
            .typecheck_result
            .expect("fixture reaches checker")
            .sources;
        let source_map = sources.modules();

        assert!(
            !source_map.is_empty(),
            "source map must contain at least the util module entry"
        );
        let has_util = source_map.keys().any(|k| k.contains("util"));
        assert!(
            has_util,
            "source map must contain an entry for the 'util' module; keys: {:?}",
            source_map.keys().collect::<Vec<_>>()
        );

        let (util_key, (util_src, _)) = source_map
            .iter()
            .find(|(k, _)| k.contains("util"))
            .expect("util entry must exist");
        assert!(
            util_src.contains("helper"),
            "source map entry for {util_key} must contain 'helper'; got: {util_src:?}"
        );
    }

    /// Root module errors must still have `source_module = None` even in a
    /// multi-file program.
    #[test]
    fn root_module_error_source_module_is_none_in_multi_file_program() {
        let fixture = TestFixtureDir::new(
            "root-error-no-source-module",
            &[
                // Root has the type error; dep is fine.
                ("main.hew", "import \"ok.hew\";\nfn bad() -> i64 { true }\n"),
                ("ok.hew", "pub fn fine() -> i64 { 1 }\n"),
            ],
        );

        let root_path = fixture.join("main.hew");
        let root_label = root_path.display().to_string();
        let root_source = fs::read_to_string(&root_path).expect("root fixture must be readable");

        let mut program = parse_source(&root_source, &root_label).expect("fixture must parse");
        let documents = hew_compile::SourceSet::new();
        let std_roots = hew_types::module_registry::stdlib_search_paths();
        let mut ctx = ImportResolutionContext {
            in_progress_imports: HashSet::new(),
            resolved_imports: HashMap::new(),
            manifest_deps: None,
            extra_pkg_path: None,
            locked_versions: None,
            package_name: None,
            project_dir: &fixture.path,
            std_roots: &std_roots,
            documents: &documents,
        };
        let module_graph = build_module_graph(
            &root_path,
            &mut program.items,
            program.module_doc.clone(),
            &mut ctx,
        )
        .expect("fixture must build a module graph");
        program.module_graph = Some(module_graph);

        let mut checker = hew_types::Checker::new(ModuleRegistry::new(std_roots.clone()));
        let tco = checker.check_program(&program);

        assert!(
            !tco.errors.is_empty(),
            "expected type errors from root module; got none"
        );
        for err in &tco.errors {
            assert!(
                err.source_module.is_none(),
                "root module error must have source_module = None; got {:?}",
                err.source_module
            );
        }
    }

    /// Registration-phase errors (e.g. duplicate function definitions) emitted
    /// by `collect_functions` for a non-root module must be tagged with that
    /// module's name, not left as `None`.
    #[test]
    fn registration_phase_error_tagged_with_non_root_module() {
        let fixture = TestFixtureDir::new(
            "reg-phase-source-module",
            &[
                ("main.hew", "import \"dep.hew\";\nfn main() {}\n"),
                // dep.hew has two functions with the same name — duplicate_definition
                // error emitted during collect_functions.
                (
                    "dep.hew",
                    "pub fn dup() -> i64 { 1 }\npub fn dup() -> i64 { 2 }\n",
                ),
            ],
        );

        let root_path = fixture.join("main.hew");
        let root_label = root_path.display().to_string();
        let root_source = fs::read_to_string(&root_path).expect("root fixture must be readable");

        let mut program = parse_source(&root_source, &root_label).expect("fixture must parse");
        let documents = hew_compile::SourceSet::new();
        let std_roots = hew_types::module_registry::stdlib_search_paths();
        let mut ctx = ImportResolutionContext {
            in_progress_imports: HashSet::new(),
            resolved_imports: HashMap::new(),
            manifest_deps: None,
            extra_pkg_path: None,
            locked_versions: None,
            package_name: None,
            project_dir: &fixture.path,
            std_roots: &std_roots,
            documents: &documents,
        };
        let module_graph = build_module_graph(
            &root_path,
            &mut program.items,
            program.module_doc.clone(),
            &mut ctx,
        )
        .expect("fixture must build a module graph");
        program.module_graph = Some(module_graph);

        let mut checker = hew_types::Checker::new(ModuleRegistry::new(std_roots.clone()));
        let tco = checker.check_program(&program);

        assert!(
            !tco.errors.is_empty(),
            "expected duplicate-definition error from dep module; got none"
        );
        let dep_errors: Vec<_> = tco
            .errors
            .iter()
            .filter(|e| e.source_module.as_deref() == Some("dep"))
            .collect();
        assert!(
            !dep_errors.is_empty(),
            "registration-phase error from dep.hew must have source_module = Some(\"dep\"); \
             errors: {:?}",
            tco.errors
                .iter()
                .map(|e| &e.source_module)
                .collect::<Vec<_>>()
        );
    }
}
