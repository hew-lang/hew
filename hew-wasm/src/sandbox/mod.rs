//! WASM bindings for compiling Hew source into sandbox VM bytecode packages.
//!
//! The shared frontend produces verified ownership SIR. The VM admits the
//! resulting package before executing any instruction.

pub mod bytecode;
pub mod package;
mod project;
pub mod sir_emit;
pub use project::{compile_project_to_sandbox_bytecode, ProjectCompileOutput};

/// The shipped standard-library sources, as `("std/<relative path>", source)`.
mod std_sources {
    include!(concat!(env!("OUT_DIR"), "/std_sources.rs"));
}

use serde::{Deserialize, Serialize};

pub const DEFAULT_PROFILE_ALIAS: &str = "sandbox-vm-export";
pub const DEFAULT_PROFILE_CANONICAL: &str = "sandbox.sandbox-vm-export.v0";

/// Normalize the historical browser API's target name; this is not a source
/// capability gate. Runtime capability admission belongs to the VM loader.
///
/// # Errors
/// Returns a diagnostic for an unknown target name.
#[cfg_attr(
    target_pointer_width = "64",
    expect(
        clippy::result_large_err,
        reason = "the browser uses one diagnostic envelope"
    )
)]
pub fn canonical_profile(profile: Option<&str>) -> Result<String, Diagnostic> {
    match profile.unwrap_or(DEFAULT_PROFILE_ALIAS).trim() {
        "" | DEFAULT_PROFILE_ALIAS | DEFAULT_PROFILE_CANONICAL => {
            Ok(DEFAULT_PROFILE_CANONICAL.to_string())
        }
        other => Err(Diagnostic::profile_error(
            0..0,
            "unknown_sandbox_profile",
            format!("unknown sandbox target `{other}`"),
        )),
    }
}
pub use sir_emit::Package as SandboxBytecodePackageV1;

/// Names the editor buffer in frontend diagnostics and anchors its imports.
const SANDBOX_BUFFER_LABEL: &str = "playground.hew";

/// The standard library as a document set.
///
/// Import resolution builds candidate paths relative to the buffer and reads
/// them through this set before the filesystem, so the browser resolves the
/// shipped sources it has no filesystem to read. Filesystem-backed hosts use
/// their selected source roots directly, without mixing embedded modules into
/// that standard library.
///
/// The working-directory spelling is the one recorded, because it is the
/// candidate both shapes reach: the buffer's own import tries it after its
/// relative form, and a standard-library module importing a sibling tries it
/// after a form relative to that module's own directory. Recording both
/// spellings would make every import ambiguous, since a candidate the
/// filesystem cannot canonicalize stays the distinct path it was written as.
#[must_use]
pub fn embedded_standard_library() -> &'static [(&'static str, &'static str)] {
    std_sources::STD_SOURCES
}

/// The paths of [`embedded_standard_library`], as resolution spells them.
#[must_use]
pub fn embedded_standard_library_paths() -> Vec<&'static str> {
    std_sources::STD_SOURCES
        .iter()
        .map(|(path, _)| *path)
        .collect()
}

pub(crate) fn add_embedded_standard_library(options: &mut hew_compile::FrontendOptions) {
    options.embed_std(embedded_standard_library());
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DiagnosticSpan {
    pub start: usize,
    pub end: usize,
}

impl DiagnosticSpan {
    fn from_span(span: &std::ops::Range<usize>) -> Self {
        Self {
            start: span.start,
            end: span.end,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DiagnosticNote {
    pub span: DiagnosticSpan,
    pub start_offset: usize,
    pub end_offset: usize,
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_module: Option<String>,
}

fn default_diagnostic_channel() -> String {
    hew_types::error::DiagChannel::User
        .as_json_str()
        .to_string()
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Diagnostic {
    pub severity: String,
    #[serde(default = "default_diagnostic_channel")]
    pub channel: String,
    pub phase: String,
    pub message: String,
    pub span: DiagnosticSpan,
    pub start_offset: usize,
    pub end_offset: usize,
    pub kind: String,
    pub notes: Vec<DiagnosticNote>,
    pub suggestions: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_module: Option<String>,
}

impl Diagnostic {
    fn profile_error(span: std::ops::Range<usize>, kind: &str, message: impl Into<String>) -> Self {
        let diag_span = DiagnosticSpan::from_span(&span);
        Self {
            severity: "error".to_string(),
            channel: default_diagnostic_channel(),
            phase: "profile".to_string(),
            message: message.into(),
            span: diag_span.clone(),
            start_offset: diag_span.start,
            end_offset: diag_span.end,
            kind: kind.to_string(),
            notes: Vec::new(),
            suggestions: Vec::new(),
            source_module: None,
        }
    }
}

/// One verified-SIR bytecode format is emitted by the browser compiler.
pub type SandboxPackage = SandboxBytecodePackageV1;

impl SandboxPackage {
    /// The compiler version recorded in fixture provenance.
    #[must_use]
    pub fn compiler_version(&self) -> &str {
        &self.compiler_version
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct CompileOutput {
    pub diagnostics: Vec<Diagnostic>,
    pub bytecode: Option<SandboxPackage>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct CompileError {
    pub message: String,
}

impl std::fmt::Display for CompileError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for CompileError {}

/// Compile through the shared frontend and verified ownership SIR.
///
/// Parse, type and SIR errors are returned as diagnostics. The VM's package
/// validator owns runtime capability admission.
///
/// # Errors
/// Returns an internal error if verified semantics cannot be serialized.
pub fn compile_to_sandbox_bytecode(
    source: &str,
    profile: Option<&str>,
) -> Result<CompileOutput, CompileError> {
    compile_to_sandbox_bytecode_with_inputs(source, profile, hew_compile::SourceSet::in_memory())
}

/// Compile source and supplied inputs through the shared frontend and ownership SIR.
///
/// # Errors
///
/// Returns an internal error if verified semantics cannot be serialized.
pub fn compile_to_sandbox_bytecode_with_inputs(
    source: &str,
    profile: Option<&str>,
    inputs: hew_compile::SourceSet,
) -> Result<CompileOutput, CompileError> {
    compile_from_semantics(
        source,
        profile,
        SANDBOX_BUFFER_LABEL,
        hew_compile::FrontendOptions {
            target: hew_compile::SessionTarget::browser(),
            documents: inputs,
            project_dir: Some(".".into()),
            ..Default::default()
        },
        &mut Vec::new(),
        None,
    )
    .map(|(output, _)| output)
}

/// Compile one test file through the shared frontend and project an executable
/// package for each selected test. Type checking and SIR lowering happen once;
/// each package differs only by its checked entry callable.
///
/// # Errors
/// Returns compiler diagnostics in the output, or an internal projection error.
pub fn compile_tests_to_sandbox_bytecode(
    source: &str,
    source_path: &std::path::Path,
    selections: &[hew_types::DeclarationOccurrence],
    project_dir: &std::path::Path,
    coverage_enabled: bool,
) -> Result<TestCompileOutput, CompileError> {
    compile_tests_with_inputs(
        source,
        source_path,
        selections,
        project_dir,
        coverage_enabled,
        hew_compile::SourceSet::default(),
    )
}

/// Compile selected tests with their prepared documents, including examples
/// whose tokens retain positions in the authored source.
///
/// # Errors
/// Returns compiler diagnostics in the output, or an internal projection error.
pub fn compile_tests_with_inputs(
    source: &str,
    source_path: &std::path::Path,
    selections: &[hew_types::DeclarationOccurrence],
    project_dir: &std::path::Path,
    coverage_enabled: bool,
    documents: hew_compile::SourceSet,
) -> Result<TestCompileOutput, CompileError> {
    let label = source_path.to_string_lossy();
    let mut entries = Vec::new();
    let mut coverage = coverage_enabled.then(hew_compile::SourceCoverageMap::default);
    let (output, _) = compile_from_semantics(
        source,
        Some(DEFAULT_PROFILE_ALIAS),
        &label,
        hew_compile::FrontendOptions {
            target: hew_compile::SessionTarget::browser(),
            documents,
            project_dir: Some(project_dir.to_path_buf()),
            test_entry_selections: selections.to_vec(),
            host_admission: hew_compile::HostAdmission::Tests(selections.to_vec()),
            ..Default::default()
        },
        &mut entries,
        coverage.as_mut(),
    )?;
    let properties = entries
        .iter()
        .map(|entry| entry.properties.clone())
        .collect();
    let bytecodes = output.bytecode.map_or_else(Vec::new, |package| {
        entries
            .into_iter()
            .map(|entry| {
                let mut selected = package.clone();
                selected.entry = Some(entry);
                selected
            })
            .collect()
    });
    Ok(TestCompileOutput {
        properties,
        coverage,
        diagnostics: output.diagnostics,
        bytecodes,
    })
}

#[derive(Debug, Clone)]
pub struct TestCompileOutput {
    pub properties: Vec<Vec<hew_codec::property::Shape>>,
    pub coverage: Option<hew_compile::SourceCoverageMap>,
    pub diagnostics: Vec<Diagnostic>,
    pub bytecodes: Vec<SandboxBytecodePackageV1>,
}

/// Compile every test in one editor buffer once, returning one selected VM
/// package per discovered declaration. The browser chooses the package by its
/// returned identity and runs it with `runBytecode` in the sandbox VM.
#[must_use]
#[wasm_bindgen::prelude::wasm_bindgen(js_name = compileTestsToSandboxBytecode)]
pub fn compile_tests_to_sandbox_bytecode_js(source: &str, file: &str) -> String {
    let parsed = hew_parser::parse(source);
    let tests = hew_analysis::test_discovery::discover_tests(&parsed.program);
    let parse_diagnostics = convert_parse_diagnostics(&parsed.errors);
    if tests.is_empty()
        || parse_diagnostics
            .iter()
            .any(|diagnostic| diagnostic.severity == "error")
    {
        return serde_json::json!({"diagnostics": parse_diagnostics, "tests": []}).to_string();
    }
    let eligible = tests
        .iter()
        .filter(|test| !test.real_time)
        .collect::<Vec<_>>();
    let selections = eligible
        .iter()
        .map(|test| {
            hew_types::DeclarationOccurrence::new_with_synthetic_ordinal(
                None,
                &test.span,
                test.item_ordinal,
                hew_types::DeclarationKind::Function,
                0,
            )
        })
        .collect::<Vec<_>>();
    let path = std::path::Path::new(file);
    let project_dir = path
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .unwrap_or_else(|| std::path::Path::new("."));
    if eligible.is_empty() {
        return serde_json::json!({
            "diagnostics": parse_diagnostics,
            "tests": tests.iter().map(|test| serde_json::json!({
                "identity": format!("{file}::{}", test.name),
                "name": test.name,
                "range": {"start": test.span.start, "end": test.span.end},
                "ignored": test.ignored,
                "ignore_reason": test.ignore_reason,
                "should_panic": test.should_panic,
                "should_panic_message": test.should_panic_message,
                "timeout_ns": test.timeout_ns.map(|value| value.to_string()),
                "real_time": test.real_time,
                "bytecode": null,
            })).collect::<Vec<_>>(),
        })
        .to_string();
    }
    match compile_tests_with_inputs(
        source,
        path,
        &selections,
        project_dir,
        false,
        hew_compile::SourceSet::in_memory(),
    ) {
        Ok(output) => {
            if output.bytecodes.len() != eligible.len() {
                if output
                    .diagnostics
                    .iter()
                    .any(|diagnostic| diagnostic.severity == "error")
                {
                    return serde_json::json!({"diagnostics": output.diagnostics, "tests": []})
                        .to_string();
                }
                return serde_json::json!({"error": "compiler emitted an incomplete test package set"}).to_string();
            }
            let mut bytecodes = output.bytecodes.into_iter();
            let packages = tests
                .into_iter()
                .map(|test| {
                    let bytecode = if test.real_time {
                        None
                    } else {
                        bytecodes.next()
                    };
                    serde_json::json!({
                        "identity": format!("{file}::{}", test.name),
                        "name": test.name,
                        "range": {"start": test.span.start, "end": test.span.end},
                        "ignored": test.ignored,
                        "ignore_reason": test.ignore_reason,
                        "should_panic": test.should_panic,
                        "should_panic_message": test.should_panic_message,
                        "timeout_ns": test.timeout_ns.map(|value| value.to_string()),
                        "real_time": test.real_time,
                        "bytecode": bytecode,
                    })
                })
                .collect::<Vec<_>>();
            serde_json::json!({"diagnostics": output.diagnostics, "tests": packages}).to_string()
        }
        Err(error) => {
            serde_json::json!({"error": format!("internal compiler error: {}", error.message)})
                .to_string()
        }
    }
}

/// Compile Hew source into a sandbox bytecode package and return the result
/// as a JSON-encoded string.
///
/// This is the browser entry point exported via wasm-bindgen as
/// `compileToSandboxBytecode`. The TS consumer in
/// `hew-sandbox-vm/src/interpreter/run-program.ts` calls this function and
/// JSON-parses the result as a `CompileOutput` object.
///
/// `profile` is `"sandbox-vm-export"`, or omitted for the same result.
/// An unrecognized profile is reported as a diagnostic with `bytecode: null`.
///
/// # Panics
///
/// Panics if the compiled output cannot be serialized as JSON.
#[must_use]
#[allow(
    clippy::needless_pass_by_value,
    reason = "wasm-bindgen owns optional JS strings"
)]
#[wasm_bindgen::prelude::wasm_bindgen(js_name = compileToSandboxBytecode)]
pub fn compile_to_sandbox_bytecode_js(
    source: &str,
    profile: Option<String>,
    files: Option<js_sys::Map>,
) -> String {
    let inputs = match crate::inputs::from_js(files) {
        Ok(inputs) => inputs,
        Err(error) => return serde_json::json!({ "error": error }).to_string(),
    };
    match compile_to_sandbox_bytecode_with_inputs(source, profile.as_deref(), inputs) {
        Ok(output) => serde_json::to_string(&output).expect("sandbox output is serializable"),
        Err(error) => serde_json::json!({ "error": error.message }).to_string(),
    }
}

/// Serialize the result of [`compile_to_sandbox_bytecode`] as a JSON string.
///
/// Used by [`compile_to_sandbox_bytecode_js`] (the wasm-bindgen export) and by
/// native tests that verify the serialization path without a WASM runtime.
#[must_use]
pub fn compile_to_sandbox_bytecode_json(source: &str, profile: &str) -> String {
    match compile_to_sandbox_bytecode(source, Some(profile)) {
        Ok(output) => serde_json::to_string(&output)
            .unwrap_or_else(|e| format!("{{\"error\":\"serialization failed: {e}\"}}")),
        Err(err) => format!(
            "{{\"error\":\"internal compiler error: {}\"}}",
            err.message.replace('"', "\\\"")
        ),
    }
}

fn has_error_diagnostics(diagnostics: &[Diagnostic]) -> bool {
    diagnostics
        .iter()
        .any(|diagnostic| diagnostic.severity == "error")
}

#[expect(
    clippy::too_many_lines,
    reason = "one frontend-to-package boundary preserves diagnostics and test metadata"
)]
fn compile_from_semantics(
    source: &str,
    profile: Option<&str>,
    source_label: &str,
    mut options: hew_compile::FrontendOptions,
    test_entries: &mut Vec<sir_emit::Entry>,
    coverage: Option<&mut hew_compile::SourceCoverageMap>,
) -> Result<
    (
        CompileOutput,
        Vec<hew_types::compile_time::CompilationInput>,
    ),
    CompileError,
> {
    let canonical_profile = match canonical_profile(profile) {
        Ok(profile) => profile,
        Err(diagnostic) => {
            return Ok((
                CompileOutput {
                    diagnostics: vec![diagnostic],
                    bytecode: None,
                },
                Vec::new(),
            ))
        }
    };

    // The shared frontend, not a second one: it resolves this buffer's imports
    // into the module graph, so an imported declaration reaches HIR with a
    // body instead of an unresolved binding. Always pin the browser session
    // target so compiling `hew-wasm` for `wasm32` never leaks a 32-bit host
    // width into browser VM semantics.
    options.target = hew_compile::SessionTarget::browser();
    add_embedded_standard_library(&mut options);
    let state = if options.documents.get(std::path::Path::new(source_label)) == Some(source) {
        hew_compile::run_document_frontend(source_label, &options)
    } else {
        hew_compile::run_source_frontend(source, source_label, &options)
    };
    let inputs = state.typecheck_result.as_ref().map_or_else(
        || {
            state
                .stopped
                .as_ref()
                .map(|failure| failure.inputs.clone())
                .unwrap_or_default()
        },
        |checked| checked.sources.inputs(),
    );
    let mut diagnostics: Vec<_> = state.diagnostics.iter().map(frontend_diagnostic).collect();
    if has_error_diagnostics(&diagnostics) {
        return Ok((
            CompileOutput {
                diagnostics,
                bytecode: None,
            },
            inputs,
        ));
    }

    let Some(type_output) = state
        .typecheck_result
        .as_ref()
        .and_then(|result| result.tco.as_ref())
    else {
        if !has_error_diagnostics(&diagnostics) {
            diagnostics.push(Diagnostic::profile_error(
                0..0,
                "frontend_stopped",
                state
                    .stopped
                    .as_ref()
                    .map_or("type checking did not run", |failure| {
                        failure.message.as_str()
                    }),
            ));
        }
        return Ok((
            CompileOutput {
                diagnostics,
                bytecode: None,
            },
            inputs,
        ));
    };
    if has_error_diagnostics(&diagnostics) {
        return Ok((
            CompileOutput {
                diagnostics,
                bytecode: None,
            },
            inputs,
        ));
    }
    let program = &state.program;

    let session = hew_compile::Session::new(
        hew_compile::SessionTarget::browser(),
        hew_compile::DiagnosticPolicy::default(),
    );
    let mut semantics = match session.lower_program(program, type_output) {
        Ok(output) => output,
        Err(error) => {
            let sources = &state
                .typecheck_result
                .as_ref()
                .expect("checked frontend")
                .sources;
            diagnostics.extend(
                hew_compile::session_error_to_frontend(error, sources)
                    .iter()
                    .map(frontend_diagnostic),
            );
            return Ok((
                CompileOutput {
                    diagnostics,
                    bytecode: None,
                },
                inputs,
            ));
        }
    };

    if let Some(map) = coverage {
        *map = semantics.instrument_coverage(
            &state
                .typecheck_result
                .as_ref()
                .expect("checked frontend")
                .sources,
        );
    }
    let module = &semantics.semantics().module;
    let package = sir_emit::emit_package(
        &semantics,
        &state
            .typecheck_result
            .as_ref()
            .expect("checked frontend")
            .sources,
        &canonical_profile,
        env!("CARGO_PKG_VERSION"),
        &format!("hew-wasm-{}", env!("CARGO_PKG_VERSION")),
    )
    .map_err(|error| CompileError {
        message: error.message,
    })?;
    for test in &module.test_entries {
        let index = module
            .functions
            .iter()
            .position(|function| function.callable == test.callable)
            .ok_or_else(|| CompileError {
                message: "checked test entry is absent from sandbox functions".into(),
            })?;
        let function = u32::try_from(index).map_err(|_| CompileError {
            message: "sandbox function table exceeds u32".into(),
        })?;
        let exit = match test.action {
            hew_types::EntryExitAction::Unit => package::EntryExit::Unit,
            hew_types::EntryExitAction::Integer(_) | hew_types::EntryExitAction::Result { .. } => {
                package::EntryExit::Status
            }
        };
        test_entries.push(sir_emit::Entry {
            properties: test.properties.clone(),
            function,
            exit,
        });
    }

    Ok((
        CompileOutput {
            diagnostics,
            bytecode: Some(package),
        },
        inputs,
    ))
}

fn convert_parse_diagnostics(parse_errors: &[hew_parser::ParseError]) -> Vec<Diagnostic> {
    parse_errors.iter().map(parse_error_to_diagnostic).collect()
}

fn parse_error_to_diagnostic(err: &hew_parser::ParseError) -> Diagnostic {
    let severity = match err.severity {
        hew_parser::Severity::Warning => "warning",
        hew_parser::Severity::Error => "error",
    };
    let span = DiagnosticSpan::from_span(&err.span);
    Diagnostic {
        severity: severity.to_string(),
        channel: hew_types::error::DiagChannel::User
            .as_json_str()
            .to_string(),
        phase: "parse".to_string(),
        message: err.message.clone(),
        span: span.clone(),
        start_offset: span.start,
        end_offset: span.end,
        kind: err.kind.as_kind_str().to_string(),
        notes: Vec::new(),
        suggestions: err.hint.clone().into_iter().collect(),
        source_module: None,
    }
}

pub(crate) fn frontend_diagnostic(diagnostic: &hew_compile::FrontendDiagnostic) -> Diagnostic {
    use hew_compile::FrontendDiagnosticKind as Kind;
    let mut converted = match &diagnostic.kind {
        Kind::Parse(error) => parse_error_to_diagnostic(error),
        Kind::Type(error) => type_error_to_diagnostic(error),
        Kind::Hir(error) => {
            let span = DiagnosticSpan::from_span(&error.span);
            Diagnostic {
                severity: "error".to_string(),
                channel: error.kind.channel().as_json_str().to_string(),
                phase: "hir".to_string(),
                message: error.note.clone(),
                span: span.clone(),
                start_offset: span.start,
                end_offset: span.end,
                kind: error.kind.code().to_string(),
                notes: error
                    .secondary_spans
                    .iter()
                    .map(|(note_span, message)| DiagnosticNote {
                        span: DiagnosticSpan::from_span(note_span),
                        start_offset: note_span.start,
                        end_offset: note_span.end,
                        message: message.clone(),
                        source_module: None,
                    })
                    .collect(),
                suggestions: Vec::new(),
                source_module: error.source_module.clone(),
            }
        }
        Kind::Message(message) => {
            let span = DiagnosticSpan::from_span(&message.span.clone().unwrap_or(0..0));
            Diagnostic {
                severity: "error".to_string(),
                channel: message.channel.as_json_str().to_string(),
                phase: message.stage.as_wasm_phase().to_string(),
                message: message.message.clone(),
                span: span.clone(),
                start_offset: span.start,
                end_offset: span.end,
                kind: message.code.clone(),
                notes: message
                    .notes
                    .iter()
                    .map(|note| DiagnosticNote {
                        span: DiagnosticSpan::from_span(&note.span),
                        start_offset: note.span.start,
                        end_offset: note.span.end,
                        message: note.message.clone(),
                        source_module: Some(note.filename.clone()),
                    })
                    .collect(),
                suggestions: message.help.clone(),
                source_module: None,
            }
        }
    };
    if diagnostic.filename.is_some() {
        converted.source_module.clone_from(&diagnostic.filename);
    }
    for (note, source) in converted.notes.iter_mut().zip(&diagnostic.note_sources) {
        if let Some((_, filename)) = source {
            note.source_module = Some(filename.clone());
        }
    }
    converted
}

fn type_error_to_diagnostic(err: &hew_types::error::TypeError) -> Diagnostic {
    let severity = match err.severity {
        hew_types::error::Severity::Warning => "warning",
        hew_types::error::Severity::Error => "error",
    };
    let span = DiagnosticSpan::from_span(&err.span);
    Diagnostic {
        severity: severity.to_string(),
        channel: err.kind.channel().as_json_str().to_string(),
        phase: "typecheck".to_string(),
        message: err.message.clone(),
        span: span.clone(),
        start_offset: span.start,
        end_offset: span.end,
        kind: err.kind.as_kind_str().to_string(),
        notes: err
            .notes
            .iter()
            .map(|(span, message, source_module)| {
                let note_span = DiagnosticSpan::from_span(span);
                DiagnosticNote {
                    span: note_span.clone(),
                    start_offset: note_span.start,
                    end_offset: note_span.end,
                    message: message.clone(),
                    source_module: source_module.clone(),
                }
            })
            .collect(),
        suggestions: err.suggestions.clone(),
        source_module: err.source_module.clone(),
    }
}

#[cfg(test)]
mod source_authority_tests {
    use super::*;

    #[test]
    fn native_standard_library_uses_selected_sources_without_embedded_fill() {
        let root = tempfile::tempdir().expect("temporary source root");
        let module = root.path().join("std/random/random.hew");
        std::fs::create_dir_all(module.parent().expect("module directory"))
            .expect("standard-library directory");
        let selected = "pub fn selected_source() -> i32 { 73 }\n";
        std::fs::write(&module, selected).expect("selected module");
        let mut options = hew_compile::FrontendOptions {
            module_search_paths: Some(vec![root.path().to_path_buf()]),
            ..Default::default()
        };
        add_embedded_standard_library(&mut options);
        assert_eq!(
            options
                .documents
                .read_bytes(&module)
                .expect("selected source"),
            selected.as_bytes()
        );
        let missing = options
            .documents
            .read_bytes(&root.path().join("std/math/math.hew"));
        assert_eq!(
            missing
                .expect_err("a partial native root must not borrow embedded modules")
                .kind(),
            std::io::ErrorKind::NotFound
        );

        options
            .documents
            .insert(&module, "pub fn editor_source() -> i32 { 81 }\n");
        add_embedded_standard_library(&mut options);
        assert_eq!(
            options
                .documents
                .read_bytes(&module)
                .expect("editor source"),
            b"pub fn editor_source() -> i32 { 81 }\n"
        );
    }

    #[test]
    fn distributed_names_are_refused_before_bytecode_emission() {
        for call in [
            r#"Node.publish("w", w, visibility: .Local)"#,
            r#"Node.lookup<Worker>("w")"#,
        ] {
            let source = format!("actor Worker {{ receive fn ping() {{}} }} fn main() {{ let w = spawn Worker; let _ = {call}; }}");
            let output = compile_to_sandbox_bytecode(&source, None).unwrap();
            assert!(output.bytecode.is_none());
            assert!(
                output
                    .diagnostics
                    .iter()
                    .any(|error| error.message.contains("Distributed node")
                        && error.message.contains("sandbox VM")),
                "{:?}",
                output.diagnostics
            );
        }
    }

    #[test]
    fn embedded_standard_library_typechecks_without_a_host_installation() {
        let mut options = hew_compile::FrontendOptions {
            documents: hew_compile::SourceSet::in_memory(),
            project_dir: Some(".".into()),
            ..Default::default()
        };
        assert_eq!(options.std_roots(), [std::path::Path::new(".")]);
        let root = tempfile::tempdir().expect("empty host directory");
        let virtual_root = root.path().join("only-in-memory");
        options.module_search_paths = Some(vec![virtual_root.clone()]);
        let (output, inputs) = compile_from_semantics(
            "import std.random; fn main() { random.seed(1); }",
            None,
            SANDBOX_BUFFER_LABEL,
            options,
            &mut Vec::new(),
            None,
        )
        .expect("embedded frontend");
        assert!(output.bytecode.is_some(), "{:?}", output.diagnostics);
        assert!(inputs.iter().any(|input| input.path
            == virtual_root.join("std/random/random.hew")
            && input.sha256.is_some()));
        assert!(!virtual_root.exists());
    }

    #[test]
    fn embedded_sources_keep_their_identity_beside_a_real_standard_library() {
        // Cargo runs the test in the crate directory. A filesystem lookup
        // would turn a relative document into an absolute checkout path.
        let root = std::path::Path::new("..");
        assert!(root.join("std/builtins.hew").is_file());
        let options = hew_compile::FrontendOptions {
            documents: hew_compile::SourceSet::in_memory(),
            project_dir: Some(".".into()),
            module_search_paths: Some(vec![root.into()]),
            ..Default::default()
        };
        let (output, inputs) = compile_from_semantics(
            "fn main() { println(42); }",
            None,
            SANDBOX_BUFFER_LABEL,
            options,
            &mut Vec::new(),
            None,
        )
        .expect("embedded frontend");
        assert!(output.bytecode.is_some(), "{:?}", output.diagnostics);
        assert!(
            inputs.iter().all(|input| input.path.is_relative()),
            "{inputs:?}"
        );
    }

    #[test]
    fn in_memory_standard_library_preserves_supplied_sources_and_embedded_fallback() {
        let root = std::path::Path::new("virtual-sandbox-source-root");
        let module = root.join("std/random/random.hew");
        let mut options = hew_compile::FrontendOptions {
            documents: hew_compile::SourceSet::in_memory(),
            module_search_paths: Some(vec![root.to_path_buf()]),
            ..Default::default()
        };
        let supplied = "pub fn selected_source() -> i32 { 73 }\n";
        options.documents.insert(&module, supplied);
        add_embedded_standard_library(&mut options);
        assert_eq!(
            options
                .documents
                .read_bytes(&module)
                .expect("supplied source"),
            supplied.as_bytes()
        );
        let (path, embedded) = embedded_standard_library()
            .iter()
            .find(|(path, _)| path.ends_with("std/math/math.hew"))
            .expect("embedded math module");
        assert_eq!(
            options
                .documents
                .read_bytes(&root.join(path.trim_start_matches("./")))
                .expect("embedded fallback"),
            embedded.as_bytes()
        );
    }
}
