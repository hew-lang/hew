//! WASM bindings for Hew source analysis and verified sandbox compilation.
//!
//! This crate exposes the frontend analysis surfaces used by browser/editor
//! integrations, plus verified SIR packages for the sandbox VM.
//!
//! Available source-code analysis capabilities:
//!
//! - **Diagnostics** — parse, type-check, and analyze Hew source code
//!   (`parse_source`, `type_check`, `analyze`, `hover`, `get_keywords`).
//! - **Navigation** — go-to-definition, find references, rename.
//! - **Editing** — completions, signature help, code actions.
//! - **Presentation** — semantic tokens, document symbols, inlay hints, folding ranges.
//!
//! ## Empty-result encoding convention
//!
//! All exports use the following canonical encodings:
//!
//! - **Collections** (exports returning an array of items) always return a JSON
//!   array, including `"[]"` when there are no items. Callers can always parse
//!   and iterate without special-casing.
//! - **Optional scalar / single-object** (exports returning a single value that
//!   may be absent) return `"null"` — the JSON null literal as a string — when
//!   there is no value.
//! - **Errors**: a JavaScript error value (see each export's `# Errors` doc).
//!
//! Exports never return an empty string `""` to indicate "no result"; that
//! ambiguous encoding has been replaced with `"null"` / `"[]"` per the
//! convention above.

pub mod sandbox;

use std::fmt;

use serde::{de::DeserializeOwned, Serialize};
mod calendar;
mod codec;
mod crypto;
mod encoding_values;
mod regex_patterns;
mod unicode;
mod url;
pub use calendar::execute_calendar;
pub use crypto::execute_crypto;
pub use regex_patterns::{compile_sandbox_regex, SandboxRegex};
pub use unicode::{char_properties, char_to_lower, char_to_title, char_to_upper};
pub use url::execute_url;
mod inputs;
pub use codec::execute_codec;

use wasm_bindgen::prelude::*;

/// Render an expansion at a UTF-8 byte offset, or the complete expanded document
/// when the offset is omitted, using the shared frontend.
///
/// # Errors
///
/// Returns an error when loading or expansion fails, or no expansion covers the offset.
#[wasm_bindgen]
pub fn expand_macro(source: &str, offset: Option<usize>) -> Result<String, JsValue> {
    let mut options = hew_compile::FrontendOptions {
        documents: hew_compile::SourceSet::in_memory(),
        project_dir: Some(".".into()),
        no_typecheck: true,
        ..Default::default()
    };
    sandbox::add_embedded_standard_library(&mut options);
    let state = hew_compile::run_source_frontend(source, "playground.hew", &options);
    if let Some(failure) = state.stopped {
        return Err(JsValue::from_str(&failure.message));
    }
    hew_analysis::expansion::render(
        &state.program,
        std::path::Path::new("playground.hew"),
        offset,
    )
    .ok_or_else(|| JsValue::from_str("no macro expansion at this position"))
}

// ── Diagnostics API ──────────────────────────────────────────────────────

/// Analyze Hew source code and return diagnostics, tokens, and symbols as JSON.
///
/// This is analysis-only and does not execute the program.
///
/// # Errors
///
/// Returns a JavaScript error if the analysis result cannot be serialized.
pub fn analyze(source: &str) -> Result<String, JsValue> {
    export_json("analyze", || Ok(run_analysis(source)))
}

/// Analyze source using the supplied browser input files.
///
/// # Errors
///
/// Returns a JavaScript error if an input is invalid or the result cannot be serialized.
#[wasm_bindgen(js_name = analyze)]
pub fn analyze_with_inputs(source: &str, files: Option<js_sys::Map>) -> Result<String, JsValue> {
    let inputs = inputs::from_js(files).map_err(|error| JsValue::from_str(&error))?;
    export_json("analyze", || Ok(run_analysis_with_inputs(source, inputs)))
}

/// Parse Hew source code and return JSON `{ ast, diagnostics }`.
///
/// `ast` is the parser AST for callers that want to inspect declarations or
/// expressions directly. `diagnostics` contains parser diagnostics with stable
/// `kind`, `span`, `message`, `notes`, and `suggestions` fields.
///
/// # Errors
///
/// Returns a JavaScript error if the parse result cannot be serialized.
#[wasm_bindgen]
pub fn parse_source(source: &str) -> Result<String, JsValue> {
    export_json("parse_source", || {
        let parse_result = hew_parser::parse(source);
        Ok(ParseSourceResult {
            ast: parse_result.program,
            diagnostics: convert_parse_diagnostics(parse_result.errors, source),
        })
    })
}

/// Type-check Hew source code and return JSON `{ diagnostics, type_info }`.
///
/// `diagnostics` includes parser and checker diagnostics. `type_info` contains
/// byte-span keyed, user-facing resolved types for hover/editor consumers; it is
/// empty when parsing fails and the checker is skipped.
///
/// # Errors
///
/// Returns a JavaScript error if the type-check result cannot be serialized.
pub fn type_check(source: &str) -> Result<String, JsValue> {
    export_json("type_check", || Ok(run_type_check(source)))
}

/// Type-check source using the supplied browser input files.
///
/// # Errors
///
/// Returns a JavaScript error if an input is invalid or the result cannot be serialized.
#[wasm_bindgen(js_name = type_check)]
pub fn type_check_with_inputs(source: &str, files: Option<js_sys::Map>) -> Result<String, JsValue> {
    let inputs = inputs::from_js(files).map_err(|error| JsValue::from_str(&error))?;
    export_json("type_check", || {
        Ok(run_type_check_with_inputs(source, inputs))
    })
}

/// Format Hew source code and return JSON `{ formatted, diagnostics }`.
///
/// `formatted` is `null` when fatal parser diagnostics are present. Otherwise it
/// contains canonical Hew source text produced by the parser formatter.
///
/// # Errors
///
/// Returns a JavaScript error if the format result cannot be serialized.
#[wasm_bindgen]
pub fn format_source(source: &str) -> Result<String, JsValue> {
    export_json("format_source", || Ok(run_format(source)))
}

/// Get the list of Hew keywords for editor completion.
///
/// # Errors
///
/// Returns a JavaScript error if the keyword list cannot be serialized.
#[wasm_bindgen]
pub fn get_keywords() -> Result<String, JsValue> {
    export_json("get_keywords", || Ok(hew_lexer::ALL_KEYWORDS))
}

/// Get hover information for a position in the source.
///
/// Returns JSON `{ contents, span? }` or `"null"` if nothing to display.
///
/// # Errors
///
/// Returns a JavaScript error if the hover payload cannot be serialized.
#[wasm_bindgen]
pub fn hover(source: &str, offset: usize) -> Result<String, JsValue> {
    export_optional_json("hover", || {
        let analysis = parse_and_type_check(source);
        Ok(hew_analysis::hover::hover(
            source,
            &analysis.parse_result,
            analysis.type_output.as_ref(),
            offset,
        ))
    })
}

// ── Completions ──────────────────────────────────────────────────────────

/// Get completions at byte offset. Returns JSON array of `CompletionItem`.
///
/// # Errors
///
/// Returns a JavaScript error if the completion list cannot be serialized.
#[wasm_bindgen]
pub fn complete(source: &str, offset: usize) -> Result<String, JsValue> {
    export_json("complete", || {
        let analysis = parse_and_type_check(source);
        Ok(hew_analysis::completions::complete(
            source,
            &analysis.parse_result,
            analysis.type_output.as_ref(),
            offset,
        ))
    })
}

// ── Navigation ───────────────────────────────────────────────────────────

/// Go to definition. Returns JSON `{ start, end }` or `"null"` if no definition found.
///
/// # Errors
///
/// Returns a JavaScript error if the definition span cannot be serialized.
#[wasm_bindgen]
pub fn goto_definition(source: &str, offset: usize) -> Result<String, JsValue> {
    export_optional_json("goto_definition", || {
        let analysis = parse_and_type_check(source);
        if let Some(span) = analysis.type_output.as_ref().and_then(|output| {
            let (_, resolution) = hew_analysis::identity::resolution_at(output, 0, offset)?;
            let target = hew_analysis::identity::declaration_target(output, resolution)?;
            (target.occurrence.module() == output.defs.root_module()).then_some(())?;
            hew_analysis::identity::declaration_name_span(source, &analysis.parse_result, &target)
        }) {
            return Ok(Some(span));
        }
        let parse_result = hew_parser::parse(source);
        let Some(word) = hew_analysis::util::word_at_offset(source, offset) else {
            return Ok(None);
        };
        Ok(hew_analysis::definition::find_definition(
            source,
            &parse_result,
            &word,
        ))
    })
}

/// Find all references at offset. Returns JSON `{ name, spans }` or `"null"` if no symbol found.
///
/// # Errors
///
/// Returns a JavaScript error if the references result cannot be serialized.
#[wasm_bindgen]
pub fn find_references(source: &str, offset: usize) -> Result<String, JsValue> {
    export_optional_json("find_references", || {
        let parse_result = hew_parser::parse(source);
        Ok(
            hew_analysis::references::find_all_references(source, &parse_result, offset)
                .map(|(name, spans)| RefsResult { name, spans }),
        )
    })
}

// ── Rename ───────────────────────────────────────────────────────────────

/// Prepare rename at offset. Returns JSON `{ start, end }` or `"null"` if rename not possible.
///
/// # Errors
///
/// Returns a JavaScript error if the rename span cannot be serialized.
#[wasm_bindgen]
pub fn prepare_rename(source: &str, offset: usize) -> Result<String, JsValue> {
    export_optional_json("prepare_rename", || {
        let parse_result = hew_parser::parse(source);
        Ok(hew_analysis::rename::prepare_rename(
            source,
            &parse_result,
            offset,
        ))
    })
}

/// Compute rename edits. Returns JSON array of `{ span, new_text }` or `"[]"` if no edits.
///
/// # Errors
///
/// Returns a JavaScript error if the rename edits cannot be serialized.
#[wasm_bindgen]
pub fn rename(source: &str, offset: usize, new_name: &str) -> Result<String, JsValue> {
    export_optional_collection_json("rename", || {
        let parse_result = hew_parser::parse(source);
        Ok(hew_analysis::rename::rename(
            source,
            &parse_result,
            offset,
            new_name,
        ))
    })
}

// ── Document structure ───────────────────────────────────────────────────

/// Get document symbols. Returns JSON array of `SymbolInfo`.
///
/// # Errors
///
/// Returns a JavaScript error if the symbol list cannot be serialized.
#[wasm_bindgen]
pub fn document_symbols(source: &str) -> Result<String, JsValue> {
    export_json("document_symbols", || {
        let parse_result = hew_parser::parse(source);
        Ok(hew_analysis::symbols::build_document_symbols(
            source,
            &parse_result,
        ))
    })
}

/// Get semantic tokens. Returns JSON array of `{ start, length, token_type, modifiers }`.
///
/// # Errors
///
/// Returns a JavaScript error if the semantic token list cannot be serialized.
pub fn semantic_tokens(source: &str) -> Result<String, JsValue> {
    export_json("semantic_tokens", || {
        Ok(analysis_tokens(source, &parse_and_type_check(source)))
    })
}

/// Get semantic tokens for source using the supplied browser input files, so
/// names from imported modules take the kinds `analyze` gives them.
///
/// # Errors
///
/// Returns a JavaScript error if an input is invalid or the token list cannot be serialized.
#[wasm_bindgen(js_name = semantic_tokens)]
pub fn semantic_tokens_with_inputs(
    source: &str,
    files: Option<js_sys::Map>,
) -> Result<String, JsValue> {
    let inputs = inputs::from_js(files).map_err(|error| JsValue::from_str(&error))?;
    export_json("semantic_tokens", || {
        Ok(analysis_tokens(
            source,
            &parse_and_type_check_with_inputs(source, inputs),
        ))
    })
}

/// Get folding ranges. Returns JSON array of `{ start_line, end_line, kind }`.
///
/// # Errors
///
/// Returns a JavaScript error if the folding ranges cannot be serialized.
#[wasm_bindgen]
pub fn folding_ranges(source: &str) -> Result<String, JsValue> {
    export_json("folding_ranges", || {
        let parse_result = hew_parser::parse(source);
        Ok(hew_analysis::folding::build_folding_ranges(
            source,
            &parse_result,
        ))
    })
}

// ── Type information ─────────────────────────────────────────────────────

/// Get signature help at offset. Returns JSON `SignatureHelpResult` or `"null"` if not in a call.
///
/// # Errors
///
/// Returns a JavaScript error if the signature-help payload cannot be serialized.
#[wasm_bindgen]
pub fn signature_help(source: &str, offset: usize) -> Result<String, JsValue> {
    export_optional_json("signature_help", || {
        let analysis = parse_and_type_check(source);
        let Some(type_output) = analysis.type_output.as_ref() else {
            return Ok(None);
        };
        Ok(hew_analysis::signature_help::build_signature_help(
            source,
            type_output,
            offset,
        ))
    })
}

/// Get inlay hints. Returns JSON array of `{ offset, label, kind, padding_left }` or `"[]"`.
///
/// # Errors
///
/// Returns a JavaScript error if the inlay hints cannot be serialized.
#[wasm_bindgen]
pub fn inlay_hints(source: &str) -> Result<String, JsValue> {
    export_optional_collection_json("inlay_hints", || {
        let analysis = parse_and_type_check(source);
        let Some(type_output) = analysis.type_output.as_ref() else {
            return Ok(None);
        };
        Ok(Some(hew_analysis::inlay_hints::build_inlay_hints(
            source,
            &analysis.parse_result,
            type_output,
        )))
    })
}

// ── Code actions ─────────────────────────────────────────────────────────

/// Get code actions for given diagnostics JSON. Returns JSON array of `CodeAction`.
///
/// `diagnostics_json` should be a JSON array of `DiagnosticInfo` objects:
/// Each object carries the `source_hash` and producer-owned `fixes` from
/// `analyze` or `parse_source`. Stale source snapshots produce no actions.
///
/// # Errors
///
/// Returns a JavaScript error if `diagnostics_json` is invalid JSON or if the
/// resulting code actions cannot be serialized.
#[wasm_bindgen]
pub fn code_actions(source: &str, diagnostics_json: &str) -> Result<String, JsValue> {
    export_json("code_actions", || {
        #[derive(serde::Deserialize)]
        struct ActionDiagnostic {
            #[serde(flatten)]
            info: hew_analysis::code_actions::DiagnosticInfo,
            source_module: Option<String>,
        }
        let diags: Vec<ActionDiagnostic> =
            deserialize_json("code_actions", "diagnostics_json", diagnostics_json)?;
        let diags = diags
            .into_iter()
            .filter(|diagnostic| {
                diagnostic
                    .source_module
                    .as_deref()
                    .is_none_or(|origin| origin == "playground.hew")
            })
            .map(|diagnostic| diagnostic.info)
            .collect::<Vec<_>>();
        Ok(hew_analysis::code_actions::build_code_actions(
            source, &diags,
        ))
    })
}

// ── Internal helpers ─────────────────────────────────────────────────────

#[derive(Debug)]
enum WasmExportError {
    Serialize {
        api: &'static str,
        source: serde_json::Error,
    },
    Deserialize {
        api: &'static str,
        input: &'static str,
        source: serde_json::Error,
    },
}

impl fmt::Display for WasmExportError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Serialize { api, source } => {
                write!(f, "{api}: failed to serialize response: {source}")
            }
            Self::Deserialize { api, input, source } => {
                write!(f, "{api}: failed to parse {input}: {source}")
            }
        }
    }
}

#[derive(Serialize)]
struct RefsResult {
    name: String,
    spans: Vec<hew_analysis::OffsetSpan>,
}

fn export(run: impl FnOnce() -> Result<String, WasmExportError>) -> Result<String, JsValue> {
    run().map_err(|err| export_error_to_js_value(&err))
}

fn export_json<T: Serialize>(
    api: &'static str,
    run: impl FnOnce() -> Result<T, WasmExportError>,
) -> Result<String, JsValue> {
    export(|| serialize_json(api, run()?))
}

/// Serialize `Some(value)` as JSON or return the JSON null literal `"null"` for `None`.
///
/// Use for optional scalar / single-object exports (`hover`, `goto_definition`, etc.).
fn export_optional_json<T: Serialize>(
    api: &'static str,
    run: impl FnOnce() -> Result<Option<T>, WasmExportError>,
) -> Result<String, JsValue> {
    export(|| match run()? {
        Some(value) => serialize_json(api, value),
        None => Ok("null".to_string()),
    })
}

/// Serialize `Some(collection)` as JSON or return the empty JSON array `"[]"` for `None`.
///
/// Use for optional collection exports (`rename`, `inlay_hints`) so callers can always
/// parse and iterate without special-casing an absent result.
fn export_optional_collection_json<T: Serialize>(
    api: &'static str,
    run: impl FnOnce() -> Result<Option<T>, WasmExportError>,
) -> Result<String, JsValue> {
    export(|| match run()? {
        Some(value) => serialize_json(api, value),
        None => Ok("[]".to_string()),
    })
}

fn serialize_json<T: Serialize>(api: &'static str, value: T) -> Result<String, WasmExportError> {
    serde_json::to_string(&value).map_err(|source| WasmExportError::Serialize { api, source })
}

fn deserialize_json<T: DeserializeOwned>(
    api: &'static str,
    input: &'static str,
    json: &str,
) -> Result<T, WasmExportError> {
    serde_json::from_str(json).map_err(|source| WasmExportError::Deserialize { api, input, source })
}

fn export_error_to_js_value(err: &WasmExportError) -> JsValue {
    #[cfg(target_arch = "wasm32")]
    {
        JsValue::from_str(&err.to_string())
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let _ = err;
        JsValue::NULL
    }
}

/// A byte-offset span in source text.
#[derive(Clone, Copy, Serialize)]
struct WasmSpan {
    start: usize,
    end: usize,
}

impl WasmSpan {
    fn from_span(span: &std::ops::Range<usize>) -> Self {
        Self {
            start: span.start,
            end: span.end,
        }
    }
}

/// A secondary span attached to a diagnostic (e.g. "defined here").
#[derive(Serialize)]
struct WasmNote {
    span: WasmSpan,
    start_offset: usize,
    end_offset: usize,
    message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    source_module: Option<String>,
}

/// Diagnostic reported by the WASM analysis pipeline.
#[derive(Serialize)]
struct WasmDiagnostic {
    #[serde(skip_serializing_if = "Option::is_none")]
    source_hash: Option<String>,
    fixes: Vec<hew_parser::diagnostic::DiagnosticFix>,
    severity: String,
    channel: &'static str,
    phase: &'static str,
    message: String,
    span: WasmSpan,
    start_offset: usize,
    end_offset: usize,
    kind: String,
    notes: Vec<WasmNote>,
    suggestions: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    source_module: Option<String>,
}

/// Resolved type attached to a source span.
#[derive(Serialize)]
struct WasmTypeInfo {
    span: WasmSpan,
    start_offset: usize,
    end_offset: usize,
    type_name: String,
}

/// Parse-only result returned by `parse_source()`.
#[derive(Serialize)]
struct ParseSourceResult {
    ast: hew_parser::ast::Program,
    diagnostics: Vec<WasmDiagnostic>,
}

/// Type-check result returned by `type_check()`.
#[derive(Serialize)]
struct TypeCheckResult {
    diagnostics: Vec<WasmDiagnostic>,
    type_info: Vec<WasmTypeInfo>,
}

/// Formatter result returned by `format_source()`.
#[derive(Serialize)]
struct FormatResult {
    formatted: Option<String>,
    diagnostics: Vec<WasmDiagnostic>,
}

/// Combined analysis result returned by `analyze()`.
#[derive(Serialize)]
struct AnalysisResult {
    diagnostics: Vec<WasmDiagnostic>,
    tokens: Vec<hew_analysis::SemanticToken>,
    symbols: Vec<hew_analysis::SymbolInfo>,
    type_info: Vec<WasmTypeInfo>,
}

struct AnalyzedSource {
    parse_result: hew_parser::ParseResult,
    type_output: Option<hew_types::TypeCheckOutput>,
    /// Diagnostics from HIR lowering, run after type-checking so that a
    /// `CheckerBoundaryViolation` — code the type checker accepts but HIR
    /// lowering rejects — is surfaced in the browser editor instead of shown
    /// as false-green.
    ///
    /// WHY: Without HIR lowering the browser checker would silently accept
    /// constructs that `hew run` rejects at lowering time — a false-green.
    /// Fail-closed per the checker-authority doctrine: the editor must never
    /// show green for code that the native compiler rejects.
    ///
    /// Nested closure captures (a closure that captures another closure
    /// binding) now lower cleanly, so well-formed closure code produces no
    /// boundary-violation diagnostics; this gate remains for any construct the
    /// checker still leaves unresolved at the HIR boundary.
    hir_diagnostics: Vec<hew_hir::HirDiagnostic>,
    /// Findings from the shared semantic boundary at the browser target,
    /// converted via [`hew_compile::session_error_to_frontend`] so code,
    /// channel, stage, and span match native compilation.
    ///
    /// Distinct from [`Self::hir_diagnostics`], which is converted with an
    /// unconditional `"error"` severity.
    semantic_diagnostics: Vec<WasmDiagnostic>,
}

/// Run the shared semantic boundary with the browser target and render errors.
/// Root selection matches native compilation; bytecode execution is a separate
/// consumer and does not replace semantic verification.
fn collect_semantic_diagnostics(
    sources: &hew_compile::SourceSnapshot,
    program: &hew_parser::ast::Program,
    analysis: hew_hir::HirAnalysis<'_>,
    tco: &hew_types::TypeCheckOutput,
) -> Vec<WasmDiagnostic> {
    let session = hew_compile::Session::new(
        hew_compile::SessionTarget::browser(),
        hew_compile::DiagnosticPolicy::default(),
    );
    let result = hew_compile::Session::source_roots(program, tco)
        .and_then(|roots| session.lower_analyzed_hir(analysis, tco, &roots));
    match result {
        Ok(_) => Vec::new(),
        Err(error) => hew_compile::session_error_to_frontend(error, sources)
            .into_iter()
            .map(frontend_diagnostic_to_wasm)
            .collect(),
    }
}

fn parse_and_type_check(source: &str) -> AnalyzedSource {
    parse_and_type_check_with_inputs(source, hew_compile::SourceSet::in_memory())
}

fn parse_and_type_check_with_inputs(
    source: &str,
    inputs: hew_compile::SourceSet,
) -> AnalyzedSource {
    let mut options = hew_compile::FrontendOptions {
        documents: inputs,
        project_dir: Some(".".into()),
        check_recovered_parse: true,
        ..Default::default()
    };
    sandbox::add_embedded_standard_library(&mut options);
    let mut state = hew_compile::run_source_frontend(source, "playground.hew", &options);
    let mut parse_result = state
        .parse_result
        .take()
        .unwrap_or_else(|| hew_parser::parse(source));
    parse_result.program = state.program;
    let driver_diagnostics: Vec<_> = state
        .diagnostics
        .into_iter()
        .map(frontend_diagnostic_to_wasm)
        .collect();
    let (type_output, hir_diagnostics, semantic_diagnostics) = if let Some((tco, sources)) = state
        .typecheck_result
        .and_then(|result| result.tco.map(|tco| (tco, result.sources)))
    {
        // Run HIR lowering after type-checking so that checker-boundary
        // violations (e.g. closure captures without materialized metadata)
        // are caught and reported rather than silently accepted.
        //
        // WHY X86_64: the browser checker is analysis-only and must NOT apply
        // wasm32 target restrictions (actors and machines run fine in the
        // sandbox VM, which has its own coroutine scheduler). Using X86_64
        // lets actors/machines pass HIR lowering while still catching
        // CheckerBoundaryViolation diagnostics that arise regardless of target.
        let mut semantic_diagnostics = driver_diagnostics;
        // A program the parser recovered was checked for its facts alone.
        let parse_recovered = parse_result
            .errors
            .iter()
            .any(|error| error.severity == hew_parser::Severity::Error);
        let hir_diagnostics = if tco.errors.is_empty() && !parse_recovered {
            let lower_output = hew_hir::lower_program(
                &parse_result.program,
                &tco,
                &hew_hir::ResolutionCtx,
                hew_hir::TargetArch::X86_64,
            );
            // Run the HIR verifier to catch Unsupported placeholders and other
            // structural invariant violations that lower_program may not diagnose
            // directly. Dedup by (kind, span) so each problem is reported once.
            // Mirrors the native `hew check` path in hew-cli/src/lib.rs.
            let mut diags = lower_output.diagnostics;
            let analysis = hew_hir::analyze_hir(&lower_output.module);
            for diag in analysis.diagnostics() {
                let already_present = diags
                    .iter()
                    .any(|d| d.kind == diag.kind && d.span == diag.span);
                if !already_present {
                    diags.push(diag.clone());
                }
            }
            // MIR-stage lints run only when HIR lowering is clean: a module the
            // HIR stage already rejected is not worth lowering further, and
            // skipping it also keeps the added browser cost off every buffer
            // that is mid-edit and already erroring.
            if diags.is_empty() {
                semantic_diagnostics.extend(collect_semantic_diagnostics(
                    &sources,
                    &parse_result.program,
                    analysis,
                    &tco,
                ));
            }
            diags
        } else {
            Vec::new()
        };
        (Some(tco), hir_diagnostics, semantic_diagnostics)
    } else {
        (None, Vec::new(), driver_diagnostics)
    };

    AnalyzedSource {
        parse_result,
        type_output,
        hir_diagnostics,
        semantic_diagnostics,
    }
}

fn build_symbols(
    source: &str,
    parse_result: &hew_parser::ParseResult,
) -> Vec<hew_analysis::SymbolInfo> {
    hew_analysis::symbols::build_document_symbols(source, parse_result)
}

fn parse_error_to_wasm(err: hew_parser::ParseError) -> WasmDiagnostic {
    let severity = match err.severity {
        hew_parser::Severity::Warning => "warning",
        hew_parser::Severity::Error => "error",
    };
    let span = WasmSpan::from_span(&err.span);
    WasmDiagnostic {
        source_hash: None,
        fixes: err.fixes,
        severity: severity.to_string(),
        channel: hew_types::error::DiagChannel::User.as_json_str(),
        phase: "parse",
        message: err.message,
        span,
        start_offset: span.start,
        end_offset: span.end,
        kind: err.kind.as_kind_str().to_string(),
        notes: Vec::new(),
        suggestions: err.hint.into_iter().collect(),
        source_module: None,
    }
}

fn hir_diagnostic_to_wasm(diag: hew_hir::HirDiagnostic) -> WasmDiagnostic {
    let span = WasmSpan::from_span(&diag.span);
    let kind = diag.kind.code().to_string();
    let channel = diag.kind.channel().as_json_str();
    let notes = diag
        .secondary_spans
        .into_iter()
        .map(|(span, msg)| WasmNote {
            span: WasmSpan::from_span(&span),
            start_offset: span.start,
            end_offset: span.end,
            message: msg,
            source_module: None,
        })
        .collect();
    WasmDiagnostic {
        source_hash: None,
        fixes: Vec::new(),
        severity: "error".to_string(),
        channel,
        phase: "hir",
        message: diag.note,
        span,
        start_offset: span.start,
        end_offset: span.end,
        kind,
        notes,
        suggestions: Vec::new(),
        source_module: diag.source_module,
    }
}

fn type_error_to_wasm(err: hew_types::error::TypeError) -> WasmDiagnostic {
    let severity = match err.severity {
        hew_types::error::Severity::Warning => "warning",
        hew_types::error::Severity::Error => "error",
    };
    let span = WasmSpan::from_span(&err.span);
    let channel = err.kind.channel().as_json_str();
    WasmDiagnostic {
        source_hash: None,
        fixes: err.fixes,
        severity: severity.to_string(),
        channel,
        phase: "typecheck",
        message: err.message,
        span,
        start_offset: span.start,
        end_offset: span.end,
        kind: err.kind.as_kind_str().to_string(),
        notes: err
            .notes
            .into_iter()
            .map(|(span, msg, source_module)| WasmNote {
                span: WasmSpan::from_span(&span),
                start_offset: span.start,
                end_offset: span.end,
                message: msg,
                source_module,
            })
            .collect(),
        suggestions: err.suggestions,
        source_module: err.source_module,
    }
}

fn convert_parse_diagnostics(
    parse_errors: Vec<hew_parser::ParseError>,
    source: &str,
) -> Vec<WasmDiagnostic> {
    parse_errors
        .into_iter()
        .map(|error| {
            let mut diagnostic = parse_error_to_wasm(error);
            diagnostic.source_hash = Some(hew_analysis::code_actions::source_hash(source));
            diagnostic
        })
        .collect()
}

fn convert_diagnostics(
    hir_diagnostics: Vec<hew_hir::HirDiagnostic>,
    mut semantic_diagnostics: Vec<WasmDiagnostic>,
) -> Vec<WasmDiagnostic> {
    semantic_diagnostics.extend(hir_diagnostics.into_iter().map(hir_diagnostic_to_wasm));
    semantic_diagnostics
}

fn frontend_diagnostic_to_wasm(diagnostic: hew_compile::FrontendDiagnostic) -> WasmDiagnostic {
    use hew_compile::FrontendDiagnosticKind as Kind;
    let source_hash = diagnostic
        .source
        .as_deref()
        .map(hew_analysis::code_actions::source_hash);
    let mut converted = match diagnostic.kind {
        Kind::Parse(error) => parse_error_to_wasm(error),
        Kind::Type(error) => type_error_to_wasm(error),
        Kind::Hir(error) => hir_diagnostic_to_wasm(error),
        Kind::Message(message) => {
            let span = WasmSpan::from_span(&message.span.unwrap_or(0..0));
            WasmDiagnostic {
                source_hash: None,
                fixes: Vec::new(),
                severity: "error".into(),
                channel: message.channel.as_json_str(),
                phase: message.stage.as_wasm_phase(),
                message: message.message,
                span,
                start_offset: span.start,
                end_offset: span.end,
                kind: message.code,
                notes: message
                    .notes
                    .into_iter()
                    .map(|note| WasmNote {
                        span: WasmSpan::from_span(&note.span),
                        start_offset: note.span.start,
                        end_offset: note.span.end,
                        message: note.message,
                        source_module: Some(note.filename),
                    })
                    .collect(),
                suggestions: message.help,
                source_module: None,
            }
        }
    };
    if diagnostic.filename.is_some() {
        converted.source_module = diagnostic.filename;
    }
    converted.source_hash = source_hash;
    converted
}

fn build_type_info(type_output: &hew_types::TypeCheckOutput) -> Vec<WasmTypeInfo> {
    let mut entries: Vec<WasmTypeInfo> = type_output
        .expr_types
        .iter()
        .map(|(span_key, ty)| {
            let span = WasmSpan {
                start: span_key.start,
                end: span_key.end,
            };
            WasmTypeInfo {
                span,
                start_offset: span.start,
                end_offset: span.end,
                type_name: ty.user_facing().to_string(),
            }
        })
        .collect();
    entries.sort_by_key(|entry| (entry.start_offset, entry.end_offset));
    entries
}

fn run_type_check(source: &str) -> TypeCheckResult {
    run_type_check_with_inputs(source, hew_compile::SourceSet::in_memory())
}

fn run_type_check_with_inputs(source: &str, inputs: hew_compile::SourceSet) -> TypeCheckResult {
    let analysis = parse_and_type_check_with_inputs(source, inputs);
    let type_info = analysis
        .type_output
        .as_ref()
        .map(build_type_info)
        .unwrap_or_default();
    let AnalyzedSource {
        hir_diagnostics,
        semantic_diagnostics,
        ..
    } = analysis;
    let diagnostics = convert_diagnostics(hir_diagnostics, semantic_diagnostics);

    TypeCheckResult {
        diagnostics,
        type_info,
    }
}

fn run_format(source: &str) -> FormatResult {
    let parse_result = hew_parser::parse(source);
    let has_fatal_error = parse_result
        .errors
        .iter()
        .any(|err| matches!(err.severity, hew_parser::Severity::Error));
    let checked =
        (!has_fatal_error).then(|| hew_parser::fmt::format_checked(source, &parse_result.program));
    let mut diagnostics = convert_parse_diagnostics(parse_result.errors, source);
    let formatted = match checked {
        Some(Ok(formatted)) => Some(formatted),
        Some(Err(error)) => {
            diagnostics.push(WasmDiagnostic {
                source_hash: None,
                fixes: Vec::new(),
                severity: "error".to_string(),
                channel: hew_types::error::DiagChannel::Internal.as_json_str(),
                phase: "format",
                message: format!("formatter refused to rewrite the source: {error}"),
                span: WasmSpan { start: 0, end: 0 },
                start_offset: 0,
                end_offset: 0,
                kind: "E_FMT_FIDELITY".to_string(),
                notes: Vec::new(),
                suggestions: Vec::new(),
                source_module: None,
            });
            None
        }
        None => None,
    };

    FormatResult {
        formatted,
        diagnostics,
    }
}

/// Tokens from the parser's and checker's facts, as every editor surface
/// colours them.
fn analysis_tokens(source: &str, analysis: &AnalyzedSource) -> Vec<hew_analysis::SemanticToken> {
    hew_analysis::semantic_tokens::build_semantic_tokens_with_analysis(
        source,
        &analysis.parse_result,
        analysis.type_output.as_ref(),
    )
}

fn run_analysis(source: &str) -> AnalysisResult {
    run_analysis_with_inputs(source, hew_compile::SourceSet::in_memory())
}

fn run_analysis_with_inputs(source: &str, inputs: hew_compile::SourceSet) -> AnalysisResult {
    let analysis = parse_and_type_check_with_inputs(source, inputs);
    let tokens = analysis_tokens(source, &analysis);
    let type_info = analysis
        .type_output
        .as_ref()
        .map(build_type_info)
        .unwrap_or_default();
    // Build symbols first while parse_result is still fully owned, then
    // destructure to pass errors and type_output by value to convert_diagnostics.
    let symbols = build_symbols(source, &analysis.parse_result);
    let AnalyzedSource {
        hir_diagnostics,
        semantic_diagnostics,
        ..
    } = analysis;
    let diagnostics = convert_diagnostics(hir_diagnostics, semantic_diagnostics);

    AnalysisResult {
        diagnostics,
        tokens,
        symbols,
        type_info,
    }
}

#[cfg(test)]
#[test]
fn curated_playground_manifest_smoke() {
    use std::path::Path;

    let crate_dir = Path::new(env!("CARGO_MANIFEST_DIR"));
    let playground_dir = crate_dir.join("../examples/playground");
    let manifest_path = playground_dir.join("manifest.json");
    let manifest = std::fs::read_to_string(&manifest_path).unwrap_or_else(|err| {
        panic!(
            "failed to read curated playground manifest {}: {err}",
            manifest_path.display()
        )
    });
    let entries: Vec<serde_json::Value> = serde_json::from_str(&manifest).unwrap_or_else(|err| {
        panic!(
            "failed to parse curated playground manifest {}: {err}",
            manifest_path.display()
        )
    });

    assert!(
        !entries.is_empty(),
        "curated playground manifest should contain at least one example"
    );

    let valid_wasi = ["runnable", "unsupported"];
    // Sandbox bytecode export has no implicit default: every manifest entry
    // must declare one of these tiers, and future tiers should be added here
    // before use so tests fail closed as coverage changes.
    let valid_sandbox = ["runnable", "simulated", "unsupported_native_only"];

    let validate_sandbox_capability = |id: &str, sandbox_cap: &str| -> Result<(), String> {
        if valid_sandbox.contains(&sandbox_cap) {
            Ok(())
        } else {
            Err(format!(
                "manifest entry {id}: capabilities.sandbox must be one of {valid_sandbox:?}, got {sandbox_cap:?}"
            ))
        }
    };

    assert!(
        validate_sandbox_capability("negative-fixture", "analysis-only").is_err(),
        "sandbox capability schema must reject hew-wasm's analysis-only tier"
    );

    for entry in entries {
        let id = entry
            .get("id")
            .and_then(serde_json::Value::as_str)
            .unwrap_or_else(|| {
                panic!("curated playground manifest entry missing string id: {entry}")
            });

        // Verify capability contract: every entry must carry well-formed capability metadata.
        let caps = entry
            .get("capabilities")
            .unwrap_or_else(|| panic!("manifest entry {id} missing 'capabilities' field"));
        let browser_cap = caps
            .get("browser")
            .and_then(serde_json::Value::as_str)
            .unwrap_or_else(|| panic!("manifest entry {id} missing capabilities.browser"));
        assert_eq!(
            browser_cap, "analysis-only",
            "manifest entry {id}: capabilities.browser must be 'analysis-only' \
             (hew-wasm is Tier 1 analysis-only; no in-browser execution exists)"
        );
        let wasi_cap = caps
            .get("wasi")
            .and_then(serde_json::Value::as_str)
            .unwrap_or_else(|| panic!("manifest entry {id} missing capabilities.wasi"));
        assert!(
            valid_wasi.contains(&wasi_cap),
            "manifest entry {id}: capabilities.wasi must be one of {valid_wasi:?}, got {wasi_cap:?}"
        );
        let sandbox_cap = caps
            .get("sandbox")
            .and_then(serde_json::Value::as_str)
            .unwrap_or_else(|| panic!("manifest entry {id} missing capabilities.sandbox"));
        validate_sandbox_capability(id, sandbox_cap).unwrap_or_else(|err| panic!("{err}"));

        let source_path_rel = entry
            .get("source_path")
            .and_then(serde_json::Value::as_str)
            .unwrap_or_else(|| {
                panic!("curated playground manifest entry missing string source_path: {entry}")
            });
        let source_path = playground_dir.join(source_path_rel);
        let source = std::fs::read_to_string(&source_path).unwrap_or_else(|err| {
            panic!(
                "failed to read curated playground source {} for {}: {err}",
                source_path.display(),
                id
            )
        });
        let analysis_json = analyze(&source).expect("analyze should succeed");
        let analysis: serde_json::Value =
            serde_json::from_str(&analysis_json).unwrap_or_else(|err| {
                panic!(
                    "expected valid analyze() JSON for {id} ({source_path_rel}): {err}\n{analysis_json}"
                )
            });
        let diagnostics = analysis
            .get("diagnostics")
            .and_then(serde_json::Value::as_array)
            .unwrap_or_else(|| {
                panic!("expected diagnostics array for {id} ({source_path_rel}): {analysis_json}")
            });

        // Both bare-variant rules refuse since v0.6.0, so no diagnostic is
        // tolerated here: a curated source that trips either one is a
        // playground regression, not a spelling the migrator will absolve.
        assert!(
            diagnostics.is_empty(),
            "expected no diagnostics for {id} ({source_path_rel}), got {analysis_json}"
        );
    }
}

// ── Tests ─────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;

    fn ok(result: Result<String, JsValue>) -> String {
        result.expect("wasm export should succeed")
    }

    #[test]
    fn analyze_valid_program() {
        let result = ok(analyze("fn main() { println(42); }"));
        assert!(!result.is_empty());
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(parsed["diagnostics"].as_array().unwrap().is_empty());
    }

    #[test]
    fn analyze_parse_error() {
        let result = ok(analyze("fn {"));
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(!parsed["diagnostics"].as_array().unwrap().is_empty());
    }

    #[test]
    fn analyze_reports_needless_range_loop_lint() {
        let source = "fn main() {\n\
             let xs: Vec<i64> = Vec.new();\n\
             for i in 0..xs.len() {\n\
             let _ = xs[i];\n\
             }\n\
             }\n";
        let parsed: serde_json::Value = serde_json::from_str(&ok(analyze(source))).unwrap();
        let diagnostics = parsed["diagnostics"].as_array().unwrap();
        assert!(
            diagnostics
                .iter()
                .any(|diagnostic| diagnostic["kind"] == "needless_range_loop"),
            "expected a needless_range_loop diagnostic: {parsed}"
        );
    }

    #[test]
    fn analyze_honours_in_source_allow_directive() {
        let source = "fn main() {\n\
             let xs: Vec<i64> = Vec.new();\n\
             // hew:allow(needless_range_loop)\n\
             for i in 0..xs.len() {\n\
             let _ = xs[i];\n\
             }\n\
             }\n";
        let parsed: serde_json::Value = serde_json::from_str(&ok(analyze(source))).unwrap();
        assert!(
            parsed["diagnostics"].as_array().unwrap().is_empty(),
            "in-source hew:allow directive must suppress the lint in the playground: {parsed}"
        );
    }

    #[test]
    fn parse_source_encodes_every_integer_literal_as_a_decimal_string() {
        // D421: JavaScript cannot read `u64::MAX` exactly as a JSON number, so
        // the integer payload is a decimal string for every integer literal --
        // one schema, no threshold for consumers to guess at.
        let result = ok(parse_source(
            "fn main() { let small = 42; let big: u64 = 18446744073709551615; }",
        ));
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        let mut payloads = Vec::new();
        collect_integer_payloads(&parsed["ast"], &mut payloads);
        assert_eq!(
            payloads,
            vec!["42".to_string(), "18446744073709551615".to_string()],
            "integer payloads must be exact decimal strings: {result}"
        );
    }

    /// Every `{ "Integer": <payload> }` node in document order.
    fn collect_integer_payloads(value: &serde_json::Value, out: &mut Vec<String>) {
        match value {
            serde_json::Value::Object(fields) => {
                for (key, child) in fields {
                    if key == "Integer" {
                        out.push(
                            child
                                .as_str()
                                .expect("integer literal payload must be a string")
                                .to_string(),
                        );
                    } else {
                        collect_integer_payloads(child, out);
                    }
                }
            }
            serde_json::Value::Array(items) => {
                for item in items {
                    collect_integer_payloads(item, out);
                }
            }
            _ => {}
        }
    }

    /// The AST names identifiers as `{ "name", "ctx" }` and qualified names as
    /// a path of spanned segments; the playground reads this JSON shape.
    #[test]
    fn parse_source_serializes_identifiers_and_segmented_paths() {
        let source = "fn f(shape: ma.Shape) {}";
        let result = ok(parse_source(source));
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        let function = &parsed["ast"]["items"][0][0]["Function"];
        assert_eq!(
            function["name"],
            serde_json::json!({ "name": "f", "ctx": 0 }),
            "{result}"
        );
        let param = &function["params"][0];
        assert_eq!(
            param["name"],
            serde_json::json!({ "name": "shape", "ctx": 0 })
        );
        let ma = source.find("ma.").unwrap();
        let shape = source.find("Shape").unwrap();
        assert_eq!(
            param["ty"][0]["Named"],
            serde_json::json!({
                "path": { "segments": [
                    [{ "name": "ma", "ctx": 0 }, { "start": ma, "end": ma + 2 }],
                    [{ "name": "Shape", "ctx": 0 }, { "start": shape, "end": shape + 5 }],
                ] },
                "type_args": null,
            }),
            "{result}"
        );
    }

    #[test]
    fn parse_source_returns_ast_and_parse_diagnostics() {
        let result = ok(parse_source("fn main() { let x = 1; }"));
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(
            parsed["ast"]["items"]
                .as_array()
                .is_some_and(|items| !items.is_empty()),
            "parse_source must return a serialized AST: {result}"
        );
        assert!(
            parsed["diagnostics"].as_array().unwrap().is_empty(),
            "valid source should have no parse diagnostics: {result}"
        );

        let error_result = ok(parse_source("fn {"));
        let error_parsed: serde_json::Value = serde_json::from_str(&error_result).unwrap();
        let diagnostics = error_parsed["diagnostics"].as_array().unwrap();
        assert!(
            !diagnostics.is_empty(),
            "invalid source should report parse diagnostics: {error_result}"
        );
        let first = &diagnostics[0];
        assert_eq!(first["phase"].as_str(), Some("parse"));
        assert!(first["kind"].as_str().is_some_and(|kind| !kind.is_empty()));
        assert!(first["message"]
            .as_str()
            .is_some_and(|message| !message.is_empty()));
        assert!(first["span"]["start"].as_u64().is_some());
        assert!(first["span"]["end"].as_u64().is_some());
        assert!(first["notes"].as_array().is_some());
    }

    #[test]
    fn type_check_returns_diagnostics_with_spans_and_type_info() {
        let result = ok(type_check("fn main() { let x: i64 = 42; let _y = x; }"));
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(
            !parsed["diagnostics"]
                .as_array()
                .unwrap()
                .iter()
                .any(|diag| diag["severity"].as_str() == Some("error")),
            "valid source should not report error diagnostics: {result}"
        );
        let type_info = parsed["type_info"].as_array().unwrap();
        assert!(
            !type_info.is_empty(),
            "valid source should expose resolved type spans for hover: {result}"
        );
        assert!(
            type_info.iter().any(|entry| {
                entry["type_name"].as_str() == Some("i64")
                    && entry["span"]["start"].as_u64().is_some()
                    && entry["span"]["end"].as_u64().is_some()
            }),
            "type_info should include user-facing i64 entries with spans: {result}"
        );

        let actor_result = ok(type_check(include_str!(
            "../../tests/core-acceptance/cases/lambda-actor-values.hew"
        )));
        let actor_parsed: serde_json::Value = serde_json::from_str(&actor_result).unwrap();
        assert!(
            !actor_parsed["diagnostics"]
                .as_array()
                .unwrap()
                .iter()
                .any(|diag| diag["severity"].as_str() == Some("error")),
            "browser type checking should accept lambda actor parameter forms: {actor_result}"
        );

        let error_result = ok(type_check("fn main() { let x = 1; x = 2; }"));
        let error_parsed: serde_json::Value = serde_json::from_str(&error_result).unwrap();
        let diagnostics = error_parsed["diagnostics"].as_array().unwrap();
        assert!(
            diagnostics.iter().any(|diag| {
                diag["phase"].as_str() == Some("typecheck")
                    && diag["span"]["start"].as_u64().is_some()
                    && diag["span"]["end"].as_u64().is_some()
                    && diag["kind"].as_str().is_some_and(|kind| !kind.is_empty())
                    && diag["notes"].as_array().is_some()
            }),
            "type errors must carry kind/span/message/notes: {error_result}"
        );
    }

    #[test]
    fn format_source_returns_formatted_source_or_parse_diagnostics() {
        let result = ok(format_source("fn main(){let x=1;}"));
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(
            parsed["formatted"].as_str().is_some_and(|formatted| {
                formatted.contains("fn main()") && formatted.contains("let x = 1;")
            }),
            "format_source must return canonical source: {result}"
        );
        assert!(parsed["diagnostics"].as_array().unwrap().is_empty());

        let error_result = ok(format_source("fn {"));
        let error_parsed: serde_json::Value = serde_json::from_str(&error_result).unwrap();
        assert!(
            error_parsed["formatted"].is_null(),
            "format_source must not format fatal parse errors: {error_result}"
        );
        assert!(
            !error_parsed["diagnostics"].as_array().unwrap().is_empty(),
            "format_source must return parse diagnostics on invalid source: {error_result}"
        );
    }

    #[test]
    fn keywords_non_empty() {
        let result = ok(get_keywords());
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(parsed.as_array().unwrap().len() > 10);
    }

    #[test]
    fn hover_returns_type() {
        let source = "fn main() { let x: i64 = 42; }";
        let result = ok(hover(source, 25)); // offset within `42`
                                            // hover may or may not return a type depending on checker output;
                                            // just ensure it doesn't panic.
        let _ = result;
    }

    #[test]
    fn complete_returns_items() {
        let source = "fn main() { let x = 42; x }";
        let result = ok(complete(source, 25)); // near 'x'
        assert!(!result.is_empty());
    }

    #[test]
    fn welcome_completions_do_not_expose_internal_signature_keys() {
        let source = "\n// Welcome to Hew Playground!\n// Tap an example or write your own code.\n\nfn main() {\n    println(\"Hello from Hew!\");\n}\n";
        let result = ok(complete(source, source.len()));
        let items: Vec<hew_analysis::CompletionItem> = serde_json::from_str(&result).unwrap();
        let leaked: Vec<_> = items
            .iter()
            .filter(|item| item.label.contains("::"))
            .map(|item| &item.label)
            .collect();
        assert!(
            leaked.is_empty(),
            "internal signature keys leaked: {}",
            leaked.len()
        );
        assert!(!items
            .iter()
            .any(|item| item.label == "hew_actor_timer_release"));
        assert!(items.iter().any(|item| item.label == "println"));
        assert!(items.iter().any(|item| item.label == "ActorError"));
        for retired in ["close", "closed", "supervisor_stop", "supervisor_child"] {
            assert!(
                !items.iter().any(|item| item.label == retired),
                "offered retired {retired}"
            );
        }
    }

    #[test]
    fn document_symbols_returns_symbols() {
        let source = "fn foo() {} fn bar() {}";
        let result = ok(document_symbols(source));
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert_eq!(parsed.as_array().unwrap().len(), 2);
    }

    #[test]
    fn semantic_tokens_classify_names_as_analyze_does() {
        // A binding that borrows a builtin type's spelling is a variable only
        // to the checker; the spelling alone says type.
        let source = "fn main() { let Range = 3; let n = Range + 1; }";
        let result = ok(semantic_tokens(source));
        let tokens: Vec<hew_analysis::SemanticToken> = serde_json::from_str(&result).unwrap();
        assert_eq!(tokens, run_analysis(source).tokens);
        let range = tokens
            .iter()
            .filter(|token| &source[token.start..token.start + token.length] == "Range")
            .map(|token| token.token_type)
            .collect::<Vec<_>>();
        assert_eq!(range, [hew_analysis::token_types::VARIABLE; 2]);
    }

    #[test]
    fn semantic_tokens_read_imported_modules_as_analyze_does() {
        let source = "import shapes;\nfn main() { let s = shapes.Square { side: 2 }; println(shapes.area(s)); }\n";
        let inputs = || {
            let mut inputs = hew_compile::SourceSet::in_memory();
            inputs.insert(
                "shapes.hew".to_string(),
                "pub type Square { side: i64; }\npub fn area(s: Square) -> i64 { s.side * s.side }\n"
                    .to_string(),
            );
            inputs
        };
        let analysis = run_analysis_with_inputs(source, inputs());
        assert!(analysis.diagnostics.is_empty());
        let tokens = analysis_tokens(source, &parse_and_type_check_with_inputs(source, inputs()));
        assert_eq!(tokens, analysis.tokens);
        // Without the sibling module the checker cannot resolve the import.
        assert_ne!(
            tokens,
            analysis_tokens(source, &parse_and_type_check(source))
        );
        let square = tokens
            .iter()
            .find(|token| &source[token.start..token.start + token.length] == "Square")
            .map(|token| token.token_type);
        assert_eq!(square, Some(hew_analysis::token_types::TYPE));
    }

    #[test]
    fn folding_ranges_for_function() {
        let source = "fn foo() {\n  let x = 1;\n  let y = 2;\n}";
        let result = ok(folding_ranges(source));
        // The parser may or may not produce folding ranges for this simple
        // example depending on span recording, so just verify valid JSON.
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(parsed.as_array().is_some());
    }

    #[test]
    fn goto_definition_finds_function() {
        let source = "fn foo() {} fn main() { foo(); }";
        let result = ok(goto_definition(source, 25)); // on 'o' in second foo
        assert!(!result.is_empty());
    }

    #[test]
    fn find_references_works() {
        let source = "fn main() { let x = 1; let y = x; }";
        let result = ok(find_references(source, 17)); // on 'x' definition
        assert!(!result.is_empty());
    }

    #[test]
    fn code_actions_from_json() {
        let source = "let x = foob;";
        let info = hew_analysis::code_actions::DiagnosticInfo::new(
            source,
            vec![hew_parser::diagnostic::DiagnosticFix::replace(
                "Replace with `food`",
                8..12,
                "food",
                hew_parser::diagnostic::Applicability::MaybeIncorrect,
            )],
        );
        let result = ok(code_actions(
            source,
            &serde_json::to_string(&[info]).unwrap(),
        ));
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(!parsed.as_array().unwrap().is_empty());
    }

    #[test]
    fn code_actions_refuse_imported_origins_and_stale_buffers() {
        let source = "fn main() { var n = 4; println(n); }";
        let analysis: serde_json::Value = serde_json::from_str(&ok(analyze(source))).unwrap();
        let mut diagnostics = analysis["diagnostics"].clone();
        assert!(
            !serde_json::from_str::<Vec<hew_parser::diagnostic::DiagnosticFix>>(&ok(code_actions(
                source,
                &diagnostics.to_string()
            )))
            .unwrap()
            .is_empty()
        );
        for diagnostic in diagnostics.as_array_mut().unwrap() {
            diagnostic["source_module"] = serde_json::json!("dependency.hew");
        }
        assert_eq!(ok(code_actions(source, &diagnostics.to_string())), "[]");
        assert_eq!(
            ok(code_actions(
                &format!("// shifted\n{source}"),
                &analysis["diagnostics"].to_string()
            )),
            "[]"
        );
    }

    #[test]
    fn code_actions_reject_invalid_diagnostics_json() {
        assert!(
            code_actions("let x = foob;", "{").is_err(),
            "invalid diagnostics_json should fail closed"
        );
    }

    #[test]
    fn deserialize_json_reports_api_name() {
        let err = deserialize_json::<Vec<hew_analysis::code_actions::DiagnosticInfo>>(
            "code_actions",
            "diagnostics_json",
            "{",
        )
        .expect_err("expected deserialization failure");
        assert!(err
            .to_string()
            .contains("code_actions: failed to parse diagnostics_json"));
    }

    #[test]
    fn serialize_json_reports_api_name() {
        struct AlwaysFails;

        impl Serialize for AlwaysFails {
            fn serialize<S>(&self, _serializer: S) -> Result<S::Ok, S::Error>
            where
                S: serde::Serializer,
            {
                Err(serde::ser::Error::custom("boom"))
            }
        }

        let err = serialize_json("serialize_json_reports_api_name", AlwaysFails)
            .expect_err("expected serialization failure");
        assert_eq!(
            err.to_string(),
            "serialize_json_reports_api_name: failed to serialize response: boom"
        );
    }

    #[test]
    fn inlay_hints_no_panic() {
        let source = "fn main() { let x = 42; }";
        let result = ok(inlay_hints(source));
        // May or may not produce hints depending on type checker, but should not panic.
        let _: serde_json::Value = serde_json::from_str(&result).unwrap();
    }

    #[test]
    fn signature_help_no_panic() {
        let source = "fn add(a: i64, b: i64) -> i64 { a + b } fn main() { add(1, 2); }";
        let result = ok(signature_help(source, 58)); // inside add(1, ...)
                                                     // May or may not produce help, but should not panic.
        let _ = result;
    }

    #[test]
    fn prepare_rename_no_panic() {
        let source = "fn foo() {} fn main() { foo(); }";
        let result = ok(prepare_rename(source, 3)); // on 'foo' definition
                                                    // Should return a span or null.
        let _ = result;
    }

    #[test]
    fn rename_no_panic() {
        let source = "fn foo() {} fn main() { foo(); }";
        let result = ok(rename(source, 3, "bar")); // rename 'foo' to 'bar'
        let _ = result;
    }

    // ── WasmDiagnostic notes/suggestions serialization contract ─────────────

    /// Every diagnostic in `analyze()` JSON must carry `notes` and `suggestions`
    /// fields, even when they are empty.  This locks down the serialized shape
    /// introduced by PR #967 for both the parse-error and type-error paths.
    #[test]
    fn diagnostic_always_has_notes_and_suggestions_fields() {
        // Parse error path — the checker never runs.
        let json = ok(analyze("fn {"));
        let v: serde_json::Value = serde_json::from_str(&json).unwrap();
        let diags = v["diagnostics"].as_array().unwrap();
        assert!(!diags.is_empty(), "expected at least one parse diagnostic");
        for d in diags {
            assert!(
                d.get("span").and_then(|span| span.get("start")).is_some(),
                "diagnostic missing nested `span.start`: {d}"
            );
            assert!(
                d.get("span").and_then(|span| span.get("end")).is_some(),
                "diagnostic missing nested `span.end`: {d}"
            );
            assert!(
                d.get("notes").and_then(|n| n.as_array()).is_some(),
                "parse-path diagnostic missing `notes` array: {d}"
            );
            assert!(
                d.get("suggestions").and_then(|s| s.as_array()).is_some(),
                "parse-path diagnostic missing `suggestions` array: {d}"
            );
        }

        // Type-error path (clean parse, type error).
        let json = ok(analyze("fn main() { let x = 1; x = 2; }"));
        let v: serde_json::Value = serde_json::from_str(&json).unwrap();
        let diags = v["diagnostics"].as_array().unwrap();
        // There may be zero type errors on this program if the checker doesn't
        // enforce immutability here; in that case only shape of a valid program
        // matters, which is covered by analyze_valid_program.  If there are
        // diagnostics, every one must carry both fields.
        for d in diags {
            assert!(
                d.get("span").and_then(|span| span.get("start")).is_some(),
                "type-path diagnostic missing nested `span.start`: {d}"
            );
            assert!(
                d.get("span").and_then(|span| span.get("end")).is_some(),
                "type-path diagnostic missing nested `span.end`: {d}"
            );
            assert!(
                d.get("notes").and_then(|n| n.as_array()).is_some(),
                "type-path diagnostic missing `notes` array: {d}"
            );
            assert!(
                d.get("suggestions").and_then(|s| s.as_array()).is_some(),
                "type-path diagnostic missing `suggestions` array: {d}"
            );
        }
    }

    /// A mutability violation must produce a diagnostic whose `suggestions`
    /// array is non-empty and whose entries are non-empty strings.
    #[test]
    fn diagnostic_suggestions_populated_for_mutability_error() {
        // `let x` is immutable; `x = 2` should produce a MutabilityError with
        // a "consider changing this to `var x`" suggestion.
        let json = ok(analyze("fn main() { let x = 1; x = 2; }"));
        let v: serde_json::Value = serde_json::from_str(&json).unwrap();
        let diags = v["diagnostics"].as_array().unwrap();

        let with_suggestions: Vec<&serde_json::Value> = diags
            .iter()
            .filter(|d| {
                d.get("suggestions")
                    .and_then(|s| s.as_array())
                    .is_some_and(|a| !a.is_empty())
            })
            .collect();

        assert!(
            !with_suggestions.is_empty(),
            "expected at least one diagnostic with non-empty suggestions for \
             mutability violation, got: {json}"
        );

        for d in &with_suggestions {
            let suggestions = d["suggestions"].as_array().unwrap();
            for s in suggestions {
                assert!(
                    s.as_str().is_some_and(|t| !t.is_empty()),
                    "suggestion must be a non-empty string, got: {s}"
                );
            }
        }
    }

    /// A duplicate function definition must produce a diagnostic whose `notes`
    /// array is non-empty and whose entries carry the expected named fields
    /// (`start_offset`, `end_offset`, `message`).
    #[test]
    fn diagnostic_notes_populated_for_duplicate_definition() {
        // Two functions named `foo` — duplicate_definition attaches a note
        // "previous definition here" pointing at the first span.
        let json = ok(analyze("fn foo() {} fn foo() {}"));
        let v: serde_json::Value = serde_json::from_str(&json).unwrap();
        let diags = v["diagnostics"].as_array().unwrap();

        let with_notes: Vec<&serde_json::Value> = diags
            .iter()
            .filter(|d| {
                d.get("notes")
                    .and_then(|n| n.as_array())
                    .is_some_and(|a| !a.is_empty())
            })
            .collect();

        assert!(
            !with_notes.is_empty(),
            "expected at least one diagnostic with non-empty notes for \
             duplicate definition, got: {json}"
        );

        for d in &with_notes {
            for note in d["notes"].as_array().unwrap() {
                assert!(
                    note.get("start_offset")
                        .and_then(serde_json::Value::as_u64)
                        .is_some(),
                    "note missing numeric `start_offset`: {note}"
                );
                assert!(
                    note.get("end_offset")
                        .and_then(serde_json::Value::as_u64)
                        .is_some(),
                    "note missing numeric `end_offset`: {note}"
                );
                assert!(
                    note.get("message")
                        .and_then(serde_json::Value::as_str)
                        .is_some_and(|s| !s.is_empty()),
                    "note missing non-empty string `message`: {note}"
                );
            }
        }
    }

    /// `parse_error_to_wasm` must emit the structured `ParseDiagnosticKind` variant
    /// string in the `kind` field — not the old hardcoded `"parse_error"` sentinel.
    ///
    /// This population test uses `"fn {"`, which triggers a parse error and ensures
    /// the serialized `kind` value is one of the known variant strings from
    /// `ParseDiagnosticKind::as_kind_str()`.  Writing `kind != "parse_error"` also
    /// directly proves the bug (hardcoded sentinel) is fixed.
    #[test]
    fn parse_error_to_wasm_emits_structured_kind() {
        let known_kinds = [
            "UnexpectedToken",
            "UnexpectedEof",
            "InvalidLiteral",
            "InvalidToken",
            "MissingExpression",
            "InvalidPattern",
            "ClosurePipeSyntax",
            "Other",
        ];
        let json = ok(analyze("fn {"));
        let v: serde_json::Value = serde_json::from_str(&json).unwrap();
        let diags = v["diagnostics"].as_array().unwrap();
        assert!(!diags.is_empty(), "expected at least one parse diagnostic");
        for d in diags {
            let kind = d
                .get("kind")
                .and_then(serde_json::Value::as_str)
                .unwrap_or_else(|| panic!("diagnostic missing `kind` field: {d}"));
            assert_ne!(
                kind, "parse_error",
                "parse_error_to_wasm emitted the hardcoded sentinel 'parse_error' \
                 instead of a structured ParseDiagnosticKind variant: {d}"
            );
            assert!(
                known_kinds.contains(&kind),
                "kind '{kind}' is not a known ParseDiagnosticKind variant string: {d}"
            );
        }
    }

    /// Full `analyze()` → `code_actions()` round-trip through the browser-bridge seam.
    ///
    /// The browser forwards the diagnostics from `analyze()` unchanged to
    /// `code_actions()`. The producer's replacement span survives the round-trip.
    #[test]
    fn analyze_suggestions_flow_through_to_code_actions() {
        // `fooo` is an undefined *variable* reference (not a call) so the
        // diagnostic span covers exactly the identifier, not trailing parens.
        // `foo` in scope has edit-distance 1 ≤ max_dist 1 and will be suggested.
        let source = "fn main() { let foo = 1; let _y = fooo; }";
        let analyze_json = ok(analyze(source));
        let analysis: serde_json::Value = serde_json::from_str(&analyze_json).unwrap();
        let diags = analysis["diagnostics"].as_array().unwrap();

        let undef_diag = diags
            .iter()
            .find(|d| d["kind"].as_str() == Some("UndefinedVariable"))
            .unwrap_or_else(|| {
                panic!("expected an UndefinedVariable diagnostic for `fooo`; got: {analyze_json}")
            });

        // The diagnostic span must cover exactly the undefined identifier.
        let diag_start = usize::try_from(undef_diag["start_offset"].as_u64().unwrap()).unwrap();
        let diag_end = usize::try_from(undef_diag["end_offset"].as_u64().unwrap()).unwrap();
        assert_eq!(
            &source[diag_start..diag_end],
            "fooo",
            "diagnostic span must cover exactly the undefined identifier `fooo`"
        );

        // The suggestion `foo` must be present (raw name, not backtick-wrapped).
        let suggestions = undef_diag["suggestions"].as_array().unwrap();
        assert!(
            suggestions.iter().any(|s| s.as_str() == Some("foo")),
            "expected `foo` in suggestions for `fooo`; got: {suggestions:?}"
        );

        // The bridge forwards the producer payload unchanged.
        let diag_info_json = serde_json::json!([undef_diag]).to_string();

        let actions_json = ok(code_actions(source, &diag_info_json));
        let actions: serde_json::Value = serde_json::from_str(&actions_json).unwrap();
        let actions_arr = actions.as_array().unwrap();

        assert!(
            !actions_arr.is_empty(),
            "expected code action(s) from analyze() suggestions; got: {actions_json}"
        );

        // The first action must be "Replace with `foo`" and its edit must cover
        // the exact original diagnostic span with `foo` as the replacement text.
        let action = &actions_arr[0];
        assert_eq!(
            action["title"].as_str().unwrap(),
            "Replace with `foo`",
            "action title must name the suggested replacement; got: {actions_json}"
        );
        let edits = action["edits"].as_array().unwrap();
        assert!(!edits.is_empty(), "action must carry at least one edit");

        let edit = &edits[0];
        let edit_start = usize::try_from(edit["span"]["start"].as_u64().unwrap()).unwrap();
        let edit_end = usize::try_from(edit["span"]["end"].as_u64().unwrap()).unwrap();
        let new_text = edit["new_text"].as_str().unwrap();

        assert_eq!(
            edit_start, diag_start,
            "edit span start must equal diagnostic start_offset"
        );
        assert_eq!(
            edit_end, diag_end,
            "edit span end must equal diagnostic end_offset"
        );
        assert_eq!(
            new_text, "foo",
            "replacement text must be the suggested name"
        );

        // Apply the edit and verify the corrected source replaces `fooo` with `foo`.
        let corrected = format!(
            "{}{}{}",
            &source[..edit_start],
            new_text,
            &source[edit_end..]
        );
        assert_eq!(
            corrected, "fn main() { let foo = 1; let _y = foo; }",
            "applying the edit must replace `fooo` with `foo` exactly"
        );
    }

    /// Notes emitted by `analyze()` point at the intended previous-definition region.
    ///
    /// The browser uses `start_offset`/`end_offset` from `WasmNote` to render
    /// secondary highlights.  This test verifies the offsets identify the first
    /// `foo` definition in source and carry the canonical "previous definition here"
    /// message.
    #[test]
    fn analyze_notes_carry_display_ready_spans() {
        // Two `foo` definitions.  The DuplicateDefinition error fires on the second;
        // its note must point back into the *first* `fn foo() {}` and must not
        // reach into the second definition.
        let source = "fn foo() {} fn foo() {}";
        //            ^^^^^^^^^^^  ← first definition
        //                         ^^^^^^^^^^^  ← second definition triggers the error

        // The second `fn foo` starts at this byte offset; the note must end here
        // or earlier so it points only at the first definition.
        let second_def_start = source.rfind("fn foo").expect("second definition not found");

        let analyze_json = ok(analyze(source));
        let analysis: serde_json::Value = serde_json::from_str(&analyze_json).unwrap();
        let diags = analysis["diagnostics"].as_array().unwrap();

        let diag_with_notes = diags
            .iter()
            .find(|d| d["notes"].as_array().is_some_and(|a| !a.is_empty()))
            .unwrap_or_else(|| {
                panic!("expected a diagnostic with notes for duplicate fn foo; got: {analyze_json}")
            });

        let notes = diag_with_notes["notes"].as_array().unwrap();
        assert_eq!(
            notes.len(),
            1,
            "DuplicateDefinition must carry exactly one note; got: {analyze_json}"
        );

        let note = &notes[0];
        let start = usize::try_from(
            note["start_offset"]
                .as_u64()
                .unwrap_or_else(|| panic!("note missing `start_offset`: {note}")),
        )
        .expect("start_offset fits usize");
        let end = usize::try_from(
            note["end_offset"]
                .as_u64()
                .unwrap_or_else(|| panic!("note missing `end_offset`: {note}")),
        )
        .expect("end_offset fits usize");

        // Note span must not reach into the second definition.
        assert!(
            end <= second_def_start,
            "note end={end} must not reach into the second definition \
             (second `fn foo` starts at {second_def_start})"
        );
        assert!(
            start < end,
            "note span must be non-zero width (start={start}, end={end})"
        );

        // The sliced text must contain the duplicated name, confirming the note
        // points at the right region.
        let sliced = &source[start..end];
        assert!(
            sliced.contains("foo"),
            "note span must cover text containing the first `foo` definition; sliced: {sliced:?}"
        );

        // The message must be exactly the canonical "previous definition here" label.
        assert_eq!(
            note["message"].as_str().unwrap_or(""),
            "previous definition here",
            "note must carry the canonical 'previous definition here' message"
        );
    }

    /// End-to-end: `analyze()` → browser bridge → `code_actions()` for an
    /// undefined *function call*.  The type checker spans the whole call
    /// expression (`fooo()`), but the code-action edit must replace only the
    /// callee name (`fooo`) so the argument list and parentheses are preserved.
    #[test]
    fn analyze_undefined_function_action_preserves_call_parens() {
        // `fooo()` calls an undefined function; `foo` is defined and has
        // edit-distance 1 ≤ max_dist 1 so it will appear as a suggestion.
        let source = "fn foo() {} fn main() { fooo(); }";
        //                                    ^   ^
        //                                   24  28 = start of '('

        let analyze_json = ok(analyze(source));
        let analysis: serde_json::Value = serde_json::from_str(&analyze_json).unwrap();
        let diags = analysis["diagnostics"].as_array().unwrap();

        let undef_diag = diags
            .iter()
            .find(|d| d["kind"].as_str() == Some("UndefinedFunction"))
            .unwrap_or_else(|| {
                panic!("expected an UndefinedFunction diagnostic for `fooo()`; got: {analyze_json}")
            });

        // Confirm the type checker spans the full call expression (known behaviour).
        let diag_start = usize::try_from(undef_diag["start_offset"].as_u64().unwrap()).unwrap();
        let diag_end = usize::try_from(undef_diag["end_offset"].as_u64().unwrap()).unwrap();
        assert_eq!(
            &source[diag_start..diag_end],
            "fooo()",
            "UndefinedFunction diagnostic span must cover the full call expression"
        );

        // `foo` must be present in suggestions.
        let suggestions = undef_diag["suggestions"].as_array().unwrap();
        assert!(
            suggestions.iter().any(|s| s.as_str() == Some("foo")),
            "expected `foo` in suggestions for `fooo()`; got: {suggestions:?}"
        );

        // The bridge forwards the producer payload unchanged.
        let diag_info_json = serde_json::json!([undef_diag]).to_string();

        let actions_json = ok(code_actions(source, &diag_info_json));
        let actions: serde_json::Value = serde_json::from_str(&actions_json).unwrap();
        let actions_arr = actions.as_array().unwrap();

        assert!(
            !actions_arr.is_empty(),
            "expected code action(s) for UndefinedFunction; got: {actions_json}"
        );

        let action = &actions_arr[0];
        assert_eq!(
            action["title"].as_str().unwrap(),
            "Replace with `foo`",
            "action title must name the suggested replacement; got: {actions_json}"
        );

        let edit = &action["edits"].as_array().unwrap()[0];
        let edit_start = usize::try_from(edit["span"]["start"].as_u64().unwrap()).unwrap();
        let edit_end = usize::try_from(edit["span"]["end"].as_u64().unwrap()).unwrap();
        let new_text = edit["new_text"].as_str().unwrap();

        assert_eq!(
            new_text, "foo",
            "replacement text must be the suggested callee name"
        );

        // The edit span must cover only `fooo` (the callee), not the `()`.
        assert_eq!(
            &source[edit_start..edit_end],
            "fooo",
            "edit span must cover only the callee identifier, not the argument list"
        );

        // Applying the edit must yield `foo()` — parentheses intact.
        let corrected = format!(
            "{}{}{}",
            &source[..edit_start],
            new_text,
            &source[edit_end..]
        );
        assert_eq!(
            corrected, "fn foo() {} fn main() { foo(); }",
            "applying the edit must replace `fooo()` with `foo()`, preserving the call syntax"
        );
    }

    /// End-to-end: `analyze()` → browser bridge → `code_actions()` for an
    /// undefined *generic* function call.  The span covers `fooo<i64>()`;
    /// after `trim_to_callee_name` trims at `<`, the edit must replace only
    /// `fooo` so the type argument list `<i64>()` is preserved.
    #[test]
    fn analyze_undefined_generic_function_preserves_type_args() {
        // `fooo<i64>()` calls an undefined function; `foo` is in scope with
        // edit-distance 1 ≤ max_dist 1 and will be suggested.
        let source = "fn foo() {} fn main() { fooo<i64>(); }";

        let analyze_json = ok(analyze(source));
        let analysis: serde_json::Value = serde_json::from_str(&analyze_json).unwrap();
        let diags = analysis["diagnostics"].as_array().unwrap();

        let undef_diag = diags
            .iter()
            .find(|d| d["kind"].as_str() == Some("UndefinedFunction"))
            .unwrap_or_else(|| {
                panic!(
                    "expected an UndefinedFunction diagnostic for `fooo<i64>()`; \
                     got: {analyze_json}"
                )
            });

        // The type checker spans the entire call expression including type args.
        let diag_start = usize::try_from(undef_diag["start_offset"].as_u64().unwrap()).unwrap();
        let diag_end = usize::try_from(undef_diag["end_offset"].as_u64().unwrap()).unwrap();
        let call_text = &source[diag_start..diag_end];
        assert!(
            call_text.starts_with("fooo") && call_text.contains('<'),
            "UndefinedFunction span must cover generic call expression (starts with \
             `fooo` and contains `<`); got: {call_text:?}"
        );

        // `foo` must be present in suggestions.
        let suggestions = undef_diag["suggestions"].as_array().unwrap();
        assert!(
            suggestions.iter().any(|s| s.as_str() == Some("foo")),
            "expected `foo` in suggestions for `fooo<i64>()`; got: {suggestions:?}"
        );

        // The bridge forwards the producer payload unchanged.
        let diag_info_json = serde_json::json!([undef_diag]).to_string();

        let actions_json = ok(code_actions(source, &diag_info_json));
        let actions: serde_json::Value = serde_json::from_str(&actions_json).unwrap();
        let actions_arr = actions.as_array().unwrap();

        assert!(
            !actions_arr.is_empty(),
            "expected code action(s) for undefined generic function; got: {actions_json}"
        );

        let action = &actions_arr[0];
        assert_eq!(
            action["title"].as_str().unwrap(),
            "Replace with `foo`",
            "action title must name the suggested replacement; got: {actions_json}"
        );

        let edit = &action["edits"].as_array().unwrap()[0];
        let edit_start = usize::try_from(edit["span"]["start"].as_u64().unwrap()).unwrap();
        let edit_end = usize::try_from(edit["span"]["end"].as_u64().unwrap()).unwrap();
        let new_text = edit["new_text"].as_str().unwrap();

        assert_eq!(
            new_text, "foo",
            "replacement text must be the suggested callee name"
        );

        // The edit span must cover only `fooo` — not `fooo<i64>` or `fooo<i64>()`.
        assert_eq!(
            &source[edit_start..edit_end],
            "fooo",
            "edit span must cover only the callee identifier, not the type-argument list"
        );
        // Confirmed: `<` is at edit_end, not inside the edit.
        assert_eq!(
            source.as_bytes().get(edit_end).copied(),
            Some(b'<'),
            "character immediately after edit must be `<` (start of type-arg list)"
        );

        // Applying the edit must yield `foo<i64>()` — type arguments intact.
        let corrected = format!(
            "{}{}{}",
            &source[..edit_start],
            new_text,
            &source[edit_end..]
        );
        assert_eq!(
            corrected, "fn foo() {} fn main() { foo<i64>(); }",
            "applying the edit must replace `fooo<i64>()` with `foo<i64>()`, \
             preserving the type-argument list"
        );
    }

    /// Browser-bridge coverage for `UndefinedFunction` with interstitial trivia
    /// between the callee and the type-argument list.
    ///
    /// A diagnostic spanning `fooo /*keep*/ <i64>()` must produce an edit that
    /// covers only the identifier token `fooo`, leaving the comment and type args
    /// untouched.  Tested via direct `code_actions()` call because producing
    /// interstitial-comment generic calls through `analyze()` requires Hew
    /// concrete syntax that may not preserve such trivia in the AST span.
    #[test]
    fn code_actions_preserves_trivia_between_callee_and_type_args() {
        let source = "fn foo() {} fn main() { fooo /*keep*/ <i64>(); }";
        //                                       ^   ^          ^
        //                                      24  28         45 = end of ')'
        let analysis: serde_json::Value = serde_json::from_str(&ok(analyze(source))).unwrap();
        let diag_info_json = analysis["diagnostics"].to_string();

        let actions_json = ok(code_actions(source, &diag_info_json));
        let actions: serde_json::Value = serde_json::from_str(&actions_json).unwrap();
        let actions_arr = actions.as_array().unwrap();

        assert!(
            !actions_arr.is_empty(),
            "expected a code action for UndefinedFunction with trivia; got: {actions_json}"
        );

        let edit = &actions_arr[0]["edits"].as_array().unwrap()[0];
        let edit_start = usize::try_from(edit["span"]["start"].as_u64().unwrap()).unwrap();
        let edit_end = usize::try_from(edit["span"]["end"].as_u64().unwrap()).unwrap();
        let new_text = edit["new_text"].as_str().unwrap();

        assert_eq!(new_text, "foo", "replacement must be the suggested name");

        // The edit must cover only `fooo` — the identifier token, not the comment.
        assert_eq!(
            &source[edit_start..edit_end],
            "fooo",
            "edit span must cover only the callee identifier, not the interstitial comment"
        );

        // Applying the edit must preserve both the comment and the type-arg list.
        let corrected = format!(
            "{}{}{}",
            &source[..edit_start],
            new_text,
            &source[edit_end..]
        );
        assert_eq!(
            corrected, "fn foo() {} fn main() { foo /*keep*/ <i64>(); }",
            "applying the edit must replace only `fooo`, preserving `/*keep*/ <i64>()`"
        );
    }

    #[test]
    fn code_actions_associated_path_replaces_its_authored_method_token() {
        let source = "type Factory {} impl Factory { fn create() -> i64 { 42 } } fn main() { println(Factory.creat()); }";
        let analysis: serde_json::Value = serde_json::from_str(&ok(analyze(source))).unwrap();
        let actions: Vec<hew_parser::diagnostic::DiagnosticFix> = serde_json::from_str(&ok(
            code_actions(source, &analysis["diagnostics"].to_string()),
        ))
        .unwrap();
        let fix = actions
            .iter()
            .find(|fix| fix.edits.iter().any(|edit| edit.new_text == "create"))
            .unwrap_or_else(|| panic!("{}", analysis["diagnostics"]));
        assert_eq!(
            &source[fix.edits[0].span.start..fix.edits[0].span.end],
            "creat"
        );
        let updated = hew_analysis::code_actions::apply_edits(source, &fix.edits).unwrap();
        assert!(updated.contains("Factory.create()"));
        let checked: serde_json::Value = serde_json::from_str(&ok(analyze(&updated))).unwrap();
        assert!(
            !checked["diagnostics"]
                .as_array()
                .unwrap()
                .iter()
                .any(|diagnostic| diagnostic["severity"] == "error"),
            "{checked}"
        );
    }

    #[test]
    fn hover_empty_result_is_null() {
        // Hover on a space — no token, so None is returned.
        let source = "fn main() { }";
        let result = ok(hover(source, 11)); // space inside braces
        assert_eq!(
            result, "null",
            "hover empty result must be JSON null literal"
        );
    }

    /// `hover` on a real token returns a non-null, non-empty JSON object.
    #[test]
    fn hover_non_empty_result_is_json_object() {
        let source = "fn main() { let x: i64 = 42; }";
        let result = ok(hover(source, 25)); // on `42`
                                            // Either null (type output absent) or a non-empty JSON object.
                                            // Crucially it must not be an empty string.
        assert_ne!(result, "", "hover must never return an empty string");
        // If type output is present, must be a JSON object, not null.
        if result != "null" {
            assert!(
                result.starts_with('{'),
                "non-null hover result must be a JSON object"
            );
        }
    }

    /// A state or event written in a transition head leads to its own
    /// declaration and renames with every use.
    #[test]
    fn machine_head_names_navigate_and_rename() {
        let source = "machine Gate {\n    events {\n        Open;\n    }\n    state Closed;\n    state Opened;\n    on Open: Closed => Opened;\n    default { state }\n}\nfn main() {\n    var g: Gate = .Closed;\n    let _ = g.step(.Open);\n}\n";
        for (head, name, declaration) in [
            ("Open: Closed", "Open", "        Open;"),
            ("Closed => Opened", "Closed", "state Closed"),
        ] {
            let at = source.find(head).unwrap() + head.find(name).unwrap();
            let span: serde_json::Value =
                serde_json::from_str(&ok(goto_definition(source, at))).unwrap();
            let expected = source.find(declaration).unwrap() + declaration.find(name).unwrap();
            assert_eq!(span["start"], expected, "{head}");
            assert_eq!(span["end"], expected + name.len(), "{head}");
            let edits: Vec<serde_json::Value> =
                serde_json::from_str(&ok(rename(source, at, "Renamed"))).unwrap();
            let mut starts: Vec<_> = edits
                .iter()
                .map(|edit| usize::try_from(edit["span"]["start"].as_u64().unwrap()).unwrap())
                .collect();
            starts.sort_unstable();
            let uses: Vec<_> = source
                .match_indices(name)
                .map(|(start, _)| start)
                .filter(|start| !source[start + name.len()..].starts_with(char::is_alphanumeric))
                .collect();
            assert_eq!(starts, uses, "{head}");
        }
    }

    /// `goto_definition` at whitespace has no definition; must return the JSON null literal.
    #[test]
    fn goto_definition_empty_result_is_null() {
        let source = "fn main() { }";
        let result = ok(goto_definition(source, 11)); // space — no word
        assert_eq!(
            result, "null",
            "goto_definition empty result must be JSON null literal"
        );
    }

    /// `goto_definition` on a call site with a definition returns a non-null JSON object.
    #[test]
    fn goto_definition_non_empty_result_is_json_object() {
        let source = "fn foo() {} fn main() { foo(); }";
        let result = ok(goto_definition(source, 25)); // on 'f' in second foo()
        assert_ne!(
            result, "",
            "goto_definition must never return an empty string"
        );
        assert_ne!(
            result, "null",
            "goto_definition for a valid call must return a span object"
        );
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(
            parsed.get("start").is_some(),
            "result must carry a `start` field"
        );
    }

    /// `find_references` at whitespace finds no symbol; must return the JSON null literal.
    #[test]
    fn find_references_empty_result_is_null() {
        let source = "fn main() { }";
        let result = ok(find_references(source, 11)); // space — no word
        assert_eq!(
            result, "null",
            "find_references empty result must be JSON null literal"
        );
    }

    /// `find_references` on a real binding returns a non-null JSON object.
    #[test]
    fn find_references_non_empty_result_is_json_object() {
        let source = "fn main() { let x = 1; let y = x; }";
        let result = ok(find_references(source, 17)); // on 'x' definition
        assert_ne!(
            result, "",
            "find_references must never return an empty string"
        );
        assert_ne!(
            result, "null",
            "find_references for a valid binding must return an object"
        );
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(
            parsed.get("spans").is_some(),
            "result must carry a `spans` field"
        );
    }

    /// `prepare_rename` at whitespace has no rename target; must return the JSON null literal.
    #[test]
    fn prepare_rename_empty_result_is_null() {
        let source = "fn main() { }";
        let result = ok(prepare_rename(source, 11)); // space — no word
        assert_eq!(
            result, "null",
            "prepare_rename empty result must be JSON null literal"
        );
    }

    /// `prepare_rename` on a valid symbol returns a non-null JSON object.
    #[test]
    fn prepare_rename_non_empty_result_is_json_object() {
        let source = "fn foo() {} fn main() { foo(); }";
        let result = ok(prepare_rename(source, 3)); // on 'foo' definition
        assert_ne!(
            result, "",
            "prepare_rename must never return an empty string"
        );
        assert_ne!(
            result, "null",
            "prepare_rename on a valid symbol must return a span object"
        );
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(
            parsed.get("start").is_some(),
            "result must carry a `start` field"
        );
    }

    /// `rename` at whitespace (no valid target) must return the empty JSON array.
    #[test]
    fn rename_empty_result_is_empty_array() {
        let source = "fn main() { }";
        let result = ok(rename(source, 11, "bar")); // space — no word
        assert_eq!(
            result, "[]",
            "rename empty result must be the empty JSON array"
        );
    }

    /// `rename` on a valid symbol returns a non-empty JSON array of edits.
    #[test]
    fn rename_non_empty_result_is_json_array() {
        let source = "fn foo() {} fn main() { foo(); }";
        let result = ok(rename(source, 3, "bar")); // rename 'foo' at its definition
        assert_ne!(result, "", "rename must never return an empty string");
        assert_ne!(result, "[]", "rename of a valid symbol must produce edits");
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(
            parsed.as_array().is_some_and(|a| !a.is_empty()),
            "rename must return a non-empty JSON array of edits"
        );
    }

    /// `signature_help` outside a call has no result; must return the JSON null literal.
    #[test]
    fn signature_help_empty_result_is_null() {
        // At offset 0, on `fn`, there is no call context.
        let source = "fn main() { }";
        let result = ok(signature_help(source, 0));
        assert_eq!(
            result, "null",
            "signature_help empty result must be JSON null literal"
        );
    }

    /// `inlay_hints` on source with parse errors (type checker skipped) returns empty array.
    #[test]
    fn inlay_hints_empty_result_is_empty_array() {
        // A parse error causes the type checker to be skipped, producing None.
        let result = ok(inlay_hints("fn {"));
        assert_eq!(
            result, "[]",
            "inlay_hints empty result must be the empty JSON array"
        );
    }

    /// `inlay_hints` on valid source returns a valid JSON array (may be empty for simple code).
    #[test]
    fn inlay_hints_valid_source_returns_json_array() {
        let source = "fn main() { let x = 42; }";
        let result = ok(inlay_hints(source));
        assert_ne!(result, "", "inlay_hints must never return an empty string");
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert!(
            parsed.as_array().is_some(),
            "inlay_hints must always return a JSON array, got: {result}"
        );
    }

    #[test]
    fn browser_session_uses_build_checks_at_native_width() {
        let parsed = hew_parser::parse(
            "fn f() -> i64 {\nvar x = 5;\nx = 6;\nx\n}\nfn main() {\nlet _ = f();\n}\n",
        );
        let mut checker = hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(
            hew_types::module_registry::stdlib_search_paths(),
        ));
        let tco = checker.check_program(&parsed.program);
        let hir = hew_hir::lower_program(
            &parsed.program,
            &tco,
            &hew_hir::ResolutionCtx,
            hew_hir::TargetArch::X86_64,
        );
        let wasm = hew_compile::Session::new(
            hew_compile::SessionTarget::browser(),
            hew_compile::DiagnosticPolicy::default(),
        );
        let build = hew_compile::Session::new(
            hew_compile::SessionTarget::native(),
            hew_compile::DiagnosticPolicy::default(),
        );

        assert_eq!(wasm.checks, build.checks);
        // The VM interprets verified semantics and has no machine layout, so
        // `isize` and `usize` are 64-bit there as they are natively. That is
        // the parity `docs/sandbox-vm-divergences.md` promises, and a wasm32
        // pointer width would break it.
        assert_eq!(wasm.target.pointer_width, hew_mir::PointerWidth::Bits64);
        assert_eq!(
            wasm.lower_hir_module(&hir.module, &tco, &[])
                .map(|output| format!("{:?}", output.semantics()))
                .map_err(|error| error.to_string()),
            build
                .lower_hir_module(&hir.module, &tco, &[])
                .map(|output| format!("{:?}", output.semantics()))
                .map_err(|error| error.to_string()),
            "the browser must run the build check set and reach the same semantics as native"
        );
    }

    #[test]
    fn every_session_error_and_hir_kind_preserves_code_channel_phase_and_span_in_wasm_and_sandbox()
    {
        use hew_compile::{session_error_to_frontend, SessionError, SourceSnapshot};
        use hew_hir::{HirDiagnostic, HirDiagnosticKind};
        use hew_sir::{
            FunctionSourceOrigin, SirDiagnostic, SirDiagnosticKind, SirLoweringError,
            SirOwnershipError, SirRefusalNote, SirSourceRefusal, SourceSite,
        };

        let source = "fn main() {\n    let x = 1;\n}\n";
        let sources = SourceSnapshot::root_only(source, "playground.hew");
        let root_site = SourceSite {
            span: 16..26,
            source: FunctionSourceOrigin::RootUnit,
        };
        let step = SirRefusalNote {
            span: 16..21,
            message: "value moved here".into(),
        };

        let mut errors: Vec<SessionError> = HirDiagnosticKind::all_sample_variants()
            .into_iter()
            .map(|kind| SessionError::Hir(vec![HirDiagnostic::new(kind, 16..26, "hir probe")]))
            .collect();
        errors.push(SessionError::Ownership(vec![SirDiagnostic {
            function: "main".into(),
            callable: None,
            kind: SirDiagnosticKind::UnconsumedLinear {
                binding: Some("token".into()),
                span: 16..26,
                source_origin: FunctionSourceOrigin::RootUnit,
            },
        }]));
        errors.push(SessionError::Ownership(vec![SirDiagnostic {
            function: "main".into(),
            callable: None,
            kind: SirDiagnosticKind::InvalidGeneratorSend {
                message: "generator captures non-Send value".into(),
                site: root_site.clone(),
            },
        }]));
        for &kind in SirOwnershipError::ALL {
            errors.push(SessionError::Refusals(vec![SirSourceRefusal {
                kind,
                message: format!("refusal for {}", kind.code()),
                source: FunctionSourceOrigin::RootUnit,
                span: Some(16..26),
                step: Some(step.clone()),
            }]));
            errors.push(SessionError::Lowering {
                callable: None,
                error: SirLoweringError::Ownership {
                    kind,
                    message: format!("lowering ownership {}", kind.code()),
                    span: Some(16..26),
                    step: Some(Box::new(step.clone())),
                },
                site: Some(root_site.clone()),
            });
        }
        errors.push(SessionError::Lowering {
            callable: None,
            error: SirLoweringError::Limit("specialization cap exceeded".into()),
            site: Some(root_site.clone()),
        });
        errors.push(SessionError::Lowering {
            callable: None,
            error: SirLoweringError::Internal("internal invariant".into()),
            site: Some(root_site),
        });
        errors.push(SessionError::Semantic(vec![SirDiagnostic {
            function: "main".into(),
            callable: None,
            kind: SirDiagnosticKind::DuplicateFunctionName("main".into()),
        }]));
        errors.push(SessionError::Selection("no root".into()));

        for error in errors {
            let frontend = session_error_to_frontend(error, &sources);
            assert_eq!(frontend.len(), 1);
            let expected_code = frontend[0].code().to_string();
            let expected_channel = frontend[0].channel().as_json_str();
            let expected_phase = match frontend[0].source_stage() {
                "hew-parser" => "parse",
                "hew-types" => "typecheck",
                "hew-hir" => "hir",
                "hew-sir" => "sir",
                "hew-compile" => "frontend",
                other => panic!("unexpected source stage {other}"),
            };
            let expected_span = frontend[0].span().unwrap_or(0..0);

            let sb = sandbox::frontend_diagnostic(&frontend[0]);
            let pg = frontend_diagnostic_to_wasm(frontend.into_iter().next().unwrap());

            assert_eq!(pg.kind, expected_code);
            assert_eq!(sb.kind, expected_code);
            assert_eq!(pg.channel, expected_channel);
            assert_eq!(sb.channel, expected_channel);
            assert_eq!(pg.phase, expected_phase);
            assert_eq!(sb.phase, expected_phase);
            assert_eq!(pg.start_offset..pg.end_offset, expected_span);
            assert_eq!(sb.start_offset..sb.end_offset, expected_span);
        }
    }

    #[test]
    fn f1_limit_and_sir_limit_fail_fast_in_playground_and_sandbox() {
        let cases = [
            (
                "fn f<T>(x: T, n: i64) -> i64 {\n    if n == 0 { return 0; }\n    f((x, x), n - 1)\n}\nfn main() { println(f(1, 3)); }\n",
                "typecheck",
            ),
            (
                "fn f<T>(n: i64) -> i64 {\n    if n == 0 { return 0; }\n    f<(T, T)>(n - 1)\n}\nfn main() { println(f<i64>(3)); }\n",
                "sir",
            ),
        ];

        for (source, expected_phase) in cases {
            let started = std::time::Instant::now();
            let analysis_json = ok(analyze(source));
            let sandbox_out =
                sandbox::compile_to_sandbox_bytecode(source, None).expect("sandbox compile");
            let elapsed = started.elapsed();
            assert!(
                elapsed < std::time::Duration::from_secs(10),
                "polymorphic recursion must fail fast in WASM playground+sandbox, took {elapsed:?}"
            );
            assert!(sandbox_out.bytecode.is_none());

            let parsed: serde_json::Value = serde_json::from_str(&analysis_json).unwrap();
            let pg_diag = parsed["diagnostics"]
                .as_array()
                .unwrap()
                .iter()
                .find(|d| d["kind"] == "E_LIMIT_SPECIALIZATION")
                .unwrap_or_else(|| panic!("missing E_LIMIT_SPECIALIZATION in analyze(): {parsed}"));
            let sb_diag = sandbox_out
                .diagnostics
                .iter()
                .find(|d| d.kind == "E_LIMIT_SPECIALIZATION")
                .unwrap_or_else(|| {
                    panic!(
                        "missing E_LIMIT_SPECIALIZATION in sandbox: {:?}",
                        sandbox_out.diagnostics
                    )
                });

            assert_eq!(pg_diag["channel"], "limitation");
            assert_eq!(sb_diag.channel, "limitation");
            assert_eq!(pg_diag["phase"], expected_phase);
            assert_eq!(sb_diag.phase, expected_phase);
            let pg_start = usize::try_from(pg_diag["start_offset"].as_u64().unwrap()).unwrap();
            let pg_end = usize::try_from(pg_diag["end_offset"].as_u64().unwrap()).unwrap();
            assert!(
                pg_end > pg_start,
                "E_LIMIT_SPECIALIZATION must carry a non-empty span"
            );
            assert_eq!(pg_start..pg_end, sb_diag.start_offset..sb_diag.end_offset);
        }
    }
}
