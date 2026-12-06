//! Machine-readable JSON diagnostics for `hew check`, `hew run`, and
//! `hew tool compile`.
//!
//! This is the `--format=json` surface. It reuses the same diagnostic
//! substrate that already feeds the LSP: each diagnostic carries a stable
//! `code` (the `kind` discriminant), a `severity`, a `file`, a byte-and-line
//! `span`, the user-facing `message`, secondary `notes`, and machine-checked
//! `fixes` computed by [`hew_analysis::code_actions::build_code_actions`] — the
//! exact engine the LSP uses for quick-fixes.
//!
//! ## Output contract
//!
//! When the active output format is [`OutputFormat::Json`], diagnostic render
//! sites append a [`JsonDiagnostic`] to a per-thread accumulator instead of
//! writing text to stderr. After the command's diagnostic phase completes, the
//! caller flushes the accumulator with [`flush_json_diagnostics`], which prints
//! a single JSON array to stdout. A clean program prints `[]`.
//!
//! The thread-local design mirrors the existing `DIAG_CAPTURE` mechanism in
//! [`crate::diagnostic`]: it lets every existing render call site participate in
//! JSON output without threading a `format` parameter through the entire
//! compile call graph.

use std::cell::RefCell;
use std::ops::Range;

use serde::Serialize;

use crate::args::DiagnosticFormat;
use crate::diagnostic::{offset_to_line_col, source_hash};
use hew_types::error::DiagChannel;

// ---------------------------------------------------------------------------
// Output-format + JSON accumulator thread-locals
// ---------------------------------------------------------------------------

thread_local! {
    /// The active diagnostic output format for the current thread. Defaults to
    /// `Text`; set once at the top of each `check`/`run`/`compile` command.
    static OUTPUT_FORMAT: RefCell<OutputFormat> = const { RefCell::new(OutputFormat::Text) };

    /// Accumulator for structured diagnostics when JSON output is active.
    static JSON_DIAGNOSTICS: RefCell<Vec<JsonDiagnostic>> = const { RefCell::new(Vec::new()) };
}

/// The diagnostic output mode for a command invocation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum OutputFormat {
    /// Human-readable rendering with source context (the default).
    Text,
    /// Machine-readable JSON array on stdout.
    Json,
}

impl From<DiagnosticFormat> for OutputFormat {
    fn from(format: DiagnosticFormat) -> Self {
        match format {
            DiagnosticFormat::Text => OutputFormat::Text,
            DiagnosticFormat::Json => OutputFormat::Json,
        }
    }
}

/// Set the active output format for the current thread.
pub(crate) fn set_output_format(format: OutputFormat) {
    OUTPUT_FORMAT.with(|f| *f.borrow_mut() = format);
}

/// Returns `true` when JSON diagnostic collection is active on this thread.
pub(crate) fn json_output_active() -> bool {
    OUTPUT_FORMAT.with(|f| *f.borrow() == OutputFormat::Json)
}

/// Append a structured diagnostic to the per-thread JSON accumulator.
pub(crate) fn push_json_diagnostic(mut diagnostic: JsonDiagnostic) {
    diagnostic.file = crate::diagnostic::display_filename(&diagnostic.file);
    let paths = hew_compile::source_path_policy();
    diagnostic.message = paths.display_text(&diagnostic.message);
    for note in &mut diagnostic.notes {
        note.message = paths.display_text(&note.message);
        if let Some(file) = &mut note.file {
            *file = crate::diagnostic::display_filename(file);
        }
    }
    for help in &mut diagnostic.help {
        *help = paths.display_text(help);
    }
    JSON_DIAGNOSTICS.with(|d| d.borrow_mut().push(diagnostic));
}

/// Flush the accumulated JSON diagnostics to stdout as a single array and
/// clear the accumulator. A clean program prints `[]`.
///
/// Called once at the end of a command's diagnostic phase, only when JSON
/// output is active.
pub(crate) fn flush_json_diagnostics() {
    println!("{}", take_json_diagnostics());
}

/// The accumulated JSON diagnostics as the array `--format=json` prints,
/// clearing the accumulator.
pub(crate) fn take_json_diagnostics() -> String {
    let diagnostics = JSON_DIAGNOSTICS.with(|d| std::mem::take(&mut *d.borrow_mut()));
    // The array always serializes; `JsonDiagnostic` has no failing variants.
    serde_json::to_string_pretty(&diagnostics).unwrap_or_else(|error| {
        // Fail closed: never silently drop diagnostics. Emit a minimal
        // valid JSON envelope describing the serialization failure so a
        // consuming agent still sees machine-parseable output.
        format!(
            "[{{\"code\":\"E_JSON_SERIALIZE\",\"severity\":\"error\",\"message\":{}}}]",
            serde_json::to_string(&error.to_string())
                .unwrap_or_else(|_| "\"diagnostic serialization failed\"".to_string())
        )
    })
}

// ---------------------------------------------------------------------------
// JSON schema
// ---------------------------------------------------------------------------

/// A source span expressed in both 1-based line/column and byte offsets.
///
/// Line/column is what a human or agent reads; byte offsets match the
/// `OffsetSpan` that the analysis/code-action substrate operates on, so a fix
/// edit can be applied directly against the source bytes.
#[derive(Debug, Clone, Serialize, PartialEq, Eq)]
pub(crate) struct JsonSpan {
    pub start_line: usize,
    pub start_col: usize,
    pub end_line: usize,
    pub end_col: usize,
    pub start_byte: usize,
    pub end_byte: usize,
}

impl JsonSpan {
    pub(crate) fn from_range(source: &str, span: &Range<usize>) -> Self {
        let (start_line, start_col) = offset_to_line_col(source, span.start);
        let (end_line, end_col) = offset_to_line_col(source, span.end);
        Self {
            start_line,
            start_col,
            end_line,
            end_col,
            start_byte: span.start,
            end_byte: span.end,
        }
    }

    /// A zero span for diagnostics whose source context is unavailable.
    fn zero() -> Self {
        Self {
            start_line: 0,
            start_col: 0,
            end_line: 0,
            end_col: 0,
            start_byte: 0,
            end_byte: 0,
        }
    }
}

/// A secondary note attached to a diagnostic, optionally located.
#[derive(Debug, Clone, Serialize, PartialEq, Eq)]
pub(crate) struct JsonNote {
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub file: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub span: Option<JsonSpan>,
}

/// A single text edit within a producer-owned fix.
#[derive(Debug, Clone, Serialize, PartialEq, Eq)]
pub(crate) struct JsonEdit {
    pub span: JsonSpan,
    pub new_text: String,
}

/// A producer-owned fix the compiler can apply (mirrors the LSP quick-fix /
/// `CodeAction`).
#[derive(Debug, Clone, Serialize, PartialEq, Eq)]
pub(crate) struct JsonFix {
    pub title: String,
    pub applicability: hew_parser::diagnostic::Applicability,
    pub edits: Vec<JsonEdit>,
}

/// A structured, serializable diagnostic.
///
/// The shape mirrors the LSP `Diagnostic` substrate: `code` is the stable
/// `kind` discriminant, `source` names the compiler stage, `span` locates the
/// primary site, and `fixes` carries the same edits the LSP offers as
/// quick-fixes.
#[derive(Debug, Clone, Serialize, PartialEq, Eq)]
pub(crate) struct JsonDiagnostic {
    /// Exact consumed source snapshot for the diagnostic's edits.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_hash: Option<String>,
    /// Specific failed proof for a typed actor method refusal.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reason: Option<hew_types::error::ActorMethodRefusal>,
    /// Stable diagnostic code — the `kind` discriminant (e.g. `Mismatch`,
    /// `UndefinedVariable`, `NotYetImplemented`). Never a Rust `{:?}` payload.
    pub code: String,
    /// `"error"` or `"warning"`.
    pub severity: String,
    /// Which of the three diagnostic channels this finding reports on:
    /// `"user"`, `"limitation"`, or `"internal"`. See
    /// [`hew_types::error::DiagChannel`].
    pub channel: String,
    /// Compiler stage that emitted the diagnostic (`hew-parser`, `hew-types`,
    /// `hew-hir`, `hew-mir`).
    pub source: String,
    /// Source file the diagnostic is attributed to.
    pub file: String,
    /// Primary source span.
    pub span: JsonSpan,
    /// User-facing message — never a Rust `{:?}` Debug payload.
    pub message: String,
    /// Secondary notes (related locations / context).
    pub notes: Vec<JsonNote>,
    /// Human-readable guidance from the diagnostic producer.
    pub help: Vec<String>,
    /// Producer-owned alternatives with explicit applicability.
    pub fixes: Vec<JsonFix>,
}

// ---------------------------------------------------------------------------
// Conversions from compiler error types
// ---------------------------------------------------------------------------

const SEVERITY_ERROR: &str = "error";
const SEVERITY_WARNING: &str = "warning";

fn fixes_from_code_actions(
    source: &str,
    fixes: &[hew_parser::diagnostic::DiagnosticFix],
) -> Vec<JsonFix> {
    if fixes.is_empty() {
        return Vec::new();
    }
    let info = hew_analysis::code_actions::DiagnosticInfo {
        source_hash: source_hash(source),
        fixes: fixes.to_vec(),
    };
    hew_analysis::code_actions::build_code_actions(source, &[info])
        .into_iter()
        .map(|action| JsonFix {
            title: action.title,
            applicability: action.applicability,
            edits: action
                .edits
                .into_iter()
                .map(|edit| JsonEdit {
                    span: JsonSpan::from_range(source, &(edit.span.start..edit.span.end)),
                    new_text: edit.new_text,
                })
                .collect(),
        })
        .collect()
}

/// Build a [`JsonDiagnostic`] from a free-form message that carries no source
/// span (e.g. import-resolution failures, manifest errors). The code is the
/// generic `E_MESSAGE` family and the span is zero. Always User channel: a
/// free-form frontend message never carries a compiler-invariant or
/// unsupported-lowering classification.
pub(crate) fn message_diagnostic(message: &str) -> JsonDiagnostic {
    coded_message_diagnostic("E_MESSAGE", message, DiagChannel::User)
}

/// Build a source-less diagnostic with a stable frontend-authored code and
/// caller-supplied channel.
pub(crate) fn coded_message_diagnostic(
    code: &str,
    message: &str,
    channel: DiagChannel,
) -> JsonDiagnostic {
    JsonDiagnostic {
        source_hash: None,
        reason: None,
        code: code.to_string(),
        severity: SEVERITY_ERROR.to_string(),
        channel: channel.as_json_str().to_string(),
        source: "hew".to_string(),
        file: String::new(),
        span: JsonSpan::zero(),
        message: message.to_string(),
        notes: Vec::new(),
        help: Vec::new(),
        fixes: Vec::new(),
    }
}

/// Build a [`JsonDiagnostic`] from a coded, channel-classified message that
/// carries its own span and source text (`E_SIR_UNSUPPORTED`, #3384). Falls
/// back to [`coded_message_diagnostic`]'s zero span when the span does not
/// index `source` — the same fail-closed rule
/// [`crate::diagnostic::render_codegen_emit_error`] uses for text rendering,
/// so JSON never reports a caret against the wrong file.
pub(crate) fn coded_span_diagnostic(
    code: &str,
    message: &str,
    channel: DiagChannel,
    source: &str,
    filename: &str,
    span: &Range<usize>,
) -> JsonDiagnostic {
    if span.start >= source.len() {
        return coded_message_diagnostic(code, message, channel);
    }
    let end = span.end.min(source.len());
    JsonDiagnostic {
        span: JsonSpan::from_range(source, &(span.start..end)),
        file: filename.to_string(),
        ..coded_message_diagnostic(code, message, channel)
    }
}

/// Build a [`JsonDiagnostic`] from a coded frontend message that carries its
/// own span and source text (today, only `E_MODULE_NOT_FOUND`, which locates
/// the offending `import`). Falls back to [`coded_message_diagnostic`]'s zero
/// span when either half is missing, matching every other coded-message site
/// that never attached one. `filename` is the enclosing `FrontendDiagnostic`'s
/// (the same field `Parse`/`Type` diagnostics use), not a new one.
pub(crate) fn from_coded_message_diagnostic(
    diagnostic: &hew_compile::FrontendMessageDiagnostic,
    filename: Option<&str>,
) -> JsonDiagnostic {
    let notes: Vec<JsonNote> = diagnostic
        .notes
        .iter()
        .map(|note| JsonNote {
            message: note.message.clone(),
            file: Some(note.filename.clone()),
            span: Some(JsonSpan::from_range(&note.source, &note.span)),
        })
        .collect();
    match (&diagnostic.span, diagnostic.source.as_deref()) {
        (Some(span), Some(source)) => JsonDiagnostic {
            span: JsonSpan::from_range(source, span),
            file: filename.unwrap_or_default().to_string(),
            notes,
            help: diagnostic.help.clone(),
            ..coded_message_diagnostic(&diagnostic.code, &diagnostic.message, DiagChannel::User)
        },
        _ => JsonDiagnostic {
            notes,
            help: diagnostic.help.clone(),
            ..coded_message_diagnostic(&diagnostic.code, &diagnostic.message, DiagChannel::User)
        },
    }
}

/// Build a [`JsonDiagnostic`] from a parser diagnostic.
pub(crate) fn from_parse_error(
    source: &str,
    filename: &str,
    error: &hew_parser::ParseError,
) -> JsonDiagnostic {
    let severity = match error.severity {
        hew_parser::Severity::Warning => SEVERITY_WARNING,
        hew_parser::Severity::Error => SEVERITY_ERROR,
    };
    JsonDiagnostic {
        source_hash: Some(source_hash(source)),
        reason: None,
        code: error.kind.as_kind_str().to_string(),
        severity: severity.to_string(),
        channel: DiagChannel::User.as_json_str().to_string(),
        source: "hew-parser".to_string(),
        file: filename.to_string(),
        span: JsonSpan::from_range(source, &error.span),
        message: error.message.clone(),
        notes: Vec::new(),
        help: error.hint.iter().cloned().collect(),
        fixes: fixes_from_code_actions(source, &error.fixes),
    }
}

/// Build a [`JsonDiagnostic`] from a type-checker diagnostic, including any
/// producer-owned fixes the code-action engine can derive.
pub(crate) fn from_type_error(
    source: &str,
    filename: &str,
    error: &hew_types::TypeError,
    note_sources: &[Option<(std::sync::Arc<str>, String)>],
) -> JsonDiagnostic {
    let severity = match error.severity {
        hew_types::error::Severity::Warning => SEVERITY_WARNING,
        hew_types::error::Severity::Error => SEVERITY_ERROR,
    };
    let code = error.kind.as_kind_str();
    let notes = error
        .notes
        .iter()
        .enumerate()
        .map(|(index, (span, message, _))| {
            let (note_source, note_filename) = note_sources
                .get(index)
                .and_then(Option::as_ref)
                .map_or((source, filename), |(source, filename)| {
                    (source.as_ref(), filename.as_str())
                });
            JsonNote {
                message: message.clone(),
                file: Some(note_filename.to_string()),
                span: Some(JsonSpan::from_range(note_source, span)),
            }
        })
        .collect();
    let fixes = fixes_from_code_actions(source, &error.fixes);
    JsonDiagnostic {
        source_hash: Some(source_hash(source)),
        reason: match &error.kind {
            hew_types::error::TypeErrorKind::ActorMethodOutsideActor { reason } => {
                Some(reason.clone())
            }
            _ => None,
        },
        code: code.to_string(),
        severity: severity.to_string(),
        channel: error.kind.channel().as_json_str().to_string(),
        source: "hew-types".to_string(),
        file: filename.to_string(),
        span: JsonSpan::from_range(source, &error.span),
        message: error.message.clone(),
        notes,
        help: error.suggestions.clone(),
        fixes,
    }
}

/// Build a [`JsonDiagnostic`] from a HIR diagnostic. The `message` is the
/// user-facing limitation text (never a Rust `{:?}` payload).
pub(crate) fn from_hir_diagnostic(
    source: Option<&str>,
    filename: Option<&str>,
    diagnostic: &hew_hir::HirDiagnostic,
) -> JsonDiagnostic {
    let span = source.map_or_else(JsonSpan::zero, |src| {
        JsonSpan::from_range(src, &diagnostic.span)
    });
    let notes = source.map_or_else(Vec::new, |src| {
        diagnostic
            .secondary_spans
            .iter()
            .map(|(span, label)| JsonNote {
                message: label.clone(),
                file: filename.map(str::to_string),
                span: Some(JsonSpan::from_range(src, span)),
            })
            .collect()
    });
    JsonDiagnostic {
        source_hash: None,
        reason: None,
        code: diagnostic.kind.kind_string(),
        severity: SEVERITY_ERROR.to_string(),
        channel: diagnostic.kind.channel().as_json_str().to_string(),
        source: "hew-hir".to_string(),
        file: filename.unwrap_or("<unknown>").to_string(),
        span,
        message: crate::diagnostic::hir_diagnostic_user_message(diagnostic),
        notes,
        help: Vec::new(),
        fixes: Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn type_error_serializes_with_stable_code_and_no_debug_payload() {
        let source = "fn main() {\n    let x: i64 = \"oops\";\n}\n";
        let error = hew_types::TypeError::new(
            hew_types::error::TypeErrorKind::Mismatch {
                expected: "i64".to_string(),
                actual: "string".to_string(),
            },
            29..35,
            "type mismatch: expected `i64`, found `string`",
        );
        let diag = from_type_error(source, "main.hew", &error, &[]);
        assert_eq!(diag.code, "Mismatch");
        assert_eq!(diag.severity, "error");
        assert_eq!(diag.channel, "user");
        assert_eq!(diag.file, "main.hew");
        assert_eq!(diag.span.start_line, 2);
        assert!(diag.message.contains("type mismatch"));
        let rendered = serde_json::to_string(&diag).expect("serialize");
        assert!(
            !rendered.contains("{ "),
            "no debug struct payload: {rendered}"
        );
    }

    #[test]
    fn type_error_carries_the_producer_edit_without_parsing_suggestions() {
        let source = "fn main() { let food = 42; let _ = foob; }";
        let parsed = hew_parser::parse(source);
        let output =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]))
                .check_program(&parsed.program);
        let error = output
            .errors
            .iter()
            .find(|error| {
                matches!(
                    error.kind,
                    hew_types::error::TypeErrorKind::UndefinedVariable
                )
            })
            .unwrap();
        let mut changed_prose = error.clone();
        changed_prose.message = "different prose".into();
        changed_prose.suggestions = vec!["this prose is not an edit".into()];
        let diag = from_type_error(source, "main.hew", &changed_prose, &[]);
        assert_eq!(diag.fixes.len(), error.fixes.len());
        assert_eq!(diag.fixes[0].edits[0].new_text, "food");
        let edit = &diag.fixes[0].edits[0];
        assert_eq!(&source[edit.span.start_byte..edit.span.end_byte], "foob");
        assert_eq!(
            diag.source_hash,
            Some(hew_analysis::code_actions::source_hash(source))
        );
    }

    #[test]
    fn hir_constant_error_uses_source_channel_and_readable_message() {
        let diagnostic = hew_hir::HirDiagnostic::new(
            hew_hir::HirDiagnosticKind::ConstIntegerEvaluation {
                class: "arithmetic-overflow".to_string(),
            },
            0..4,
            "constant arithmetic overflows u8",
        );
        let diag = from_hir_diagnostic(Some("abcd"), Some("main.hew"), &diagnostic);
        assert_eq!(diag.code, "ConstIntegerEvaluation");
        assert_eq!(diag.channel, "user");
        assert_eq!(
            diag.message,
            "E_CONST_INITIALIZER: constant arithmetic overflows u8"
        );
    }
}
