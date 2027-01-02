//! Shared wire format for the browser checker and compiler.
use serde::Serialize;

/// A byte-offset span in source text.
#[derive(Debug, Clone, Copy, Serialize)]
pub struct WasmSpan {
    pub start: usize,
    pub end: usize,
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
#[derive(Debug, Serialize)]
pub struct WasmNote {
    pub span: WasmSpan,
    pub start_offset: usize,
    pub end_offset: usize,
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_module: Option<String>,
}

/// Diagnostic reported by the WASM analysis pipeline.
#[derive(Debug, Serialize)]
pub struct WasmDiagnostic {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_hash: Option<String>,
    pub fixes: Vec<hew_parser::diagnostic::DiagnosticFix>,
    pub severity: String,
    pub channel: &'static str,
    pub phase: &'static str,
    pub message: String,
    pub span: WasmSpan,
    pub start_offset: usize,
    pub end_offset: usize,
    pub kind: String,
    pub notes: Vec<WasmNote>,
    pub suggestions: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub source_module: Option<String>,
}

pub(crate) fn parse_error_to_wasm(err: hew_parser::ParseError) -> WasmDiagnostic {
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

pub(crate) fn hir_diagnostic_to_wasm(diag: hew_hir::HirDiagnostic) -> WasmDiagnostic {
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

/// Convert one admitted frontend diagnostic to the editor wire format.
#[must_use]
pub fn frontend_diagnostic_to_wasm(diagnostic: hew_compile::FrontendDiagnostic) -> WasmDiagnostic {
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
