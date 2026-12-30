//! Target-independent per-line cost projection exposed through [`SessionOutput::cost_report`].

use std::collections::BTreeMap;
use std::ops::Range;
use std::sync::Arc;

use hew_parser::module::FileSpanIndices;
use serde::Serialize;

pub use hew_mir::{CostAction, CostCategory, PhysicalBoundarySend, PhysicalError};

use crate::diagnostics::{display_path, line_map_from_source, SourceSnapshot};

/// Source span in both 1-based line/column coordinates and byte offsets.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct CostSpan {
    pub start_line: usize,
    pub start_col: usize,
    pub end_line: usize,
    pub end_col: usize,
    pub start_byte: usize,
    pub end_byte: usize,
}

/// One verified compiler cost decision projected to source coordinates.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct CostEvent {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub file: Option<String>,
    #[serde(skip)]
    pub file_index: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub span: Option<CostSpan>,
    #[serde(skip)]
    pub byte_span: Option<Range<usize>>,
    pub category: &'static str,
    #[serde(skip)]
    pub category_kind: CostCategory,
    pub action: &'static str,
    #[serde(skip)]
    pub action_kind: CostAction,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub subject: Option<String>,
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    pub ty: Option<String>,
    pub detail: String,
    pub callable: String,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub generic_args: Vec<String>,
    pub conditional: bool,
    pub generated: bool,
}

/// Verified per-line cost report for a lowered semantic session.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct CostReport {
    pub events: Vec<CostEvent>,
    pub boundary_sends: Vec<PhysicalBoundarySend>,
}

impl CostReport {
    /// Filter this report down to authored (non-generated) events belonging to
    /// `file_index` for editor caching.
    #[must_use]
    pub fn compact_for_file(&self, file_index: u32) -> Self {
        let events = self
            .events
            .iter()
            .filter(|event| {
                !event.generated
                    && event.file_index == Some(file_index)
                    && event.byte_span.is_some()
            })
            .cloned()
            .collect();
        Self {
            events,
            boundary_sends: Vec::new(),
        }
    }
}

struct ResolvedSource {
    filename: String,
    text: Arc<str>,
    line_starts: Vec<usize>,
}

pub(crate) fn build_cost_report(
    physical_report: hew_mir::PhysicalCostReport,
    file_span_indices: &FileSpanIndices,
    admitted_sources: Option<&SourceSnapshot>,
    fallback_sources: &BTreeMap<u32, hew_mir::physical::PhysicalSourceFile>,
) -> CostReport {
    let mut cache: BTreeMap<u32, Option<ResolvedSource>> = BTreeMap::new();
    let mut events = Vec::with_capacity(physical_report.events.len());

    for event in physical_report.events {
        let resolved = event.file.and_then(|idx| {
            cache
                .entry(idx)
                .or_insert_with(|| {
                    resolve_source(idx, file_span_indices, admitted_sources, fallback_sources)
                })
                .as_ref()
        });

        let (file, byte_span, span) = match (resolved, event.span) {
            (Some(src), Some(raw_span)) => {
                let effective = if event.snap_to_closing_brace {
                    snap_span_to_closing_brace(&src.text, raw_span)
                } else if event.action == CostAction::ScopeExitClose {
                    trim_to_closing_brace(&src.text, raw_span)
                } else {
                    raw_span
                };
                let cost_span = compute_cost_span(&src.text, &src.line_starts, &effective);
                (Some(src.filename.clone()), Some(effective), Some(cost_span))
            }
            (Some(src), None) => (Some(src.filename.clone()), None, None),
            (None, raw_span) => {
                let fallback_name = event.file.and_then(|idx| {
                    fallback_sources
                        .get(&idx)
                        .map(|source| source.display.clone())
                });
                (fallback_name, raw_span, None)
            }
        };

        events.push(CostEvent {
            file,
            file_index: event.file,
            span,
            byte_span,
            category: event.category.as_str(),
            category_kind: event.category,
            action: event.action.as_str(),
            action_kind: event.action,
            subject: event.subject,
            ty: event.ty,
            detail: event.detail,
            callable: event.callable_name,
            generic_args: event.generic_args,
            conditional: event.conditional,
            generated: event.generated,
        });
    }

    CostReport {
        events,
        boundary_sends: physical_report.boundary_sends,
    }
}

fn resolve_source(
    file_index: u32,
    file_span_indices: &FileSpanIndices,
    admitted_sources: Option<&SourceSnapshot>,
    fallback_sources: &BTreeMap<u32, hew_mir::physical::PhysicalSourceFile>,
) -> Option<ResolvedSource> {
    if let Some(snapshot) = admitted_sources {
        if file_index == 0 {
            return Some(ResolvedSource {
                filename: snapshot.root_filename.clone(),
                text: Arc::clone(&snapshot.root_source),
                line_starts: line_map_from_source(&snapshot.root_source),
            });
        }
        if let Some(path) = file_span_indices.file_path(file_index) {
            if let Some(text) = snapshot.documents.admitted_diagnostic_text(path) {
                let lines = || line_map_from_source(&text);
                let line_starts = snapshot
                    .documents
                    .std_file(path)
                    .map_or_else(lines, |file| file.line_starts.get_or_init(lines).clone());
                return Some(ResolvedSource {
                    filename: display_path(path),
                    text,
                    line_starts,
                });
            }
            let key = path.display().to_string();
            if let Some((text, filename)) = snapshot.modules.get(&key) {
                return Some(ResolvedSource {
                    filename: filename.clone(),
                    text: Arc::clone(text),
                    line_starts: line_map_from_source(text),
                });
            }
        }
        if let Some(module_name) = file_span_indices.module_name(file_index) {
            if let Some((text, filename)) = snapshot.modules.get(module_name) {
                return Some(ResolvedSource {
                    filename: filename.clone(),
                    text: Arc::clone(text),
                    line_starts: line_map_from_source(text),
                });
            }
        }
    }

    // Fallback when a caller invoked `Session::lower_program` directly without
    // attaching a `SourceSnapshot`.
    let source_file = fallback_sources.get(&file_index)?;
    let text = std::fs::read_to_string(&source_file.path).ok()?;
    let line_starts = line_map_from_source(&text);
    Some(ResolvedSource {
        filename: source_file.display.clone(),
        text: Arc::from(text),
        line_starts,
    })
}

/// Snap a zero-width scope-exit placeholder forward to the block's closing `}`.
///
/// `hew_parser::ast::Block` carries no closing-brace span of its own (only its
/// statements and trailing expression), so for `if ... { ... } else { ... }`,
/// HIR emits a zero-width placeholder at `block_extent(then_block).end` and
/// sets `snap_to_closing_brace = true`. Only whitespace, semicolons, and
/// comments (`//` or nested `/* ... */`) can legally appear between the end of
/// a block's last item and its closing `}`, so skipping those tokens locates
/// the exact brace without altering the AST.
fn snap_span_to_closing_brace(source: &str, span: Range<usize>) -> Range<usize> {
    let bytes = source.as_bytes();
    let mut cursor = clamp_char_boundary(source, span.end);
    while cursor < bytes.len() {
        let byte = bytes[cursor];
        if byte.is_ascii_whitespace() || byte == b';' {
            cursor += 1;
            continue;
        }
        if !byte.is_ascii() {
            if let Some(ch) = source[cursor..].chars().next() {
                if ch.is_whitespace() {
                    cursor += ch.len_utf8();
                    continue;
                }
            }
            break;
        }
        if byte == b'/' && bytes.get(cursor + 1) == Some(&b'/') {
            cursor += 2;
            while cursor < bytes.len() && bytes[cursor] != b'\n' {
                cursor += 1;
            }
            continue;
        }
        if byte == b'/' && bytes.get(cursor + 1) == Some(&b'*') {
            cursor += 2;
            let mut depth = 1usize;
            while cursor < bytes.len() && depth > 0 {
                if bytes[cursor] == b'/' && bytes.get(cursor + 1) == Some(&b'*') {
                    depth += 1;
                    cursor += 2;
                } else if bytes[cursor] == b'*' && bytes.get(cursor + 1) == Some(&b'/') {
                    depth -= 1;
                    cursor += 2;
                } else {
                    cursor += 1;
                }
            }
            continue;
        }
        break;
    }
    if bytes.get(cursor) == Some(&b'}') {
        cursor..(cursor + 1)
    } else {
        span
    }
}

/// Narrow a braced-construct scope-exit span to its trailing `}` byte without
/// scanning across comments or string literals.
fn trim_to_closing_brace(source: &str, span: Range<usize>) -> Range<usize> {
    if source.get(span.clone()) == Some("}") {
        return span;
    }
    let trimmed = source[..clamp_char_boundary(source, span.end)].trim_end();
    if trimmed.ends_with('}') {
        let end = trimmed.len();
        (end - 1)..end
    } else {
        span
    }
}

fn compute_cost_span(source: &str, line_starts: &[usize], span: &Range<usize>) -> CostSpan {
    let start = clamp_char_boundary(source, span.start);
    let end = clamp_char_boundary(source, span.end).max(start);
    let (start_line, start_col) = offset_to_1based_line_col(source, line_starts, start);
    let (end_line, end_col) = offset_to_1based_line_col(source, line_starts, end);
    CostSpan {
        start_line,
        start_col,
        end_line,
        end_col,
        start_byte: start,
        end_byte: end,
    }
}

fn clamp_char_boundary(source: &str, offset: usize) -> usize {
    let mut clamped = offset.min(source.len());
    while clamped > 0 && !source.is_char_boundary(clamped) {
        clamped -= 1;
    }
    clamped
}

fn offset_to_1based_line_col(source: &str, line_starts: &[usize], offset: usize) -> (usize, usize) {
    let line = line_starts.partition_point(|&start| start <= offset);
    let line_start = line_starts
        .get(line.saturating_sub(1))
        .copied()
        .unwrap_or(0);
    let col = 1 + source[line_start..offset].chars().count();
    (line.max(1), col)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn snap_span_skips_comments_and_nested_block_comments_containing_braces() {
        let source =
            "if flag {\n    work();\n    // } stray brace\n    /* outer /* } */ } */\n} else {}";
        let end_of_stmt = source.find("work();").unwrap() + "work();".len();
        let snapped = snap_span_to_closing_brace(source, end_of_stmt..end_of_stmt);
        let expected = source.find("} else").unwrap();
        assert_eq!(snapped, expected..(expected + 1));
        assert_eq!(&source[snapped], "}");
    }

    #[test]
    fn snap_span_preserves_original_when_no_brace_follows() {
        let source = "fn f() -> i64 { x + 1 }";
        let pos = source.find('x').unwrap() + 1;
        assert_eq!(snap_span_to_closing_brace(source, pos..pos), pos..pos);
    }

    #[test]
    fn trim_to_closing_brace_ignores_non_brace_trailing_tokens() {
        let source = "match n { 0 => x, _ => y }";
        let arm_span = source.find('x').unwrap()..(source.find('x').unwrap() + 1);
        assert_eq!(trim_to_closing_brace(source, arm_span.clone()), arm_span);
        let block_span = 0..source.len();
        assert_eq!(
            trim_to_closing_brace(source, block_span),
            (source.len() - 1)..source.len()
        );
    }
}
