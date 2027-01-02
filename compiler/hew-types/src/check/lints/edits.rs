//! Edits retain the evaluated expression verbatim. Changing the two sides
//! separately also lets an independent fix inside the expression compose.
use hew_parser::ast::Span;
use hew_parser::diagnostic::{Applicability, DiagnosticFix, TextEdit};

pub(super) fn around(
    source: &str,
    whole: &Span,
    kept: &Span,
    keyword: &str,
    before: &str,
    after: &str,
    title: &str,
) -> Option<DiagnosticFix> {
    let left = whole.start..kept.start;
    let right = kept.end..whole.end;
    // The parser can omit grouping parentheses from the inner span. The
    // replacement supplies its own grouping, so accept those delimiters.
    let prefix = source
        .get(left.clone())?
        .trim_start()
        .strip_prefix(keyword)?;
    if !prefix.chars().all(|c| c == '(' || c.is_whitespace())
        || source.get(kept.clone())?.is_empty()
    {
        return None;
    }
    for removed in [source.get(left.clone())?, source.get(right.clone())?] {
        if removed.contains("//") || removed.contains("/*") {
            return None;
        }
    }
    let mut fix = DiagnosticFix::replace(title, left, before, Applicability::MachineApplicable);
    fix.edits.push(TextEdit {
        span: right.into(),
        new_text: after.to_owned(),
    });
    Some(fix)
}

/// A copied scalar is already a value. Delete just the empty method call
/// so comments and grouping on the receiver survive.
pub(in crate::check) fn copy_clone(source: &str, span: &Span) -> Option<DiagnosticFix> {
    let call = source.get(span.clone())?;
    let suffix = call.rfind('.')?;
    let tail = call.get(suffix + 1..)?.trim_start().strip_prefix("clone")?;
    if tail.trim_start().strip_prefix('(')?.trim() != ")" {
        return None;
    }
    Some(DiagnosticFix::replace(
        "Remove the redundant clone",
        span.start + suffix..span.end,
        "",
        Applicability::MachineApplicable,
    ))
}
