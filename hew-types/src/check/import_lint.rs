//! Unused imports are diagnosed after checking, including deferred proofs.
//! The lexer supplies only edit boundaries. Scope resolution and expansion
//! decide which bindings are live.

use super::types::ReportableImport;
use super::{Checker, Span, Symbol, TypeError, TypeErrorKind};
use hew_lexer::Token;
use std::sync::Arc;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Separator {
    Open,
    Close,
    Comma,
    Other,
}

pub(super) type SelectionToken = (Separator, Span);
use hew_parser::diagnostic::{Applicability, DiagnosticFix};

impl Checker {
    pub(super) fn emit_unused_imports(&self, warnings: &mut Vec<TypeError>) {
        // Absence of a use proves nothing in a file with deferred bodies.
        // Its own std check visits every body and diagnoses unused imports.
        let partial: std::collections::HashSet<_> = self
            .defs
            .std_bodies
            .iter()
            .filter(|(_, state)| matches!(state, crate::def_table::StdBody::Deferred { .. }))
            .filter_map(|(id, _)| self.defs.module(*id))
            .collect();
        for import in &self.reportable_imports {
            if partial.contains(&import.site.file) {
                continue;
            }
            let module = import.source_module.as_deref();
            if import.span.is_empty() || self.is_canonical_prelude_manifest_import(module) {
                continue;
            }
            let source = self.lint_sources.source_for(module);
            if let Some(text) = source.and_then(|source| source.get(import.span.clone())) {
                if self.check_selection(import, text, warnings) {
                    continue;
                }
            }
            if !self.scopes.import_used(import.site) && !import.name.starts_with('_') {
                warnings.push(import.warning(
                    &import.name,
                    import.span.clone(),
                    import.removal(),
                    "remove this import".to_string(),
                ));
            }
        }
    }

    // Macro names have already been stripped from ImportSpec. Read the
    // original list, including its aliases and separators, from the same
    // immutable source snapshot that owns the diagnostic.
    fn check_selection(
        &self,
        import: &ReportableImport,
        text: &str,
        warnings: &mut Vec<TypeError>,
    ) -> bool {
        let scan = || -> Arc<[SelectionToken]> {
            hew_lexer::lex_fragment(text)
                .into_iter()
                .map(|(token, span)| {
                    let separator = match token {
                        Token::LeftBrace => Separator::Open,
                        Token::RightBrace => Separator::Close,
                        Token::Comma => Separator::Comma,
                        _ => Separator::Other,
                    };
                    (separator, span.start..span.end)
                })
                .collect()
        };
        let tokens = self
            .lint_sources
            .scans(import.source_module.as_deref())
            .map_or_else(scan, |scans| {
                Arc::clone(
                    scans
                        .selections
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .entry(import.span.clone())
                        .or_insert_with(scan),
                )
            });
        let Some(open) = tokens
            .iter()
            .position(|(token, _)| *token == Separator::Open)
        else {
            return false;
        };
        let Some(close) = tokens
            .iter()
            .position(|(token, _)| *token == Separator::Close)
        else {
            return false;
        };
        let mut unused = Vec::new();
        let mut kept = Vec::new();
        for entry in tokens[open + 1..close].split(|(token, _)| *token == Separator::Comma) {
            let (Some((_, first)), Some((_, last))) = (entry.first(), entry.last()) else {
                continue;
            };
            let name = &text[last.clone()];
            let binding = if name == "self" { &import.name } else { name };
            if binding.starts_with('_')
                || self
                    .scopes
                    .binding_used(import.site, Symbol::intern(binding))
            {
                kept.push(first.start..last.end);
            } else {
                unused.push((name, last));
            }
        }
        if unused.is_empty() {
            return true;
        }
        // Every warning offers the same atomic edit. The edit collector
        // coalesces identical replacements, including adjacent unused names.
        let range = if kept.is_empty() {
            if self.scopes.import_used(import.site) {
                // A qualified sibling or an impl still needs the module.
                tokens[open - 1].1.start..tokens[close].1.end
            } else {
                0..text.len()
            }
        } else {
            tokens[open].1.end..tokens[close].1.start
        };
        let replacement = retain_selection(text, &tokens, &range, &kept);
        let fix = DiagnosticFix::replace(
            if unused.len() == 1 {
                "Remove unused name from import"
            } else {
                "Remove unused names from import"
            },
            import.absolute(&range),
            replacement,
            Applicability::MachineApplicable,
        );
        for (name, span) in unused {
            warnings.push(import.warning(
                name,
                import.absolute(span),
                fix.clone(),
                format!("remove `{name}` from this import"),
            ));
        }
        true
    }
}

impl ReportableImport {
    fn absolute(&self, span: &Span) -> Span {
        self.span.start + span.start..self.span.start + span.end
    }

    fn removal(&self) -> DiagnosticFix {
        DiagnosticFix::replace(
            "Remove unused import",
            self.span.clone(),
            "",
            Applicability::MachineApplicable,
        )
    }

    fn warning(&self, name: &str, span: Span, fix: DiagnosticFix, help: String) -> TypeError {
        TypeError {
            fixes: vec![fix],
            severity: crate::error::Severity::Warning,
            kind: TypeErrorKind::UnusedImport,
            span,
            message: format!("unused import: `{name}`"),
            notes: vec![],
            suggestions: vec![help],
            source_module: self.source_module.clone(),
        }
    }
}

/// Keep each surviving entry with its original leading trivia and separator.
/// Trivia containing comments belongs to the source even when both adjacent
/// tokens disappear. Trailing commas follow the authored list's convention.
fn retain_selection(text: &str, tokens: &[SelectionToken], range: &Span, kept: &[Span]) -> String {
    let mut result = String::new();
    let mut cursor = range.start;
    let mut keep = false;
    let mut entries = kept.iter().peekable();
    let trailing = tokens
        .iter()
        .rev()
        .find(|(_, span)| span.end <= range.end)
        .is_some_and(|(token, _)| *token == Separator::Comma);
    for (token, span) in tokens {
        if span.start < range.start || span.end > range.end {
            continue;
        }
        if entries
            .peek()
            .is_some_and(|entry| entry.start == span.start)
        {
            keep = true;
            entries.next();
        }
        let comma = *token == Separator::Comma;
        let emit = keep && (!comma || entries.peek().is_some() || trailing);
        let gap = &text[cursor..span.start];
        // A new first entry inherits the spacing beside the opening brace.
        // Keep comments even in the middle of an alias or a dropped run.
        if emit && result.is_empty() && gap.trim().is_empty() {
            let leading = &text[range.start..];
            result.push_str(&leading[..leading.len() - leading.trim_start().len()]);
        } else if emit || !gap.trim().is_empty() {
            append_trivia(&mut result, gap, emit);
        }
        if emit {
            result.push_str(&text[span.clone()]);
        }
        cursor = span.end;
        if comma {
            keep = false;
        }
    }
    append_trivia(&mut result, &text[cursor..range.end], true);
    result
}

// A line comment on a removed entry still needs its newline, but the
// indentation of the removed line must not become an empty line.
fn append_trivia(result: &mut String, gap: &str, keep_indent: bool) {
    let gap = if result.ends_with('\n') {
        gap.strip_prefix("\r\n")
            .or_else(|| gap.strip_prefix('\n'))
            .unwrap_or(gap)
    } else {
        gap
    };
    result.push_str(if keep_indent {
        gap
    } else {
        gap.trim_end_matches([' ', '\t'])
    });
}
