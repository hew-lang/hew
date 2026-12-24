//! Project compiler diagnostics back onto original live inputs.

use std::collections::{BTreeMap, BTreeSet};
use std::ops::Range;
use std::path::{Path, PathBuf};

use super::{Error, SourceView, State};
use crate::{FrontendDiagnostic, FrontendDiagnosticKind, FrontendFailure};

fn span(view: &SourceView, location: &Range<usize>) -> Option<Range<usize>> {
    if location.start < view.input_span.start || location.start > view.input_span.end {
        return None;
    }
    let start = location.start - view.input_span.start;
    let end = location
        .end
        .saturating_sub(view.input_span.start)
        .min(view.source.len());
    Some(start..end.max(start))
}

fn fixes(view: &SourceView, fixes: &mut Vec<hew_parser::diagnostic::DiagnosticFix>) {
    fixes.retain_mut(|fix| {
        let Some(edits) = fix
            .edits
            .iter()
            .map(|edit| {
                (edit.span.end <= view.input_span.end)
                    .then(|| span(view, &(edit.span.start..edit.span.end)))
                    .flatten()
            })
            .collect::<Option<Vec<_>>>()
        else {
            return false;
        };
        for (edit, location) in fix.edits.iter_mut().zip(edits) {
            edit.span = location.into();
        }
        true
    });
}

fn diagnostic(
    diagnostic: &mut FrontendDiagnostic,
    views: &BTreeMap<PathBuf, SourceView>,
) -> Option<()> {
    let filename = diagnostic.filename.as_deref()?;
    let view = views.get(Path::new(filename))?;
    match &mut diagnostic.kind {
        FrontendDiagnosticKind::Parse(error) => {
            if error.span.start >= view.input_span.end {
                // It names the generated token that follows the input.
                if let Some((expected, _)) = error.message.split_once(", found ") {
                    error.message = format!("{expected}, found the end of the input");
                }
            }
            error.span = span(view, &error.span)?;
            fixes(view, &mut error.fixes);
        }
        FrontendDiagnosticKind::Type(error) => {
            error.span = span(view, &error.span)?;
            for (index, (location, _, _)) in error.notes.iter_mut().enumerate() {
                let note = diagnostic
                    .note_sources
                    .get_mut(index)
                    .and_then(Option::as_mut);
                if let Some((source, filename)) = note {
                    if let Some(view) = views.get(Path::new(filename)) {
                        *location = span(view, location)?;
                        *source = view.source.clone().into();
                    }
                } else {
                    *location = span(view, location)?;
                }
            }
            fixes(view, &mut error.fixes);
        }
        FrontendDiagnosticKind::Hir(error) => {
            error.span = span(view, &error.span)?;
            for (location, _) in &mut error.secondary_spans {
                *location = span(view, location)?;
            }
        }
        FrontendDiagnosticKind::Message(message) => {
            if let Some(location) = &mut message.span {
                *location = span(view, location)?;
                message.source = Some(view.source.clone().into());
            }
            for note in &mut message.notes {
                if let Some(view) = views.get(Path::new(&note.filename)) {
                    note.span = span(view, &note.span)?;
                    note.source = view.source.clone().into();
                }
            }
        }
    }
    diagnostic.source = Some(view.source.clone().into());
    diagnostic.filename = Some(view.label.clone());
    Some(())
}

/// Name declarations the way the author did.
fn plain(diagnostic: &mut FrontendDiagnostic) {
    let rename = |text: &mut String| *text = super::authored_names(text);
    match &mut diagnostic.kind {
        FrontendDiagnosticKind::Parse(error) => rename(&mut error.message),
        FrontendDiagnosticKind::Type(error) => {
            rename(&mut error.message);
            error.suggestions.iter_mut().for_each(rename);
            for (_, note, _) in &mut error.notes {
                rename(note);
            }
        }
        FrontendDiagnosticKind::Hir(error) => rename(&mut error.note),
        FrontendDiagnosticKind::Message(message) => rename(&mut message.message),
    }
}

/// Say what the prompt's lines have to do with a refusal: why a name an
/// earlier line defined has no value now, or what must share a line.
pub(super) fn explain(
    failure: &mut FrontendFailure,
    source: &str,
    missing: &BTreeMap<String, &'static str>,
) {
    for diagnostic in &mut failure.diagnostics {
        let FrontendDiagnosticKind::Type(error) = &mut diagnostic.kind else {
            continue;
        };
        if error.kind == hew_types::error::TypeErrorKind::ResourceMissingClose {
            error.suggestions =
                vec!["end the type's line with its `impl`, or `:load` both from a file".into()];
            continue;
        }
        if error.kind != hew_types::error::TypeErrorKind::UndefinedVariable {
            continue;
        }
        if let Some((name, reason)) = source
            .get(error.span.clone())
            .and_then(|name| missing.get_key_value(name))
        {
            error.suggestions = vec![format!("`{name}` has no value any more: {reason}")];
        }
    }
}

fn is_warning(diagnostic: &FrontendDiagnostic) -> bool {
    match &diagnostic.kind {
        FrontendDiagnosticKind::Parse(error) => error.severity == hew_parser::Severity::Warning,
        FrontendDiagnosticKind::Type(error) => {
            error.severity == hew_types::error::Severity::Warning
        }
        FrontendDiagnosticKind::Hir(_) | FrontendDiagnosticKind::Message(_) => false,
    }
}

/// Drop warnings about files whose warnings an earlier input showed.
pub(super) fn keep_new(diagnostics: &mut Vec<FrontendDiagnostic>, warned: &BTreeSet<String>) {
    diagnostics.retain(|diagnostic| {
        !(is_warning(diagnostic)
            && diagnostic
                .filename
                .as_ref()
                .is_some_and(|file| warned.contains(file)))
    });
}

pub(super) fn remap(
    mut failure: FrontendFailure,
    views: &BTreeMap<PathBuf, SourceView>,
) -> FrontendFailure {
    failure.diagnostics = remap_all(failure.diagnostics, views);
    failure
}

pub(super) fn remap_all(
    diagnostics: Vec<FrontendDiagnostic>,
    views: &BTreeMap<PathBuf, SourceView>,
) -> Vec<FrontendDiagnostic> {
    let mapped: Vec<_> = diagnostics
        .into_iter()
        .map(|original| {
            let mut mapped = original.clone();
            // Never pair original source with partially translated locations.
            let in_input = diagnostic(&mut mapped, views).is_some();
            (in_input, if in_input { mapped } else { original })
        })
        .collect();
    let explained = mapped
        .iter()
        .any(|(in_input, diagnostic)| *in_input && !is_warning(diagnostic));
    mapped
        .into_iter()
        // What the input did wrong can break the code generated around it. The
        // author sees that code only when nothing else explains the failure.
        .filter(|(in_input, original)| {
            let generated = original
                .filename
                .as_deref()
                .is_some_and(|file| views.contains_key(Path::new(file)));
            *in_input || !(explained && generated)
        })
        .map(|(_, mut diagnostic)| {
            plain(&mut diagnostic);
            diagnostic
        })
        .collect()
}

pub(super) fn lowering(
    error: crate::SessionError,
    sources: &crate::SourceSnapshot,
    state: &State,
) -> Error {
    let message = error.to_string();
    let diagnostics = crate::session_error_to_frontend(error, sources);
    Error::Frontend(remap(
        FrontendFailure {
            message,
            diagnostics,
            inputs: sources.inputs(),
        },
        &state.views,
    ))
}
