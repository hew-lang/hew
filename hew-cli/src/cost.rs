//! Render verified per-line compiler cost reports for `hew check --show-costs`.

use serde::Serialize;

use crate::diagnostic_json::JsonDiagnostic;

#[derive(Serialize)]
struct JsonCostReport {
    events: Vec<hew_compile::CostEvent>,
    diagnostics: Vec<JsonDiagnostic>,
}

/// Print human-readable per-line cost events to stdout.
pub(crate) fn print_text(report: &hew_compile::CostReport) {
    let mut rows: Vec<(String, String)> = Vec::new();
    for event in &report.events {
        if event.generated {
            continue;
        }
        let (Some(file), Some(span)) = (&event.file, &event.span) else {
            continue;
        };
        let display = crate::diagnostic::display_filename(file);
        let location = format!("{display}:{}:{}", span.start_line, span.start_col);
        let head = match (&event.subject, event.category_kind) {
            (Some(subject), hew_compile::CostCategory::Copy | hew_compile::CostCategory::Close) => {
                format!("{} {subject}", event.category)
            }
            _ => event.category.to_string(),
        };
        let suffix = if event.generic_args.is_empty() {
            String::new()
        } else {
            format!(" [{}]", event.generic_args.join(", "))
        };
        rows.push((location, format!("{head} — {}{suffix}", event.detail)));
    }
    let width = rows.iter().map(|(loc, _)| loc.len()).max().unwrap_or(0);
    for (location, description) in rows {
        hew_compile::outln!("{location:<width$}  {description}");
    }
}

/// Print structured JSON cost events (plus any emitted diagnostics) to stdout.
pub(crate) fn print_json(
    report: &hew_compile::CostReport,
    diagnostics: Vec<JsonDiagnostic>,
) -> Result<(), serde_json::Error> {
    let events = report
        .events
        .iter()
        .cloned()
        .map(|mut event| {
            if let Some(file) = event.file {
                event.file = Some(crate::diagnostic::display_filename(&file));
            }
            event
        })
        .collect();
    let payload = JsonCostReport {
        events,
        diagnostics,
    };
    let rendered = serde_json::to_string_pretty(&payload)?;
    hew_compile::outln!("{rendered}");
    Ok(())
}
