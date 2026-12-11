//! Generate `docs/diagnostics/README.md`, the index of the error code
//! reference, and keep the reference complete.
//!
//! Each stable code has a hand-written page, `docs/diagnostics/<CODE>.md`. The
//! index lists every page with its summary, then the diagnostic kinds that
//! carry no code, from the compiler's diagnostic enums. The check also fails
//! when the compiler can emit a code that has no page, or a page names a code
//! the compiler no longer emits.
//!
//! Run `make diagnostics-docs` (`xtask diagnostics-docs --write`) to regenerate
//! the index and `make diagnostics-docs-check` (`--check`, wired into
//! `make lint`) to fail on drift.

use std::collections::BTreeSet;
use std::fmt::Write as _;
use std::fs;
use std::path::Path;

use hew_compile::{FRONTEND_DIAGNOSTIC_DOCS, SESSION_DIAGNOSTIC_DOCS};
use hew_hir::HirDiagnosticKind;
use hew_parser::ParseDiagnosticKind;
use hew_sir::SirOwnershipError;
use hew_types::error::{DiagChannel, TypeErrorKind};

pub fn run(args: &[String]) -> crate::Result<()> {
    let [mode] = args else {
        return Err("diagnostics-docs requires --write or --check".to_string());
    };
    if mode != "--write" && mode != "--check" {
        return Err("diagnostics-docs requires --write or --check".to_string());
    }
    let root = crate::workspace_root()?;
    let directory = root.join(PAGE_DIRECTORY);
    let pages = read_pages(&directory)?;
    check_coverage(&root, &pages)?;
    let path = directory.join("README.md");
    let generated = generate(&pages);
    if mode == "--write" {
        let existing = fs::read_to_string(&path).ok();
        if existing.as_deref() != Some(generated.as_str()) {
            fs::write(&path, generated).map_err(|error| format!("{}: {error}", path.display()))?;
        }
    } else {
        let actual =
            fs::read_to_string(&path).map_err(|error| format!("{}: {error}", path.display()))?;
        if actual != generated {
            return Err(
                "docs/diagnostics/README.md is stale; run make diagnostics-docs".to_string(),
            );
        }
    }
    Ok(())
}

const PAGE_DIRECTORY: &str = "docs/diagnostics";

/// One `docs/diagnostics/<CODE>.md` reference page.
struct Page {
    code: String,
    summary: String,
}

fn read_pages(directory: &Path) -> crate::Result<Vec<Page>> {
    let mut pages = Vec::new();
    let entries =
        fs::read_dir(directory).map_err(|error| format!("{}: {error}", directory.display()))?;
    for entry in entries {
        let path = entry
            .map_err(|error| format!("{}: {error}", directory.display()))?
            .path();
        let Some(code) = path.file_stem().and_then(|stem| stem.to_str()) else {
            continue;
        };
        if !code.starts_with("E_") || path.extension().is_none_or(|ext| ext != "md") {
            continue;
        }
        let source =
            fs::read_to_string(&path).map_err(|error| format!("{}: {error}", path.display()))?;
        pages.push(
            parse_page(code, &source).map_err(|error| format!("{}: {error}", path.display()))?,
        );
    }
    pages.sort_by(|left, right| left.code.cmp(&right.code));
    Ok(pages)
}

fn parse_page(code: &str, source: &str) -> Result<Page, String> {
    let mut lines = source.lines();
    if lines.next() != Some(format!("# {code}").as_str()) {
        return Err(format!("the first line must be `# {code}`"));
    }
    let summary = lines
        .skip_while(|line| line.trim().is_empty())
        .take_while(|line| !line.trim().is_empty())
        .map(str::trim)
        .collect::<Vec<_>>()
        .join(" ");
    if summary.is_empty() || summary.starts_with('#') || summary.starts_with("```") {
        return Err("the title must be followed by a one-sentence summary paragraph".to_string());
    }
    Ok(Page {
        code: code.to_string(),
        summary,
    })
}

/// Every emitted code has a page, and every page names an emitted code.
fn check_coverage(root: &Path, pages: &[Page]) -> crate::Result<()> {
    let emitted = crate::diagnostic_codes::emitted_codes(root)?;
    let documented: BTreeSet<&str> = pages.iter().map(|page| page.code.as_str()).collect();
    let mut problems = Vec::new();
    for (code, files) in &emitted {
        if !documented.contains(code.as_str()) {
            let files: Vec<String> = files
                .iter()
                .map(|file| file.display().to_string())
                .collect();
            problems.push(format!(
                "{code} has no page; write {PAGE_DIRECTORY}/{code}.md (emitted in {})",
                files.join(", ")
            ));
        }
    }
    for code in documented {
        if !emitted.contains_key(code) {
            problems.push(format!(
                "{PAGE_DIRECTORY}/{code}.md documents a code the compiler no longer emits; delete it"
            ));
        }
    }
    if problems.is_empty() {
        Ok(())
    } else {
        Err(format!(
            "error code pages are out of step with the compiler:\n  {}",
            problems.join("\n  ")
        ))
    }
}

struct Row {
    code: &'static str,
    channel: DiagChannel,
    stage: &'static str,
    summary: &'static str,
}

fn push_table(out: &mut String, headers: &[&str], rows: &[Vec<String>]) {
    let mut widths: Vec<usize> = headers.iter().map(|header| header.len()).collect();
    for row in rows {
        for (index, cell) in row.iter().enumerate() {
            widths[index] = widths[index].max(cell.len());
        }
    }
    let write_row = |out: &mut String, cells: &[String]| {
        out.push('|');
        for (index, cell) in cells.iter().enumerate() {
            let _ = write!(out, " {:<width$} |", cell, width = widths[index]);
        }
        out.push('\n');
    };
    let header_cells: Vec<String> = headers.iter().map(|header| (*header).to_string()).collect();
    write_row(out, &header_cells);
    out.push('|');
    for width in &widths {
        out.push(' ');
        for _ in 0..*width {
            out.push('-');
        }
        out.push_str(" |");
    }
    out.push('\n');
    for row in rows {
        write_row(out, row);
    }
}

fn format_prefix(channel: DiagChannel) -> String {
    let prefix = channel.prefix().trim_end();
    if prefix.is_empty() {
        "none".to_string()
    } else {
        format!("`{prefix}`")
    }
}

fn escape_cell(text: &str) -> String {
    text.replace('|', "\\|")
}

/// Every diagnostic kind the compiler stages can report, coded or not.
fn uncoded_kinds() -> Vec<Row> {
    let mut kinds: Vec<Row> = Vec::new();
    for kind in HirDiagnosticKind::all_sample_variants() {
        kinds.push(Row {
            code: kind.code(),
            channel: kind.channel(),
            stage: "hew-hir",
            summary: kind.doc_summary(),
        });
    }
    for kind in TypeErrorKind::all_sample_variants() {
        kinds.push(Row {
            code: kind.as_kind_str(),
            channel: kind.channel(),
            stage: "hew-types",
            summary: kind.doc_summary(),
        });
    }
    for kind in ParseDiagnosticKind::all_sample_variants() {
        kinds.push(Row {
            code: kind.as_kind_str(),
            channel: DiagChannel::User,
            stage: "hew-parser",
            summary: kind.doc_summary(),
        });
    }
    for kind in SirOwnershipError::ALL {
        kinds.push(Row {
            code: kind.code(),
            channel: DiagChannel::User,
            stage: "hew-sir",
            summary: kind.doc_summary(),
        });
    }
    for doc in SESSION_DIAGNOSTIC_DOCS
        .iter()
        .chain(FRONTEND_DIAGNOSTIC_DOCS)
    {
        kinds.push(Row {
            code: doc.code,
            channel: doc.channel,
            stage: doc.stage.as_source_str(),
            summary: doc.summary,
        });
    }
    kinds
}

fn generate(pages: &[Page]) -> String {
    let mut out = String::new();
    out.push_str("<!-- Generated by `make diagnostics-docs` (`cargo run -p xtask -- diagnostics-docs --write`). Do not edit by hand. -->\n\n");
    out.push_str("# Diagnostic codes\n\n");
    out.push_str(
        "Every coded compiler error prints its code, as in `error[E_OWN_USE_AFTER_MOVE]`,\n\
         and has a page below that explains the cause and how to fix it. Read a page in\n\
         a terminal with `hew explain <CODE>`, or online at\n\
         `https://docs.hew.sh/err/<CODE>`.\n\n",
    );

    out.push_str("## Error codes\n\n");
    let page_rows: Vec<Vec<String>> = pages
        .iter()
        .map(|page| {
            vec![
                format!("[`{0}`]({0}.md)", page.code),
                escape_cell(&page.summary),
            ]
        })
        .collect();
    push_table(&mut out, &["Code", "Meaning"], &page_rows);

    out.push_str("\n## Channels and exit codes\n\n");
    out.push_str(
        "Every diagnostic belongs to one of three channels. The channel determines the\n\
         exit code, the rendered text prefix, and the `channel` field of JSON, LSP and\n\
         WASM output, so scripts and editors can classify diagnostics without parsing prose.\n\n",
    );
    let channel_rows: Vec<Vec<String>> = DiagChannel::ALL
        .iter()
        .map(|channel| {
            vec![
                channel.name().to_string(),
                format!("`{}`", channel.as_json_str()),
                channel.exit_code().to_string(),
                format_prefix(*channel),
                escape_cell(channel.doc_meaning()),
            ]
        })
        .collect();
    push_table(
        &mut out,
        &["Channel", "JSON", "Exit", "Prefix", "Meaning"],
        &channel_rows,
    );
    out.push_str(
        "\nUsage errors keep exit 2. These codes belong to `hew check`, `hew build`, and\n\
         the compile phase of `hew test`. `hew run` exits with the program's own code\n\
         once the program starts (HEW-SPEC-2026 §5.8), so a script that must distinguish\n\
         a limitation from a program's own `exit(3)` runs `hew check` first.\n",
    );

    out.push_str("\n## Diagnostics without a code\n\n");
    out.push_str(
        "These diagnostics print as a plain `error:` or `warning:`. Their kind appears\n\
         in the `code` field of `hew check --format json` and in editor diagnostics.\n\n",
    );
    let kinds = uncoded_kinds();
    let mut seen = BTreeSet::new();
    let kind_rows: Vec<Vec<String>> = kinds
        .iter()
        .filter(|row| !row.code.starts_with("E_") && seen.insert((row.code, row.stage)))
        .map(|row| {
            vec![
                format!("`{}`", row.code),
                row.channel.name().to_string(),
                format!("`{}`", row.stage),
                escape_cell(row.summary),
            ]
        })
        .collect();
    push_table(
        &mut out,
        &["Kind", "Channel", "Stage", "Meaning"],
        &kind_rows,
    );
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pages_need_their_code_as_title_and_a_summary() {
        let page = parse_page("E_X", "# E_X\n\nWhat went wrong.\n\n## Example\n").unwrap();
        assert_eq!(page.summary, "What went wrong.");
        assert!(parse_page("E_X", "# E_Y\n\nSummary.\n").is_err());
        assert!(parse_page("E_X", "# E_X\n\n## Example\n").is_err());
    }

    #[test]
    fn every_page_is_indexed_and_uncoded_kinds_are_listed() {
        let pages = [Page {
            code: "E_SAMPLE".to_string(),
            summary: "A sample | summary.".to_string(),
        }];
        let doc = generate(&pages);
        assert!(doc.contains("[`E_SAMPLE`](E_SAMPLE.md) | A sample \\| summary."));
        assert!(
            doc.contains("`InvalidOperation`"),
            "uncoded type-checker kinds are listed"
        );
        assert!(
            !doc.contains("`E_LIMIT_SPECIALIZATION`"),
            "coded diagnostics are listed through their pages only"
        );
        assert!(!doc.contains("`E_HIR`"), "no phantom `E_HIR` rows");
    }
}
