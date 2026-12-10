//! Formatter fidelity at every token gap of the workspace.
//!
//! For each `.hew` file in the workspace and each token in it, the sweep
//! writes one of [`INSERTS`] just before the token: a block comment, a line
//! comment, a line break, an own-line comment, a block comment ending its
//! line, or a blank line. Every result that still parses is formatter input,
//! so it must reprint faithfully ([`fidelity::check`]) and to a fixed point.
//!
//! Where a file's own reprint shows the formatter handles a construct, this
//! shows it handles a comment or line break at every place inside it. Each
//! failure prints the file, the offset and kind of insertion, the source
//! around it and the oracle's finding.
//!
//! The sweep formats millions of sources, so it is ignored by default:
//! run it with `make hew-fmt-sweep`, which builds in release mode.

use super::{hew_files, workspace_root};
use hew_parser::fmt::{fidelity, format_source};
use hew_parser::{parse, ParseResult, Severity};
use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::path::PathBuf;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

/// What the sweep writes before each token.
const INSERTS: [&str; 6] = ["/*c*/", "//c\n", "\n", "\n//c\n", "/*c*/\n", "\n\n"];

/// Failures shown in full; the rest are counted.
const SHOWN: usize = 20;

fn parse_clean(source: &str) -> Option<ParseResult> {
    let parsed = parse(source);
    (!parsed.errors.iter().any(|e| e.severity == Severity::Error)).then_some(parsed)
}

/// Why the formatter mishandles `source`, or `None` when it reprints it
/// faithfully and to a fixed point. Source that does not parse is not
/// formatter input.
fn finding(source: &str) -> Option<String> {
    let parsed = parse_clean(source)?;
    let formatted = format_source(source, &parsed.program);
    if let Err(error) = fidelity::check(source, &formatted) {
        return Some(format!("{error}\n--- formatted ---\n{formatted}"));
    }
    let Some(reparsed) = parse_clean(&formatted) else {
        return Some(format!(
            "the output does not parse\n--- formatted ---\n{formatted}"
        ));
    };
    let again = format_source(&formatted, &reparsed.program);
    (again != formatted).then(|| {
        format!("not a fixed point\n--- formatted ---\n{formatted}\n--- again ---\n{again}")
    })
}

/// Up to 40 characters either side of `at`, on character boundaries.
fn context(source: &str, at: usize) -> String {
    let before = source[..at]
        .char_indices()
        .rev()
        .nth(39)
        .map_or(0, |(i, _)| i);
    let after = source[at..]
        .char_indices()
        .nth(40)
        .map_or(source.len(), |(i, _)| at + i);
    format!("{}<<HERE>>{}", &source[before..at], &source[at..after])
}

#[test]
#[ignore = "formats every workspace file once per token and insertion; run `make hew-fmt-sweep`"]
fn every_token_gap_reprints_faithfully() {
    let root = workspace_root();
    let files = hew_files(&root);
    assert!(!files.is_empty(), "no .hew files under {}", root.display());
    // Split large files across workers. A single worker sweeping the largest
    // fixture would otherwise outlive the rest of the corpus.
    let mut inputs = Vec::new();
    for path in files {
        let source =
            std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        if parse_clean(&source).is_some() {
            let gaps: Vec<_> = hew_lexer::Lexer::new(&source)
                .map(|(_, span)| span.start)
                .collect();
            inputs.push((path, source, gaps));
        }
    }
    let mut jobs = Vec::new();
    for (path, source, gaps) in &inputs {
        for chunk in gaps.chunks(32) {
            jobs.push((path, source, chunk));
        }
    }
    assert!(!jobs.is_empty(), "no token gaps found");
    let failures: Mutex<BTreeMap<(PathBuf, usize, &str), String>> = Mutex::default();
    let count = AtomicUsize::new(0);
    let next = AtomicUsize::new(0);
    let workers = std::thread::available_parallelism().map_or(1, std::num::NonZeroUsize::get);
    std::thread::scope(|scope| {
        for _ in 0..workers {
            scope.spawn(|| loop {
                let Some(&(path, source, gaps)) = jobs.get(next.fetch_add(1, Ordering::Relaxed))
                else {
                    return;
                };
                for &at in gaps {
                    for insert in INSERTS {
                        let mutated = format!("{}{insert}{}", &source[..at], &source[at..]);
                        if let Some(why) = finding(&mutated) {
                            let report = format!("{}\n{why}", context(source, at));
                            let mut failures = failures.lock().expect("failure lock");
                            count.fetch_add(1, Ordering::Relaxed);
                            failures.insert((path.clone(), at, insert), report);
                            if failures.len() > SHOWN {
                                failures.pop_last();
                            }
                        }
                    }
                }
            });
        }
    });
    let failures = failures.into_inner().expect("failure lock");
    if failures.is_empty() {
        return;
    }
    let mut message = format!("{} insertions reprint unfaithfully:\n", count.into_inner());
    for ((path, at, insert), report) in failures.iter().take(SHOWN) {
        let shown = path.strip_prefix(&root).unwrap_or(path).display();
        let _ = write!(
            message,
            "
=== {shown} @{at} insert {insert:?}
{report}
"
        );
    }
    panic!("{message}");
}
