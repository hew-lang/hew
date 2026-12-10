//! Every error page's failing example must produce the page's own code.
//!
//! `docs/diagnostics/<CODE>.md` pages show the mistake in a
//! ```` ```hew,compile_fail ```` fence. This test checks each such example with
//! `hew check` and requires `<CODE>` both in the terminal header
//! (`error[<CODE>]`) and in `--format json`, so a page cannot keep an example
//! that no longer triggers its error, and the two outputs cannot disagree. The fixed
//! examples in plain ```` ```hew ```` fences run under `make test-doc-examples`.

mod support;

use std::fs;
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

use support::{hew_binary, repo_root};

const PAGES: &str = "docs/diagnostics";

/// The `hew,compile_fail` fences of one page.
fn failing_examples(page: &str) -> Vec<String> {
    let mut examples = Vec::new();
    let mut lines = page.lines();
    while let Some(line) = lines.next() {
        if line.trim() != "```hew,compile_fail" {
            continue;
        }
        let mut code = String::new();
        for line in lines.by_ref() {
            if line.trim() == "```" {
                break;
            }
            code.push_str(line);
            code.push('\n');
        }
        examples.push(code);
    }
    examples
}

fn hew_check(path: &std::path::Path, json: bool) -> std::process::Output {
    let mut command = Command::new(hew_binary());
    command.arg("check");
    if json {
        command.args(["--format", "json"]);
    }
    command
        .arg(path)
        .env("NO_COLOR", "1")
        .current_dir(path.parent().expect("example directory"))
        .output()
        .expect("hew check must run")
}

/// The codes `hew check --format json` reports, and the terminal output.
fn checked_codes(source: &str, scratch: &std::path::Path) -> (Vec<String>, String) {
    let path = scratch.join("example.hew");
    fs::write(&path, source).expect("write example");
    let json = String::from_utf8_lossy(&hew_check(&path, true).stdout).into_owned();
    let codes = serde_json::from_str::<serde_json::Value>(&json)
        .ok()
        .and_then(|value| value.as_array().cloned())
        .unwrap_or_default()
        .iter()
        .filter_map(|diagnostic| diagnostic["code"].as_str().map(str::to_string))
        .collect();
    let text = String::from_utf8_lossy(&hew_check(&path, false).stderr).into_owned();
    (codes, text)
}

#[test]
fn every_failing_example_reports_its_page_code() {
    let directory = repo_root().join(PAGES);
    let mut pages: Vec<_> = fs::read_dir(&directory)
        .expect("read error pages")
        .map(|entry| entry.expect("page entry").path())
        .filter(|path| {
            path.extension().is_some_and(|ext| ext == "md")
                && path
                    .file_stem()
                    .and_then(|stem| stem.to_str())
                    .is_some_and(|stem| stem.starts_with("E_"))
        })
        .collect();
    pages.sort();
    assert!(!pages.is_empty(), "no error pages in {PAGES}");

    let mut examples = Vec::new();
    for path in pages {
        let code = path.file_stem().unwrap().to_str().unwrap().to_string();
        let page = fs::read_to_string(&path).expect("read page");
        for (index, example) in failing_examples(&page).into_iter().enumerate() {
            examples.push((code.clone(), index + 1, example));
        }
    }
    let checked = examples.len();

    // Each example is two compiler runs; spread them over the available cores.
    let scratch = tempfile::tempdir().expect("scratch directory");
    let next = AtomicUsize::new(0);
    let failures = Mutex::new(Vec::new());
    let workers = std::thread::available_parallelism().map_or(4, std::num::NonZero::get);
    std::thread::scope(|scope| {
        for worker in 0..workers {
            let (examples, next, failures) = (&examples, &next, &failures);
            let directory = scratch.path().join(worker.to_string());
            fs::create_dir(&directory).expect("worker directory");
            scope.spawn(move || {
                while let Some((code, index, example)) =
                    examples.get(next.fetch_add(1, Ordering::Relaxed))
                {
                    let (codes, text) = checked_codes(example, &directory);
                    let in_text = text.contains(&format!("error[{code}]"))
                        || text.contains(&format!("warning[{code}]"));
                    if !codes.contains(code) || !in_text {
                        failures.lock().unwrap().push(format!(
                            "{PAGES}/{code}.md example {index}: expected `{code}` in the \
                             header and JSON, JSON reported {codes:?}\n{text}"
                        ));
                    }
                }
            });
        }
    });
    let mut failures = failures.into_inner().unwrap();
    failures.sort();
    assert!(checked > 0, "no `hew,compile_fail` examples found");
    assert!(
        failures.is_empty(),
        "{} error page example(s) do not report their code:\n\n{}",
        failures.len(),
        failures.join("\n")
    );
}
