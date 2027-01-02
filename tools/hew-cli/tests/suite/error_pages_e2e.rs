//! Every error page's failing example must produce the page's own code.
//!
//! `docs/diagnostics/<CODE>.md` pages show the mistake in a
//! ```` ```hew,compile_fail ```` fence. This test checks each such example with
//! the `hew check` pipeline and requires `<CODE>` both in the terminal header
//! (`error[<CODE>]`) and in `--format json`, so a page cannot keep an example
//! that no longer triggers its error, and the two outputs cannot disagree. The fixed
//! examples in plain ```` ```hew ```` fences run under `make test-doc-examples`.

use crate::support;

use std::fs;
use std::process::Command;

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

fn json_diagnostic_codes(json: &str) -> Vec<String> {
    serde_json::from_str::<serde_json::Value>(json)
        .ok()
        .and_then(|value| value.as_array().cloned())
        .unwrap_or_default()
        .iter()
        .filter_map(|diagnostic| diagnostic["code"].as_str().map(str::to_string))
        .collect()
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
        .env_remove("HEW_FORMAT")
        .current_dir(path.parent().expect("example directory"))
        .output()
        .expect("hew check must run")
}

/// Every failing example, with its page's code and its place on the page.
fn examples() -> Vec<(String, usize, String)> {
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
    assert!(!examples.is_empty(), "no `hew,compile_fail` examples found");
    examples
}

/// Checks every `PARTS`th example, starting with example `part`.
fn check_part(part: usize) {
    let failures: Vec<String> = std::thread::Builder::new()
        .stack_size(hew_compile::COMPILER_STACK_SIZE)
        .spawn(move || {
            let scratch = tempfile::tempdir().expect("scratch directory");
            let label = scratch.path().join("example.hew").display().to_string();
            // One dependency cache for the part, so that the standard library
            // is not analysed again for each example.
            let mut batch = hew_compile::SourceAnalysisBatch::new(hew_compile::FrontendOptions {
                module_search_paths: Some(vec![repo_root().to_path_buf()]),
                ..hew_compile::FrontendOptions::default()
            });
            let mut failures = Vec::new();
            for (code, index, example) in examples().iter().skip(part).step_by(PARTS) {
                let checked = hew_cli::check_source_for_diagnostics(&mut batch, example, &label);
                let codes = json_diagnostic_codes(&checked.json);
                let in_text = checked.text.contains(&format!("error[{code}]"))
                    || checked.text.contains(&format!("warning[{code}]"));
                if !codes.contains(code) || !in_text {
                    failures.push(format!(
                        "{PAGES}/{code}.md example {index}: expected `{code}` in the \
                         header and JSON, JSON reported {codes:?}\n{}",
                        checked.text
                    ));
                }
            }
            failures
        })
        .expect("spawn checker thread")
        .join()
        .expect("checker thread");
    assert!(
        failures.is_empty(),
        "{} error page example(s) do not report their code:\n\n{}",
        failures.len(),
        failures.join("\n")
    );
}

/// One test per part, to stay well within the time limit for a hung test on a
/// slow machine. Each part's index comes from its place in the list, so the
/// parts always cover every example.
macro_rules! parts {
    ($($name:ident)*) => {
        const PARTS: usize = [$(stringify!($name)),*].len();

        mod every_failing_example_reports_its_page_code {
            #[derive(Clone, Copy)]
            #[allow(non_camel_case_types, reason = "named after the tests")]
            enum Part { $($name),* }

            $(
                #[test]
                fn $name() {
                    super::check_part(Part::$name as usize);
                }
            )*
        }
    };
}

parts! { part_0 part_1 part_2 part_3 part_4 part_5 part_6 part_7 }

#[test]
fn cli_subprocess_smoke_test() {
    let scratch = tempfile::tempdir().expect("scratch directory");
    let path = scratch.path().join("example.hew");

    // Representative parse, type, macro, semantic-lowering, and warning-only
    // pages exercised through the real CLI binary to verify flag plumbing,
    // exact exit codes, stream separation, JSON output, and terminal headers.
    let cases = [
        ("E_CLOSURE_PIPE_SYNTAX", 1, "error"),
        ("E_TYPE_MISMATCH", 1, "error"),
        ("E_MACRO_PRIVATE_REFERENCE", 1, "error"),
        ("E_DEFER_SUSPENDS", 1, "error"),
        ("E_ACTOR_REF_CYCLE", 0, "warning"),
    ];
    for (code, expected_exit, expected_severity) in cases {
        let page_path = repo_root().join(PAGES).join(format!("{code}.md"));
        let page = fs::read_to_string(&page_path).expect("read smoke-test error page");
        let example = failing_examples(&page)
            .into_iter()
            .next()
            .unwrap_or_else(|| panic!("{PAGES}/{code}.md has no `hew,compile_fail` example"));
        fs::write(&path, &example).expect("write smoke-test example");

        let json_output = hew_check(&path, true);
        assert_eq!(
            json_output.status.code(),
            Some(expected_exit),
            "{code}: unexpected exit code from `hew check --format json`"
        );
        let json_stderr = String::from_utf8_lossy(&json_output.stderr);
        assert!(
            json_stderr.is_empty(),
            "{code}: expected empty stderr from `hew check --format json`, got:\n{json_stderr}"
        );
        let json_stdout = String::from_utf8_lossy(&json_output.stdout);
        let codes = json_diagnostic_codes(&json_stdout);
        assert!(
            codes.contains(&code.to_string()),
            "{code}: expected `{code}` in JSON output, got {codes:?}\nstdout:\n{json_stdout}"
        );

        let text_output = hew_check(&path, false);
        assert_eq!(
            text_output.status.code(),
            Some(expected_exit),
            "{code}: unexpected exit code from `hew check`"
        );
        let text_stdout = String::from_utf8_lossy(&text_output.stdout);
        assert!(
            text_stdout.is_empty(),
            "{code}: expected empty stdout from `hew check`, got:\n{text_stdout}"
        );
        let text_stderr = String::from_utf8_lossy(&text_output.stderr);
        let expected_header = format!("{expected_severity}[{code}]");
        assert!(
            text_stderr.contains(&expected_header),
            "{code}: expected `{expected_header}` on stderr, got:\n{text_stderr}"
        );
    }
}
