use crate::support;

use std::fmt::Write as _;
use std::path::Path;
use std::process::Command;
use support::{hew_binary, repo_root, require_codegen, run_hew_in};

fn write_file(root: &Path, relative_path: &str, contents: &str) {
    let path = root.join(relative_path);
    if let Some(parent) = path.parent() {
        std::fs::create_dir_all(parent).unwrap();
    }
    std::fs::write(path, contents).unwrap();
}

fn has_test_line(output: &str, name: &str, status: &str) -> bool {
    output
        .lines()
        .any(|line| line.starts_with(&format!("{status}  ")) && line.contains(&format!("::{name}")))
}

fn run_suite(files: &[(&str, &str)], extra_args: &[&str]) -> std::process::Output {
    let dir = support::tempdir();
    for (path, contents) in files {
        write_file(dir.path(), path, contents);
    }

    let mut args = vec!["test", "."];
    args.extend_from_slice(extra_args);
    run_hew_in(dir.path(), &args)
}

#[test]
fn direct_stdlib_input_runs_its_private_test() {
    require_codegen();
    let output = run_hew_in(repo_root(), &["test", "std/work.hew"]);
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(
        has_test_line(&stdout, "test_lane_close_requires_receipt", "ok"),
        "{stdout}"
    );
}

#[test]
fn macro_generated_test_is_discovered_and_selected() {
    require_codegen();
    let output = run_suite(
        &[
            ("macros.hew", "pub macro case { ($name:ident, $expected:expr) => items { #[test] fn $name() { assert($expected == 42); } } }\n"),
            ("generated_test.hew", "import macros.{case};\ncase!(generated_test, 40 + 2)\n"),
        ],
        &["--jobs", "1"],
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(has_test_line(&stdout, "generated_test", "ok"), "{stdout}");
}

#[test]
fn macro_inspection_reports_imported_rule_and_expanded_syntax() {
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "macros.hew",
        "pub macro add { ($x:expr) => expr { $x + 1 } }\n",
    );
    let source = "import macros.{add};\nfn main() { println(add!(41)); }\n";
    write_file(dir.path(), "main.hew", source);
    let output = run_hew_in(
        dir.path(),
        &["tool", "expand", "main.hew", "--format", "json"],
    );
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let view: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    let text = view["text"].as_str().unwrap();
    assert!(text.contains("fn main()"), "{text}");
    assert!(text.contains("41 + 1"), "{text}");
    assert!(!text.contains("add!"), "{text}");
    assert_eq!(view["inspectionOnly"], true);
    assert!(view["origins"][0]["definition"]["file"]
        .as_str()
        .unwrap()
        .ends_with("macros.hew"));
    assert_eq!(
        view["origins"][0]["invocation"]["span"]["start"],
        source.find("add!(41)").unwrap()
    );
    // This deliberately simple expansion has no generated bindings or free
    // definition-site names. It can be parsed and checked as ordinary Hew.
    write_file(dir.path(), "expanded.hew", text);
    let check = run_hew_in(dir.path(), &["check", "expanded.hew"]);
    assert!(
        check.status.success(),
        "{}",
        String::from_utf8_lossy(&check.stderr)
    );
    let selected = run_hew_in(dir.path(), &["tool", "expand", "main.hew", "--at", "2:21"]);
    assert!(
        selected.status.success(),
        "{}",
        String::from_utf8_lossy(&selected.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&selected.stdout).trim(), "41 + 1");
    let absent = run_hew_in(dir.path(), &["tool", "expand", "main.hew", "--at", "2:1"]);
    assert!(!absent.status.success());
    assert!(String::from_utf8_lossy(&absent.stderr).contains("no macro expansion"));
}

const TWICE: &str = "macro twice { ($x:expr) => expr { $x + $x } }";
const LOGGED: &str = "macro logged {
    #[($label:literal)] $f:fn => items {
        $f.vis fn $f.name $f.generics ($f.params) $f.ret $f.where {
            println($label);
            $f.body
        }
    }
}";

fn macro_examples(file: &str, examples: &[String]) -> String {
    let mut fences = String::new();
    for code in examples {
        writeln!(fences, "```hew\n{code}\n```").unwrap();
    }
    if Path::new(file).extension().is_some_and(|ext| ext == "hew") {
        let mut doc = String::new();
        for line in fences.lines() {
            writeln!(doc, "/// {line}").unwrap();
        }
        doc.push_str("pub fn example() {}\n");
        doc
    } else {
        fences
    }
}

#[test]
fn doc_macros_expand_in_the_selected_entry_and_its_declarations() {
    require_codegen();
    let examples = [
        format!("{TWICE}\nprintln(twice!(4));\n// Output:\n// 8"),
        format!("{TWICE}\nfn answer() -> i64 {{\n    twice!(21)\n}}\nassert(answer() == 42);"),
        format!("{TWICE}\n#[test] fn other() {{ assert(false); }}\nfn main() {{ println(twice!(3)); }}\n// Output:\n// 6"),
        format!("{LOGGED}\n#[logged(\"answer\")]\nfn answer() -> i64 {{ return 42; }}"),
        format!("{LOGGED}\n#[logged(\"entered\")]\nfn main() {{\n    println(42);\n}}\n// Output:\n// entered\n// 42"),
    ];
    let dir = support::tempdir();
    for file in ["guide.md", "sample.hew"] {
        write_file(dir.path(), file, &macro_examples(file, &examples));
    }
    let output = run_hew_in(
        dir.path(),
        &["test", "--doc", ".", "--format", "json", "-j", "2"],
    );
    let report = support::describe_output(&output);
    assert!(output.status.success(), "{report}");
    assert!(report.contains("\"passed\":10"), "{report}");
}

#[test]
fn doc_macro_errors_name_the_authored_line() {
    require_codegen();
    let examples = [
        format!("{TWICE}\nprintln(twice!());"),
        format!("{TWICE}\nfn answer() -> i64 {{\n    twice!()\n}}"),
        format!("{TWICE}\nfn main() {{\n    println(twice!());\n}}"),
        format!("{LOGGED}\n#[logged()]\nfn answer() {{}}"),
        format!("{LOGGED}\n#[logged()]\nfn main() {{}}"),
    ];
    let dir = support::tempdir();
    for file in ["guide.md", "sample.hew"] {
        let source = macro_examples(file, &examples);
        write_file(dir.path(), file, &source);
        let output = run_hew_in(
            dir.path(),
            &["test", "--doc", file, "--format", "json", "-j", "2"],
        );
        let report = support::describe_output(&output);
        assert!(!output.status.success(), "{report}");
        assert!(report.contains("\"failed\":5"), "{report}");
        for (index, line) in source.lines().enumerate() {
            if line.contains("twice!()") || line.contains("#[logged()]") {
                assert!(
                    report.contains(&format!("{file}:{}:", index + 1)),
                    "{report}"
                );
            }
        }
    }
}

#[test]
fn doc_macro_compile_fail_keeps_its_entry_until_expansion_reports_the_error() {
    require_codegen();
    // Exercise the diagnostic page's compile_fail program as a runnable
    // example so the runner has to discover it and report its failure.
    let page = include_str!("../../../../docs/diagnostics/E_MACRO_BAD_PROJECTION.md");
    let (_, example) = page.split_once("```hew,compile_fail\n").unwrap();
    let (code, _) = example.split_once("```").unwrap();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "guide.md",
        &format!("More text\n\n```hew\n{code}```\n"),
    );
    let output = run_hew_in(
        dir.path(),
        &["test", "--doc", "guide.md", "--format", "json"],
    );
    let report = support::describe_output(&output);
    assert!(!output.status.success(), "{report}");
    for detail in [
        "guide.md::doc(module)#1",
        "E_MACRO_BAD_PROJECTION",
        "guide.md:7:",
    ] {
        assert!(report.contains(detail), "{report}");
    }
}

#[test]
fn doc_output_mismatch_names_the_fence() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "guide.md",
        "```hew\nprintln(3);\n// Output:\n// 4\n```\n",
    );
    let output = run_hew_in(
        dir.path(),
        &["test", "--doc", "guide.md", "--format", "json"],
    );
    assert!(!output.status.success());
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("guide.md::doc(module)#1"), "{events}");
    assert!(events.contains("doc output differs"), "{events}");
}

#[test]
fn doc_no_run_still_rejects_a_type_error() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "guide.md",
        "```hew,no_run\nlet count: i64 = \"wrong\";\n```\n",
    );
    let output = run_hew_in(
        dir.path(),
        &["test", "--doc", "guide.md", "--format", "json"],
    );
    assert!(!output.status.success());
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("guide.md::doc(module)#1"), "{events}");
    assert!(events.contains("\"ok\":false"), "{events}");
}

#[test]
fn doc_main_preserves_the_entry_exit_contract() {
    require_codegen();
    for (source, succeeds, error) in [
        ("fn main() fails string { println(\"ready\"); }", true, None),
        (
            "fn main() fails string { return error \"documented failure\"; }",
            false,
            Some("documented failure"),
        ),
        (
            "fn main() -> Result<(), string> { .Err(\"explicit failure\") }",
            false,
            Some("explicit failure"),
        ),
        ("fn main() -> i64 { 7 }", false, None),
    ] {
        let dir = support::tempdir();
        write_file(dir.path(), "guide.md", &format!("```hew\n{source}\n```\n"));
        let output = run_hew_in(
            dir.path(),
            &["test", "--doc", "guide.md", "--format", "json"],
        );
        assert_eq!(output.status.success(), succeeds, "{source}: {output:?}");
        if let Some(error) = error {
            assert!(
                String::from_utf8_lossy(&output.stdout).contains(error),
                "{output:?}"
            );
        }
    }
}

#[test]
fn doc_no_run_compiles_host_operations_without_running_them() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "guide.md",
        "```hew,no_run\nimport std.fs;\nlet _ = fs.read(\"missing-file\");\n```\n",
    );
    let output = run_hew_in(
        dir.path(),
        &["test", "--doc", "guide.md", "--format", "json"],
    );
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("\"passed\":1"), "{events}");
}

#[test]
fn doc_fence_selects_generated_entry_after_existing_test() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "module.hew",
        "#[test]\nfn earlier() { println(\"earlier test\"); }\n\n/// Example.\n/// ```hew\n/// println(\"doc fence\");\n/// // Output:\n/// // doc fence\n/// ```\npub fn example() {}\n",
    );
    let output = run_hew_in(
        dir.path(),
        &[
            "test",
            "--doc",
            "module.hew::doc(example)#1",
            "--format",
            "json",
        ],
    );
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("module.hew::doc(example)#1"), "{events}");
    assert!(events.contains("\"output\":\"doc fence\\n\""), "{events}");
    assert!(!events.contains("earlier test"), "{events}");
}

#[test]
fn doc_imports_keep_source_items_in_scope() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "module.hew",
        "#[test]\nfn ordinary() { println(\"ordinary\"); }\n/// Example.\n/// ```hew\n/// import std.math;\n/// println(math.abs(-value()));\n/// // Output:\n/// // 7\n/// ```\npub fn value() -> i64 { 7 }\n",
    );
    write_file(
        dir.path(),
        "guide.md",
        "```hew\nimport std.math;\nprintln(math.abs(-7 as i64));\n// Output:\n// 7\n```\n",
    );
    let output = run_hew_in(dir.path(), &["test", "--doc", ".", "--format", "json"]);
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("module.hew::doc(value)#1"), "{events}");
    assert!(events.contains("guide.md::doc(module)#1"), "{events}");
    assert!(events.contains("module.hew::ordinary"), "{events}");
    assert!(events.contains("\"passed\":3"), "{events}");
}

#[test]
fn doc_directory_peer_uses_its_canonical_module() {
    require_codegen();
    let root = repo_root();
    let source = root.join("std/net/http/codec/request.hew");
    let output = run_hew_in(
        root,
        &[
            "test",
            "--doc",
            source.to_str().unwrap(),
            "--format",
            "json",
        ],
    );
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("request.hew::doc(module)#1"), "{events}");
    assert!(events.contains("\"passed\":1"), "{events}");
}

#[test]
fn doc_declarations_compile_and_can_be_called_in_the_same_fence() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "guide.md",
        "```hew\nfn grade(n: i64) -> string { if n >= 90 { \"A\" } else { \"B\" } }\n```\n```hew\nenum Level { High; Low; }\nfn grade(n: i64) -> string { if n >= 90 { \"A\" } else { \"B\" } }\nprintln(grade(92));\n// Output:\n// A\n```\n",
    );
    let output = run_hew_in(
        dir.path(),
        &["test", "--doc", "guide.md", "--format", "json"],
    );
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("\"passed\":2"), "{events}");
}

#[test]
fn captured_test_output_preserves_stdout_before_fault_stderr() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "capture_test.hew",
        "#[test]\nfn writes_then_fails() { println(\"stdout marker\"); panic(\"stderr marker\"); }\n",
    );
    let output = run_hew_in(
        dir.path(),
        &["test", "capture_test.hew", "--format", "json"],
    );
    assert!(!output.status.success());
    let finished = String::from_utf8_lossy(&output.stdout)
        .lines()
        .filter_map(|line| serde_json::from_str::<serde_json::Value>(line).ok())
        .find(|event| event["event"] == "test_finished")
        .expect("test_finished event");
    let captured = finished["output"].as_str().expect("captured output");
    let stdout = captured.find("stdout marker").expect("stdout");
    let stderr = captured.find("stderr marker").expect("stderr");
    assert!(stdout < stderr, "{captured}");
}

#[test]
fn doc_output_compares_stdout_without_log_stderr() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "guide.md",
        "```hew\nimport std.log;\nprintln(\"wanted\");\nlog.error(\"stderr only\");\n// Output:\n// wanted\n```\n",
    );
    let output = run_hew_in(
        dir.path(),
        &["test", "--doc", "guide.md", "--format", "json"],
    );
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("\"output\":\"wanted\\n\""), "{events}");
}

#[test]
fn should_panic_matches_checked_trap_and_fragment() {
    require_codegen();
    let output = run_suite(
        &[(
            "fault_test.hew",
            "#[test]\n#[should_panic(\"IndexOutOfBounds\")]\nfn bounds() {\n    let values: Vec<i64> = [1, 2];\n    println(values[7]);\n}\n#[test]\n#[should_panic(\"known fragment\")]\nfn panic_with_text() { panic(\"known fragment present\"); }\n",
        )],
        &["--format", "json"],
    );
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let events = String::from_utf8_lossy(&output.stdout);
    assert!(events.contains("\"passed\":2"), "{events}");
}

#[test]
fn absolute_selectors_distinguish_same_named_tests_across_roots() {
    require_codegen();
    let dir = support::tempdir();
    for root in ["first", "second"] {
        write_file(
            dir.path(),
            &format!("{root}/cart_test.hew"),
            "#[test]\nfn totals() { assert(true); }\n",
        );
    }
    let first = format!(
        "{}::totals",
        hew_compile::display_path(
            &dir.path()
                .join("first/cart_test.hew")
                .canonicalize()
                .expect("first test path")
        )
    );
    let second = format!(
        "{}::totals",
        hew_compile::display_path(
            &dir.path()
                .join("second/cart_test.hew")
                .canonicalize()
                .expect("second test path")
        )
    );
    let output = run_hew_in(
        &dir.path().join("first"),
        &["test", &first, &second, "--format", "json"],
    );
    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let mut selectors = String::from_utf8_lossy(&output.stdout)
        .lines()
        .filter_map(|line| serde_json::from_str::<serde_json::Value>(line).ok())
        .filter(|event| event["event"] == "test_finished")
        .filter_map(|event| event["selector"].as_str().map(str::to_owned))
        .collect::<Vec<_>>();
    assert_eq!(selectors.len(), 2);
    selectors.sort();
    let mut expected = [first, second];
    expected.sort();
    assert_eq!(selectors, expected);
}

#[test]
fn package_native_ffi_is_built_and_linked() {
    require_codegen();

    let dir = support::tempdir();
    for (path, contents) in [
        (
            "hew.toml",
            include_str!("../fixtures/test_ffi_package/hew.toml"),
        ),
        (
            "Cargo.toml",
            include_str!("../fixtures/test_ffi_package/Cargo.toml"),
        ),
        (
            "src/lib.rs",
            include_str!("../fixtures/test_ffi_package/src/lib.rs"),
        ),
        (
            "ffi_test.hew",
            include_str!("../fixtures/test_ffi_package/ffi_test.hew"),
        ),
    ] {
        write_file(dir.path(), path, contents);
    }

    let output = Command::new(hew_binary())
        .args(["test", "ffi_test.hew", "--color=never", "--jobs", "1"])
        .env("CARGO_TARGET_DIR", dir.path().join("target"))
        .current_dir(dir.path())
        .output()
        .expect("run package FFI test");

    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "native_ffi_is_linked", "ok"));
    assert!(stdout.contains("1 passed, 0 failed, 0 ignored"));
    let artifacts = dir
        .path()
        .join("target")
        .join(hew_pkg::native::embedded_rustc_identity().host)
        .join("release-lib");
    let archive = if cfg!(target_os = "windows") {
        artifacts.join("hew_test_ffi_package.lib")
    } else {
        artifacts.join("libhew_test_ffi_package.a")
    };
    assert!(
        archive.is_file(),
        "declared native library was not built at {}",
        archive.display()
    );
}

#[test]
fn passing_suite_exits_zero() {
    require_codegen();

    let output = run_suite(
        &[(
            "passing_test.hew",
            "#[test]\nfn passes() {\n    assert(true);\n}\n",
        )],
        &["--color=never"],
    );

    assert!(output.status.success());
    assert!(
        output.stderr.is_empty(),
        "stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "passes", "ok"));
    assert!(stdout.contains("1 passed, 0 failed, 0 ignored"));
}

/// Selected test declarations retain their direct helper calls.
#[test]
fn selected_unit_test_calls_its_helper() {
    require_codegen();

    let dir = support::tempdir();
    write_file(
        dir.path(),
        "sir_unit_test.hew",
        "fn helper() {}\n\n#[test]\nfn unit_test() {\n    helper();\n}\n",
    );
    let mut command = Command::new(hew_binary());
    command
        .args(["test", ".", "--color=never", "--jobs", "1"])
        // Integration builds may place the compiler in an SSD target directory
        // outside the checkout, where its dev-layout stdlib discovery cannot
        // infer this source tree from a temporary test project.
        .env("HEW_STD", repo_root().join("std"))
        .current_dir(dir.path());
    let output = support::run_bounded_command(command, "run strict SIR unit test wrapper");

    assert!(
        output.status.success(),
        "strict SIR test wrapper must compile and execute successfully:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        has_test_line(&stdout, "unit_test", "ok"),
        "stdout: {stdout}"
    );
    assert!(
        stdout.contains("1 passed, 0 failed, 0 ignored"),
        "stdout: {stdout}"
    );
}

#[test]
fn project_test_imports_source_module_from_project_root() {
    require_codegen();

    let project = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/test_project_root_fixture");
    let output = run_hew_in(&project, &["test", ".", "--color=never"]);

    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "imports_source_module", "ok"));
    assert!(stdout.contains("1 passed, 0 failed, 0 ignored"));
}

#[test]
fn project_test_fixture_check_uses_enclosing_manifest_for_source_imports() {
    require_codegen();

    let project = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/test_project_root_fixture");
    let output = run_hew_in(&project, &["check", "tests/project_root_test.hew"]);

    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn relative_string_import_resolves_from_test_file() {
    require_codegen();

    let output = run_suite(
        &[
            ("support.hew", "pub fn expected() -> i64 { 42 }\n"),
            (
                "relative_test.hew",
                "import \"support.hew\";\n\n#[test]\nfn imports_relative_file() {\n    assert(expected() == 42);\n}\n",
            ),
        ],
        &["--color=never"],
    );

    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(has_test_line(
        &String::from_utf8_lossy(&output.stdout),
        "imports_relative_file",
        "ok"
    ));
}

#[test]
fn failing_suite_exits_non_zero() {
    require_codegen();

    let output = run_suite(
        &[(
            "failing_test.hew",
            "#[test]\nfn fails() {\n    panic(\"expected failure\");\n}\n",
        )],
        &["--color=never"],
    );

    assert!(!output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "fails", "FAIL"));
    assert!(stdout.contains("expected failure"));
}

#[test]
fn trace_of_a_failing_test_records_its_actor_steps() {
    require_codegen();

    let source = "actor Counter {\n\
                  \x20   var total: i64 = 0;\n\
                  \x20   receive fn add(n: i64) { total += n; }\n\
                  \x20   receive fn get() -> i64 { total }\n\
                  }\n\
                  fn total_of(c: Counter) -> i64 {\n\
                  \x20   match c.get() {\n\
                  \x20       .Ok(n) => n,\n\
                  \x20       .Err(_) => panic(\"get failed\"),\n\
                  \x20   }\n\
                  }\n\
                  #[test]\nfn counts_wrongly() {\n\
                  \x20   let c = spawn Counter;\n\
                  \x20   let _ = c.add(2);\n\
                  \x20   let _ = c.add(3);\n\
                  \x20   assert(total_of(c) == 6);\n\
                  }\n\
                  #[test]\nfn counts() {\n\
                  \x20   let c = spawn Counter;\n\
                  \x20   let _ = c.add(1);\n\
                  \x20   assert(total_of(c) == 1);\n\
                  }\n";
    let dir = support::tempdir();
    write_file(dir.path(), "counter_test.hew", source);
    let output = run_hew_in(
        dir.path(),
        &[
            "test",
            ".",
            "--color=never",
            "--jobs",
            "1",
            "--trace",
            "traces",
        ],
    );
    assert!(!output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "counts", "ok"), "{stdout}");
    assert!(has_test_line(&stdout, "counts_wrongly", "FAIL"), "{stdout}");

    // Only the failing run keeps a trace.
    let traces: Vec<_> = std::fs::read_dir(dir.path().join("traces"))
        .expect("read trace directory")
        .map(|entry| entry.expect("read trace entry").path())
        .collect();
    assert_eq!(traces.len(), 1, "{traces:?}\n{stdout}");
    let trace: serde_json::Value =
        serde_json::from_slice(&std::fs::read(&traces[0]).expect("read trace")).unwrap();
    assert_eq!(trace["schema_version"], "hew.sandbox.trace.v0");
    assert_eq!(trace["result"], "panic");
    let events = trace["events"].as_array().expect("trace events");
    let steps = |name: &str| {
        events
            .iter()
            .filter(|event| event["type"] == "step.committed" && event["message"] == name)
            .count()
    };
    // One spawn; two `add` sends and one `get` ask, each dispatched once.
    assert_eq!(steps("spawn"), 1, "{events:#?}");
    assert_eq!(steps("send"), 3, "{events:#?}");
    assert_eq!(steps("begin"), 3, "{events:#?}");
    assert_eq!(steps("end"), 3, "{events:#?}");
    let failure = events
        .iter()
        .find(|event| event["type"] == "runtime.failure")
        .expect("trace records the failure");
    assert_eq!(failure["failure"]["kind"], "panic");
    assert_eq!(failure["failure"]["assertion"]["left"], "5");
    assert_eq!(events.last().unwrap()["type"], "trace.ended");
}

#[test]
fn test_processes_get_isolated_scratch_and_keep_failed_run() {
    require_codegen();

    let project = support::tempdir();
    let pool = project.path().join("scratch-pool");
    std::fs::create_dir(&pool).expect("create test scratch pool");
    write_file(
        project.path(),
        "scratch_test.hew",
        "import std.fs;\nimport std.os;\n\
         #[test]\nfn passes() { assert(os.temp_dir() != \"\"); }\n\
         #[test]\nfn fails_without_writing() { panic(\"nothing to keep\"); }\n\
         #[test]\nfn fails() {\n    let dir = os.temp_dir();\n    fs.write(f\"{dir}/left.txt\", \"left\").expect(\"write\");\n    panic(dir);\n}\n",
    );
    let output = Command::new(hew_binary())
        .args(["test", "scratch_test.hew", "--color=never", "--jobs", "1"])
        .env("HEW_STD", repo_root().join("std"))
        .env("TMPDIR", &pool)
        .env("TMP", &pool)
        .env("TEMP", &pool)
        .current_dir(project.path())
        .output()
        .expect("run isolated scratch test");
    assert!(!output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "passes", "ok"), "{stdout}");
    assert!(has_test_line(&stdout, "fails", "FAIL"), "{stdout}");
    let kept = stdout
        .split_once("test scratch: ")
        .and_then(|(_, rest)| rest.lines().next())
        .map(Path::new)
        .expect("failed test reports its scratch directory");
    assert!(kept.starts_with(&pool), "{stdout}");
    assert!(
        kept.join("left.txt").is_file(),
        "failed test scratch must remain inspectable"
    );
    assert!(
        stdout
            .lines()
            .any(|line| line.starts_with("  at ") && line.contains("scratch_test.hew:11:")),
        "{stdout}"
    );
    assert_eq!(
        stdout.matches("nothing to keep").count(),
        1,
        "a failure is shown once: {stdout}"
    );
    let retained: Vec<_> = std::fs::read_dir(&pool)
        .expect("read test scratch pool")
        .map(|entry| entry.expect("read scratch entry").path())
        .filter(|path| {
            path.file_name()
                .is_some_and(|name| name.to_string_lossy().starts_with("hew_test_run_"))
        })
        .collect();
    assert_eq!(
        retained.len(),
        1,
        "scratch is kept only when a failed test wrote to it"
    );
}

#[test]
fn mixed_suite_reports_each_test_and_exits_non_zero() {
    require_codegen();

    let output = run_suite(
        &[
            (
                "alpha_test.hew",
                "#[test]\nfn alpha() {\n    assert(true);\n}\n",
            ),
            (
                "nested/beta_test.hew",
                "#[test]\nfn beta() {\n    panic(\"boom\");\n}\n",
            ),
        ],
        &["--color=never"],
    );

    assert!(!output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "alpha", "ok"));
    assert!(has_test_line(&stdout, "beta", "FAIL"));
    assert!(stdout.contains("1 passed, 1 failed, 0 ignored"));
}

#[test]
fn parallel_suite_reports_in_discovery_order() {
    require_codegen();

    let output = run_suite(
        &[(
            "ordered_test.hew",
            "#[test]\nfn slow_first() {\n    sleep(100ms);\n}\n\n#[test]\nfn fast_second() {\n    assert(true);\n}\n",
        )],
        &["--color=never", "--jobs", "2"],
    );

    assert!(output.status.success());
    assert!(
        output.stderr.is_empty(),
        "stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    let first = stdout.find("::slow_first").unwrap();
    let second = stdout.find("::fast_second").unwrap();
    assert!(first < second, "stdout: {stdout}");
}

#[test]
fn parallel_csv_test_compilation_uses_compiler_stack_budget() {
    require_codegen();

    // Compiling this standard-library consumer exhausts the platform-default
    // stack used by a scoped test worker, while the same compiler pipeline is
    // healthy on the explicit compiler stack used by `hew-main`.
    let workspace_root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("hew-cli should have a workspace parent");
    let output = run_hew_in(
        workspace_root,
        &[
            "test",
            "tests/hew/csv_test.hew",
            "--color=never",
            "--jobs",
            "2",
            "--filter",
            "test_parse_get_by_name",
        ],
    );

    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stdout.contains("::test_parse_get_by_name"),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stdout.contains("::test_parse_get_by_name_missing_column_returns_empty"),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    assert!(
        stdout.contains("passed,") || stdout.contains("failed,"),
        "runner must render a complete result instead of aborting\nstdout: {stdout}\nstderr: {stderr}"
    );
    assert!(stderr.is_empty(), "stderr: {stderr}");
}

#[test]
fn serial_tests_do_not_overlap() {
    require_codegen();

    let port = hew_testutil::port::reserve_loopback_port();
    let source = format!(
        "import std.net;\n\n\
         fn hold_port() {{\n\
             match net.listen(\"127.0.0.1:{port}\") {{\n\
                 .Ok(listener) => {{\n\
                     sleep(200ms);\n\
                     listener.close();\n\
                 }}\n\
                 .Err(_) => panic(\"serial tests overlapped\"),\n\
             }}\n\
         }}\n\n\
         #[test]\n#[serial]\n#[real_time]\nfn serial_one() {{ hold_port(); }}\n\n\
         #[test]\n#[serial]\n#[real_time]\nfn serial_two() {{ hold_port(); }}\n"
    );

    let output = run_suite(
        &[("serial_test.hew", source.as_str())],
        &["--color=never", "--jobs", "2"],
    );

    assert!(
        output.status.success(),
        "stdout: {}\nstderr: {}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn zero_jobs_is_rejected() {
    let output = run_suite(
        &[("ignored_test.hew", "#[test]\n#[ignore]\nfn ignored() {}\n")],
        &["--jobs", "0"],
    );

    assert_eq!(output.status.code(), Some(2));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("invalid value '0'"), "stderr: {stderr}");
}

#[test]
fn ignored_test_is_skipped_and_counted() {
    require_codegen();

    let output = run_suite(
        &[(
            "ignored_test.hew",
            "#[test]\n#[ignore]\nfn skipped() {\n    panic(\"ignored tests should not run\");\n}\n",
        )],
        &["--color=never"],
    );

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "skipped", "skip"));
    assert!(stdout.contains("0 passed, 0 failed, 1 ignored"));
}

#[test]
fn include_ignored_flag_runs_skipped_tests() {
    require_codegen();

    let output = run_suite(
        &[(
            "ignored_test.hew",
            "#[test]\n#[ignore]\nfn skipped() {\n    panic(\"ignored test ran\");\n}\n",
        )],
        &["--color=never", "--include-ignored"],
    );

    assert!(!output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "skipped", "FAIL"));
    assert!(stdout.contains("ignored test ran"));
    assert!(stdout.contains("0 passed, 1 failed, 0 ignored"));
}

#[test]
fn filter_narrows_to_matching_tests() {
    require_codegen();

    let output = run_suite(
        &[
            (
                "alpha_test.hew",
                "#[test]\nfn keeps_me() {\n    assert(true);\n}\n",
            ),
            (
                "beta_test.hew",
                "#[test]\nfn skip_me() {\n    panic(\"filtered test should not run\");\n}\n",
            ),
        ],
        &["--color=never", "--filter", "keeps"],
    );

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("hew test (1 test)"));
    assert!(has_test_line(&stdout, "keeps_me", "ok"));
    assert!(!stdout.contains("skip_me"));
    assert!(stdout.contains("1 passed, 0 failed, 0 ignored"));
}

#[test]
fn list_reports_stable_relative_identities_without_compiling() {
    let output = run_suite(
        &[
            (
                "alpha_test.hew",
                "#[test]\nfn alpha() {\n    assert(true);\n}\n",
            ),
            (
                "nested/beta_test.hew",
                "#[test]\nfn beta() {\n    assert(true);\n}\n",
            ),
        ],
        &["--list"],
    );

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(
        stdout.lines().collect::<Vec<_>>(),
        ["alpha_test.hew::alpha", "nested/beta_test.hew::beta"]
    );
}

#[test]
fn hash_partition_inventories_are_disjoint_and_cover_the_full_list() {
    let dir = support::tempdir();
    let mut source = String::new();
    for index in 0..20 {
        writeln!(
            source,
            "#[test]\nfn case_{index}() {{\n    assert(true);\n}}"
        )
        .unwrap();
    }
    write_file(dir.path(), "partition_test.hew", &source);

    let full = run_hew_in(dir.path(), &["test", ".", "--list"]);
    assert!(full.status.success());
    let full: std::collections::BTreeSet<_> = String::from_utf8(full.stdout)
        .unwrap()
        .lines()
        .map(str::to_owned)
        .collect();

    let mut union = std::collections::BTreeSet::new();
    for shard in 1..=4 {
        let partition = format!("hash:{shard}/4");
        let output = run_hew_in(
            dir.path(),
            &["test", ".", "--list", "--partition", &partition],
        );
        assert!(output.status.success());
        for identity in String::from_utf8(output.stdout).unwrap().lines() {
            assert!(
                union.insert(identity.to_owned()),
                "duplicate partition identity: {identity}"
            );
        }
    }
    assert_eq!(union, full);
}

#[test]
fn malformed_hash_partition_is_rejected() {
    let output = run_suite(
        &[(
            "partition_test.hew",
            "#[test]\nfn alpha() {\n    assert(true);\n}\n",
        )],
        &["--list", "--partition", "hash:0/4"],
    );

    assert_eq!(output.status.code(), Some(2));
    assert!(String::from_utf8_lossy(&output.stderr).contains("1 <= SHARD <= TOTAL"));
}

#[test]
fn should_panic_test_passes_when_it_panics() {
    require_codegen();

    let output = run_suite(
        &[(
            "should_panic_test.hew",
            "#[test]\n#[should_panic]\nfn expected_panic() {\n    panic(\"boom\");\n}\n",
        )],
        &["--color=never"],
    );

    assert!(output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "expected_panic", "ok"));
    assert!(stdout.contains("1 passed, 0 failed, 0 ignored"));
}

#[test]
fn should_panic_test_fails_when_it_does_not_panic() {
    require_codegen();

    let output = run_suite(
        &[(
            "should_panic_test.hew",
            "#[test]\n#[should_panic]\nfn expected_panic() {\n    assert(true);\n}\n",
        )],
        &["--color=never"],
    );

    assert!(!output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "expected_panic", "FAIL"));
    assert!(stdout.contains("expected a Hew fault, but test completed successfully"));
    assert!(stdout.contains("0 passed, 1 failed, 0 ignored"));
}

#[test]
fn should_panic_rejects_an_explicit_nonzero_exit() {
    require_codegen();

    let output = run_suite(
        &[(
            "should_panic_exit_test.hew",
            "#[test]\n#[should_panic]\nfn exits() {\n    exit(7);\n}\n",
        )],
        &["--color=never"],
    );

    assert_eq!(output.status.code(), Some(1));
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "exits", "FAIL"), "{stdout}");
    assert!(
        stdout.contains("expected a Hew fault, got another failure"),
        "{stdout}"
    );
}

#[test]
fn failed_assertion_reports_its_source_site() {
    require_codegen();

    let output = run_suite(
        &[(
            "assert_site_test.hew",
            "#[test]\nfn fails() {\n    assert(1 == 2);\n}\n",
        )],
        &["--color=never"],
    );

    assert_eq!(output.status.code(), Some(1));
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("assert_site_test.hew:3:"), "{stdout}");
}

#[test]
fn should_panic_rejects_a_mismatched_checked_trap_with_its_site() {
    require_codegen();

    let output = run_suite(
        &[(
            "trap_site_test.hew",
            "#[test]\n#[should_panic(\"DivideByZero\")]\nfn traps() {\n    let values = [1, 2];\n    var index = 3;\n    let _ = values[index];\n}\n",
        )],
        &["--color=never"],
    );

    assert_eq!(output.status.code(), Some(1));
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains("expected fault containing \"DivideByZero\""),
        "{stdout}"
    );
    assert!(stdout.contains("IndexOutOfBounds"), "{stdout}");
    assert!(stdout.contains("trap_site_test.hew:6:"), "{stdout}");
}

#[test]
fn no_test_files_in_directory_exits_non_zero() {
    let dir = support::tempdir();
    write_file(dir.path(), "notes/readme.txt", "not a Hew test\n");

    let output = Command::new(hew_binary())
        .arg("test")
        .arg(".")
        .arg("--color=never")
        .current_dir(dir.path())
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(1));
    assert!(
        output.stdout.is_empty(),
        "stdout: {}",
        String::from_utf8_lossy(&output.stdout)
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("No test files found."), "stderr: {stderr}");
}

#[test]
fn no_test_files_allow_empty_exits_zero() {
    let dir = support::tempdir();
    write_file(dir.path(), "notes/readme.txt", "not a Hew test\n");

    let output = Command::new(hew_binary())
        .arg("test")
        .arg(".")
        .arg("--color=never")
        .arg("--allow-empty")
        .current_dir(dir.path())
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(0));
    assert!(
        output.stdout.is_empty(),
        "stdout: {}",
        String::from_utf8_lossy(&output.stdout)
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("No test files found."), "stderr: {stderr}");
}

#[test]
fn test_zero_functions_exits_nonzero() {
    let output = run_suite(
        &[("helpers_test.hew", "fn helper() -> i64 {\n    42\n}\n")],
        &["--color=never"],
    );

    assert_eq!(output.status.code(), Some(1));
    assert!(
        output.stdout.is_empty(),
        "stdout: {}",
        String::from_utf8_lossy(&output.stdout)
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("No test functions found."),
        "stderr: {stderr}"
    );
}

#[test]
fn test_zero_functions_allow_empty_exits_zero() {
    let output = run_suite(
        &[("helpers_test.hew", "fn helper() -> i64 {\n    42\n}\n")],
        &["--color=never", "--allow-empty"],
    );

    assert_eq!(output.status.code(), Some(0));
    assert!(
        output.stdout.is_empty(),
        "stdout: {}",
        String::from_utf8_lossy(&output.stdout)
    );

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("No test functions found."),
        "stderr: {stderr}"
    );
}

#[test]
fn multi_path_invocation_aggregates_results() {
    require_codegen();

    let dir = support::tempdir();
    write_file(
        dir.path(),
        "suite_a/alpha_test.hew",
        "#[test]\nfn alpha() {\n    assert(true);\n}\n",
    );
    write_file(
        dir.path(),
        "suite_b/beta_test.hew",
        "#[test]\nfn beta() {\n    assert(true);\n}\n",
    );

    let output = Command::new(hew_binary())
        .arg("test")
        .arg("suite_a")
        .arg("suite_b")
        .arg("--color=never")
        .current_dir(dir.path())
        .output()
        .unwrap();

    assert!(output.status.success());
    assert_eq!(output.status.code(), Some(0));

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("hew test (2 tests)"), "stdout: {stdout}");
    assert!(has_test_line(&stdout, "alpha", "ok"), "stdout: {stdout}");
    assert!(has_test_line(&stdout, "beta", "ok"), "stdout: {stdout}");
    assert!(
        stdout.contains("2 passed, 0 failed, 0 ignored"),
        "stdout: {stdout}"
    );
}

#[test]
fn test_runner_relative_path_invocation_discovers_same_tests_as_absolute_path() {
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "suite/relative_discovery_test.hew",
        "#[test]\n#[ignore]\nfn before_import() {\n    assert(true);\n}\n\nimport std.math;\n\n#[test]\n#[ignore]\nfn after_import() {\n    assert(true);\n}\n",
    );
    let absolute_path = dir.path().join("suite").join("relative_discovery_test.hew");

    let relative = Command::new(hew_binary())
        .arg("test")
        .arg("suite/relative_discovery_test.hew")
        .arg("--color=never")
        .current_dir(dir.path())
        .output()
        .unwrap();
    let absolute = Command::new(hew_binary())
        .arg("test")
        .arg(&absolute_path)
        .arg("--color=never")
        .current_dir(dir.path())
        .output()
        .unwrap();

    assert!(relative.status.success());
    assert!(absolute.status.success());
    let relative_stdout = String::from_utf8_lossy(&relative.stdout);
    let absolute_stdout = String::from_utf8_lossy(&absolute.stdout);
    assert!(
        relative_stdout.contains("hew test (2 tests)"),
        "stdout: {relative_stdout}"
    );
    assert!(
        absolute_stdout.contains("hew test (2 tests)"),
        "stdout: {absolute_stdout}"
    );
    assert!(has_test_line(&relative_stdout, "before_import", "skip"));
    assert!(has_test_line(&relative_stdout, "after_import", "skip"));
    assert_eq!(relative_stdout, absolute_stdout);
}

#[test]
fn parse_errors_fail_the_suite() {
    let output = run_suite(
        &[(
            "broken_test.hew",
            "#[test]\nfn broken( {\n    assert(true);\n}\n",
        )],
        &["--color=never"],
    );

    assert!(!output.status.success());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("expected"));
}

#[test]
fn timeout_exit_code_is_non_zero() {
    require_codegen();

    let output = run_suite(
        &[(
            "timeout_test.hew",
            "#[test]\nfn forever() {\n    loop {\n        println(\"spin\");\n    }\n}\n",
        )],
        &["--color=never", "--timeout", "1"],
    );

    assert!(!output.status.success());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "forever", "FAIL"));
    assert!(stdout.contains("test timed out after 1s"));
}

#[test]
fn missing_path_is_a_usage_error() {
    let dir = support::tempdir();
    let output = Command::new(hew_binary())
        .arg("test")
        .arg(dir.path().join("missing"))
        .arg("--color=never")
        .output()
        .unwrap();

    assert_eq!(output.status.code(), Some(2));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("path not found"));
}

#[test]
fn junit_passing_suite_emits_xml_on_stdout() {
    require_codegen();

    let output = run_suite(
        &[(
            "passing_junit_test.hew",
            "#[test]\nfn ok() {\n    assert(true);\n}\n",
        )],
        &["--format", "junit"],
    );

    assert!(
        output.status.success(),
        "stdout: {}",
        String::from_utf8_lossy(&output.stdout)
    );
    assert_eq!(output.status.code(), Some(0));
    assert!(
        output.stderr.is_empty(),
        "stderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.starts_with("<?xml version=\"1.0\" encoding=\"UTF-8\"?>"),
        "stdout: {stdout}"
    );
    assert!(stdout.contains("<testsuites"), "stdout: {stdout}");
    assert!(stdout.contains("<testsuite"), "stdout: {stdout}");
    assert!(
        stdout.contains(r#"<testcase name="ok""#),
        "stdout: {stdout}"
    );
    assert!(stdout.contains("</testsuites>"), "stdout: {stdout}");
}

#[test]
fn junit_failing_suite_emits_failure_element_and_exits_one() {
    require_codegen();

    let output = run_suite(
        &[(
            "failing_junit_test.hew",
            "#[test]\nfn bad() {\n    panic(\"boom\");\n}\n",
        )],
        &["--format", "junit"],
    );

    assert!(!output.status.success());
    assert_eq!(output.status.code(), Some(1));

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.starts_with("<?xml version=\"1.0\" encoding=\"UTF-8\"?>"),
        "stdout: {stdout}"
    );
    assert!(
        stdout.contains(r#"<testcase name="bad""#),
        "stdout: {stdout}"
    );
    assert!(
        stdout.contains(r#"<failure type="panic" message="#),
        "stdout: {stdout}"
    );
    assert!(stdout.contains("boom"), "stdout: {stdout}");

    let dir = support::tempdir();
    let report = dir.path().join("failure.xml");
    std::fs::write(&report, &output.stdout).unwrap();
    let parsed = Command::new(std::env::var_os("PYTHON").unwrap_or_else(|| "python3".into()))
        .arg(repo_root().join("scripts/lib/hew_junit.py"))
        .args(["--runner-exit", "1"])
        .arg(&report)
        .output()
        .expect("run the compiled-test JUnit consumer");
    assert!(
        parsed.status.success(),
        "{}",
        String::from_utf8_lossy(&parsed.stderr)
    );
    let outcomes = String::from_utf8_lossy(&parsed.stdout);
    assert!(outcomes.contains("::bad\tpanic"), "{outcomes}");
    assert!(outcomes.contains("__SUMMARY__\t1\t1\t0"), "{outcomes}");
}

#[test]
fn junit_ignored_suite_emits_skipped_element() {
    require_codegen();

    let output = run_suite(
        &[(
            "ignored_junit_test.hew",
            "#[test]\n#[ignore]\nfn skip_me() {\n    assert(false);\n}\n",
        )],
        &["--format", "junit"],
    );

    assert!(
        output.status.success(),
        "stdout: {}",
        String::from_utf8_lossy(&output.stdout)
    );
    assert_eq!(output.status.code(), Some(0));

    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        stdout.contains(r#"<testcase name="skip_me""#),
        "stdout: {stdout}"
    );
    assert!(stdout.contains("<skipped/>"), "stdout: {stdout}");
}

#[test]
fn filter_with_no_matching_tests_reports_empty_selection() {
    require_codegen();

    let output = run_suite(
        &[(
            "filter_target_test.hew",
            "#[test]\nfn alpha() {\n    assert(true);\n}\n",
        )],
        &["--color=never", "--filter", "this_pattern_matches_nothing"],
    );

    assert_eq!(output.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&output.stderr)
        .contains("No tests matched the requested selection."));
}

#[test]
fn empty_rerun_emits_one_json_summary() {
    let dir = support::tempdir();
    write_file(dir.path(), ".hew/test-runs/last.json", "[]");
    for from_env in [false, true] {
        let mut command = Command::new(hew_binary());
        command
            .current_dir(dir.path())
            .args(["test", "--rerun-failed"]);
        if from_env {
            command.env("HEW_FORMAT", "json");
        } else {
            command.env_remove("HEW_FORMAT").args(["--format", "json"]);
        }
        let output = command.output().unwrap();
        assert!(
            output.status.success(),
            "{}",
            support::describe_output(&output)
        );
        let summary: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
        assert_eq!(
            summary,
            serde_json::json!({
                "event": "run_finished", "passed": 0, "failed": 0, "ignored": 0
            })
        );
    }
}

#[test]
fn module_tests_share_private_items_and_keep_their_files() {
    require_codegen();
    let directory = support::tempdir();
    let root = directory.path().join("sample workspace");
    write_file(
        &root,
        "hew.toml",
        "[workspace]\nmembers = [\"app\", \"util\"]\n",
    );
    for name in ["app", "util"] {
        write_file(
            &root,
            &format!("{name}/hew.toml"),
            &format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
        );
    }
    write_file(
        &root,
        "util/util.hew",
        "#[test] fn independent() { assert(true); }\n",
    );
    write_file(
        &root,
        "app/app.hew",
        "import app.parts.depot;\n#[test] fn library() { assert(depot.total(2) == 7); }\n",
    );
    write_file(&root, "app/parts/depot/depot.hew",
        "/// ```hew\n/// assert(base(3) == 9);\n/// ```\npub fn total(n: i64) -> i64 { base(n) + 1 }\n#[test] fn direct() { assert(base(2) == 6); }\n");
    write_file(&root, "app/parts/depot/rates.hew",
        "type Rate { n: i64; }\nactor Scale { receive fn triple(n: i64) -> i64 { base(n) } }\nfn base(n: i64) -> i64 { n * 3 }\n");
    write_file(&root, "app/parts/depot/order.hew",
        "#[test] fn order() {\n    let rate = Rate { n: 4 };\n    let scale = spawn Scale;\n    assert(scale.triple(rate.n).expect(\"reply\") == 12);\n}\n");
    write_file(
        &root,
        "app/parts/depot/public_test.hew",
        "#[test] fn companion() { assert(total(1) == 4); }\n",
    );
    let run = |args: &[&str]| {
        let output = run_hew_in(&root, args);
        support::assert_success(&output, "module tests");
        String::from_utf8(output.stdout).unwrap()
    };
    let report = run(&[
        "test",
        "--workspace",
        "--coverage",
        "--doc",
        "--format",
        "junit",
    ]);
    for (file, name) in [
        ("app/app.hew", "library"),
        ("app/parts/depot/depot.hew", "direct"),
        ("app/parts/depot/order.hew", "order"),
        ("app/parts/depot/public_test.hew", "companion"),
        ("util/util.hew", "independent"),
    ] {
        assert!(
            report.contains(&format!(r#"name="{name}" classname="{file}""#)),
            "{report}"
        );
    }
    assert!(
        report.contains("app/parts/depot/depot.hew::doc(total)#1"),
        "{report}"
    );
    let lcov = std::fs::read_to_string(root.join(".hew/coverage/lcov.info"))
        .unwrap()
        .replace('\\', "/");
    for (file, line) in [("rates.hew", 3), ("order.hew", 4), ("depot.hew", 2)] {
        let record = lcov
            .split("end_of_record")
            .find(|r| r.contains(&format!("/depot/{file}\n")))
            .expect("coverage for the declaring file");
        assert!(
            record.lines().any(|row| row
                .strip_prefix(&format!("DA:{line},"))
                .is_some_and(|hits| hits.parse::<u64>().unwrap() > 0)),
            "{lcov}"
        );
    }
    let selected = run(&["test", "app/parts/depot/order.hew", "--jobs", "1"]);
    assert!(has_test_line(&selected, "order", "ok"), "{selected}");
    assert!(!selected.contains("::direct"), "{selected}");
}

#[test]
fn module_tests_at_equal_spans_dispatch_and_rerun_by_file() {
    require_codegen();
    let dir = support::tempdir();
    let root = dir.path();
    write_file(
        root,
        "hew.toml",
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    );
    write_file(
        root,
        "pair/pair.hew",
        "#[test] fn left() { assert(1 == 1); }\n",
    );
    write_file(
        root,
        "pair/other.hew",
        "#[test] fn peer() { assert(1 == 2); }\n",
    );
    let list = |args: &[&str]| {
        let output = run_hew_in(root, args);
        support::assert_success(&output, "list tests");
        String::from_utf8(output.stdout)
            .unwrap()
            .lines()
            .map(str::to_owned)
            .collect::<Vec<_>>()
    };
    let tests = list(&["test", "--list"]);
    assert_eq!(tests, ["pair/other.hew::peer", "pair/pair.hew::left"]);
    let mut shards = Vec::new();
    for shard in ["hash:1/2", "hash:2/2"] {
        shards.extend(list(&[
            "test",
            "--list",
            "--partition",
            shard,
            "--allow-empty",
        ]));
    }
    shards.sort();
    assert_eq!(shards, tests);
    let filtered = run_hew_in(root, &["test", "pair", "--filter", "left"]);
    support::assert_success(&filtered, "select the passing peer");
    let both = run_hew_in(root, &["test", "pair"]);
    let report = support::describe_output(&both);
    assert!(
        !both.status.success() && has_test_line(&report, "left", "ok"),
        "{report}"
    );
    assert!(
        has_test_line(&report, "peer", "FAIL") && report.contains("other.hew:1:"),
        "{report}"
    );
    let rerun = run_hew_in(root, &["test", "--rerun-failed"]);
    let report = support::describe_output(&rerun);
    assert!(
        !rerun.status.success() && has_test_line(&report, "peer", "FAIL"),
        "{report}"
    );
    assert!(!report.contains("::left"), "{report}");
}

#[test]
fn module_test_name_collisions_report_both_declarations() {
    require_codegen();
    let output = run_suite(
        &[
            (
                "hew.toml",
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
            ),
            ("pair/pair.hew", "#[test] fn same() {}\n"),
            ("pair/peer.hew", "\n\n#[test] fn same() {}\n"),
        ],
        &[],
    );
    let report = support::describe_output(&output);
    assert!(!output.status.success(), "{report}");
    for detail in ["E_DUPLICATE_DEFINITION", "pair.hew:1:", "peer.hew:3:"] {
        assert!(report.contains(detail), "{report}");
    }
    assert!(!report.contains("E_TEST_SIGNATURE"), "{report}");
}

#[test]
fn module_doc_failure_reruns_at_the_authored_line() {
    require_codegen();
    let dir = support::tempdir();
    let root = dir.path();
    write_file(
        root,
        "hew.toml",
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    );
    write_file(root, "pair/pair.hew", "fn hidden() -> i64 { 2 }\n");
    write_file(
        root,
        "pair/example.hew",
        "/// Example\n/// ```hew\n/// assert(hidden() == 1);\n/// ```\npub fn sample() {}\n",
    );
    for flag in ["--doc", "--rerun-failed"] {
        let output = run_hew_in(root, &["test", flag, "--format", "junit"]);
        let report = support::describe_output(&output);
        assert!(!output.status.success(), "{report}");
        assert!(
            report.contains("pair/example.hew::doc(sample)#1"),
            "{report}"
        );
        assert!(report.contains("example.hew:3:"), "{report}");
    }
}

#[test]
fn doc_fence_imports_its_package_outside_the_working_directory() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "greet/hew.toml",
        "[package]\nname = \"acme.greet\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    );
    write_file(
        dir.path(),
        "greet/greet.hew",
        "//! ```hew\n//! import acme.greet;\n//! fn main() { println(greet.hello(\"Hew\")); }\n//! // Output:\n//! // hello, Hew\n//! ```\npub fn hello(name: string) -> string { f\"hello, {name}\" }\n",
    );
    let output = run_hew_in(
        dir.path(),
        &["test", "--doc", "greet/greet.hew", "--format", "json"],
    );
    let report = support::describe_output(&output);
    assert!(output.status.success(), "{report}");
    assert!(report.contains("\"passed\":1"), "{report}");
}

#[test]
fn package_library_tests_run_from_a_path_outside_the_package() {
    require_codegen();
    let dir = support::tempdir();
    write_file(
        dir.path(),
        "port rates/hew.toml",
        "[package]\nname = \"rates\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    );
    write_file(
        dir.path(),
        "port rates/rates.hew",
        "fn toll(n: i64) -> i64 { n * 5 }\n#[test]\nfn crossing() { assert(toll(2) == 10); }\n",
    );
    let output = run_hew_in(dir.path(), &["test", "port rates/rates.hew"]);
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(has_test_line(&stdout, "crossing", "ok"), "{stdout}");
}

#[test]
fn module_peers_keep_their_lines_in_failures_and_coverage() {
    require_codegen();
    let dir = support::tempdir();
    for (file, contents) in [
        ("hew.toml", "[package]\nname = \"app\"\nversion = \"0.1.0\"\n"),
        (
            "depot/depot.hew",
            "fn base(n: i64) -> i64 { n * 3 }\n#[test] fn entry() { assert(base(1) == 3); }\n",
        ),
        (
            "depot/rates.hew",
            "\n\n#[test] fn peer() {\n    assert(base(2) == 5);\n}\n\n/// ```hew\n/// assert(base(1) == 4);\n/// ```\nfn documented() {}\n",
        ),
    ] {
        write_file(dir.path(), file, contents);
    }
    let lines = |args: &[&str], line: u32| {
        let output = run_hew_in(dir.path(), args);
        let report = support::describe_output(&output).replace('\\', "/");
        assert_eq!(output.status.code(), Some(1), "{report}");
        assert!(
            report.contains(&format!("depot/rates.hew:{line}:")),
            "{report}"
        );
        let coverage = std::fs::read_to_string(dir.path().join(".hew/coverage/lcov.info")).unwrap();
        let (_, peer) = coverage.split_once("rates.hew\n").unwrap();
        assert!(peer.contains(&format!("DA:{line},1\n")), "{coverage}");
    };
    lines(&["test", "--coverage"], 4);
    lines(&["test", "--doc", "--coverage"], 8);
}
