//! End-to-end tests for diagnostic source routing.
//!
//! These tests run the `hew check` subcommand (which does not require the
//! native codegen infrastructure) and assert that type errors originating in
//! non-root module bodies name the correct source file in their rendered
//! output rather than the root compilation unit.
//!
//! The tests create temporary multi-file fixtures on disk, invoke the `hew`
//! binary, and inspect the captured stderr.

use crate::support;

use std::process::Command;
use support::{hew_binary, strip_ansi};

/// Write a set of `(filename, content)` pairs into a temporary directory and
/// return the directory handle (kept alive for the duration of the test).
fn write_fixture(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = support::tempdir();
    for (name, content) in files {
        std::fs::write(dir.path().join(name), content).expect("cannot write fixture file");
    }
    dir
}

// ── rendered-output tests ────────────────────────────────────────────────────

/// A hyphenated package import in a named source file must preserve the file
/// attribution and the underscore-normalized package suggestion in rendered
/// `hew check` output.
#[test]
fn hyphenated_import_rendered_with_filename_and_underscore_suggestion() {
    let fixture = write_fixture(&[("hyphenated_import.hew", "import config-telemetry.types;\n")]);
    let source_path = fixture.path().join("hyphenated_import.hew");

    let output = Command::new(hew_binary())
        .args(["check", source_path.to_str().unwrap()])
        .current_dir(fixture.path())
        .output()
        .expect("hew binary must run");

    assert!(
        !output.status.success(),
        "hew check must reject a hyphenated package import"
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        stderr.contains("hyphenated_import.hew:"),
        "rendered diagnostic must name the source file; got:\n{stderr}"
    );
    assert!(
        stderr.contains("set `name = \"config_telemetry\"`")
            && stderr.contains("import `config_telemetry`"),
        "rendered diagnostic must carry the underscore suggestion; got:\n{stderr}"
    );
}

/// A type error in `dep.hew` must be rendered with `dep.hew` as the filename
/// header (not the root `main.hew`), and the underline must point at source
/// text from `dep.hew`.
///
/// Regression guard for the full CLI rendering path:
/// checker → `source_module` tag → `typecheck_program` routing →
/// `render_diagnostic_with_raw_notes` → stderr.
#[test]
fn non_root_module_error_rendered_with_correct_filename() {
    let fixture = write_fixture(&[
        ("main.hew", "import \"dep.hew\";\n\nfn main() {}\n"),
        // dep.hew: the return type says i64 but the body returns `true` (bool).
        // The underline should point at `true` inside dep.hew.
        ("dep.hew", "pub fn mistyped() -> i64 { true }\n"),
    ]);

    let main_path = fixture.path().join("main.hew");

    let output = Command::new(hew_binary())
        .args(["check", main_path.to_str().unwrap()])
        .current_dir(fixture.path())
        .output()
        .expect("hew binary must run");

    assert!(
        !output.status.success(),
        "hew check must exit non-zero when dep.hew has a type error"
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    // The error header must name dep.hew, not main.hew.
    assert!(
        stderr.contains("dep.hew:"),
        "stderr must contain 'dep.hew:' but got:\n{stderr}"
    );
    assert!(
        !stderr.contains("main.hew:"),
        "stderr must NOT contain 'main.hew:' for a dep-only error; got:\n{stderr}"
    );

    // The underlined source text must come from dep.hew (contains `true`).
    assert!(
        stderr.contains("true"),
        "rendered source underline must show dep.hew content ('true'); got:\n{stderr}"
    );
}

/// A duplicate function definition in `dep.hew` (registration-phase error)
/// must name `dep.hew` in the rendered output for the dep-level error.
///
/// Note: importing a duplicate may also produce a secondary error at the
/// import site in `main.hew`; the key invariant is that the *first*
/// duplicate-definition error (the one about `dep.dup`) is attributed to
/// `dep.hew`, not `main.hew`.
///
/// Regression guard for `collect_functions` → slice-tag → CLI rendering path.
#[test]
fn registration_phase_error_rendered_with_correct_filename() {
    let fixture = write_fixture(&[
        ("main.hew", "import \"dep.hew\";\n\nfn main() {}\n"),
        // dep.hew has two identical function names — duplicate_definition emitted
        // during collect_functions (registration phase, before body check).
        (
            "dep.hew",
            "pub fn dup() -> i64 { 1 }\npub fn dup() -> i64 { 2 }\n",
        ),
    ]);

    let main_path = fixture.path().join("main.hew");

    let output = Command::new(hew_binary())
        .args(["check", main_path.to_str().unwrap()])
        .current_dir(fixture.path())
        .output()
        .expect("hew binary must run");

    assert!(
        !output.status.success(),
        "hew check must exit non-zero when dep.hew has a duplicate definition"
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    // The dep-level duplicate error must be attributed to dep.hew.
    // (A secondary import-collision error may legitimately mention main.hew,
    // but the primary `dep.dup` error must point at dep.hew.)
    assert!(
        stderr.contains("dep.hew:"),
        "registration-phase stderr must contain 'dep.hew:' but got:\n{stderr}"
    );

    // Verify the dep.hew line specifically mentions the dup function name.
    let has_dep_dup_error = stderr
        .lines()
        .any(|line| line.contains("dep.hew:") && (line.contains("dup") || line.contains("error:")));
    assert!(
        has_dep_dup_error,
        "a 'dep.hew:' error line about the duplicate must appear; got:\n{stderr}"
    );
}

// ── warning source-routing e2e tests ────────────────────────────────────────

/// An unused-variable warning in `dep.hew` must be rendered with `dep.hew` as
/// the filename header, not `main.hew`.
///
/// The warning is attributed via the `source_module` tag set when `dep.hew` is
/// body-checked: `emit_scope_warnings` copies `self.current_module` into each
/// warning, then `typecheck_program` routes the warning to the dep source file
/// using `type_diagnostic_to_frontend`.
///
/// This test guards the full CLI warning rendering path end-to-end.
#[test]
fn non_root_unused_variable_warning_rendered_with_dep_filename() {
    let fixture = write_fixture(&[
        ("main.hew", "import \"dep.hew\";\n\nfn main() {}\n"),
        // dep.hew: `x` is bound but never used — triggers UnusedVariable warning.
        ("dep.hew", "pub fn helper() -> i64 { let x = 42; 100 }\n"),
    ]);

    let main_path = fixture.path().join("main.hew");

    let output = Command::new(hew_binary())
        .args(["check", main_path.to_str().unwrap()])
        .current_dir(fixture.path())
        .output()
        .expect("hew binary must run");

    // Warnings do not cause a non-zero exit code — hew check exits 0.
    assert!(
        output.status.success(),
        "hew check must exit zero when dep.hew has only a warning; got stderr:\n{}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    // The warning header must name dep.hew, not main.hew.
    assert!(
        stderr.contains("dep.hew:"),
        "unused-variable warning stderr must contain 'dep.hew:' but got:\n{stderr}"
    );
    // Only check that no *diagnostic* line is attributed to main.hew.
    // The success line "{path}/main.hew: OK" is expected and must not be matched.
    let main_is_diagnostic = stderr.lines().any(|line| {
        line.contains("main.hew:") && (line.contains("warning:") || line.contains("error:"))
    });
    assert!(
        !main_is_diagnostic,
        "unused-variable warning must NOT be attributed to main.hew as a diagnostic; got:\n{stderr}"
    );

    // The rendered output must mention the variable name or "warning".
    let mentions_warning = stderr.contains("warning") || stderr.contains("unused");
    assert!(
        mentions_warning,
        "stderr must mention the warning; got:\n{stderr}"
    );
}

/// `hew check --Werror` must fail on the same dep warning that plain
/// `hew check` reports non-fatally.
#[test]
fn non_root_unused_variable_warning_becomes_error_with_werror() {
    let fixture = write_fixture(&[
        ("main.hew", "import \"dep.hew\";\n\nfn main() {}\n"),
        ("dep.hew", "pub fn helper() -> i64 { let x = 42; 100 }\n"),
    ]);

    let main_path = fixture.path().join("main.hew");

    let output = Command::new(hew_binary())
        .args(["check", "--Werror", main_path.to_str().unwrap()])
        .current_dir(fixture.path())
        .output()
        .expect("hew binary must run");

    assert!(
        !output.status.success(),
        "hew check --Werror must exit non-zero when dep.hew has only a warning; got stderr:\n{}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        stderr.contains("dep.hew:"),
        "--Werror warning output must still be attributed to dep.hew; got:\n{stderr}"
    );
    assert!(
        stderr.contains("warning:"),
        "--Werror should still render the original warning; got:\n{stderr}"
    );
    assert!(
        stderr.contains("let x = 42"),
        "--Werror must preserve the imported source line; got:\n{stderr}"
    );
    assert!(
        stderr.lines().any(|line| line
            .split_once('|')
            .is_some_and(|(_, marker)| marker.trim_start().starts_with('^'))),
        "--Werror must preserve the imported-source caret; got:\n{stderr}"
    );
    assert!(
        !stderr.contains(": OK"),
        "--Werror failure must not print the success footer; got:\n{stderr}"
    );
}

/// An unreachable-code warning in `dep.hew` must be rendered with `dep.hew`
/// as the filename header.
///
/// `dep.hew` contains code after a `return` statement; the body checker
/// emits `UnreachableCode` with `source_module` set to the dep module name.
#[test]
fn non_root_unreachable_code_warning_rendered_with_dep_filename() {
    let fixture = write_fixture(&[
        ("main.hew", "import \"dep.hew\";\n\nfn main() {}\n"),
        // dep.hew: literal after `return` is unreachable — triggers UnreachableCode.
        ("dep.hew", "pub fn compute() -> i64 { return 42; 0 }\n"),
    ]);

    let main_path = fixture.path().join("main.hew");

    let output = Command::new(hew_binary())
        .args(["check", main_path.to_str().unwrap()])
        .current_dir(fixture.path())
        .output()
        .expect("hew binary must run");

    // Warnings produce a zero exit code.
    assert!(
        output.status.success(),
        "hew check must exit zero for unreachable-code warning only; got stderr:\n{}",
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    // Warning must name dep.hew.
    assert!(
        stderr.contains("dep.hew:"),
        "unreachable-code warning must mention 'dep.hew:' but got:\n{stderr}"
    );
    // Only check that no *diagnostic* line is attributed to main.hew.
    let main_is_diagnostic = stderr.lines().any(|line| {
        line.contains("main.hew:") && (line.contains("warning:") || line.contains("error:"))
    });
    assert!(
        !main_is_diagnostic,
        "unreachable-code warning must NOT be attributed to main.hew as a diagnostic; got:\n{stderr}"
    );

    let mentions_warning = stderr.contains("warning") || stderr.contains("unreachable");
    assert!(
        mentions_warning,
        "stderr must mention the warning; got:\n{stderr}"
    );
}

// ── E_OWN_CONSUME_BORROWED cross-module safety (#3384) ───────────────────────────

/// The insert invalidates the loan from `get` before the arm's final read of
/// `t`. The refusal and its excerpt belong to the imported module.
#[test]
fn cross_module_ownership_error_renders_in_its_own_file() {
    let fixture = write_fixture(&[
        ("main.hew", "import \"dep.hew\";\n\nfn main() {\n    fill();\n}\n"),
        (
            "dep.hew",
            "#[resource]\ntype Tok {\n    id: i64;\n}\n\nimpl Tok {\n    fn close(consume self) {\n        println(f\"close {self.id}\");\n    }\n}\n\npub fn fill() {\n    var m: HashMap<string, Tok> = HashMap.new();\n    m.insert(\"a\", Tok { id: 1 });\n    match m.get(\"a\") {\n        Option.Some(t) => {\n            m.insert(\"b\", Tok { id: 2 });\n            println(t.id);\n        }\n        Option.None => println(\"none\"),\n    }\n}\n",
        ),
    ]);
    let main_path = fixture.path().join("main.hew");

    let output = Command::new(hew_binary())
        .args(["check", main_path.to_str().unwrap()])
        .current_dir(fixture.path())
        .output()
        .expect("hew binary must run");

    assert!(
        !output.status.success(),
        "expected the element-loan ownership error to reject the program"
    );
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        stderr.contains("dep.hew:17:13: error[E_OWN_CONSUME_BORROWED]:"),
        "expected the refusal at its step in dep.hew; got:\n{stderr}"
    );
    assert!(
        stderr.contains("m.insert(\"b\", Tok { id: 2 });")
            && stderr.lines().any(|line| line
                .split_once('|')
                .is_some_and(|(_, marker)| marker.trim_start().starts_with('^'))),
        "expected dep.hew's mutating step with a caret; got:\n{stderr}"
    );
    assert!(
        !stderr.contains("main.hew:"),
        "nothing may be attributed to the root file; got:\n{stderr}"
    );
}

/// The stop bound borrows the supervisor's config. The record update tries to
/// transfer the non-copyable `run` field from `job`, so the refusal points to
/// the update base in the supervisor's source file.
#[test]
fn ownership_error_in_a_supervisor_names_the_supervisor() {
    let fixture = write_fixture(&[
        ("main.hew", "import lib;\n\nfn main() {\n    lib.run();\n}\n"),
        (
            "lib.hew",
            "type Job {\n    name: string;\n    run: fn[send]() -> string;\n}\n\nactor Worker {\n    let name: string;\n}\n\nfn grace(job: Job) -> duration {\n    1s\n}\n\npub supervisor Crew(job: Job) {\n    child worker: Worker { name: \"worker\" } stop: grace(Job { ..job, name: \"renamed\" });\n}\n\npub fn run() {\n    let job = Job { name: \"made\", run: || -> string { \"answer\" } };\n    let _crew = spawn Crew { job: job };\n}\n",
        ),
    ]);
    let main_path = fixture.path().join("main.hew");

    let output = Command::new(hew_binary())
        .args(["check", main_path.to_str().unwrap()])
        .current_dir(fixture.path())
        .output()
        .expect("hew binary must run");

    assert!(
        !output.status.success(),
        "expected the ownership error to reject the program"
    );
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        stderr.contains("lib.hew:15:65: error[E_OWN_CONSUME_BORROWED]:"),
        "the refusal must point at the borrowed step in lib.hew; got:\n{stderr}"
    );
    assert!(
        stderr.contains("stop: grace(Job { ..job, name: \"renamed\" });")
            && stderr.lines().any(|line| line
                .split_once('|')
                .is_some_and(|(_, marker)| marker.trim_start().starts_with('^'))),
        "expected lib.hew's step with a caret; got:\n{stderr}"
    );
    assert!(
        !stderr.contains("bootstrap") && !stderr.contains("main.hew:"),
        "the refusal must not expose bootstrap symbols or blame main.hew; got:\n{stderr}"
    );
}

#[test]
fn captured_callback_error_points_from_argument_to_imported_body() {
    let fixture = write_fixture(&[
        ("lib.hew", "pub fn wrap(f: fn[clone]() -> i64) -> fn() -> i64 { move || f() + 1 }\n"),
        ("main.hew", "import lib.{wrap};\nfn work() -> i64 { sleep(1ms); 2 }\nfn main() { let g = wrap(work); println(g()); }\n"),
    ]);
    let output = Command::new(hew_binary())
        .args(["check", "main.hew"])
        .current_dir(fixture.path())
        .output()
        .expect("hew check must run");
    assert!(!output.status.success());
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(stderr.contains("main.hew:3:26: error"), "{stderr}");
    assert!(stderr.contains("lib.hew:1:61: note"), "{stderr}");
    assert!(!stderr.contains("write `fn[suspends]`"), "{stderr}");
}
