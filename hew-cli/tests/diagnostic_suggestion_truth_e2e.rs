//! End-to-end regressions for diagnostics whose suggested source must compile.

mod support;

use std::process::Command;

use serde_json::Value;
use support::{
    assert_success, bounded_hew_command, hew_binary, repo_root, require_codegen,
    run_bounded_hew_run, strip_ansi, tempdir,
};

fn check_fixture(name: &str) -> std::process::Output {
    let fixture = repo_root()
        .join("hew-cli/tests/fixtures/diagnostic_suggestions")
        .join(name);
    Command::new(hew_binary())
        .args([
            "check",
            fixture.to_str().expect("fixture path must be UTF-8"),
        ])
        .current_dir(repo_root())
        .output()
        .expect("hew check must run")
}

#[test]
fn contextual_machine_transition_suggestion_compiles() {
    let output = check_fixture("contextual_machine_transition.hew");
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        output.status.success(),
        "contextual machine transition states must compile:\n{stderr}"
    );
    assert!(
        !stderr.contains("E_BARE_VARIANT_EXPR"),
        "contextual transition states must not retain bare-variant warnings:\n{stderr}"
    );
}

#[test]
fn bare_machine_transition_compiles_without_variant_suggestion() {
    let output = check_fixture("bare_machine_transition.hew");
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert!(
        output.status.success(),
        "bare machine transition states must compile:\n{stderr}"
    );
    assert!(
        !stderr.contains("E_BARE_VARIANT_EXPR"),
        "machine state targets must not be treated as bare variants:\n{stderr}"
    );
}

/// Each float-remainder refusal offers one library call; written in place of
/// the refused operator, that call compiles and computes the remainder.
#[test]
fn float_remainder_hint_computes_the_remainder() {
    require_codegen();
    let dir = tempdir();
    let path = dir.path().join("remainder.hew");
    for (ty, body, refused) in [
        ("f64", "x % y", "x % y"),
        ("f32", "x % y", "x % y"),
        ("f64", "var x = a; x %= y; x", "x %= y"),
        ("f32", "var x = a; x %= y; x", "x %= y"),
    ] {
        let param = if body == refused { "x" } else { "a" };
        let source = format!(
            "fn rem({param}: {ty}, y: {ty}) -> {ty} {{ {body} }}\n\
             fn main() {{ println(rem(7.5, 2.0)); println(rem(-7.5, 2.0)); }}\n"
        );
        std::fs::write(&path, &source).expect("write remainder source");
        let output = bounded_hew_command(
            ["check", "--format", "json", "remainder.hew"],
            dir.path(),
            "hew check remainder",
        );
        let diagnostics: Value =
            serde_json::from_slice(&output.stdout).expect("hew check --format json emits JSON");
        let [diagnostic] = diagnostics
            .as_array()
            .expect("a diagnostic array")
            .as_slice()
        else {
            panic!("{ty} `{refused}`: {diagnostics:#}")
        };
        assert_eq!(
            diagnostic["code"], "E_BINARY_OPERAND_TYPES",
            "{diagnostic:#}"
        );
        assert_eq!(
            diagnostic["span"]["start_byte"].as_u64(),
            source
                .find(refused)
                .and_then(|start| u64::try_from(start).ok()),
            "{diagnostic:#}"
        );
        let [help] = diagnostic["help"]
            .as_array()
            .expect("help lines")
            .as_slice()
        else {
            panic!("{ty} `{refused}`: one hint expected: {diagnostic:#}")
        };
        let replacement = help
            .as_str()
            .and_then(|text| text.split('`').nth(1))
            .unwrap_or_else(|| panic!("the hint quotes its replacement: {help}"));
        let fixed = format!(
            "import std.math;\n{}",
            source.replacen(refused, replacement, 1)
        );
        std::fs::write(&path, &fixed).expect("write fixed source");
        let run = run_bounded_hew_run(&path, dir.path());
        assert_success(&run, &fixed);
        assert_eq!(
            String::from_utf8_lossy(&run.stdout),
            "1.5\n-1.5\n",
            "{fixed}"
        );
    }
}
