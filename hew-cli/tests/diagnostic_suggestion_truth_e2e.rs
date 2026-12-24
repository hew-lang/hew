//! End-to-end regressions for diagnostics whose suggested source must compile.

mod support;

use std::process::Command;

use support::{hew_binary, repo_root, strip_ansi};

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

/// A closure that rebinds a captured payload runs once. The error points at
/// the rebinding, and each way out that it names compiles and can be called
/// twice.
#[test]
fn a_payload_moved_out_of_a_capture_names_the_move_and_the_read() {
    let run = |command: &str, file: &std::path::Path| {
        Command::new(hew_binary())
            .args([command, file.to_str().expect("path must be UTF-8")])
            .current_dir(file.parent().expect("fixture has a directory"))
            .output()
            .expect("hew must run")
    };
    let fixture = repo_root()
        .join("hew-cli/tests/fixtures/diagnostic_suggestions/call_once_payload_moved.hew");
    let source = std::fs::read_to_string(&fixture).expect("read fixture");
    let dir = tempfile::tempdir().expect("temp dir");
    let file = dir.path().join("closure.hew");
    let error = |source: &str| {
        std::fs::write(&file, source).expect("write program");
        let output = run("check", &file);
        assert_eq!(output.status.code(), Some(1));
        strip_ansi(&String::from_utf8_lossy(&output.stderr))
            .replace(&format!("{}/", dir.path().display()), "")
    };
    assert_eq!(
        error(&source),
        "\
closure.hew:21:21: error[E_OWN_USE_AFTER_MOVE]: use of moved value `run`
 21 |     println(run() + run());
    |                     ^^^
closure.hew:16:24: note: the closure moves `lock` out of its capture `slot` here
 16 |             let kept = lock;
    |                        ^^^^
closure.hew:21:13: note: value was consumed here
 21 |     println(run() + run());
    |             ^^^
  = help: the closure takes its capture `slot` of type `Option<Lock>`, so it can be called only \
once; to call it again, read `lock` in place, as in `lock.n`, or pass it to a function that \
borrows it
"
    );

    let cloneable = source.replace(
        "impl Lock {",
        "impl Clone for Lock {\n    fn clone(self) -> Lock {\n        Lock { n: self.n }\n    }\n}\n\nimpl Lock {",
    );
    let stderr = error(&cloneable);
    assert!(
        stderr.contains(
            "read `lock` in place, as in `lock.n`, pass it to a function that borrows it, or copy \
             it with `lock.clone()`"
        ),
        "{stderr}"
    );

    for fixed in [
        source.replace("let kept = lock;\n            kept.n", "lock.n"),
        cloneable.replace("let kept = lock;", "let kept = lock.clone();"),
    ] {
        std::fs::write(&file, fixed).expect("write program");
        let output = run("run", &file);
        let stdout = String::from_utf8_lossy(&output.stdout);
        assert!(
            output.status.success() && stdout.lines().any(|line| line == "14"),
            "{stdout}{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
}
