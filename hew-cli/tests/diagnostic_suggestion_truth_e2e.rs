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

/// `hew check` output for `source`, which the check refuses.
fn refusal(source: &str) -> String {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(dir.path().join("program.hew"), source).expect("write program");
    let output = Command::new(hew_binary())
        .args(["check", "program.hew"])
        .current_dir(dir.path())
        .output()
        .expect("hew check must run");
    assert_eq!(output.status.code(), Some(1));
    strip_ansi(&String::from_utf8_lossy(&output.stderr))
}

const LOCK: &str = "\
#[resource]
type Lock { n: i64; }
impl Lock { fn close(consume self) { println(self.n); } }
impl Eq for Lock { fn eq(self, other: Lock) -> bool { self.n == other.n } }
impl Hash for Lock { fn hash(self) -> i64 { self.n } }
";

/// The refusal names the element with no copy, the operation that needs one,
/// and the bound that would refuse the call at the declaration.
#[test]
fn a_generic_collection_copy_names_the_element_and_the_bound() {
    let program = format!(
        "{LOCK}fn dup<T>(v: Vec<T>) -> Vec<T> {{ v.clone() }}
fn dup_map<K: Hash + Eq>(m: HashMap<K, i64>) -> HashMap<K, i64> {{ m.clone() }}
fn main() {{
    println(dup([Lock {{ n: 1 }}]).len());
    var owners: HashMap<Lock, i64> = {{}};
    owners.insert(Lock {{ n: 2 }}, 1);
    println(dup_map(owners).len());
}}
"
    );
    assert_eq!(
        refusal(&program),
        "\
program.hew:9:13: error[E_TRAIT_BOUND]: in this instantiation `Lock` has no copy, so `Vec.clone` \
in `program.dup` cannot copy the vector's elements
 9 |     println(dup([Lock { n: 1 }]).len());
   |             ^^^^^^^^^^^^^^^^^^^^
program.hew:6:34: note: `Vec.clone` copies the vector's elements here
 6 | fn dup<T>(v: Vec<T>) -> Vec<T> { v.clone() }
   |                                  ^^^^^^^^^
  = help: bound `T: Clone` to accept only types with a copy
program.hew:12:13: error[E_TRAIT_BOUND]: in this instantiation `Lock` has no copy, so \
`HashMap.clone` in `program.dup_map` cannot copy the map's keys
 12 |     println(dup_map(owners).len());
    |             ^^^^^^^^^^^^^^^
program.hew:7:67: note: `HashMap.clone` copies the map's keys here
 7 | fn dup_map<K: Hash + Eq>(m: HashMap<K, i64>) -> HashMap<K, i64> { m.clone() }
   |                                                                   ^^^^^^^^^
  = help: bound `K: Clone` to accept only types with a copy
"
    );
}

/// A closure that takes its capture's payload on every pass of a loop gets the
/// same note and help as a function that takes a local's.
#[test]
fn a_capture_taken_in_a_loop_names_the_earlier_iteration() {
    let program = format!(
        "{LOCK}fn drain(consume held: Option<Lock>) {{
    let run = move || {{
        while let .Some(lock) = held {{
            lock.close();
        }}
    }};
    run();
}}
fn main() {{ drain(.None); }}
"
    );
    assert_eq!(
        refusal(&program),
        "\
program.hew:8:33: error[E_OWN_USE_AFTER_MOVE]: use of moved value `held`
 8 |         while let .Some(lock) = held {
   |                                 ^^^^
program.hew:9:13: note: value was consumed here, in an earlier iteration of the loop
 9 |             lock.close();
   |             ^^^^
  = help: the loop runs again after consuming `held`; leave the loop after the consuming use \
(`break` or `return`), or re-initialize it (`held = ...`) before the next iteration
"
    );
}

/// A lambda actor keeps its captures for the next message. The error names the
/// capture, and the read it suggests compiles and answers every message.
#[test]
fn a_payload_taken_from_a_lambda_actor_names_the_read() {
    let program = format!(
        "{LOCK}fn main() {{
    let held: Option<Lock> = .Some(Lock {{ n: 1 }});
    let adder = actor move |x: i64| -> i64 {{
        match held {{
            .Some(lock) => {{
                let kept = lock;
                kept.n + x
            }}
            .None => x,
        }}
    }};
    println(adder(3).expect(\"first\"));
    println(adder(4).expect(\"second\"));
}}
"
    );
    assert_eq!(
        refusal(&program),
        "\
program.hew:11:28: error[E_USE_AFTER_CONSUME]: actor state `held` is consumed here through `lock` \
and is not re-initialized on every exit
 11 |                 let kept = lock;
    |                            ^^^^
program.hew:7:9: note: actor state outlives the handler that consumed it
 7 |     let held: Option<Lock> = .Some(Lock { n: 1 });
   |         ^^^^
  = help: re-initialize `held` before leaving the body, or finish any fallible arguments before \
moving the field
  = help: read `lock` in place, as in `lock.n`, or pass it to a function that borrows it
"
    );

    let dir = tempfile::tempdir().expect("temp dir");
    let fixed = program.replace("let kept = lock;\n                kept.n", "lock.n");
    std::fs::write(dir.path().join("program.hew"), fixed).expect("write program");
    let output = Command::new(hew_binary())
        .args(["run", "program.hew"])
        .current_dir(dir.path())
        .output()
        .expect("hew must run");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "4\n5\n1\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}
