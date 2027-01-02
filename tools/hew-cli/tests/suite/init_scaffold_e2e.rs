use crate::support;

use std::fs;
use std::process::Command;

use support::{hew_binary, require_codegen};

/// Run `hew` in `dir` with an isolated HOME so a developer's real
/// package-manager config cannot leak defaults into the scaffold.
fn run_hew(dir: &std::path::Path, args: &[&str]) -> std::process::Output {
    Command::new(hew_binary())
        .args(args)
        .current_dir(dir)
        .env("HOME", dir)
        .output()
        .unwrap()
}

/// An empty directory whose name is a valid package name.
fn project_dir(parent: &std::path::Path) -> std::path::PathBuf {
    let dir = parent.join("project");
    fs::create_dir(&dir).unwrap();
    dir
}

/// Run `hew init <name>` in `dir` and return the output.
fn run_init(dir: &std::path::Path, name: &str) -> std::process::Output {
    run_hew(dir, &["init", name])
}

#[test]
fn init_creates_manifest_first_project() {
    let tmp = support::tempdir();
    let out = run_init(tmp.path(), "hello_world");

    assert!(
        out.status.success(),
        "hew init failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );

    let project_dir = tmp.path().join("hello_world");
    assert!(project_dir.exists(), "project directory was not created");
    assert!(
        project_dir.join("main.hew").exists(),
        "main.hew was not created"
    );

    let manifest = fs::read_to_string(project_dir.join("hew.toml")).unwrap();
    assert!(
        manifest.contains("name = \"hello_world\""),
        "hew.toml should carry the project name; got:\n{manifest}"
    );

    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("Created hew.toml"),
        "stdout should announce the manifest; got:\n{stdout}"
    );
}

#[test]
fn init_scaffold_has_no_typed_return_on_main() {
    let tmp = support::tempdir();
    run_init(tmp.path(), "typed_check");

    let src = fs::read_to_string(tmp.path().join("typed_check").join("main.hew")).unwrap();

    // The starter must not declare `-> i32` (or any return type) on main —
    // a bare integer literal defaults to i64 which would cause a type mismatch.
    assert!(
        !src.contains("-> i32"),
        "init scaffold must not use `-> i32` on fn main; got:\n{src}"
    );
    assert!(
        !src.contains("-> i64"),
        "init scaffold must not use `-> i64` on fn main; got:\n{src}"
    );
}

#[test]
fn init_scaffold_passes_hew_check() {
    let tmp = support::tempdir();
    run_init(tmp.path(), "check_test");

    let project_dir = tmp.path().join("check_test");
    let out = run_hew(&project_dir, &["check", "main.hew"]);

    assert!(
        out.status.success(),
        "`hew check main.hew` failed on freshly-generated scaffold:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr),
    );
}

#[test]
fn init_names_the_project_after_the_current_directory() {
    for args in [&["init"][..], &["init", "."]] {
        let tmp = support::tempdir();
        let project_dir = project_dir(tmp.path());
        let out = run_hew(&project_dir, args);

        assert!(
            out.status.success(),
            "hew {args:?} failed: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(project_dir.join("main.hew").exists());
        assert!(project_dir.join("main_test.hew").exists());
        let manifest = fs::read_to_string(project_dir.join("hew.toml")).unwrap();
        assert!(
            manifest.contains("name = \"project\""),
            "hew {args:?} should name the package after its directory; got:\n{manifest}"
        );
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(
            stdout.contains("Next: `hew run`, then `hew test`"),
            "no `cd` is needed here; got:\n{stdout}"
        );
    }
}

#[test]
fn a_name_no_import_can_spell_is_refused_before_anything_is_created() {
    let tmp = support::tempdir();
    for command in ["new", "init"] {
        let out = run_hew(tmp.path(), &[command, "9lives"]);
        assert_eq!(out.status.code(), Some(1));
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(stderr.contains("`9lives`"), "got:\n{stderr}");
        assert!(!tmp.path().join("9lives").exists());
    }
}

#[test]
fn package_name_is_the_directory_name_as_an_import_spells_it() {
    let tmp = support::tempdir();
    let out = run_hew(tmp.path(), &["new", "My-App"]);
    assert!(out.status.success());
    let manifest = fs::read_to_string(tmp.path().join("My-App/hew.toml")).unwrap();
    assert!(manifest.contains("name = \"my_app\""), "got:\n{manifest}");
}

/// Every template's test calls the code beside it and passes.
#[test]
fn scaffolded_tests_pass() {
    require_codegen();
    let tmp = support::tempdir();
    for (name, flag) in [
        ("app", None),
        ("lib", Some("--lib")),
        ("act", Some("--actor")),
    ] {
        let args: Vec<_> = ["new", name].into_iter().chain(flag).collect();
        assert!(run_hew(tmp.path(), &args).status.success());
        let project_dir = tmp.path().join(name);
        let out = run_hew(&project_dir, &["test"]);
        assert!(
            out.status.success()
                && String::from_utf8_lossy(&out.stdout).contains("1 passed, 0 failed"),
            "`hew test` failed on the {name} scaffold:\nstdout: {}\nstderr: {}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr),
        );
        assert!(run_hew(&project_dir, &["fmt", "--check"]).status.success());
    }
}

#[test]
fn init_dot_normalizes_hyphenated_package_name_without_renaming_directory() {
    let tmp = support::tempdir();
    let project_dir = tmp.path().join("config-telemetry");
    fs::create_dir(&project_dir).unwrap();

    let out = run_hew(&project_dir, &["init", "."]);

    assert!(
        out.status.success(),
        "hew init . failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr),
    );
    let manifest = fs::read_to_string(project_dir.join("hew.toml")).unwrap();
    assert!(
        manifest.contains("name = \"config_telemetry\""),
        "hew.toml should use an importable package identifier; got:\n{manifest}"
    );
    assert!(
        project_dir.exists(),
        "hew init must keep the hyphenated directory name"
    );
    assert!(
        !tmp.path().join("config_telemetry").exists(),
        "hew init must not create a renamed sibling directory"
    );
}

#[test]
fn init_refuses_existing_manifest_untouched() {
    let tmp = support::tempdir();
    let dir = project_dir(tmp.path());
    fs::write(dir.join("hew.toml"), "sentinel manifest").unwrap();

    let out = run_hew(&dir, &["init"]);

    assert_eq!(
        out.status.code(),
        Some(1),
        "hew init should exit 1 when hew.toml already exists:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr),
    );

    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("hew.toml already exists"),
        "stderr should name the conflicting manifest; got:\n{stderr}"
    );
    assert_eq!(
        fs::read_to_string(dir.join("hew.toml")).unwrap(),
        "sentinel manifest",
        "hew init must leave the pre-existing hew.toml untouched"
    );
}

#[test]
fn init_preserves_existing_source_files() {
    let tmp = support::tempdir();
    let dir = project_dir(tmp.path());
    fs::write(dir.join("main.hew"), "// existing\n").unwrap();

    let out = run_hew(&dir, &["init"]);

    assert!(
        out.status.success(),
        "hew init should succeed beside an existing main.hew:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr),
    );
    assert_eq!(
        fs::read_to_string(dir.join("main.hew")).unwrap(),
        "// existing\n",
        "hew init must never overwrite an existing source file"
    );
    assert!(
        dir.join("hew.toml").exists(),
        "hew init should still create the manifest beside the preserved source"
    );
    assert!(
        !dir.join("main_test.hew").exists(),
        "the starter test would not match a source file that is not the starter"
    );
}

#[test]
fn init_merges_existing_gitignore() {
    let tmp = support::tempdir();
    let dir = project_dir(tmp.path());
    fs::write(dir.join(".gitignore"), "*.o\n").unwrap();

    let out = run_hew(&dir, &["init"]);

    assert!(
        out.status.success(),
        "hew init failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let gi = fs::read_to_string(dir.join(".gitignore")).unwrap();
    assert!(
        gi.contains("*.o"),
        "existing entries must be kept; got:\n{gi}"
    );
    assert!(
        gi.contains("target/"),
        ".gitignore should gain the build-dir entry; got:\n{gi}"
    );
}

#[test]
fn init_lib_scaffolds_canonical_package_module() {
    let tmp = support::tempdir();
    let out = run_hew(tmp.path(), &["init", "mylib", "--lib"]);

    assert!(
        out.status.success(),
        "hew init --lib failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let project_dir = tmp.path().join("mylib");
    assert!(
        project_dir.join("mylib.hew").exists(),
        "canonical package module mylib.hew was not created"
    );
    assert!(
        !project_dir.join("main.hew").exists(),
        "a library scaffold must not create main.hew"
    );
    let manifest = fs::read_to_string(project_dir.join("hew.toml")).unwrap();
    assert!(
        manifest.contains("main = \"mylib.hew\""),
        "library manifest must name the same canonical module root; got:\n{manifest}"
    );
}

#[test]
fn init_actor_scaffolds_actor_main() {
    let tmp = support::tempdir();
    let out = run_hew(tmp.path(), &["init", "myactor", "--actor"]);

    assert!(
        out.status.success(),
        "hew init --actor failed: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    let src = fs::read_to_string(tmp.path().join("myactor").join("main.hew")).unwrap();
    assert!(
        src.contains("actor Counter"),
        "actor scaffold should contain an actor definition; got:\n{src}"
    );
}

#[test]
fn init_lib_and_actor_conflict_is_rejected() {
    let tmp = support::tempdir();
    let out = run_hew(tmp.path(), &["init", "--lib", "--actor"]);

    assert_eq!(
        out.status.code(),
        Some(2),
        "conflicting template flags should be a usage error:\nstderr: {}",
        String::from_utf8_lossy(&out.stderr),
    );
}

#[test]
fn init_bin_scaffold_runs() {
    require_codegen();
    let tmp = support::tempdir();
    let project_dir = tmp.path().join("bin_runs");
    let init_out = run_hew(tmp.path(), &["init", "bin_runs"]);
    assert!(
        init_out.status.success(),
        "hew init failed: {}",
        String::from_utf8_lossy(&init_out.stderr)
    );

    let run_out = run_hew(&project_dir, &["run", "main.hew"]);
    assert!(
        run_out.status.success(),
        "`hew run` failed on the freshly-generated bin scaffold:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&run_out.stdout),
        String::from_utf8_lossy(&run_out.stderr),
    );
    assert!(
        String::from_utf8_lossy(&run_out.stdout).contains("Hello from bin_runs!"),
        "bin scaffold should print its greeting; got:\n{}",
        String::from_utf8_lossy(&run_out.stdout)
    );
}

#[test]
fn init_lib_scaffold_checks() {
    let tmp = support::tempdir();
    let project_dir = tmp.path().join("lib_checks");
    let init_out = run_hew(tmp.path(), &["init", "lib_checks", "--lib"]);
    assert!(
        init_out.status.success(),
        "hew init --lib failed: {}",
        String::from_utf8_lossy(&init_out.stderr)
    );

    // A library scaffold has no `main` fn, so `hew check` (not `hew run`) is
    // the compile step the CLI's own follow-up hint recommends.
    let check_out = run_hew(&project_dir, &["check", "lib_checks.hew"]);
    assert!(
        check_out.status.success(),
        "`hew check` failed on the freshly-generated lib scaffold:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&check_out.stdout),
        String::from_utf8_lossy(&check_out.stderr),
    );
}

#[test]
fn init_actor_scaffold_runs() {
    require_codegen();
    let tmp = support::tempdir();
    let project_dir = tmp.path().join("actor_runs");
    let init_out = run_hew(tmp.path(), &["init", "actor_runs", "--actor"]);
    assert!(
        init_out.status.success(),
        "hew init --actor failed: {}",
        String::from_utf8_lossy(&init_out.stderr)
    );

    let run_out = run_hew(&project_dir, &["run", "main.hew"]);
    assert!(
        run_out.status.success(),
        "`hew run` failed on the freshly-generated actor scaffold:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&run_out.stdout),
        String::from_utf8_lossy(&run_out.stderr),
    );
    assert_eq!(
        String::from_utf8_lossy(&run_out.stdout).trim(),
        "1\n2\n3",
        "actor scaffold should print each incremented count; got:\n{}",
        String::from_utf8_lossy(&run_out.stdout)
    );
}

/// Negative control: the actor scaffold used to declare its mutable field
/// with `let`, which the type checker rejects because `receive fn increment`
/// reassigns it outside `init`. Prove that regression is caught, not just
/// that the current scaffold happens to compile.
#[test]
fn init_actor_scaffold_with_let_field_fails_to_check() {
    let tmp = support::tempdir();
    let project_dir = tmp.path().join("actor_broken");
    let init_out = run_hew(tmp.path(), &["init", "actor_broken", "--actor"]);
    assert!(
        init_out.status.success(),
        "hew init --actor failed: {}",
        String::from_utf8_lossy(&init_out.stderr)
    );

    let main_path = project_dir.join("main.hew");
    let original = fs::read_to_string(&main_path).unwrap();
    let broken = original.replacen("var count: i64", "let count: i64", 1);
    assert_ne!(
        original, broken,
        "the control must make the field immutable"
    );
    fs::write(&main_path, broken).unwrap();

    let check_out = run_hew(&project_dir, &["check", "main.hew"]);
    assert!(
        !check_out.status.success(),
        "an actor scaffold with an immutable `let count` field must fail to \
         check once `receive fn increment` reassigns it"
    );
    let stderr = String::from_utf8_lossy(&check_out.stderr);
    assert!(
        stderr.contains("immutable"),
        "checker should reject the reassignment as an immutable-field write; got:\n{stderr}"
    );
}

#[test]
fn init_force_flag_is_rejected() {
    let tmp = support::tempdir();
    let out = run_hew(tmp.path(), &["init", "--force"]);

    assert_eq!(
        out.status.code(),
        Some(2),
        "hew init must not accept a destructive --force flag:\nstderr: {}",
        String::from_utf8_lossy(&out.stderr),
    );

    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("--force"),
        "stderr should name the rejected flag; got:\n{stderr}"
    );
}
