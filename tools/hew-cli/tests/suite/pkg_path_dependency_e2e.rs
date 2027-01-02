use crate::support;

use std::path::Path;
use std::process::{Command, Output};

use support::{describe_output, hew_binary, repo_root, require_codegen, run_bounded_command};

fn output_text(output: &Output) -> (String, String) {
    (
        String::from_utf8(output.stdout.clone()).expect("stdout is UTF-8"),
        String::from_utf8(output.stderr.clone()).expect("stderr is UTF-8"),
    )
}

fn json_diagnostics(output: &Output) -> Vec<serde_json::Value> {
    serde_json::from_slice(&output.stdout).unwrap_or_else(|error| {
        panic!(
            "stdout must be a JSON diagnostics array: {error}\n{}",
            describe_output(output)
        )
    })
}

fn write_manifest(root: &Path, dependencies: &str) {
    std::fs::write(
        root.join("hew.toml"),
        format!(
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\n[dependencies]\n{dependencies}"
        ),
    )
    .expect("write project manifest");
}

fn run_pkg(home: &Path, project: &Path, args: &[&str]) -> Output {
    Command::new(hew_binary())
        .args(args)
        .current_dir(project)
        .env("HOME", home)
        .env_remove("USERPROFILE")
        .output()
        .expect("run hew package command")
}

#[test]
fn install_checks_the_project_and_the_locked_path_manifest_before_writing() {
    let project = tempfile::tempdir().unwrap();
    let home = tempfile::tempdir().unwrap();
    let root = project.path();
    let lock = root.join("hew.lock");
    let install = |args: &[&str]| run_pkg(home.path(), root, args);
    let refused = |args: &[&str]| {
        let result = install(args);
        assert!(!result.status.success(), "{}", describe_output(&result));
        assert!(
            String::from_utf8_lossy(&result.stderr).contains("E_PKG_COMPILER_RANGE"),
            "{}",
            describe_output(&result)
        );
    };
    std::fs::write(
        root.join("hew.toml"),
        "[package]\nname = \"app\"\nversion = \"1.0.0\"\nhew = \">=9.0\"\n",
    )
    .unwrap();
    refused(&["pkg", "install", "--offline"]);
    assert!(!lock.exists());

    write_manifest(root, "calc = { path = \"calc\", version = \"1\" }\n");
    std::fs::create_dir(root.join("calc")).unwrap();
    let dependency = root.join("calc/hew.toml");
    let manifest = "[package]\nname = \"calc\"\nversion = \"1.0.0\"\n";
    std::fs::write(&dependency, manifest).unwrap();
    std::fs::write(
        root.join("calc/calc.hew"),
        "pub fn answer() -> i64 { 42 }\n",
    )
    .unwrap();
    let result = install(&["pkg", "install", "--offline"]);
    assert!(result.status.success(), "{}", describe_output(&result));
    let before = std::fs::read(&lock).unwrap();
    std::fs::write(&dependency, format!("{manifest}hew = \">=9.0\"\n")).unwrap();
    refused(&["pkg", "install", "--locked"]);
    refused(&["pkg", "install", "--offline"]);
    assert_eq!(std::fs::read(lock).unwrap(), before);
}

#[test]
fn pkg_path_dependency_adds_installs_and_builds() {
    require_codegen();
    let workspace = tempfile::Builder::new()
        .prefix("pkg-path-e2e-")
        .tempdir_in(repo_root())
        .expect("create package workspace");
    let home = workspace.path().join("home");
    let project = workspace.path().join("app");
    let dependency = workspace.path().join("foo");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(&project).unwrap();
    std::fs::create_dir_all(&dependency).unwrap();
    write_manifest(&project, "");
    std::fs::write(
        project.join("main.hew"),
        "import foo;\nfn main() -> i64 { foo.answer() }\n",
    )
    .unwrap();
    std::fs::write(
        dependency.join("hew.toml"),
        "[package]\nname = \"foo\"\nversion = \"1.4.0\"\nedition = \"2026\"\n",
    )
    .unwrap();
    std::fs::write(
        dependency.join("foo.hew"),
        "pub fn answer() -> i64 { 42 }\n",
    )
    .unwrap();

    let add = run_pkg(&home, &project, &["add", "foo", "--path", "../foo"]);
    assert!(
        add.status.success(),
        "hew add --path failed\n{}",
        describe_output(&add)
    );
    let install = run_pkg(&home, &project, &["pkg", "install"]);
    assert!(
        install.status.success(),
        "path install failed\n{}",
        describe_output(&install)
    );
    let lock = std::fs::read_to_string(project.join("hew.lock")).unwrap();
    assert!(lock.contains("source = \"path\""), "{lock}");
    assert!(lock.contains("path = \"../foo\""), "{lock}");

    let mut check = Command::new(hew_binary());
    check
        .arg("check")
        .current_dir(&project)
        .env("HOME", &home)
        .env_remove("USERPROFILE");
    let output = run_bounded_command(check, "hew check path dependency");
    assert!(
        output.status.success(),
        "path dependency check failed\n{}",
        describe_output(&output)
    );

    let mut build = Command::new(hew_binary());
    build
        .arg("build")
        .current_dir(&project)
        .env("HOME", &home)
        .env_remove("USERPROFILE");
    let output = run_bounded_command(build, "hew build path dependency");
    assert!(
        output.status.success(),
        "path dependency build failed\n{}",
        describe_output(&output)
    );
}

#[test]
fn pkg_missing_path_refuses_install() {
    let root = support::tempdir();
    let home = root.path().join("home");
    let project = root.path().join("app");
    std::fs::create_dir_all(&home).unwrap();
    std::fs::create_dir_all(&project).unwrap();
    write_manifest(&project, "missing = { path = \"../missing\" }\n");

    let output = run_pkg(&home, &project, &["pkg", "install"]);
    assert!(
        !output.status.success(),
        "missing path must fail\n{}",
        describe_output(&output)
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("missing"), "{stderr}");
    assert!(
        stderr.contains("../missing") || stderr.contains("/missing"),
        "{stderr}"
    );
}

#[expect(
    clippy::too_many_lines,
    reason = "one linear first-run transcript keeps every command and full-output assertion in user order"
)]
fn assert_init_lib_path_dependency_first_run(package: &str, root_source: &str) {
    let workspace = support::tempdir();
    let home = workspace.path().join("home");
    std::fs::create_dir_all(&home).unwrap();

    let init_lib = run_pkg(&home, workspace.path(), &["init", package, "--lib"]);
    assert!(init_lib.status.success(), "{}", describe_output(&init_lib));
    let (stdout, stderr) = output_text(&init_lib);
    assert!(stdout.contains(package), "{stdout}");
    assert!(stdout.contains("hew.toml"), "{stdout}");
    assert!(stdout.contains(root_source), "{stdout}");
    let next_step = stdout.lines().last().expect("init suggests a next step");
    assert!(next_step.contains(&format!("`cd {package}`")), "{stdout}");
    assert!(next_step.contains("`hew test`"), "{stdout}");
    assert_eq!(stderr, "");

    let library = workspace.path().join(package);
    let manifest = std::fs::read_to_string(library.join("hew.toml")).unwrap();
    assert!(
        manifest.contains(&format!("main = \"{root_source}\"")),
        "manifest/root mismatch:\n{manifest}"
    );
    let library_check = run_pkg(&home, &library, &["check"]);
    assert!(
        library_check.status.success(),
        "{}",
        describe_output(&library_check)
    );
    let (stdout, stderr) = output_text(&library_check);
    assert_eq!(stdout, "");
    assert_eq!(stderr, format!("{root_source}: OK\n"));

    let init_consumer = run_pkg(&home, workspace.path(), &["init", "consumer"]);
    assert!(
        init_consumer.status.success(),
        "{}",
        describe_output(&init_consumer)
    );
    let consumer = workspace.path().join("consumer");
    let module_alias = package.rsplit('.').next().unwrap();
    std::fs::write(
        consumer.join("main.hew"),
        format!("import {package};\n\nfn main() {{ println({module_alias}.add(2, 3)); }}\n"),
    )
    .unwrap();

    let dependency_path = format!("../{package}");
    let add = run_pkg(
        &home,
        &consumer,
        &["add", package, "--path", &dependency_path],
    );
    assert!(add.status.success(), "{}", describe_output(&add));
    assert_eq!(
        output_text(&add),
        (
            format!("Added {package} from {dependency_path} to hew.toml\n"),
            String::new()
        )
    );

    let install = run_pkg(&home, &consumer, &["pkg", "install"]);
    assert!(install.status.success(), "{}", describe_output(&install));
    assert_eq!(
        output_text(&install),
        (
            format!("  linked {package}@0.1.0\nWrote hew.lock\n"),
            String::new()
        )
    );
    let installed = package
        .split('.')
        .fold(consumer.join(".hew/packages"), |path, segment| {
            path.join(segment)
        });
    assert!(
        installed.is_dir(),
        "missing installed package at {}",
        installed.display()
    );
    assert!(installed.join(root_source).is_file());

    let text_check = run_pkg(&home, &consumer, &["check"]);
    assert!(
        text_check.status.success(),
        "{}",
        describe_output(&text_check)
    );
    let (stdout, stderr) = output_text(&text_check);
    assert_eq!(stdout, "");
    assert_eq!(stderr, "main.hew: OK\n");

    let json_check = run_pkg(&home, &consumer, &["check", "--format=json"]);
    assert!(
        json_check.status.success(),
        "{}",
        describe_output(&json_check)
    );
    assert_eq!(
        output_text(&json_check),
        ("[]\n".to_string(), String::new())
    );

    let locked = run_pkg(
        &home,
        &consumer,
        &["pkg", "install", "--locked", "--offline"],
    );
    assert!(locked.status.success(), "{}", describe_output(&locked));
    assert_eq!(
        output_text(&locked),
        (
            format!(
                "  linked {package}@0.1.0\nUsed locked dependency graph\n"
            ),
            format!(
                "Offline mode: using cached packages from {}; the registry will not be contacted.\n",
                home.join(".hew").join("packages").display()
            )
        )
    );

    let reused = run_pkg(&home, &consumer, &["check", "--format=json"]);
    assert!(reused.status.success(), "{}", describe_output(&reused));
    assert_eq!(output_text(&reused), ("[]\n".to_string(), String::new()));
}

#[test]
fn init_lib_path_dependency_first_run_and_locked_offline_reuse() {
    assert_init_lib_path_dependency_first_run("local_dep", "local_dep.hew");
}

#[test]
fn dotted_init_lib_path_dependency_first_run_and_locked_offline_reuse() {
    assert_init_lib_path_dependency_first_run("hew.selfqualtype", "selfqualtype.hew");
}

fn install_invalid_library_root(workspace: &Path, home: &Path) -> std::path::PathBuf {
    let dependency = workspace.join("local_dep");
    let consumer = workspace.join("consumer");
    std::fs::create_dir_all(&dependency).unwrap();
    std::fs::create_dir_all(&consumer).unwrap();
    std::fs::write(
        dependency.join("hew.toml"),
        "[package]\nname = \"local_dep\"\nversion = \"0.1.0\"\nedition = \"2026\"\nmain = \"local_dep.hew\"\n",
    )
    .unwrap();
    // Deliberately use the obsolete scaffold spelling. The package has a
    // manifest and installs successfully, but no canonical import root.
    std::fs::write(
        dependency.join("lib.hew"),
        "pub fn answer() -> i64 { 42 }\n",
    )
    .unwrap();
    write_manifest(&consumer, "");
    std::fs::write(
        consumer.join("main.hew"),
        "import local_dep;\nfn main() {}\n",
    )
    .unwrap();
    let add = run_pkg(
        home,
        &consumer,
        &["add", "local_dep", "--path", "../local_dep"],
    );
    assert!(add.status.success(), "{}", describe_output(&add));
    let install = run_pkg(home, &consumer, &["pkg", "install"]);
    assert!(install.status.success(), "{}", describe_output(&install));
    consumer
}

/// Text and JSON carry the same diagnostic, at the import on the first line.
fn assert_same_import_diagnostic(json: &serde_json::Value, text: &str) {
    let field = |value: &serde_json::Value| value.as_str().expect("a string").to_string();
    let heading = format!(
        "main.hew:1:1: error[{}]: {}\n",
        field(&json["code"]),
        field(&json["message"])
    );
    assert!(text.starts_with(&heading), "{heading}\n{text}");
    let help = format!("  = help: {}", field(&json["help"][0]));
    assert!(text.trim_end().ends_with(&help), "{help}\n{text}");
    assert_eq!(json["file"], "main.hew");
    assert_eq!(json["span"]["start_line"], 1);
}

#[test]
fn missing_canonical_library_root_has_actionable_text_json_parity() {
    let workspace = support::tempdir();
    let home = workspace.path().join("home");
    std::fs::create_dir_all(&home).unwrap();
    let consumer = install_invalid_library_root(workspace.path(), &home);

    let text = run_pkg(&home, &consumer, &["check"]);
    assert_eq!(text.status.code(), Some(1), "{}", describe_output(&text));
    let (text_stdout, text_stderr) = output_text(&text);
    assert_eq!(text_stdout, "");
    assert!(text_stderr.contains("has no canonical root module `local_dep.hew`"));
    assert!(text_stderr.contains("a library package exposes `<package-name>.hew`"));
    assert!(text_stderr.contains("hew init --lib local_dep"));

    let json = run_pkg(&home, &consumer, &["check", "--format=json"]);
    assert_eq!(json.status.code(), Some(1), "{}", describe_output(&json));
    assert_eq!(String::from_utf8(json.stderr.clone()).unwrap(), "");
    let diagnostics = json_diagnostics(&json);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:#?}");
    assert_eq!(diagnostics[0]["code"], "E_PACKAGE_ROOT_MISSING");
    assert_eq!(diagnostics[0]["severity"], "error");
    assert_same_import_diagnostic(&diagnostics[0], &text_stderr);
}

#[test]
fn local_and_installed_package_roots_are_ambiguous_in_text_and_json() {
    let workspace = support::tempdir();
    let home = workspace.path().join("home");
    std::fs::create_dir_all(&home).unwrap();
    let init_lib = run_pkg(&home, workspace.path(), &["init", "local_dep", "--lib"]);
    assert!(init_lib.status.success(), "{}", describe_output(&init_lib));
    let consumer = workspace.path().join("consumer");
    std::fs::create_dir_all(&consumer).unwrap();
    write_manifest(&consumer, "");
    std::fs::write(
        consumer.join("main.hew"),
        "import local_dep;\nfn main() {}\n",
    )
    .unwrap();
    std::fs::write(
        consumer.join("local_dep.hew"),
        "pub fn local_answer() -> i64 { 1 }\n",
    )
    .unwrap();
    let add = run_pkg(
        &home,
        &consumer,
        &["add", "local_dep", "--path", "../local_dep"],
    );
    assert!(add.status.success(), "{}", describe_output(&add));
    let install = run_pkg(&home, &consumer, &["pkg", "install"]);
    assert!(install.status.success(), "{}", describe_output(&install));

    let text = run_pkg(&home, &consumer, &["check"]);
    assert_eq!(text.status.code(), Some(1), "{}", describe_output(&text));
    let (text_stdout, text_stderr) = output_text(&text);
    assert_eq!(text_stdout, "");
    assert!(text_stderr.contains("import `local_dep` is ambiguous"));
    assert!(text_stderr.contains("rename or remove one of them"));

    let json = run_pkg(&home, &consumer, &["check", "--format=json"]);
    assert_eq!(json.status.code(), Some(1), "{}", describe_output(&json));
    assert_eq!(String::from_utf8(json.stderr.clone()).unwrap(), "");
    let diagnostics = json_diagnostics(&json);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:#?}");
    assert_eq!(diagnostics[0]["code"], "E_IMPORT_AMBIGUOUS");
    assert_same_import_diagnostic(&diagnostics[0], &text_stderr);
}

/// A project whose `cards` package sits in its own tree and is declared as
/// a path dependency, as the inherent-method-visibility acceptance case is.
fn in_tree_cards_project(dependency_path: &str) -> tempfile::TempDir {
    let project = support::tempdir();
    let root = project.path();
    write_manifest(
        root,
        &format!("cards = {{ path = \"{dependency_path}\" }}\n"),
    );
    std::fs::write(
        root.join("main.hew"),
        "import cards.model;\nfn main() { println(model.answer()); }\n",
    )
    .unwrap();
    let cards = root.join(dependency_path);
    std::fs::create_dir_all(cards.join("model")).unwrap();
    std::fs::write(
        cards.join("hew.toml"),
        "[package]\nname = \"cards\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    )
    .unwrap();
    std::fs::write(
        cards.join("model/model.hew"),
        "pub fn answer() -> i64 { 42 }\n",
    )
    .unwrap();
    project
}

fn assert_cards_source_intact(root: &Path) {
    assert_eq!(
        std::fs::read_to_string(root.join("cards/model/model.hew")).unwrap(),
        "pub fn answer() -> i64 { 42 }\n"
    );
    assert!(root.join("cards/hew.toml").is_file());
}

#[test]
fn an_in_tree_path_dependency_is_one_package_through_its_link() {
    require_codegen();
    let home = support::tempdir();
    let project = in_tree_cards_project("cards");
    let root = project.path();
    let succeed = |args: &[&str]| {
        let output = run_pkg(home.path(), root, args);
        assert!(output.status.success(), "{}", describe_output(&output));
        output
    };

    let install = succeed(&["pkg", "install"]);
    assert!(
        String::from_utf8_lossy(&install.stdout).contains("linked cards@0.1.0"),
        "{}",
        describe_output(&install)
    );
    succeed(&["check"]);
    let mut run = Command::new(hew_binary());
    run.arg("run")
        .current_dir(root)
        .env("HOME", home.path())
        .env_remove("USERPROFILE");
    let output = run_bounded_command(run, "hew run in-tree path dependency");
    assert!(output.status.success(), "{}", describe_output(&output));
    assert_eq!(String::from_utf8_lossy(&output.stdout), "42\n");

    // Reinstalling, uninstalling and cleaning remove the link only.
    let installed = root.join(".hew/packages/cards");
    succeed(&["pkg", "install"]);
    assert_cards_source_intact(root);
    succeed(&["remove", "cards"]);
    assert!(std::fs::symlink_metadata(&installed).is_err());
    assert_cards_source_intact(root);
    write_manifest(root, "cards = { path = \"cards\" }\n");
    succeed(&["pkg", "install"]);
    succeed(&["clean", "--deps"]);
    assert!(std::fs::symlink_metadata(&installed).is_err());
    assert_cards_source_intact(root);
}

#[test]
fn a_local_module_named_like_an_in_tree_path_dependency_is_ambiguous() {
    let home = support::tempdir();
    let project = in_tree_cards_project("vendor/cards");
    let root = project.path();
    std::fs::create_dir_all(root.join("cards/model")).unwrap();
    std::fs::write(
        root.join("cards/model/model.hew"),
        "pub fn answer() -> i64 { 7 }\n",
    )
    .unwrap();
    let install = run_pkg(home.path(), root, &["pkg", "install"]);
    assert!(install.status.success(), "{}", describe_output(&install));

    let json = run_pkg(home.path(), root, &["check", "--format=json"]);
    assert_eq!(json.status.code(), Some(1), "{}", describe_output(&json));
    let diagnostics = json_diagnostics(&json);
    assert_eq!(diagnostics.len(), 1, "{diagnostics:#?}");
    assert_eq!(diagnostics[0]["code"], "E_IMPORT_AMBIGUOUS");
    assert!(
        diagnostics[0]["message"]
            .as_str()
            .unwrap()
            .contains("import `cards.model` is ambiguous"),
        "{diagnostics:#?}"
    );
}

#[test]
fn a_package_nested_in_a_linked_path_dependency_is_refused() {
    let home = support::tempdir();
    let project = in_tree_cards_project("cards");
    let root = project.path();
    let other = root.join("other");
    std::fs::create_dir_all(&other).unwrap();
    std::fs::write(
        other.join("hew.toml"),
        "[package]\nname = \"cards.model\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    )
    .unwrap();
    std::fs::write(other.join("model.hew"), "pub fn answer() -> i64 { 7 }\n").unwrap();
    write_manifest(
        root,
        "cards = { path = \"cards\" }\n\"cards.model\" = { path = \"other\" }\n",
    );

    // `cards.model` would land in `.hew/packages/cards/model`, which is the
    // `cards` source's own `model` directory.
    let install = run_pkg(home.path(), root, &["pkg", "install"]);
    assert!(!install.status.success(), "{}", describe_output(&install));
    assert!(
        String::from_utf8_lossy(&install.stderr)
            .contains("cannot install cards.model inside cards"),
        "{}",
        describe_output(&install)
    );
    assert_cards_source_intact(root);

    let remove = run_pkg(home.path(), root, &["remove", "cards.model"]);
    assert!(remove.status.success(), "{}", describe_output(&remove));
    assert_cards_source_intact(root);

    // Once `cards` is gone from the manifest, its leftover link no longer
    // stands in the way.
    write_manifest(root, "\"cards.model\" = { path = \"other\" }\n");
    let install = run_pkg(home.path(), root, &["pkg", "install"]);
    assert!(install.status.success(), "{}", describe_output(&install));
    assert_eq!(
        std::fs::canonicalize(root.join(".hew/packages/cards/model")).unwrap(),
        std::fs::canonicalize(&other).unwrap()
    );
    assert_cards_source_intact(root);
    assert_eq!(
        std::fs::read_dir(root.join("cards/model")).unwrap().count(),
        1
    );
}

/// Write a local package `name` at `dir` with `source` as its library root.
fn write_local_package(dir: &Path, name: &str, version: &str, dependencies: &str, source: &str) {
    std::fs::create_dir_all(dir).unwrap();
    std::fs::write(
        dir.join("hew.toml"),
        format!(
            "[package]\nname = \"{name}\"\nversion = \"{version}\"\nedition = \"2026\"\n\n[dependencies]\n{dependencies}"
        ),
    )
    .unwrap();
    std::fs::write(dir.join(format!("{name}.hew")), source).unwrap();
}

fn forwarding_source(dependency: &str) -> String {
    format!("import {dependency};\n\npub fn answer() -> i64 {{ {dependency}.answer() }}\n")
}

fn answer_source(answer: i64) -> String {
    format!("pub fn answer() -> i64 {{ {answer} }}\n")
}

/// The project `app` in `workspace`, which prints the answer of `dependency`.
fn answering_app(workspace: &Path, dependency: &str) -> std::path::PathBuf {
    let app = workspace.join("app");
    std::fs::create_dir_all(&app).unwrap();
    write_manifest(
        &app,
        &format!("{dependency} = {{ path = \"../{dependency}\" }}\n"),
    );
    std::fs::write(
        app.join("main.hew"),
        format!("import {dependency};\n\nfn main() {{ println({dependency}.answer()); }}\n"),
    )
    .unwrap();
    app
}

fn hew_in(home: &Path, project: &Path, args: &[&str]) -> Output {
    let mut command = Command::new(hew_binary());
    command
        .args(args)
        .current_dir(project)
        .env("HOME", home)
        .env_remove("USERPROFILE");
    run_bounded_command(command, format!("hew {}", args.join(" ")))
}

fn assert_runs(home: &Path, project: &Path, args: &[&str], expected: &str) {
    let output = hew_in(home, project, args);
    assert!(output.status.success(), "{}", describe_output(&output));
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        expected,
        "{}",
        describe_output(&output)
    );
}

fn assert_refused_as_stale(home: &Path, project: &Path, args: &[&str]) {
    let output = hew_in(home, project, args);
    assert!(!output.status.success(), "{}", describe_output(&output));
    assert!(
        String::from_utf8_lossy(&output.stderr).contains("locked"),
        "{}",
        describe_output(&output)
    );
}

#[test]
fn a_changed_path_below_a_path_dependency_reaches_the_next_build() {
    require_codegen();
    let workspace = support::tempdir();
    let home = workspace.path().join("home");
    std::fs::create_dir_all(&home).unwrap();
    let app = answering_app(workspace.path(), "foo");
    write_local_package(
        &workspace.path().join("foo"),
        "foo",
        "1.0.0",
        "calc = { path = \"../calc_old\" }\n",
        &forwarding_source("calc"),
    );
    for (dir, answer) in [("calc_old", 1), ("calc_new", 2)] {
        write_local_package(
            &workspace.path().join(dir),
            "calc",
            "1.0.0",
            "",
            &answer_source(answer),
        );
    }
    assert_runs(&home, &app, &["run"], "1\n");

    let foo = workspace.path().join("foo/hew.toml");
    let manifest = std::fs::read_to_string(&foo).unwrap();
    std::fs::write(&foo, manifest.replace("calc_old", "calc_new")).unwrap();
    let lock = std::fs::read(app.join("hew.lock")).unwrap();
    assert_refused_as_stale(&home, &app, &["run", "--locked"]);
    assert_refused_as_stale(&home, &app, &["check", "--locked"]);
    assert_refused_as_stale(&home, &app, &["pkg", "install", "--locked"]);
    assert_eq!(std::fs::read(app.join("hew.lock")).unwrap(), lock);

    assert_runs(&home, &app, &["run"], "2\n");
    assert_runs(&home, &app, &["run", "--locked"], "2\n");
}

#[test]
fn a_change_three_path_packages_down_reaches_the_next_build() {
    require_codegen();
    let workspace = support::tempdir();
    let home = workspace.path().join("home");
    std::fs::create_dir_all(&home).unwrap();
    let app = answering_app(workspace.path(), "alpha");
    write_local_package(
        &workspace.path().join("alpha"),
        "alpha",
        "1.0.0",
        "beta = { path = \"../beta\" }\n",
        &forwarding_source("beta"),
    );
    write_local_package(
        &workspace.path().join("beta"),
        "beta",
        "1.0.0",
        "gamma = { path = \"../gamma\" }\n",
        &forwarding_source("gamma"),
    );
    let gamma = workspace.path().join("gamma");
    write_local_package(&gamma, "gamma", "1.0.0", "", &answer_source(1));
    assert_runs(&home, &app, &["run"], "1\n");

    // A new source in the same package keeps the locked graph.
    std::fs::write(gamma.join("gamma.hew"), answer_source(2)).unwrap();
    assert_runs(&home, &app, &["run", "--locked"], "2\n");

    // Another package under the same name and version does not.
    write_local_package(
        &workspace.path().join("gamma_next"),
        "gamma",
        "1.0.0",
        "",
        &answer_source(3),
    );
    let beta = workspace.path().join("beta/hew.toml");
    let manifest = std::fs::read_to_string(&beta).unwrap();
    std::fs::write(&beta, manifest.replace("../gamma", "../gamma_next")).unwrap();
    assert_refused_as_stale(&home, &app, &["run", "--locked"]);
    assert_runs(&home, &app, &["run"], "3\n");
    assert_runs(&home, &app, &["run", "--locked"], "3\n");
}

#[test]
fn a_locked_check_refuses_a_changed_requirement_below_the_root() {
    let workspace = support::tempdir();
    let home = workspace.path().join("home");
    std::fs::create_dir_all(&home).unwrap();
    let app = answering_app(workspace.path(), "middle");
    let middle = workspace.path().join("middle");
    write_local_package(
        &middle,
        "middle",
        "1.0.0",
        "leaf = { path = \"../leaf\", version = \"^1.0\" }\n",
        &forwarding_source("leaf"),
    );
    write_local_package(
        &workspace.path().join("leaf"),
        "leaf",
        "1.0.0",
        "",
        &answer_source(1),
    );
    let check = hew_in(&home, &app, &["check"]);
    assert!(check.status.success(), "{}", describe_output(&check));

    let manifest = std::fs::read_to_string(middle.join("hew.toml")).unwrap();
    std::fs::write(middle.join("hew.toml"), manifest.replace("^1.0", "^2.0")).unwrap();
    let install = hew_in(&home, &app, &["pkg", "install", "--locked"]);
    let check = hew_in(&home, &app, &["check", "--locked"]);
    assert!(!install.status.success(), "{}", describe_output(&install));
    assert!(!check.status.success(), "{}", describe_output(&check));
    let reason = |output: &Output| {
        String::from_utf8_lossy(&output.stderr)
            .lines()
            .find(|line| line.contains("leaf"))
            .map(str::to_string)
    };
    assert!(reason(&install).is_some(), "{}", describe_output(&install));
    assert_eq!(
        reason(&check),
        reason(&install),
        "{}",
        describe_output(&check)
    );
}

/// `hew` with no registry that answers, so a command that needs the network
/// fails.
fn hew_without_registry(home: &Path, project: &Path, args: &[&str]) -> Output {
    let mut command = Command::new(hew_binary());
    command
        .args(args)
        .current_dir(project)
        .env("HOME", home)
        .env("HEW_REGISTRY", "http://127.0.0.1:9/api/v1")
        .env_remove("USERPROFILE");
    run_bounded_command(command, format!("hew {}", args.join(" ")))
}

fn succeeds_without_registry(home: &Path, project: &Path, args: &[&str]) -> String {
    let output = hew_without_registry(home, project, args);
    assert!(
        output.status.success(),
        "hew {}\n{}",
        args.join(" "),
        describe_output(&output)
    );
    String::from_utf8_lossy(&output.stdout).into_owned()
}

/// Publish `acme.util`, answering 42, to the package cache in `home`, and
/// install it, with `dependencies` besides, into `workspace/app`, whose
/// `main` prints `expression`. Returns the app and its installed copy of
/// `util.hew`, made writable.
fn app_with_local_publication(
    workspace: &Path,
    home: &Path,
    dependencies: &str,
    imports: &str,
    expression: &str,
) -> (std::path::PathBuf, std::path::PathBuf) {
    let util = workspace.join("util");
    std::fs::create_dir_all(&util).unwrap();
    std::fs::write(
        util.join("hew.toml"),
        "[package]\nname = \"acme.util\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\
         description = \"Answers\"\nlicense = \"MIT\"\nauthors = [\"Acme\"]\n",
    )
    .unwrap();
    std::fs::write(util.join("util.hew"), answer_source(42)).unwrap();
    succeeds_without_registry(home, &util, &["pkg", "key", "generate"]);
    succeeds_without_registry(home, &util, &["pkg", "publish", "--local"]);
    let app = workspace.join("app");
    std::fs::create_dir_all(&app).unwrap();
    write_manifest(&app, &format!("\"acme.util\" = \"0.1.0\"\n{dependencies}"));
    std::fs::write(
        app.join("main.hew"),
        format!("import acme.util;\n{imports}\nfn main() {{ println({expression}); }}\n"),
    )
    .unwrap();
    succeeds_without_registry(home, &app, &["pkg", "install", "--offline"]);
    let copy = app.join(".hew/packages/acme/util/util.hew");
    let mut permissions = std::fs::metadata(&copy).unwrap().permissions();
    #[expect(
        clippy::permissions_set_readonly_false,
        reason = "the test edits its own installed copy"
    )]
    permissions.set_readonly(false);
    std::fs::set_permissions(&copy, permissions).unwrap();
    (app, copy)
}

/// A registry package builds from the copy in `.hew/packages`: the package
/// cache may be cleared, or the project moved, after the install. `--locked`
/// holds that copy to the checksum in `hew.lock`.
#[test]
fn locked_registry_packages_build_from_their_installed_copies() {
    require_codegen();
    let workspace = support::tempdir();
    let home = workspace.path().join("home");
    std::fs::create_dir_all(&home).unwrap();
    let (app, copy) = app_with_local_publication(workspace.path(), &home, "", "", "util.answer()");
    let succeeds = |args: &[&str]| succeeds_without_registry(&home, &app, args);

    // An edited copy is installed again from the lock.
    std::fs::write(&copy, answer_source(7)).unwrap();
    assert_eq!(succeeds(&["run", "--locked"]), "42\n");
    std::fs::write(&copy, answer_source(7)).unwrap();
    assert_eq!(succeeds(&["run"]), "42\n");

    std::fs::remove_dir_all(home.join(".hew/packages")).unwrap();
    assert_eq!(succeeds(&["run"]), "42\n");
    assert_eq!(succeeds(&["run", "--offline"]), "42\n");
    succeeds(&["check", "--locked"]);
    succeeds(&["build", "--locked", "--offline", "-o", "out"]);
    // Without the cache an edited copy cannot be replaced, so it is refused,
    // and the refusal names the copy.
    std::fs::write(&copy, answer_source(7)).unwrap();
    for args in [&["run", "--locked", "--offline"][..], &["run"]] {
        let refused = hew_without_registry(&home, &app, args);
        assert!(!refused.status.success(), "{}", describe_output(&refused));
        assert!(
            String::from_utf8_lossy(&refused.stderr).contains(
                "the copy of acme.util@0.1.0 in .hew/packages differs from hew.lock, \
                 and the package cache cannot replace it"
            ),
            "{}",
            describe_output(&refused)
        );
    }
}

/// An edited copy does not hide a changed graph: a plain build resolves the
/// graph again and installs every copy, and `--locked` refuses the lock.
#[test]
fn a_changed_graph_outranks_an_edited_copy() {
    require_codegen();
    let workspace = support::tempdir();
    let home = workspace.path().join("home");
    std::fs::create_dir_all(&home).unwrap();
    for (dir, answer) in [("calc_old", 1), ("calc_new", 2)] {
        write_local_package(
            &workspace.path().join(dir),
            "calc",
            "1.0.0",
            "",
            &answer_source(answer),
        );
    }
    write_local_package(
        &workspace.path().join("foo"),
        "foo",
        "1.0.0",
        "calc = { path = \"../calc_old\" }\n",
        &forwarding_source("calc"),
    );
    let (app, copy) = app_with_local_publication(
        workspace.path(),
        &home,
        "foo = { path = \"../foo\" }\n",
        "import foo;\n",
        "util.answer() + foo.answer()",
    );
    assert_eq!(
        succeeds_without_registry(&home, &app, &["run", "--offline"]),
        "43\n"
    );
    std::fs::write(&copy, answer_source(7)).unwrap();
    let foo = workspace.path().join("foo/hew.toml");
    let manifest = std::fs::read_to_string(&foo).unwrap();
    std::fs::write(&foo, manifest.replace("calc_old", "calc_new")).unwrap();
    let refused = hew_without_registry(&home, &app, &["run", "--locked", "--offline"]);
    assert!(!refused.status.success(), "{}", describe_output(&refused));
    assert!(
        String::from_utf8_lossy(&refused.stderr).contains("does not match the resolved graph"),
        "{}",
        describe_output(&refused)
    );
    assert_eq!(
        succeeds_without_registry(&home, &app, &["run", "--offline"]),
        "44\n"
    );
}
