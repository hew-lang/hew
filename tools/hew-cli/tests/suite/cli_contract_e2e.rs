//! The contract every `hew` command shares: missing dependencies install
//! themselves, `-C` and workspace selection choose where to work, and a
//! command that cannot do its job says why with a code, in text or JSON.

use crate::support;

use std::path::{Path, PathBuf};
use std::process::Output;

use serde_json::Value;
use support::{describe_output, hew_command, require_codegen};

struct Fixture {
    root: tempfile::TempDir,
}

impl Fixture {
    /// A workspace whose program `app` depends on the library `acme.util`.
    fn workspace() -> Self {
        let fixture = Self {
            root: support::tempdir(),
        };
        fixture.write(
            "ws/hew.toml",
            "[workspace]\nmembers = [\"app\", \"util\"]\n",
        );
        fixture.write(
            "ws/app/hew.toml",
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\n\
             [dependencies]\n\"acme.util\" = { path = \"../util\" }\n",
        );
        fixture.write(
            "ws/app/main.hew",
            "import acme.util;\n\nfn main() {\n    println(util.twice(21));\n}\n",
        );
        fixture.write(
            "ws/util/hew.toml",
            "[package]\nname = \"acme.util\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\
             main = \"util.hew\"\n",
        );
        fixture.write(
            "ws/util/util.hew",
            "pub fn twice(x: i64) -> i64 {\n    x * 2\n}\n",
        );
        fixture
    }

    fn path(&self, relative: &str) -> PathBuf {
        self.root.path().join(relative)
    }

    fn write(&self, relative: &str, text: &str) {
        let path = self.path(relative);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    fn run(&self, directory: &str, args: &[&str]) -> Output {
        let home = self.path("home");
        std::fs::create_dir_all(&home).unwrap();
        let mut command = hew_command();
        command
            .args(args)
            .current_dir(self.path(directory))
            .env("HEW_HOME", home)
            .env_remove("HEW_FORMAT")
            .env_remove("HEW_REGISTRY");
        support::run_bounded_command(command, format!("hew {}", args.join(" ")))
    }

    fn succeed(&self, directory: &str, args: &[&str]) -> String {
        let output = self.run(directory, args);
        support::assert_success(&output, &args.join(" "));
        String::from_utf8(output.stdout).unwrap()
    }

    /// Run a command that fails with `code` as text and as JSON, and return
    /// the JSON document.
    fn refuse(&self, directory: &str, args: &[&str], code: &str, status: i32) -> Value {
        let output = self.run(directory, args);
        assert_eq!(
            output.status.code(),
            Some(status),
            "{}",
            describe_output(&output)
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains(&format!("error[{code}]: ")),
            "{}",
            describe_output(&output)
        );
        let mut command = hew_command();
        command
            .args(args)
            .current_dir(self.path(directory))
            .env("HEW_HOME", self.path("home"))
            .env("HEW_FORMAT", "json");
        let output =
            support::run_bounded_command(command, format!("hew {} as JSON", args.join(" ")));
        assert_eq!(
            output.status.code(),
            Some(status),
            "{}",
            describe_output(&output)
        );
        json(&output.stdout)
    }
}

fn json(bytes: &[u8]) -> Value {
    serde_json::from_slice(bytes)
        .unwrap_or_else(|error| panic!("{error}: {}", String::from_utf8_lossy(bytes)))
}

fn package_installed(package: &Path) -> bool {
    package.join(".hew/packages").is_dir()
}

#[test]
fn a_build_installs_missing_dependencies_and_keeps_the_lock() {
    require_codegen();
    let fixture = Fixture::workspace();
    let app = fixture.path("ws/app");

    assert_eq!(fixture.succeed("ws/app", &["run"]), "42\n");
    assert!(package_installed(&app));
    let lock = std::fs::read(app.join("hew.lock")).unwrap();

    // With the lock in place nothing needs the network or a new resolution.
    std::fs::remove_dir_all(app.join(".hew")).unwrap();
    let args = &["run", "--locked", "--offline"];
    assert_eq!(fixture.succeed("ws/app", args), "42\n");
    assert_eq!(std::fs::read(app.join("hew.lock")).unwrap(), lock);
}

#[test]
fn a_locked_build_refuses_to_change_the_lock() {
    let fixture = Fixture::workspace();
    let document = fixture.refuse("ws/app", &["check", "--locked"], "E_DEPENDENCY_INSTALL", 1);
    assert_eq!(document[0]["code"], "E_DEPENDENCY_INSTALL");
    assert!(!fixture.path("ws/app/hew.lock").exists());
    assert!(!fixture.path("ws/app/.hew").exists());

    // A new requirement needs a new lock, which only an unlocked build writes.
    fixture.succeed("ws/app", &["check"]);
    let manifest = fixture.path("ws/app/hew.toml");
    let text = std::fs::read_to_string(&manifest).unwrap();
    fixture.write(
        "ws/more/hew.toml",
        "[package]\nname = \"acme.more\"\nversion = \"0.1.0\"\nmain = \"more.hew\"\n",
    );
    fixture.write("ws/more/more.hew", "pub fn one() -> i64 {\n    1\n}\n");
    std::fs::write(
        &manifest,
        format!("{text}\"acme.more\" = {{ path = \"../more\" }}\n"),
    )
    .unwrap();
    fixture.refuse("ws/app", &["check", "--locked"], "E_DEPENDENCY_INSTALL", 1);
    fixture.succeed("ws/app", &["check"]);
    let lock = std::fs::read_to_string(fixture.path("ws/app/hew.lock")).unwrap();
    assert!(lock.contains("acme.more"), "{lock}");
}

#[test]
fn an_offline_build_names_the_package_it_cannot_find() {
    let fixture = Fixture::workspace();
    fixture.write(
        "lone/hew.toml",
        "[package]\nname = \"lone\"\nversion = \"0.1.0\"\n\n[dependencies]\n\"acme.gone\" = \"1\"\n",
    );
    fixture.write("lone/main.hew", "fn main() {}\n");
    let document = fixture.refuse("lone", &["check", "--offline"], "E_DEPENDENCY_INSTALL", 1);
    let message = document[0]["message"].as_str().unwrap();
    assert!(message.contains("acme.gone"), "{message}");
}

#[test]
fn workspace_selection_builds_programs_and_checks_libraries() {
    require_codegen();
    let fixture = Fixture::workspace();
    fixture.succeed("ws/util", &["build", "--workspace"]);
    assert!(fixture.path("ws/app/target/debug").is_dir());
    assert!(!fixture.path("ws/util/target").exists());

    assert_eq!(fixture.succeed("ws", &["run", "-p", "app"]), "42\n");
    let document = fixture.refuse("ws", &["check", "-p", "nope"], "E_PACKAGE_NOT_FOUND", 1);
    assert_eq!(document[0]["help"][0], "members: acme.util, app");
    fixture.refuse("ws", &["check", "--workspace", "app"], "E_USAGE", 2);
}

#[test]
fn a_workspace_check_reports_every_member_in_one_array() {
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/util/util.hew",
        "pub fn twice(x: i64) -> i64 {\n    y\n}\n",
    );
    fixture.write("ws/app/main.hew", "fn main() {\n    println(z);\n}\n");
    let output = fixture.run("ws", &["check", "--workspace", "--format", "json"]);
    assert_eq!(
        output.status.code(),
        Some(1),
        "{}",
        describe_output(&output)
    );
    let diagnostics = json(&output.stdout);
    let files: Vec<&str> = diagnostics
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|diagnostic| diagnostic["file"].as_str())
        .collect();
    assert!(
        files.iter().any(|file| file.ends_with("util.hew")),
        "{files:?}"
    );
    assert!(
        files.iter().any(|file| file.ends_with("main.hew")),
        "{files:?}"
    );
}

#[test]
fn workspace_tests_run_in_every_member() {
    require_codegen();
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/util/util_test.hew",
        "import acme.util;\n\n#[test]\nfn doubles() {\n    assert(util.twice(2) == 4);\n}\n",
    );
    fixture.write(
        "ws/app/main_test.hew",
        "import acme.util;\n\n#[test]\nfn doubles_through_the_dependency() {\n    \
         assert(util.twice(3) == 6);\n}\n",
    );
    let listed = fixture.succeed("ws", &["test", "--workspace", "--list"]);
    assert!(
        listed.contains("doubles_through_the_dependency"),
        "{listed}"
    );
    let listed = fixture.succeed("ws", &["test", "-p", "app", "--list"]);
    assert_eq!(listed.lines().count(), 1, "{listed}");
    fixture.succeed("ws", &["test", "-p", "app"]);
}

#[test]
fn directory_flag_moves_the_whole_command() {
    let fixture = Fixture::workspace();
    fixture.write("extra.hew", "fn main() {}\n");
    fixture.succeed(".", &["-C", "ws/app", "check"]);
    fixture.succeed(".", &["check", "-C", "ws/app", "main.hew"]);
    // An overlay's file is found from the new directory too.
    fixture.succeed(
        "ws",
        &[
            "-C",
            "app",
            "check",
            "--source-overlay",
            "main.hew=../../extra.hew",
            "main.hew",
        ],
    );
    fixture.refuse(".", &["-C", "missing", "check"], "E_USAGE", 2);
}

#[test]
fn failures_are_coded_in_text_and_json() {
    let fixture = Fixture::workspace();
    fixture.write("empty/readme", "");
    let document = fixture.refuse("empty", &["tree"], "E_NO_MANIFEST", 2);
    assert_eq!(document["schema"], "hew.error/1");
    assert_eq!(document["code"], "E_NO_MANIFEST");
    assert_eq!(document["exit_code"], 2);

    // A command that reports diagnostics keeps to its array.
    let document = fixture.refuse("empty", &["build"], "E_NO_MANIFEST", 2);
    assert_eq!(document[0]["code"], "E_NO_MANIFEST");

    // clap's own refusals are plain text for a person and coded in JSON.
    for (args, code) in [
        (&["check", "--bogus", "--format", "json"][..], "E_USAGE"),
        (&["install", "--format=json"], "E_COMMAND_MOVED"),
    ] {
        let output = fixture.run("empty", args);
        assert_eq!(
            output.status.code(),
            Some(2),
            "{}",
            describe_output(&output)
        );
        assert_eq!(json(&output.stdout)["code"], code);
    }
}

#[test]
fn a_missing_source_file_is_a_usage_mistake() {
    let fixture = Fixture::workspace();
    for command in [
        &["check"][..],
        &["build"],
        &["run"],
        &["debug"],
        &["fix"],
        &["machine", "list"],
        &["machine", "diagram"],
        &["eval", "-f"],
        &["query", "cow"],
        &["tool", "expand"],
        &["wire", "check", "--against", "missing.hew"],
    ] {
        fixture.refuse(".", &[command, &["missing.hew"]].concat(), "E_USAGE", 2);
    }
}

#[test]
fn package_listings_have_a_json_form() {
    let fixture = Fixture::workspace();
    fixture.succeed("ws/app", &["check"]);
    let tree = json(
        fixture
            .succeed("ws/app", &["tree", "--format", "json"])
            .as_bytes(),
    );
    assert_eq!(tree["schema"], "hew.tree/1");
    assert_eq!(tree["dependencies"][0]["name"], "acme.util");
    assert_eq!(tree["dependencies"][0]["version"], "0.1.0");
    for (args, schema) in [
        (["pkg", "list", "--format", "json"], "hew.packages/1"),
        (["pkg", "outdated", "--format", "json"], "hew.outdated/1"),
    ] {
        let document = json(fixture.succeed("ws/app", &args).as_bytes());
        assert_eq!(document["schema"], schema);
    }
}

#[test]
fn doc_without_paths_documents_the_enclosing_package() {
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/util/extra/half.hew",
        "pub fn half(n: i64) -> i64 { n / 2 }\n",
    );
    fixture.succeed("ws/util/extra", &["doc"]);
    let docs = fixture.path("ws/util/extra/doc");
    assert!(docs.join("acme.util.util.html").is_file());
    assert!(docs.join("acme.util.extra.half.html").is_file());
    assert!(!docs.join("app.main.html").exists());

    fixture.write("loose.hew", "fn main() {}\n");
    let output = fixture.run("", &["doc"]);
    assert_eq!(
        output.status.code(),
        Some(2),
        "{}",
        describe_output(&output)
    );
    let error = String::from_utf8_lossy(&output.stderr);
    assert!(
        error.contains("E_NO_MANIFEST") && error.contains("hew init"),
        "{error}"
    );
    assert!(!fixture.path("doc").exists());
}

#[test]
fn clean_directory_selects_only_its_package_and_respects_dry_run() {
    let fixture = Fixture::workspace();
    fixture.write("ws/app/target/debug/app", "x");
    fixture.write("ws/app/target/notes", "keep");
    fixture.write("ws/app/.hew/coverage/report", "x");
    fixture.write("ws/util/target/debug/util", "keep");
    fixture.succeed("ws/util", &["clean", "../app", "--dry-run"]);
    assert!(fixture.path("ws/app/target/debug/app").exists());
    assert!(fixture.path("ws/app/.hew/coverage/report").exists());
    fixture.succeed("ws/util", &["clean", "../app"]);
    assert!(!fixture.path("ws/app/target/debug").exists());
    assert!(!fixture.path("ws/app/.hew/coverage").exists());
    assert!(fixture.path("ws/app/target/notes").exists());
    assert!(fixture.path("ws/util/target/debug/util").exists());
    assert!(!package_installed(&fixture.path("ws/app")));

    fixture.succeed("", &["clean", "ws"]);
    assert!(!fixture.path("ws/util/target/debug").exists());
}

#[test]
fn clean_refuses_a_non_package_and_conflicting_selections_before_removing_anything() {
    let fixture = Fixture::workspace();
    fixture.write("loose/target/debug/keep", "keep");
    fixture.write("ws/app/target/debug/app", "keep");
    for (args, code) in [
        (&["clean", "../loose"][..], "E_NO_MANIFEST"),
        (&["clean", "app/main.hew"][..], "E_USAGE"),
        (&["clean", "missing"][..], "E_USAGE"),
        (&["clean", "app", "--workspace"][..], "E_USAGE"),
        (&["clean", "app", "-p", "app"][..], "E_USAGE"),
    ] {
        let output = fixture.run("ws", args);
        assert_eq!(
            output.status.code(),
            Some(2),
            "{}",
            describe_output(&output)
        );
        assert!(
            String::from_utf8_lossy(&output.stderr).contains(code),
            "{}",
            describe_output(&output)
        );
    }
    assert!(fixture.path("loose/target/debug/keep").exists());
    assert!(fixture.path("ws/app/target/debug/app").exists());
}

#[test]
fn clean_removes_build_output_and_nothing_else() {
    let fixture = Fixture::workspace();
    fixture.succeed("ws/app", &["check"]);
    for file in [
        "ws/app/target/debug/app",
        "ws/app/target/notes.txt",
        "ws/app/.hew/coverage/lcov.info",
        "ws/app/.hew/benchmarks/main.json",
        "ws/util/target/release/util",
    ] {
        fixture.write(file, "x");
    }

    let args = &["clean", "--dry-run", "--format", "json"];
    let plan = json(fixture.succeed("ws/app", args).as_bytes());
    assert_eq!(plan["removed"].as_array().unwrap().len(), 2, "{plan}");
    assert!(fixture.path("ws/app/target/debug/app").exists());

    fixture.succeed("ws/app", &["clean"]);
    assert!(!fixture.path("ws/app/target/debug").exists());
    assert!(!fixture.path("ws/app/.hew/coverage").exists());
    assert!(fixture.path("ws/app/target/notes.txt").exists());
    assert!(fixture.path("ws/app/.hew/benchmarks/main.json").exists());
    assert!(package_installed(&fixture.path("ws/app")));
    assert!(fixture.path("ws/util/target").exists());

    // From the workspace root, every member.
    fixture.succeed("ws", &["clean", "--deps"]);
    assert!(!fixture.path("ws/util/target").exists());
    assert!(!package_installed(&fixture.path("ws/app")));

    // What Hew installed goes even without a lock, but nothing could put back
    // packages that somebody placed there.
    fixture.succeed("ws/app", &["check"]);
    std::fs::remove_file(fixture.path("ws/app/hew.lock")).unwrap();
    fixture.succeed("ws/app", &["clean", "--deps"]);
    assert!(!package_installed(&fixture.path("ws/app")));
    fixture.write(
        "ws/app/.hew/packages/acme/util/hew.toml",
        "[package]\nname = \"acme.util\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    );
    fixture.succeed("ws/app", &["clean", "--deps"]);
    assert!(package_installed(&fixture.path("ws/app")));
}

#[test]
fn clean_leaves_cargo_output_alone() {
    let fixture = Fixture::workspace();
    for file in [
        "ws/app/Cargo.toml",
        "ws/app/target/debug/app",
        "ws/app/target/debug/deps/libother.rlib",
    ] {
        fixture.write(file, "x");
    }
    fixture.succeed("ws/app", &["clean"]);
    assert!(!fixture.path("ws/app/target/debug/app").exists());
    assert!(fixture
        .path("ws/app/target/debug/deps/libother.rlib")
        .exists());
}

#[cfg(unix)]
#[test]
fn clean_does_not_follow_links_out_of_the_package() {
    let fixture = Fixture::workspace();
    fixture.write("elsewhere/debug/precious", "x");
    std::os::unix::fs::symlink(fixture.path("elsewhere"), fixture.path("ws/app/target")).unwrap();
    std::fs::create_dir_all(fixture.path("ws/app/.hew")).unwrap();
    std::os::unix::fs::symlink(
        fixture.path("elsewhere"),
        fixture.path("ws/app/.hew/coverage"),
    )
    .unwrap();
    fixture.succeed("ws/app", &["clean"]);
    assert!(fixture.path("elsewhere/debug/precious").exists());
    assert!(!fixture.path("ws/app/.hew/coverage").exists());
}

#[test]
fn doctor_exits_5_when_building_cannot_work() {
    let fixture = Fixture::workspace();
    let args = &["doctor", "--offline", "--format", "json"];
    let output = fixture.run("ws/app", args);
    let report = json(&output.stdout);
    assert_eq!(report["schema"], "hew.doctor/1");
    let names: Vec<_> = report["checks"]
        .as_array()
        .unwrap()
        .iter()
        .map(|check| check["name"].as_str().unwrap())
        .collect();
    assert!(
        names.contains(&"linker") && names.contains(&"package"),
        "{names:?}"
    );
    assert!(!names.contains(&"registry"), "{names:?}");

    fixture.write("ws/app/hew.toml", "not a manifest");
    let output = fixture.run("ws/app", args);
    assert_eq!(
        output.status.code(),
        Some(5),
        "{}",
        describe_output(&output)
    );
    assert_eq!(json(&output.stdout)["ok"], false);
}

#[test]
fn a_package_no_workspace_lists_stands_alone() {
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/demo/hew.toml",
        "[package]\nname = \"demo\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    );
    fixture.write("ws/demo/main.hew", "fn main() {}\n");
    fixture.write("ws/util/target/debug/util", "");
    fixture.succeed("ws/demo", &["check", "-p", "demo"]);
    fixture.succeed("ws/demo", &["clean", "--workspace"]);
    assert!(fixture.path("ws/util/target/debug/util").exists());
    let context = json(fixture.succeed("ws/demo", &["agent", "context"]).as_bytes());
    assert_eq!(context["workspace"], false, "{context}");
    assert_eq!(context["packages"][0]["name"], "demo", "{context}");
}

#[test]
fn a_library_member_is_built_when_a_file_is_asked_for() {
    let fixture = Fixture::workspace();
    fixture.succeed("ws", &["build", "-p", "acme.util", "--emit-obj"]);
    let built = fixture.path("ws/util/target/debug");
    assert!(built.exists(), "no object below {}", built.display());
}

#[test]
fn tests_below_a_workspace_root_have_their_dependencies() {
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/app/app_test.hew",
        "import acme.util;\n\n#[test]\nfn doubles() {\n    assert(util.twice(2) == 4);\n}\n",
    );
    fixture.succeed("ws", &["test"]);
    let output = fixture.run("ws", &["test", "--rerun-failed", "-p", "app"]);
    assert_eq!(
        output.status.code(),
        Some(2),
        "{}",
        describe_output(&output)
    );
}

#[test]
fn a_dependency_path_is_taken_from_the_current_directory() {
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/demo/hew.toml",
        "[package]\nname = \"demo\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    );
    fixture.write("ws/demo/src/empty.txt", "");
    fixture.succeed("ws/demo/src", &["add", "acme.util", "--path", "../../util"]);
    let manifest = std::fs::read_to_string(fixture.path("ws/demo/hew.toml")).unwrap();
    assert!(manifest.contains("\"../util\""), "{manifest}");
}

#[test]
fn removing_a_path_dependency_leaves_its_package_alone() {
    let fixture = Fixture::workspace();
    let source = std::fs::read(fixture.path("ws/util/util.hew")).unwrap();
    let installed = fixture.path("ws/app/.hew/packages/acme/util");
    for _ in 0..2 {
        fixture.succeed("ws/app", &["pkg", "install"]);
        assert!(installed.join("util.hew").exists());
        fixture.succeed("ws/app", &["remove", "acme.util"]);
        assert!(std::fs::symlink_metadata(&installed).is_err());
        assert_eq!(
            std::fs::read(fixture.path("ws/util/util.hew")).unwrap(),
            source
        );
        fixture.succeed("ws/app", &["add", "acme.util", "--path", "../util"]);
    }
}

#[test]
fn a_package_check_covers_the_modules_its_entry_does_not_reach() {
    let fixture = Fixture::workspace();
    let broken = "pub fn half(x: i64) -> string {\n    x / 2\n}\n";
    fixture.write("ws/util/half.hew", broken);
    for (directory, args) in [
        ("ws/util", vec!["check"]),
        ("ws", vec!["check", "--workspace"]),
        ("ws", vec!["check", "util"]),
    ] {
        let output = fixture.run(directory, &args);
        assert_eq!(
            output.status.code(),
            Some(1),
            "{}",
            describe_output(&output)
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(
            stderr.matches("half.hew:2:5: error").count(),
            1,
            "{}",
            describe_output(&output)
        );
    }

    // A shared module's diagnostic is reported once, however many read it.
    fixture.write(
        "ws/util/util.hew",
        "pub fn twice(x: i64) -> i64 {\n    y\n}\n",
    );
    fixture.write(
        "ws/util/half.hew",
        "import acme.util;\n\npub fn four() -> i64 {\n    util.twice(2)\n}\n",
    );
    let output = fixture.run("ws/util", &["check"]);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(
        stderr.matches("util.hew:2:5: error").count(),
        1,
        "{}",
        describe_output(&output)
    );
    assert!(!stderr.contains(": OK"), "{}", describe_output(&output));
}

#[test]
fn a_package_check_leaves_tests_examples_and_nested_packages_alone() {
    let fixture = Fixture::workspace();
    let broken = "fn main() {\n    missing();\n}\n";
    for place in [
        "tests/support.hew",
        "examples/demo.hew",
        "benches/a.hew",
        "a_test.hew",
    ] {
        fixture.write(&format!("ws/util/{place}"), broken);
    }
    fixture.write(
        "ws/util/nested/hew.toml",
        "[package]\nname = \"nested\"\nversion = \"0.1.0\"\n",
    );
    fixture.write("ws/util/nested/main.hew", broken);
    fixture.succeed("ws/util", &["check"]);

    // Another target gets the program, which may leave out a module.
    fixture.write("ws/util/half.hew", broken);
    fixture.succeed("ws/util", &["check", "--target", "wasm32-wasip1"]);
}

#[test]
fn a_directory_inside_a_package_selects_its_modules() {
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/util/shapes/shapes.hew",
        "pub fn area() -> i64 {\n    side()\n}\n",
    );
    fixture.write("ws/util/shapes/side.hew", "fn side() -> i64 {\n    2\n}\n");
    fixture.write("ws/util/util.hew", "pub fn twice() -> i64 {\n    y\n}\n");
    fixture.succeed("ws/util", &["check", "shapes"]);
    fixture.write("ws/util/tests/a_test.hew", "");
    fixture.refuse("ws/util", &["check", "tests"], "E_USAGE", 2);
}

#[test]
fn a_library_without_a_main_field_starts_in_its_root_module() {
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/util/hew.toml",
        "[package]\nname = \"acme.util\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    );
    fixture.succeed("ws/util", &["check"]);
}

#[test]
fn a_test_may_import_the_module_it_belongs_to() {
    require_codegen();
    let fixture = Fixture::workspace();
    fixture.write(
        "ws/app/store/store.hew",
        "pub fn total() -> i64 {\n    part()\n}\n",
    );
    fixture.write("ws/app/store/part.hew", "fn part() -> i64 {\n    3\n}\n");
    for (import, call) in [
        ("import store;", "store.total()"),
        ("import app.store;", "store.total()"),
        ("import store.{total};", "total()"),
        ("import store as shop;", "shop.total()"),
    ] {
        fixture.write(
            "ws/app/store/store_test.hew",
            &format!("{import}\n\n#[test]\nfn totals() {{\n    assert({call} == 3);\n}}\n"),
        );
        fixture.succeed("ws/app", &["test", "store"]);
    }
}

/// `app` depends on `acme.util`, which depends on `acme.base`, by path.
fn chained_paths() -> Fixture {
    let fixture = Fixture::workspace();
    std::fs::remove_file(fixture.path("ws/hew.toml")).unwrap();
    fixture.write(
        "ws/base/hew.toml",
        "[package]\nname = \"acme.base\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
    );
    fixture.write("ws/base/base.hew", "pub fn two() -> i64 {\n    2\n}\n");
    fixture.write(
        "ws/util/hew.toml",
        "[package]\nname = \"acme.util\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\n\
         [dependencies]\n\"acme.base\" = { path = \"../base\" }\n",
    );
    fixture.write(
        "ws/util/util.hew",
        "import acme.base;\n\npub fn twice(x: i64) -> i64 {\n    x * base.two()\n}\n",
    );
    fixture
}

#[cfg(unix)]
#[test]
fn a_lock_with_local_packages_works_in_another_checkout() {
    require_codegen();
    let fixture = chained_paths();
    assert_eq!(fixture.succeed("ws/app", &["run"]), "42\n");
    let lock = std::fs::read_to_string(fixture.path("ws/app/hew.lock")).unwrap();
    assert!(lock.contains("path = \"../base\""), "{lock}");

    // The copy keeps `.hew/packages`, whose links lead to the original.
    let copied = std::process::Command::new("cp")
        .arg("-R")
        .args([fixture.path("ws"), fixture.path("copy")])
        .status()
        .unwrap();
    assert!(copied.success());
    fixture.write("copy/base/base.hew", "pub fn two() -> i64 {\n    3\n}\n");
    assert_eq!(fixture.succeed("copy/app", &["run", "--locked"]), "63\n");
}

#[test]
fn watch_follows_local_dependencies() {
    use std::io::{BufRead, BufReader};

    let fixture = chained_paths();
    fixture.succeed("ws/app", &["check"]);
    let mut watcher = hew_command()
        .args(["check", "--watch"])
        .current_dir(fixture.path("ws/app"))
        .env("HEW_HOME", fixture.path("home"))
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    let mut lines = BufReader::new(watcher.stderr.take().unwrap())
        .lines()
        .map(Result::unwrap);
    for (edited, text) in [
        ("ws/base/base.hew", "pub fn two() -> i64 {\n    4\n}\n"),
        (
            "ws/util/hew.toml",
            "[package]\nname = \"acme.util\"\nversion = \"0.2.0\"\n\n\
             [dependencies]\n\"acme.base\" = { path = \"../base\" }\n",
        ),
    ] {
        lines
            .find(|line| line.contains("Watching for changes"))
            .unwrap();
        fixture.write(edited, text);
        let changed = lines.find(|line| line.contains("Changed: ")).unwrap();
        let name = Path::new(edited).file_name().unwrap().to_str().unwrap();
        assert!(changed.contains(name), "{changed}");
    }
    // The last check has nothing left to do once it reports.
    lines.find(|line| line.ends_with(": OK")).unwrap();
    watcher.kill().unwrap();
    watcher.wait().unwrap();
}

#[test]
fn listings_show_what_a_local_dependency_resolves_to() {
    let fixture = chained_paths();
    fixture.succeed("ws/app", &["pkg", "install"]);
    let tree = fixture.succeed("ws/app", &["tree"]);
    assert!(tree.contains("acme.util@0.1.0 (../util)"), "{tree}");
    assert!(tree.contains("acme.base@0.1.0 (../base)"), "{tree}");
    let tree = json(
        fixture
            .succeed("ws/app", &["tree", "--format", "json"])
            .as_bytes(),
    );
    let util = &tree["dependencies"][0];
    assert_eq!(util["path"], "../util");
    assert_eq!(util["dependencies"][0]["version"], "0.1.0");

    let outdated = fixture.succeed("ws/app", &["pkg", "outdated"]);
    assert!(!outdated.contains("outdated"), "{outdated}");
    let args = &["pkg", "outdated", "--format", "json"];
    let outdated = json(fixture.succeed("ws/app", args).as_bytes());
    assert_eq!(outdated["dependencies"][0]["outdated"], false);
    assert_eq!(outdated["dependencies"][0]["path"], "../util");
}

#[test]
fn publishing_checks_every_module_it_packs() {
    let fixture = Fixture::workspace();
    let publish = |exclude: &str| {
        fixture.write(
            "ws/util/hew.toml",
            &format!(
                "[package]\nname = \"acme.util\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\
                 description = \"Arithmetic\"\nlicense = \"MIT\"\nauthors = [\"Acme\"]\n{exclude}"
            ),
        );
        fixture.run("ws/util", &["pkg", "publish", "--local"])
    };
    fixture.write(
        "ws/util/half.hew",
        "pub fn half(x: i64) -> string {\n    x / 2\n}\n",
    );
    let refused = publish("");
    assert!(!refused.status.success(), "{}", describe_output(&refused));
    let stderr = String::from_utf8_lossy(&refused.stderr);
    assert!(stderr.contains("half.hew"), "{stderr}");

    fixture.succeed("ws/util", &["pkg", "key", "generate"]);
    let published = publish("exclude = [\"half.hew\"]\n");
    support::assert_success(&published, "publish without the module");
}

/// A manifest for the package `name`, with `rest` below its `[package]`.
fn package(name: &str, rest: &str) -> String {
    format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\nedition = \"2026\"\n{rest}")
}

#[test]
fn a_workspace_grows_by_name() {
    require_codegen();
    let fixture = Fixture {
        root: support::tempdir(),
    };
    fixture.write("ws/hew.toml", "# Everything.\n[workspace]\nmembers = []\n");
    fixture.succeed("ws", &["new", "tool"]);
    fixture.succeed("ws", &["new", "helper", "--lib"]);
    let workspace = std::fs::read_to_string(fixture.path("ws/hew.toml")).unwrap();
    assert_eq!(
        workspace,
        "# Everything.\n[workspace]\nmembers = [\"tool\", \"helper\"]\n"
    );

    fixture.write(
        "ws/helper/helper.hew",
        "pub fn answer() -> i64 {\n    42\n}\n",
    );
    fixture.write(
        "ws/tool/main.hew",
        "import helper;\n\nfn main() {\n    println(helper.answer());\n}\n",
    );
    fixture.write("ws/tool/hew.toml", &package("tool", "# Kept.\n"));
    let added = fixture.succeed("ws/tool", &["add", "helper"]);
    assert_eq!(
        added,
        "Added helper@^0.1.0 from workspace member helper to hew.toml\n"
    );
    assert_eq!(
        std::fs::read_to_string(fixture.path("ws/tool/hew.toml")).unwrap(),
        package("tool", "# Kept.\n\n[dependencies]\nhelper = \"^0.1.0\"\n")
    );

    // From the root, the only program runs and every member is checked.
    assert_eq!(fixture.succeed("ws", &["run"]), "42\n");
    fixture.write("ws/helper/broken.hew", "pub fn f() -> i64 {\n    \"\"\n}\n");
    assert_eq!(fixture.run("ws", &["check"]).status.code(), Some(1));
    assert_eq!(fixture.run("ws/tool", &["check"]).status.code(), Some(0));
    std::fs::remove_file(fixture.path("ws/helper/broken.hew")).unwrap();
    fixture.succeed("ws", &["build"]);

    fixture.succeed("ws", &["new", "other"]);
    let refused = fixture.refuse("ws", &["run"], "E_USAGE", 2);
    assert_eq!(
        refused[0]["help"],
        serde_json::json!(["`-p other`", "`-p tool`"])
    );

    // A second member of the same name would break the whole workspace.
    fixture.succeed("ws", &["new", "more/helper", "--lib"]);
    fixture.succeed("ws", &["check"]);
}

#[test]
fn a_local_package_adds_under_its_own_name() {
    let fixture = Fixture::workspace();
    fixture.write("tool/hew.toml", &package("tool", ""));
    let added = fixture.succeed("tool", &["add", "--path", "../ws/util"]);
    assert_eq!(added, "Added acme.util from ../ws/util to hew.toml\n");
    assert_eq!(
        std::fs::read_to_string(fixture.path("tool/hew.toml")).unwrap(),
        package(
            "tool",
            "\n[dependencies]\n\"acme.util\" = { path = \"../ws/util\" }\n"
        )
    );
    let refused = fixture.refuse("tool", &["add", "--path", "../ws"], "E_USAGE", 2);
    assert_eq!(
        refused["help"],
        serde_json::json!([
            "`hew add --path ../ws/util` adds acme.util",
            "`hew add --path ../ws/app` adds app"
        ])
    );
    fixture.refuse("tool", &["add", "--path", "."], "E_USAGE", 2);
    let refused = fixture.refuse(
        "tool",
        &["add", "util", "--path", "../ws/util"],
        "E_MANIFEST",
        1,
    );
    assert_eq!(
        refused["message"],
        "the package at `../ws/util` is called `acme.util`, not `util`"
    );
}

#[test]
fn a_local_package_brings_its_own_workspace() {
    require_codegen();
    let fixture = Fixture {
        root: support::tempdir(),
    };
    fixture.write("libs/hew.toml", "[workspace]\nmembers = [\"*\"]\n");
    fixture.write("libs/base/hew.toml", &package("base", ""));
    fixture.write("libs/base/base.hew", "pub fn n() -> i64 {\n    1\n}\n");
    fixture.write(
        "libs/top/hew.toml",
        &package("top", "\n[dependencies]\nbase = \"^0.1.0\"\n"),
    );
    fixture.write(
        "libs/top/top.hew",
        "import base;\n\npub fn n() -> i64 {\n    base.n() + 10\n}\n",
    );
    fixture.write(
        "app/hew.toml",
        &package(
            "app",
            "\n[dependencies]\ntop = { path = \"../libs/top\" }\n",
        ),
    );
    fixture.write(
        "app/main.hew",
        "import top;\n\nfn main() {\n    println(top.n());\n}\n",
    );
    assert_eq!(fixture.succeed("app", &["run"]), "11\n");

    // The program's own choice of a package holds for its dependencies too.
    fixture.write("fork/hew.toml", &package("base", ""));
    fixture.write("fork/base.hew", "pub fn n() -> i64 {\n    2\n}\n");
    fixture.succeed("app", &["add", "--path", "../fork"]);
    assert_eq!(fixture.succeed("app", &["run"]), "12\n");
    let locked = fixture.succeed("app", &["run", "--locked"]);
    assert_eq!(locked, "12\n");
}

#[test]
fn a_published_package_leaves_its_local_paths_behind() {
    let fixture = Fixture::workspace();
    let details =
        "description = \"A test.\"\nlicense = \"MIT\"\nauthors = [\"A <a@example.com>\"]\n";
    let manifest = |dependency: &str| {
        package(
            "acme.app",
            &format!("{details}\n[dependencies]\n\"acme.util\" = {dependency}\n"),
        )
    };
    fixture.write(
        "ws/app/app.hew",
        "import acme.util;\n\npub fn four() -> i64 {\n    util.twice(2)\n}\n",
    );
    std::fs::remove_file(fixture.path("ws/app/main.hew")).unwrap();
    fixture.succeed("ws", &["pkg", "key", "generate"]);
    let publish = &["pkg", "publish", "--local"];

    fixture.write("ws/app/hew.toml", &manifest("{ path = \"../util\" }"));
    let output = fixture.run("ws/app", publish);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("`acme.util` has a local path and no version"),
        "{}",
        describe_output(&output)
    );

    fixture.write(
        "ws/app/hew.toml",
        &manifest("{ path = \"../util\", version = \"^0.2.0\" }"),
    );
    let output = fixture.run("ws/app", publish);
    assert_eq!(
        output.status.code(),
        Some(1),
        "{}",
        describe_output(&output)
    );

    fixture.write(
        "ws/app/hew.toml",
        &manifest("{ path = \"../util\", version = \"^0.1.0\" }"),
    );
    let published = fixture.succeed("ws/app", publish);
    let directory = published
        .split_once(" to ")
        .and_then(|(_, rest)| rest.split_once(" (local"))
        .map(|(path, _)| PathBuf::from(path))
        .expect("the published directory");
    assert_eq!(
        std::fs::read_to_string(directory.join("hew.toml")).unwrap(),
        manifest("{ version = \"^0.1.0\" }")
    );
}

#[test]
fn a_nested_package_keeps_its_tests_to_itself() {
    require_codegen();
    let fixture = Fixture {
        root: support::tempdir(),
    };
    let test = |name: &str| format!("#[test]\nfn {name}() {{\n    assert(true);\n}}\n");
    fixture.write("app/hew.toml", &package("app", ""));
    fixture.write("app/main.hew", "fn main() {}\n");
    fixture.write("app/tests/outer.hew", &test("outer"));
    fixture.write("app/vendor/other/hew.toml", &package("other", ""));
    fixture.write("app/vendor/other/tests/inner.hew", &test("inner"));
    let output = fixture.succeed("app", &["test"]);
    assert!(
        output.contains("outer") && !output.contains("inner"),
        "{output}"
    );
    let output = fixture.succeed("app", &["test", "vendor/other"]);
    assert!(
        output.contains("inner") && !output.contains("outer"),
        "{output}"
    );
}
