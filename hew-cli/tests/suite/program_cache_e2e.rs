//! Finished programs that `hew run` and `hew build` keep.
//!
//! Each case changes one input of a program that is already kept. Whatever
//! changed, a build with the cache has to give what a build without it gives.

use crate::support;

use std::fmt::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use support::{describe_output, hew_binary, require_codegen, run_bounded_command};

struct Project {
    dir: tempfile::TempDir,
    compiler: PathBuf,
    env: Vec<(&'static str, String)>,
    args: Vec<&'static str>,
}

impl Project {
    /// A package with a file module, a directory module and a warning.
    fn new() -> Self {
        require_codegen();
        let project = Self {
            dir: support::tempdir(),
            compiler: hew_binary(),
            env: Vec::new(),
            args: Vec::new(),
        };
        project.write("package/hew.toml", &manifest("cached", ""));
        project.write(
            "package/main.hew",
            "import greeting;\nimport shapes;\n\nfn main() {\n    let unused = 1;\n    \
             println(greeting.text());\n    println(shapes.sides());\n}\n",
        );
        project.write(
            "package/greeting.hew",
            "pub fn text() -> string { \"hello\" }\n",
        );
        project.write("package/shapes/shapes.hew", "pub fn sides() -> i64 { 3 }\n");
        project
    }

    fn path(&self, name: &str) -> PathBuf {
        self.dir.path().join(name)
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.path(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    fn hew(&self, cache: &Path, args: &[&str]) -> Output {
        let mut command = Command::new(&self.compiler);
        command
            .args(args)
            .current_dir(self.path("package"))
            .env("HEW_CACHE", cache)
            .env("HEW_MEASURE_TIMINGS", "1")
            .envs(self.env.iter().map(|(name, value)| (name, value)));
        run_bounded_command(command, format!("hew {args:?}"))
    }

    fn run_in(&self, cache: &Path) -> (Seen, bool) {
        let mut args = vec!["run"];
        args.extend(&self.args);
        args.push("main.hew");
        let output = self.hew(cache, &args);
        let stderr = String::from_utf8_lossy(&output.stderr);
        let (phases, printed): (Vec<_>, Vec<_>) = stderr
            .lines()
            .partition(|line| line.starts_with("hew measure: "));
        let compiled = phases.iter().any(|line| line.contains("imports"));
        let seen = Seen {
            success: output.status.success(),
            stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
            stderr: printed.join("\n"),
        };
        (seen, compiled)
    }

    /// Run the program, and return what it showed and whether it was compiled.
    fn run(&self) -> (Seen, bool) {
        self.run_in(&self.path("cache"))
    }

    fn assert_kept(&self) {
        let (first, _) = self.run();
        let (again, compiled) = self.run();
        assert!(first.success, "{first:?}");
        assert_eq!(again, first);
        assert!(!compiled, "an unchanged program was compiled again");
    }

    /// Keep the program, change one input, and compare with a fresh build.
    fn assert_rebuilt_after(&self, change: &str, apply: impl FnOnce(&Self)) -> Seen {
        self.assert_kept();
        apply(self);
        self.assert_rebuilt(change)
    }

    fn assert_rebuilt(&self, change: &str) -> Seen {
        let (cached, compiled) = self.run();
        assert!(compiled, "the kept program was used after: {change}");
        let (fresh, _) = self.run_in(Path::new("off"));
        assert_eq!(cached, fresh, "after: {change}");
        cached
    }
}

#[derive(Debug, PartialEq, Eq)]
struct Seen {
    success: bool,
    stdout: String,
    stderr: String,
}

fn manifest(name: &str, extra: &str) -> String {
    format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\nedition = \"2026\"\n{extra}")
}

#[test]
fn an_unchanged_program_is_reused_and_shows_its_warnings() {
    let project = Project::new();
    let (fresh, _) = project.run_in(Path::new("off"));
    assert!(fresh.stderr.contains("unused"), "{fresh:?}");
    project.assert_kept();
    assert_eq!(project.run().0, fresh);

    let build = |cache: &Path| {
        let output = project.hew(cache, &["build", "main.hew", "-o", "program"]);
        assert!(output.status.success(), "{}", describe_output(&output));
        let program = project.path("package/program");
        let contents = std::fs::read(&program).unwrap();
        let run = run_bounded_command(Command::new(&program), "run the built program");
        assert_eq!(String::from_utf8_lossy(&run.stdout), fresh.stdout);
        let compiled = String::from_utf8_lossy(&output.stderr).contains("measure: imports");
        (contents, compiled)
    };
    let (kept, compiled) = build(&project.path("cache"));
    assert!(compiled, "`hew build` links another program than `hew run`");
    let (again, compiled) = build(&project.path("cache"));
    assert!(!compiled && again == kept);
}

#[test]
fn tests_are_compiled_when_something_they_use_changed() {
    let project = Project::new();
    project.write(
        "package/greeting_test.hew",
        "import greeting;\n\n#[test]\nfn greets() {\n    \
         assert(greeting.text() == \"hello\");\n}\n\n#[test]\nfn is_short() {\n    \
         assert(greeting.text().len() < 9);\n}\n",
    );
    project.write(
        "package/shapes_test.hew",
        "import shapes;\n\n#[test]\nfn adding_a_side_adds_one(more: i8) {\n    \
         assert(shapes.sides() + (more as i64) - (more as i64) == 3);\n}\n",
    );
    // Whether the tests passed, what each did, and how many programs were
    // compiled.
    let test = |cache: &Path, args: &[&str]| {
        let args = [&["test", "--format", "junit", "."], args].concat();
        let output = project.hew(cache, &args);
        let stderr = String::from_utf8_lossy(&output.stderr);
        let compiled = stderr.matches("measure: LLVM construction").count();
        let report = String::from_utf8_lossy(&output.stdout);
        let mut results = Vec::new();
        for case in report.split("<testcase ").skip(1) {
            let name = case.split("name=\"").nth(1).unwrap();
            let name = name.split('"').next().unwrap().to_owned();
            results.push((name, !case.contains("<failure")));
        }
        assert!(!results.is_empty(), "{}", describe_output(&output));
        results.sort_unstable();
        (output.status.success(), results, compiled)
    };
    let kept = project.path("cache");
    let same_as_fresh = |args: &[&str], programs: usize| {
        let (passed, results, compiled) = test(&kept, args);
        assert_eq!(compiled, programs, "{args:?}: {results:?}");
        let fresh = test(Path::new("off"), args);
        assert_eq!((passed, &results), (fresh.0, &fresh.1), "{args:?}");
        (passed, results.len())
    };

    assert_eq!(same_as_fresh(&[], 2), (true, 3));
    assert_eq!(same_as_fresh(&[], 0), (true, 3));
    // Another selection is another program.
    assert_eq!(same_as_fresh(&["--filter", "is_short"], 1), (true, 1));
    assert_eq!(same_as_fresh(&["--filter", "greets"], 1), (true, 1));
    assert_eq!(same_as_fresh(&["--filter", "greets"], 0), (true, 1));

    project.write(
        "package/greeting.hew",
        "pub fn text() -> string { \"goodbye\" }\n",
    );
    assert_eq!(same_as_fresh(&[], 1), (false, 3));
    // A failure is not remembered: the kept program runs again.
    assert_eq!(same_as_fresh(&[], 0), (false, 3));
    project.write("package/shapes/shapes.hew", "pub fn sides() -> i64 { 4 }\n");
    assert_eq!(same_as_fresh(&[], 1), (false, 3));
}

#[test]
fn a_changed_source_is_compiled() {
    let project = Project::new();
    let seen = project.assert_rebuilt_after("a module's text", |project| {
        project.write(
            "package/greeting.hew",
            "pub fn text() -> string { \"goodbye\" }\n",
        );
    });
    assert_eq!(seen.stdout, "goodbye\n3\n");

    project.assert_rebuilt_after("a new file of a directory module", |project| {
        project.write("package/shapes/more.hew", "pub fn sides() -> i64 { 4 }\n");
    });
    std::fs::remove_file(project.path("package/shapes/more.hew")).unwrap();

    project.assert_rebuilt_after("a second place for an import", |project| {
        project.write(
            "package/greeting/greeting.hew",
            "pub fn text() -> string { \"directory\" }\n",
        );
    });
    std::fs::remove_dir_all(project.path("package/greeting")).unwrap();

    project.assert_rebuilt_after("a deleted module", |project| {
        std::fs::remove_file(project.path("package/greeting.hew")).unwrap();
    });
}

#[test]
fn an_edit_of_a_large_program_changes_only_what_it_says() {
    // Large enough to be compiled in parts, which share a small function, a
    // function that faults and the program's tables.
    let program = |factor: usize| {
        let mut source = String::from(
            "fn small(n: i64) -> i64 { n * 3 + 1 }\n\n\
             fn checked(n: i64) -> i64 {\n    if n > 1000000 { panic(\"too large\") }\n    n\n}\n",
        );
        let mut calls = String::new();
        for step in 0..200 {
            let factor = if step == 90 { factor } else { step + 2 };
            write!(
                source,
                "fn step_{step}(items: Vec<string>, n: i64) -> i64 {{\n    \
                 var sum = checked(small(n + {step}));\n    \
                 for item in items {{\n        \
                 sum = sum + item.split(\",\").len() * {factor} + item.len();\n        \
                 if item.contains(\"b{step}\") {{ sum = sum % 9973; }}\n    }}\n    \
                 sum % 9973\n}}\n"
            )
            .unwrap();
            writeln!(calls, "    total = step_{step}(items, total);").unwrap();
        }
        format!(
            "{source}fn main() {{\n    \
             let items: Vec<string> = [\"a,b7\", \"c\", \"d,e,b3\"];\n    \
             var total = 0;\n{calls}    println(total);\n    \
             println(checked(total + 1000000));\n}}\n"
        )
    };
    let project = Project::new();
    project.write("package/main.hew", &program(2));
    let (first, _) = project.run();
    project.write("package/main.hew", &program(3));
    let edited = project.assert_rebuilt("one of many functions");
    assert_ne!(edited.stdout, first.stdout);
    for seen in [first, edited] {
        assert!(!seen.success, "{seen:?}");
        assert!(
            seen.stderr.starts_with("hew: failure: UserPanic"),
            "{seen:?}"
        );
        assert!(seen.stderr.contains("at main (declared at"), "{seen:?}");
    }
}

#[test]
fn a_changed_package_is_compiled() {
    let project = Project::new();
    project.assert_rebuilt_after("the manifest", |project| {
        project.write("package/hew.toml", &manifest("renamed", ""));
    });
    project.assert_rebuilt_after("a lockfile", |project| {
        project.write("package/hew.lock", "# Nothing is locked.\n");
    });
    std::fs::remove_file(project.path("package/hew.lock")).unwrap();
    // `shapes` imports nothing, so only linking asks which package owns it.
    project.assert_rebuilt_after("a manifest nearer to a module", |project| {
        project.write(
            "package/shapes/hew.toml",
            &manifest("shapes", "\n[native]\nsources = [\"missing.c\"]\n"),
        );
    });
}

#[cfg(unix)]
#[test]
fn a_link_to_another_module_is_compiled() {
    let project = Project::new();
    let link = project.path("package/greeting.hew");
    project.write("one.hew", "pub fn text() -> string { \"one\" }\n");
    project.write("two.hew", "pub fn text() -> string { \"two\" }\n");
    let point = |target: &str| {
        std::fs::remove_file(&link).unwrap();
        std::os::unix::fs::symlink(project.path(target), &link).unwrap();
    };
    point("one.hew");
    let seen = project.assert_rebuilt_after("where a link points", |_| point("two.hew"));
    assert_eq!(seen.stdout, "two\n3\n");
}

#[test]
fn changed_options_and_environment_are_compiled() {
    let mut project = Project::new();
    for (args, change) in [
        (vec!["-D", "dead_code"], "a lint level"),
        (vec!["--opt-level", "0"], "the optimization level"),
    ] {
        project.args.clear();
        project.assert_kept();
        project.args = args;
        project.assert_rebuilt(change);
    }
    project.args.clear();
    project.assert_kept();
    project.env.push(("LIBRARY_PATH", "/nowhere".into()));
    project.assert_rebuilt("a variable that the linker reads");
}

#[cfg(target_os = "linux")]
#[test]
fn a_changed_toolchain_is_compiled() {
    use std::os::unix::fs::PermissionsExt as _;

    fn copy_folder(from: &Path, to: &Path) {
        std::fs::create_dir_all(to).unwrap();
        for entry in std::fs::read_dir(from).unwrap() {
            let entry = entry.unwrap();
            let target = to.join(entry.file_name());
            if entry.file_type().unwrap().is_dir() {
                copy_folder(&entry.path(), &target);
            } else {
                std::fs::copy(entry.path(), target).unwrap();
            }
        }
    }
    // A new file under the same name, as an installer or a build writes it.
    fn replace(file: &Path) {
        let copy = file.with_extension("new");
        std::fs::copy(file, &copy).unwrap();
        std::fs::rename(copy, file).unwrap();
    }

    let mut project = Project::new();
    let built = hew_binary();
    let runtime = std::fs::read_dir(built.parent().unwrap())
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .find(|path| {
            path.file_name()
                .is_some_and(|name| name.to_string_lossy().starts_with("libhew.so."))
        })
        .expect("shared runtime beside the compiler");
    std::fs::create_dir_all(project.path("toolchain/bin")).unwrap();
    std::fs::create_dir_all(project.path("toolchain/lib")).unwrap();
    copy_folder(
        &support::repo_root().join("std"),
        &project.path("toolchain/std"),
    );
    project.compiler = project.path("toolchain/bin/hew");
    std::fs::copy(built, &project.compiler).unwrap();
    let copied_runtime = project
        .path("toolchain/lib")
        .join(runtime.file_name().unwrap());
    std::fs::copy(&runtime, &copied_runtime).unwrap();
    let driver = project.path("driver");
    std::fs::write(&driver, "#!/bin/sh\nexec clang \"$@\"\n").unwrap();
    std::fs::set_permissions(&driver, std::fs::Permissions::from_mode(0o755)).unwrap();
    project.env = vec![
        (
            "HEW_STD",
            project.path("toolchain/std").display().to_string(),
        ),
        ("HEW_CC", driver.display().to_string()),
    ];

    project.assert_rebuilt_after("the compiler", |project| replace(&project.compiler));
    project.assert_rebuilt_after("the runtime", |_| replace(&copied_runtime));
    project.assert_rebuilt_after("the C driver", |_| replace(&driver));
    project.assert_rebuilt_after("the standard library", |project| {
        let builtins = project.path("toolchain/std/builtins.hew");
        let text = std::fs::read_to_string(&builtins).unwrap();
        std::fs::write(&builtins, text + "\npub fn added() {}\n").unwrap();
    });
}

#[test]
fn a_damaged_entry_is_compiled_again() {
    let project = Project::new();
    let entry = || {
        let mut entries = std::fs::read_dir(project.path("cache/builds"))
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .collect::<Vec<_>>();
        assert_eq!(entries.len(), 1, "{entries:?}");
        entries.remove(0)
    };
    project.assert_kept();
    let whole = std::fs::read(entry()).unwrap();
    let mut changed = whole.clone();
    *changed.last_mut().unwrap() ^= 1;
    for damaged in [&whole[..whole.len() / 2], &changed, &[]] {
        std::fs::write(entry(), damaged).unwrap();
        project.assert_rebuilt("damage to the entry");
        project.assert_kept();
    }
}

#[test]
fn builds_at_the_same_time_share_the_cache() {
    let project = Project::new();
    let (fresh, _) = project.run_in(Path::new("off"));
    std::thread::scope(|scope| {
        let runs = (0..4)
            .map(|_| scope.spawn(|| project.run().0))
            .collect::<Vec<_>>();
        for run in runs {
            assert_eq!(run.join().unwrap(), fresh);
        }
    });
    project.assert_kept();
}

#[test]
fn clean_shows_and_removes_the_kept_programs() {
    let project = Project::new();
    project.assert_kept();
    let cache = project.path("cache");
    let shown = project.hew(&cache, &["clean", "--cache", "--dry-run"]);
    assert!(shown.status.success(), "{}", describe_output(&shown));
    let programs = cache.join("builds");
    assert!(
        String::from_utf8_lossy(&shown.stdout).contains("builds"),
        "{}",
        describe_output(&shown)
    );
    assert!(programs.exists());
    let removed = project.hew(&cache, &["clean", "--cache"]);
    assert!(removed.status.success(), "{}", describe_output(&removed));
    assert!(!programs.exists());
    assert!(project.path("package/main.hew").exists());
    let (_, compiled) = project.run();
    assert!(compiled);
}
