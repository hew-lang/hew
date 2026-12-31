//! `hew tool batch` gives each command the result of its own process.

use crate::support;

use std::collections::BTreeMap;
use std::path::Path;
use std::process::Command;

use serde_json::{json, Value};
use support::{hew_binary, repo_root, run_bounded_command_with_stdin, tempdir};

/// Files with their contents, by path below `directory`.
type Files = BTreeMap<String, Vec<u8>>;

const PROGRAMS: &[(&str, &str)] = &[
    (
        "generic",
        "fn twice<T: Clone>(value: T) -> (T, T) {\n    (value.clone(), value)\n}\n\nfn main() {\n    let (a, b) = twice(21);\n    println(a + b);\n}\n",
    ),
    (
        "mismatch",
        "fn main() {\n    let count: i64 = \"one\";\n    println(count);\n}\n",
    ),
    ("syntax", "fn main() {\n    let = ;\n}\n"),
    (
        "uninferred",
        "fn main() {\n    let items = [];\n    let other = None;\n}\n",
    ),
    ("helper", "import greeting;\n\nfn main() {\n    println(greeting.text());\n}\n"),
];

fn hew(directory: &Path) -> Command {
    let mut command = Command::new(hew_binary());
    command
        .current_dir(directory)
        .env("HEW_STD", repo_root().join("std"));
    command
}

/// One directory with every program, so that relative paths differ only by the
/// directory of the command.
fn sources() -> tempfile::TempDir {
    let dir = tempdir();
    for (name, text) in PROGRAMS {
        std::fs::write(dir.path().join(format!("{name}.hew")), text).unwrap();
    }
    std::fs::write(
        dir.path().join("greeting.hew"),
        "pub fn text() -> string {\n    \"hello\"\n}\n",
    )
    .unwrap();
    dir
}

fn commands() -> Vec<Vec<String>> {
    let mut commands = Vec::new();
    for (name, _) in PROGRAMS {
        let file = format!("{name}.hew");
        commands.push(vec!["check".into(), file.clone()]);
        commands.push(vec!["check".into(), file.clone(), "--format=json".into()]);
        commands.push(vec![
            "tool".into(),
            "compile".into(),
            "--emit-dir".into(),
            format!("out/{name}"),
            "--opt-level=0,2".into(),
            file,
        ]);
    }
    commands.push(vec!["check".into(), "missing.hew".into()]);
    commands.push(vec!["check".into(), "--no-such-flag".into()]);
    commands
}

fn batch(directory: &Path, requests: &[Value]) -> Vec<Value> {
    let mut command = hew(directory);
    command.args(["tool", "batch", "--jobs", "3"]);
    let input: String = requests
        .iter()
        .fold(String::new(), |text, line| text + &format!("{line}\n"));
    let output = run_bounded_command_with_stdin(command, "batch", input.as_bytes());
    assert!(output.status.success());
    let mut answers: Vec<Value> = String::from_utf8(output.stdout)
        .unwrap()
        .lines()
        .map(|line| serde_json::from_str(line).unwrap())
        .collect();
    answers.sort_by_key(|answer| answer["id"].as_u64());
    answers
}

fn files_below(directory: &Path, prefix: &str, files: &mut Files) {
    let Ok(entries) = std::fs::read_dir(directory) else {
        return;
    };
    for entry in entries {
        let entry = entry.unwrap();
        let name = format!("{prefix}/{}", entry.file_name().to_str().unwrap());
        if entry.file_type().unwrap().is_dir() {
            files_below(&entry.path(), &name, files);
        } else {
            files.insert(name, std::fs::read(entry.path()).unwrap());
        }
    }
}

fn written(directory: &Path) -> Files {
    let mut files = Files::new();
    let out = directory.join("out");
    files_below(&out, "out", &mut files);
    if out.exists() {
        std::fs::remove_dir_all(out).unwrap();
    }
    files
}

#[test]
fn commands_side_by_side_match_commands_of_their_own() {
    let dir = sources();
    let commands = commands();
    let own: Vec<(Option<i32>, String, String)> = commands
        .iter()
        .map(|args| {
            let output = hew(dir.path()).args(args).output().unwrap();
            (
                output.status.code(),
                String::from_utf8(output.stdout).unwrap(),
                String::from_utf8(output.stderr).unwrap(),
            )
        })
        .collect();
    let own_files = written(dir.path());
    assert!(own_files
        .keys()
        .any(|name| name.starts_with("out/generic/O0/")));
    assert!(own_files
        .keys()
        .any(|name| name.starts_with("out/generic/O2/")));

    // The second half of the batch repeats the commands in the opposite order,
    // so that each one also runs after different predecessors. Only the first
    // half writes files, which two copies of a command would race on.
    let repeated = (0..commands.len())
        .rev()
        .filter(|command| commands[*command][0] == "check");
    let order: Vec<usize> = (0..commands.len()).chain(repeated).collect();
    let requests: Vec<Value> = order
        .iter()
        .enumerate()
        .map(|(id, command)| json!({"id": id, "args": commands[*command]}))
        .collect();

    let answers = batch(dir.path(), &requests);
    assert_eq!(answers.len(), requests.len());
    for (answer, command) in answers.iter().zip(order) {
        let (exit, stdout, stderr) = &own[command];
        let shown = &commands[command];
        assert_eq!(answer["alone"], false, "{shown:?}: {answer}");
        assert_eq!(answer["exit"], json!(exit), "{shown:?}: {answer}");
        assert_eq!(answer["stdout"], json!(stdout), "{shown:?}");
        assert_eq!(answer["stderr"], json!(stderr), "{shown:?}");
    }
    let files = written(dir.path());
    assert_eq!(
        files.keys().collect::<Vec<_>>(),
        own_files.keys().collect::<Vec<_>>()
    );
    for (name, bytes) in &files {
        assert!(*bytes == own_files[name], "{name} differs");
    }
}

#[test]
fn each_command_runs_in_the_directory_it_names() {
    let start = tempdir();
    let good = sources();
    let bad = tempdir();
    std::fs::write(bad.path().join("helper.hew"), PROGRAMS[1].1).unwrap();
    let requests: Vec<Value> = (0..12)
        .map(|id| {
            let cwd = if id % 2 == 0 { good.path() } else { bad.path() };
            json!({"id": id, "args": ["check", "helper.hew"], "cwd": cwd})
        })
        .chain([
            json!({"id": 12, "args": ["check", "helper.hew"]}),
            json!({"id": 13, "args": ["check", "helper.hew"], "cwd": "missing"}),
        ])
        .collect();
    let answers = batch(start.path(), &requests);
    let own = |directory: &Path| {
        let output = hew(directory)
            .args(["check", "helper.hew"])
            .output()
            .unwrap();
        (
            json!(output.status.code()),
            json!(String::from_utf8(output.stderr).unwrap()),
        )
    };
    let expected = [own(good.path()), own(bad.path())];
    assert_eq!(expected[0].0, 0);
    assert_eq!(expected[1].0, 1);
    for (id, answer) in answers[..12].iter().enumerate() {
        let (exit, stderr) = &expected[id % 2];
        assert_eq!(&answer["exit"], exit, "{answer}");
        assert_eq!(&answer["stderr"], stderr);
    }
    assert_eq!(answers[12]["exit"], own(start.path()).0);
    assert_eq!(answers[13]["exit"], 2);
}

#[test]
fn a_batch_refuses_commands_that_take_over_the_process() {
    let dir = sources();
    let refused = [
        json!(["run", "generic.hew"]),
        json!(["check", "generic.hew", "--watch"]),
        json!(["-C", "elsewhere", "check", "generic.hew"]),
        json!(["tool", "batch"]),
    ];
    let requests: Vec<Value> = refused
        .iter()
        .enumerate()
        .map(|(id, args)| json!({"id": id, "args": args}))
        .collect();
    for answer in batch(dir.path(), &requests) {
        assert_eq!(answer["exit"], 2, "{answer}");
        assert!(
            answer["stderr"].as_str().unwrap().contains("a batch"),
            "{answer}"
        );
    }
}

/// A workspace whose members are a library with a warning, two programs that
/// do not compile and two that do, one of them with C code that two members
/// share.
fn workspace() -> tempfile::TempDir {
    let dir = tempdir();
    let write = |path: &str, text: &str| {
        let path = dir.path().join(path);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    };
    let manifest = |name: &str, rest: &str| {
        write(
            &format!("{name}/hew.toml"),
            &format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n{rest}"),
        );
    };
    write(
        "hew.toml",
        "[workspace]\nmembers = [\"alpha\", \"beta\", \"delta\", \"gamma\", \"shared\"]\n",
    );
    let shared = "\n[dependencies]\nshared = { path = \"../shared\" }\n";
    let program = "import shared;\n\nfn main() {\n    println(shared.answer());\n}\n";
    manifest("alpha", shared);
    write("alpha/main.hew", program);
    manifest("beta", "");
    write("beta/main.hew", PROGRAMS[1].1);
    manifest("delta", "");
    write("delta/main.hew", PROGRAMS[2].1);
    manifest("gamma", shared);
    write("gamma/main.hew", program);
    manifest(
        "shared",
        "\n[native]\nsources = [\"answer.c\"]\ncflags = [\"-Wall\"]\n",
    );
    write(
        "shared/shared.hew",
        "extern \"C\" {\n    fn shared_answer() -> i64;\n}\n\npub fn answer() -> i64 {\n    let unused = 1;\n    unsafe { shared_answer() }\n}\n",
    );
    write(
        "shared/answer.c",
        "#include <stdint.h>\nstatic void idle(void) {}\nint64_t shared_answer(void) { return 42; }\n",
    );
    dir
}

#[test]
fn a_workspace_reports_its_members_as_one_at_a_time_would() {
    let members = ["alpha", "beta", "delta", "gamma", "shared"];
    for command in [&["check"][..], &["build"], &["check", "--format=json"]] {
        let run = |directory: &Path, more: &[&str]| {
            let root = directory.canonicalize().unwrap();
            // Clang names files without the prefix of Windows's long paths.
            let root = root.to_str().unwrap().trim_start_matches(r"\\?\");
            let plain = |text: Vec<u8>| {
                let text = String::from_utf8(text).unwrap();
                text.replace(root, "ROOT")
            };
            let output = hew(directory).args(command).args(more).output().unwrap();
            (
                output.status.code().unwrap(),
                plain(output.stdout),
                plain(output.stderr),
            )
        };
        let one_by_one = workspace();
        let own: Vec<_> = members
            .iter()
            .map(|member| run(one_by_one.path(), &["-p", member]))
            .collect();
        let together = workspace();
        let (exit, stdout, stderr) = run(together.path(), &[]);
        assert_eq!(exit, own.iter().map(|own| own.0).max().unwrap());
        let expected: String = own.iter().map(|own| own.2.as_str()).collect();
        // The members may start the shared package's C code in any order.
        let sorted = |text: &str| {
            let mut lines: Vec<_> = text.lines().map(str::to_owned).collect();
            lines.sort();
            lines
        };
        assert_eq!(sorted(&stderr), sorted(&expected), "{command:?}");
        if command.len() == 2 {
            let all: Vec<Value> = own
                .iter()
                .flat_map(|own| serde_json::from_str::<Vec<Value>>(&own.1).unwrap())
                .collect();
            assert_eq!(serde_json::from_str::<Vec<Value>>(&stdout).unwrap(), all);
            assert!(all.len() >= 2);
        } else {
            assert_eq!(
                stdout,
                own.iter().map(|own| own.1.as_str()).collect::<String>()
            );
            if command == ["check"] {
                assert_eq!(stderr, expected);
            }
        }
    }
}
