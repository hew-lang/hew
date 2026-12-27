//! Programs compiled in this process run like ones from `hew build`.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use hew_embed::{Compiled, Compiler};

fn runtime() -> PathBuf {
    let module = hew_testutil::ensure_wasm_runtime_built()
        .expect("WASI runtime archive")
        .with_file_name("hew_runtime.wasm");
    assert!(
        module.is_file(),
        "{} is missing; run `make wasm-runtime-debug`",
        module.display()
    );
    module
}

fn compile(scratch: &Path, files: &[(&str, &str)]) -> Compiled {
    let files: Vec<_> = files
        .iter()
        .map(|(path, source)| serde_json::json!({ "path": path, "source": source }))
        .collect();
    let project = serde_json::json!({ "entry": "main.hew", "files": files }).to_string();
    let runtime = std::fs::read(runtime()).expect("read the runtime module");
    Compiler::new(&runtime, scratch)
        .expect("a Hew runtime module")
        .compile(&project)
        .expect("the compiler finishes")
}

fn execute(files: &[(&str, &str)]) -> Output {
    let scratch = tempfile::tempdir().expect("scratch directory");
    let compiled = compile(scratch.path(), files);
    let module = compiled
        .module
        .unwrap_or_else(|| panic!("refused: {:?}", compiled.diagnostics));
    let program = scratch.path().join("program.wasm");
    std::fs::write(&program, module).expect("write the module");
    Command::new("node")
        .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("../hew-wasm-host/bin/hew-wasm-run.mjs"))
        .arg("--runtime")
        .arg(runtime())
        .arg(&program)
        .output()
        .expect("start node")
}

fn run(files: &[(&str, &str)]) -> String {
    let output = execute(files);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout).expect("UTF-8 output")
}

#[test]
fn an_actor_program_runs() {
    let source = r#"
        actor Counter {
            var count: i64;
            receive fn increment(n: i64) -> i64 { count = count + n; count }
        }
        fn main() {
            let c = spawn Counter { count: 0 };
            match c.increment(5) {
                .Ok(total) => println(f"total {total}"),
                .Err(_) => println("failed"),
            }
        }
    "#;
    assert_eq!(run(&[("main.hew", source)]), "total 5\n");
}

#[test]
fn a_project_imports_its_own_and_standard_modules() {
    let files = [
        (
            "main.hew",
            "import greeting;\nimport std.math;\nfn main() { println(greeting.text()); println(math.abs(-3)); }",
        ),
        ("greeting.hew", "pub fn text() -> string { \"hello\" }"),
        ("unused.hew", "pub fn never() {}"),
    ];
    assert_eq!(run(&files), "hello\n3\n");

    let scratch = tempfile::tempdir().expect("scratch directory");
    assert_eq!(
        compile(scratch.path(), &files).used_files,
        ["greeting.hew", "main.hew"]
    );
}

#[test]
fn a_fault_names_its_file_and_line() {
    let files = [
        (
            "main.hew",
            "import shares;\nfn main() { println(shares.each(0)); }",
        ),
        (
            "shares.hew",
            "// Split ten.\npub fn each(by: i64) -> i64 {\n    10 / by\n}",
        ),
    ];
    let output = execute(&files);
    let report = String::from_utf8_lossy(&output.stderr);
    assert!(
        report.contains("DivideByZero (202) at shares.hew:3:"),
        "{report}"
    );
}

#[test]
fn mistakes_are_diagnostics() {
    let scratch = tempfile::tempdir().expect("scratch directory");
    for (source, kind) in [
        ("fn main() { let x: i64 = \"text\"; }", "E_TYPE_MISMATCH"),
        ("pub fn helper() {}", "E_NO_MAIN"),
    ] {
        let compiled = compile(scratch.path(), &[("main.hew", source)]);
        assert!(compiled.module.is_none(), "{source}");
        assert!(
            compiled.diagnostics.iter().any(|found| found.kind == kind),
            "{source}: {:?}",
            compiled.diagnostics
        );
    }
}

#[test]
fn a_module_that_is_not_the_runtime_is_refused() {
    let error = Compiler::new(b"\0asm\x01\0\0\0", Path::new(".")).expect_err("no identity");
    assert_eq!(error, "this is not a Hew runtime module");
}

/// Android's runtime handles SIGSEGV and SIGQUIT itself, so a library that
/// replaced its handlers would crash the app.
#[cfg(all(feature = "lld", target_os = "linux"))]
#[test]
fn the_app_keeps_its_signal_handlers() {
    let caught = || {
        std::fs::read_to_string("/proc/self/status")
            .expect("process status")
            .lines()
            .find(|line| line.starts_with("SigCgt"))
            .map(str::to_owned)
    };
    let before = caught();
    let scratch = tempfile::tempdir().expect("scratch directory");
    let compiled = compile(scratch.path(), &[("main.hew", "fn main() {}")]);
    assert!(compiled.module.is_some(), "{:?}", compiled.diagnostics);
    assert_eq!(caught(), before);
}
