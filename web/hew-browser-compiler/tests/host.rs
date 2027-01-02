//! Run with make browser-compiler-test. The compiler itself needs no JS engine.
use hew_browser_compiler::Compiler;
use hew_cabi::wasm_side::{with_custom_section, RUNTIME_SECTION};
use std::{
    fs,
    path::Path,
    process::{Command, Output},
};

#[test]
fn refuses_missing_and_ambiguous_runtime_ids() {
    let empty = b"\0asm\x01\0\0\0";
    let missing = Compiler::new(empty).err().unwrap();
    assert!(missing.contains(RUNTIME_SECTION), "{missing}");
    let once = with_custom_section(empty.to_vec(), RUNTIME_SECTION, b"first");
    let twice = with_custom_section(once, RUNTIME_SECTION, b"second");
    assert!(Compiler::new(&twice).err().unwrap().contains("duplicate"));
}

fn run(cmd: &str, args: &[&Path]) -> Output {
    Command::new("timeout")
        .args(["-k", "10", "90", cmd])
        .args(args)
        .output()
        .unwrap()
}

fn hosted(runtime: &Path, program: &Path) -> Output {
    run(
        "node",
        &[
            Path::new("../hew-wasm-host/bin/hew-wasm-run.mjs"),
            Path::new("--runtime"),
            runtime,
            Path::new("--time-limit-ms"),
            Path::new("30000"),
            program,
        ],
    )
}

#[test]
#[ignore = "needs the runtime built by make browser-compiler-test"]
fn host_rejects_a_different_build_before_running_main() {
    let runtime_path = std::env::var("HEW_TEST_RUNTIME").unwrap();
    let mut runtime = fs::read(&runtime_path).unwrap();
    let compiler = Compiler::new(&runtime).unwrap();
    let program = compiler
        .compile(r#"fn main() { println("started"); }"#)
        .bytes
        .unwrap();
    let offset = wasmparser::Parser::new(0)
        .parse_all(&runtime)
        .find_map(|p| match p.unwrap() {
            wasmparser::Payload::CustomSection(s) if s.name() == RUNTIME_SECTION => {
                Some(usize::try_from(s.data_offset()).unwrap())
            }
            _ => None,
        })
        .unwrap();
    runtime[offset] ^= 1;
    let dir = tempfile::tempdir().unwrap();
    let other = dir.path().join("other.wasm");
    let side = dir.path().join("main.wasm");
    fs::write(&other, runtime).unwrap();
    fs::write(&side, program).unwrap();
    let result = hosted(&other, &side);
    assert!(
        !result.status.success() && result.stdout.is_empty(),
        "{result:?}"
    );
    assert!(
        String::from_utf8_lossy(&result.stderr).contains("program needs"),
        "{result:?}"
    );
}

#[test]
#[ignore = "needs the matching hew and hew_runtime.wasm built by make browser-compiler-test"]
fn compile_and_compare_with_native() {
    let runtime_path = std::env::var("HEW_TEST_RUNTIME").unwrap();
    let runtime = fs::read(&runtime_path).unwrap();
    let compiler = Compiler::new(&runtime).unwrap();
    let dir = tempfile::tempdir().unwrap();
    let program = dir.path().join("program.wasm");
    let hew = std::env::var("HEW_TEST_CLI").unwrap();
    let bad = compiler.compile("fn main() { println(missing); }");
    assert!(bad.bytes.is_none());
    assert!(bad.diagnostics.iter().any(|d| d.severity == "error"
        && d.message.contains("missing")
        && d.start_offset == 20
        && d.end_offset == 27));
    for (name, expected) in [("milestone", 0), ("overflow", 1), ("loops", 0)] {
        let path = std::path::PathBuf::from(format!("test/{name}.hew"));
        let bytes = compiler
            .compile(&fs::read_to_string(&path).unwrap())
            .bytes
            .unwrap();
        wasmparser::Validator::new().validate_all(&bytes).unwrap();
        fs::write(&program, &bytes).unwrap();
        let native = run(&hew, &[Path::new("run"), &path]);
        let hosted = hosted(Path::new(&runtime_path), &program);
        assert_eq!(native.status.code(), Some(expected), "{native:?}");
        assert_eq!(hosted.status.code(), native.status.code(), "{hosted:?}");
        assert_eq!(hosted.stdout, native.stdout);
        if expected == 1 {
            for output in [native, hosted] {
                assert!(
                    String::from_utf8_lossy(&output.stderr).contains("IntegerOverflow (201)"),
                    "{output:?}"
                );
            }
        }
    }
}

#[test]
#[ignore = "needs the runtime built by make browser-compiler-test"]
fn compile_reports_fixes_and_locates_an_unresolved_import() {
    let runtime = fs::read(std::env::var("HEW_TEST_RUNTIME").unwrap()).unwrap();
    let compiler = Compiler::new(&runtime).unwrap();
    let source =
        "fn main() { let xs: Vec<i64> = Vec.new(); for i in 0..xs.len() { let _ = xs[i]; } }";
    let result = compiler.compile(source);
    wasmparser::Validator::new()
        .validate_all(&result.bytes.unwrap())
        .unwrap();
    let lint = result
        .diagnostics
        .iter()
        .find(|d| d.kind == "needless_range_loop")
        .unwrap();
    assert_eq!(lint.severity, "warning");
    assert_eq!(
        lint.source_hash,
        Some(hew_analysis::code_actions::source_hash(source))
    );
    assert!(!lint.fixes.is_empty());

    let tests_only = compiler.compile("#[test] fn adds() { assert(1 + 1 == 2); }");
    assert!(tests_only.bytes.is_none());
    assert!(tests_only
        .diagnostics
        .iter()
        .any(|d| d.kind == "E_NO_MAIN" && d.channel == "user"));
    let source = r#"extern "C" { fn unlinked() -> i64; }
fn main() { unsafe { println(unlinked()); } }"#;
    let rejected = compiler.compile(source);
    assert!(rejected.bytes.is_none());
    let error = rejected
        .diagnostics
        .iter()
        .find(|d| d.phase == "codegen")
        .unwrap();
    assert_eq!(error.severity, "error");
    assert!(error.message.contains("unlinked"), "{}", error.message);
    assert_eq!(error.start_offset, source.rfind("unlinked").unwrap());
    assert_eq!(error.source_module.as_deref(), Some("playground.hew"));
}

#[test]
#[ignore = "needs the runtime built by make browser-compiler-test"]
fn a_project_reports_the_files_it_imports() {
    let runtime = fs::read(std::env::var("HEW_TEST_RUNTIME").unwrap()).unwrap();
    let compiler = Compiler::new(&runtime).unwrap();
    let compile = |entry: &str| {
        let files = [
            ("main.hew", entry),
            ("user/hew.toml", "[package]\nname = \"user\"\n"),
            (
                "user/nav.hew",
                "import user.steps; pub fn go() -> string { steps.go() }",
            ),
            ("user/steps.hew", "pub fn go() -> string { \"MOVE\" }"),
            ("user/spare.hew", "this file is not imported"),
        ];
        compiler.compile_project(
            "main.hew",
            files.iter().map(|(path, _)| (*path).into()).collect(),
            files.iter().map(|(_, text)| (*text).into()).collect(),
        )
    };
    let built =
        compile("import std.io; import user.nav as route; fn main() { println(route.go()); }");
    assert!(
        built.bytes.is_some(),
        "{}",
        serde_json::to_string(&built.diagnostics).unwrap()
    );
    assert_eq!(built.used_files, ["user/nav.hew", "user/steps.hew"]);
    assert!(compile("import user.nav; fn main() { println(missing); }")
        .used_files
        .is_empty());
}

#[test]
#[ignore = "needs the runtime built by make browser-compiler-test"]
fn retained_std_matches_fresh_compilers_after_edits_and_failures() {
    let runtime = fs::read(std::env::var("HEW_TEST_RUNTIME").unwrap()).unwrap();
    let compiler = Compiler::new(&runtime).unwrap();
    compiler.warm_up();
    let root = Path::new("../../examples/playground");
    let manifest: Vec<serde_json::Value> =
        serde_json::from_slice(&fs::read(root.join("manifest.json")).unwrap()).unwrap();
    let failures = [
        "fn main( {",
        "fn main() { println(missing); }",
        r#"extern "C" { fn unlinked() -> i64; }
        fn main() { unsafe { println(unlinked()); } }"#,
    ];
    let check = |source: &str, success| {
        let analysis = hew_wasm::analyze(source).unwrap();
        let actual = compiler.compile(source);
        assert_eq!(analysis, hew_wasm::analyze(source).unwrap());
        let expected = Compiler::new(&runtime).unwrap().compile(source);
        assert_eq!(actual.bytes.is_some(), success, "{source}");
        assert!(
            actual.bytes == expected.bytes,
            "module mismatch for {source}"
        );
        assert_eq!(
            serde_json::to_value(actual.diagnostics).unwrap(),
            serde_json::to_value(expected.diagnostics).unwrap(),
            "{source}"
        );
    };
    for (index, case) in manifest.iter().enumerate() {
        if index % 5 == 0 {
            check(failures[(index / 5) % failures.len()], false);
        }
        let source = fs::read_to_string(root.join(case["source_path"].as_str().unwrap())).unwrap();
        check(&source, true);
    }
    check(
        "fn main() { let xs: Vec<i64> = Vec.new(); for i in 0..xs.len() { let _ = xs[i]; } }",
        true,
    );
    check(include_str!("../test/milestone.hew"), true);
}
