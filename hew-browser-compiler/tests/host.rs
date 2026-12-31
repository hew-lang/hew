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
    let bad = compiler
        .compile("fn main() { println(missing); }")
        .unwrap_err();
    assert!(bad.contains("missing") && bad.contains("main.hew"), "{bad}");
    for (name, expected) in [("milestone", 0), ("overflow", 1)] {
        let path = std::path::PathBuf::from(format!("test/{name}.hew"));
        let bytes = compiler
            .compile(&fs::read_to_string(&path).unwrap())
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
