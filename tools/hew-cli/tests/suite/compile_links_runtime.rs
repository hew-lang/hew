/// Integration tests for `hew tool compile` native linking.
///
/// These tests verify that `cmd_compile` routes the native link step
/// through `link::link_executable`, which resolves `libhew.a` (the combined
/// runtime + stdlib staticlib) and applies the per-platform link plan.
///
/// The fixture used here (`01-arith.hew`) does not exercise pipes or
/// sockets; it is a plain arithmetic program that only needs the native
/// link plan to succeed.
///
/// Linux coverage for `-lpthread -ldl -lm -lrt` requires Docker validation;
/// see `feedback_test_linux_docker`. The link plan is codified in
/// `target::NativeLinkPlan` and applied unconditionally by
/// `link::link_executable` — the test here exercises the macOS path.
use crate::support;

use std::process::Command;

use support::{describe_output, hew_binary, repo_root, require_codegen};

/// The driver and runtime DLL share a Cargo profile but own different debug
/// identities. Each PE image must name a PDB that is available beside it.
#[test]
#[cfg(all(target_os = "windows", target_env = "msvc"))]
fn compiler_and_runtime_keep_distinct_pdb_sidecars() {
    use object::Object;
    use std::path::Path;

    fn sidecar_identity(image: &Path, expected_name: &str) -> hew_symbolize::BuildId {
        let bytes = std::fs::read(image).expect("read PE image");
        let object = object::File::parse(bytes.as_slice()).expect("parse PE image");
        let info = object
            .pdb_info()
            .expect("read CodeView")
            .expect("PE PDB identity");
        let path = Path::new(std::str::from_utf8(info.path()).expect("PDB path is UTF-8"));
        assert_eq!(
            path.file_name().unwrap(),
            expected_name,
            "{}",
            image.display()
        );
        let sidecar = image.with_file_name(expected_name);
        let image_symbols = hew_symbolize::Symbolizer::open(image).expect("open PE symbols");
        let pdb_symbols = hew_symbolize::Symbolizer::open(&sidecar).expect("open adjacent PDB");
        let image_id = image_symbols.build_id().expect("PE build identity");
        assert_eq!(
            Some(image_id),
            pdb_symbols.build_id(),
            "{}",
            sidecar.display()
        );
        image_id.clone()
    }

    require_codegen();
    let compiler = hew_binary();
    let runtime = compiler.with_file_name("hew_native.dll");
    let compiler_pdb = sidecar_identity(&compiler, "hew.pdb");
    let runtime_pdb = sidecar_identity(&runtime, "hew_native.pdb");
    assert_ne!(compiler_pdb, runtime_pdb);
}

/// Compile `source` to a native binary and return its path (kept alive by the
/// returned `TempDir`). Mirrors the `hew tool compile --emit-dir` + `native:` stdout
/// parsing used by `compile_native_link_produces_runnable_binary`.
fn compile_to_native(source: &str) -> (tempfile::TempDir, std::path::PathBuf) {
    let emit_dir = tempfile::Builder::new()
        .prefix("wire-decode-trap-")
        .tempdir()
        .expect("create temp dir for compile output");
    let src_path = emit_dir.path().join("prog.hew");
    std::fs::write(&src_path, source).expect("write source");

    let compile_output = Command::new(hew_binary())
        .args([
            "tool",
            "compile",
            "--emit-dir",
            emit_dir.path().to_str().expect("emit dir is valid UTF-8"),
            src_path.to_str().expect("source path is valid UTF-8"),
        ])
        .current_dir(repo_root())
        .output()
        .expect("invoke hew tool compile");
    assert!(
        compile_output.status.success(),
        "hew tool compile failed:\n{}",
        describe_output(&compile_output),
    );
    let stdout = String::from_utf8_lossy(&compile_output.stdout);
    let binary_path = stdout
        .lines()
        .find_map(|line| line.strip_prefix("native: "))
        .unwrap_or_else(|| panic!("hew tool compile stdout had no `native:` line:\n{stdout}"));
    (emit_dir, std::path::PathBuf::from(binary_path))
}

/// A GNU C driver may provide compiler builtins without an unwinder. The GNU
/// runtime archive still needs Rust's unwind ABI, so Hew links it explicitly.
#[test]
#[cfg(all(target_os = "linux", target_env = "gnu"))]
fn native_link_supplies_the_runtime_unwinder() {
    use std::os::unix::fs::PermissionsExt;

    require_codegen();
    let dir = tempfile::tempdir().expect("link fixture directory");
    let driver = dir.path().join("clang-no-unwind");
    std::fs::write(
        &driver,
        "#!/bin/sh\nexec clang --rtlib=libgcc --unwindlib=none \"$@\"\n",
    )
    .expect("write C driver");
    std::fs::set_permissions(&driver, std::fs::Permissions::from_mode(0o755))
        .expect("make C driver executable");
    let output = dir.path().join("program");
    let build = Command::new(hew_binary())
        .env("HEW_CC", &driver)
        .arg("build")
        .arg(repo_root().join("tests/vertical-slice/accept/01-arith.hew"))
        .arg("-o")
        .arg(&output)
        .current_dir(repo_root())
        .output()
        .expect("compile with a C driver that omits its unwinder");
    assert!(build.status.success(), "{}", describe_output(&build));
    let run = Command::new(&output).output().expect("run linked Hew code");
    assert_eq!(run.status.code(), Some(7), "{}", describe_output(&run));
}

/// `hew tool compile` on a trivial arithmetic program links without
/// error and produces a binary that runs to completion.
///
/// This test exercises the full path:
/// - Codegen emits a native `.o` object in-process through LLVM.
/// - `cmd_compile` calls `link::link_executable` with the host
///   `TargetSpec`, which resolves `libhew.a` and applies the platform
///   link plan.
/// - The produced binary runs and exits with the expected non-zero code
///   (3 + 4 = 7 from the fixture).
///
/// A raw `cc <obj> -o <bin>` invocation with no `-l` flags would leave any
/// program referencing runtime symbols with undefined-symbol linker errors.
#[test]
fn compile_native_link_produces_runnable_binary() {
    require_codegen();

    let fixture = repo_root().join("tests/vertical-slice/accept/01-arith.hew");
    assert!(fixture.exists(), "fixture not found: {}", fixture.display());

    let emit_dir = tempfile::Builder::new()
        .prefix("compile-link-test-")
        .tempdir()
        .expect("create temp dir for compile output");

    let fixture_str = fixture.to_str().expect("fixture path is valid UTF-8");
    let emit_dir_str = emit_dir.path().to_str().expect("emit dir is valid UTF-8");

    // Compile the fixture to a native binary. Native is the default target.
    let compile_output = Command::new(hew_binary())
        .args(["tool", "compile", "--emit-dir", emit_dir_str, fixture_str])
        .current_dir(repo_root())
        .output()
        .expect("invoke hew tool compile");

    assert!(
        compile_output.status.success(),
        "hew tool compile failed:\n{}",
        describe_output(&compile_output),
    );

    // Locate the binary path from the `native: <path>` line on stdout.
    let stdout = String::from_utf8_lossy(&compile_output.stdout);
    let binary_path = stdout
        .lines()
        .find_map(|line| line.strip_prefix("native: "))
        .unwrap_or_else(|| {
            panic!("hew tool compile stdout did not contain a `native:` line:\n{stdout}")
        });

    assert!(
        !stdout.lines().any(|line| line.starts_with("wasm:")),
        "{stdout}"
    );
    // The reported file must carry the host suffix, including .exe on Windows.
    assert_eq!(
        std::path::Path::new(binary_path).file_name(),
        hew_testutil::compiled_binary_path(emit_dir.path(), "01-arith").file_name(),
        "{stdout}"
    );

    let run_output = Command::new(binary_path)
        .output()
        .unwrap_or_else(|e| panic!("failed to run compiled binary {binary_path}: {e}"));

    // The fixture returns `a + b` (3 + 4 = 7). The exit code confirms the
    // arithmetic ran correctly inside the binary.
    assert_eq!(
        run_output.status.code(),
        Some(7),
        "compiled binary exited with unexpected code; expected 7 (3+4)\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&run_output.stdout),
        String::from_utf8_lossy(&run_output.stderr),
    );
}

/// A `cbor.decode<Type>(bytes)` on a valid encoding round-trips: the
/// fields reconstruct correctly and the program runs to a clean exit. Guards
/// the non-null (success) arm of the decode call-site lowering against the
/// null-branch fix regressing the happy path.
#[test]
fn wire_decode_valid_bytes_round_trips() {
    require_codegen();
    let (_emit_dir, binary_path) = compile_to_native(
        "import std.encoding.cbor;\n\n#[wire]\ntype Point {\n    x: i64 @1;\n    y: i64 @2;\n}\n\nfn main() -> i64 {\n    let p = Point { x: 7, y: 35 };\n    match cbor.decode<Point>(cbor.encode(p)) {\n        .Ok(p2) => p2.x + p2.y,\n        .Err(_) => 1,\n    }\n}\n",
    );
    let run_output = Command::new(&binary_path)
        .output()
        .unwrap_or_else(|e| panic!("failed to run {}: {e}", binary_path.display()));
    // 7 + 35 = 42 confirms both fields survived the round-trip.
    assert_eq!(
        run_output.status.code(),
        Some(42),
        "valid wire decode must round-trip to 42 (7+35)\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&run_output.stdout),
        String::from_utf8_lossy(&run_output.stderr),
    );
}

/// A `cbor.decode<Type>(bytes)` on MALFORMED bytes (an empty buffer that is
/// not a valid encoding) returns `Err(wire.DecodeError)` the program can
/// match on: no trap, no fault line, and never a SIGSEGV from reading a
/// partial reconstruction.
#[test]
fn wire_decode_malformed_bytes_is_a_recoverable_err() {
    require_codegen();
    let (_emit_dir, binary_path) = compile_to_native(
        "import std.encoding.cbor;\n\n#[wire]\ntype Point {\n    x: i64 @1;\n    y: i64 @2;\n}\n\nfn main() -> i64 {\n    let b: bytes = bytes.new();\n    match cbor.decode<Point>(b) {\n        .Ok(p) => p.x + p.y,\n        .Err(_) => 42,\n    }\n}\n",
    );
    let run_output = Command::new(&binary_path)
        .output()
        .unwrap_or_else(|e| panic!("failed to run {}: {e}", binary_path.display()));
    assert_eq!(
        run_output.status.code(),
        Some(42),
        "malformed wire decode must surface as Err and take the recovery arm\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&run_output.stdout),
        String::from_utf8_lossy(&run_output.stderr),
    );
    assert!(
        !String::from_utf8_lossy(&run_output.stderr).contains("WireDecodeFailed"),
        "a recoverable decode failure must not raise a fault"
    );
}

/// `hew env --link-args` is all a C program needs beside a Hew object.
#[test]
#[cfg(unix)]
fn printed_link_args_link_a_c_program_with_a_hew_object() {
    require_codegen();

    let dir = support::tempdir();
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    write(
        "lib.hew",
        "#[export]\npub fn report(n: i64) -> i64 { println(f\"hew got {n}\"); n * 2 }\n",
    );
    write(
        "main.c",
        "#include <stdint.h>\nextern int64_t report(int64_t);\nint main(void) { return (int)report(21); }\n",
    );
    let run = |program: &std::path::Path, args: &[&str]| {
        Command::new(program)
            .args(args)
            .current_dir(dir.path())
            .output()
            .unwrap_or_else(|error| panic!("run {}: {error}", program.display()))
    };

    let build = run(
        &hew_binary(),
        &["build", "lib.hew", "--emit-obj", "-o", "lib.o"],
    );
    assert!(build.status.success(), "{}", describe_output(&build));
    // Even a checkout without spaces must exercise a quoted archive path.
    let install = dir.path().join("Hew's local $build");
    std::fs::create_dir(&install).unwrap();
    let compiler = hew_binary();
    let library = hew_testutil::ensure_hew_lib_built().unwrap();
    for (file, name) in [(&compiler, "hew"), (&library, "libhew_native.a")] {
        let dest = install.join(name);
        if std::fs::hard_link(file, &dest).is_err() {
            std::fs::copy(file, dest).unwrap();
        }
    }
    let link = run(
        "sh".as_ref(),
        &[
            "-ec",
            r#"libs=$("$1" env --link-args)
               eval "cc main.c lib.o $libs -o main""#,
            "link",
            install.join("hew").to_str().unwrap(),
        ],
    );
    assert!(link.status.success(), "{}", describe_output(&link));

    let output = run(&dir.path().join("main"), &[]);
    assert_eq!(
        output.status.code(),
        Some(42),
        "{}",
        describe_output(&output)
    );
    assert_eq!(output.stdout, b"hew got 21\n");
}

#[test]
#[cfg(unix)]
fn pasted_repair_test_and_dependency_commands_keep_their_paths() {
    require_codegen();
    let dir = support::tempdir();
    let root = dir.path();
    let file = "a pilot's $fees.hew";
    std::fs::write(root.join(file), "fn main() { let v = [1, 2]; println(v.len() == 0); }\n#[test]\nfn test_charge() { assert(2 == 3); }\n").unwrap();
    let invoke = |args: &[&str]| {
        Command::new(hew_binary())
            .args(args)
            .current_dir(root)
            .output()
            .unwrap()
    };
    let paste = |output: &std::process::Output, prefix: &str| {
        let text = describe_output(output);
        let command = text
            .lines()
            .find_map(|line| {
                let (_, args) = line.split_once(prefix)?;
                Some(args.split('`').next().unwrap().trim())
            })
            .unwrap_or_else(|| panic!("{text}"));
        Command::new("sh")
            .current_dir(root)
            .args(["-c", &format!("exec \"$1\" {command}"), "paste"])
            .arg(hew_binary())
            .output()
            .unwrap()
    };
    let fix = paste(&invoke(&["check", file]), "`hew ");
    assert!(fix.status.success(), "{}", describe_output(&fix));
    assert!(invoke(&["check", "-D", "len_zero_comparison", file])
        .status
        .success());

    let replay = paste(&invoke(&["test", file]), "reproduce: hew ");
    assert!(!replay.status.success());
    assert!(
        describe_output(&replay).contains("2 == 3"),
        "{}",
        describe_output(&replay)
    );

    std::fs::create_dir_all(root.join("local packages/fees")).unwrap();
    std::fs::write(
        root.join("local packages/hew.toml"),
        "[workspace]\nmembers = [\"fees\"]\n",
    )
    .unwrap();
    for (path, name) in [
        ("hew.toml", "app"),
        ("local packages/fees/hew.toml", "fees"),
    ] {
        std::fs::write(
            root.join(path),
            format!("[package]\nname = \"{name}\"\nversion = \"1.0.0\"\n"),
        )
        .unwrap();
    }
    let add = paste(&invoke(&["add", "--path", "local packages"]), "`hew ");
    assert!(add.status.success(), "{}", describe_output(&add));
    assert!(invoke(&["pkg", "install", "--offline"]).status.success());
}

#[test]
#[cfg(any(target_os = "macos", all(windows, target_env = "msvc")))]
fn unsupported_split_debug_preserves_the_previous_build() {
    let dir = support::tempdir();
    let binary = hew_testutil::compiled_binary_path(dir.path(), "old app");
    std::fs::write(&binary, b"last good build").unwrap();
    std::fs::write(dir.path().join("main.hew"), "fn main() { println(19); }\n").unwrap();
    let output = Command::new(hew_binary())
        .current_dir(dir.path())
        .args(["build", "-g", "--split-debug", "main.hew", "-o"])
        .arg(&binary)
        .output()
        .unwrap();
    assert_eq!(
        output.status.code(),
        Some(2),
        "{}",
        describe_output(&output)
    );
    assert!(String::from_utf8_lossy(&output.stderr).contains("--split-debug"));
    assert_eq!(std::fs::read(binary).unwrap(), b"last good build");
}
