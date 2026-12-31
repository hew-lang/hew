//! `hew debug symbolize` on real `hew build -g` binaries at O0 and O2: a Hew
//! function's address resolves to its source file and line, an address no
//! symbols cover prints `??`, and a binary from another build is refused.
//!
//! Windows images carry no COFF symbol table to find the probe address in;
//! the PDB path is covered by `hew-symbolize`'s own tests.
#![cfg(not(windows))]

use crate::support;

use std::path::Path;
use std::process::Command;

use object::{Object, ObjectSymbol};
use support::{hew_binary, require_codegen, tempdir};

// `level2` is called from three sites and its body is too large to inline,
// so an optimized build keeps it as a function with its own symbol.
const SOURCE: &str = "\
fn level2(x: i64) -> i64 {
    let y = x * 3;
    println(y);
    println(y + 1);
    println(y + 2);
    println(y + 3);
    println(y + 4);
    println(y + 5);
    println(y + 6);
    println(y + 7);
    y + 1
}

fn main() -> i64 {
    println(level2(4));
    println(level2(5));
    println(level2(6));
    0
}
";

/// The file address of `level2`, as `nm` prints it.
fn level2_address(binary: &Path) -> u64 {
    let data = std::fs::read(binary).expect("read binary");
    let file = object::File::parse(&*data).expect("parse binary");
    file.symbols()
        .find(|symbol| {
            symbol
                .name()
                .is_ok_and(|name| name.ends_with("__hew_fn_level2"))
        })
        .expect("level2 has a symbol")
        .address()
}

fn build(dir: &Path, release: bool) -> std::path::PathBuf {
    let src = dir.join("p.hew");
    std::fs::write(&src, SOURCE).expect("write source");
    let binary = hew_testutil::compiled_binary_path(dir, "p");
    let mut command = Command::new(hew_binary());
    command.arg("build").arg("-g");
    if release {
        command.arg("--release");
    }
    let output = command
        .arg(&src)
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("run hew build");
    assert!(
        output.status.success(),
        "hew build failed:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    binary
}

fn symbolize(binary: &Path, args: &[String]) -> std::process::Output {
    Command::new(hew_binary())
        .args(["debug", "symbolize"])
        .arg(binary)
        .args(args)
        .output()
        .expect("run hew debug symbolize")
}

fn names_level2_in_source(release: bool) {
    require_codegen();
    let dir = tempdir();
    let binary = build(dir.path(), release);
    let start = format!("{:#x}", level2_address(&binary));
    let output = symbolize(&binary, std::slice::from_ref(&start));
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(stdout.contains("level2 at "), "{stdout}");
    assert!(stdout.contains("p.hew:1"), "{stdout}");

    // Far outside the image: no symbols cover it.
    let output = symbolize(&binary, &["0x7fff00000000".into()]);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "0x7fff00000000 ??\n"
    );

    // A frame recorded by another build is refused, not misattributed. The
    // binary may have no build id of its own (a FreeBSD link without
    // --build-id), so only the refusal and the expected id are fixed.
    let output = symbolize(&binary, &[start, "--build-id=00112233".into()]);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(stderr.contains("00112233"), "{stderr}");
}

#[test]
fn debug_build_resolves_a_hew_function_to_its_source() {
    names_level2_in_source(false);
}

#[test]
fn optimized_debug_build_resolves_a_hew_function_to_its_source() {
    names_level2_in_source(true);
}

#[test]
fn debug_build_resolves_imported_function_to_its_own_source() {
    require_codegen();
    let dir = tempdir();
    let src = dir.path().join("main.hew");
    let imported = dir.path().join("helper.hew");
    std::fs::write(
        &src,
        "import helper;\n\nfn main() {\n    println(helper.triple(7));\n    println(helper.triple(8));\n    println(helper.triple(9));\n}\n",
    )
    .unwrap();
    // Three call sites and a body too large to inline keep `triple` a
    // function of its own in the optimized build.
    std::fs::write(&imported, "// imported module\n\npub fn triple(x: i64) -> i64 {\n    let value = x * 3;\n    println(value + 1);\n    println(value + 2);\n    println(value + 3);\n    println(value + 4);\n    println(value + 5);\n    println(value + 6);\n    println(value + 7);\n    value + 1\n}\n").unwrap();
    let imported = imported.canonicalize().unwrap();
    let source_dir = dir.path().canonicalize().unwrap();

    for optimized in [false, true] {
        let binary =
            hew_testutil::compiled_binary_path(dir.path(), if optimized { "opt" } else { "debug" });
        let mut command = Command::new(hew_binary());
        command.args(["build", "-g"]);
        if optimized {
            command.args(["--opt-level", "2"]);
            command
                .arg("--remap-path-prefix")
                .arg(format!("{}=/virtual/source", source_dir.display()));
        }
        let result = command.arg(&src).arg("-o").arg(&binary).output().unwrap();
        assert!(
            result.status.success(),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
        let data = std::fs::read(&binary).unwrap();
        let object = object::File::parse(&*data).unwrap();
        let symbol = object
            .symbols()
            .find(|symbol| {
                symbol
                    .name()
                    .is_ok_and(|name| name.ends_with("__hew_fn_helper$triple"))
            })
            .expect("imported function symbol");
        let address = symbol.address();
        let result = symbolize(&binary, &[format!("{address:#x}")]);
        let stdout = String::from_utf8_lossy(&result.stdout);
        assert!(
            result.status.success(),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
        assert!(stdout.contains("helper.triple at "), "{stdout}");
        let expected = if optimized {
            "/virtual/source/helper.hew:3".to_owned()
        } else {
            format!("{}:3", imported.display())
        };
        assert!(stdout.contains(&expected), "{stdout}");
        if !optimized {
            // Check body locations too, not just the subprogram declaration.
            // Mach-O does not record symbol sizes, so bound the probe even
            // when the object reader reports zero. Match the function name
            // below as well as the line to exclude neighbouring functions.
            let addresses: Vec<_> = (0..symbol.size().clamp(1024, 8192))
                .step_by(4)
                .map(|offset| format!("{:#x}", address + offset))
                .collect();
            let result = symbolize(&binary, &addresses);
            let stdout = String::from_utf8_lossy(&result.stdout);
            assert!(
                result.status.success(),
                "{}",
                String::from_utf8_lossy(&result.stderr)
            );
            for line in [4, 5] {
                assert!(
                    stdout
                        .lines()
                        .any(|frame| frame.contains("helper.triple at ")
                            && frame.contains(&format!("{}:{line}", imported.display()))),
                    "{stdout}"
                );
            }
        }
    }
}

// The optimizer inlines the first call of `level2` into `main`; the
// panic happens in the recursive call, which keeps a frame of its own.
const PANICS: &str = "\
fn level2(x: i64, depth: i64) -> i64 {
    if x > 3 && depth > 0 {
        panic(\"too big\");
    }
    if depth == 0 { return level2(x, depth + 1); }
    x
}

fn main() -> i64 {
    for x in 0..8 { println(level2(x, 0)); }
    0
}
";

/// A release build without `-g` keeps no symbol table, only the Hew tables:
/// the runtime names the failing frame and site from them, and `hew
/// symbolize` resolves the recorded frame from them too.
#[test]
fn stripped_release_build_resolves_frames_from_the_hew_tables() {
    require_codegen();
    let dir = tempdir();
    let src = dir.path().join("p.hew");
    std::fs::write(&src, PANICS).expect("write source");
    let binary = hew_testutil::compiled_binary_path(dir.path(), "p");
    let output = Command::new(hew_binary())
        .args(["build", "--release"])
        .arg(&src)
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("run hew build");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );

    let log = dir.path().join("failures.ndjson");
    let run = Command::new(&binary)
        .env("HEW_BACKTRACE", "1")
        .env("HEW_FAILURE_LOG", &log)
        .output()
        .expect("run program");
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(
        stderr.contains("hew: failure: UserPanic (212) at "),
        "{stderr}"
    );
    assert!(stderr.contains("p.hew:3:15: too big"), "{stderr}");
    let record: serde_json::Value = serde_json::from_str(
        std::fs::read_to_string(&log)
            .expect("failure log")
            .lines()
            .next()
            .expect("one record"),
    )
    .expect("record parses");
    // The recursive call at x=4 faults in a frame of its own.
    let frame = record["frames"]
        .as_array()
        .expect("frames")
        .iter()
        .find(|frame| frame["hew_fn"] == "level2")
        .unwrap_or_else(|| panic!("missing child frame: {record}"));
    assert!(stderr.contains("hew:   at level2 ("), "{stderr}");
    assert!(stderr.contains("p.hew:1)"), "{stderr}");
    let output = symbolize(
        &binary,
        &[
            frame["pc"].as_str().expect("pc").to_owned(),
            format!("--base={}", record["build"]["image_base"].as_str().unwrap()),
            "--return-addresses".to_owned(),
        ],
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("level2 at "), "{stdout}");
    assert!(stdout.contains("p.hew:1"), "{stdout}");
}

/// The compact table only describes physical frames; DWARF additionally
/// expands an optimized physical frame into the source calls it inlined.
#[test]
#[cfg(not(target_env = "msvc"))]
fn optimized_debug_build_resolves_inlined_source_frames() {
    require_codegen();
    let dir = tempdir();
    let src = dir.path().join("inline.hew");
    std::fs::write(
        &src,
        "fn square(x: i64) -> i64 { x * x }\nfn main() { for x in 0..1000 { println(square(x)); } }\n",
    )
    .expect("write source");
    let binary = hew_testutil::compiled_binary_path(dir.path(), "inline");
    let build = Command::new(hew_binary())
        .args(["build", "--release", "-g"])
        .arg(&src)
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("build optimized debug program");
    assert!(
        build.status.success(),
        "{}",
        String::from_utf8_lossy(&build.stderr)
    );
    // Find an actual instruction inside an inlined `square` body; its address
    // is target-dependent. A multiply by a variable survives the optimizer,
    // where `x * 2` would be strength-reduced into the loop counter.
    // The loop is too long to unroll, which would fold each product.
    let data = std::fs::read(&binary).expect("read optimized image");
    let image = object::File::parse(&*data).expect("parse optimized image");
    let symbols = hew_symbolize::Symbolizer::open(&binary).expect("open debug information");
    // Mach-O symbols carry no size, so a body ends where the next symbol
    // starts. Mach-O names also carry the C prefix underscore.
    let mut starts: Vec<u64> = image
        .symbols()
        .filter(object::ObjectSymbol::is_definition)
        .map(|symbol| symbol.address())
        .collect();
    starts.sort_unstable();
    let address = image
        .symbols()
        .filter(|symbol| {
            symbol
                .name()
                .is_ok_and(|name| name.trim_start_matches('_').starts_with("hew_main_body"))
        })
        .flat_map(|symbol| {
            let start = symbol.address();
            let end = if symbol.size() > 0 {
                start + symbol.size()
            } else {
                starts
                    .iter()
                    .copied()
                    .find(|&next| next > start)
                    .unwrap_or(start + 8192)
            };
            start..end
        })
        .find(|&pc| {
            let frame = hew_symbolize::Frame {
                pc,
                image_base: symbols.static_base(),
                build_id: None,
                return_address: false,
            };
            let locations = symbols.symbolize(&frame).expect("symbolize instruction");
            locations.first().and_then(|at| at.function.as_deref()) == Some("square")
                && locations
                    .iter()
                    .skip(1)
                    .any(|at| at.function.as_deref() == Some("main"))
        })
        .expect("optimized image contains square inlined into main");
    let output = symbolize(&binary, &[format!("{address:#x}")]);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("square at "), "{stdout}");
    assert!(stdout.contains("(inlined)"), "{stdout}");
    assert!(stdout.contains("main at "), "{stdout}");
}

/// Runtime sites use source-character columns, including after multibyte text.
#[test]
fn failure_site_column_counts_unicode_characters() {
    require_codegen();
    let dir = tempdir();
    let source = "fn main() { println(\"é🦀\"); panic(\"boom\"); }\n";
    let src = dir.path().join("unicode.hew");
    std::fs::write(&src, source).expect("write source");
    let binary = hew_testutil::compiled_binary_path(dir.path(), "unicode");
    let build = Command::new(hew_binary())
        .args(["build", "--release"])
        .arg(&src)
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("build program");
    assert!(
        build.status.success(),
        "{}",
        String::from_utf8_lossy(&build.stderr)
    );
    let run = Command::new(binary).output().expect("run program");
    assert!(!run.status.success());
    let offset = source.find("\"boom\"").unwrap();
    let column = source[..offset].chars().count() + 1;
    let stderr = String::from_utf8_lossy(&run.stderr);
    assert!(
        stderr.contains(&format!("unicode.hew:1:{column}: boom")),
        "{stderr}"
    );
}

#[test]
fn full_panic_trace_resolves_the_call_inside_the_named_frame() {
    require_codegen();
    let dir = tempdir();
    let source = dir.path().join("dock fee.hew");
    let binary = dir.path().join("dock fee");
    std::fs::write(&source, "fn charge() {\n    println(1);\n    panic(\"negative fee\");\n}\nfn main() { charge(); }\n").unwrap();
    let built = Command::new(hew_binary())
        .args(["build", "-g"])
        .arg(source)
        .arg("-o")
        .arg(&binary)
        .output()
        .unwrap();
    assert!(
        built.status.success(),
        "{}",
        support::describe_output(&built)
    );
    let run = Command::new(&binary)
        .env("HEW_BACKTRACE", "full")
        .output()
        .unwrap();
    assert!(!run.status.success());
    let trace = String::from_utf8(run.stderr).unwrap();
    assert!(trace.contains("dock fee.hew:3:"), "{trace}");
    let frame = trace
        .lines()
        .find(|line| line.contains("at charge ("))
        .unwrap_or_else(|| panic!("{trace}"));
    assert!(
        frame.contains("declared at") && frame.contains("dock fee.hew:1)"),
        "{trace}"
    );
    let pc = frame.split_whitespace().last().unwrap();
    let base = trace
        .lines()
        .find_map(|line| line.split_once(" base "))
        .unwrap()
        .1;
    let output = symbolize(
        &binary,
        &[
            pc.into(),
            format!("--base={base}"),
            "--return-addresses".into(),
        ],
    );
    assert!(
        output.status.success(),
        "{}",
        support::describe_output(&output)
    );
    let location = String::from_utf8(output.stdout).unwrap();
    assert!(
        location.contains("charge at ") && location.contains("dock fee.hew:3"),
        "{location}"
    );
}
