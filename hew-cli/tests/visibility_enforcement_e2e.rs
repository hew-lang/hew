/// Acceptance tests for visibility enforcement.
///
/// Covers the §6 fixture matrix from the plan:
///   - private cross-module → `E_VISIBILITY_PRIVATE`
///   - package cross-package → `E_VISIBILITY_PACKAGE`
///   - pub cross-module / same-module private / same-package package → OK
///   - private type referenced cross-module → `E_VISIBILITY_PRIVATE`
///   - package fn referenced cross-package → `E_VISIBILITY_PACKAGE`
///   - no raw debug payload in the error output
mod support;

use std::fs;
use std::process::Command;
use support::{describe_output, hew_binary, strip_ansi};

/// Set up a two-file module layout and run `hew check` on the main file.
///
/// `module_file` is the name of the depended-on module (e.g. `"mymod"`), which is
/// written to `<tmpdir>/mymod.hew`.  `main_content` references the module via
/// `import mymod;`.  Returns the raw `Output` so callers can inspect stderr.
fn check_with_module(
    module_name: &str,
    module_content: &str,
    main_content: &str,
) -> std::process::Output {
    let dir = support::tempdir();
    fs::write(
        dir.path().join(format!("{module_name}.hew")),
        module_content,
    )
    .expect("write module file");
    fs::write(dir.path().join("main.hew"), main_content).expect("write main file");

    Command::new(hew_binary())
        .arg("check")
        .arg(dir.path().join("main.hew"))
        .output()
        .expect("hew binary must run")
}

// ── negative (reject) cases ──────────────────────────────────────────────────

/// A private function in another module must be rejected with `E_VISIBILITY`.
#[test]
fn private_fn_cross_module_emits_visibility_error() {
    let output = check_with_module(
        "mymod",
        // module: private function
        "fn secret() -> i64 { 42 }\n",
        // main: cross-module call to private fn
        "import mymod;\nfn main() -> i64 { mymod.secret() }\n",
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    assert!(
        !output.status.success(),
        "cross-module call to private fn must be rejected\n{}",
        describe_output(&output),
    );
    assert!(
        stderr.contains("is private to module") || stderr.contains("E_VISIBILITY"),
        "error must mention visibility restriction; got:\n{stderr}",
    );
    assert!(
        stderr.contains("secret"),
        "error must name the symbol; got:\n{stderr}",
    );
}

/// A private type referenced cross-module must be rejected with `E_VISIBILITY`.
#[test]
fn private_type_cross_module_emits_visibility_error() {
    let output = check_with_module(
        "shapes",
        // module: private record type
        "type Point {\n    x: i64;\n    y: i64;\n}\n\npub fn origin() -> i64 {\n    0\n}\n",
        // main: cross-module type reference via qualified name
        "import shapes;\nfn locate(p: shapes.Point) -> i64 { 0 }\nfn main() {}\n",
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    assert!(
        !output.status.success(),
        "cross-module reference to private type must be rejected\n{}",
        describe_output(&output),
    );
    assert!(
        stderr.contains("is private to module") || stderr.contains("E_VISIBILITY"),
        "error must mention visibility restriction; got:\n{stderr}",
    );
    assert!(
        stderr.contains("Point"),
        "error must name the symbol; got:\n{stderr}",
    );
}

/// Visibility error must emit a human-readable message without raw debug payloads.
#[test]
fn visibility_error_has_no_debug_payload() {
    let output = check_with_module(
        "mymod",
        "fn secret() -> i64 { 42 }\n",
        "import mymod;\nfn main() -> i64 { mymod.secret() }\n",
    );

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    // The error must appear (so the fixture is exercising the right path).
    assert!(
        !output.status.success(),
        "private fn must be rejected; got:\n{}",
        describe_output(&output),
    );
    // The diagnostic must use the human-readable message, never raw Rust Debug.
    assert!(
        !stderr.contains("VisibilityViolation"),
        "raw variant names must not appear in stderr; got:\n{stderr}",
    );
    assert!(
        stderr.contains("error[E_VISIBILITY_PRIVATE]:"),
        "the diagnostic must carry its code in the header; got:\n{stderr}",
    );
    assert!(
        !stderr.contains("TypeErrorKind"),
        "TypeErrorKind debug must not appear in stderr; got:\n{stderr}",
    );
    // The human-readable message must be present.
    assert!(
        stderr.contains("is private to module") || stderr.contains("is package-visible"),
        "rendered diagnostic must use human-readable text; got:\n{stderr}",
    );
}

// ── positive (accept) cases ──────────────────────────────────────────────────

/// A pub function must be accessible cross-module without any error.
#[test]
fn pub_fn_cross_module_accepted() {
    let output = check_with_module(
        "math",
        "pub fn add(a: i64, b: i64) -> i64 { a + b }\n",
        "import math;\nfn main() -> i64 { math.add(1, 2) }\n",
    );

    assert!(
        output.status.success(),
        "pub fn must be accessible cross-module\n{}",
        describe_output(&output),
    );
}

/// A private function called within the same module file must be accepted.
#[test]
fn private_fn_same_module_accepted() {
    // Everything in one file (root module context — no cross-module boundary).
    let dir = support::tempdir();
    fs::write(
        dir.path().join("main.hew"),
        "fn helper() -> i64 { 42 }\nfn main() -> i64 { helper() }\n",
    )
    .expect("write main");

    let output = Command::new(hew_binary())
        .arg("check")
        .arg(dir.path().join("main.hew"))
        .output()
        .expect("hew binary must run");

    assert!(
        output.status.success(),
        "private fn within same module must be accepted\n{}",
        describe_output(&output),
    );
}

/// A pub type referenced cross-module must be accepted.
#[test]
fn pub_type_cross_module_accepted() {
    let output = check_with_module(
        "shapes",
        "pub type Point {\n    x: i64;\n    y: i64;\n}\n",
        "import shapes;\nfn locate(p: shapes.Point) -> i64 { 0 }\nfn main() {}\n",
    );

    assert!(
        output.status.success(),
        "pub type must be accessible cross-module\n{}",
        describe_output(&output),
    );
}

// ── package visibility ────────────────────────────────────────────────────────

/// A `package fn` accessed from within the same package must be accepted.
#[test]
fn package_fn_same_package_accepted() {
    // Set up a flat two-module package: both siblings in the same directory,
    // imported by a main file in the same directory.
    // Both modules share one loose compilation unit.
    let dir = support::tempdir();
    fs::write(
        dir.path().join("mod_a.hew"),
        "package fn internal() -> i64 { 7 }\n",
    )
    .expect("write mod_a");
    fs::write(
        dir.path().join("main.hew"),
        "import mod_a;\nfn main() -> i64 { mod_a.internal() }\n",
    )
    .expect("write main");

    let output = Command::new(hew_binary())
        .arg("check")
        .arg(dir.path().join("main.hew"))
        .output()
        .expect("hew binary must run");

    assert!(
        output.status.success(),
        "package fn must be accessible from within the same package\n{}",
        describe_output(&output),
    );
}

/// A `package fn` accessed from a different package must be rejected.
///
/// Layout: main.hew at tmp root (package root);
/// subpkg/helper.hew belongs to a separate manifest-defined package.
/// Cross-package access must emit `E_VISIBILITY_PACKAGE`.
#[test]
fn package_fn_cross_package_rejected() {
    let dir = support::tempdir();
    let subpkg = dir.path().join("subpkg");
    fs::create_dir(&subpkg).expect("create subpkg dir");
    fs::write(
        dir.path().join("hew.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nsubpkg = { path = \"subpkg\", version = \"0.1.0\" }\n",
    )
    .expect("write app manifest");
    fs::write(
        subpkg.join("hew.toml"),
        "[package]\nname = \"subpkg\"\nversion = \"0.1.0\"\n",
    )
    .expect("write dependency manifest");
    fs::write(
        subpkg.join("helper.hew"),
        "package fn secret() -> i64 { 99 }\n",
    )
    .expect("write helper");
    fs::write(
        dir.path().join("main.hew"),
        "import subpkg.helper;\nfn main() -> i64 { helper.secret() }\n",
    )
    .expect("write main");

    let output = Command::new(hew_binary())
        .arg("check")
        .arg(dir.path().join("main.hew"))
        .output()
        .expect("hew binary must run");

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    assert!(
        !output.status.success(),
        "package fn accessed from a different package must be rejected\n{}",
        describe_output(&output),
    );
    assert!(
        stderr.contains("is package-visible") || stderr.contains("E_VISIBILITY"),
        "error must mention package visibility restriction; got:\n{stderr}",
    );
    assert!(
        stderr.contains("secret"),
        "error must name the symbol; got:\n{stderr}",
    );
}

/// A `package type` accessed from the same package must be accepted.
///
/// This verifies that the same-package predicate does not produce
/// false positives for types declared in a sibling module file.
#[test]
fn package_type_same_package_accepted() {
    let dir = support::tempdir();
    fs::write(
        dir.path().join("mod_a.hew"),
        "package type Hidden {\n    value: i64;\n}\n\npub fn make_hidden(v: i64) -> Hidden {\n    Hidden { value: v }\n}\n",
    )
    .expect("write mod_a");
    fs::write(
        dir.path().join("main.hew"),
        "import mod_a;\nfn main() -> i64 { let h: mod_a.Hidden = mod_a.make_hidden(1); 0 }\n",
    )
    .expect("write main");

    let output = Command::new(hew_binary())
        .arg("check")
        .arg(dir.path().join("main.hew"))
        .output()
        .expect("hew binary must run");

    assert!(
        output.status.success(),
        "package type must be accessible from within the same package\n{}",
        describe_output(&output),
    );
}

/// A `package type` referenced from a different package must be rejected.
///
/// Layout: main.hew at tmp root (package root);
/// subpkg/shapes.hew belongs to a separate manifest-defined package.
/// A qualified type reference across the package boundary must emit
/// `E_VISIBILITY_PACKAGE` — the type path's `Package` branch in resolution.rs.
#[test]
fn package_type_cross_package_rejected() {
    let dir = support::tempdir();
    let subpkg = dir.path().join("subpkg");
    fs::create_dir(&subpkg).expect("create subpkg dir");
    fs::write(
        dir.path().join("hew.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\nsubpkg = { path = \"subpkg\", version = \"0.1.0\" }\n",
    )
    .expect("write app manifest");
    fs::write(
        subpkg.join("hew.toml"),
        "[package]\nname = \"subpkg\"\nversion = \"0.1.0\"\n",
    )
    .expect("write dependency manifest");
    fs::write(
        subpkg.join("shapes.hew"),
        "package type Point {\n    x: i64;\n    y: i64;\n}\n\npub fn origin() -> i64 {\n    0\n}\n",
    )
    .expect("write shapes");
    fs::write(
        dir.path().join("main.hew"),
        "import subpkg.shapes;\n\
         fn locate(p: shapes.Point) -> i64 { 0 }\n\
         fn main() {}\n",
    )
    .expect("write main");

    let output = Command::new(hew_binary())
        .arg("check")
        .arg(dir.path().join("main.hew"))
        .output()
        .expect("hew binary must run");

    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));

    assert!(
        !output.status.success(),
        "package type referenced from a different package must be rejected\n{}",
        describe_output(&output),
    );
    assert!(
        stderr.contains("is package-visible") || stderr.contains("E_VISIBILITY"),
        "error must mention package visibility restriction; got:\n{stderr}",
    );
    assert!(
        stderr.contains("Point"),
        "error must name the symbol; got:\n{stderr}",
    );
}

#[test]
fn private_field_note_points_to_the_declaring_peer_file() {
    let dir = support::tempdir();
    let vault = dir.path().join("vault");
    fs::create_dir(&vault).unwrap();
    fs::write(
        dir.path().join("hew.toml"),
        "[package]\nname = \"sample\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::write(
        vault.join("vault.hew"),
        "pub fn get() -> Entry { Entry { value: 7 } }",
    )
    .unwrap();
    let declaration = vault.join("entry.hew");
    fs::write(&declaration, "pub type Entry { private value: i64; }").unwrap();
    let entry = dir.path().join("main.hew");
    fs::write(
        &entry,
        "import sample.vault; fn main() { println(vault.get().value); }",
    )
    .unwrap();

    let result = Command::new(hew_binary())
        .args(["check", "--format", "json"])
        .arg(entry)
        .output()
        .unwrap();
    assert!(!result.status.success());
    let diagnostics: serde_json::Value = serde_json::from_slice(&result.stdout).unwrap();
    let errors = diagnostics.as_array().unwrap();
    assert_eq!(errors.len(), 1, "{diagnostics}");
    assert_eq!(errors[0]["code"], "E_VISIBILITY_PRIVATE");
    assert_eq!(
        std::fs::canonicalize(errors[0]["notes"][0]["file"].as_str().unwrap()).unwrap(),
        std::fs::canonicalize(&declaration).unwrap(),
    );
}

#[test]
fn open_enum_known_variants_cover_sibling_module() {
    let output = check_with_module(
        "palette",
        "#[open] pub enum Colour { Red; Green; }",
        "import palette; fn code(c: palette.Colour) -> i64 { match c { .Red => 1, .Green => 2 } } fn main() {}",
    );
    assert!(output.status.success(), "{}", describe_output(&output));
}

#[test]
fn open_enum_alias_preserves_the_declaring_package() {
    let dir = support::tempdir();
    let dependency = dir.path().join("palette");
    fs::create_dir(&dependency).unwrap();
    fs::write(
        dir.path().join("hew.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n[dependencies]\npalette = { path = \"palette\", version = \"0.1.0\" }\n",
    ).unwrap();
    fs::write(
        dependency.join("hew.toml"),
        "[package]\nname = \"palette\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::write(
        dependency.join("colours.hew"),
        "#[open] pub indirect enum Colour { Red; Green; } pub type Tint = Colour;",
    )
    .unwrap();
    let main = dir.path().join("main.hew");
    let source = "import palette.colours.{Colour as Shade};
        fn code(c: Shade) -> i64 { match c { .Red => 1, .Green => 2 } }
        fn main() {}";
    let check = |text: &str| {
        fs::write(&main, text).unwrap();
        Command::new(hew_binary())
            .arg("check")
            .arg(&main)
            .output()
            .unwrap()
    };
    let refused = check(source);
    let stderr = String::from_utf8_lossy(&refused.stderr);
    assert!(!refused.status.success());
    assert!(
        stderr.contains("E_NON_EXHAUSTIVE_MATCH") && stderr.contains("open enum `Colour`"),
        "{stderr}"
    );
    for alias in [
        "import palette.colours.{Tint};",
        "import palette.colours; type Tint = colours.Colour;",
    ] {
        let result = check(&format!(
            "{alias} fn code(c: Tint) -> i64 {{ match c {{ .Red => 1, other => 2 }} }} fn main() {{}}"
        ));
        let stderr = String::from_utf8_lossy(&result.stderr);
        assert!(
            !result.status.success() && stderr.contains("open enum `Colour`"),
            "{alias}: {stderr}"
        );
    }
    let fixed = check(&source.replace(".Green => 2", ".Green => 2, _ => 0"));
    assert!(fixed.status.success(), "{}", describe_output(&fixed));
}

#[test]
fn unclassified_errors_have_no_other_constructor() {
    for (module, name) in [("fs", "IoError"), ("net", "NetError")] {
        let output = check_with_module(
            "client",
            &format!(
                "import std.{module}; pub fn invalid() {{ let _ = {module}.{name}.Other(7); }}"
            ),
            "import client; fn main() { client.invalid(); }",
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(!output.status.success());
        assert!(
            stderr.contains("E_UNDEFINED_FUNCTION")
                && stderr.contains("Other")
                && stderr.contains(name),
            "{stderr}"
        );
    }
}

/// Write `files` below a fresh directory and return it with the text output
/// of `hew check main.hew`.
fn check_files(files: &[(&str, &str)]) -> (tempfile::TempDir, String) {
    let dir = support::tempdir();
    for (name, content) in files {
        let path = dir.path().join(name);
        fs::create_dir_all(path.parent().expect("file has a directory")).expect("create directory");
        fs::write(path, content).expect("write source");
    }
    let output = Command::new(hew_binary())
        .arg("check")
        .arg("main.hew")
        .current_dir(dir.path())
        .output()
        .expect("hew binary must run");
    let stderr = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    (dir, stderr)
}

/// A module's imports are bound while its importer is checked, so the refusal
/// has to name the module and leave the importer's own names alone.
#[test]
fn private_selective_import_is_reported_in_the_file_that_wrote_it() {
    let (_dir, stderr) = check_files(&[
        (
            "main.hew",
            "import two;\nfn main() {\n    println(two.g());\n    println(area());\n}\n",
        ),
        (
            "two.hew",
            "import shapes.{area};\npub fn g() -> i64 { area() }\n",
        ),
        ("shapes.hew", "fn area() -> i64 { 3 }\n"),
    ]);
    let errors: Vec<_> = stderr
        .lines()
        .filter(|line| line.contains("error["))
        .collect();
    assert_eq!(errors.len(), 2, "{stderr}");
    assert!(
        errors[0].contains("two.hew:1:1: error[E_VISIBILITY_PRIVATE]"),
        "{stderr}"
    );
    assert!(
        errors[1].contains("main.hew:4:13: error[E_UNDEFINED_FUNCTION]"),
        "{stderr}"
    );
    assert!(!stderr.contains("unused import"), "{stderr}");
}

#[test]
fn private_type_import_is_one_error() {
    let (_dir, stderr) = check_files(&[
        (
            "main.hew",
            "import shapes.{Hidden};\nfn f(h: Hidden) -> i64 { 1 }\nfn main() {}\n",
        ),
        ("shapes.hew", "type Hidden { x: i64; }\n"),
    ]);
    assert_eq!(stderr.matches("error[").count(), 1, "{stderr}");
    assert!(stderr.contains("E_VISIBILITY_PRIVATE"), "{stderr}");
    assert!(!stderr.contains("unused import"), "{stderr}");
}

#[test]
fn unused_import_is_reported_in_its_file_of_a_directory_module() {
    let (_dir, stderr) = check_files(&[
        (
            "hew.toml",
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
        ),
        (
            "main.hew",
            "import util;\nfn main() { println(util.g()); }\n",
        ),
        ("util/util.hew", "pub fn u() -> i64 { 1 }\n"),
        (
            "util/half.hew",
            "import std.math;\npub fn g() -> i64 { 2 }\n",
        ),
    ]);
    assert!(
        stderr.contains("half.hew:1:1: warning: unused import: `math`"),
        "{stderr}"
    );
}
