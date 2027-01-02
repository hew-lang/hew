//! `is` compares actor handles. A value comparison must fail in the checker
//! with a source location and advice to use `==`, before code generation.

use crate::support;

use std::process::Command;
use support::{hew_binary, repo_root, strip_ansi};

#[test]
fn is_on_a_record_is_rejected_by_the_checker() {
    let dir = support::tempdir();
    let path = dir.path().join("main.hew");
    std::fs::write(
        &path,
        "type Point { x: i64; y: i64; }
fn main() {
    let p = Point { x: 1, y: 2 };
    let q = Point { x: 1, y: 2 };
    println(p is q);
}",
    )
    .unwrap();
    let output = Command::new(hew_binary())
        .arg("check")
        .arg(&path)
        .output()
        .unwrap();
    let diagnostic = strip_ansi(&String::from_utf8_lossy(&output.stderr));
    assert_eq!(output.status.code(), Some(1), "{diagnostic}");
    assert_rejected(&diagnostic, "main.hew:5:", "Point");
}

fn assert_rejected(diagnostic: &str, location: &str, ty: &str) {
    assert!(
        !diagnostic.contains("E_CODEGEN_FRONT_FAIL_CLOSED"),
        "{diagnostic}"
    );
    assert!(
        diagnostic.lines().any(|line| line.contains(location)
            && line.contains("E_IS_VALUE_TYPE")
            && line.contains(ty)
            && line.contains("`==`")),
        "missing rejection of {ty} at {location}: {diagnostic}"
    );
}

#[test]
fn vertical_slice_reject_fixtures_are_rejected_with_e_is_value_type() {
    let root = repo_root().join("tests/vertical-slice/reject");
    let mut batch = hew_compile::SourceAnalysisBatch::new(hew_compile::FrontendOptions::default());
    for (fixture, ty) in [
        ("is_on_vec.hew", "Vec<i64>"),
        ("is_on_hashmap.hew", "HashMap<string, i64>"),
        ("is_on_hashset.hew", "HashSet<i64>"),
        ("is_on_bytes.hew", "bytes"),
    ] {
        let path = root.join(fixture);
        let source = std::fs::read_to_string(&path).unwrap();
        let checked =
            hew_cli::check_source_for_diagnostics(&mut batch, &source, path.to_str().unwrap());
        assert_eq!(checked.exit_code, 1, "{fixture}: {}", checked.text);
        assert_rejected(&checked.text, fixture, ty);
    }
}

#[test]
fn identity_rejects_tagged_values_and_inferred_value_operands() {
    // The closure bodies are checked before their call sites settle the
    // operand types. Distinct names keep an immediate error from satisfying
    // a check for a missing deferred error.
    let source = r"
enum Colour { Red; Green; }
enum Shape { Circle(f64); Square(f64); }
indirect enum Expr { Lit(i64); Neg(Expr); }
machine Tank {
    events { Fill; }
    state Filling;
    state Draining;
    on Fill: Filling => Draining;
    default { state }
}
enum Light { Red; Green; }
type Point { x: i64; }
fn main() {
    let a = Colour.Red; let b = Colour.Green; println(a is b);
    let c = Shape.Circle(1.0); let d = Shape.Square(2.0); println(c is d);
    let e = Expr.Lit(1); let f = Expr.Lit(2); println(e is f);
    let t = Tank.Filling; let u = Tank.Draining; println(t is u);
    let same = |x, y| x is y;
    println(same(Light.Red, Light.Green));
    let equal = |x, y| x is y;
    println(equal(Point { x: 1 }, Point { x: 2 }));
}";
    let mut batch = hew_compile::SourceAnalysisBatch::new(hew_compile::FrontendOptions::default());
    let checked = hew_cli::check_source_for_diagnostics(&mut batch, source, "identity.hew");
    assert_eq!(checked.exit_code, 1, "{}", checked.text);
    for ty in ["Colour", "Shape", "Expr", "Tank", "Light", "Point"] {
        assert_rejected(&checked.text, "identity.hew:", ty);
    }
}

#[test]
fn actor_identity_and_record_equality_check_cleanly() {
    let source = r"
type Point { x: i64; y: i64; }
actor Worker { let _id: i64; receive fn ping() {} }
fn main() {
    let p = Point { x: 1, y: 2 };
    let q = Point { x: 1, y: 2 };
    println(p == q);
    let a = spawn Worker { _id: 1 };
    let b = spawn Worker { _id: 2 };
    println(a is b);
    let same = |x, y| x is y;
    println(same(a, b));
}";
    let mut batch = hew_compile::SourceAnalysisBatch::new(hew_compile::FrontendOptions::default());
    let checked = hew_cli::check_source_for_diagnostics(&mut batch, source, "accepted.hew");
    assert_eq!(checked.exit_code, 0, "{}", checked.text);
    assert!(
        !checked.text.contains("E_CODEGEN_FRONT_FAIL_CLOSED"),
        "{}",
        checked.text
    );
}
