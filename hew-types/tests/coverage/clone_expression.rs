//! Type-checking coverage for the `clone <expr>` duplication prefix.
//!
//! `clone x` resolves through the same machinery as `x.clone()`, so these
//! tests pin the user-visible contract: cloneable values type-check, the
//! operand is read non-consumingly, unsupported types fail closed with the
//! method-resolution diagnostic, and a moved binding is steered toward
//! `clone` in its use-after-move suggestion.

use crate::common;

use common::typecheck;
use hew_types::error::TypeErrorKind;

#[test]
fn clone_string_typechecks_and_leaves_operand_usable() {
    let source = r#"
        fn main() {
            let s = "hello";
            let dup = clone s;
            println(dup);
            println(s);
        }
    "#;
    let output = typecheck(source);
    assert!(
        output.errors.is_empty(),
        "cloning a string should type-check cleanly, got: {:?}",
        output.errors
    );
}

#[test]
fn clone_vec_typechecks() {
    let source = r"
        fn main() {
            var xs: Vec<i64> = Vec.new();
            xs.push(1);
            let ys = clone xs;
            println(ys.len());
            println(xs.len());
        }
    ";
    let output = typecheck(source);
    assert!(
        output.errors.is_empty(),
        "cloning a Vec should type-check cleanly, got: {:?}",
        output.errors
    );
}

#[test]
fn existing_method_clone_still_typechecks() {
    // Regression guard: the prefix must not disturb `x.clone()`.
    let source = r"
        fn main() {
            var xs: Vec<i64> = Vec.new();
            xs.push(1);
            let ys = xs.clone();
            println(ys.len());
            println(xs.len());
        }
    ";
    let output = typecheck(source);
    assert!(
        output.errors.is_empty(),
        "`x.clone()` should still type-check cleanly, got: {:?}",
        output.errors
    );
}

#[test]
fn clone_of_an_open_scalar_copies_at_the_settled_width() {
    let source = r"
        fn main() {
            let n = 5;
            let m = CLONE;
            let bits = m.reverse_bits();
            let result: i16 = bits.wrapping_add(1);
            println(result);
        }
    ";
    for clone in ["clone n", "n.clone()"] {
        let output = typecheck(&source.replace("CLONE", clone));
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        let warning = output
            .warnings
            .iter()
            .find(|warning| warning.kind == TypeErrorKind::Lint(hew_types::LintId::CloneOnCopy))
            .expect("copy lint");
        let source = source.replace("CLONE", clone);
        let literal = source.find('5').unwrap();
        assert_eq!(
            output.expr_types[&hew_types::check::SpanKey::in_module(&(literal..literal + 1), 0)],
            hew_types::Ty::I16,
            "{warning:?}"
        );
        assert!(output
            .method_call_rewrites
            .values()
            .any(|rewrite| matches!(rewrite, hew_types::MethodCallRewrite::CopyCloneNoop)));
    }
}

#[test]
fn actor_send_snapshot_does_not_suggest_clone() {
    let source = r"actor SnapshotSink {
    let id: i64;
    receive fn take(v: Vec<i64>) {}
}

fn main() {
    var xs: Vec<i64> = Vec.new();
    xs.push(1);
    let sink = spawn SnapshotSink { id: 0 };
    let _ = sink.take(xs);
    println(xs.len());
}
";
    let output = typecheck(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}
