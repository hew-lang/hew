//! Arithmetic bounds, including the inherited and primitive cases.

use super::{check_source, TypeErrorKind};

#[test]
fn arithmetic_bounds_use_numeric_impls_and_exclude_unsigned_negation() {
    let mut source = String::from(
        "fn ops<T: Add + Sub + Mul + Div + Rem>(x: T, y: T) -> T { (x + y - x) * x / y % x }
         fn negative<T: Neg>(x: T) -> T { -x }
         fn main() {",
    );
    for ty in [
        "i8", "i16", "i32", "i64", "isize", "u8", "u16", "u32", "u64", "usize", "f32", "f64",
    ] {
        use std::fmt::Write;
        let literal = if ty.starts_with('f') { "2.0" } else { "2" };
        write!(
            source,
            "let x_{ty}: {ty} = {literal}; let _ = ops(x_{ty}, x_{ty});"
        )
        .unwrap();
        if !ty.starts_with('u') {
            write!(source, "let _ = negative(x_{ty});").unwrap();
        }
    }
    source.push_str("let _ = negative(x_u64); }");
    let output = check_source(&source);
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    let error = &output.errors[0];
    assert_eq!(error.kind, TypeErrorKind::BoundsNotSatisfied);
    assert!(error.message.contains("Neg") && error.message.contains("u64"));
}

#[test]
fn inherited_arithmetic_requires_a_declared_impl() {
    let output = check_source(
        "trait Sum: Add { fn score(self) -> i64; }
         type Score { n: i64; }
         impl Score {
             fn add(self, other: Score) -> Score { self }
             fn score(self) -> i64 { self.n }
         }
         fn twice<T: Sum>(x: T) -> T { x + x }
         fn main() { let _ = twice(Score { n: 2 }); }",
    );
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    let error = &output.errors[0];
    assert_eq!(error.kind, TypeErrorKind::BoundsNotSatisfied);
    assert!(error
        .suggestions
        .iter()
        .any(|hint| hint.contains("impl Add for Score")));
}

#[test]
fn affine_map_compound_borrows_only_its_target() {
    let source = r"
        #[resource]
        type R { n: i64; }
        impl R { fn close(consume self) {} }
        impl Add for R { fn add(self, other: R) -> R { R { n: self.n + other.n } } }
        fn main() {
            var entries: HashMap<i64, R> = HashMap.new();
            entries[0] += entries[1];
        }";
    let output = check_source(source);
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    let error = &output.errors[0];
    assert!(error.message.contains("E_ELEMENT_NO_COPY"), "{error:?}");
    assert_eq!(&source[error.span.clone()], "entries[1]");
}
