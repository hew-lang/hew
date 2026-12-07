//! Where a value meets a fixed numeric type as an operand: compound
//! assignment, indexes and range bounds, and literal constants beside a typed
//! operand.

#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

fn errors(source: &str) -> Vec<TypeError> {
    parse_and_check(source).0
}

fn assert_accepted(source: &str) {
    let errors = errors(source);
    assert!(errors.is_empty(), "{source}: {errors:#?}");
}

/// The single error `source` draws, with the text its span covers.
fn single_error(source: &str) -> (TypeError, String) {
    let errors = errors(source);
    let [error] = &errors[..] else {
        panic!("{source}: expected one error, got {errors:#?}");
    };
    (error.clone(), source[error.span.clone()].to_string())
}

#[test]
fn compound_assignment_widens_a_narrower_operand_of_its_family() {
    assert_accepted(
        "fn main() { let small: i32 = 5; let tiny: i8 = 1; var x: i64 = 10;
             x += small; x -= small; x *= small; x /= small; x %= small;
             x &= small; x |= small; x ^= small; x <<= tiny; x >>= tiny;
             var f: f64 = 1.5; let g: f32 = 2.5; f += g; f *= g;
             println(f\"{x} {f}\"); }",
    );
}

#[test]
fn compound_assignment_result_must_have_the_target_type() {
    for (source, operand) in [
        (
            "fn main() { var x: i32 = 1; let w: i64 = 2; x += w; println(x); }",
            "w",
        ),
        (
            "fn main() { var x: i64 = 1; let u: u32 = 2; x += u; println(x); }",
            "u",
        ),
        (
            "fn main() { var x: f64 = 1.0; let n: i32 = 2; x += n; println(x); }",
            "n",
        ),
        (
            "fn main() { var x: f32 = 1.0; let d: f64 = 2.0; x += d; println(x); }",
            "d",
        ),
    ] {
        let (error, text) = single_error(source);
        assert_eq!(text, operand, "{source}: {error:?}");
        assert!(
            error.message.contains("cannot implicitly convert"),
            "{source}: {error:?}"
        );
    }
}

#[test]
fn every_index_position_widens_a_narrower_signed_integer() {
    assert_accepted(
        "fn main() {
             var v = [10, 20, 30, 40];
             let s = \"hello\";
             var arr: [i64; 3] = [1, 2, 3];
             let b = s.to_bytes();
             let a: i32 = 1;
             let c: i16 = 3;
             println(v[a]); println(s[a]); println(arr[a]); println(b[a]);
             println(v.get(a).is_some()); println(s.get(a).is_some());
             println(v[a..c].len()); println(v[..c].len()); println(v[a..].len());
             println(s[a..c]); println(s.get(a..c).is_some());
             arr[a] = 9; v[c] = 7; v.set(a, 5); v.swap(a, c);
             println(v.remove(a));
             var raw = s.to_bytes();
             println(raw.get(a).is_some());
             raw.set(c, 65);
         }",
    );
}

#[test]
fn an_unsigned_index_needs_a_cast() {
    for source in [
        "fn main() { let v = [1, 2]; let u: u32 = 1; println(v[u]); }",
        "fn main() { let a: [i64; 2] = [1, 2]; let u: u8 = 1; println(a[u]); }",
        "fn main() { let s = \"ab\"; let u: u16 = 1; println(s.get(u).is_some()); }",
        "fn main() { let v = [1, 2]; let u: u32 = 1; println(v[u..].len()); }",
        "fn main() { var b = \"ab\".to_bytes(); let u: u32 = 1; b.set(u, 1); }",
    ] {
        let (error, text) = single_error(source);
        assert_eq!(text, "u", "{source}: {error:?}");
    }
}

#[test]
fn a_passed_argument_does_not_widen() {
    let (error, text) = single_error(
        "fn wide(x: i64) -> i64 { x } fn main() { let a: i32 = 1; println(wide(a)); }",
    );
    assert_eq!(text, "a", "{error:?}");
}

#[test]
fn a_literal_constant_that_does_not_fit_keeps_its_type() {
    assert_accepted(
        "const BIG: i64 = 5000000000;
         const STEP: i64 = 2;
         fn main() {
             let a: i32 = 1;
             let wide: i64 = a + BIG;
             let narrow: i32 = a + STEP;
             let left: i64 = BIG - a;
             println(f\"{wide} {narrow} {left}\");
         }",
    );
    // A constant that fits takes the operand's type, as its literal would.
    let (error, _) = single_error(
        "const STEP: i64 = 2;
         fn main() { let a: i32 = 1; let wide: i64 = a + STEP; println(wide); }",
    );
    assert!(
        error.message.contains("cannot implicitly convert"),
        "{error:?}"
    );
}

#[test]
fn a_range_bound_settled_after_the_range_is_refused() {
    for (source, bound, found) in [
        (
            "fn main() { var vs = Vec.new(); let n = vs[0]..vs[1]; vs.push(1.5); for c in n { println(c); } }",
            "vs[0]",
            "f64",
        ),
        (
            "fn main() { var vs = Vec.new(); for c in vs[0]..=vs[1] { println(c); } vs.push('a'); }",
            "vs[0]",
            "char",
        ),
        (
            "fn first<T>(v: Vec<T>) -> T { v[0] }
             fn main() { var vs = Vec.new(); let lo = first(vs); let r = lo..lo; vs.push(\"s\"); println(r.start); }",
            "lo",
            "string",
        ),
    ] {
        let range_errors: Vec<_> = errors(source)
            .into_iter()
            .filter(|error| error.kind == TypeErrorKind::RangeBoundTypes)
            .collect();
        let [error] = &range_errors[..] else {
            panic!("{source}: expected one range error, got {range_errors:#?}");
        };
        assert_eq!(&source[error.span.clone()], bound, "{source}");
        assert!(error.message.contains(found), "{source}: {error:?}");
    }
}

#[test]
fn a_range_refusal_names_the_bound_that_is_not_an_integer() {
    for (source, bound) in [
        (
            "fn main() { let q: f64 = 3.0; for z in 0..q { println(z); } }",
            "q",
        ),
        (
            "fn main() { let q: f64 = 3.0; for z in q..9 { println(z); } }",
            "q",
        ),
        (
            "fn main() { let q: f64 = 3.0; let r = -1..=q; println(r.start); }",
            "q",
        ),
    ] {
        let (error, text) = single_error(source);
        assert_eq!(error.kind, TypeErrorKind::RangeBoundTypes, "{source}");
        assert_eq!(text, bound, "{source}");
    }
}

#[test]
fn fixed_array_equality_refusal_says_what_to_do() {
    let (error, _) = single_error(
        "fn main() { let a: [i64; 3] = [1, 2, 3]; let b: [i64; 3] = [1, 2, 3]; println(a == b); }",
    );
    assert!(
        error
            .suggestions
            .iter()
            .any(|hint| hint.contains("fixed array has no `==`")),
        "{error:?}"
    );
}

#[test]
fn equality_refusal_names_the_component_without_eq() {
    for (source, component) in [
        (
            "fn main() { let a: [i64; 2] = [1, 2]; println((a, 1) == (a, 1)); }",
            "[i64; 2]",
        ),
        (
            "type R { cells: [i64; 2]; } fn main() { let a: [i64; 2] = [1, 2]; println(R { cells: a } == R { cells: a }); }",
            "[i64; 2]",
        ),
        (
            "fn main() { let m: HashMap<string, [i64; 2]> = HashMap.new(); let o: Option<HashMap<string, [i64; 2]>> = .Some(m); println(o == o); }",
            "[i64; 2]",
        ),
    ] {
        let (error, _) = single_error(source);
        assert!(
            error
                .suggestions
                .iter()
                .any(|hint| hint.contains(&format!("it holds a `{component}`"))),
            "{source}: {error:?}"
        );
    }
}

#[test]
fn maps_and_sets_compare_by_contents() {
    assert_accepted(
        "fn main() { let m: HashMap<string, Vec<i64>> = HashMap.new(); let s: HashSet<string> = HashSet.new(); let o: Option<HashMap<string, Vec<i64>>> = .Some(m); println(m == m); println(s != s); println(o == o); println((s, 1) == (s, 1)); }",
    );
    // Equality alone does not make a set a key: it has no hash.
    let refused =
        errors("fn main() { let s: HashSet<HashSet<i64>> = HashSet.new(); println(s.len()); }");
    assert!(
        refused
            .iter()
            .any(|error| error.kind == TypeErrorKind::BoundsNotSatisfied),
        "{refused:?}"
    );
}

#[test]
fn ordering_is_refused_on_types_without_an_order() {
    for source in [
        "fn main() { let a = [1, 2]; println(a < a); }",
        "fn main() { let a: [i64; 2] = [1, 2]; println(a >= a); }",
        "fn main() { let a = b\"ab\"; println(a < a); }",
        "fn main() { let m: HashSet<i64> = HashSet.new(); println(m < m); }",
    ] {
        let (error, _) = single_error(source);
        assert!(
            error.message.contains("has no ordering"),
            "{source}: {error:?}"
        );
    }
    assert_accepted(
        "fn main() { println(\"a\" < \"b\"); println(false < true); println((1, 'a') < (1, 'b')); println(1s < 2s); }",
    );
}

#[test]
fn time_compound_assignment_follows_the_binary_operation() {
    assert_accepted(
        "fn main() { var d = 1s; let k: i32 = 2; d *= 2; d /= 2; d *= k; d %= 1s; var t = instant.now(); t += 5ms; t -= 1ms; println(d); println(t - t); }",
    );
    for (source, text) in [
        ("fn main() { var d = 1s; d *= 2s; println(d); }", "d *= 2s"),
        ("fn main() { var d = 1s; d /= 2s; println(d); }", "d /= 2s"),
        (
            "fn main() { var t = instant.now(); t *= 2; println(t - t); }",
            "t *= 2",
        ),
        (
            "fn main() { var d = 1s; let u: u8 = 2; d *= u; println(d); }",
            "u",
        ),
    ] {
        let (error, covered) = single_error(source);
        assert_eq!(error.kind, TypeErrorKind::BinaryOperandTypes, "{source}");
        assert_eq!(covered, text, "{source}");
    }
}

#[test]
fn an_ambiguous_closure_range_is_one_error() {
    let (error, _) = single_error("fn main() { let f = |a, b| a..b; let _ = f; }");
    assert_eq!(error.kind, TypeErrorKind::InferenceFailed, "{error:?}");
}

#[test]
fn a_constant_joins_an_if_or_match_like_its_literal() {
    assert_accepted(
        "const SMALL: i64 = 7;
         fn show(x: i32) { println(x); }
         fn main() {
             let a: i32 = 1;
             show(if a > 0 { SMALL } else { a });
             show(if a > 0 { a } else { SMALL });
             show(match a { 5 => SMALL, _ => a });
             show(match a { 5 => a, _ => SMALL });
         }",
    );
}

#[test]
fn float_limits_round_to_the_type() {
    assert_accepted(
        "fn main() { let a: f32 = 3.40282347e38; let b: f32 = 1.17549435e-38; let c: f64 = 1.7976931348623158e308; println(a); println(b); println(c); }",
    );
    assert_accepted(
        "fn main() { let a: f32 = 1.0e-39; let b: f32 = 1.0e-45; let c: f64 = 5.0e-324; println(a); println(b); println(c); }",
    );
    let (error, _) = single_error("fn main() { let a: f32 = 1.0e-46; println(a); }");
    assert!(
        error.message.contains("`1.0e-46`"),
        "the value is spelled as a Hew literal: {error:?}"
    );
}
