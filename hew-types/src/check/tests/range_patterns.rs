//! Range patterns, interval exhaustiveness, unreachable arms and the
//! named-or-`..` rule for record and struct-variant patterns.

#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

fn check(source: &str) -> (Vec<TypeError>, Vec<TypeError>) {
    parse_and_check(source)
}

fn assert_clean(source: &str) {
    let (errors, warnings) = check(source);
    assert!(errors.is_empty(), "unexpected errors: {errors:#?}");
    // The fixtures declare functions nothing calls; only dead-code lints are expected.
    let warnings: Vec<_> = warnings
        .iter()
        .filter(|warning| {
            !matches!(
                warning.kind,
                TypeErrorKind::Lint(crate::check::lints::LintId::DeadCode)
            )
        })
        .collect();
    assert!(warnings.is_empty(), "unexpected warnings: {warnings:#?}");
}

fn assert_error(source: &str, needle: &str) {
    let (errors, _) = check(source);
    assert!(
        errors.iter().any(|error| error.message.contains(needle)),
        "expected an error containing {needle:?}, got: {errors:#?}"
    );
}

fn unreachable_warnings(source: &str) -> usize {
    let (errors, warnings) = check(source);
    assert!(errors.is_empty(), "unexpected errors: {errors:#?}");
    warnings
        .iter()
        .filter(|warning| warning.message.contains("unreachable match arm"))
        .count()
}

#[test]
fn integer_and_char_ranges_check_against_their_scrutinee() {
    assert_clean(
        "fn grade(n: i64) -> i64 {\n    match n { 90..=100 => 4, 80..90 => 3, -10..0 => 0, _ => 1 }\n}\n\
         fn kind(c: char) -> i64 {\n    match c { 'a'..='z' => 0, '0'..='9' => 1, _ => 2 }\n}\n",
    );
}

#[test]
fn a_range_needs_an_integer_or_char_scrutinee() {
    assert_error(
        "fn f(s: string) -> i64 { match s { 1..=5 => 0, _ => 1 } }\n",
        "a range pattern matches an integer or `char`",
    );
    let (errors, _) = check("fn f(c: char) -> i64 { match c { 1..=5 => 0, _ => 1 } }\n");
    assert!(
        !errors.is_empty(),
        "integer bounds against a char scrutinee"
    );
}

#[test]
fn an_empty_range_is_refused() {
    assert_error(
        "fn f(n: i64) -> i64 { match n { 5..=1 => 0, _ => 1 } }\n",
        "matches no value",
    );
    assert_error(
        "fn f(n: i64) -> i64 { match n { 3..3 => 0, _ => 1 } }\n",
        "matches no value",
    );
    // A one-value inclusive range is not empty.
    assert_clean("fn f(n: i64) -> i64 { match n { 5..=5 => 0, _ => 1 } }\n");
}

#[test]
fn a_range_expression_holds_integers() {
    for source in [
        "fn main() { for c in 'a'..='e' { println(c); } }\n",
        "fn main() { let r = 1.0..2.5; for x in r { println(x); } }\n",
        "fn main() { let c = 'a'..'z'; for x in c { println(x); } }\n",
        "fn main() { for x in 0.0..3.0 { println(x); } }\n",
        "fn main() { let s = \"a\"; let r = s..s; for x in r { println(x); } }\n",
        "fn span<T>(a: T, b: T) -> Range<T> { a..b }\nfn main() { for c in span('a', 'c') { println(c); } }\n",
    ] {
        let (errors, _) = check(source);
        assert_eq!(errors.len(), 1, "{source}: {errors:#?}");
        assert_eq!(errors[0].kind, TypeErrorKind::RangeBoundTypes, "{source}");
    }
    assert_clean("fn main() { let lo: i32 = 1; for i in lo..4 { println(i); } }\n");
}

#[test]
fn a_range_bound_must_fit_the_scrutinee_type() {
    let (errors, _) = check("fn f(n: u8) -> i64 { match n { 0..=300 => 0, _ => 1 } }\n");
    assert!(!errors.is_empty(), "300 does not fit u8");
}

#[test]
fn ranges_covering_the_whole_domain_are_exhaustive() {
    assert_clean(
        "fn f(b: u8) -> i64 { match b { 0..=127 => 0, 128..=255 => 1 } }\n\
         fn g(n: i8) -> i64 { match n { -128..0 => 0, 0 => 1, 1..=127 => 2 } }\n\
         fn h(n: u64) -> i64 { match n { 0..10 => 0, 10..=18446744073709551615 => 1 } }\n",
    );
}

#[test]
fn a_gap_between_ranges_is_reported_as_missing() {
    assert_error(
        "fn f(n: i64) -> i64 { match n { 1..=5 => 0 } }\n",
        "6..=9223372036854775807",
    );
    assert_error(
        "fn f(b: u8) -> i64 { match b { 0..=99 => 0, 101..=255 => 1 } }\n",
        "100",
    );
    assert_error(
        "fn f(c: char) -> i64 { match c { 'a'..='z' => 0 } }\n",
        "missing",
    );
}

#[test]
fn ranges_nest_inside_payload_patterns() {
    assert_clean(
        "fn f(o: Option<i64>) -> i64 {\n    match o { .Some(1..=3) => 1, .Some(_) => 2, .None => 0 }\n}\n\
         fn g(o: Option<i64>) -> i64 {\n    if let .Some(0..10) = o { 1 } else { 0 }\n}\n",
    );
}

#[test]
fn an_arm_after_a_wildcard_or_unguarded_binding_is_unreachable() {
    assert_eq!(
        unreachable_warnings("fn f(n: i64) -> i64 { match n { _ => 0, 1 => 1 } }\n"),
        1
    );
    assert_eq!(
        unreachable_warnings(
            "fn f(n: i64) -> i64 { match n { other => other, 1 => 1, 2..=4 => 2 } }\n"
        ),
        2
    );
}

#[test]
fn a_guarded_catch_all_leaves_later_arms_reachable() {
    assert_eq!(
        unreachable_warnings(
            "fn f(n: i64) -> i64 { match n { other if other > 0 => other, _ => 0 } }\n"
        ),
        0
    );
}

#[test]
fn a_record_pattern_names_every_field_or_ends_with_rest() {
    let types = "type Point { x: i64; y: i64; }\nenum Shape { Rect { w: i64; h: i64; } Dot; }\n";
    assert_error(
        &format!(
            "{types}fn f(s: Shape) -> i64 {{ match s {{ .Rect {{ w }} => w, .Dot => 0 }} }}\n"
        ),
        "variant pattern `Rect` omits field(s) h",
    );
    assert_error(
        &format!("{types}fn f(p: Point) -> i64 {{ let Point {{ x }} = p; x }}\n"),
        "record pattern `Point` omits field(s) y",
    );
    assert_clean(&format!(
        "{types}fn f(s: Shape) -> i64 {{ match s {{ .Rect {{ w, .. }} => w, .Dot => 0 }} }}\n\
         fn g(s: Shape) -> i64 {{ match s {{ .Rect {{ w, h }} => w * h, .Dot => 0 }} }}\n\
         fn k(p: Point) -> i64 {{ let Point {{ x, .. }} = p; x }}\n"
    ));
}

#[test]
fn a_history_state_pattern_names_only_its_declared_fields() {
    assert_clean(
        "machine Door {\n\
             events { Open; Close; Reopen; }\n\
             state Shut { reason: string; }\n\
             state Ajar {\n\
                 state Wide;\n\
                 state Narrow;\n\
                 initial Wide;\n\
             }\n\
             on Open: Shut => Ajar;\n\
             on Close: Ajar => Shut { reason: \"closed\" }\n\
             on Reopen: Shut => Ajar history;\n\
             default { state }\n\
         }\n\
         fn why(door: Door) -> string {\n\
             match door { .Shut { reason } => reason, _ => \"open\" }\n\
         }\n",
    );
}
