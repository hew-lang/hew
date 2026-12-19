//! Both metadata scopes are expressions and retain their written delimiters.

use hew_parser::{fmt::format_source, parse};

#[test]
fn metadata_scopes_preserve_spelling_and_order() {
    let source =
        "fn f(t: i64) -> i64 { with TENANT:t, auth.REGION:t+1 { with (TENANT:t+2) { t } } }";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let formatted = format_source(source, &parsed.program);
    assert!(formatted.contains("with TENANT: t, auth.REGION: t + 1 {"));
    assert!(formatted.contains("with (TENANT: t + 2) {"));
    hew_parser::fmt::fidelity::check(source, &formatted).unwrap();
    assert_eq!(
        formatted,
        format_source(&formatted, &parse(&formatted).program)
    );
}

#[test]
fn metadata_requires_a_nonempty_list_of_key_paths() {
    for invalid in [
        "with () {}",
        "with {}",
        "with make(): 1 {}",
        "with KEY {}",
        "let with = 2;",
    ] {
        let source = format!("fn main() {{ {invalid} }}");
        assert!(!parse(&source).errors.is_empty(), "{source}");
    }
}

#[test]
fn metadata_scope_record_values_keep_their_brace_boundary() {
    for source in [
        "fn f() { with KEY: (Point { x: 1 }) { run(); } after_work(); }",
        "fn f() { let n = with (\n KEY: Point { x: 2 },\n // same scope\n auth.KEY: 9,\n) { 3 }; }",
        "fn f(t: bool) { match t { true => with KEY: 1 { run(); } false => {} } }",
    ] {
        let parsed = parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let formatted = format_source(source, &parsed.program);
        hew_parser::fmt::fidelity::check(source, &formatted).unwrap();
        assert_eq!(
            formatted,
            format_source(&formatted, &parse(&formatted).program)
        );
    }
}
