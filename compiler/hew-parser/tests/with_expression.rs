//! Parenthesized metadata scopes are expressions and preserve binding order.

use hew_parser::{fmt::format_source, parse};

#[test]
fn metadata_scopes_preserve_binding_order() {
    let source =
        "fn f(t: i64) -> i64 { with (TENANT:t, auth.REGION:t+1) { with (TENANT:t+2) { t } } }";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let formatted = format_source(source, &parsed.program);
    assert!(formatted.contains("with (TENANT: t, auth.REGION: t + 1) {"));
    assert!(formatted.contains("with (TENANT: t + 2) {"));
    hew_parser::fmt::fidelity::check(source, &formatted).unwrap();
    assert_eq!(
        formatted,
        format_source(&formatted, &parse(&formatted).program)
    );
}

#[test]
fn metadata_requires_a_parenthesized_nonempty_list_of_key_paths() {
    for invalid in [
        "with () {}",
        "with {}",
        "with (make(): 1) {}",
        "with (KEY) {}",
    ] {
        let source = format!("fn main() {{ {invalid} }}");
        assert!(!parse(&source).errors.is_empty(), "{source}");
    }
}

#[test]
fn bare_metadata_reports_the_required_binding_list() {
    for source in [
        "fn f() { with KEY: 1 {} after(); }",
        "fn f() { let x = with TENANT: 1, auth.REGION: 2 { 3 }; }",
        r#"fn f() { with L: Label { text: "b" } { run(); } }"#,
    ] {
        let parsed = parse(source);
        let [error] = parsed.errors.as_slice() else {
            panic!("{source}: {:?}", parsed.errors);
        };
        assert_eq!(error.kind.as_kind_str(), "E_META_PARENS");
        assert_eq!(&source[error.span.clone()], "with");
        assert!(error.hint.as_deref().unwrap().contains("with (KEY: value)"));
    }
}

#[test]
fn with_is_reserved_in_declarations() {
    for source in ["fn with() {}", "fn f() { let with = 2; }"] {
        let parsed = parse(source);
        let [error] = parsed.errors.as_slice() else {
            panic!("{:?}", parsed.errors);
        };
        assert_eq!(error.kind.as_kind_str(), "E_RESERVED_NAME");
        assert_eq!(&source[error.span.clone()], "with");
    }
}

#[test]
fn metadata_scope_record_values_and_boundaries_parse_unambiguously() {
    for source in [
        "fn f(t: i64) { with (KEY: t) {} with (KEY: t) { t } }",
        r#"fn f() { with (L: Label { text: "b" }) { run(); } after_work(); }"#,
        "fn f() { with (A: 1, auth.L: data.Label { text, n: 2 }, B: 3) { run(); } }",
        "fn f() { let n = with (\n KEY: Point { x: 2 },\n // same scope\n auth.KEY: 9,\n) { 3 }; }",
        "fn f(t: bool) { match t { true => with (KEY: 1) { run(); } false => {} } }",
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
