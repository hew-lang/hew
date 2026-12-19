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
    for invalid in ["with () {}", "with {}", "with make(): 1 {}", "with KEY {}"] {
        let source = format!("fn main() {{ {invalid} }}");
        assert!(!parse(&source).errors.is_empty(), "{source}");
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
fn metadata_scope_record_values_keep_their_brace_boundary() {
    for source in [
        "fn f(t: i64) { with KEY: t {} with KEY: t { t } }",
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

#[test]
fn bare_metadata_record_has_one_fix_and_keeps_the_body() {
    for (source, record) in [
        (
            r#"fn f() { with L: Label { text: "b" } { run(); } }"#,
            r#"Label { text: "b" }"#,
        ),
        (
            "fn f() { with A: 1, auth.L: data.Label { text, n: 2 }, B: 3 { run(); } }",
            "data.Label { text, n: 2 }",
        ),
    ] {
        let parsed = parse(source);
        let [error] = parsed.errors.as_slice() else {
            panic!("{:?}", parsed.errors);
        };
        assert_eq!(error.kind.as_kind_str(), "E_META_RECORD");
        assert_eq!(&source[error.span.clone()], record);
        let hint = error.hint.as_deref().unwrap();
        assert!(hint.contains(&format!("({record})")) && hint.contains("binding list"));
        let [edit] = error.fixes[0].edits.as_slice() else {
            panic!("{:?}", error.fixes);
        };
        let mut fixed = source.to_owned();
        fixed.replace_range(edit.span.start..edit.span.end, &edit.new_text);
        assert_eq!(fixed, source.replace(record, &format!("({record})")));
        assert!(parse(&fixed).errors.is_empty());
    }
}
