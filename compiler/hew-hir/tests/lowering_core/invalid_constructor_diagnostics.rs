use crate::support::checker_pipeline::typecheck_source;
use hew_types::error::TypeErrorKind;

#[test]
fn tuple_pattern_arity_mismatch_is_a_checker_error() {
    let source = "fn main() {\n    let (first, second) = (1, 2, 3);\n}\n";
    let (_, checked) = typecheck_source(source);
    let diagnostic = checked
        .errors
        .iter()
        .find(|error| error.kind == TypeErrorKind::ArityMismatch)
        .unwrap_or_else(|| panic!("{:?}", checked.errors));
    assert!(
        diagnostic.message.contains("2 elements but type has 3"),
        "{diagnostic:?}"
    );
    assert_eq!(&source[diagnostic.span.clone()], "(first, second)");
}

#[test]
fn enum_constructor_mistakes_are_structured_user_errors() {
    for (expression, kind, detail) in [
        ("Shape.Pair(1)", TypeErrorKind::ArityMismatch, "2 argument"),
        (
            "Shape.Pair { left: 1 }",
            TypeErrorKind::UndefinedType,
            "Shape.Pair",
        ),
        (
            "Shape.Record { left: 1 }",
            TypeErrorKind::MissingField,
            "right",
        ),
        (
            "Shape.Record { left: 1, right: 2, extra: 3 }",
            TypeErrorKind::UndefinedField,
            "extra",
        ),
        (
            "Shape.Unit()",
            TypeErrorKind::PathKindMismatch,
            "parentheses",
        ),
        (
            "Shape.Record(1, 2)",
            TypeErrorKind::PathKindMismatch,
            "`Shape.Record { left: .., right: .. }`",
        ),
    ] {
        let source = format!("enum Shape {{ Pair(i64, i64); Record {{ left: i64; right: i64; }} Unit; }}\nfn main() {{ let value = {expression}; }}");
        // These are checker errors. A rejected program does not have the
        // complete declaration facts needed to enter HIR.
        let (_, checked) = typecheck_source(&source);
        let diagnostic = checked
            .errors
            .iter()
            .find(|error| error.kind == kind)
            .unwrap_or_else(|| panic!("{expression}: {:?}", checked.errors));
        assert!(diagnostic.message.contains(detail), "{diagnostic:?}");
        // An unknown field is reported on its name, the rest on the constructor.
        let place = if kind == TypeErrorKind::UndefinedField {
            detail
        } else {
            expression
        };
        assert_eq!(source[diagnostic.span.clone()].trim(), place);
    }
}
