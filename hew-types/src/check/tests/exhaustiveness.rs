#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

#[test]
fn typecheck_match_statement_exhaustive_enum_ok() {
    let (errors, _) = parse_and_check(concat!(
        "enum Light {\n    Red;\n    Green;\n}\n",
        "fn main() { let v: Light = .Red; match v { .Red => 1, .Green => 2, } let _done = 0; }\n",
    ));
    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
}

#[test]
fn open_enum_requires_a_literal_final_unguarded_wildcard() {
    for arms in ["other => 0", "_ if true => 0", "_ => 0, .Closed => 1"] {
        let (errors, _) = parse_and_check_with_stdlib(&format!(
            "fn code(error: SendError) -> i64 {{ match error {{ {arms} }} }}"
        ));
        let [error] = errors.as_slice() else {
            panic!("{errors:?}")
        };
        assert!(
            matches!(error.kind, TypeErrorKind::NonExhaustiveMatch),
            "{error:?}"
        );
        assert!(error.message.contains("open enum `SendError`"));
        assert!(error.fixes[0].edits[0].new_text.contains("_ =>"));
    }
}

#[test]
fn nested_open_enum_needs_coverage_for_future_variants() {
    let source = "fn code(value: Option<LookupError>) -> i64 {
        match value {
            .None => 0,
            .Some(.NotFound) => 1, .Some(.Partition) => 2, .Some(.StaleRef) => 3,
            .Some(.Cancelled) => 4, .Some(.LocalShutdown) => 5,
            .Some(.VersionMismatch) => 6, .Some(.TypeMismatch) => 7,
        }
    }";
    let (errors, _) = parse_and_check_with_stdlib(source);
    let [error] = errors.as_slice() else {
        panic!("{errors:?}")
    };
    assert!(
        error.message.contains("open enum `LookupError`"),
        "{error:?}"
    );
    assert!(error.fixes[0].edits[0].new_text.contains(".Some(_) =>"));
    let (errors, _) =
        parse_and_check_with_stdlib(&source.replace(".None =>", ".Some(_) => 8, .None =>"));
    assert!(errors.is_empty(), "{errors:?}");
}

#[test]
fn a_binding_covers_the_unknown_wire_case() {
    let (errors, warnings) = parse_and_check(
        "#[wire] #[open] enum Event { A @0; }
        fn classify(value: Event) -> i64 { match value { known => 1, _ => 2 } }",
    );
    assert!(errors.is_empty(), "{errors:?}");
    assert!(
        warnings
            .iter()
            .any(|w| matches!(w.kind, TypeErrorKind::UnreachableCode)),
        "{warnings:?}"
    );
}

#[test]
fn typecheck_match_statement_missing_variant_errors() {
    let (errors, warnings) = parse_and_check(concat!(
        "enum Light {\n    Red;\n    Green;\n}\n",
        "fn main() { let v: Light = .Red; match v { .Red => 1, } let _done = 0; }\n",
    ));
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "non-exhaustive enum match must not be a warning: {warnings:?}"
    );
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::NonExhaustiveMatch)),
        "expected non-exhaustive match error, got: {errors:?}"
    );
}

#[test]
fn typecheck_guarded_wildcard_not_exhaustive() {
    // A guarded wildcard (`_ if false`) does not count as an exhaustive arm;
    // matching bool with only that arm leaves both `true` and `false` uncovered.
    // Bool is enum-like, so this is a hard error.
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() {\n",
        "    let x = true;\n",
        "    match x {\n",
        "        _ if false => 0,\n",
        "    }\n",
        "    let _done = 0;\n",
        "}\n",
    ));
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "non-exhaustive bool match must not be a warning: {warnings:?}"
    );
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::NonExhaustiveMatch)),
        "expected non-exhaustive match error, got: {errors:?}"
    );
    let err = errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::NonExhaustiveMatch))
        .expect("expected NonExhaustiveMatch error");
    assert_eq!(err.severity, crate::error::Severity::Error);
    assert_eq!(err.message, "non-exhaustive match: missing true, false");
}

/// Literal-only i64 matches are fail-closed: without a catch-all there are
/// infinitely many missing values, so this is a hard non-exhaustive error.
#[test]
fn typecheck_i64_literal_missing_catchall_is_error() {
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() {\n",
        "    let x: i64 = 5;\n",
        "    match x {\n",
        "        1 => 10,\n",
        "        2 => 20,\n",
        "    }\n",
        "    let _done = 0;\n",
        "}\n",
    ));
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "non-exhaustive literal i64 match must not be a warning: {warnings:?}"
    );
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::NonExhaustiveMatch)),
        "literal i64 missing catch-all must be an error: {errors:?}"
    );
}

/// Literal-only fixed-width and pointer-width integer matches are fail-closed:
/// without a catch-all there are infinitely many missing values, so these are
/// hard non-exhaustive errors for every integer width, not just i64.
#[test]
fn typecheck_integer_literal_missing_catchall_is_error_for_all_widths() {
    for ty in [
        "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "isize", "usize",
    ] {
        let (errors, warnings) = parse_and_check(&format!(
            "fn _f(x: {ty}) -> i64 {{\n\
                 match x {{\n\
                     0 => 10,\n\
                     1 => 20,\n\
                 }}\n\
                 0\n\
             }}\n"
        ));
        assert!(
            warnings
                .iter()
                .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
            "non-exhaustive literal {ty} match must not be a warning: {warnings:?}"
        );
        assert!(
            errors
                .iter()
                .any(|e| matches!(e.kind, TypeErrorKind::NonExhaustiveMatch)),
            "literal {ty} missing catch-all must be an error: {errors:?}"
        );
    }
}

#[test]
fn typecheck_integer_literal_with_catchall_is_exhaustive() {
    for ty in ["i32", "u8", "isize", "usize"] {
        let (errors, warnings) = parse_and_check(&format!(
            "fn main() {{\n\
                 let x: {ty} = 1;\n\
                 match x {{\n\
                     0 => 10,\n\
                     1 => 20,\n\
                     _ => 0,\n\
                 }}\n\
                 let _done = 0;\n\
             }}\n"
        ));
        assert!(
            errors.is_empty(),
            "catch-all {ty} match must not error: {errors:?}"
        );
        assert!(
            warnings
                .iter()
                .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
            "catch-all {ty} match must not warn as non-exhaustive: {warnings:?}"
        );
    }
}

#[test]
fn unsupported_payload_subpattern_suppresses_non_exhaustive_follow_on() {
    let (errors, warnings) = parse_and_check(
        r"enum Color {
    Red;
    Blue;
}

enum Packet {
    Data { value: Color;  }
    Empty;
}

fn f(p: Packet) -> i64 {
    match p {
        Packet.Data { value: .Red | .Blue } => 1,
    }
}
",
    );

    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UnsupportedPayloadSubpattern { .. })),
        "expected unsupported payload subpattern root error, got: {errors:?}"
    );
    assert!(
        errors
            .iter()
            .all(|e| !matches!(e.kind, TypeErrorKind::NonExhaustiveMatch)),
        "unsupported payload subpattern must suppress non-exhaustive cascade: {errors:?}"
    );
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "unsupported payload subpattern must suppress non-exhaustive warnings: {warnings:?}"
    );
}

#[test]
fn typecheck_bool_true_false_match_remains_exhaustive() {
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() {\n",
        "    let x = true;\n",
        "    match x {\n",
        "        true => 1,\n",
        "        false => 0,\n",
        "    }\n",
        "    let _done = 0;\n",
        "}\n",
    ));
    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "exhaustive bool match must not warn as non-exhaustive: {warnings:?}"
    );
}

#[test]
fn tuple_literal_project_needs_irrefutable_followup() {
    let (errors, warnings) = parse_and_check(
        r"
fn classify(t: (i64, i64)) -> i64 {
    match t {
        (0, y) => y,
        (x, y) => x + y,
    }
}",
    );
    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert!(
        warnings
            .iter()
            .all(|warning| !matches!(warning.kind, TypeErrorKind::NonExhaustiveMatch)),
        "the irrefutable second tuple row must make the match exhaustive: {warnings:?}"
    );

    let (errors, _) = parse_and_check(
        r"
fn classify(t: (i64, i64)) -> i64 {
    match t {
        (0, y) => y,
    }
}",
    );
    let missing = errors
        .iter()
        .find(|error| matches!(error.kind, TypeErrorKind::NonExhaustiveMatch))
        .expect("a literal-only tuple row leaves the match non-exhaustive");
    assert_eq!(missing.severity, crate::error::Severity::Error);
    assert_eq!(missing.message, "non-exhaustive match: missing (_, _)");
}

#[test]
fn record_literal_project_needs_irrefutable_followup() {
    let (errors, warnings) = parse_and_check(
        r"type Point {
    x: i64;
    y: i64;
}

fn classify(p: Point) -> i64 {
    match p {
        Point { x: 0, y } => y,
        Point { x, y } => x + y,
    }
}
",
    );
    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert!(
        warnings
            .iter()
            .all(|warning| !matches!(warning.kind, TypeErrorKind::NonExhaustiveMatch)),
        "the irrefutable second record row must make the match exhaustive: {warnings:?}"
    );

    let (errors, _) = parse_and_check(
        r"type Point {
    x: i64;
    y: i64;
}

fn classify(p: Point) -> i64 {
    match p {
        Point { x: 0, y } => y,
    }
}
",
    );
    let missing = errors
        .iter()
        .find(|error| matches!(error.kind, TypeErrorKind::NonExhaustiveMatch))
        .expect("a literal-only record row leaves the match non-exhaustive");
    assert_eq!(missing.severity, crate::error::Severity::Error);
    assert_eq!(
        missing.message,
        "non-exhaustive match: missing Point { x: _, y: _ }"
    );
}

/// String matches are over an open domain; literal arms need a catch-all.
#[test]
fn typecheck_string_literal_missing_catchall_is_error() {
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() {\n",
        "    let s: string = \"maybe\";\n",
        "    match s {\n",
        "        \"yes\" => 1,\n",
        "        \"no\" => 0,\n",
        "    }\n",
        "    let _done = 0;\n",
        "}\n",
    ));
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "non-exhaustive literal string match must not be a warning: {warnings:?}"
    );
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::NonExhaustiveMatch)),
        "literal string missing catch-all must be an error: {errors:?}"
    );
}

#[test]
fn typecheck_string_literal_with_catchall_is_exhaustive() {
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() {\n",
        "    let s: string = \"maybe\";\n",
        "    match s {\n",
        "        \"yes\" => 1,\n",
        "        \"no\" => 0,\n",
        "        _ => -1,\n",
        "    }\n",
        "    let _done = 0;\n",
        "}\n",
    ));
    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "catch-all string match must not warn as non-exhaustive: {warnings:?}"
    );
}

#[test]
fn typecheck_float_literal_pattern_is_accepted() {
    let (errors, _) = parse_and_check(concat!(
        "fn main() -> i64 {\n",
        "    let x: f64 = -1.0;\n",
        "    match x {\n",
        "        -1.0 => 10,\n",
        "        _ => 0,\n",
        "    }\n",
        "}\n",
    ));
    assert!(
        !errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::InvalidOperation)),
        "float literal pattern must not emit InvalidOperation, got: {errors:?}"
    );
}

#[test]
fn typecheck_struct_pattern_unknown_field_errors() {
    let (errors, _) = parse_and_check(concat!(
        "type Point {\n    x: i64;\n    y: i64;\n}\n",
        "fn main() {\n",
        "    let p = Point { x: 1, y: 2 };\n",
        "    match p {\n",
        "        Point { x, z } => x,\n",
        "    }\n",
        "}\n",
    ));
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UndefinedField)),
        "expected UndefinedField error for unknown field 'z', got: {errors:?}"
    );
}

#[test]
fn typecheck_match_wrong_enum_variant_errors() {
    // Matching a Colour scrutinee with a Shape variant should be an error.
    let (errors, _) = parse_and_check(concat!(
        "enum Colour {\n    Red;\n    Green;\n    Blue;\n}\n",
        "enum Shape {\n    Circle(i32);\n    Rectangle(i32);\n}\n",
        "fn describe(c: Colour) -> i32 {\n",
        "    match c {\n",
        "        Circle(r) => r,\n",
        "        _ => 0,\n",
        "    }\n",
        "}\n",
    ));
    assert!(
        !errors.is_empty(),
        "expected type error for wrong-enum variant in match, got no errors"
    );
}

#[test]
fn typecheck_or_pattern_asymmetric_bindings_error() {
    let (errors, _) = parse_and_check(concat!(
        "fn main() {\n",
        "    let value = (1, 2);\n",
        "    match value {\n",
        "        (x, _) | (_, _) => 0,\n",
        "    }\n",
        "}\n",
    ));
    let err = errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch))
        .expect("expected asymmetric or-pattern binding diagnostic");
    assert_eq!(err.message, "or-pattern branches must bind the same names");
    assert!(
        err.notes
            .iter()
            .any(|(_, note, _)| note.contains("left branch binds `x`")),
        "expected left-branch binding note, got: {err:?}"
    );
    assert!(
        err.notes
            .iter()
            .any(|(_, note, _)| note.contains("right branch binds no names")),
        "expected right-branch binding note, got: {err:?}"
    );
}

#[test]
fn typecheck_or_pattern_symmetric_bindings_ok() {
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() -> i64 {\n",
        "    let value = (1, 2);\n",
        "    match value {\n",
        "        (x, _) | (_, x) => x,\n",
        "        _ => 0,\n",
        "    }\n",
        "}\n",
    ));
    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
}

#[test]
fn typecheck_or_pattern_incompatible_binding_types_error() {
    let (errors, _) = parse_and_check(concat!(
        "fn unwrap(result: Result<i64, string>) -> i64 {\n",
        "    match result {\n",
        "        Ok(x) | Err(x) => x,\n",
        "    }\n",
        "}\n",
    ));
    let err = errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch))
        .expect("expected incompatible or-pattern binding diagnostic");
    assert!(
        err.notes
            .iter()
            .any(|(_, note, _)| note.contains("left branch binds `x` as `i64`")),
        "expected left-branch type note, got: {err:?}"
    );
    assert!(
        err.notes
            .iter()
            .any(|(_, note, _)| note.contains("right branch binds `x` as `string`")),
        "expected right-branch type note, got: {err:?}"
    );
}

#[test]
fn typecheck_or_pattern_uppercase_binders_inconsistent_error() {
    // The or-pattern binding-consistency check must be
    // driven by the AUTHORITATIVE binding result (the env delta), not a casing
    // re-derivation.  `FOO` and `BAR` do not resolve as variants of `i64`, so
    // both are *binders*.  The two branches bind different names → inconsistent
    // → must raise OrPatternBindingMismatch.  The former casing heuristic dropped
    // uppercase binders, yielding two empty sets that compared equal and silently
    // accepted the mismatch (the left branch's binding won).
    let (errors, _) = parse_and_check(concat!(
        "fn f(x: i64) -> i64 {\n",
        "    match x {\n",
        "        FOO | BAR => FOO,\n",
        "        _ => 0,\n",
        "    }\n",
        "}\n",
    ));
    let err = errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch))
        .expect("FOO | BAR distinct uppercase binders must raise OrPatternBindingMismatch");
    assert!(
        err.notes
            .iter()
            .any(|(_, note, _)| note.contains("left branch binds `FOO`")),
        "expected left-branch binding note for `FOO`, got: {err:?}"
    );
    assert!(
        err.notes
            .iter()
            .any(|(_, note, _)| note.contains("right branch binds `BAR`")),
        "expected right-branch binding note for `BAR`, got: {err:?}"
    );
}

#[test]
fn typecheck_or_pattern_uppercase_binders_consistent_ok() {
    // The dual of the blocker: same uppercase binder on both sides is a
    // *consistent* binding and must be accepted (any casing): both branches
    // genuinely bind `FOO` at the same type.
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() -> i64 {\n",
        "    let x = 5;\n",
        "    match x {\n",
        "        FOO | FOO => FOO,\n",
        "    }\n",
        "}\n",
    ));
    assert!(
        !errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch)),
        "consistent uppercase binder `FOO | FOO` must not raise OrPatternBindingMismatch; got: {errors:?}"
    );
    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
}

#[test]
fn typecheck_or_pattern_unit_variants_bind_nothing_ok() {
    // Two unit-variant constructors bind NOTHING on both sides, so the branches
    // are consistent (empty == empty) and must be accepted.
    let (errors, _) = parse_and_check(concat!(
        "enum Color {\n    Red;\n    Green;\n    Blue;\n}\n",
        "fn f(c: Color) -> i64 {\n",
        "    match c {\n",
        "        Red | Green => 1,\n",
        "        Blue => 0,\n",
        "    }\n",
        "}\n",
    ));
    assert!(
        !errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch)),
        "constructor or-pattern `Red | Green` (binds nothing) must not raise \
         OrPatternBindingMismatch; got: {errors:?}"
    );
}

#[test]
fn typecheck_or_pattern_constructor_vs_binder_inconsistent_error() {
    // Mixed branch: a unit variant (`Red`, binds nothing) or a binder (`x`).
    // The binder is present in only one branch → inconsistent → must error.
    // This proves the classification is resolution-driven on BOTH sides: `Red`
    // resolves as a variant (no binder) while `x` does not (a binder).
    let (errors, _) = parse_and_check(concat!(
        "enum Color {\n    Red;\n    Green;\n    Blue;\n}\n",
        "fn f(c: Color) -> i64 {\n",
        "    match c {\n",
        "        Red | x => 1,\n",
        "        Blue => 0,\n",
        "    }\n",
        "}\n",
    ));
    let err = errors
        .iter()
        .find(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch))
        .expect("`Red | x` (constructor vs binder) must raise OrPatternBindingMismatch");
    assert!(
        err.notes
            .iter()
            .any(|(_, note, _)| note.contains("left branch binds no names")),
        "expected left-branch 'binds no names' note for unit variant `Red`, got: {err:?}"
    );
    assert!(
        err.notes
            .iter()
            .any(|(_, note, _)| note.contains("right branch binds `x`")),
        "expected right-branch binding note for `x`, got: {err:?}"
    );
}

#[test]
fn typecheck_or_pattern_regex_object_inconsistent_error() {
    // The env-delta consistency check sees the match object on one
    // branch only.
    let (errors, _) = parse_and_check(concat!(
        "fn f(s: string) -> i64 {\n",
        "    match s {\n",
        "        re\"(?P<x>a+)\" as m | re\"b+\" => 1,\n",
        "        _ => 0,\n",
        "    }\n",
        "}\n",
    ));
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch)),
        "regex object `m` present in only one or-branch must raise \
         OrPatternBindingMismatch; got: {errors:?}"
    );
}

#[test]
fn typecheck_or_pattern_unit_variant_vs_payload_binder_inconsistent_error() {
    // `Some(v) | None` over Option: the left binds the payload `v`, the right
    // (a unit variant) binds nothing → inconsistent.  Confirms payload binders
    // and unit-variant non-binders are reconciled by the same env-delta path.
    let (errors, _) = parse_and_check(concat!(
        "fn f(opt: Option<i64>) -> i64 {\n",
        "    match opt {\n",
        "        Some(v) | None => v,\n",
        "    }\n",
        "}\n",
    ));
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch)),
        "`Some(v) | None` must raise OrPatternBindingMismatch (payload binder absent \
         from the unit-variant branch); got: {errors:?}"
    );
}

#[test]
fn typecheck_or_pattern_error_scrutinee_no_cascade() {
    // Error-recovery guard: when the scrutinee type is unresolvable (here an
    // undefined function makes it `Ty::Error`), a bare identifier cannot be
    // classified as constructor-or-binder, so the binding-consistency check is
    // suppressed rather than cascading off the already-broken scrutinee.  Only
    // the root-cause error (the undefined function) is reported — NO
    // OrPatternBindingMismatch is piled on, even though `Red` and `Green` would
    // otherwise look like two distinct binders against an unknown type.
    let (errors, _) = parse_and_check(concat!(
        "enum Colour {\n    Red;\n    Green;\n}\n",
        "fn main() {\n",
        "    let _ = match missing() {\n",
        "        Red | Green => 0,\n",
        "    };\n",
        "}\n",
    ));
    assert!(
        !errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::OrPatternBindingMismatch)),
        "an or-pattern over an error-typed scrutinee must not cascade an \
         OrPatternBindingMismatch; got: {errors:?}"
    );
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UndefinedFunction)),
        "the root-cause undefined-function error must still be reported; got: {errors:?}"
    );
}

#[test]
fn var_named_like_unit_variant_still_binds() {
    // A `var` introduces a binding even if its name spells a unit variant.
    let (errors, _) = parse_and_check(concat!(
        "enum E {\n    a;\n    b;\n}\n",
        "fn f() -> i64 {\n",
        "    var a = 0;\n",
        "    a = a + 1;\n",
        "    a\n",
        "}\n",
    ));
    assert!(
        errors.is_empty(),
        "`var a` must bind a fresh i64 even though `a` is a unit variant of E; \
        got: {errors:?}"
    );
}

#[test]
fn typecheck_error_scrutinee_constructor_pattern_stays_fail_closed() {
    let (errors, _) = parse_and_check(concat!(
        "fn main() {\n",
        "    let _value = match missing {\n",
        "        Some(x) => x,\n",
        "        None => panic(\"boom\"),\n",
        "    };\n",
        "}\n",
    ));
    assert_eq!(
        errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedVariable))
            .count(),
        1,
        "expected only the errored scrutinee to report UndefinedVariable: {errors:?}"
    );
    assert!(
        errors
            .iter()
            .all(|e| !matches!(e.kind, TypeErrorKind::InferenceFailed)),
        "errored scrutinees must not seed constructor-pattern inference holes: {errors:?}"
    );
}

#[test]
fn typecheck_error_scrutinee_struct_pattern_no_undefined_variable_cascade() {
    let (errors, _) = parse_and_check(concat!(
        "type Point {\n    x: i64;\n    y: i64;\n}\n",
        "fn main() {\n",
        "    let _value = match missing {\n",
        "        Point { x, y } => x + y,\n",
        "    };\n",
        "}\n",
    ));
    assert_eq!(
        errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedVariable))
            .count(),
        1,
        "expected only the errored scrutinee to report UndefinedVariable: {errors:?}"
    );
}

#[test]
fn typecheck_error_scrutinee_struct_variant_pattern_no_cascade() {
    let (errors, _) = parse_and_check(concat!(
        "enum Shape {\n    Move { x: i64;  }\n}\n",
        "fn main() {\n",
        "    let _value = match missing {\n",
        "        Shape.Move { x } => x,\n",
        "    };\n",
        "}\n",
    ));
    assert_eq!(
        errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedVariable))
            .count(),
        1,
        "expected only the errored scrutinee to report UndefinedVariable: {errors:?}"
    );
}

#[test]
fn typecheck_error_scrutinee_struct_pattern_with_subpattern_no_cascade() {
    let (errors, _) = parse_and_check(concat!(
        "type Point {\n    x: i64;\n}\n",
        "fn main() {\n",
        "    let _value = match missing {\n",
        "        Point { x: inner_x } => inner_x,\n",
        "    };\n",
        "}\n",
    ));
    assert_eq!(
        errors
            .iter()
            .filter(|e| matches!(e.kind, TypeErrorKind::UndefinedVariable))
            .count(),
        1,
        "expected only the errored scrutinee to report UndefinedVariable: {errors:?}"
    );
}

#[test]
fn typecheck_bool_scrutinee_constructor_pattern_errors() {
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() {\n",
        "    match true {\n",
        "        Some(v) => 1,\n",
        "        None => 0,\n",
        "        _ => 2,\n",
        "    }\n",
        "}\n",
    ));
    assert!(
        errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::Mismatch { expected, actual }
                if expected == "bool" && actual == "Some"
        )),
        "expected constructor-pattern mismatch on bool scrutinee, got: {errors:?}"
    );
    assert!(
        errors
            .iter()
            .any(|e| e.message.contains("constructor pattern `Some`")),
        "expected fail-closed constructor-pattern diagnostic, got: {errors:?}"
    );
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "wildcard arm should suppress exhaustiveness follow-ons: {warnings:?}"
    );
}

#[test]
fn typecheck_int_scrutinee_struct_pattern_errors_without_binding_cascade() {
    let (errors, _) = parse_and_check(concat!(
        "type Point {\n    x: i64;\n}\n",
        "fn main() {\n",
        "    let _ = match 42 {\n",
        "        Point { x } => {\n",
        "            let _ = x;\n",
        "            0\n",
        "        }\n",
        "    };\n",
        "}\n",
    ));
    // The mismatched arm carries the one error; coverage over a refused
    // arm would only add a follow-on.
    assert_eq!(
        errors.len(),
        1,
        "expected only the type-pattern mismatch, got: {errors:?}"
    );
    assert!(
        errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::Mismatch { expected, actual }
                if expected == "i64" && actual == "Point"
        )),
        "expected type-pattern mismatch on i64 scrutinee, got: {errors:?}"
    );
    assert!(
        errors.iter().any(|e| e
            .message
            .contains("type pattern `Point` cannot match value of type `i64`")),
        "expected fail-closed type-pattern diagnostic, got: {errors:?}"
    );
    assert!(
        errors
            .iter()
            .all(|e| !matches!(e.kind, TypeErrorKind::UndefinedVariable)),
        "struct-pattern mismatch must not cascade into undefined-variable errors: {errors:?}"
    );
}

#[test]
fn typecheck_bool_scrutinee_tuple_pattern_errors_without_binding_cascade() {
    let (errors, _) = parse_and_check(concat!(
        "fn main() {\n",
        "    let _ = match true {\n",
        "        (left, right) => {\n",
        "            let _ = left;\n",
        "            let _ = right;\n",
        "            0\n",
        "        }\n",
        "        _ => 0,\n",
        "    };\n",
        "}\n",
    ));
    assert_eq!(
        errors.len(),
        1,
        "expected only the tuple-pattern mismatch, got: {errors:?}"
    );
    assert!(
        errors.iter().any(|e| matches!(
            &e.kind,
            TypeErrorKind::Mismatch { expected, actual }
                if expected == "bool" && actual == "tuple"
        )),
        "expected tuple-pattern mismatch on bool scrutinee, got: {errors:?}"
    );
    assert!(
        errors.iter().any(|e| e
            .message
            .contains("tuple pattern cannot match non-tuple type `bool`")),
        "expected fail-closed tuple-pattern diagnostic, got: {errors:?}"
    );
    assert!(
        errors
            .iter()
            .all(|e| !matches!(e.kind, TypeErrorKind::UndefinedVariable)),
        "tuple-pattern mismatch must not cascade into undefined-variable errors: {errors:?}"
    );
}

#[test]
fn typecheck_error_scrutinee_skips_exhaustiveness_follow_on() {
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() {\n",
        "    match missing {\n",
        "        true => 1,\n",
        "    }\n",
        "    let _done = 0;\n",
        "}\n",
    ));
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UndefinedVariable)),
        "expected primary undefined variable error, got: {errors:?}"
    );
    assert!(
        errors
            .iter()
            .all(|e| !matches!(e.kind, TypeErrorKind::NonExhaustiveMatch)),
        "Ty::Error scrutinee must not emit follow-on non-exhaustive errors: {errors:?}"
    );
    assert!(
        warnings
            .iter()
            .all(|w| !matches!(w.kind, TypeErrorKind::NonExhaustiveMatch)),
        "Ty::Error scrutinee must not emit follow-on non-exhaustive warnings: {warnings:?}"
    );
}

#[test]
fn typecheck_generic_enum_constructor_infers_type_args() {
    let output = check_source_allowing_prelude_redeclaration(concat!(
        "enum Option<T> {\n    Some(T);\n    None;\n}\n",
        "fn take_int(x: Option<i64>) -> Option<i64> { x }\n",
        "fn take_string(x: Option<string>) -> Option<string> { x }\n",
        "fn main() { take_int(Option.Some(42)); take_string(Option.Some(\"hello\")); }\n",
    ));
    assert!(
        output.errors.is_empty(),
        "unexpected errors: {:?}",
        output.errors
    );
}

#[test]
fn generic_enum_constructor_expected_context_coerces_payload_literal() {
    let source = concat!(
        "enum Option<T> {\n    Some(T);\n    None;\n}\n",
        "fn take_int(x: Option<i64>) -> Option<i64> { x }\n",
        "fn main() { take_int(Option.Some(42)); }\n",
    );
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    // The constructor and its payload are located by source offset rather than
    // by AST shape: `Type.Variant(..)` is not the same node kind as the retired
    // bare `Variant(..)`, and the coercion under test is about the recorded
    // expression types, not about which node the parser builds.
    let constructor = "Option.Some(42)";
    let inner_start = source.find(constructor).expect("constructor in source");
    let inner_call_span = &(inner_start..inner_start + constructor.len());
    let literal_start = source[inner_start..]
        .find("42")
        .expect("payload literal in constructor")
        + inner_start;
    let literal_span = &(literal_start..literal_start + 2);

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.allow_prelude_redeclaration = true;
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "unexpected errors: {:?}",
        output.errors
    );
    assert_eq!(
        output.expr_types.get(&SpanKey::in_module(literal_span, 0)),
        Some(&Ty::I64),
        "constructor payload literal should coerce to `i64`: {:?}",
        output.expr_types
    );
    assert_eq!(
        output
            .expr_types
            .get(&SpanKey::in_module(inner_call_span, 0)),
        Some(&Ty::named_in(&output.defs, "Option", vec![Ty::I64])),
        "constructor call should resolve to `Option<i64>`: {:?}",
        output.expr_types
    );
}

#[test]
fn builtin_result_constructors_materialize_output_types_without_call_type_args() {
    let source = concat!(
        "fn main() -> i64 {\n",
        "    Result.Ok(7);\n",
        "    Result.Err(9);\n",
        "    0\n",
        "}\n",
    );
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    let main_fn = result
        .program
        .items
        .iter()
        .find_map(|(item, _)| match item {
            Item::Function(function) if function.name == Ident::new("main") => Some(function),
            _ => None,
        })
        .expect("main function should exist");
    let Stmt::Expression((Expr::MethodCall { .. }, ok_call_span)) = &main_fn.body.stmts[0].0 else {
        panic!("expected first statement to be `Result.Ok(...)`");
    };
    let Stmt::Expression((Expr::MethodCall { .. }, err_call_span)) = &main_fn.body.stmts[1].0
    else {
        panic!("expected second statement to be `Result.Err(...)`");
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.len() == 2
            && output
                .errors
                .iter()
                .all(|error| { error.kind == crate::error::TypeErrorKind::ResultDropped }),
        "bare constructor values should be refused only as discarded Results: {:?}",
        output.errors
    );
    assert!(
        !output
            .call_type_args
            .contains_key(&SpanKey::in_module(ok_call_span, 0)),
        "builtin `Ok(...)` should not be serialized as a generic call: {:?}",
        output.call_type_args
    );
    assert!(
        !output
            .call_type_args
            .contains_key(&SpanKey::in_module(err_call_span, 0)),
        "builtin `Err(...)` should not be serialized as a generic call: {:?}",
        output.call_type_args
    );
    assert_eq!(
        output.expr_types.get(&SpanKey::in_module(ok_call_span, 0)),
        Some(&Ty::result(Ty::I64, Ty::I64)),
        "expected `Ok(7)` output type to materialize fully before serialization: {:?}",
        output.expr_types
    );
    assert_eq!(
        output.expr_types.get(&SpanKey::in_module(err_call_span, 0)),
        Some(&Ty::result(Ty::I64, Ty::I64)),
        "expected `Err(9)` output type to materialize fully before serialization: {:?}",
        output.expr_types
    );
}

#[test]
fn result_constructors_accept_unit_payloads() {
    let source = concat!(
        "fn ok_unit() -> Result<(), i64> { .Ok(()) }\n",
        "fn err_unit() -> Result<i64, ()> { .Err(()) }\n",
    );
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.is_empty(),
        "unexpected errors: {:?}",
        output.errors
    );
}

#[test]
fn ok_unit_match_pattern_accepted() {
    // `Ok(())` as a match arm pattern against `Result<(), E>` must not error.
    let (errors, _) = parse_and_check(concat!(
        "fn main() {\n",
        "    let r: Result<(), string> = .Ok(());\n",
        "    let _ = match r {\n",
        "        .Ok(()) => 0,\n",
        "        .Err(_) => 1,\n",
        "    };\n",
        "}\n",
    ));
    assert!(
        errors.is_empty(),
        "Ok(()) pattern in match arm against Result<(), E> must type-check: {errors:?}"
    );
}

#[test]
fn err_unit_match_pattern_accepted() {
    // `Err(())` as a match arm pattern against `Result<T, ()>` must not error.
    let (errors, _) = parse_and_check(concat!(
        "fn main() {\n",
        "    let r: Result<i64, ()> = .Err(());\n",
        "    let _ = match r {\n",
        "        .Ok(n) => n,\n",
        "        .Err(()) => 0,\n",
        "    };\n",
        "}\n",
    ));
    assert!(
        errors.is_empty(),
        "Err(()) pattern in match arm against Result<T, ()> must type-check: {errors:?}"
    );
}

#[test]
fn unit_match_pattern_accepted_on_unit_scrutinee() {
    // `()` as a top-level match pattern on a unit scrutinee must not error.
    let (errors, _) = parse_and_check(concat!(
        "fn unit_val() -> () { () }\n",
        "fn main() {\n",
        "    let _ = match unit_val() {\n",
        "        () => 0,\n",
        "    };\n",
        "}\n",
    ));
    assert!(
        errors.is_empty(),
        "() pattern against unit scrutinee must type-check: {errors:?}"
    );
}

#[test]
fn ok_unit_pattern_rejected_against_non_unit_ok_payload() {
    // `Ok(())` against `Result<i64, E>` must still be an error — the payload
    // type is `i64`, not unit, so the empty-tuple pattern is a mismatch.
    let (errors, _) = parse_and_check(concat!(
        "fn main() {\n",
        "    let r: Result<i64, string> = .Ok(1);\n",
        "    let _ = match r {\n",
        "        Ok(()) => 0,\n",
        "        Err(_) => 1,\n",
        "    };\n",
        "}\n",
    ));
    assert!(
        !errors.is_empty(),
        "Ok(()) against Result<i64, E> must produce a type error"
    );
}

#[test]
fn builtin_result_constructor_composite_output_type_fallbacks_materialize() {
    let source = concat!(
        "fn main() -> i64 {\n",
        "    Result.Ok(Option.Some(7));\n",
        "    Result.Err(Option.Some(9));\n",
        "    0\n",
        "}\n",
    );
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    let main_fn = result
        .program
        .items
        .iter()
        .find_map(|(item, _)| match item {
            Item::Function(function) if function.name == Ident::new("main") => Some(function),
            _ => None,
        })
        .expect("main function should exist");
    let Stmt::Expression((Expr::MethodCall { .. }, ok_call_span)) = &main_fn.body.stmts[0].0 else {
        panic!("expected first statement to be `Result.Ok(...)`");
    };
    let Stmt::Expression((Expr::MethodCall { .. }, err_call_span)) = &main_fn.body.stmts[1].0
    else {
        panic!("expected second statement to be `Result.Err(...)`");
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.len() == 2
            && output
                .errors
                .iter()
                .all(|error| { error.kind == crate::error::TypeErrorKind::ResultDropped }),
        "bare constructor values should be refused only as discarded Results: {:?}",
        output.errors
    );
    assert!(
        !output
            .call_type_args
            .contains_key(&SpanKey::in_module(ok_call_span, 0)),
        "builtin `Ok(...)` should not be serialized as a generic call: {:?}",
        output.call_type_args
    );
    assert!(
        !output
            .call_type_args
            .contains_key(&SpanKey::in_module(err_call_span, 0)),
        "builtin `Err(...)` should not be serialized as a generic call: {:?}",
        output.call_type_args
    );
    let expected = Ty::result(Ty::option(Ty::I64), Ty::option(Ty::I64));
    assert_eq!(
        output.expr_types.get(&SpanKey::in_module(ok_call_span, 0)),
        Some(&expected),
        "expected `Ok(Some(7))` output type to preserve composite fallback: {:?}",
        output.expr_types
    );
    assert_eq!(
        output.expr_types.get(&SpanKey::in_module(err_call_span, 0)),
        Some(&expected),
        "expected `Err(Some(9))` output type to preserve composite fallback: {:?}",
        output.expr_types
    );
}

/// A non-empty tuple payload destructure with every element
/// irrefutable (plain bindings) must be credited as covering the variant,
/// not rejected as non-exhaustive.
#[test]
fn typecheck_tuple_payload_destructure_is_exhaustive() {
    let (errors, _) = parse_and_check(
        r"
fn main() {
    let x: Option<(i64, i64)> = .Some((1, 2));
    let r = match x {
        .Some((a, b)) => a + b,
        .None => 0,
    };
    let _done = r;
}",
    );
    assert!(
        errors.is_empty(),
        "irrefutable tuple payload destructure must be exhaustive: {errors:?}"
    );
}

/// A struct-variant field typed as a tuple, fully destructured with bindings,
/// must also be credited as irrefutable via the same unified predicate.
#[test]
fn typecheck_struct_variant_tuple_field_destructure_is_exhaustive() {
    let (errors, _) = parse_and_check(
        r"enum Packet {
    Data { value: (i64, i64);  }
    Empty;
}

fn main() {
    let p: Packet = .Data { value: (1, 2) };
    let r = match p {
        .Data { value: (a, b) } => a + b,
        .Empty => 0,
    };
    let _done = r;
}
",
    );
    assert!(
        errors.is_empty(),
        "irrefutable tuple-typed struct-variant field destructure must be exhaustive: {errors:?}"
    );
}

/// A literal inside a tuple-typed struct-variant field would need a predicate
/// on the field's projection, which match lowering does not carry, so the
/// checker refuses the arm instead of crediting or lowering it.
#[test]
fn typecheck_struct_variant_tuple_field_with_literal_is_refused() {
    let (errors, _warnings) = parse_and_check(
        r"enum Packet {
    Data { value: (i64, i64);  }
    Empty;
}

fn main() {
    let p: Packet = .Data { value: (1, 2) };
    match p {
        .Data { value: (1, b) } => b,
        .Empty => 0,
    }
    let _done = 0;
}
",
    );
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UnsupportedPayloadSubpattern { .. })),
        "a literal inside a tuple-typed struct-variant field must be refused: {errors:?}"
    );
}

/// A literal inside a tuple payload is refused for the same reason: the
/// payload destructure binds every element unconditionally.
#[test]
fn typecheck_tuple_payload_with_literal_element_is_refused() {
    let (errors, _warnings) = parse_and_check(
        r"
fn main() {
    let x: Option<(i64, i64)> = .Some((1, 2));
    match x {
        .Some((1, b)) => b,
        .None => 0,
    }
    let _done = 0;
}",
    );
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::UnsupportedPayloadSubpattern { .. })),
        "a literal inside a tuple payload must be refused: {errors:?}"
    );
}

/// Negative control: arity mismatch between the tuple pattern and the
/// resolved tuple payload type must stay refutable — the new recursive
/// predicate must not credit a shape it can't actually zip element-wise.
/// The parser-adjacent `bind_pattern` arity check (patterns.rs, the
/// `Ty::Tuple` binding arm) independently reports `ArityMismatch` for the
/// same shape; this test additionally confirms the exhaustiveness predicate
/// does not compensate by wrongly crediting the arm, which would otherwise
/// suppress the `NonExhaustiveMatch` alongside it.
#[test]
fn typecheck_tuple_payload_arity_mismatch_is_one_error() {
    let (errors, _) = parse_and_check(
        r"
fn main() {
    let x: Option<(i64, i64)> = .Some((1, 2));
    match x {
        .Some((a, b, c)) => a,
        .None => 0,
    }
    let _done = 0;
}",
    );
    assert!(
        errors
            .iter()
            .any(|e| matches!(e.kind, TypeErrorKind::ArityMismatch)),
        "expected the pre-existing tuple-pattern arity check to fire: {errors:?}"
    );
    assert!(
        errors
            .iter()
            .all(|e| !matches!(e.kind, TypeErrorKind::NonExhaustiveMatch)),
        "a refused payload arm carries the only error, with no coverage follow-on: {errors:?}"
    );
}

/// Recursion depth: a two-level nested tuple (tuple-in-tuple) with every
/// leaf a plain binding must be credited as irrefutable, proving the
/// recursion is not hardcoded to a single level.
#[test]
fn typecheck_nested_tuple_payload_destructure_is_exhaustive() {
    let (errors, _) = parse_and_check(
        r"
fn main() {
    let x: Option<(i64, (i64, i64))> = .Some((1, (2, 3)));
    let r = match x {
        .Some((a, (b, c))) => a + b + c,
        .None => 0,
    };
    let _done = r;
}",
    );
    assert!(
        errors.is_empty(),
        "two-level nested tuple payload destructure must be exhaustive: {errors:?}"
    );
}

#[test]
fn empty_enum_match_has_never_type_and_inhabited_matches_are_rejected() {
    let (errors, _) = parse_and_check(
        "enum Empty {} fn impossible(value: Empty) -> i64 { match value {} } fn main() {}",
    );
    assert!(
        errors.is_empty(),
        "empty enum elimination must coerce to the result type: {errors:?}"
    );
    for source in [
        "type Empty {} fn wrong(value: Empty) -> i64 { match value {} } fn main() {}",
        "#[open] #[wire] enum Empty {} type Alias = Empty; fn wrong(value: Alias) -> i64 { match value {} }",
        "#[open] #[wire] enum Empty {} type Alias = Empty; fn wrong(value: Option<Alias>) -> i64 { match value { .None => 0 } }",
        "enum One {\n    Only;\n}\n\nfn wrong(value: One) -> i64 {\n    match value {\n    }\n}\n\nfn main() {}\n",
        "fn wrong(value: bool) -> i64 { match value {} } fn main() {}",
    ] {
        let (errors, _) = parse_and_check(source);
        assert!(
            errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::NonExhaustiveMatch),
            "inhabited empty match must be rejected: {errors:?}"
        );
    }
}

#[test]
fn enum_type_cannot_be_constructed_as_empty_record() {
    for source in [
        "enum Empty {} fn main() { let _value = Empty {}; }",
        "enum One {\n    Only;\n}\n\nfn main() {\n    let _value = One {  };\n}\n",
    ] {
        let (errors, _) = parse_and_check(source);
        assert!(
            errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::TypeUsedAsValue),
            "enum owner construction must be rejected: {errors:?}"
        );
    }
    let (errors, _) = parse_and_check("type Empty {} fn main() { let _value = Empty {}; }");
    assert!(
        errors.is_empty(),
        "empty records remain inhabited: {errors:?}"
    );
}

/// Tuple coverage is decided column by column: no single arm covers the whole
/// scrutinee, yet the arms jointly leave no `(bool, bool)` pair uncovered.
#[test]
fn tuple_columns_cover_jointly_without_any_catch_all_arm() {
    let (errors, _) = parse_and_check(
        r"
fn classify(t: (bool, bool)) -> i64 {
    match t {
        (true, false) => 0,
        (false, _) => 1,
        (true, true) => 2,
    }
}",
    );
    assert!(
        errors
            .iter()
            .all(|error| !matches!(error.kind, TypeErrorKind::NonExhaustiveMatch)),
        "jointly exhaustive tuple columns must be accepted: {errors:?}"
    );
}

/// The negative control for the case above: drop one pair and the diagnostic
/// names the shape that is missing.
#[test]
fn tuple_columns_missing_one_pair_names_the_uncovered_shape() {
    let (errors, _) = parse_and_check(
        r"
fn classify(t: (bool, bool)) -> i64 {
    match t {
        (true, false) => 0,
        (false, false) => 1,
        (true, true) => 2,
    }
}",
    );
    let missing = errors
        .iter()
        .find(|error| matches!(error.kind, TypeErrorKind::NonExhaustiveMatch))
        .expect("expected the uncovered tuple shape to be an error");
    assert_eq!(missing.severity, crate::error::Severity::Error);
    assert_eq!(
        missing.message,
        "non-exhaustive match: missing (false, true)"
    );
    assert_eq!(
        missing.suggestions,
        vec!["add the arm `(false, true) => ...`".to_string()]
    );
}

/// A wildcard arm covers every remaining tuple value.
#[test]
fn tuple_wildcard_arm_covers_the_scrutinee() {
    let (errors, _) = parse_and_check(
        r"
fn classify(t: (bool, i64)) -> i64 {
    match t {
        (true, 0) => 0,
        _ => 1,
    }
}",
    );
    assert!(
        errors
            .iter()
            .all(|error| !matches!(error.kind, TypeErrorKind::NonExhaustiveMatch)),
        "a wildcard arm covers the tuple scrutinee: {errors:?}"
    );
}

/// Nested constructors are covered recursively: the `Some` column is split
/// again over the enum it carries.
#[test]
fn nested_option_column_inside_a_tuple_is_covered_recursively() {
    let source = r"enum Colour {
    Red;
    Blue;
}

fn classify(t: (Option<Colour>, bool)) -> i64 {
    match t {
        (.Some(.Red), _) => 0,
        (.Some(.Blue), _) => 1,
        (.None, _) => 2,
    }
}
";
    let (errors, _) = parse_and_check(source);
    assert!(
        errors
            .iter()
            .all(|error| !matches!(error.kind, TypeErrorKind::NonExhaustiveMatch)),
        "every nested constructor is named, so the match is exhaustive: {errors:?}"
    );

    let (errors, _) = parse_and_check(
        r"enum Colour {
    Red;
    Blue;
}

fn classify(t: (Option<Colour>, bool)) -> i64 {
    match t {
        (.Some(.Red), _) => 0,
        (.None, _) => 2,
    }
}
",
    );
    let missing = errors
        .iter()
        .find(|error| matches!(error.kind, TypeErrorKind::NonExhaustiveMatch))
        .expect("expected the uncovered nested shape to be an error");
    assert_eq!(
        missing.message,
        "non-exhaustive match: missing (Some(Blue), _)"
    );
}

/// An integer column has no enumerable constructor space, so literal arms
/// alone never cover it.
#[test]
fn integer_column_inside_a_tuple_still_needs_a_wildcard() {
    let (errors, _) = parse_and_check(
        r"
fn classify(t: (bool, i64)) -> i64 {
    match t {
        (true, 0) => 0,
        (false, 0) => 1,
    }
}",
    );
    let missing = errors
        .iter()
        .find(|error| matches!(error.kind, TypeErrorKind::NonExhaustiveMatch))
        .expect("expected the open integer column to be an error");
    assert_eq!(
        missing.message,
        "non-exhaustive match: missing (true, _), (false, _)"
    );
}

#[test]
fn literal_patterns_fit_the_settled_type_inside_aggregate_patterns() {
    for (value, ty, pattern) in [
        ("5", "u8", "300"),
        ("5", "u8", "-1"),
        ("1.0", "f32", "340282350000000000000000000000000000000000.0"),
    ] {
        for pattern_first in [true, false] {
            let arm =
                format!("match (k, Option.Some(k)) {{ (_, .Some({pattern})) => {{}}, _ => {{}} }}");
            let requirement = format!("let fixed: {ty} = k;");
            let uses = if pattern_first {
                format!("{arm} {requirement}")
            } else {
                format!("{requirement} {arm}")
            };
            let source = format!("fn f() {{ let k = {value}; {uses} }}");
            let output = check_source(&source);
            let start = source.rfind(pattern).unwrap();
            let [error] = output.errors.as_slice() else {
                panic!("{source}: {:?}", output.errors)
            };
            assert_eq!(error.kind, TypeErrorKind::RangePattern, "{source}");
            assert_eq!(error.span, start..start + pattern.len(), "{source}");
        }
    }
}

#[test]
fn int_pattern_class_points_to_the_float_use_in_both_orders() {
    for (binding, pattern, required, read) in [
        (
            "let k = 5;",
            "match k { 5 => {}, _ => {} }",
            "let result: f64 = k;",
            "let _ = result;",
        ),
        (
            "let k = Option.Some(5);",
            "match k { .Some(5) => {}, _ => {} }",
            "let result: Option<f64> = k;",
            "let _ = result ?? 0.0;",
        ),
    ] {
        for uses in [
            format!("{pattern} {required}"),
            format!("{required} {pattern}"),
        ] {
            let source = format!("fn f() {{ {binding} {uses} {read} }}");
            let output = check_source(&source);
            let use_span = source.find(required).unwrap() + required.rfind("k;").unwrap();
            let [error] = output.errors.as_slice() else {
                panic!("{source}: {:?}", output.errors)
            };
            assert_eq!(error.span, use_span..use_span + 1, "{source}");
            assert_eq!(
                error.kind,
                TypeErrorKind::Mismatch {
                    expected: "f64".into(),
                    actual: "i64".into()
                },
                "{source}"
            );
        }
    }
}

#[test]
fn an_integer_pattern_and_a_float_fallback_conflict_at_the_float() {
    let source =
        "fn f() { let o = Option.Some(5); match o { .Some(5) => {}, _ => {} } let _ = o ?? 0.0; }";
    let output = check_source(source);
    let start = source.find("0.0").unwrap();
    let [error] = output.errors.as_slice() else {
        panic!("{:?}", output.errors)
    };
    assert_eq!(error.span, start..start + 3);
    assert_eq!(
        error.kind,
        TypeErrorKind::Mismatch {
            expected: "i64".into(),
            actual: "f64".into()
        }
    );
}

#[test]
fn regex_object_diagnostics_show_the_fields() {
    for (body, display) in [("m.nope", false), ("{ println(m); m.x }", true)] {
        let source = format!(
            r#"fn f(s: string) -> string {{
            match s {{ re"(?P<x>a)(?P<y>b)?" as m => {body}, _ => "" }}
        }}"#
        );
        let (errors, _) = parse_and_check(&source);
        assert_eq!(errors.len(), 1, "{errors:?}");
        let error = &errors[0];
        assert!(
            error
                .message
                .contains("regex match object { x: string, y: Option<string> }"),
            "{error:?}"
        );
        if display {
            assert!(
                error.suggestions.iter().any(|help| help.contains("field")),
                "{error:?}"
            );
        }
    }
}

#[test]
fn incompatible_regex_object_alternatives_report_only_the_shape_mismatch() {
    let (errors, _) = parse_and_check(
        r#"fn f(s: string) -> string {
        match s { re"(?P<x>a)" as m | re"(?P<x>b)?" as m => m.x, _ => "" }
    }"#,
    );
    assert_eq!(errors.len(), 1, "{errors:?}");
    let error = &errors[0];
    assert_eq!(error.kind, TypeErrorKind::OrPatternBindingMismatch);
    for ty in ["string", "Option<string>"] {
        assert!(
            error
                .notes
                .iter()
                .any(|(_, note, _)| note.contains(&format!("x: {ty}"))),
            "{error:?}"
        );
    }
}

#[test]
fn pool_and_start_errors_need_future_variant_coverage() {
    for (ty, arms) in [
        ("OffloadError", ".TimedOut => 1, .Failed => 2,"),
        (
            "StartError<Worker>",
            ".Full(_) => 1, .Stopping(_) => 2, .Faulted(_) => 3,",
        ),
    ] {
        let source = format!("actor Worker {{ receive fn ping() {{}} }} fn code(consume error: {ty}) -> i64 {{ match error {{ {arms} }} }}");
        let (errors, _) = parse_and_check_with_stdlib(&source);
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(errors[0].message.contains("open enum"), "{errors:?}");
        let (errors, _) =
            parse_and_check_with_stdlib(&source.replace(arms, &format!("{arms} _ => 0,")));
        assert!(errors.is_empty(), "{errors:?}");
    }
}
