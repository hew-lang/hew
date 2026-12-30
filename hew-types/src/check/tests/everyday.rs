use super::*;

#[test]
fn missing_bound_lists_visible_traits_and_keeps_each_call() {
    let source = "trait Rate { fn fee(self) -> i64; }
        trait Tax { fn fee(self) -> i64; }
        fn total<T>(x: T) -> i64 { x.fee() + x.fee() }";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 2, "{errors:?}");
    for error in errors {
        let help = error.suggestions.join(" ");
        assert!(
            help.contains("T: Rate") && help.contains("T: Tax"),
            "{error:?}"
        );
    }
    let errors = check_source(&source.replace("<T>", "<T: Rte>")).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].kind, TypeErrorKind::UndefinedType);
    assert!(errors[0].suggestions.join(" ").contains("T: Rate"));
}

#[test]
fn closed_scope_points_to_the_previous_declaration() {
    for body in [
        "{ let total = 1; println(total); } println(total);",
        "for total in 0..3 { println(total); } println(total);",
    ] {
        let src = format!("fn main() {{ {body} }}");
        let errors = check_source(&src).errors;
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert_eq!(errors[0].kind, TypeErrorKind::UndefinedVariable);
        let [(at, _, _)] = errors[0].notes.as_slice() else {
            panic!("{errors:?}");
        };
        assert_eq!(at.start, src.find("total").unwrap(), "{errors:?}");
    }
}

#[test]
fn closed_scope_note_stays_inside_its_function() {
    for src in [
        "fn tag(consume prefix: string) -> string { prefix }
         fn main() { println(prefix); }",
        "type A { n: i64; } type B { n: i64; }
         impl A { fn show(self, prefix: string) { println(prefix); } }
         impl B { fn show(self) { println(prefix); } }
         fn main() { A { n: 1 }.show(\"a\"); B { n: 1 }.show(); }",
    ] {
        let errors = check_source(src).errors;
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert_eq!(errors[0].message, "undefined variable `prefix`");
        assert!(errors[0].notes.is_empty(), "{errors:?}");
    }
}

#[test]
fn closed_scope_keeps_spelling_suggestions() {
    let src =
        "fn main() { let totals = 2; { let total = 1; println(total); } println(total + totals); }";
    let errors = check_source(src).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].notes.len(), 1, "{errors:?}");
    assert_eq!(errors[0].suggestions, ["totals"], "{errors:?}");
}

#[test]
fn machine_error_preserves_constructor() {
    let src = "machine Gate { events { Go; } state Idle; on Go: Idle => Lost; }
               fn main() { let _g = Gate.Idle; }";
    let errors = check_source(src).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].kind, TypeErrorKind::MachineDeclaration);
}

#[test]
fn closure_argument_contract_precedes_its_body_errors() {
    let src = "fn apply(f: fn(i64) -> bool) -> bool { f(1) }
               fn main() { let high: i64 = 2; let test = |x: string| x > high; println(apply(test)); }";
    let errors = check_source(src).errors;
    assert_eq!(&src[errors[0].span.clone()], "test", "{errors:?}");
    assert!(errors[0].message.contains("fn(i64) -> bool"));
}

#[test]
fn consumed_capture_has_no_move_advice() {
    let errors = check_source("#[linear] type Ticket { n: i64; }
        impl Ticket { #[on(abandon)] fn drop_it(consume self) {} fn redeem(consume self) -> i64 { self.n } }
        fn use_it(consume ticket: Ticket) { println(ticket.redeem()); let f = |x: i64| x + ticket.n; println(f(1)); }").errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].kind, TypeErrorKind::UseAfterConsume);
}

#[test]
fn checker_owns_lowering_refusals() {
    for (src, kind) in [
        (
            "fn get(xs: Vec<*const u8>) { let _ = xs[0]; }",
            TypeErrorKind::VecElementLimit,
        ),
        (
            "fn main() { let xs = [|x: i64| x + 1]; let _ = xs[0..1]; }",
            TypeErrorKind::VecElementLimit,
        ),
        (
            "impl<T> Option<T> { fn value(self) -> i64 { 0 } }",
            TypeErrorKind::ImplReceiver,
        ),
        (
            "fn main() { let inner = actor |y: i64| -> i64 { inner; y } ; }",
            TypeErrorKind::RecursiveLambdaActor,
        ),
    ] {
        let errors = check_source(src).errors;
        assert_eq!(errors.len(), 1, "{src}: {errors:?}");
        assert_eq!(errors[0].kind, kind, "{src}: {errors:?}");
    }
}

#[test]
fn unit_elements_can_be_read_from_a_vector() {
    let errors = check_source(
        "fn first(xs: Vec<()>) { xs[0] } fn some(xs: Vec<()>) -> Vec<()> { xs[0..1] }",
    )
    .errors;
    assert!(errors.is_empty(), "{errors:?}");
}

#[test]
fn changed_field_and_trait_method_report_each_stale_name_once() {
    let source = "type Row { count: i64; }
        trait Cost { fn total(self) -> i64; }
        impl Cost for Row { fn fee(self) -> i64 { 2 } }
        fn main() { let _r = Row { qty: 1 }; }";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 2, "{errors:?}");
    for (old, new) in [("fee", "total"), ("qty", "count")] {
        assert!(
            errors.iter().any(|error| &source[error.span.clone()] == old
                && error.suggestions.iter().any(|item| item == new)),
            "{errors:?}"
        );
    }
}

#[test]
fn changed_variant_reports_the_payload_at_both_constructors() {
    let source = "enum Shade { Blue(i64); }
        fn main() { let _x: Shade = Shade.Blue; let _y: Shade = .Blue; }";
    let errors = check_source(source).errors;
    assert_eq!(errors.len(), 2, "{errors:?}");
    for error in errors {
        assert_eq!(error.kind, TypeErrorKind::PathKindMismatch);
        assert!(error.message.contains("1 argument"), "{error:?}");
    }
}

#[test]
fn a_variant_without_its_payload_shows_the_form_to_write() {
    for (written, shown) in [
        (
            "ActorError.Refused",
            "write `ActorError.Refused(value)`, with a value of type `string`",
        ),
        ("ActorError.Failed", "write `ActorError.Failed(value)`"),
        ("Option.Some", "write `Option.Some(value)`"),
        ("Result.Err", "write `Result.Err(value)`"),
        (
            "Shade.Pair",
            "write `Shade.Pair(value1, value2)`, with values of types `i64`, `string`",
        ),
        ("Shade.Mix", "write `Shade.Mix { red: .. }`"),
    ] {
        let source = format!(
            "enum Shade {{ Pair(i64, string); Mix {{ red: i64; }} }}
             fn main() {{ let _x = {written}; }}"
        );
        let errors = check_source(&source).errors;
        assert_eq!(errors.len(), 1, "{written}: {errors:?}");
        assert_eq!(
            errors[0].kind,
            TypeErrorKind::PathKindMismatch,
            "{errors:?}"
        );
        assert_eq!(errors[0].suggestions, [shown], "{errors:?}");
        assert!(errors[0].message.contains(written), "{errors:?}");
    }
    let errors = check_source("fn main() { let _x: Option<i64> = .Some; }").errors;
    assert_eq!(
        errors[0].suggestions,
        ["write `Option.Some(value)`, with a value of type `i64`"]
    );
}

#[test]
fn an_error_never_shows_an_internal_variant_path() {
    for written in ["ActorError.Dead()", "ActorError.Gone", "ActorError.Refused"] {
        let errors = check_source(&format!("fn main() {{ let _x = {written}; }}")).errors;
        for error in &errors {
            assert!(
                !error.message.contains("::") && !error.message.contains("std.builtins"),
                "{written}: {errors:?}"
            );
        }
        assert!(!errors.is_empty(), "{written}");
    }
}
