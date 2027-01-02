#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

use crate::error::Severity;

#[test]
fn warn_unused_variable() {
    let source = "fn main() { let unused_var = 42; }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
    let hit = output
        .warnings
        .iter()
        .find(|w| w.message.contains("unused variable `unused_var`"))
        .expect("expected unused variable warning");
    assert_eq!(hit.kind, TypeErrorKind::UnusedVariable);
}

#[test]
fn unused_variable_warnings_follow_declaration_order() {
    // Scope-exit lints walk the scope's bindings. With enough bindings in one
    // scope, any hash-ordered walk reorders them, so every fresh checker must
    // report them in source order.
    let bindings: Vec<String> = (0..40)
        .map(|index| format!("    let unused_{index} = {index};"))
        .collect();
    let source = format!("fn main() {{\n{}\n}}", bindings.join("\n"));
    let result = hew_parser::parse(&source);
    for _ in 0..3 {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&result.program);
        let starts: Vec<usize> = output
            .warnings
            .iter()
            .filter(|w| w.kind == TypeErrorKind::UnusedVariable)
            .map(|w| w.span.start)
            .collect();
        assert_eq!(starts.len(), 40, "warnings: {:?}", output.warnings);
        assert!(
            starts.windows(2).all(|pair| pair[0] < pair[1]),
            "unused-variable warnings out of source order: {starts:?}"
        );
    }
}

#[test]
fn defer_body_warns_once_across_its_exits() {
    // A defer body is checked again at each exit to apply that exit's move
    // state; its warnings belong to the one check at its registration.
    let source = "fn pick(n: i64) -> i64 {\n    defer {\n        let unused_in_defer = 5;\n    }\n    if n == 1 {\n        return 1;\n    }\n    if n == 2 {\n        return 2;\n    }\n    3\n}\nfn main() { let _ = pick(1); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
    let hits = output
        .warnings
        .iter()
        .filter(|w| w.message.contains("unused variable `unused_in_defer`"))
        .count();
    assert_eq!(hits, 1, "warnings: {:?}", output.warnings);
}

#[test]
fn redefined_binding_warns_at_its_own_position() {
    // A same-scope redefinition replaces the earlier binding; its lint must
    // follow the bindings declared between the two, not the first slot.
    let source = "fn main() {\n    let a1 = 1;\n    let a2 = 2;\n    let a1 = 3;\n}";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let unused: Vec<(usize, &str)> = output
        .warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::UnusedVariable)
        .map(|w| (w.span.start, source[w.span.clone()].trim()))
        .collect();
    assert_eq!(unused, [(36, "a2"), (52, "a1")], "{:?}", output.warnings);
}

#[test]
fn shared_bare_variant_resolves_to_first_declared_enum() {
    // Several enums share `Red`; the bare-variant refusal must name the same
    // owner every run, whatever order the type table iterates in.
    let enums: Vec<String> = (0..12)
        .map(|index| format!("enum Paint{index} {{ Red; Shade{index}; }}"))
        .collect();
    let source = format!("{}\nfn main() {{ let _x = Red; }}", enums.join("\n"));
    let result = hew_parser::parse(&source);
    for _ in 0..3 {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&result.program);
        let refusal = output
            .errors
            .iter()
            .find(|error| error.kind == TypeErrorKind::BareVariantExpr)
            .unwrap_or_else(|| panic!("bare variant refused: {:?}", output.errors));
        assert_eq!(
            refusal.suggestions,
            ["replace `Red` with `Paint0.Red`"],
            "{refusal:?}"
        );
    }
}

#[test]
fn raii_handle_bindings_suppress_unused_lint_but_plain_still_warns() {
    // A `#[resource]` and a `#[linear]` handle exist to be dropped/consumed:
    // binding one for its scope-exit drop is the use, so the unused-binding lint
    // must stay silent. A plain scalar in the same scope must still warn — the
    // suppression is type-targeted, not a blanket disable.
    let source = "\
#[resource]
type Guard {
    id: i64;
}

impl Guard {
    fn close(consume self) {}
}

fn open() -> Guard {
    Guard { id: 1 }
}

#[linear]
type Txn {
    id: i64;
}

impl Txn {
    fn commit(consume self) -> i64 {
        0
    }

    #[on(abandon)]
    fn void(consume self) {}
}

fn mk() -> Txn {
    Txn { id: 0 }
}

fn main() {
    let g = open();
    let t = mk();
    let plain = 42;
}
";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
    let unused = |n: &str| {
        output
            .warnings
            .iter()
            .any(|w| w.message.contains(&format!("unused variable `{n}`")))
    };
    assert!(
        !unused("g"),
        "resource handle must not warn unused: {:?}",
        output.warnings
    );
    assert!(
        !unused("t"),
        "linear handle must not warn unused: {:?}",
        output.warnings
    );
    assert!(
        unused("plain"),
        "plain scalar must still warn unused: {:?}",
        output.warnings
    );
}

#[test]
fn warn_var_never_mutated() {
    let source = "fn main() { var x = 10; println(x); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
    let hit = output
        .warnings
        .iter()
        .find(|w| w.message.contains("never reassigned"))
        .expect("expected unmutated var warning");
    assert_eq!(hit.kind, TypeErrorKind::UnusedMut);
    assert!(
        hit.suggestions.iter().any(|s| s.contains("let")),
        "should suggest using `let`, got: {:?}",
        hit.suggestions
    );
}

#[test]
fn no_warn_underscore_prefix() {
    let source = "fn main() { let _unused = 42; }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.message.contains("_unused")),
        "should not warn on _ prefix, got: {:?}",
        output.warnings
    );
}

// -----------------------------------------------------------------------
// Lint / warning regression tests
// -----------------------------------------------------------------------

#[test]
fn canonical_prelude_manifest_imports_are_exempt_from_unused_imports() {
    let mut checker = Checker::default();
    checker
        .canonical_std_root_sources
        .insert("std.prelude".to_string());

    assert!(checker.is_canonical_prelude_manifest_import(None));
    assert!(checker.is_canonical_prelude_manifest_import(Some("std.prelude")));
    assert!(!checker.is_canonical_prelude_manifest_import(Some("std.math")));
}

/// `set_repl_fragment` suppresses the four whole-program completeness lints
/// (`UnusedImport`, `DeadCode`, `UnusedVariable`, `UnusedMut`) that misfire on
/// a synthetic `hew eval` fragment, while the default checker still emits every
/// one. This is the contract the eval REPL relies on; `hew check`/`hew build`
/// leave the flag at its `false` default and must keep emitting the lints.
#[test]
fn repl_fragment_suppresses_completeness_lints_default_keeps_them() {
    const SOURCE: &str = r"
import std.math;

fn dead_helper() -> i64 { 5 }

fn main() {
    let unused_binding = 41;
    var never_reassigned = 7;
    let _kept = never_reassigned + 1;
}
";
    let parsed = hew_parser::parse(SOURCE);
    assert!(
        parsed.errors.is_empty(),
        "fixture should parse cleanly, got: {:?}",
        parsed.errors
    );

    let has = |warnings: &[TypeError], kind: &TypeErrorKind, needle: &str| {
        warnings
            .iter()
            .any(|w| &w.kind == kind && w.message.contains(needle))
    };

    // Default mode: every completeness lint fires.
    let mut default_checker = Checker::new(test_registry());
    let default_out = default_checker.check_program(&parsed.program);
    assert!(
        has(&default_out.warnings, &TypeErrorKind::UnusedImport, "math"),
        "default should warn unused import, got: {:?}",
        default_out.warnings
    );
    assert!(
        has(
            &default_out.warnings,
            &TypeErrorKind::Lint(LintId::DeadCode),
            "dead_helper"
        ),
        "default should warn dead code, got: {:?}",
        default_out.warnings
    );
    assert!(
        has(
            &default_out.warnings,
            &TypeErrorKind::UnusedVariable,
            "unused_binding"
        ),
        "default should warn unused variable, got: {:?}",
        default_out.warnings
    );
    assert!(
        has(
            &default_out.warnings,
            &TypeErrorKind::UnusedMut,
            "never_reassigned"
        ),
        "default should warn unused mut, got: {:?}",
        default_out.warnings
    );

    // REPL-fragment mode: none of the four fire, and suppression does not
    // manufacture an error.
    let mut repl_checker = Checker::new(test_registry());
    repl_checker.set_repl_fragment();
    let repl_out = repl_checker.check_program(&parsed.program);
    let suppressed = [
        TypeErrorKind::UnusedImport,
        TypeErrorKind::Lint(LintId::DeadCode),
        TypeErrorKind::UnusedVariable,
        TypeErrorKind::UnusedMut,
    ];
    assert!(
        repl_out
            .warnings
            .iter()
            .all(|w| !suppressed.contains(&w.kind)),
        "repl_fragment should suppress all four completeness lints, got: {:?}",
        repl_out.warnings
    );
    assert!(
        repl_out.errors.is_empty(),
        "repl_fragment fixture should have no errors, got: {:?}",
        repl_out.errors
    );
}

/// Dead-code findings are collected from `fn_def_spans`, a `HashMap` whose
/// iteration order is unspecified. Emission must sort by `(span, fn_name)`
/// before pushing warnings so the diagnostic order a user sees is
/// deterministic and matches source order, not hash-bucket order.
#[test]
fn dead_code_warnings_are_emitted_in_source_span_order() {
    const SOURCE: &str = r"
fn zeta() -> i64 { 1 }
fn mike() -> i64 { 2 }
fn alpha() -> i64 { 3 }
fn quebec() -> i64 { 4 }
fn india() -> i64 { 5 }
fn charlie() -> i64 { 6 }

fn main() {}
";
    let parsed = hew_parser::parse(SOURCE);
    assert!(
        parsed.errors.is_empty(),
        "fixture should parse cleanly, got: {:?}",
        parsed.errors
    );

    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);

    let dead_code_spans: Vec<usize> = output
        .warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode))
        .map(|w| w.span.start)
        .collect();

    assert_eq!(
        dead_code_spans.len(),
        6,
        "expected one dead_code warning per unreferenced function, got: {:?}",
        output.warnings
    );
    let mut expected_sorted = dead_code_spans.clone();
    expected_sorted.sort_unstable();
    assert_eq!(
        dead_code_spans, expected_sorted,
        "dead_code warnings must be emitted in ascending source-span order, \
         not HashMap iteration order: {:?}",
        output.warnings
    );
}

#[test]
fn where_clause_assoc_binding_projects_iterator_item_in_generic_body() {
    let result = hew_parser::parse(
        r"
        fn first_or_zero<I>(var it: I) -> i64
        where
            I: Iterator<Item = i64>,
        {
            match it.next() {
                .Some(x) => x,
                .None => 0,
            }
        }

        fn main() -> i64 {
            var v: Vec<i64> = Vec.new();
            v.push(42);
            first_or_zero(v.into_iter())
        }
        ",
    );
    assert!(
        result.errors.is_empty(),
        "unexpected parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&result.program);

    assert!(
        output.warnings.is_empty(),
        "unexpected warnings: {:?}",
        output.warnings
    );
    assert!(
        output.errors.is_empty(),
        "Iterator<Item = i64> should project I::Item to i64 in a generic body: {:?}",
        output.errors
    );
    assert!(
        output
            .pattern_resolutions
            .values()
            .flat_map(|arm| arm.payload_bindings.iter())
            .any(|payload| payload.binding_name == "x" && payload.ty == Ty::I64),
        "match payload binding from Option<I::Item> should be published as i64: {:?}",
        output.pattern_resolutions
    );
}

#[test]
fn where_clause_assoc_binding_projects_non_iterator_assoc_type() {
    let (errors, warnings) = parse_and_check(
        r"trait Projector {
    type Output;
    fn get(self) -> Self.Output;
}

type Meter {
    value: i64;
}

impl Projector for Meter {
    type Output = i64;

    fn get(self) -> i64 {
        self.value
    }
}

fn read<P>(p: P) -> i64 where P: Projector<Output = i64> {
    p.get()
}

fn main() -> i64 {
    read(Meter { value: 42 })
}
",
    );

    assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
    assert!(
        errors.is_empty(),
        "where-clause associated-type projection should not be Iterator-specific: {errors:?}"
    );
}

#[test]
fn unbound_where_clause_assoc_projection_remains_type_error() {
    let (errors, _warnings) = parse_and_check_with_stdlib(
        r"
        fn first_or_zero<I>(var it: I) -> i64
        where
            I: Iterator,
        {
            match it.next() {
                .Some(x) => x,
                .None => 0,
            }
        }
        ",
    );

    assert!(
        errors.iter().any(|error| error.message.contains("I.Item")),
        "unbound I::Item must remain unresolved/fail-closed; got {errors:?}"
    );
}

#[test]
fn call_site_rejects_assoc_binding_mismatch() {
    let (errors, _warnings) = parse_and_check_with_stdlib(
        r#"
        fn first_or_zero<I>(var it: I) -> i64
        where
            I: Iterator<Item = i64>,
        {
            match it.next() {
                .Some(x) => x,
                .None => 0,
            }
        }

        fn main() -> i64 {
            let v: Vec<string> = Vec.new();
            v.push("not an integer");
            first_or_zero(v.into_iter())
        }
        "#,
    );

    assert!(
        errors.iter().any(|error| {
            error.kind == TypeErrorKind::BoundsNotSatisfied
                && error.message.contains("Iterator<Item = i64>")
                && error.message.contains("string")
        }),
        "Vec<string> must not satisfy Iterator<Item = i64>; got {errors:?}"
    );
}

#[test]
fn builtin_print_registration_keeps_display_bounds_on_bare_names() {
    let mut checker = Checker::new(test_registry());
    checker.register_builtins();

    let display = checker
        .lang_trait(crate::LangItem::Display)
        .expect("builtins register Display");
    for name in ["print", "println", "to_string"] {
        let sig = checker
            .sigs()
            .test_entry(name)
            .unwrap_or_else(|| panic!("missing builtin signature for {name}"));
        assert_eq!(
            sig.type_params
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>(),
            vec!["T".to_string()],
            "{name} should expose a single generic parameter"
        );
        assert_eq!(
            sig.bounds.of(sig.type_params[0].id).collect::<Vec<_>>(),
            vec![&crate::check::TraitRef::bare(display)],
            "{name} should bound its parameter by the prelude Display"
        );
    }
}

#[test]
fn print_and_println_reject_struct_without_display_impl() {
    let (errors, warnings) = parse_and_check_with_stdlib(
        r"type Hidden {
    value: i64;
}

fn main() {
    let hidden = Hidden { value: 1 };
    print(hidden);
    println(hidden);
}
",
    );

    assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
    let bounds_errors: Vec<_> = errors
        .iter()
        .filter(|error| {
            error.kind == TypeErrorKind::BoundsNotSatisfied && error.message.contains("Display")
        })
        .collect();
    assert_eq!(
        bounds_errors.len(),
        2,
        "print/println should reject values without Display: {errors:?}"
    );
}

#[test]
fn equality_assertions_reject_a_type_without_eq() {
    let (errors, warnings) = parse_and_check_with_stdlib(
        r#"type Holder {
    action: fn() -> i64;
}

impl Display for Holder {
    fn fmt(self) -> string {
        "holder"
    }
}

fn main() {
    let left = Holder { action: || 1 };
    let right = Holder { action: || 2 };
    assert(left == right);
    assert(left != right, "the message form checks its condition too");
}
"#,
    );

    assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
    let refused: Vec<_> = errors
        .iter()
        .filter(|error| {
            error.kind == TypeErrorKind::NotComparable
                && error.message.contains("no selected Eq implementation")
        })
        .collect();
    assert_eq!(
        refused.len(),
        2,
        "both assertion forms should refuse a comparison with no equality: {errors:?}"
    );
}

#[test]
fn display_impl_satisfies_bounded_magic_builtins() {
    let (errors, warnings) = parse_and_check_with_stdlib(
        r#"type Widget {
    value: i64;
}

impl Display for Widget {
    fn fmt(self) -> string {
        "widget"
    }
}

fn main() {
    let widget = Widget { value: 1 };
    print(widget);
    println(widget);
    let text = to_string(widget);
    println(text);
}
"#,
    );

    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
}

/// `T`'s bound by `trait_id` in a hand-built signature.
fn param_bound(param: &str, trait_id: crate::DefId) -> crate::check::ParamBounds {
    let mut bounds = crate::check::ParamBounds::default();
    bounds.push(
        crate::ParamHead::for_test(param).id,
        crate::check::TraitRef::bare(trait_id),
    );
    bounds
}

#[test]
fn deferred_bound_check_drains_after_defaulting() {
    let (mut checker, trait_id) = make_checker_with_trait("MyTrait", &[], false, false);
    let span = 0..0;
    let var = TypeVar::fresh();
    let sig = FnSig {
        type_params: vec![crate::ParamHead::for_test("T")],
        bounds: param_bound("T", trait_id),
        ..Default::default()
    };

    checker.enforce_type_param_bounds(&sig, &[Ty::Var(var)], &span);
    assert!(
        checker
            .errors
            .iter()
            .all(|error| error.kind != TypeErrorKind::BoundsNotSatisfied),
        "unresolved arg should defer bound enforcement: {:?}",
        checker.errors
    );
    assert_eq!(checker.deferred_bound_checks.len(), 1);

    checker.subst.insert(var, &Ty::I64).unwrap();
    checker.drain_deferred_bound_checks();

    let bounds_errors: Vec<_> = checker
        .errors
        .iter()
        .filter(|error| error.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert_eq!(
        bounds_errors.len(),
        1,
        "expected exactly one deferred bound failure after resolution: {:?}",
        checker.errors
    );
    assert!(
        bounds_errors[0].message.contains("MyTrait") && bounds_errors[0].message.contains("i64"),
        "expected deferred diagnostic to mention MyTrait and i64: {:?}",
        bounds_errors[0]
    );
}

#[test]
fn deferred_bound_check_skips_when_var_remains_unresolved() {
    let (mut checker, trait_id) = make_checker_with_trait("MyTrait", &[], false, false);
    let span = 0..0;
    let var = TypeVar::fresh();
    let sig = FnSig {
        type_params: vec![crate::ParamHead::for_test("T")],
        bounds: param_bound("T", trait_id),
        ..Default::default()
    };

    checker.enforce_type_param_bounds(&sig, &[Ty::Var(var)], &span);
    checker
        .deferred_inference_holes
        .push(DeferredInferenceHole {
            span: span.clone(),
            context: "test deferred bound hole".to_string(),
            hole_vars: vec![var],
            source_module: None,
        });

    checker.drain_deferred_bound_checks();
    let program = hew_parser::parse("").program;
    checker.report_unresolved_inference_holes(&program);

    let bounds_errors: Vec<_> = checker
        .errors
        .iter()
        .filter(|error| error.kind == TypeErrorKind::BoundsNotSatisfied)
        .collect();
    assert!(
        bounds_errors.is_empty(),
        "unresolved hole should not also emit bound noise: {:?}",
        checker.errors
    );
    let inference_errors: Vec<_> = checker
        .errors
        .iter()
        .filter(|error| error.kind == TypeErrorKind::InferenceFailed)
        .collect();
    assert_eq!(
        inference_errors.len(),
        1,
        "expected unresolved-hole reporter to stay authoritative: {:?}",
        checker.errors
    );
}

#[test]
fn deferred_bound_check_drains_when_var_resolves_to_satisfying_type() {
    let mut checker = Checker::new(test_registry());
    checker.register_builtins();
    let span = 0..0;
    let var = TypeVar::fresh();
    let sig = FnSig {
        type_params: vec![crate::ParamHead::for_test("T")],
        bounds: param_bound(
            "T",
            checker
                .lang_trait(crate::LangItem::Display)
                .expect("builtins register Display"),
        ),
        ..Default::default()
    };

    checker.enforce_type_param_bounds(&sig, &[Ty::Var(var)], &span);
    checker.subst.insert(var, &Ty::I64).unwrap();
    checker.drain_deferred_bound_checks();

    assert!(
        checker.errors.is_empty(),
        "resolved Display-bound arg should pass deferred drain: {:?}",
        checker.errors
    );
}

// ---- unused variable ----

#[test]
fn warn_unused_in_nested_scope() {
    let (errors, warnings) = parse_and_check("fn main() { if true { let nested = 1; } }");
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        warnings
            .iter()
            .any(|w| w.message.contains("unused variable `nested`")),
        "expected unused variable warning for nested, got: {warnings:?}"
    );
}

#[test]
fn no_warn_used_variable() {
    let (errors, warnings) = parse_and_check("fn main() { let x = 42; println(x); }");
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("unused variable `x`")),
        "should not warn on used variable, got: {warnings:?}"
    );
}

#[test]
fn no_warn_underscore_alone() {
    let (_, warnings) = parse_and_check("fn main() { let _ = 42; }");
    assert!(
        !warnings.iter().any(|w| w.message.contains("unused")),
        "bare _ should never warn, got: {warnings:?}"
    );
}

// ---- var never mutated ----

#[test]
fn no_warn_var_actually_mutated() {
    let (errors, warnings) = parse_and_check("fn main() { var x = 10; x = 20; println(x); }");
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "should not warn when var is actually reassigned, got: {warnings:?}"
    );
}

#[test]
fn bytes_receiver_transform_counts_as_reassignment() {
    let (errors, warnings) = parse_and_check_with_stdlib(include_str!(
        "../../../../../tests/core-acceptance/cases/bytes-copy-mutate.hew"
    ));
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        warnings.is_empty(),
        "the bytes receiver transform must remain clean under --Werror: {warnings:?}"
    );
}

#[test]
fn mutable_param_can_be_reassigned() {
    let (errors, warnings) = parse_and_check("fn bump(var x: i64) -> i64 { x = x + 1; x }");
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "mutable param reassignment should suppress unused-mut warning, got: {warnings:?}"
    );
}

#[test]
fn immutable_param_cannot_be_reassigned() {
    let (errors, warnings) = parse_and_check("fn bump(x: i64) -> i64 { x = x + 1; x }");
    assert!(
        errors.iter().any(|e| e
            .message
            .contains("cannot assign to immutable variable `x`")),
        "expected immutable parameter assignment error, got: {errors:?}"
    );
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "immutable param should not produce unused-mut warning, got: {warnings:?}"
    );
}

#[test]
fn immutable_field_assignment_root_is_rejected() {
    let (errors, warnings) = parse_and_check(concat!(
        "type Point {\n    x: i64;\n}\n",
        "fn main() { let p = Point { x: 1 }; p.x = 2; }\n",
    ));
    assert!(
        errors.iter().any(|e| e
            .message
            .contains("cannot assign to immutable variable `p`")),
        "expected immutable field-assignment root error, got: {errors:?}"
    );
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "immutable field assignment should not produce unused-mut warning, got: {warnings:?}"
    );
}

#[test]
fn immutable_param_field_assignment_root_is_rejected() {
    let (errors, warnings) = parse_and_check(concat!(
        "type Point {\n    x: i64;\n}\n",
        "fn bump(p: Point) { p.x = 2; }\n",
    ));
    assert!(
        errors.iter().any(|e| e
            .message
            .contains("cannot assign to immutable variable `p`")),
        "expected immutable parameter field-assignment root error, got: {errors:?}"
    );
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "immutable parameter field assignment should not produce unused-mut warning, got: {warnings:?}"
    );
}

#[test]
fn immutable_compound_field_assignment_root_is_rejected() {
    let (errors, warnings) = parse_and_check(concat!(
        "type Point {\n    x: i64;\n}\n",
        "fn main() { let p = Point { x: 1 }; p.x += 2; }\n",
    ));
    assert!(
        errors.iter().any(|e| e
            .message
            .contains("cannot assign to immutable variable `p`")),
        "expected immutable compound field-assignment root error, got: {errors:?}"
    );
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "immutable compound field assignment should not produce unused-mut warning, got: {warnings:?}"
    );
}

#[test]
fn mutable_field_assignment_root_counts_as_mutation() {
    let (errors, warnings) = parse_and_check(concat!(
        "type Point {\n    x: i64;\n}\n",
        "fn main() { var p = Point { x: 1 }; p.x = 2; println(p.x); }\n",
    ));
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "field assignment should count as a mutation of the root binding, got: {warnings:?}"
    );
}

#[test]
fn immutable_index_assignment_root_is_rejected() {
    let (errors, warnings) = parse_and_check("fn main() { let xs = [1, 2]; xs[0] = 3; }\n");
    assert!(
        errors.iter().any(|e| e
            .message
            .contains("cannot assign to immutable variable `xs`")),
        "expected immutable index-assignment root error, got: {errors:?}"
    );
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "immutable index assignment should not produce unused-mut warning, got: {warnings:?}"
    );
}

#[test]
fn immutable_param_index_assignment_root_is_rejected() {
    let (errors, warnings) = parse_and_check("fn bump(xs: Vec<i64>) { xs[0] = 2; }\n");
    assert!(
        errors.iter().any(|e| e
            .message
            .contains("cannot assign to immutable variable `xs`")),
        "expected immutable parameter index-assignment root error, got: {errors:?}"
    );
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "immutable parameter index assignment should not produce unused-mut warning, got: {warnings:?}"
    );
}

#[test]
fn mutable_index_assignment_root_counts_as_mutation() {
    let (errors, warnings) =
        parse_and_check("fn main() { var xs = [1, 2]; xs[0] = 3; println(xs[0]); }\n");
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "index assignment should count as a mutation of the root binding, got: {warnings:?}"
    );
}

#[test]
fn mutable_param_index_assignment_root_counts_as_mutation() {
    let (errors, warnings) =
        parse_and_check("fn bump(var xs: Vec<i64>) { xs[0] = 2; println(xs[0]); }\n");
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "parameter index assignment should count as a mutation of the root binding, got: {warnings:?}"
    );
}

#[test]
fn warn_write_only_variable() {
    let (_, warnings) = parse_and_check("fn main() { var x = 0; x = 1; }");
    assert!(
        warnings.iter().any(|w| {
            w.kind == TypeErrorKind::UnusedVariable && w.message.contains("unused variable `x`")
        }),
        "write-only variable should be warned as unused, got: {warnings:?}"
    );
}

#[test]
fn no_warn_variable_used_then_assigned() {
    // `x` is read (println) and then written — both with and without a trailing read.
    for source in [
        "fn main() { var x = 0; println(x); x = 1; println(x); }",
        "fn main() { var x = 0; println(x); x = 1; }",
    ] {
        let (errors, warnings) = parse_and_check(source);
        assert!(errors.is_empty(), "{source}: {errors:?}");
        assert!(
            !warnings
                .iter()
                .any(|w| w.message.contains("unused variable `x`")),
            "variable that is read should not get unused warning for `{source}`, got: {warnings:?}"
        );
    }
}

// ---- while true → loop ----

#[test]
fn warn_while_true() {
    let (_, warnings) = parse_and_check("fn main() { while true { break; } }");
    let w = warnings
        .iter()
        .find(|w| w.message.contains("while true"))
        .expect("expected while-true style warning");
    assert!(
        w.suggestions.iter().any(|s| s.contains("loop")),
        "should suggest loop, got: {:?}",
        w.suggestions
    );
    assert!(
        matches!(w.kind, TypeErrorKind::StyleSuggestion),
        "should be StyleSuggestion kind"
    );
}

#[test]
fn no_warn_while_condition() {
    let (_, warnings) = parse_and_check("fn main() { let x = true; while x { break; } }");
    assert!(
        !warnings.iter().any(|w| w.message.contains("while true")),
        "should not warn on while <variable>, got: {warnings:?}"
    );
}

// ---- unused return value ----

#[test]
fn no_warn_discarded_return_value() {
    // Calling a function that returns a value without binding the result
    // should NOT warn — users can discard results freely
    let (_, warnings) = parse_and_check(concat!(
        "fn compute() -> i32 { 42 }\n",
        "fn main() { compute(); }\n",
    ));
    assert!(
        !warnings.iter().any(|w| w.message.contains("unused")),
        "discarded return value should not warn, got: {warnings:?}"
    );
}

#[test]
fn no_warn_unused_println() {
    // println returns unit, and is a known side-effect function
    let (_, warnings) = parse_and_check("fn main() { println(42); }");
    assert!(
        !warnings.iter().any(|w| w.message.contains("unused")),
        "println() should not produce unused value warning, got: {warnings:?}"
    );
}

#[test]
fn no_warn_unused_spawn() {
    // spawn is a side-effect expression — don't warn about discarded return
    let (_, warnings) = parse_and_check(concat!(
        "actor Worker { let count: i32;\n",
        "    receive fn work() {} }\n",
        "fn main() { let _w = spawn Worker { count: 0 }; }\n",
    ));
    assert!(
        !warnings
            .iter()
            .any(|w| w.message.contains("unused") && !w.message.contains("unused variable")),
        "spawn() should not produce unused value warning, got: {warnings:?}"
    );
}

// ---- unit binding ----

#[test]
fn warn_unit_binding() {
    let (_, warnings) = parse_and_check("fn main() { let x = println(42); }");
    assert!(
        warnings.iter().any(|w| w.message.contains("unit type")),
        "binding to unit type should warn, got: {warnings:?}"
    );
}

#[test]
fn no_warn_underscore_prefixed_unit_binding() {
    let (_, warnings) = parse_and_check("fn main() { let _already_ignored = println(42); }");
    assert!(
        !warnings.iter().any(|w| w.message.contains("unit type")),
        "underscore-prefixed unit binding should not warn, got: {warnings:?}"
    );
}

#[test]
fn no_warn_non_unit_binding() {
    let (_, warnings) =
        parse_and_check("fn compute() -> i32 { 42 }\nfn main() { let x = compute(); println(x); }");
    assert!(
        !warnings.iter().any(|w| w.message.contains("unit type")),
        "binding to non-unit type should not warn, got: {warnings:?}"
    );
}

// ---- Levenshtein "did you mean?" suggestions ----

#[test]
fn suggest_similar_variable() {
    let (errors, _) = parse_and_check("fn main() { let counter = 42; println(conter); }");
    let err = errors
        .iter()
        .find(|e| e.message.contains("conter"))
        .expect("expected error for misspelled variable");
    assert!(
        err.suggestions.iter().any(|s| s.contains("counter")),
        "should suggest 'counter', got: {:?}",
        err.suggestions
    );
}

#[test]
fn suggest_similar_function() {
    let (errors, _) = parse_and_check(concat!(
        "fn calculate_sum(a: i32, b: i32) -> i32 { a + b }\n",
        "fn main() { calculate_sun(1, 2); }\n",
    ));
    let err = errors
        .iter()
        .find(|e| e.message.contains("calculate_sun"))
        .expect("expected error for misspelled function");
    assert!(
        err.suggestions.iter().any(|s| s.contains("calculate_sum")),
        "should suggest 'calculate_sum', got: {:?}",
        err.suggestions
    );
}

#[test]
fn suggest_similar_type() {
    // Use a misspelled type in a constructor position, which triggers undefined type lookup
    let (errors, _) = parse_and_check(concat!(
        "type Point {\n    x: i32;\n    y: i32;\n}\n",
        "fn make() { let p = Pont { x: 0, y: 0 }; println(p.x); }\n",
    ));
    let err = errors
        .iter()
        .find(|e| e.message.contains("Pont"))
        .expect("expected error for misspelled type");
    assert!(
        err.suggestions.iter().any(|s| s.contains("Point")),
        "should suggest 'Point', got: {:?}",
        err.suggestions
    );
}

#[test]
fn suggest_similar_field() {
    let (errors, _) = parse_and_check(concat!(
        "type Size {\n    width: i32;\n    height: i32;\n}\n",
        "fn get_width(s: Size) -> i32 { s.widht }\n",
    ));
    let err = errors
        .iter()
        .find(|e| e.message.contains("widht"))
        .expect("expected error for undefined field");
    assert_eq!(err.suggestions, ["width"]);
}

#[test]
fn suggest_similar_method() {
    let (errors, _) = parse_and_check(concat!(
        "type Counter {}\n",
        "impl Counter { fn length(self) -> i64 { 0 } }\n",
        "fn main() { let c = Counter {}; c.lenght(); }\n",
    ));
    let err = errors
        .iter()
        .find(|e| e.message.contains("lenght"))
        .expect("expected error for misspelled method");
    assert!(
        err.suggestions.iter().any(|s| s.contains("length")),
        "should suggest 'length', got: {:?}",
        err.suggestions
    );
}

#[test]
fn no_suggest_method_when_too_different() {
    let (errors, _) = parse_and_check(concat!(
        "type Counter {}\n",
        "impl Counter { fn length(self) -> i64 { 0 } }\n",
        "fn main() { let c = Counter {}; c.zzzzz(); }\n",
    ));
    let err = errors
        .iter()
        .find(|e| e.message.contains("zzzzz"))
        .expect("expected error for undefined method");
    assert!(
        err.suggestions.is_empty() || !err.suggestions.iter().any(|s| s.contains("length")),
        "should not suggest distant method names, got: {:?}",
        err.suggestions
    );
}

#[test]
fn no_suggest_when_too_different() {
    let (errors, _) = parse_and_check("fn main() { let alpha = 1; println(zzzzz); }");
    let err = errors
        .iter()
        .find(|e| e.message.contains("zzzzz"))
        .expect("expected error for undefined variable");
    // "zzzzz" is too far from "alpha" — no suggestion
    assert!(
        err.suggestions.is_empty() || !err.suggestions.iter().any(|s| s.contains("alpha")),
        "should not suggest distant names, got: {:?}",
        err.suggestions
    );
}

// ---- warning severity and kind ----

#[test]
fn lint_warnings_have_warning_severity() {
    let (_, warnings) = parse_and_check("fn main() { let unused = 42; }");
    for w in &warnings {
        assert_eq!(
            w.severity,
            crate::error::Severity::Warning,
            "lint warnings must have Warning severity, got: {:?} for {}",
            w.severity,
            w.message
        );
    }
}

// ---- needless_range_loop lint ----

/// Count `needless_range_loop` findings in one diagnostic channel.
fn count_needless_range_loop(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::NeedlessRangeLoop))
        .count()
}

#[test]
fn needless_range_loop_flags_index_access() {
    let (errors, warnings) =
        parse_and_check("fn scan(xs: Vec<i64>) { for i in 0..xs.len() { let _ = xs[i]; } }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    let hit = warnings
        .iter()
        .find(|w| w.kind == TypeErrorKind::Lint(LintId::NeedlessRangeLoop))
        .expect("expected a needless_range_loop warning");
    assert_eq!(hit.severity, crate::error::Severity::Warning);
    assert_eq!(hit.kind.as_kind_str(), "needless_range_loop");
    assert!(
        hit.message.contains("only used to index"),
        "message: {}",
        hit.message
    );
    assert!(
        hit.suggestions
            .iter()
            .any(|s| s.contains("iterate the collection directly")),
        "suggestions: {:?}",
        hit.suggestions
    );
}

#[test]
fn needless_range_loop_flags_an_actor_init_body() {
    let (errors, warnings) = parse_and_check(
        "actor Sum {\n    var total: i64 = 0;\n    init(xs: Vec<i64>) {\n        for i in 0..xs.len() {\n            total += xs[i];\n        }\n    }\n    receive fn read() -> i64 {\n        total\n    }\n}\nfn main() {\n    let sum = spawn Sum { xs: [1, 2] };\n    let _ = sum.read();\n}\n",
    );
    assert!(errors.is_empty(), "{errors:?}");
    assert_eq!(count_needless_range_loop(&warnings), 1, "{warnings:?}");
}

#[test]
fn needless_range_loop_flagged_when_vec_element_lacks_semantic_clone() {
    let (errors, warnings) = parse_and_check(
        r"#[resource]
type Guard {
    id: i64;
}

impl Guard {
    fn close(consume self) {}
}

fn drain(inputs: Vec<Guard>) {
    for i in 0 .. inputs.len() {
        let _ = inputs[i];
    }
}
",
    );
    assert!(
        errors.is_empty(),
        "the indexed resource walk must type-check: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        1,
        "a clone-free element iterates by borrow, which is what `inputs[i]` already \
         reads, so the direct-iteration rewrite compiles: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_flagged_for_unbounded_generic_element() {
    let (errors, warnings) = parse_and_check(
        r"
        fn scan<T>(xs: Vec<T>) -> i64 {
            var seen = 0;
            for i in 0..xs.len() {
                let _ = xs[i];
                seen = seen + 1;
            }
            seen
        }
        ",
    );
    assert!(
        errors.is_empty(),
        "the generic template must type-check: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        1,
        "an unbounded `T` iterates by borrow at every monomorphisation, so the \
         direct-iteration rewrite compiles: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_flags_clone_bounded_generic_element() {
    let (errors, warnings) = parse_and_check(
        r"
        fn scan<T: Clone>(xs: Vec<T>) -> i64 {
            var seen = 0;
            for i in 0..xs.len() {
                let _ = xs[i];
                seen = seen + 1;
            }
            seen
        }
        ",
    );
    assert!(
        errors.is_empty(),
        "the generic template must type-check: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        1,
        "`T: Clone` proves the element clones, so the rewrite is suggestible: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_flagged_for_unbounded_generic_inside_container() {
    let (errors, warnings) = parse_and_check(
        r"
        fn scan<T>(xs: Vec<Option<T>>) -> i64 {
            var seen = 0;
            for i in 0..xs.len() {
                let _ = xs[i];
                seen = seen + 1;
            }
            seen
        }
        ",
    );
    assert!(
        errors.is_empty(),
        "the generic template must type-check: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        1,
        "an unbounded `T` nested in the element type iterates by borrow too: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_flags_borrowed_trait_object_element() {
    let (errors, warnings) = parse_and_check(
        r"
        trait Shape {
            fn area(self) -> i64;
        }

        fn total(shapes: Vec<dyn Shape>) -> i64 {
            var sum = 0;
            for i in 0..shapes.len() {
                sum = sum + shapes[i].area();
            }
            sum
        }
        ",
    );
    assert!(
        errors.is_empty(),
        "the indexed trait-object walk must type-check: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        1,
        "direct iteration and indexing both borrow the box: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_flags_get_access() {
    let (errors, warnings) =
        parse_and_check("fn scan(xs: Vec<i64>) { for i in 0..xs.len() { let _ = xs.get(i); } }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        1,
        "warnings: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_not_flagged_when_index_used_beyond_indexing() {
    let (errors, warnings) = parse_and_check(
        "fn scan(xs: Vec<i64>) { for i in 0..xs.len() { let _ = xs[i]; let _ = i + 1; } }",
    );
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        0,
        "a bare use of the index must suppress the lint, warnings: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_not_flagged_when_collection_mutated() {
    let (_, warnings) = parse_and_check(
        "fn scan(xs: Vec<i64>) { for i in 0..xs.len() { xs.push(i); let _ = xs[i]; } }",
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        0,
        "mutating the collection must suppress the lint, warnings: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_not_flagged_when_index_reassigned() {
    let (_, warnings) =
        parse_and_check("fn scan(xs: Vec<i64>) { for i in 0..xs.len() { i = 0; let _ = xs[i]; } }");
    assert_eq!(
        count_needless_range_loop(&warnings),
        0,
        "reassigning the index must suppress the lint, warnings: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_not_flagged_for_nested_loop_reusing_index() {
    // The inner loop rebinds `i`, shadowing the outer index, so the outer loop
    // body no longer provably indexes `xs` with the outer `i`.
    let (_, warnings) = parse_and_check(
        "fn scan(xs: Vec<i64>, ys: Vec<i64>) { \
         for i in 0..xs.len() { for i in 0..ys.len() { let _ = xs[i]; } } }",
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        0,
        "a shadowing nested loop must suppress the lint, warnings: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_deny_level_routes_to_errors() {
    const SOURCE: &str = "fn scan(xs: Vec<i64>) { for i in 0..xs.len() { let _ = xs[i]; } }";
    let parsed = hew_parser::parse(SOURCE);
    assert!(parsed.errors.is_empty(), "fixture should parse cleanly");
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut levels = LintLevels::from_defaults();
    levels.set(LintId::NeedlessRangeLoop, LintLevel::Deny);
    checker.set_lint_levels(levels);
    let out = checker.check_program(&parsed.program);
    let hit = out
        .errors
        .iter()
        .find(|e| e.kind == TypeErrorKind::Lint(LintId::NeedlessRangeLoop))
        .expect("Deny should route the lint into errors");
    assert_eq!(hit.severity, crate::error::Severity::Error);
    // Severity partition: a Deny lint must NOT also leak into the warning
    // channel (which the `lint_warnings_have_warning_severity` invariant
    // requires to stay warning-only).
    assert_eq!(count_needless_range_loop(&out.warnings), 0);
}

#[test]
fn needless_range_loop_allow_level_suppresses() {
    const SOURCE: &str = "fn scan(xs: Vec<i64>) { for i in 0..xs.len() { let _ = xs[i]; } }";
    let parsed = hew_parser::parse(SOURCE);
    assert!(parsed.errors.is_empty(), "fixture should parse cleanly");
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut levels = LintLevels::from_defaults();
    levels.set(LintId::NeedlessRangeLoop, LintLevel::Allow);
    checker.set_lint_levels(levels);
    let out = checker.check_program(&parsed.program);
    assert_eq!(count_needless_range_loop(&out.warnings), 0);
    assert_eq!(count_needless_range_loop(&out.errors), 0);
}

/// Parse `source`, install it as the root lint source (so `// hew:allow(...)`
/// directives resolve), and type-check at the given level for
/// `needless_range_loop`.
fn check_with_lint_source(source: &str, level: LintLevel) -> TypeCheckOutput {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "fixture should parse cleanly: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut levels = LintLevels::from_defaults();
    levels.set(LintId::NeedlessRangeLoop, level);
    checker.set_lint_levels(levels);
    let mut sources = LintSources::new();
    sources.set_root(source.to_string());
    checker.set_lint_sources(sources);
    checker.check_program(&parsed.program)
}

#[test]
fn needless_range_loop_suppressed_by_directive_above() {
    const SOURCE: &str = "fn scan(xs: Vec<i64>) {\n\
         // hew:allow(needless_range_loop)\n\
         for i in 0..xs.len() { let _ = xs[i]; }\n\
         }";
    let out = check_with_lint_source(SOURCE, LintLevel::Warn);
    assert_eq!(
        count_needless_range_loop(&out.warnings),
        0,
        "a directive on the line above must suppress, warnings: {:?}",
        out.warnings
    );
    assert_eq!(count_needless_range_loop(&out.errors), 0);
}

#[test]
fn needless_range_loop_suppressed_by_trailing_directive() {
    const SOURCE: &str = "fn scan(xs: Vec<i64>) {\n\
         for i in 0..xs.len() { let _ = xs[i]; } // hew:allow(needless_range_loop)\n\
         }";
    let out = check_with_lint_source(SOURCE, LintLevel::Warn);
    assert_eq!(
        count_needless_range_loop(&out.warnings),
        0,
        "a trailing directive on the loop line must suppress, warnings: {:?}",
        out.warnings
    );
}

#[test]
fn needless_range_loop_suppressed_by_allow_all_directive() {
    const SOURCE: &str = "fn scan(xs: Vec<i64>) {\n\
         // hew:allow(all)\n\
         for i in 0..xs.len() { let _ = xs[i]; }\n\
         }";
    let out = check_with_lint_source(SOURCE, LintLevel::Warn);
    assert_eq!(
        count_needless_range_loop(&out.warnings),
        0,
        "`hew:allow(all)` must suppress every lint, warnings: {:?}",
        out.warnings
    );
}

#[test]
fn needless_range_loop_directive_for_other_lint_does_not_suppress() {
    // A directive naming a *different* lint must leave this one intact.
    const SOURCE: &str = "fn scan(xs: Vec<i64>) {\n\
         // hew:allow(some_other_lint)\n\
         for i in 0..xs.len() { let _ = xs[i]; }\n\
         }";
    let out = check_with_lint_source(SOURCE, LintLevel::Warn);
    assert_eq!(
        count_needless_range_loop(&out.warnings),
        1,
        "a non-matching directive must not suppress, warnings: {:?}",
        out.warnings
    );
}

#[test]
fn needless_range_loop_directive_overrides_deny() {
    // A local `allow` wins over a command-line `--deny` (rustc/Clippy rule):
    // the finding is dropped entirely rather than promoted to an error.
    const SOURCE: &str = "fn scan(xs: Vec<i64>) {\n\
         // hew:allow(needless_range_loop)\n\
         for i in 0..xs.len() { let _ = xs[i]; }\n\
         }";
    let out = check_with_lint_source(SOURCE, LintLevel::Deny);
    assert_eq!(count_needless_range_loop(&out.errors), 0);
    assert_eq!(count_needless_range_loop(&out.warnings), 0);
}

#[test]
fn needless_range_loop_directive_above_code_does_not_suppress() {
    // The directive is separated from the loop by a real statement, so the
    // upward scan stops at the code line and the lint still fires.
    const SOURCE: &str = "fn scan(xs: Vec<i64>) {\n\
         // hew:allow(needless_range_loop)\n\
         let n = xs.len();\n\
         for i in 0..xs.len() { let _ = xs[i]; }\n\
         }";
    let out = check_with_lint_source(SOURCE, LintLevel::Warn);
    assert_eq!(
        count_needless_range_loop(&out.warnings),
        1,
        "a directive shadowed by an intervening statement must not suppress, warnings: {:?}",
        out.warnings
    );
}

#[test]
fn needless_range_loop_not_flagged_for_offset_indexing() {
    // `xs[i+1]` uses the index in an arithmetic expression rather than as a
    // bare subscript, so the element-iteration rewrite is semantically unsafe.
    // The lint must NOT fire — flagging this would silently change behaviour
    // (the rewrite would lose the +1 offset).
    let (errors, warnings) =
        parse_and_check("fn f(xs: Vec<i64>) { for i in 0..xs.len() { let _ = xs[i+1]; } }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        0,
        "offset index xs[i+1] must suppress the lint, warnings: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_not_flagged_for_nonzero_range_start() {
    // The range starts at 1, not 0, so `for x in xs` would miss the first
    // element — the rewrite is not valid and the lint must NOT fire.
    let (errors, warnings) =
        parse_and_check("fn f(xs: Vec<i64>) { for i in 1..xs.len() { let _ = xs[i]; } }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        0,
        "non-zero range start must suppress the lint, warnings: {warnings:?}"
    );
}

#[test]
fn needless_range_loop_not_flagged_for_non_vec_collection() {
    // `is_lintable_collection` only admits `Vec<_>`; a `HashMap<i64, i64>` in
    // an otherwise canonical 0..xs.len() / xs[i] shape must NOT be flagged
    // because `for x in xs` does not exist for maps.
    let (errors, warnings) =
        parse_and_check("fn f(xs: HashMap<i64, i64>) { for i in 0..xs.len() { let _ = xs[i]; } }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    assert_eq!(
        count_needless_range_loop(&warnings),
        0,
        "a HashMap collection must not be flagged, warnings: {warnings:?}"
    );
}

// ---- checker-stage lints ----

/// Parse `source`, install it as the root lint source (so `// hew:allow(...)`
/// resolves) and as the level for `id`, then type-check.
fn check_with_lint_level(source: &str, id: LintId, level: LintLevel) -> TypeCheckOutput {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "fixture should parse cleanly: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut levels = LintLevels::from_defaults();
    levels.set(id, level);
    checker.set_lint_levels(levels);
    let mut sources = LintSources::new();
    sources.set_root(source.to_string());
    checker.set_lint_sources(sources);
    checker.check_program(&parsed.program)
}

fn check_with_lint_defaults(source: &str) -> TypeCheckOutput {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "fixture should parse cleanly: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut sources = LintSources::new();
    sources.set_root(source.to_string());
    checker.set_lint_sources(sources);
    checker.check_program(&parsed.program)
}

// ---- redundant_else_after_return ----

fn count_redundant_else(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::RedundantElseAfterReturn))
        .count()
}

#[test]
fn redundant_else_flags_return_then_else() {
    let (errors, warnings) =
        parse_and_check("fn f(c: bool) { if c { return; } else { let _ = 1; } }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    let hit = warnings
        .iter()
        .find(|w| w.kind == TypeErrorKind::Lint(LintId::RedundantElseAfterReturn))
        .expect("expected a redundant_else_after_return warning");
    assert_eq!(hit.kind.as_kind_str(), "redundant_else_after_return");
    assert_eq!(hit.severity, crate::error::Severity::Warning);
    assert!(
        hit.suggestions.iter().any(|s| s.contains("de-indent")),
        "suggestions: {:?}",
        hit.suggestions
    );
}

#[test]
fn redundant_else_flags_break_in_loop() {
    let (_, warnings) =
        parse_and_check("fn f(c: bool) { loop { if c { break; } else { let _ = 1; } } }");
    assert_eq!(
        count_redundant_else(&warnings),
        1,
        "a diverging `break` then-branch with an else must fire, warnings: {warnings:?}"
    );
}

#[test]
fn redundant_else_not_flagged_without_else() {
    let (_, warnings) = parse_and_check("fn f(c: bool) { if c { return; } let _ = 1; }");
    assert_eq!(
        count_redundant_else(&warnings),
        0,
        "no else means nothing to de-indent, warnings: {warnings:?}"
    );
}

#[test]
fn redundant_else_not_flagged_when_then_falls_through() {
    let (_, warnings) =
        parse_and_check("fn f(c: bool) { if c { let _ = 1; } else { let _ = 2; } }");
    assert_eq!(
        count_redundant_else(&warnings),
        0,
        "a then-branch that falls through keeps the else meaningful, warnings: {warnings:?}"
    );
}

#[test]
fn redundant_else_not_flagged_for_else_if_chain() {
    let (_, warnings) = parse_and_check(
        "fn f(c: bool, d: bool) { if c { return; } else if d { let _ = 1; } else { let _ = 2; } }",
    );
    assert_eq!(
        count_redundant_else(&warnings),
        0,
        "an else-if chain is not a clean de-indent, warnings: {warnings:?}"
    );
}

#[test]
fn redundant_else_not_flagged_when_else_introduces_binding() {
    // FP regression: the `else` block introduces `let y`, so de-indenting it
    // would move `y` into the enclosing scope.  Any same-name `let y` that
    // follows (as shown here) would then become a same-scope rebinding error.
    // The lint must stay silent even though the then-branch always diverges.
    let (errors, warnings) = parse_and_check(
        "fn f(c: bool) -> i64 { if c { return 0; } else { let _y = 1; } let _y = 2; _y }",
    );
    assert!(
        errors.is_empty(),
        "fixture should type-check cleanly, got: {errors:?}"
    );
    assert_eq!(
        count_redundant_else(&warnings),
        0,
        "else body introduces `let _y` — de-indent would change scope, must not lint, warnings: {warnings:?}"
    );
}

#[test]
fn redundant_else_deny_routes_to_errors() {
    let out = check_with_lint_level(
        "fn f(c: bool) { if c { return; } else { let _ = 1; } }",
        LintId::RedundantElseAfterReturn,
        LintLevel::Deny,
    );
    assert_eq!(
        count_redundant_else(&out.errors),
        1,
        "errors: {:?}",
        out.errors
    );
    assert_eq!(count_redundant_else(&out.warnings), 0);
}

#[test]
fn redundant_else_suppressed_by_directive() {
    const SOURCE: &str = "fn f(c: bool) {\n    // hew:allow(redundant_else_after_return)\n    if c { return; } else { let _ = 1; }\n}";
    let out = check_with_lint_level(SOURCE, LintId::RedundantElseAfterReturn, LintLevel::Warn);
    assert_eq!(
        count_redundant_else(&out.warnings),
        0,
        "a directive above the `if` must suppress, warnings: {:?}",
        out.warnings
    );
}

// ---- needless_match_to_if_let ----

fn count_needless_match(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::NeedlessMatchToIfLet))
        .count()
}

#[test]
fn needless_match_flags_some_none_empty() {
    let (errors, warnings) = parse_and_check(
        "fn f(o: Option<i64>) { match o { .Some(x) => { let _ = x; } .None => {} } }",
    );
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    let hit = warnings
        .iter()
        .find(|w| w.kind == TypeErrorKind::Lint(LintId::NeedlessMatchToIfLet))
        .expect("expected a needless_match_to_if_let warning");
    assert_eq!(hit.kind.as_kind_str(), "needless_match_to_if_let");
    assert!(
        hit.suggestions
            .iter()
            .any(|s| s.contains("if let .Some(x)")),
        "suggestions: {:?}",
        hit.suggestions
    );
}

#[test]
fn needless_match_flags_none_first() {
    let (_, warnings) = parse_and_check(
        "fn f(o: Option<i64>) { match o { .None => {} .Some(x) => { let _ = x; } } }",
    );
    assert_eq!(
        count_needless_match(&warnings),
        1,
        "arm order must not matter, warnings: {warnings:?}"
    );
}

#[test]
fn needless_match_not_flagged_when_none_does_work() {
    let (_, warnings) = parse_and_check(
        "fn f(o: Option<i64>) { match o { .Some(x) => { let _ = x; } .None => { let _ = 0; } } }",
    );
    assert_eq!(
        count_needless_match(&warnings),
        0,
        "a None arm that does work is not an `if let`, warnings: {warnings:?}"
    );
}

#[test]
fn needless_match_not_flagged_with_guard() {
    let (_, warnings) = parse_and_check(
        "fn f(o: Option<i64>) { match o { .Some(x) if x > 0 => { let _ = x; } .None => {} _ => {} } }",
    );
    assert_eq!(
        count_needless_match(&warnings),
        0,
        "a guarded arm disqualifies the rewrite, warnings: {warnings:?}"
    );
}

#[test]
fn needless_match_not_flagged_in_value_position() {
    let (_, warnings) = parse_and_check(
        "fn f(o: Option<i64>) -> i64 { let y = match o { .Some(x) => x, .None => 0 }; y }",
    );
    assert_eq!(
        count_needless_match(&warnings),
        0,
        "a match feeding a `let` is in value position, warnings: {warnings:?}"
    );
}

#[test]
fn needless_match_deny_routes_to_errors() {
    let out = check_with_lint_level(
        "fn f(o: Option<i64>) { match o { .Some(x) => { let _ = x; } .None => {} } }",
        LintId::NeedlessMatchToIfLet,
        LintLevel::Deny,
    );
    assert_eq!(
        count_needless_match(&out.errors),
        1,
        "errors: {:?}",
        out.errors
    );
    assert_eq!(count_needless_match(&out.warnings), 0);
}

#[test]
fn needless_match_suppressed_by_directive() {
    const SOURCE: &str = "fn f(o: Option<i64>) {\n    // hew:allow(needless_match_to_if_let)\n    match o { .Some(x) => { let _ = x; } .None => {} }\n}";
    let out = check_with_lint_level(SOURCE, LintId::NeedlessMatchToIfLet, LintLevel::Warn);
    assert_eq!(
        count_needless_match(&out.warnings),
        0,
        "a directive above the match must suppress, warnings: {:?}",
        out.warnings
    );
}

// ---- len_zero_comparison ----

fn count_len_zero(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::LenZeroComparison))
        .count()
}

#[test]
fn len_zero_offers_edits_for_both_operand_orders_and_polarities() {
    for (expression, replacement) in [
        ("xs.len() == 0", "xs.is_empty()"),
        ("0 != xs.len()", "!xs.is_empty()"),
        ("xs.len() > 0", "!xs.is_empty()"),
        ("1 <= (xs.len())", "!xs.is_empty()"),
        ("0 >= xs.len()", "xs.is_empty()"),
        ("(xs).len() < 1", "(xs).is_empty()"),
    ] {
        let source = format!("pub fn f(xs: Vec<i64>) -> bool {{ {expression} }}");
        let output = check_with_lint_level(&source, LintId::LenZeroComparison, LintLevel::Deny);
        let [error] = output.errors.as_slice() else {
            panic!("{expression}: {:?}", output.errors);
        };
        assert_eq!(error.kind.as_kind_str(), "len_zero_comparison");
        let [fix] = error.fixes.as_slice() else {
            panic!("{error:?}")
        };
        assert_eq!(
            fix.applicability,
            hew_parser::diagnostic::Applicability::MachineApplicable
        );
        let mut fixed = source.clone();
        for edit in fix.edits.iter().rev() {
            fixed.replace_range(edit.span.start..edit.span.end, &edit.new_text);
        }
        assert_eq!(fixed, source.replace(expression, replacement));
        let (errors, warnings) = parse_and_check(&fixed);
        assert!(
            errors.is_empty() && warnings.is_empty(),
            "{fixed}: {errors:?} {warnings:?}"
        );
    }
}

#[test]
fn len_zero_keeps_comments_outside_the_call() {
    for expression in ["xs.len() /* count */ > 0", "1 <= // threshold\n xs.len()"] {
        let source = format!("pub fn f(xs: Vec<i64>) -> bool {{ {expression} }}");
        let output = check_with_lint_level(&source, LintId::LenZeroComparison, LintLevel::Warn);
        assert_eq!(count_len_zero(&output.warnings), 1);
        assert!(output.warnings[0].fixes.is_empty());
    }
}

#[test]
fn len_zero_flags_literal_on_left() {
    let (_, warnings) = parse_and_check("fn f(xs: Vec<i64>) -> bool { 0 == xs.len() }");
    assert_eq!(
        count_len_zero(&warnings),
        1,
        "operand order must not matter, warnings: {warnings:?}"
    );
}

#[test]
fn len_zero_flags_ge_one_as_not_empty() {
    let (_, warnings) = parse_and_check("fn f(xs: Vec<i64>) -> bool { xs.len() >= 1 }");
    assert_eq!(
        count_len_zero(&warnings),
        1,
        "len() >= 1 is a non-emptiness test, warnings: {warnings:?}"
    );
}

#[test]
fn len_zero_not_flagged_for_eq_one() {
    let (_, warnings) = parse_and_check("fn f(xs: Vec<i64>) -> bool { xs.len() == 1 }");
    assert_eq!(
        count_len_zero(&warnings),
        0,
        "len() == 1 is not an emptiness test, warnings: {warnings:?}"
    );
}

#[test]
fn len_zero_not_flagged_for_gt_one() {
    let (_, warnings) = parse_and_check("fn f(xs: Vec<i64>) -> bool { xs.len() > 1 }");
    assert_eq!(
        count_len_zero(&warnings),
        0,
        "len() > 1 is not an emptiness test, warnings: {warnings:?}"
    );
}

#[test]
fn len_zero_not_flagged_for_len_field() {
    // `len` is a record field here, not the collection method — the rewrite to
    // `is_empty()` does not apply.
    let (errors, warnings) = parse_and_check(
        "type Buf {\n    len: i64;\n}\n\nfn f(b: Buf) -> bool {\n    b.len == 0\n}\n",
    );
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    assert_eq!(
        count_len_zero(&warnings),
        0,
        "a `len` field access must not fire, warnings: {warnings:?}"
    );
}

#[test]
fn len_zero_flags_string_with_stdlib() {
    let (errors, warnings) =
        parse_and_check_with_stdlib("fn f(s: string) -> bool { s.len() == 0 }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    assert_eq!(
        count_len_zero(&warnings),
        1,
        "string exposes is_empty, warnings: {warnings:?}"
    );
}

#[test]
fn len_zero_deny_routes_to_errors() {
    let out = check_with_lint_level(
        "fn f(xs: Vec<i64>) -> bool { xs.len() == 0 }",
        LintId::LenZeroComparison,
        LintLevel::Deny,
    );
    assert_eq!(count_len_zero(&out.errors), 1, "errors: {:?}", out.errors);
    assert_eq!(count_len_zero(&out.warnings), 0);
}

#[test]
fn len_zero_suppressed_by_directive() {
    const SOURCE: &str =
        "fn f(xs: Vec<i64>) -> bool {\n    // hew:allow(len_zero_comparison)\n    xs.len() == 0\n}";
    let out = check_with_lint_level(SOURCE, LintId::LenZeroComparison, LintLevel::Warn);
    assert_eq!(
        count_len_zero(&out.warnings),
        0,
        "a directive above the comparison must suppress, warnings: {:?}",
        out.warnings
    );
}

// ---- needless_bool ----

fn count_needless_bool(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::NeedlessBool))
        .count()
}

#[test]
fn needless_bool_flags_true_false() {
    let (errors, warnings) =
        parse_and_check("fn f(c: bool) -> bool { if c { true } else { false } }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    let hit = warnings
        .iter()
        .find(|w| w.kind == TypeErrorKind::Lint(LintId::NeedlessBool))
        .expect("expected a needless_bool warning");
    assert_eq!(hit.kind.as_kind_str(), "needless_bool");
    assert!(
        hit.suggestions.iter().any(|s| s.contains("condition")),
        "suggestions: {:?}",
        hit.suggestions
    );
}

#[test]
fn needless_bool_flags_false_true() {
    let (_, warnings) = parse_and_check("fn f(c: bool) -> bool { if c { false } else { true } }");
    let hit = warnings
        .iter()
        .find(|w| w.kind == TypeErrorKind::Lint(LintId::NeedlessBool))
        .expect("inverted polarity should fire");
    assert!(
        hit.suggestions.iter().any(|s| s.contains("negated")),
        "suggestions: {:?}",
        hit.suggestions
    );
}

#[test]
fn needless_bool_not_flagged_for_same_polarity() {
    let (_, warnings) = parse_and_check("fn f(c: bool) -> bool { if c { true } else { true } }");
    assert_eq!(
        count_needless_bool(&warnings),
        0,
        "matching branches are a constant, not needless_bool, warnings: {warnings:?}"
    );
}

#[test]
fn needless_bool_not_flagged_with_extra_statement() {
    let (_, warnings) =
        parse_and_check("fn f(c: bool) -> bool { if c { let _ = 1; true } else { false } }");
    assert_eq!(
        count_needless_bool(&warnings),
        0,
        "an extra statement in a branch disqualifies it, warnings: {warnings:?}"
    );
}

#[test]
fn needless_bool_not_flagged_for_non_bool_branches() {
    let (_, warnings) = parse_and_check("fn f(c: bool) -> i64 { if c { 1 } else { 0 } }");
    assert_eq!(
        count_needless_bool(&warnings),
        0,
        "integer branches are not boolean literals, warnings: {warnings:?}"
    );
}

#[test]
fn needless_bool_not_flagged_for_else_if() {
    // The outer `if`'s else is an `else if`, so the outer is never collapsed;
    // the inner `if d { false } else { false }` is the same polarity, so it is
    // not collapsed either. Net: an else-if chain produces no suggestion.
    let (_, warnings) = parse_and_check(
        "fn f(c: bool, d: bool) -> bool { if c { true } else if d { false } else { false } }",
    );
    assert_eq!(
        count_needless_bool(&warnings),
        0,
        "an else-if chain is not the two-branch shape, warnings: {warnings:?}"
    );
}

#[test]
fn needless_bool_deny_routes_to_errors() {
    let out = check_with_lint_level(
        "fn f(c: bool) -> bool { if c { true } else { false } }",
        LintId::NeedlessBool,
        LintLevel::Deny,
    );
    assert_eq!(
        count_needless_bool(&out.errors),
        1,
        "errors: {:?}",
        out.errors
    );
    assert_eq!(count_needless_bool(&out.warnings), 0);
}

#[test]
fn needless_bool_suppressed_by_directive() {
    const SOURCE: &str =
        "fn f(c: bool) -> bool {\n    // hew:allow(needless_bool)\n    if c { true } else { false }\n}";
    let out = check_with_lint_level(SOURCE, LintId::NeedlessBool, LintLevel::Warn);
    assert_eq!(
        count_needless_bool(&out.warnings),
        0,
        "a directive above the `if` must suppress, warnings: {:?}",
        out.warnings
    );
}

// ---- migrated warnings: clone_on_copy ----

fn count_clone_on_copy(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::CloneOnCopy))
        .count()
}

#[test]
fn clone_on_copy_warns_by_default() {
    let (errors, warnings) = parse_and_check("fn f(x: i64) { let _ = x.clone(); }");
    assert!(
        errors.is_empty(),
        "fixture should type-check, got: {errors:?}"
    );
    let hit = warnings
        .iter()
        .find(|w| w.kind == TypeErrorKind::Lint(LintId::CloneOnCopy))
        .expect("clone on a Copy type should warn by default");
    assert_eq!(hit.kind.as_kind_str(), "clone_on_copy");
    assert_eq!(hit.severity, crate::error::Severity::Warning);
}

#[test]
fn clone_on_copy_suppressed_by_allow() {
    let out = check_with_lint_level(
        "fn f(x: i64) { let _ = x.clone(); }",
        LintId::CloneOnCopy,
        LintLevel::Allow,
    );
    assert_eq!(count_clone_on_copy(&out.warnings), 0);
    assert_eq!(count_clone_on_copy(&out.errors), 0);
}

#[test]
fn clone_on_copy_deny_routes_to_errors() {
    let out = check_with_lint_level(
        "fn f(x: i64) { let _ = x.clone(); }",
        LintId::CloneOnCopy,
        LintLevel::Deny,
    );
    assert_eq!(
        count_clone_on_copy(&out.errors),
        1,
        "errors: {:?}",
        out.errors
    );
    assert_eq!(count_clone_on_copy(&out.warnings), 0);
}

#[test]
fn clone_on_copy_suppressed_by_directive() {
    const SOURCE: &str =
        "fn f(x: i64) {\n    // hew:allow(clone_on_copy)\n    let _ = x.clone();\n}";
    let out = check_with_lint_level(SOURCE, LintId::CloneOnCopy, LintLevel::Warn);
    assert_eq!(
        count_clone_on_copy(&out.warnings),
        0,
        "a directive above the clone must suppress, warnings: {:?}",
        out.warnings
    );
}

// ---- migrated warnings: dead_code ----

fn count_dead_code(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::DeadCode))
        .count()
}

#[test]
fn dead_code_deny_routes_to_errors() {
    let out = check_with_lint_level(
        "fn helper() {}\nfn main() {}",
        LintId::DeadCode,
        LintLevel::Deny,
    );
    assert_eq!(count_dead_code(&out.errors), 1, "errors: {:?}", out.errors);
    assert_eq!(count_dead_code(&out.warnings), 0);
}

#[test]
fn dead_code_suppressed_by_allow() {
    let out = check_with_lint_level(
        "fn helper() {}\nfn main() {}",
        LintId::DeadCode,
        LintLevel::Allow,
    );
    assert_eq!(count_dead_code(&out.warnings), 0);
    assert_eq!(count_dead_code(&out.errors), 0);
}

#[test]
fn dead_code_suppressed_by_directive() {
    const SOURCE: &str = "// hew:allow(dead_code)\nfn helper() {}\nfn main() {}";
    let out = check_with_lint_level(SOURCE, LintId::DeadCode, LintLevel::Warn);
    assert_eq!(
        count_dead_code(&out.warnings),
        0,
        "a directive above the dead function must suppress, warnings: {:?}",
        out.warnings
    );
}

// ---- multiple warnings in one function ----

#[test]
fn multiple_warnings_in_one_fn() {
    let (errors, warnings) = parse_and_check(concat!(
        "fn main() {\n",
        "    let unused_a = 1;\n",
        "    var never_written = 2;\n",
        "    println(never_written);\n",
        "    while true { break; }\n",
        "}\n",
    ));
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        warnings
            .iter()
            .any(|w| w.message.contains("unused variable `unused_a`")),
        "missing unused_a warning: {warnings:?}"
    );
    assert!(
        warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "missing never-mutated warning: {warnings:?}"
    );
    assert!(
        warnings.iter().any(|w| w.message.contains("while true")),
        "missing while-true warning: {warnings:?}"
    );
}

// ── Unreachable Code Tests ──────────────────────────────────────────

#[test]
fn warn_unreachable_after_return() {
    let source = "fn foo() -> i32 { return 1; let x = 2; x }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let hit = output
        .warnings
        .iter()
        .find(|w| w.kind == TypeErrorKind::UnreachableCode)
        .expect("expected unreachable code warning");
    assert_eq!(hit.severity, Severity::Warning);
}

#[test]
fn no_warn_unreachable_when_return_is_last() {
    let source = "fn foo() -> i32 { let x = 1; return x; }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::UnreachableCode),
        "should not warn when return is last statement: {:?}",
        output.warnings
    );
}

// ── Shadowing Tests ─────────────────────────────────────────────────

#[test]
fn error_same_scope_shadowing() {
    let source = "fn main() { let x = 5; let x = 10; println(x); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::DuplicateDefinition
                && e.message.contains("already defined in this scope")),
        "expected same-scope shadowing error, got: {:?}",
        output.errors
    );
}

#[test]
fn warn_nested_scope_shadowing() {
    // Nested/child scope shadowing is a warning with a note pointing back to
    // the original binding, not an error.
    let source = "fn main() { let x = 1; if true { let x = 2; println(x); } println(x); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let hit = output
        .warnings
        .iter()
        .find(|w| {
            w.kind == TypeErrorKind::Shadowing
                && w.message.contains("shadows a binding in an outer scope")
        })
        .unwrap_or_else(|| {
            panic!(
                "expected outer-scope shadowing warning, got warnings: {:?}, errors: {:?}",
                output.warnings, output.errors
            )
        });
    assert!(
        !hit.notes.is_empty(),
        "shadowing warning should have a note pointing to the original definition"
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing),
        "nested scope shadowing should not be an error"
    );
}

#[test]
fn no_shadowing_diagnostic_underscore_prefix() {
    // Underscore-prefixed bindings are fully exempt from shadowing diagnostics.
    let source = "fn main() { let _x = 1; if true { let _x = 2; println(_x); } println(_x); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing),
        "should not error for _ prefixed vars: {:?}",
        output.errors
    );
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Shadowing),
        "should not warn for _ prefixed vars: {:?}",
        output.warnings
    );
}

#[test]
fn no_shadowing_diagnostic_for_loop_var() {
    // For-loop induction variables are exempt from shadowing diagnostics.
    let source = "fn main() { let i = 0; for i in 0..10 { println(i); } println(i); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing),
        "should not error for for-loop variable shadowing: {:?}",
        output.errors
    );
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Shadowing),
        "should not warn for for-loop variable shadowing: {:?}",
        output.warnings
    );
}

#[test]
fn warn_deeply_nested_scope_shadowing() {
    // Shadowing across multiple scope levels is still a warning.
    let source = r"
        fn main() {
            let val = 1;
            if true {
                if true {
                    let val = 99;
                    println(val);
                }
            }
            println(val);
        }
    ";
    let (errors, warnings) = parse_and_check(source);
    assert!(
        warnings.iter().any(|w| w.kind == TypeErrorKind::Shadowing
            && w.message.contains("shadows a binding in an outer scope")),
        "expected nested shadowing warning, got warnings: {warnings:?}, errors: {errors:?}"
    );
    assert!(
        !errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing),
        "outer-scope shadowing of a local should not be an error: {errors:?}"
    );
}

#[test]
fn test_actor_field_shadowing_is_error() {
    // Shadowing an actor field is a hard error — bare field access requires
    // unambiguous names.
    let source = r"actor Counter {
    var count: i64 = 0;
    receive fn update(count: i64) {
        println(count);
    }
}
";
    let (errors, _warnings) = parse_and_check(source);
    assert!(
        errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing
                && e.message
                    .contains("variable `count` shadows a binding in an outer scope")),
        "should error on param shadowing actor field, got: {errors:?}",
    );
}

#[test]
fn for_binder_shadowing_actor_field_is_error() {
    // A `for` binder is exempt from the shadowing lints, but not over an actor
    // state field. Without the carve-out the write below classified as an
    // actor field by name and landed in state while the read resolved to the
    // innermost binding and came back as the loop variable, so one statement
    // reached two storages and the program silently computed the wrong total.
    let source = r"actor Counter {
    var count: i64 = 0;
    receive fn go() {
        for count in [10, 20, 30] {
            count = count + 1;
        }
    }
}
";
    let (errors, _warnings) = parse_and_check(source);
    assert!(
        errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing
                && e.message
                    .contains("variable `count` shadows a binding in an outer scope")),
        "should error on for binder shadowing actor field, got: {errors:?}",
    );
}

#[test]
fn for_binder_shadowing_a_local_stays_exempt() {
    // The carve-out is scoped to state field names. Reusing a loop variable
    // over an enclosing local is idiomatic and unambiguous, so it must stay
    // silent — neither an error nor the shadowing warning a `let` would draw.
    let source = r"actor Counter {
    var count: i64 = 0;
    receive fn go() {
        let step = 100;
        for step in 0 .. 3 {
            count = count + step;
        }
        count = count + step;
    }
}
";
    let (errors, warnings) = parse_and_check(source);
    assert!(
        !errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing),
        "a loop variable over a local is not a shadowing error, got: {errors:?}",
    );
    assert!(
        !warnings.iter().any(|w| w.kind == TypeErrorKind::Shadowing),
        "a loop variable over a local is not warned about, got: {warnings:?}",
    );
}

#[test]
fn test_actor_fn_method_field_shadowing_is_error() {
    // Shadowing an actor field via an fn helper method is also a hard error.
    let source = r"actor Counter {
    var count: i64 = 0;
    fn helper(count: i64) -> i64 {
        count
    }
}
";
    let (errors, _warnings) = parse_and_check(source);
    assert!(
        errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing
                && e.message
                    .contains("variable `count` shadows a binding in an outer scope")),
        "should error on fn param shadowing actor field, got: {errors:?}",
    );
}

#[test]
fn warn_nested_scope_shadowing_of_free_fn_param() {
    // A nested local shadowing a *user-visible parameter* is a warning, as
    // for a `let`-declared local, not the hard error kept for shadowing a
    // synthetic actor-field binding.
    let source = "fn f(x: i64) -> i64 { if true { let x = 2; return x; } return x; }";
    let (errors, warnings) = parse_and_check(source);
    assert!(
        !errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing),
        "shadowing a free-fn parameter should not be a hard error, got errors: {errors:?}",
    );
    assert!(
        warnings.iter().any(|w| w.kind == TypeErrorKind::Shadowing
            && w.message.contains("shadows a binding in an outer scope")),
        "expected outer-scope shadowing warning for parameter `x`, got warnings: {warnings:?}",
    );
}

#[test]
fn warn_nested_scope_shadowing_of_receive_fn_param() {
    // As `warn_nested_scope_shadowing_of_free_fn_param`, for a `receive fn`
    // parameter.
    let source = r#"
        actor Greeter {
            receive fn greet(name: string) {
                if true {
                    let name = "nested";
                    println(name);
                }
                println(name);
            }
        }
    "#;
    let (errors, warnings) = parse_and_check(source);
    assert!(
        !errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ForbiddenShadowing),
        "shadowing a receive-fn parameter should not be a hard error, got errors: {errors:?}",
    );
    assert!(
        warnings.iter().any(|w| w.kind == TypeErrorKind::Shadowing
            && w.message.contains("shadows a binding in an outer scope")),
        "expected outer-scope shadowing warning for parameter `name`, got warnings: {warnings:?}",
    );
}

#[test]
fn lambda_param_shadowing_in_nested_scope_is_a_warning() {
    let source = r"
        fn main() {
            let captured = 1;
            let f = |x: i64| -> i64 {
                let x = 2;
                return captured + x;
            };
            println(f(5));
        }
    ";
    let lambda_param_start = source.find("|x: i64|").unwrap() + 1;
    let local_start = source.find("let x = 2").unwrap() + 4;
    let (errors, warnings) = parse_and_check(source);

    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert_eq!(warnings.len(), 1, "unexpected warnings: {warnings:?}");
    let shadowing = &warnings[0];
    assert_eq!(shadowing.kind.as_kind_str(), "Shadowing");
    assert_eq!(shadowing.severity, Severity::Warning);
    assert_eq!(
        shadowing.span.start, local_start,
        "the diagnostic must point at the shadowing local"
    );
    assert_eq!(
        shadowing.notes[0].0,
        lambda_param_start..lambda_param_start + 1,
        "the note must point at the lambda parameter"
    );
}

#[test]
fn nested_lambda_param_shadowing_is_a_warning() {
    let source = r"
        fn main() {
            let f = |x: i64| -> i64 {
                let g = |x: i64| -> i64 { return x; };
                return g(x);
            };
            println(f(1));
        }
    ";
    let (errors, warnings) = parse_and_check(source);

    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert_eq!(warnings.len(), 1, "unexpected warnings: {warnings:?}");
    assert_eq!(warnings[0].kind.as_kind_str(), "Shadowing");
    assert_eq!(warnings[0].severity, Severity::Warning);
}

#[test]
fn duplicate_lambda_param_is_a_shadowing_error() {
    let source = r"
        fn main() {
            let f = |x: i64, x: i64| -> i64 { return x; };
            println(f(1, 2));
        }
    ";
    let (errors, warnings) = parse_and_check(source);

    assert!(warnings.is_empty(), "unexpected warnings: {warnings:?}");
    assert_eq!(errors.len(), 1, "unexpected errors: {errors:?}");
    assert_eq!(errors[0].kind.as_kind_str(), "E_DUPLICATE_DEFINITION");
    assert_eq!(errors[0].severity, Severity::Error);
}

#[test]
fn unused_lambda_param_is_not_warned() {
    let source = r"
        fn main() {
            let f = |unused: i64| -> i64 { return 5; };
            println(f(1));
        }
    ";
    let (errors, warnings) = parse_and_check(source);

    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    assert!(
        warnings
            .iter()
            .all(|warning| warning.kind.as_kind_str() != "UnusedVariable"),
        "unused lambda parameters must remain exempt: {warnings:?}",
    );
}

#[test]
fn unused_free_fn_param_is_not_warned() {
    // Parameters keep `def_span: None` (see `define_param_with_span`) even
    // though they now carry a `shadow_span` for the shadowing fix above, so
    // they must stay exempt from the `UnusedVariable` scope-exit lint; only
    // the shadowing *classification* reads `shadow_span`.
    let source = "fn f(unused: i64) -> i64 { return 5; }";
    let (errors, warnings) = parse_and_check(source);
    assert!(
        !warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::UnusedVariable),
        "unused parameters must not trigger UnusedVariable, got warnings: {warnings:?}",
    );
    assert!(errors.is_empty(), "unexpected errors: {errors:?}");
}

#[test]
fn this_is_not_a_word_in_hew() {
    // `this` carries no actor meaning: inside an actor the handle is `self`,
    // so `this` is an ordinary (undefined) identifier.
    let source = r"actor Counter {
    let count: i64;
    receive fn get() -> i64 {
        this.count
    }
}
";
    let (errors, _) = parse_and_check(source);
    assert!(
        errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UndefinedVariable
                && error.message.contains("undefined variable `this`")),
        "`this` must not resolve to an actor handle; got: {errors:?}",
    );
}

// ── Dead Code (Unused Function) Tests ───────────────────────────────

#[test]
fn warn_dead_code_unused_function() {
    let source = "fn unused_helper() -> i32 { 42 } fn main() { println(1); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode)
                && w.message.contains("unused_helper")),
        "expected dead code warning for unused_helper, got: {:?}",
        output.warnings
    );
}

#[test]
fn dead_code_pub_fn_suggests_allow_not_underscore() {
    // `pub fn` is public API — a leading underscore would rename it,
    // a breaking surface change just to silence an advisory lint. The
    // suggestion must point at the suppression mechanisms instead.
    let source = "pub fn reason_unused(x: i64) -> i64 { x + 1 } fn main() { println(1); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let finding = output
        .warnings
        .iter()
        .find(|w| {
            w.kind == TypeErrorKind::Lint(LintId::DeadCode) && w.message.contains("reason_unused")
        })
        .unwrap_or_else(|| panic!("expected dead code warning: {:?}", output.warnings));
    assert!(
        finding
            .suggestions
            .iter()
            .any(|s| s.contains("-A dead_code") || s.contains("hew:allow(dead_code)")),
        "a pub fn's dead-code suggestion must point at lint suppression: {finding:?}"
    );
    assert!(
        !finding
            .suggestions
            .iter()
            .any(|s| s.contains("_reason_unused")),
        "a pub fn's dead-code suggestion must not propose an underscore rename \
         (that renames the public API): {finding:?}"
    );
}

#[test]
fn dead_code_private_fn_still_suggests_underscore() {
    // The complement: a private (non-pub) unused function is a local
    // rename-to-suppress decision the author controls, so the existing
    // underscore-prefix suggestion is unchanged.
    let source = "fn unused_helper(x: i64) -> i64 { x + 1 } fn main() { println(1); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    let finding = output
        .warnings
        .iter()
        .find(|w| {
            w.kind == TypeErrorKind::Lint(LintId::DeadCode) && w.message.contains("unused_helper")
        })
        .unwrap_or_else(|| panic!("expected dead code warning: {:?}", output.warnings));
    assert!(
        finding
            .suggestions
            .iter()
            .any(|s| s.contains("_unused_helper")),
        "a private fn keeps the underscore-prefix suggestion: {finding:?}"
    );
}

#[test]
fn dead_code_library_unit_exempts_pub_fn() {
    // A compilation unit whose root module declares no `fn main`
    // cannot link as a binary, so it is a library unit — its `pub fn`s
    // are public API, not dead code from this unit's point of view.
    // Only the private `b` should still be reported.
    let source = "pub fn a() -> i32 { 1 } fn b() -> i32 { 2 }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert_eq!(
        count_dead_code(&output.warnings),
        1,
        "expected exactly one dead_code warning (for `b`), got: {:?}",
        output.warnings
    );
    assert!(
        output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode) && w.message.contains("`b`")),
        "expected the dead_code warning to name `b`: {:?}",
        output.warnings
    );
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode) && w.message.contains("`a`")),
        "a library unit's pub fn must not be reported dead_code: {:?}",
        output.warnings
    );
}

#[test]
fn dead_code_library_public_roots_reach_generic_helpers() {
    let source = r"
fn leaf<T>(value: T) -> T { value }
fn recurse<T>(value: T, depth: i64) -> T {
    if depth <= 0 { leaf(value) } else { recurse(value, depth - 1) }
}
pub fn identity<T>(value: T) -> T { recurse(value, 3) }
fn stranded() { stranded(); }
";
    for (suffix, expected) in [("", 1), ("fn main() {}", 4)] {
        let parsed = hew_parser::parse(&format!("{source}{suffix}"));
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        let output = checker.check_program(&parsed.program);
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        assert_eq!(
            count_dead_code(&output.warnings),
            expected,
            "{:?}",
            output.warnings
        );
        assert!(output.warnings.iter().any(|warning| {
            warning.kind == TypeErrorKind::Lint(LintId::DeadCode)
                && warning.message.contains("`stranded`")
        }));
    }
}

#[test]
fn dead_code_binary_unit_still_reports_pub_fn() {
    // Negative control for `dead_code_library_unit_exempts_pub_fn`: the same
    // two functions plus a root `fn main` make this a binary unit, so both
    // the pub and private unused functions are still reported.
    let source = "pub fn a() -> i32 { 1 } fn b() -> i32 { 2 } fn main() {}";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert_eq!(
        count_dead_code(&output.warnings),
        2,
        "expected two dead_code warnings (`a` and `b`) once `main` makes this a binary unit, got: {:?}",
        output.warnings
    );
}

#[test]
fn no_warn_dead_code_main() {
    let source = "fn main() { println(1); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode)),
        "should not warn about main: {:?}",
        output.warnings
    );
}

#[test]
fn no_warn_dead_code_called_function() {
    let source = "fn helper() -> i32 { 42 } fn main() { let x = helper(); println(x); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output.warnings.iter().any(
            |w| w.kind == TypeErrorKind::Lint(LintId::DeadCode) && w.message.contains("helper")
        ),
        "should not warn about called function: {:?}",
        output.warnings
    );
}

#[test]
fn no_warn_dead_code_underscore_prefix() {
    let source = "fn _unused() -> i32 { 42 } fn main() { println(1); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode)),
        "should not warn for _ prefixed functions: {:?}",
        output.warnings
    );
}

#[test]
fn no_warn_dead_code_called_from_actor_receive() {
    let source = r"
fn fib(n: i32) -> i32 {
if n <= 1 { n } else { fib(n - 1) + fib(n - 2) }
}
actor Worker {
receive fn compute(n: i32) {
    let r = fib(n);
    println(r);
}
}
fn main() {
let w = spawn Worker;
w.compute(10);
}
";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode) && w.message.contains("fib")),
        "should not warn about function called from actor receive fn: {:?}",
        output.warnings
    );
}

// ── Unused Import Tests ─────────────────────────────────────────────

#[test]
fn warn_unused_import() {
    let source = "import std.encoding.json;\nfn main() { println(1); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&result.program);
    assert!(
        output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::UnusedImport && w.message.contains("json")),
        "expected unused import warning for json, got: {:?}",
        output.warnings
    );
}

#[test]
fn no_warn_used_import() {
    let source =
        "import std.encoding.value;\nfn main() { let v = value.parse(\"[]\", .Json); println(v); }";
    let result = hew_parser::parse(source);
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&result.program);
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::UnusedImport && w.message.contains("value")),
        "should not warn about used import: {:?}",
        output.warnings
    );
}

// ── Selective-import load-bearing use false positive (D8) ─────────────
//
// A selectively-imported type used only through expression-position
// resolution (a record literal, an enum-variant constructor call) must count
// as a use of its import, as annotation-position resolution does.

fn check_resolved_selective_import(child_source: &str, root_source: &str) -> TypeCheckOutput {
    let child = hew_parser::parse(child_source);
    assert!(child.errors.is_empty(), "child parse: {:?}", child.errors);
    let mut root = hew_parser::parse(root_source);
    assert!(root.errors.is_empty(), "root parse: {:?}", root.errors);
    let import = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("fixture import");
    import.resolved_items = Some(child.program.items.into());
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut sources = LintSources::new();
    sources.set_root(root_source.to_owned());
    checker.set_lint_sources(sources);
    checker.check_program(&root.program)
}

const D8_FIXTURE_SOURCE: &str = "pub type Widget {\n    label: string;\n}\n\npub enum Status {\n    Ok(string);\n    Err(string);\n}\n";

#[test]
fn no_warn_selective_import_used_only_as_record_literal() {
    let root = "import src.fixture.{Widget};\n\
                fn main() { let w = Widget { label: \"hi\" }; println(w.label); }";
    let output = check_resolved_selective_import(D8_FIXTURE_SOURCE, root);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::UnusedImport),
        "a selectively-imported type constructed as a record literal must not \
         warn unused: {:?}",
        output.warnings
    );
}

#[test]
fn no_warn_selective_import_used_only_as_enum_variant_constructor() {
    let root = "import src.fixture.{Status};\n\
                fn main() { let s = Status.Ok(\"done\"); match s { \
                Status.Ok(m) => println(m), Status.Err(m) => println(m), } }";
    let output = check_resolved_selective_import(D8_FIXTURE_SOURCE, root);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
    assert!(
        !output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::UnusedImport),
        "a selectively-imported enum constructed via its variant constructor \
         call must not warn unused: {:?}",
        output.warnings
    );
}

#[test]
fn warn_selective_import_genuinely_unused() {
    // Negative control: an import present but never referenced anywhere
    // (no annotation, no construction, no pattern) must still warn.
    let root = "import src.fixture.{Widget};\nfn main() { println(1); }";
    let output = check_resolved_selective_import(D8_FIXTURE_SOURCE, root);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
    assert!(
        output
            .warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::UnusedImport && &root[w.span.clone()] == "Widget"),
        "a genuinely unused selective import must still warn: {:?}",
        output.warnings
    );
}

#[test]
fn stdlib_import_registers_trait_impls_for_generic_bounds() {
    let root_source = r"
        import std.text.semver;

        fn describe_label() -> string {
            semver.describe(semver.make_label())
        }
    ";
    let module_source = r#"pub trait Describable {
    fn describe(self) -> string;
}

pub type Label {
    text: string;
}

pub fn make_label() -> Label {
    Label { text: "hello" }
}

impl Describable for Label {
    fn describe(self) -> string {
        self.text
    }
}

pub fn describe<T: Describable>(item: T) -> string {
    item.describe()
}
"#;

    let mut root = hew_parser::parse(root_source);
    assert!(
        root.errors.is_empty(),
        "root parse errors: {:?}",
        root.errors
    );
    let call_span = root
        .program
        .items
        .iter()
        .find_map(|(item, _)| match item {
            Item::Function(fd) if fd.name == Ident::new("describe_label") => {
                fd.body.trailing_expr.as_ref().map(|expr| expr.1.clone())
            }
            _ => None,
        })
        .expect("describe_label trailing call should exist");
    let module = hew_parser::parse(module_source);
    assert!(
        module.errors.is_empty(),
        "module parse errors: {:?}",
        module.errors
    );

    let import_decl = root
        .program
        .items
        .iter_mut()
        .find_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
        .expect("root import should exist");
    import_decl.resolved_items = Some(module.program.items.clone().into());

    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&root.program);

    assert!(
        !output.user_modules.contains("semver"),
        "stdlib Hew import should not go through the user-module import path"
    );
    assert!(
        output.errors.is_empty(),
        "stdlib imported Hew impl should satisfy imported generic bounds: {:?}",
        output.errors
    );
    let inferred = output
        .call_type_args
        .get(&SpanKey::in_module(&call_span, 0))
        .expect("stdlib imported generic call should record inferred type args");
    assert_eq!(
        inferred,
        &vec![Ty::named_in(&output.defs, "std.text.semver.Label", vec![])]
    );
    let describable = output
        .defs
        .lookup_path("std.text.semver.Describable")
        .expect("Describable is declared");
    assert!(
        checker.has_trait_impl(
            &Ty::named_in(&output.defs, "std.text.semver.Label", vec![]),
            describable
        ),
        "stdlib Hew items should register trait impls under their exact source owners for downstream generic bound checks"
    );
}

#[test]
fn impl_for_primitive_int_populates_primitive_trait_impl_table() {
    // `impl Display for i64` registers under the canonical `i64`
    // key (the lowering name for `Ty::I64`) so receiver-keyed dispatch can
    // find it later.  The literal AST string `i64` must round-trip through
    // `Ty::from_name` → `canonical_lowering_name` to agree with the
    // dispatch site, which only ever sees a resolved `Ty`.
    let source = r#"
        pub trait Display {
            fn fmt(self) -> string;
        }

        impl Display for i64 {
            fn fmt(self) -> string {
                ""
            }
        }
    "#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );

    let mut checker = Checker::new(test_registry());
    checker.allow_prelude_redeclaration = true;
    let _output = checker.check_program(&parsed.program);

    let display = checker
        .lookup_declaration("Display")
        .expect("the source declares Display");
    let methods = checker
        .primitive_trait_impls
        .get(&("i64".to_string(), display))
        .expect("primitive trait impl table should have entry for (i64, Display)");
    let fmt_sig = methods
        .get("fmt")
        .expect("fmt method should be recorded for impl Display for i64")
        .first()
        .map(|method| &method.signature)
        .expect("one fmt implementation");
    assert!(
        fmt_sig.params.is_empty(),
        "receiver should be filtered: {:?}",
        fmt_sig.params
    );
    assert_eq!(fmt_sig.return_type, Ty::String);
}

#[test]
fn impl_for_builtin_vec_populates_primitive_trait_impl_table() {
    // Vec is a compiler-builtin generic with no `type_defs` entry; user
    // impls on Vec must reach the side table the same way primitives do.
    let source = r#"
        pub trait Display {
            fn fmt(self) -> string;
        }

        impl Display for Vec<i32> {
            fn fmt(self) -> string {
                ""
            }
        }
    "#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );

    let mut checker = Checker::new(test_registry());
    checker.allow_prelude_redeclaration = true;
    let _output = checker.check_program(&parsed.program);

    let display = checker
        .lookup_declaration("Display")
        .expect("the source declares Display");
    assert!(
        checker
            .primitive_trait_impls
            .contains_key(&("Vec".to_string(), display)),
        "primitive trait impl table should record impls keyed on the bare \
         builtin generic name (Vec) regardless of element type"
    );
}

#[test]
fn impl_for_user_struct_does_not_pollute_primitive_trait_impl_table() {
    // The side table must stay empty for user-defined struct receivers —
    // those flow through `type_defs` and would create duplicate dispatch
    // paths if the helper accepted them.
    let source = r#"pub trait Display {
    fn fmt(self) -> string;
}

pub type MyType {
    value: i64;
}

impl Display for MyType {
    fn fmt(self) -> string {
        ""
    }
}
"#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );

    let mut checker = Checker::new(test_registry());
    checker.allow_prelude_redeclaration = true;
    let _output = checker.check_program(&parsed.program);

    // The side table is non-empty after `register_builtins` because the ten
    // `std/builtins.hew` Display blanket impls (i8/i16/i32/i64/u8/u16/u32/u64/
    // bool/char) land here as the source-of-truth dispatch entries (see
    // `register_builtins_hew_impls`).  The invariant this test enforces is
    // narrower: a user `impl Display for MyType` (where `MyType` is a
    // user-declared struct) must NOT leak into this primitive-keyed table —
    // user-struct method dispatch goes through `type_defs.methods` instead.
    let leaked: Vec<_> = checker
        .primitive_trait_impls
        .keys()
        .filter(|(rx_key, _)| rx_key == "MyType")
        .collect();
    assert!(
        leaked.is_empty(),
        "user struct impls must not leak into the primitive trait table: {leaked:?}"
    );
}

/// Receiver-kind dispatch matrix.
///
/// Each row exercises one canonical receiver kind (primitive or
/// compiler-builtin generic) plus a user `impl Display for <kind>` and
/// asserts that `x.fmt()` typechecks cleanly and records a
/// `MethodCallReceiverKind::PrimitiveTraitImpl` metadata entry.  The
/// metadata is the checker→codegen output-boundary contract; if a
/// receiver kind dispatches via the new path but the metadata is not
/// recorded, downstream codegen has no way to find the resolved impl.
fn assert_primitive_trait_dispatch_records_metadata(
    source: &str,
    expected_canonical: &str,
    expected_trait: &str,
) {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors for source `{source}`: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "expected clean type check for source:\n{source}\n\nbut got: {:?}",
        output.errors
    );
    let any = super::root_values(&output.method_call_receiver_kinds).any(|kind| match kind {
        MethodCallReceiverKind::PrimitiveTraitImpl {
            trait_name,
            canonical_receiver,
        } => trait_name == expected_trait && canonical_receiver == expected_canonical,
        _ => false,
    });
    assert!(
        any,
        "expected PrimitiveTraitImpl{{trait_name={expected_trait}, canonical_receiver={expected_canonical}}} \
         in method_call_receiver_kinds, found: {:?}",
        output.method_call_receiver_kinds.values().collect::<Vec<_>>()
    );
}

#[test]
fn primitive_impl_dispatch_resolves_receivers() {
    for (source, canonical, trait_name) in [
        (
            "impl Display for i64 { fn fmt(self) -> string { \"\" } }\nfn main() { let x: i64 = 42; let _ = x.fmt(); }",
            "i64",
            "std.builtins.Display",
        ),
        (
            "impl Display for bool { fn fmt(self) -> string { \"\" } }\nfn main() { let b: bool = true; let _ = b.fmt(); }",
            "bool",
            "std.builtins.Display",
        ),
        (
            "impl Display for char { fn fmt(self) -> string { \"\" } }\nfn main() { let c: char = 'a'; let _ = c.fmt(); }",
            "char",
            "std.builtins.Display",
        ),
        (
            "impl Display for i32 { fn fmt(self) -> string { \"\" } }\nfn main() { let n: i32 = 7; let _ = n.fmt(); }",
            "i32",
            "std.builtins.Display",
        ),
        (
            "pub trait MyShow { fn show(self) -> i64; }\nimpl MyShow for string { fn show(self) -> i64 { 0 } }\nfn main() { let s: string = \"hi\"; let _: i64 = s.show(); }",
            "string",
            "MyShow",
        ),
        (
            "pub trait RenderVec { fn fmt(self) -> string; }\nimpl RenderVec for Vec<i32> { fn fmt(self) -> string { \"\" } }\nfn main() { let v: Vec<i32> = Vec.new(); let _ = v.fmt(); }",
            "Vec",
            "RenderVec",
        ),
    ] {
        assert_primitive_trait_dispatch_records_metadata(source, canonical, trait_name);
    }
}

#[test]
fn primitive_impl_dispatch_preserves_builtin_numeric_conversion() {
    // R5 mitigation: the side table is consulted only when the compiler
    // builtin returns "no match". Numeric exact-conversion methods flow
    // through their checker-owned dispatch arm. With a user `Display for i32`
    // in scope, calling the builtin must still resolve to `Option<i64>`, not
    // be hijacked into the user trait's `fmt` method.
    let source = r#"
        pub trait Display { fn fmt(self) -> string; }
        impl Display for i32 {
            fn fmt(self) -> string { "" }
        }
        fn main() {
            let n: i32 = 7;
            let _: Option<i64> = n.try_to_i64();
        }
    "#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    checker.allow_prelude_redeclaration = true;
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "builtin i32.try_to_i64 regressed under Stage A2 dispatch: {:?}",
        output.errors
    );
}

#[test]
fn primitive_impl_dispatch_resolves_ufcs_form_for_int_receiver() {
    // `Display::fmt(x)` on a primitive receiver must resolve
    // identically to `x.fmt()`.  Today the trait method registers in
    // `fn_sigs` with the receiver param stripped, so the existing
    // `fn_sigs` lookup mis-arities the call (0 expected vs 1 supplied).
    // The UFCS dispatcher intercepts before that lookup.
    assert_primitive_trait_dispatch_records_metadata(
        r#"
            pub trait RenderPrimitive { fn fmt(self) -> string; }
            impl RenderPrimitive for i64 {
                fn fmt(self) -> string { "" }
            }
            fn main() {
                let x: i64 = 42;
                let _ = RenderPrimitive.fmt(x);
            }
        "#,
        "i64",
        "RenderPrimitive",
    );
}

#[test]
fn primitive_impl_dispatch_resolves_ufcs_form_with_extra_args() {
    // UFCS receiver-and-trailing-args case: `Trait::method(receiver,
    // arg1, arg2)`.  The receiver-stripped sig has params=[string], so
    // the call takes 2 args total (receiver + arg1) and the sig is
    // applied to the trailing args after the receiver is consumed.
    assert_primitive_trait_dispatch_records_metadata(
        r#"
            pub trait Show { fn show(self, suffix: string) -> string; }
            impl Show for i64 {
                fn show(self, suffix: string) -> string { suffix }
            }
            fn main() {
                let x: i64 = 42;
                let _: string = Show.show(x, "!");
            }
        "#,
        "i64",
        "Show",
    );
}

#[test]
fn pub_type_receiver_with_user_trait_impl_still_dispatches_via_existing_path() {
    // `pub type Foo` with `impl Display for
    // Foo` must continue to dispatch through the existing `type_defs`
    // method registry — it must NOT be hijacked into the primitive
    // side table (the primitive table only houses receivers that
    // `type_defs` cannot reach).  The receiver-kind metadata for the
    // call must be `NamedTypeInstance`, not `PrimitiveTraitImpl`.
    let source = r#"pub trait Display {
    fn fmt(self) -> string;
}

pub type Foo {
    value: i64;
}

impl Display for Foo {
    fn fmt(self) -> string {
        ""
    }
}

fn main() {
    let f: Foo = Foo { value: 1 };
    let _: string = f.fmt();
}
"#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    checker.allow_prelude_redeclaration = true;
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "user `pub type` + impl Display dispatch regressed: {:?}",
        output.errors
    );
    let dispatched_via_named = super::root_values(&output.method_call_receiver_kinds).any(|kind| {
        matches!(
            kind,
            MethodCallReceiverKind::NamedTypeInstance { head } if head.spelling() == "Foo"
        )
    });
    let leaked_into_primitive_table = super::root_values(&output.method_call_receiver_kinds)
        .any(|kind| matches!(kind, MethodCallReceiverKind::PrimitiveTraitImpl { .. }));
    assert!(
        dispatched_via_named,
        "expected NamedTypeInstance{{type_name=Foo}} metadata for f.fmt(); got: {:?}",
        output
            .method_call_receiver_kinds
            .values()
            .collect::<Vec<_>>()
    );
    assert!(
        !leaked_into_primitive_table,
        "user struct dispatch leaked into primitive trait table: {:?}",
        output
            .method_call_receiver_kinds
            .values()
            .collect::<Vec<_>>()
    );
}

#[test]
fn ufcs_on_pub_type_receiver_does_not_record_primitive_trait_impl_metadata() {
    // When `Display::fmt(f)` is called and `f` is a `pub type` (non-primitive)
    // receiver, the UFCS helper must return `None` before synthesizing the
    // first arg and record no `PrimitiveTraitImpl` metadata: the call belongs
    // entirely to the receiver-form dispatch path.
    let source = r#"pub trait UserDisplay {
    fn show(self) -> string;
}

pub type Widget {
    value: i64;
}

impl UserDisplay for Widget {
    fn show(self) -> string {
        ""
    }
}

fn main() {
    let w: Widget = Widget { value: 1 };
    let _: string = w.show();
}
"#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "unexpected errors for UserDisplay on pub type: {:?}",
        output.errors
    );
    let leaked_primitive_meta = super::root_values(&output.method_call_receiver_kinds)
        .any(|kind| matches!(kind, MethodCallReceiverKind::PrimitiveTraitImpl { .. }));
    assert!(
        !leaked_primitive_meta,
        "UserDisplay (no primitive impls) must not produce PrimitiveTraitImpl metadata: {:?}",
        output
            .method_call_receiver_kinds
            .values()
            .collect::<Vec<_>>()
    );
}

#[test]
fn ufcs_over_applied_call_emits_exactly_one_arity_diagnostic() {
    // `Display::fmt(x, extra)` should produce exactly one arity error,
    // matching the receiver-form path's behaviour.
    let source = r#"
        pub trait Display { fn fmt(self) -> string; }
        impl Display for i64 {
            fn fmt(self) -> string { "" }
        }
        fn main() {
            let x: i64 = 42;
            let _ = Display.fmt(x, "extra");
        }
    "#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    checker.allow_prelude_redeclaration = true;
    let output = checker.check_program(&parsed.program);
    let arity_errors: Vec<_> = output
        .errors
        .iter()
        .filter(|e| e.message.contains("argument"))
        .collect();
    assert_eq!(
        arity_errors.len(),
        1,
        "expected exactly 1 arity diagnostic for Display::fmt(x, extra), got {}: {:?}",
        arity_errors.len(),
        arity_errors
    );
}

#[test]
fn primitive_impl_dispatch_unknown_method_still_emits_error() {
    // When no impl matches and no builtin method exists, the existing
    // "no method `<name>` on <kind>" diagnostic must still fire — the
    // helper returns None so the existing reporter runs.
    let source = r#"
        pub trait Display { fn fmt(self) -> string; }
        impl Display for i64 {
            fn fmt(self) -> string { "" }
        }
        fn main() {
            let x: i64 = 42;
            let _ = x.no_such_method();
        }
    "#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    checker.allow_prelude_redeclaration = true;
    let output = checker.check_program(&parsed.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("no method `no_such_method`")),
        "expected `no method` diagnostic, got: {:?}",
        output.errors
    );
}

// ---------------------------------------------------------------------------
// Literal-form receivers and builtins blanket impls
// ---------------------------------------------------------------------------

#[test]
fn primitive_trait_dispatch_int_literal_receiver() {
    // An open literal receiver (no enclosing typed binding) must default to
    // `i64` before the side-table lookup so `(42).fmt()` resolves the same
    // way `let x: i64 = 42; x.fmt()` does.
    assert_primitive_trait_dispatch_records_metadata(
        r#"
            impl Display for i64 {
                fn fmt(self) -> string { "" }
            }
            fn main() {
                let _ = (42).fmt();
            }
        "#,
        "i64",
        "std.builtins.Display",
    );
}

#[test]
fn primitive_trait_dispatch_float_literal_receiver() {
    // Mirror of the i64-literal case for an open float literal: lookup fixes
    // it at `f64`.
    assert_primitive_trait_dispatch_records_metadata(
        r#"
            impl Display for f64 {
                fn fmt(self) -> string { "" }
            }
            fn main() {
                let _ = (3.14).fmt();
            }
        "#,
        "f64",
        "std.builtins.Display",
    );
}

#[test]
fn primitive_trait_dispatch_ufcs_int_literal() {
    // UFCS `Display::fmt(42)` must default the open synthesized receiver
    // the same way the method form does.  Without UFCS-side defaulting the helper returns None
    // and the trait-qualified path mis-arities (sig.params=[] vs args=[42]).
    assert_primitive_trait_dispatch_records_metadata(
        r#"
            pub trait RenderPrimitive { fn fmt(self) -> string; }
            impl RenderPrimitive for i64 {
                fn fmt(self) -> string { "" }
            }
            fn main() {
                let _ = RenderPrimitive.fmt(42);
            }
        "#,
        "i64",
        "RenderPrimitive",
    );
}

#[test]
fn primitive_trait_dispatch_builtins_blanket_no_redeclare() {
    // With no in-file `trait Display` declaration, the `std/builtins.hew`
    // blanket impls must already be reachable so `let x: i64 = 42; x.fmt()`
    // typechecks: `register_builtins_hew_impls` populates
    // `primitive_trait_impls` from the compiled-in stdlib source.
    assert_primitive_trait_dispatch_records_metadata(
        r"
            fn main() {
                let x: i64 = 42;
                let _ = x.fmt();
            }
        ",
        "i64",
        "std.builtins.Display",
    );
}

#[test]
fn primitive_trait_dispatch_records_rewrite_for_builtin_fmt() {
    let parsed = hew_parser::parse(
        r"
            fn main() {
                let x: i64 = 42;
                let _ = x.fmt();
            }
        ",
    );
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "expected clean typecheck, got: {:?}",
        output.errors
    );
    let (display, method) = output
        .lang_items
        .display_method_identity()
        .expect("Display slot");
    let selected = output
        .type_fact_context
        .select_trait_method(display, method, &ResolvedTy::I64, &[])
        .expect("i64 Display implementation");
    assert!(
        super::root_values(&output.method_call_rewrites).any(|rewrite| matches!(
            rewrite,
            MethodCallRewrite::RewriteToFunction {
                target: crate::CallTarget::ImplMethod(declaration), ..
            } if *declaration == selected.declaration
        )),
        "the primitive call must name the checker-selected Display implementation"
    );
}

#[test]
fn primitive_trait_dispatch_dotted_ufcs_records_method_rewrite() {
    let parsed = hew_parser::parse(
        r#"
            trait Renderable {
                fn fmt(self) -> string;
            }
            impl Renderable for i64 {
                fn fmt(self) -> string {
                    "i64"
                }
            }
            fn main() {
                let x: i64 = 42;
                let _ = Renderable.fmt(x);
            }
        "#,
    );
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);
    assert!(
        output.errors.is_empty(),
        "expected clean typecheck, got: {:?}",
        output.errors
    );
    let called: Vec<_> = super::root_values(&output.method_call_rewrites)
        .filter_map(|rewrite| match rewrite {
            MethodCallRewrite::RewriteToFunction {
                target: crate::CallTarget::ImplMethod(declaration),
                ..
            } => Some(output.defs.path(*declaration)),
            _ => None,
        })
        .collect();
    assert_eq!(called, ["i64::<impl Renderable for i64>::fmt"]);
}

#[test]
fn primitive_trait_dispatch_builtins_blanket_each_kind() {
    // One receiver per kind covered by std/builtins.hew lines 29–87.
    // Each row asserts `x.fmt()` resolves with NO in-file `trait Display`
    // declaration, exercising the builtins-blanket registration end to end.
    let cases: &[(&str, &str, &str)] = &[
        ("i8", "1 as i8", "i8"),
        ("i16", "1 as i16", "i16"),
        ("i32", "1 as i32", "i32"),
        ("i64", "1 as i64", "i64"),
        ("u8", "1 as u8", "u8"),
        ("u16", "1 as u16", "u16"),
        ("u32", "1 as u32", "u32"),
        ("u64", "1 as u64", "u64"),
        ("bool", "true", "bool"),
        ("char", "'a'", "char"),
    ];
    for (annotation, init, canonical) in cases {
        let source = format!(
            r"
                fn main() {{
                    let x: {annotation} = {init};
                    let _ = x.fmt();
                }}
            "
        );
        assert_primitive_trait_dispatch_records_metadata(
            &source,
            canonical,
            "std.builtins.Display",
        );
    }
}

#[test]
fn primitive_trait_dispatch_builtins_blanket_does_not_shadow_user_redeclare() {
    // Builtin-precedence sentinel: the audit's invariant is that a user's
    // in-file `trait Display { ... }` declaration continues to take
    // precedence over the builtins-blanket impls.  Concretely, if a user
    // redeclares Display with a *different* method name, the builtins
    // `fmt` lookup must NOT silently satisfy a call to that user method
    // name on a primitive receiver — it should still diagnose "no method
    // on i64".  This guards the registration ordering risk called out in
    // the design notes: builtins.hew impls land in the side table only; they
    // do not pollute `trait_defs` or hijack user names.
    let source = r"
        pub trait Display {
            fn render(self) -> string;
        }
        fn main() {
            let x: i64 = 42;
            // `render` is the user trait's method name; no impl exists for i64.
            let _ = x.render();
        }
    ";
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    checker.allow_prelude_redeclaration = true;
    let output = checker.check_program(&parsed.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("no method `render`")),
        "expected `no method `render`` diagnostic, got: {:?}",
        output.errors
    );
    // And the user's own trait redeclaration must still be present in
    // trait_defs (i.e. our builtins-blanket loader did NOT register
    // Display first and force the user declaration to be skipped).
    assert!(
        checker
            .lookup_declaration("Display")
            .is_some_and(|id| checker.trait_defs.contains_key(&id)),
        "user trait Display must remain registered"
    );
}

#[test]
fn primitive_trait_dispatch_negative_non_display_method_still_diagnoses() {
    // Negative sentinel: a method name that no Display impl provides on
    // a primitive receiver must continue to emit the existing
    // `no method `<name>` on i64` diagnostic.  Defaulting the literal must
    // not silently swallow the not-found path.
    let source = r"
        fn main() {
            let _ = (42).no_such_method();
        }
    ";
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("no method `no_such_method`")),
        "expected `no method `no_such_method`` diagnostic, got: {:?}",
        output.errors
    );
}

#[test]
fn print_user_struct_without_display_impl_is_rejected_by_checker() {
    // User structs must not reach codegen's print lowering
    // unless the checker has resolved a Display impl for the printed type.
    // Without that bound, `print(Foo { ... })` should fail here rather than
    // relying on PrintOpLowering's unsupported-aggregate terminal.
    let source = r#"pub type Foo {
    label: string;
}

fn main() {
    print(Foo { label: "no display" });
}
"#;
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&parsed.program);
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.message.contains("does not implement trait `Display`")),
        "expected missing Display diagnostic for print(Foo {{ ... }}), got: {:?}",
        output.errors
    );
}

#[test]
fn primitive_trait_dispatch_builtins_blanket_populates_side_table_at_register_builtins() {
    // White-box sentinel: confirm `register_builtins` alone (no
    // user source, no full `check_program`) seeds the
    // `primitive_trait_impls` side table with the ten builtins blanket
    // impls.  This guards against the registration boundary regressing
    // — if `register_builtins_hew_impls` ever stops being called, the
    // method-form Display dispatch silently regresses without any test
    // source needing to fail, so we pin the table contents here.
    let mut checker = Checker::new(test_registry());
    checker.register_builtins();
    let display = checker
        .lang_trait(crate::LangItem::Display)
        .expect("builtins register Display");
    let expected_canonical_keys = [
        "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "bool", "char",
    ];
    for key in expected_canonical_keys {
        let entry = checker
            .primitive_trait_impls
            .get(&(key.to_string(), display))
            .unwrap_or_else(|| {
                panic!(
                    "missing builtins-blanket Display impl for primitive `{key}`; \
                     primitive_trait_impls keys: {:?}",
                    checker.primitive_trait_impls.keys().collect::<Vec<_>>()
                )
            });
        let fmt_sig = entry
            .get("fmt")
            .unwrap_or_else(|| panic!("missing fmt method for ({key}, Display) entry: {entry:?}"))
            .first()
            .map(|method| &method.signature)
            .expect("one fmt implementation");
        assert!(
            fmt_sig.params.is_empty(),
            "receiver should be filtered from fmt sig for `{key}`: {fmt_sig:?}"
        );
        assert_eq!(
            fmt_sig.return_type,
            Ty::String,
            "fmt for `{key}` must return string, got: {:?}",
            fmt_sig.return_type
        );
    }
}

#[test]
fn duplicate_stdlib_import_with_same_resolved_source_does_not_reregister_items() {
    let mut root = hew_parser::parse(
        r"
            import std.bench;
            import std.bench;
        ",
    );
    assert!(
        root.errors.is_empty(),
        "root parse errors: {:?}",
        root.errors
    );

    let bench_path = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .unwrap()
        .join("std/bench/bench.hew")
        .canonicalize()
        .expect("stdlib bench module should exist");
    let bench_source =
        std::fs::read_to_string(&bench_path).expect("should read stdlib bench Hew source");
    let bench_module = hew_parser::parse(&bench_source);
    assert!(
        bench_module.errors.is_empty(),
        "bench parse errors: {:?}",
        bench_module.errors
    );

    for import_decl in root
        .program
        .items
        .iter_mut()
        .filter_map(|(item, _)| match item {
            Item::Import(import) => Some(import),
            _ => None,
        })
    {
        import_decl.resolved_items = Some(bench_module.program.items.clone().into());
        import_decl.resolved_source_paths = vec![bench_path.clone()];
    }

    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&root.program);

    assert!(
        !output.user_modules.contains("bench"),
        "stdlib Hew import should not go through the user-module import path"
    );
    assert!(
        output.type_def_at_path("std.bench.Bencher").is_some(),
        "stdlib Hew items should still register public types canonically"
    );
    assert!(output.type_def_at_path("Bencher").is_none());
    assert!(
        output.sigs().contains("std.bench.Bencher::iter"),
        "stdlib Hew items should still register qualified methods"
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::DuplicateDefinition),
        "duplicate stdlib imports should dedupe Hew item registration: {:?}",
        output.errors
    );
}

// ── Control-flow unreachability tests ─────────────────────────────────

#[test]
fn warn_unreachable_after_if_all_branches_return() {
    // If all branches return, subsequent statements are unreachable.
    let (_, warnings) = parse_and_check(
        "fn foo() -> i32 { if true { return 1; } else { return 2; } let y = 3; y }",
    );
    assert!(
        warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::UnreachableCode),
        "expected unreachable code warning after if with all-returning branches, got: {warnings:?}"
    );
}

#[test]
fn no_warn_dead_code_function_referenced_as_value() {
    // Bug 3: let f = helper; f(); should mark helper as called
    let (_, warnings) =
        parse_and_check("fn helper() -> i32 { 42 } fn main() { let f = helper; println(f); }");
    assert!(
        !warnings.iter().any(
            |w| w.kind == TypeErrorKind::Lint(LintId::DeadCode) && w.message.contains("helper")
        ),
        "function referenced as value should not get dead code warning, got: {warnings:?}"
    );
}

#[test]
fn warn_dead_code_self_recursive_function() {
    // Bug 4: fn rec() { rec(); } fn main() {} — rec only calls itself, dead
    let (_, warnings) = parse_and_check("fn rec() { rec(); } fn main() { println(1); }");
    assert!(
        warnings
            .iter()
            .any(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode) && w.message.contains("rec")),
        "self-recursive unreachable function should get dead code warning, got: {warnings:?}"
    );
}

/// A `#[test]` function is entered by the test harness, so it is a dead-code
/// root exactly as `main` is, and so is everything it calls. Fixtures compile
/// with warnings as errors, so a warning here fails the build.
#[test]
fn dead_code_treats_a_test_fn_as_a_root() {
    let src = "fn helper() -> i64 { 7 }\n\
        #[test]\n\
        fn checks_the_helper() { assert(helper() == 7); }\n\
        fn stranded() -> i64 { 1 }";
    let out = check_with_lint_defaults(src);
    let dead: Vec<_> = out
        .warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::Lint(LintId::DeadCode))
        .collect();
    assert_eq!(dead.len(), 1, "warnings: {:?}", out.warnings);
    assert!(
        dead[0].message.contains("stranded"),
        "only the genuinely unreachable fn is dead: {}",
        dead[0].message
    );
}

// -----------------------------------------------------------------------
// sleep_loop_blocks_mailbox lint
// -----------------------------------------------------------------------

fn count_sleep_loop_blocks_mailbox(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::SleepLoopBlocksMailbox))
        .count()
}

const SLEEP_LOOP_REPRO: &str = "actor Worker {\n    var running: bool = true;\n    receive fn run() {\n        while running {\n            sleep(10ms);\n        }\n    }\n    receive fn halt() {\n        running = false;\n    }\n}\n";

#[test]
fn sleep_loop_blocks_mailbox_flags_and_routes() {
    let (errors, warnings) = parse_and_check(SLEEP_LOOP_REPRO);
    assert!(errors.is_empty(), "fixture should type-check: {errors:?}");
    let hit = warnings
        .iter()
        .find(|w| w.kind == TypeErrorKind::Lint(LintId::SleepLoopBlocksMailbox))
        .expect("a sleep loop stopped only by a sibling message must warn");
    assert_eq!(hit.severity, crate::error::Severity::Warning);
    assert!(
        hit.message.contains("mailbox") && hit.message.contains("cannot be dispatched"),
        "message should explain mailbox starvation: {}",
        hit.message
    );
    assert!(
        hit.suggestions.iter().any(|s| s.contains("#[every")),
        "suggestion should name the periodic receive alternative: {:?}",
        hit.suggestions
    );

    let (uncond_errors, uncond_warnings) = parse_and_check(
        "actor Worker { receive fn run() { let t = instant.now(); loop { sleep_until(t); } } }\n",
    );
    assert!(
        uncond_errors.is_empty(),
        "fixture should type-check: {uncond_errors:?}"
    );
    assert_eq!(
        count_sleep_loop_blocks_mailbox(&uncond_warnings),
        1,
        "unconditional sleep_until loop should warn: {uncond_warnings:?}"
    );

    let suppressed_src = "actor Worker {\n    var running: bool = true;\n    receive fn run() {\n        // hew:allow(sleep_loop_blocks_mailbox)\n        while running {\n            sleep(10ms);\n        }\n    }\n    receive fn halt() {\n        running = false;\n    }\n}\n";
    let suppressed = check_with_lint_level(
        suppressed_src,
        LintId::SleepLoopBlocksMailbox,
        LintLevel::Warn,
    );
    assert!(
        suppressed.errors.is_empty(),
        "fixture should type-check: {:?}",
        suppressed.errors
    );
    assert_eq!(
        count_sleep_loop_blocks_mailbox(&suppressed.warnings),
        0,
        "a directive above the loop must suppress the lint: {:?}",
        suppressed.warnings
    );

    let denied = check_with_lint_level(
        SLEEP_LOOP_REPRO,
        LintId::SleepLoopBlocksMailbox,
        LintLevel::Deny,
    );
    assert_eq!(
        count_sleep_loop_blocks_mailbox(&denied.errors),
        1,
        "deny should route the lint into errors: {:?}",
        denied.errors
    );
    assert_eq!(count_sleep_loop_blocks_mailbox(&denied.warnings), 0);
}

#[test]
fn sleep_loop_blocks_mailbox_follows_the_resolved_call() {
    for (wait, flagged) in [
        ("nap(1ms)", 1),
        ("builtins.sleep(1ms)", 1),
        ("sleep(1)", 0),
        ("sleep_until(2)", 0),
    ] {
        let source = format!(
            "import std.builtins;
import std.builtins.{{sleep as nap}};
fn sleep(x: i64) -> i64 {{ x }}
actor Worker {{
    fn sleep_until(x: i64) -> i64 {{ x }}
    receive fn run() {{ loop {{ let _ = {wait}; }} }}
}}
"
        );
        let parsed = hew_parser::parse(&source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = Checker::new(super::test_registry()).check_program(&parsed.program);
        assert!(output.errors.is_empty(), "{wait}: {:?}", output.errors);
        assert_eq!(
            count_sleep_loop_blocks_mailbox(&output.warnings),
            flagged,
            "{wait}: {:?}",
            output.warnings
        );
    }
}

#[test]
fn sleep_loop_blocks_mailbox_ignores_bounded_and_exiting_loops() {
    for (label, source) in [
        (
            "bounded counter loop",
            "actor Ticker {\nreceive fn tick(count: i64) {\n    var i: i64 = 0;\n    while i < count {\n        sleep(5ms);\n        i = i + 1;\n    }\n}\n}\n",
        ),
        (
            "non-actor function",
            "fn main() { var running: bool = true; while running { sleep(10ms); } }\n",
        ),
        (
            "sleep loop inside lambda",
            "actor Worker {\n    var running: bool = true;\n    receive fn run() {\n        let f = || {\n            while running {\n                sleep(10ms);\n            }\n        };\n        let _ = f;\n    }\n    receive fn halt() {\n        running = false;\n    }\n}\n",
        ),
        (
            "loop with reachable break",
            "actor Worker {\n    var flag: bool = false;\n    receive fn run() {\n        while true {\n            sleep(1s);\n            if flag {\n                break;\n            }\n        }\n    }\n}\n",
        ),
        (
            "bare sleep without loop",
            "actor Worker { receive fn run() { sleep(100ms); } }\n",
        ),
        (
            "loop assigning its guard",
            "actor Worker {\n    var running: bool = true;\n    receive fn run() {\n        while running {\n            sleep(10ms);\n            running = false;\n        }\n    }\n}\n",
        ),
    ] {
        let (errors, warnings) = parse_and_check(source);
        assert!(errors.is_empty(), "{label} should type-check: {errors:?}");
        assert_eq!(
            count_sleep_loop_blocks_mailbox(&warnings),
            0,
            "{label} should not warn: {warnings:?}"
        );
    }
}

// -----------------------------------------------------------------------
// comment-side Trojan-Source lints
// -----------------------------------------------------------------------

fn count_text_direction_codepoint(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::TextDirectionCodepointInComment))
        .count()
}

fn count_invisible_codepoint(diags: &[TypeError]) -> usize {
    diags
        .iter()
        .filter(|d| d.kind == TypeErrorKind::Lint(LintId::InvisibleCodepointInComment))
        .count()
}

#[test]
fn comment_codepoint_lints_cover_comment_forms_and_levels() {
    for (label, source) in [
        ("line comment", "// \u{202E}\nfn main() {}\n"),
        ("outer doc comment", "/// \u{202E}\nfn main() {}\n"),
        ("inner doc comment", "//! \u{202E}\nfn main() {}\n"),
        (
            "nested block comment",
            "/* outer /* inner \u{2066} */ done */\nfn main() {}\n",
        ),
        (
            "top-of-file scanned once per module",
            "// top \u{202E}\nfn a() {}\nfn b() {}\nfn main() { a(); b(); }\n",
        ),
    ] {
        let out = check_with_lint_defaults(source);
        let hits: Vec<_> = out
            .errors
            .iter()
            .filter(|e| e.kind == TypeErrorKind::Lint(LintId::TextDirectionCodepointInComment))
            .collect();
        assert_eq!(hits.len(), 1, "{label}: {:?}", out.errors);
        assert_eq!(hits[0].severity, crate::error::Severity::Error);
        let edit = &hits[0].fixes[0].edits[0];
        let mut visible = source.to_owned();
        visible.replace_range(edit.span.start..edit.span.end, &edit.new_text);
        assert!(visible.contains("U+"));
        assert!(check_with_lint_defaults(&visible).errors.is_empty());
        assert_eq!(count_text_direction_codepoint(&out.warnings), 0, "{label}");
    }

    let zwsp = check_with_lint_defaults("// hidden\u{200B}gap\nfn main() {}\n");
    assert_eq!(
        count_invisible_codepoint(&zwsp.warnings),
        1,
        "zero-width space should warn: {:?}",
        zwsp.warnings
    );
    assert_eq!(count_invisible_codepoint(&zwsp.errors), 0);
    assert_eq!(count_text_direction_codepoint(&zwsp.errors), 0);
    assert_eq!(count_text_direction_codepoint(&zwsp.warnings), 0);

    let warn_bidi = check_with_lint_level(
        "// \u{202E}\nfn main() {}\n",
        LintId::TextDirectionCodepointInComment,
        LintLevel::Warn,
    );
    assert_eq!(count_text_direction_codepoint(&warn_bidi.errors), 0);
    assert_eq!(count_text_direction_codepoint(&warn_bidi.warnings), 1);

    let allow_bidi = check_with_lint_level(
        "// \u{202E}\nfn main() {}\n",
        LintId::TextDirectionCodepointInComment,
        LintLevel::Allow,
    );
    assert_eq!(count_text_direction_codepoint(&allow_bidi.errors), 0);
    assert_eq!(count_text_direction_codepoint(&allow_bidi.warnings), 0);

    let deny_inv = check_with_lint_level(
        "// hidden\u{FE0F}\nfn main() {}\n",
        LintId::InvisibleCodepointInComment,
        LintLevel::Deny,
    );
    assert_eq!(count_invisible_codepoint(&deny_inv.errors), 1);
    assert_eq!(count_invisible_codepoint(&deny_inv.warnings), 0);

    let allow_inv = check_with_lint_level(
        "// hidden\u{FE0F}\nfn main() {}\n",
        LintId::InvisibleCodepointInComment,
        LintLevel::Allow,
    );
    assert_eq!(count_invisible_codepoint(&allow_inv.errors), 0);
    assert_eq!(count_invisible_codepoint(&allow_inv.warnings), 0);
}

#[test]
fn comment_codepoint_lints_ignore_prose_literals_and_directives() {
    for (label, source) in [
        (
            "readable non-ASCII prose",
            "// café — déjà vu, naïve façade\n// 世界 😀 → value\nfn main() {}\n",
        ),
        (
            "string literals",
            "fn main() {\n    let _url = \"http://example.com\";\n    let _s = \"\u{202E}\";\n}\n",
        ),
        (
            "directive above comment",
            "// hew:allow(text_direction_codepoint_in_comment)\n// \u{202E}\nfn main() {}\n",
        ),
    ] {
        let out = check_with_lint_defaults(source);
        assert_eq!(count_text_direction_codepoint(&out.errors), 0, "{label}");
        assert_eq!(count_text_direction_codepoint(&out.warnings), 0, "{label}");
        assert_eq!(count_invisible_codepoint(&out.errors), 0, "{label}");
        assert_eq!(count_invisible_codepoint(&out.warnings), 0, "{label}");
    }
}

#[test]
fn lambda_actor_private_capture_leaves_an_outer_var_unwritten() {
    let (errors, warnings) = parse_and_check(
        "fn main() { var total: i64 = 0; let acc = actor |n: i64| -> i64 { total += n; total }; let _ = acc(1); stop(acc); stopped(acc); }",
    );
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(
        warnings
            .iter()
            .any(|w| w.message.contains("never reassigned")),
        "the actor writes its own field, never the enclosing `var`, got: {warnings:?}"
    );
}

#[test]
fn lambda_actor_private_capture_of_a_let_is_silent() {
    let (errors, warnings) = parse_and_check(
        "fn main() { let total: i64 = 0; let acc = actor |n: i64| -> i64 { total += n; total }; let _ = acc(1); stop(acc); stopped(acc); }",
    );
    assert!(errors.is_empty(), "errors: {errors:?}");
    assert!(warnings.is_empty(), "warnings: {warnings:?}");
}

#[test]
fn semaphore_progress_tracks_shared_counts_and_reacquisition() {
    let (errors, warnings) = parse_and_check_with_stdlib(
        r#"import std.semaphore;
fn main() {
    let sem = semaphore.new(1).expect("valid permit count");
    let alias = sem.clone();
    let held = sem.lease();
    alias.acquire();
}"#,
    );
    assert!(errors.is_empty(), "{errors:?}");
    assert!(
        warnings
            .iter()
            .any(|warning| warning.kind == TypeErrorKind::Lint(LintId::SemaphoreProgress)),
        "{warnings:?}"
    );
}

#[test]
fn semaphore_progress_forgets_escaped_producers_and_deadlines() {
    let (errors, warnings) = parse_and_check_with_stdlib(
        r#"import std.semaphore;
fn produce(consume sem: semaphore.Semaphore) { sem.release(); }
fn main() {
    let sem = semaphore.new(0).expect("valid permit count");
    let producer = fork produce(sem.clone());
    sem.acquire();
    await producer;
    scope within 1ms { sem.acquire(); } handle failure {};
}"#,
    );
    assert!(errors.is_empty(), "{errors:?}");
    assert!(
        !warnings
            .iter()
            .any(|warning| warning.kind == TypeErrorKind::Lint(LintId::SemaphoreProgress)),
        "{warnings:?}"
    );
}

#[test]
fn semaphore_progress_warns_for_impossible_constant_capacity() {
    let (errors, warnings) = parse_and_check_with_stdlib(
        "import std.semaphore; fn main() { let sem = semaphore.new(-1).expect(\"valid permit count\"); }",
    );
    assert!(errors.is_empty(), "{errors:?}");
    assert!(
        warnings
            .iter()
            .any(|warning| warning.kind == TypeErrorKind::Lint(LintId::SemaphoreProgress)),
        "{warnings:?}"
    );
}

#[test]
fn semaphore_progress_limits_proofs_to_local_straight_line_code() {
    for (body, expected) in [
        ("let sem = semaphore.new(0).expect(\"valid permit count\"); sem.acquire();", true),
        ("let sem = semaphore.new(1).expect(\"valid permit count\"); let alias = clone sem; sem.acquire(); alias.acquire();", true),
        ("scope { let sem = semaphore.new(1).expect(\"valid permit count\"); let held = sem.lease(); sem.acquire(); };", true),
        ("let sem = semaphore.new(1).expect(\"valid permit count\"); let held = sem.lease(); { let alias = sem.clone(); alias.acquire(); };", true),
        ("let sem = semaphore.new(0).expect(\"valid permit count\"); sem.release(); sem.acquire();", false),
        ("let sem = semaphore.new(1).expect(\"valid permit count\"); sem.lease(); sem.acquire();", false),
        ("scope within 1ms { let sem = semaphore.new(0).expect(\"valid permit count\"); sem.acquire(); } handle failure {};", false),
        ("let sem = semaphore.new(1).expect(\"valid permit count\"); let held = sem.lease(); held.close(); sem.acquire();", false),
    ] {
        let source = format!("import std.semaphore; fn main() {{ {body} }}");
        let (errors, warnings) = parse_and_check_with_stdlib(&source);
        assert!(errors.is_empty(), "{source}: {errors:?}");
        let warned = warnings.iter().any(|warning| warning.kind == TypeErrorKind::Lint(LintId::SemaphoreProgress));
        assert_eq!(warned, expected, "{source}: {warnings:?}");
    }
}

#[test]
fn deferred_body_warnings_are_reported_once() {
    // Each move checks the pending defers as a fault exit would. Those checks
    // apply the deferred body's recorded effects; they never check its
    // source again, so its lints do not repeat per move or per exit.
    let source = r#"#[resource]
type Conn { id: i64; }
impl Conn { fn close(consume self) {} }
fn take(consume c: Conn) -> i64 { c.id }
fn main() {
    let label = "outer";
    println(label);
    defer { let label = 1; let dead = 2; println(label); }
    let a = Conn { id: 1 };
    println(take(a));
    let b = Conn { id: 2 };
    println(take(b));
    if true { return; }
    println("end");
}
"#;
    let output = check_source(source);
    assert!(output.errors.is_empty(), "errors: {:?}", output.errors);
    let spans = |kind: TypeErrorKind| -> Vec<std::ops::Range<usize>> {
        output
            .warnings
            .iter()
            .filter(|warning| warning.kind == kind)
            .map(|warning| warning.span.clone())
            .collect()
    };
    let dead = source.find("dead").expect("dead binding");
    assert_eq!(spans(TypeErrorKind::UnusedVariable), vec![dead..dead + 4]);
    let inner = source.find("let label = 1").expect("inner label") + 4;
    assert_eq!(spans(TypeErrorKind::Shadowing), vec![inner..inner + 5]);
}

// ---- monitor_dropped ----

fn monitor_dropped_lines(source: &str) -> Vec<String> {
    let (errors, warnings) = parse_and_check_with_stdlib(source);
    assert!(errors.is_empty(), "fixture should type-check: {errors:?}");
    warnings
        .iter()
        .filter(|w| w.kind == TypeErrorKind::Lint(LintId::MonitorDropped))
        .map(|w| source[w.span.clone()].to_string())
        .collect()
}

const MONITOR_PRELUDE: &str = "import std.link_monitor.{ MonitorRef };
actor Worker { receive fn ping() {} }
";

#[test]
fn monitor_dropped_flags_a_ref_discarded_where_it_is_made() {
    let source = format!(
        "{MONITOR_PRELUDE}
fn watch(w: Worker) -> bool {{
    let _ = monitor(w);
    if monitor(w).is_err() {{
        return false;
    }}
    monitor(w).is_ok()
}}
"
    );
    assert_eq!(
        monitor_dropped_lines(&source),
        ["monitor(w)", "monitor(w).is_err()", "monitor(w).is_ok()"]
    );
}

#[test]
fn monitor_dropped_keeps_quiet_when_the_ref_is_kept_or_closed() {
    let source = format!(
        "{MONITOR_PRELUDE}
actor Watcher {{
    var watching: Vec<MonitorRef> = [];
    receive fn watch(w: Worker) {{
        match monitor(w) {{
            .Ok(m) => watching.push(m),
            .Err(_) => {{}}
        }}
    }}
}}

fn probe(w: Worker) {{
    let kept = monitor(w);
    if kept.is_ok() {{
        println(\"kept\");
    }}
    let _named = monitor(w);
    match monitor(w) {{
        .Ok(m) => m.close(),
        .Err(_) => {{}}
    }}
}}
"
    );
    assert_eq!(monitor_dropped_lines(&source), Vec::<String>::new());
}

#[test]
fn monitor_dropped_keeps_quiet_when_a_stored_ref_is_taken_out_and_dropped() {
    // Taking a kept ref out of storage and dropping it is how a watcher stops
    // watching, as `close()` is; inside `#[on(down)]` the DOWN has already
    // arrived. Neither is a monitor that closes the moment it opens.
    let source = format!(
        "{MONITOR_PRELUDE}
import std.link_monitor.{{ DownNotification }};

actor Watcher {{
    var watches: HashMap<string, MonitorRef> = HashMap.new();
    var held: Vec<MonitorRef> = [];

    receive fn watch(name: string, w: Worker) {{
        let watch = monitor(w).expect(\"a worker is an actor\");
        watches.insert(name, watch);
    }}

    receive fn forget(name: string) {{
        watches.remove(name);
        let _ = held.pop();
    }}

    #[on(down)]
    fn departed(note: DownNotification) {{
        watches.remove(\"worker\");
    }}
}}

fn open(w: Worker) {{
    monitor(w).expect(\"a worker is an actor\");
}}
"
    );
    assert_eq!(
        monitor_dropped_lines(&source),
        ["monitor(w).expect(\"a worker is an actor\")"]
    );
}

fn detach_warnings(body: &str) -> Vec<TypeError> {
    let source = format!(
        "fn main() {{
        var v: Vec<i64> = [1, 2];
        var m: HashMap<i64, Vec<i64>> = HashMap.new();
        let k = 7;
        m.insert(k, [3]);
        {body}
    }}"
    );
    let output = check_with_lint_defaults(&source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    output
        .warnings
        .into_iter()
        .filter(|warning| warning.kind == TypeErrorKind::Lint(LintId::RepeatedDetach))
        .collect()
}

#[test]
fn repeated_detach_warns_for_both_patterns_but_edits_only_the_map() {
    let warnings = detach_warnings(
        "for x in 0..4 {
        let before = v;
        v.push(x);
        println(before.len());
        var xs = m[k];
        xs.push(x);
        m.insert(k, xs);
    }",
    );
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    assert!(warnings[0].fixes.is_empty());
    assert_eq!(warnings[1].fixes[0].edits[0].new_text, "m[k].push(x);");
}

#[test]
fn repeated_detach_tracks_map_membership_and_both_forms_of_reinsertion() {
    for body in [
        "for x in 0..4 { var xs = m[k]; m.remove(k); xs.push(x); m.insert(k, xs); }",
        "for x in 0..4 { var xs = m[k]; xs.push(x); m[x] = xs; }",
        "for x in 0..4 { var xs = m[k]; xs.push(x); m[k] = v; }",
    ] {
        assert!(detach_warnings(body).is_empty(), "{body}");
    }
    let warnings = detach_warnings("for x in 0..4 { var xs = m[k]; xs.push(x); m[k] = xs; }");
    assert_eq!(warnings.len(), 1);
    assert_eq!(warnings[0].fixes[0].edits[0].new_text, "m[k].push(x);");
    for body in [
        "for x in 0..4 { var xs = m[k]; m.remove(x); xs.push(x); m[k] = xs; }",
        "for x in 0..4 { var xs = m[k]; xs.push(v.pop()); m[k] = xs; }",
        "for x in 0..4 { var xs = m[k]; xs.push(x); m[k] = xs; println(xs.len()); }",
        "for x in 0..4 { var xs = m[k]; xs.push(x); /* keep */ m[k] = xs; }",
    ] {
        let warnings = detach_warnings(body);
        assert_eq!(warnings.len(), 1, "{body}");
        assert!(warnings[0].fixes.is_empty(), "{body}");
    }
}

#[test]
fn repeated_detach_distinguishes_inner_exits_from_outer_backedges() {
    for body in [
        "for x in 0..4 { let old = v; for j in 0..2 { v.push(j); } println(old.len()); }",
        "for x in 0..4 { let old = v; while x > 0 { v.push(x); break; } println(old.len()); }",
        "for x in 0..4 { let old = v; loop { v.push(x); break; } println(old.len()); }",
        "for x in 0..4 { let old = v; for j in 0..2 { v.push(j); continue; } println(old.len()); }",
        "for x in 0..4 { for j in 0..2 { let old = v; v.push(j); println(old.len()); } }",
    ] {
        assert_eq!(detach_warnings(body).len(), 1, "{body}");
    }
    for body in [
        "for x in 0..4 { let old = v; for j in 0..2 { v.push(j); return; } println(old.len()); }",
        "for x in 0..4 { let old = v; while false { v.push(x); } println(old.len()); }",
        "for x in 0..4 { let old = v; for j in 0..0 { v.push(j); } println(old.len()); }",
        "for x in 0..4 { let old = v; loop { v.push(x); println(old.len()); break; } break; }",
    ] {
        assert!(detach_warnings(body).is_empty(), "{body}");
    }
}

#[test]
fn repeated_detach_requires_a_live_alias_on_a_repeating_path() {
    for body in [
        "let before = v; for x in 0..4 { v.push(x); println(before.len()); }",
        "for x in 0..4 { var old = v; old = [5]; v.push(x); println(old.len()); }",
        "for x in 0..4 { let old = v; v.push(x); if x > 1 { let old = [1]; println(old.len()); } }",
        "for x in 0..4 { let old = v; v.push(x); println(old.len()); break; }",
        "for x in 0..4 { let old = v; if x == 1 { v.push(x); } else { println(old.len()); } }",
        "for x in 0..1 { let old = v; v.push(x); println(old.len()); }",
        "for x in 0..4 { let old = v; v.clear(); v.push(x); println(old.len()); }",
        "for x in 0..4 { var xs = m[k]; xs.push(x); m.insert(x, xs); }",
        "for x in 0..4 { var j = k; var xs = m[j]; xs.push(x); j += 1; m.insert(j, xs); }",
    ] {
        assert!(detach_warnings(body).is_empty(), "{body}");
    }
    for body in [
        "var s = \"a\"; for x in 0..4 { let old = s; s = s + \"b\"; println(old); }",
        "for x in 0..4 { let old = v; v[0] += x; println(old.len()); }",
        "for x in 0..4 { let old = v; if x > 1 { v.push(x); println(old.len()); continue; } }",
        "for x in 0..4 { var xs = m[k]; xs.push(x); m.insert(k, xs); println(xs.len()); }",
        "for x in 0..4 { var xs = m[k]; xs.push(v.pop()); m.insert(k, xs); }",
        "for x in 0..4 { var xs = m[k]; /* keep */ xs.push(x); m.insert(k, xs); }",
    ] {
        let warnings = detach_warnings(body);
        assert_eq!(warnings.len(), 1, "{body}");
        assert!(warnings[0].fixes.is_empty(), "{body}");
    }
}

#[test]
fn mechanical_edits_leave_branch_and_call_comments_alone() {
    let source = r"pub fn f(flag: bool, number: i64, part: Option<i64>) -> bool {
        let _ = number.clone(/* keep */);
        match part { .None => { /* keep */ }, .Some(n) => { let _ = n; } }
        if flag { /* keep */ true } else { false }
    }";
    let output = check_with_lint_defaults(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for id in [
        LintId::NeedlessBool,
        LintId::CloneOnCopy,
        LintId::NeedlessMatchToIfLet,
    ] {
        let warning = output
            .warnings
            .iter()
            .find(|w| w.kind == TypeErrorKind::Lint(id))
            .unwrap();
        assert!(warning.fixes.is_empty());
    }
}
