#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
pub(super) use super::*;

#[test]
fn ordinary_duration_source_method_is_available_without_an_import() {
    let parsed = hew_parser::parse(
        "fn main() { assert(1ns.millis_ceil() == 1); assert((-1ns).millis_ceil() == 0); }",
    );
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn retired_string_free_functions_are_not_source_builtins() {
    for expression in [
        "string_concat(\"a\", \"b\")",
        "string_length(\"a\")",
        "string_contains(\"a\", \"a\")",
        "substring(\"abc\", 0, 1)",
    ] {
        let parsed = hew_parser::parse(&format!("fn main() {{ let value = {expression}; }}"));
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
        assert!(
            output.errors.iter().any(|error| matches!(
                error.kind,
                TypeErrorKind::UndefinedFunction | TypeErrorKind::UndefinedVariable
            )),
            "retired call {expression} must be unresolved: {:?}",
            output.errors
        );
    }
}

#[test]
fn retired_bare_math_spellings_name_their_module_qualified_form() {
    for (expression, canonical) in [
        ("sqrt(9.0)", "math.sqrt"),
        ("abs(-5)", "math.abs"),
        ("min(1, 2)", "math.min"),
        ("max(1, 2)", "math.max"),
        ("pow(2.0, 3.0)", "math.pow"),
        ("floor(1.5)", "math.floor"),
        ("ceil(1.5)", "math.ceil"),
        ("round(1.5)", "math.round"),
    ] {
        let parsed = hew_parser::parse(&format!("fn main() {{ let value = {expression}; }}"));
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
        let undefined = output
            .errors
            .iter()
            .find(|error| error.kind == TypeErrorKind::UndefinedFunction)
            .unwrap_or_else(|| {
                panic!("bare `{expression}` must be undefined: {:?}", output.errors)
            });
        assert!(
            undefined
                .suggestions
                .iter()
                .any(|suggestion| suggestion.contains(canonical)
                    && suggestion.contains("import std.math")),
            "bare `{expression}` must point at `{canonical}`: {:?}",
            undefined.suggestions
        );
    }
}

#[test]
fn test_literal_types() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));

    // Integer literals synthesize as a first-class literal kind.
    let int_expr = make_int_literal(42, 0..2);
    let int_ty = checker.synthesize(&int_expr.0, &int_expr.1);
    assert!(int_ty.is_integer_literal(), "{int_ty:?}");

    // Test boolean literal
    let bool_expr = make_bool_literal(true, 0..4);
    let bool_ty = checker.synthesize(&bool_expr.0, &bool_expr.1);
    assert_eq!(bool_ty, Ty::Bool);
}

#[test]
fn test_builtin_registration() {
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    checker.register_builtins();

    // Check that println_int is registered
    assert!(checker.sigs().contains("println_int"));
    let sig = &checker.sigs()["println_int"];
    assert_eq!(sig.params.len(), 1);
    assert_eq!(sig.params[0].ty, Ty::I64);
    assert_eq!(sig.return_type, Ty::Unit);
}

#[test]
fn misplaced_yield_keeps_only_independent_type_errors() {
    for body in [
        "yield if true { 1 } else { 2 };",
        "let _n: i64 = yield 1;",
        "yield 1;",
    ] {
        let output = check_source(&format!("fn main() {{ {body} }}"));
        assert_eq!(output.errors.len(), 1, "{body}: {:?}", output.errors);
        assert_eq!(output.errors[0].kind, TypeErrorKind::YieldOutsideGenerator);
    }
}

#[test]
fn test_yield_outside_generator() {
    use hew_parser::ast::{Block, Expr, FnDecl, Item, Program, Stmt};

    let yield_expr: Spanned<Expr> = (Expr::Yield(None), 10..15);
    let body = Block {
        stmts: vec![(Stmt::Expression(yield_expr), 10..15)],
        trailing_expr: None,
    };
    let fd = FnDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        attributes: vec![],
        is_generator: false,
        visibility: Visibility::Private,
        name: Ident::new("not_a_gen"),
        type_params: None,
        params: vec![],
        return_type: None,
        where_clause: None,
        body,
        doc_comment: None,
        decl_span: 0..0,
        fn_span: 0..0,
        intrinsic: None,
        consumes_self: false,
    };
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Function(fd), 0..30)],
        module_doc: None,
    };
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    assert!(output
        .errors
        .iter()
        .any(|e| e.kind == TypeErrorKind::YieldOutsideGenerator));
}

#[test]
fn test_receive_gen_fn_returns_stream() {
    use hew_parser::ast::{ActorDecl, Expr, Item, Literal, ReceiveFnDecl, Stmt, TypeExpr};

    let receive_fn = ReceiveFnDecl {
        is_generator: true,
        name: Ident::new("numbers"),
        type_params: None,
        params: vec![],
        return_type: Some((
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("i64"), 0..0),
                type_args: None,
            },
            0..0,
        )),
        where_clause: None,
        body: Block {
            stmts: vec![(
                Stmt::Expression((
                    Expr::Yield(Some(Box::new((
                        Expr::Literal(Literal::Integer {
                            value: 1,
                            radix: IntRadix::Decimal,
                        }),
                        0..0,
                    )))),
                    0..0,
                )),
                0..0,
            )],
            trailing_expr: None,
        },
        span: 0..0,
        attributes: vec![],
        doc_comment: None,
    };

    let actor = ActorDecl {
        visibility: Visibility::Pub,
        name: Ident::new("NumberStream"),
        type_params: vec![],
        super_traits: None,
        init: None,
        fields: vec![],
        receive_fns: vec![receive_fn],
        methods: vec![],
        mailbox: None,
        mailbox_span: None,
        is_isolated: false,
        is_confined: false,
        is_interface: false,
        wire_owner: None,
        is_background: false,
        doc_comment: None,
        max_heap_bytes: None,
    };
    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Actor(actor), 0..0)],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    assert!(output.errors.is_empty());
    assert_eq!(
        output.sigs()["NumberStream::numbers"].return_type,
        Ty::stream(Ty::result(Ty::I64, Ty::actor_error(Ty::never_type())))
    );
}

#[test]
fn typecheck_generic_call_with_explicit_type_args() {
    let source = concat!(
        "fn identity<T>(x: T) -> T { x }\n",
        "fn main() {\n",
        "    let a = identity<i64>(42);\n",
        "    let b = identity<string>(\"hello\");\n",
        "    println(a);\n",
        "    println(b);\n",
        "}\n"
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
fn typecheck_generic_call_with_inferred_type_args() {
    let source = concat!(
        "fn identity<T>(x: T) -> T { x }\n",
        "fn main() {\n",
        "    let a = identity(42);\n",
        "    let b = identity(\"hello\");\n",
        "    println(a);\n",
        "    println(b);\n",
        "}\n"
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
    assert!(
        output
            .call_type_args
            .values()
            .any(|args| args == &vec![Ty::I64]),
        "expected inferred i64 literal type args to materialize at output boundary, got {:?}",
        output.call_type_args
    );
}

#[test]
fn typecheck_generator_yield_uses_element_type() {
    let source = concat!(
        "gen fn count_up() -> i64 {\n",
        "    yield 1;\n",
        "    yield 2;\n",
        "}\n"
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
fn typecheck_generator_yield_mismatch_reports_element_type() {
    let source = "gen fn bad() -> i64 { yield \"oops\"; }";
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&result.program);
    assert!(
        output.errors.iter().any(|e| {
            matches!(
                &e.kind,
                TypeErrorKind::Mismatch { expected, actual }
                if expected == "i64" && actual == "string"
            )
        }),
        "expected element-type mismatch, got: {:?}",
        output.errors
    );
    assert!(
        output
            .errors
            .iter()
            .all(|e| !e.message.contains("Generator<")),
        "yield diagnostic should mention element type, got: {:?}",
        output.errors
    );
}

#[test]
fn undefined_stream_methods_report_one_diagnostic() {
    // Source methods are loaded separately. An unresolved method on the bare
    // stream type produces one ordinary diagnostic without internal NYI noise.
    for method in ["map", "filter"] {
        let source =
            format!("fn use_stream(s: Stream<string>) {{\n    let _t = s.{method}(|x| x);\n}}\n");
        let (errors, _warnings) = parse_and_check(&source);
        let undefined_method_errors: Vec<_> = errors
            .iter()
            .filter(|e| e.kind.as_kind_str() == "E_UNDEFINED_METHOD")
            .collect();
        assert_eq!(
            undefined_method_errors.len(),
            1,
            "`Stream<string>.{method}` must emit exactly one UndefinedMethod \
             diagnostic; got errors: {errors:?}"
        );
        assert!(
            !errors
                .iter()
                .any(|e| e.kind.as_kind_str() == "NotYetImplemented"),
            "`Stream<string>.{method}` must not leak the internal NotYetImplemented \
             note; got errors: {errors:?}"
        );
    }
}

#[test]
fn stream_recv_still_type_checks_after_adapter_fail_closed() {
    // Guard: fail-closing the lazy adapters must not regress the supported
    // fundamental recv surface, which continues to type-check cleanly.
    let source = "fn use_stream(s: Stream<string>) {\n    let _m = s.recv();\n}\n";
    let (errors, _warnings) = parse_and_check(source);
    assert!(
        errors.is_empty(),
        "`Stream<string>.recv()` must still type-check cleanly; got: {errors:?}"
    );
}

#[test]
fn test_stream_annotation_resolves_to_stream_type() {
    use hew_parser::ast::{FnDecl, Item, TypeExpr};

    // Stream<i32> (the canonical name) must resolve to Ty::stream(Ty::I32).
    let fn_decl = FnDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        attributes: vec![],
        is_generator: false,
        visibility: Visibility::Private,
        name: Ident::new("foo"),
        type_params: None,
        params: vec![],
        return_type: Some((
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("Stream"), 0..0),
                type_args: Some(vec![(
                    TypeExpr::Named {
                        path: hew_parser::ast::Path::single(
                            hew_parser::ast::Ident::new("i32"),
                            0..0,
                        ),
                        type_args: None,
                    },
                    0..0,
                )]),
            },
            0..0,
        )),
        where_clause: None,
        body: Block {
            stmts: vec![],
            trailing_expr: None,
        },
        doc_comment: None,
        decl_span: 0..0,
        fn_span: 0..0,
        intrinsic: None,
        consumes_self: false,
    };

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Function(fn_decl), 0..0)],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    // The body is empty (returns unit) so there will be a return-type mismatch error,
    // but fn_sigs is populated in pass 1 (before body checking), so the signature
    // should already reflect the resolved return type.
    assert_eq!(output.sigs()["foo"].return_type, Ty::stream(Ty::I32));
}

#[test]
fn test_actor_stream_name_no_longer_aliases_stream() {
    use hew_parser::ast::{FnDecl, Item, TypeExpr};

    // ActorStream<i32> must NOT resolve to Ty::stream(Ty::I32) — the alias is removed.
    // It should resolve to Ty::Named { name: "ActorStream", .. } (an unknown named type).
    let fn_decl = FnDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        attributes: vec![],
        is_generator: false,
        visibility: Visibility::Private,
        name: Ident::new("bar"),
        type_params: None,
        params: vec![],
        return_type: Some((
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(
                    hew_parser::ast::Ident::new("ActorStream"),
                    0..0,
                ),
                type_args: Some(vec![(
                    TypeExpr::Named {
                        path: hew_parser::ast::Path::single(
                            hew_parser::ast::Ident::new("i32"),
                            0..0,
                        ),
                        type_args: None,
                    },
                    0..0,
                )]),
            },
            0..0,
        )),
        where_clause: None,
        body: Block {
            stmts: vec![],
            trailing_expr: None,
        },
        doc_comment: None,
        decl_span: 0..0,
        fn_span: 0..0,
        intrinsic: None,
        consumes_self: false,
    };

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Function(fn_decl), 0..0)],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    // The alias is removed and `ActorStream` is defined nowhere, so it resolves
    // to neither the built-in `stream` type nor any registered user type: the
    // undefined-named-type check reports it at the return-type annotation. A
    // regression that re-introduced the alias would make `ActorStream<i32>`
    // resolve to `Ty::stream(Ty::I32)` with no diagnostic, failing this
    // assertion — so this still pins the alias removal, now via the error path.
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::UndefinedType && error.message.contains("ActorStream")
        }),
        "ActorStream<i32> must be reported as an unknown type, not aliased to the Stream builtin: {:?}",
        output.errors
    );
}

#[test]
fn test_stream_canonical_name_still_resolves_after_actor_stream_removal() {
    use hew_parser::ast::{FnDecl, Item, TypeExpr};

    // Positive companion to test_actor_stream_name_no_longer_aliases_stream:
    // removing the ActorStream alias must not break resolution of the canonical
    // Stream<Y> name.
    let fn_decl = FnDecl {
        origin: hew_parser::ast::DeclarationOrigin::Authored,
        attributes: vec![],
        is_generator: false,
        visibility: Visibility::Private,
        name: Ident::new("baz"),
        type_params: None,
        params: vec![],
        return_type: Some((
            TypeExpr::Named {
                path: hew_parser::ast::Path::single(hew_parser::ast::Ident::new("Stream"), 0..0),
                type_args: Some(vec![(
                    TypeExpr::Named {
                        path: hew_parser::ast::Path::single(
                            hew_parser::ast::Ident::new("i32"),
                            0..0,
                        ),
                        type_args: None,
                    },
                    0..0,
                )]),
            },
            0..0,
        )),
        where_clause: None,
        body: Block {
            stmts: vec![],
            trailing_expr: None,
        },
        doc_comment: None,
        decl_span: 0..0,
        fn_span: 0..0,
        intrinsic: None,
        consumes_self: false,
    };

    let program = Program {
        expansions: hew_parser::macro_syntax::ExpansionMap::default(),
        module_graph: None,
        items: vec![(Item::Function(fn_decl), 0..0)],
        module_doc: None,
    };

    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let output = checker.check_program(&program);
    // Stream<i32> must still resolve to the built-in stream type.
    assert_eq!(
        output.sigs()["baz"].return_type,
        Ty::stream(Ty::I32),
        "Stream<i32> (canonical name) must resolve to Ty::stream(Ty::I32)"
    );
}

/// A qualified builtin keeps its builtin identity and its element through an
/// import.
///
/// The pipe handles are builtins recognized by their bare canonical name
/// (`Stream`, `Sink`) wherever they are written, qualified or not — unlike a
/// user-declared type, which always carries its module owner.
#[test]
fn qualified_builtin_type_names_keep_their_element_and_builtin_identity() {
    let source = concat!(
        "import std.stream;\n",
        "\n",
        "fn stream_id(consume s: stream.Stream<i64>) -> stream.Stream<i64> { s }\n",
        "fn close_sink(consume tx: stream.Sink<string>) {\n",
        "    tx.close();\n",
        "}\n",
    );
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "parse errors: {:?}",
        result.errors
    );

    let mut checker = Checker::new(test_registry());
    let output = checker.check_program(&result.program);
    assert!(output.errors.is_empty(), "type errors: {:?}", output.errors);
    for ty in [
        &output.sigs()["stream_id"].params[0].ty,
        &output.sigs()["stream_id"].return_type,
    ] {
        assert!(
            matches!(
                ty,
                Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Stream), args }
                    if args == &[Ty::I64]
            ),
            "got: {ty:?}",
        );
    }
    let sink = &output.sigs()["close_sink"].params[0].ty;
    assert!(
        matches!(
            sink,
            Ty::Named { head: crate::TypeHead::Builtin(crate::BuiltinType::Sink), args }
                if args == &[Ty::String]
        ),
        "a qualified builtin spelling must keep its builtin identity and element: {sink:?}"
    );
}

#[test]
fn direct_main_observations_require_actor_context() {
    for operation in ["link", "monitor"] {
        let parsed = hew_parser::parse(&format!(
            "actor Worker {{ receive fn ping() {{}} }} fn main() {{ let worker = spawn Worker; let _ = {operation}(worker); }}"
        ));
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::ActorContextRequired),
            "{:?}",
            output.errors
        );
    }
}

/// The refusal follows the callee and the entry function, not their
/// spellings: a declared `monitor` is an ordinary call in `main`, and a
/// helper observing an actor is not the entry function.
#[test]
fn actor_context_refusal_follows_the_callee_and_the_entry_function() {
    for source in [
        "actor Worker { receive fn ping() {} } fn monitor(worker: Worker) -> i64 { 1 } \
         fn main() { let worker = spawn Worker; let _ = monitor(worker); }",
        "actor Worker { receive fn ping() {} } fn link(a: Worker, b: Worker) {} \
         fn main() { let p = spawn Worker; let q = spawn Worker; link(p, q); }",
        "actor Worker { receive fn ping() {} } fn watch(worker: Worker) { let _ = monitor(worker); } \
         fn main() { let worker = spawn Worker; watch(worker); }",
    ] {
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let output = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
        assert!(
            !output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::ActorContextRequired),
            "{source}: {:?}",
            output.errors
        );
    }
}

/// A source declaration owns its name even when it resembles a retired
/// lifecycle operation.
#[test]
fn a_declared_closed_keeps_its_signature_beside_the_handle_builtin() {
    let source = "actor Worker { receive fn ping() {} }\n\
         pub fn closed(value: i64, names: string) -> Result<(), string> {\n\
             if value > 0 { .Ok(()) } else { .Err(names) }\n\
         }\n\
         fn check() fails string { closed(7, \"ok\")?; }\n\
         fn main() {\n\
             let worker = spawn Worker;\n\
             let _sent = worker.ping();\n\
             stop(worker);\n\
             let _checked = check();\n\
         }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

/// With no declaration in scope both lifecycle builtins accept a real pid.
#[test]
fn an_undeclared_stop_and_stopped_take_a_handle() {
    let source = "actor Worker { receive fn ping() {} }\n\
         fn main() {\n\
             let worker = spawn Worker;\n\
             let _sent = worker.ping();\n\
             stop(worker);\n\
             stopped(worker);\n\
         }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

/// Negative control: without a declaration the builtin still owns the name and
/// still refuses a two-argument call.
#[test]
fn an_undeclared_stopped_keeps_the_handle_builtin_arity() {
    let output = check_source("fn main() { stopped(7, \"ok\"); }");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("takes 1 argument")),
        "{:?}",
        output.errors
    );
}

/// The free `stop` function is distinct from a receive handler named `stop`.
#[test]
fn actor_stop_is_distinct_from_a_stop_receive_handler() {
    let accepted = check_source(
        "actor Worker {\n\
             receive fn work() { stop(self); println(\"after\"); }\n\
             #[on(stop)]\n\
             fn on_stop() {}\n\
         }\n\
         fn main() {\n\
             let worker = spawn Worker;\n\
             let _sent = worker.work();\n\
             let unit: () = stop(worker);\n\
             let _ = unit;\n\
         }",
    );
    assert!(accepted.errors.is_empty(), "{:?}", accepted.errors);

    let handler = check_source(
        "actor Worker { receive fn stop() {} }\n\
         fn main() { let worker = spawn Worker; let _sent = worker.stop(); stop(worker); stopped(worker); }",
    );
    assert!(handler.errors.is_empty(), "{:?}", handler.errors);

    for (source, expected) in [
        (
            "actor Worker { receive fn ping() {} }\n\
             fn main() { let worker = spawn Worker; worker.stop(1); }",
            "no method `stop`",
        ),
        ("fn main() { stop(1); }", "actor"),
    ] {
        let output = check_source(source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.message.contains(expected)),
            "{source}: {:?}",
            output.errors
        );
    }
}

#[test]
fn missing_associated_function_on_a_type_names_the_function() {
    let output = check_source(
        r"
        type Point { x: i64; }
        fn main() {
            let _p = Point.no_such_fn(3);
            let _b = bytes.no_such_fn(3);
            let _s = string.no_such_fn(3);
        }
        ",
    );
    let messages: Vec<&str> = output.errors.iter().map(|e| e.message.as_str()).collect();
    assert_eq!(
        messages,
        [
            "no associated function `no_such_fn` on `Point`",
            "no associated function `no_such_fn` on `bytes`",
            "no associated function `no_such_fn` on `string`",
        ]
    );
}

fn check_source(source: &str) -> TypeCheckOutput {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program)
}

fn shutdown_targets(output: &TypeCheckOutput) -> Vec<CallTarget> {
    super::root_values(&output.direct_call_targets)
        .filter(|target| {
            matches!(
                target,
                CallTarget::Runtime(crate::RuntimeCallFamily::ProcessShutdown { .. })
            )
        })
        .cloned()
        .collect()
}

#[test]
fn shutdown_labels_are_optional_and_select_the_written_shape() {
    for (call, within, code) in [
        ("shutdown()", false, false),
        ("shutdown(within: 25s)", true, false),
        ("shutdown(code: 2)", false, true),
        ("shutdown(within: 10s, code: 2)", true, true),
        ("shutdown(code: 2, within: 10s)", true, true),
    ] {
        let output = check_source(&format!("fn main() {{ {call}; }}"));
        assert!(output.errors.is_empty(), "{call}: {:?}", output.errors);
        assert_eq!(
            shutdown_targets(&output),
            [CallTarget::Runtime(
                crate::RuntimeCallFamily::ProcessShutdown { within, code }
            )],
            "{call}"
        );
    }
}

#[test]
fn shutdown_is_a_unit_request_from_functions_and_handlers() {
    let output = check_source(
        r"
        actor Worker {
            receive fn finish(code: i64) {
                shutdown(code: code);
            }
        }
        fn drain(limit: duration) {
            let done: () = shutdown(within: limit);
            done
        }
        fn main() {
            let worker = spawn Worker;
            let _ = worker.finish(3);
            drain(2s);
        }
        ",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(shutdown_targets(&output).len(), 2);
}

#[test]
fn shutdown_refuses_positional_unknown_and_repeated_arguments() {
    // Each refusal points at the marked source; a near-miss label is replaced
    // by the parameter it may have meant, unless the call supplies that one.
    for (call, at, replacement) in [
        ("shutdown(«5s»)", "5s", None),
        ("shutdown(«5s», code: 2)", "5s", None),
        ("shutdown(«deadline»: 5s)", "deadline", None),
        ("shutdown(«withn»: 5s)", "withn", Some("within")),
        ("shutdown(within: 1s, «withn»: 5s)", "withn", None),
        ("shutdown(«withn»: 1s, within: 5s)", "withn", None),
        ("shutdown(code: 1, «code»: 2)", "code", None),
        (
            "shutdown(within: 1s, code: 2, «within»: 3s)",
            "within",
            None,
        ),
    ] {
        let marked = format!("fn main() {{ {call}; }}");
        let start = marked.find('«').expect("a marked refusal");
        let output = check_source(&marked.replace(['«', '»'], ""));
        let [refusal] = output.errors.as_slice() else {
            panic!(
                "{call}: one refusal and nothing cascades: {:?}",
                output.errors
            );
        };
        assert_eq!(refusal.kind, TypeErrorKind::ShutdownArgument, "{call}");
        assert_eq!(refusal.kind.as_kind_str(), "E_SHUTDOWN_ARG");
        assert_eq!(refusal.span, start..start + at.len(), "{call}");
        let edits: Vec<_> = refusal
            .fixes
            .iter()
            .flat_map(|fix| &fix.edits)
            .map(|edit| (edit.span, edit.new_text.as_str()))
            .collect();
        let expected: Vec<_> = replacement
            .map(|text| (refusal.span.clone().into(), text))
            .into_iter()
            .collect();
        assert_eq!(edits, expected, "{call}");
        assert!(shutdown_targets(&output).is_empty(), "{call}");
    }
}

#[test]
fn named_argument_refusals_point_at_their_label() {
    for (call, at, kind, replacement) in [
        (
            "connect(«hosts»: \"db\")",
            "hosts",
            TypeErrorKind::NamedArgUnknown,
            Some("host"),
        ),
        (
            "connect(\"db\", «host»: \"db\")",
            "host",
            TypeErrorKind::NamedArgDuplicate,
            None,
        ),
        (
            "call(«value»: 3)",
            "value",
            TypeErrorKind::NamedArgUnnamedCallee,
            None,
        ),
        (
            "println(«value»: 3)",
            "value",
            TypeErrorKind::NamedArgUnnamedCallee,
            None,
        ),
    ] {
        let marked = format!(
            "fn connect(host: string, port: i64 = 1) {{ println(host); println(port); }}
             fn main() {{ let call = |x: i64| x; {call}; println(call(1)); }}"
        );
        let start = marked.find('«').expect("a marked refusal");
        let output = check_source(&marked.replace(['«', '»'], ""));
        let refusal = output
            .errors
            .iter()
            .find(|error| error.kind == kind)
            .unwrap_or_else(|| panic!("{call}: {:?}", output.errors));
        assert_eq!(refusal.span, start..start + at.len(), "{call}");
        let edits: Vec<_> = refusal
            .fixes
            .iter()
            .flat_map(|fix| &fix.edits)
            .map(|edit| (edit.span, edit.new_text.as_str()))
            .collect();
        let expected: Vec<_> = replacement
            .map(|text| (refusal.span.clone().into(), text))
            .into_iter()
            .collect();
        assert_eq!(edits, expected, "{call}");
    }
}

#[test]
fn shutdown_parameters_come_from_its_registered_signature() {
    let output = check_source("fn main() { shutdown(); }");
    let signature = output
        .visible_callable_signature("shutdown")
        .expect("the builtin is registered");
    assert_eq!(signature.param_names, ["within", "code"]);
    let types: Vec<_> = signature.params.iter().map(|param| &param.ty).collect();
    assert_eq!(types, [&Ty::Duration, &Ty::I64]);
    assert_eq!(signature.return_type, Ty::Unit);
}

#[test]
fn shutdown_argument_types_are_ordinary_mismatches() {
    for call in ["shutdown(within: 5)", "shutdown(code: \"two\")"] {
        let output = check_source(&format!("fn main() {{ {call}; }}"));
        assert!(
            !output.errors.is_empty()
                && output
                    .errors
                    .iter()
                    .all(|error| error.kind != TypeErrorKind::ShutdownArgument),
            "{call}: {:?}",
            output.errors
        );
    }
}

#[test]
fn a_source_binding_named_shutdown_owns_its_call_sites() {
    for source in [
        "fn shutdown(code: i64) -> i64 { code } fn main() { let _ = shutdown(4); }",
        "fn main() { let shutdown = |code: i64| -> i64 { code }; let _ = shutdown(4); }",
        r"
        actor Counter {
            var count: i64 = 0;
            #[on(stop)]
            fn shutdown() {
                count = 0;
            }
        }
        fn main() { let _ = spawn Counter; }
        ",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        assert!(shutdown_targets(&output).is_empty(), "{source}");
    }
}

#[test]
fn shutdown_takes_no_type_arguments() {
    let output = check_source("fn main() { shutdown<i32>(code: 2); }");
    let [refusal] = output.errors.as_slice() else {
        panic!("{:?}", output.errors);
    };
    assert_eq!(refusal.kind, TypeErrorKind::ShutdownArgument);
}

#[test]
fn an_actor_hook_named_shutdown_leaves_the_builtin_reachable() {
    let output = check_source(
        r"
        actor Counter {
            var count: i64 = 0;
            receive fn done() {
                shutdown(code: 2);
            }
            #[on(stop)]
            fn shutdown() {
                count = 0;
            }
        }
        fn main() { let counter = spawn Counter; let _ = counter.done(); }
        ",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(shutdown_targets(&output).len(), 1);
}

/// Check `root` with each of its imports resolved to one `util` module that
/// declares its own `shutdown`.
fn check_with_util_shutdown(root: &str) -> TypeCheckOutput {
    let util = hew_parser::parse("pub fn shutdown(code: i64) -> i64 { code + 10 }");
    assert!(util.errors.is_empty(), "{:?}", util.errors);
    let mut parsed = hew_parser::parse(root);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    for (item, _) in &mut parsed.program.items {
        if let Item::Import(import) = item {
            import.resolved_items = Some(util.program.items.clone().into());
        }
    }
    Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program)
}

#[test]
fn an_imported_function_named_shutdown_owns_the_spellings_it_binds() {
    for (root, builtin_requests) in [
        ("import util; fn main() { let _ = util.shutdown(1); }", 0),
        (
            "import util.{shutdown}; fn main() { let _ = shutdown(2); }",
            0,
        ),
        (
            "import util.{shutdown as finish}; fn main() { let _ = finish(3); shutdown(code: 0); }",
            1,
        ),
    ] {
        let output = check_with_util_shutdown(root);
        assert!(output.errors.is_empty(), "{root}: {:?}", output.errors);
        assert_eq!(shutdown_targets(&output).len(), builtin_requests, "{root}");
    }
}

#[test]
fn shutdown_is_not_a_function_value() {
    let source = "fn main() { let request = shutdown; request(); }";
    let output = check_source(source);
    let [refusal] = output.errors.as_slice() else {
        panic!("{:?}", output.errors);
    };
    assert_eq!(refusal.kind, TypeErrorKind::DirectCallRequired);
    let start = source.find("shutdown").expect("the value use");
    assert_eq!(refusal.span, start..start + "shutdown".len());
    let wrapped = check_source("fn main() { let request = || shutdown(within: 5s); request(); }");
    assert!(wrapped.errors.is_empty(), "{:?}", wrapped.errors);
    assert_eq!(shutdown_targets(&wrapped).len(), 1);
}

#[test]
fn an_actor_helper_named_shutdown_owns_its_bare_calls() {
    for root in ["", "fn shutdown(code: i64) -> i64 { code }"] {
        let output = check_source(&format!(
            r"
            {root}
            actor Cache {{
                var flushed: i64 = 0;
                fn shutdown() {{
                    flushed += 1;
                }}
                receive fn close() {{
                    shutdown();
                }}
            }}
            fn main() {{ let cache = spawn Cache; let _ = cache.close(); }}
            "
        ));
        assert!(output.errors.is_empty(), "{:?}", output.errors);
        assert!(shutdown_targets(&output).is_empty());
        assert!(
            super::root_values(&output.direct_call_targets).any(|target| matches!(
                target,
                CallTarget::User(declaration)
                    if output.defs.path(*declaration) == "Cache::shutdown"
            )),
            "{:?}",
            output.direct_call_targets
        );
    }
}

#[test]
fn link_takes_a_written_partition_choice() {
    let source = |call: &str| {
        format!(
            "actor W {{ receive fn hi() -> i64 {{ 1 }} }}
            actor L {{
                receive fn go(w: W, other: bool) -> bool {{
                    let _ = other;
                    {call}.is_ok()
                }}
            }}
            fn main() {{}}"
        )
    };
    for call in [
        "link(w)",
        "link(w, on_partition: LinkPartition.Crash)",
        "link(w, on_partition: LinkPartition.Unlink)",
        "link(w, on_partition: .Unlink)",
    ] {
        let output = check_source(&source(call));
        assert!(output.errors.is_empty(), "{call}: {:?}", output.errors);
    }
    for (call, refused) in [
        ("link(w, LinkPartition.Unlink)", "LinkPartition.Unlink"),
        (
            "link(w, on_partition: if other { LinkPartition.Crash } else { LinkPartition.Unlink })",
            "if other",
        ),
    ] {
        let source = source(call);
        let output = check_source(&source);
        let [refusal] = output.errors.as_slice() else {
            panic!("{call}: one refusal: {:?}", output.errors);
        };
        assert_eq!(refusal.kind, TypeErrorKind::LinkPartition);
        assert!(
            refusal.message.contains("on_partition:"),
            "{call}: {}",
            refusal.message
        );
        assert_eq!(
            &source[refusal.span.start..refusal.span.start + refused.len()],
            refused,
            "{call}"
        );
    }
    let output = check_source(&source("link(w, on_partition: 3)"));
    assert!(
        !output.errors.is_empty(),
        "a non-LinkPartition choice is refused"
    );
}

#[test]
fn retired_actor_operations_name_their_replacements() {
    for (call, replacement) in [
        ("close(bell)", "stop("),
        ("closed(bell)", "stopped("),
        ("supervisor_stop(tree)", "stop("),
        ("supervisor_child(tree)", "supervisor.worker"),
    ] {
        let source = format!(
            "actor Bell {{}} supervisor Tree {{ child worker: Bell; }}
            fn main() {{ let tree = spawn Tree; let bell = tree.worker; {call}; }}"
        );
        let output = check_source(&source);
        let [error] = output.errors.as_slice() else {
            panic!("{call}: {:?}", output.errors)
        };
        assert_eq!(error.kind, TypeErrorKind::RetiredActorBuiltin);
        assert!(
            error
                .suggestions
                .iter()
                .any(|help| help.contains(replacement)),
            "{error:?}"
        );
    }
}

#[test]
fn an_embedded_library_body_is_checked_when_a_program_uses_it() {
    use crate::def_table::StdBody;
    let checked = |source: &str| -> Vec<String> {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        let mut paths: Vec<_> = output
            .defs
            .std_bodies
            .iter()
            .filter(|(_, state)| matches!(state, StdBody::Checked))
            .map(|(id, _)| output.defs.path(*id).to_string())
            .collect();
        paths.sort();
        paths
    };
    assert_eq!(checked("fn main() {}"), Vec::<String>::new());
    let iteration = checked("fn main() { for i in [1, 2] { println(i); } }");
    assert!(
        iteration
            .iter()
            .any(|path| path.ends_with("for std.builtins.VecIter<T>>::next")),
        "{iteration:#?}"
    );
}

#[test]
fn a_trait_call_in_generic_code_requests_the_bodies_it_can_select() {
    use crate::def_table::StdBody;
    let output = check_source(
        r#"
        fn show<T: Display>(value: T) -> string { f"{value}" }
        fn main() { println(show(SendError.Closed)); }
        "#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    let state = output.defs.std_bodies.iter().find(|(id, _)| {
        output
            .defs
            .path(**id)
            .to_string()
            .ends_with("Display for std.builtins.SendError>::fmt")
    });
    assert!(matches!(state, Some((_, StdBody::Checked))), "{state:?}");
}
