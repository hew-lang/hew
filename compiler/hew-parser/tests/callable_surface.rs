use hew_parser::ast::{CallableCallMode, Expr, Item, ParameterOwnership, TypeExpr};
use hew_parser::{ast_eq::program_eq_ignoring_spans, fmt::format_source, parse};

#[test]
fn closure_snapshots_preserve_pipe_forms_and_round_trip() {
    let source = r"
fn main() {
    let count = 0;
    var next = || { count = count + 1; count };
    var add = move |x: i64| -> i64 { count = count + x; count };
    let actor_counter = actor || -> i64 { count += 1; count };
    let actor_value = actor move |n: i64| { count += n; count };
    let ordinary = |x| x;
    let other = capture(3);
}
fn capture(value: i64) -> i64 { value }
";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let formatted = format_source(source, &parsed.program);
    let reparsed = parse(&formatted);
    assert!(reparsed.errors.is_empty(), "{:?}", reparsed.errors);
    assert!(program_eq_ignoring_spans(
        &parsed.program,
        &reparsed.program
    ));
    assert_eq!(format_source(&formatted, &reparsed.program), formatted);
}

#[test]
fn retired_capture_prefix_has_an_exact_migration_fix() {
    for expression in [
        "capture(var count) || { count += 1; count }",
        "move capture(var count) || { count += 1; count }",
        "actor capture(var count) || { count += 1; count }",
        "actor move capture(var count) || { count += 1; count }",
    ] {
        let source = format!("fn main() {{ let count = 0; var f = {expression}; }}");
        let parsed = parse(&source);
        let [error] = parsed.errors.as_slice() else {
            panic!("{:?}", parsed.errors)
        };
        assert_eq!(
            error.kind,
            hew_parser::ParseDiagnosticKind::LegacyPrivateCapture
        );
        let edit = &error.fixes[0].edits[0];
        assert_eq!(
            &source[edit.span.start..edit.span.end],
            "capture(var count)"
        );
        let mut migrated = source.clone();
        migrated.replace_range(edit.span.start..edit.span.end, &edit.new_text);
        assert!(parse(&migrated).errors.is_empty(), "{migrated}");
    }
}

#[test]
fn callable_qualifiers_preserve_nested_types_and_round_trip() {
    for (qualifiers, call, clone, suspends) in [
        ("", CallableCallMode::Read, false, false),
        ("[clone]", CallableCallMode::Read, true, false),
        ("[var]", CallableCallMode::Var, false, false),
        ("[var, clone]", CallableCallMode::Var, true, false),
        ("[once]", CallableCallMode::Once, false, false),
        ("[once, clone]", CallableCallMode::Once, true, false),
        ("[send, nowait]", CallableCallMode::Read, false, false),
        ("[suspends]", CallableCallMode::Read, false, true),
        (
            "[once, clone, suspends]",
            CallableCallMode::Once,
            true,
            true,
        ),
    ] {
        let source =
            format!("fn accept(f: fn{qualifiers}(i64) -> fn[clone]() -> i64) {{}} fn once() {{}}");
        let parsed = parse(&source);
        assert!(parsed.errors.is_empty(), "{source}: {:?}", parsed.errors);
        let Item::Function(accept) = &parsed.program.items[0].0 else {
            panic!("function")
        };
        let TypeExpr::Function {
            capabilities,
            return_type,
            ..
        } = &accept.params[0].ty.0
        else {
            panic!("callable type")
        };
        assert_eq!(capabilities.call, call);
        assert_eq!(capabilities.clone, clone);
        assert_eq!(
            capabilities.wait == hew_parser::ast::CallableWait::Suspends,
            suspends
        );
        assert!(
            matches!(return_type.0, TypeExpr::Function { capabilities, .. } if capabilities.clone)
        );
        let formatted = format_source(&source, &parsed.program);
        let reparsed = parse(&formatted);
        assert!(reparsed.errors.is_empty(), "{:?}", reparsed.errors);
        assert!(program_eq_ignoring_spans(
            &parsed.program,
            &reparsed.program
        ));
    }
}

#[test]
fn malformed_capture_prefixes_and_qualifiers_are_rejected() {
    for expression in [
        "capture(var count, var count) || count",
        "capture(var count) |count| count",
        "capture(var count = 0) || count",
        "capture(var count as other) || other",
        "move capture(count) || count",
        "capture(var count) (x) => x",
        "[var count] || count",
        "move [var count] || count",
        "move capture() || count",
        "move capture(var count) [1, 2]",
    ] {
        let source = format!("fn main() {{ let count = 0; let f = {expression}; }}");
        assert!(!parse(&source).errors.is_empty(), "accepted {source}");
    }
    for qualifiers in [
        "[]",
        "[var, once]",
        "[once, var]",
        "[var, var]",
        "[once, once]",
        "[clone, clone]",
        "[send, send]",
        "[nowait, nowait]",
        "[nowait, suspends]",
        "[suspends, nowait]",
        "[suspends, suspends]",
        "[Copy]",
        "[Clone]",
        "[var, Clone]",
        "[mut]",
        "[other]",
    ] {
        let source = format!("fn accept(f: fn{qualifiers}() -> i64) {{}}");
        assert!(!parse(&source).errors.is_empty(), "accepted {source}");
    }
}

#[test]
fn callable_parameter_ownership_survives_nested_signatures_and_formatting() {
    let source = "fn accept(f: fn[clone,suspends](consume Packet, fn(consume [Packet]) -> Packet, consume) -> Packet) {}";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let Item::Function(accept) = &parsed.program.items[0].0 else {
        panic!("function")
    };
    let TypeExpr::Function { params, .. } = &accept.params[0].ty.0 else {
        panic!("callable type")
    };
    assert_eq!(params[0].ownership, ParameterOwnership::Consume);
    assert_eq!(params[1].ownership, ParameterOwnership::Borrow);
    assert_eq!(params[2].ownership, ParameterOwnership::Borrow);
    let TypeExpr::Function { params: nested, .. } = &params[1].ty.0 else {
        panic!("nested callable type")
    };
    assert_eq!(nested[0].ownership, ParameterOwnership::Consume);
    let formatted = format_source(source, &parsed.program);
    assert!(formatted.contains(
        "fn[clone, suspends](consume Packet, fn(consume [Packet]) -> Packet, consume) -> Packet"
    ));
    let reparsed = parse(&formatted);
    assert!(reparsed.errors.is_empty(), "{:?}", reparsed.errors);
    assert!(program_eq_ignoring_spans(
        &parsed.program,
        &reparsed.program
    ));
    assert_eq!(format_source(&formatted, &reparsed.program), formatted);
}

#[test]
fn lambda_parameter_ownership_distinguishes_explicit_consume_from_inference() {
    for expression in [
        "|consume packet: Packet, borrowed: Packet, consume: Packet| packet",
        "move |consume packet, borrowed, consume| packet",
    ] {
        let source = format!("fn make() {{ {expression} }}");
        let parsed = parse(&source);
        assert!(parsed.errors.is_empty(), "{source}: {:?}", parsed.errors);
        let Item::Function(make) = &parsed.program.items[0].0 else {
            panic!("function")
        };
        let Some((Expr::Lambda { params, .. }, _)) = make.body.trailing_expr.as_deref() else {
            panic!("lambda")
        };
        assert_eq!(params[0].ownership, Some(ParameterOwnership::Consume));
        assert_eq!(params[1].ownership, None);
        assert_eq!(params[2].ownership, None);
        assert_eq!(&source[params[0].name_span.clone()], "packet");
        let formatted = format_source(&source, &parsed.program);
        let reparsed = parse(&formatted);
        assert!(reparsed.errors.is_empty(), "{:?}", reparsed.errors);
        assert!(program_eq_ignoring_spans(
            &parsed.program,
            &reparsed.program
        ));
        assert_eq!(format_source(&formatted, &reparsed.program), formatted);
    }
}

#[test]
fn consuming_callable_parameters_require_a_type_or_binding() {
    for source in [
        "fn accept(f: fn(consume Packet Packet)) {}",
        "fn make() { |consume packet:| packet }",
        "fn make() { |consume packet Packet| packet }",
    ] {
        assert!(!parse(source).errors.is_empty(), "accepted {source}");
    }
}

#[test]
fn consuming_associated_type_and_contextual_type_name_round_trip() {
    let source = "fn accept(f: fn(consume <Packet as Decode>.Output, consume<Packet>, consume.Part) -> Packet) {}";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let Item::Function(accept) = &parsed.program.items[0].0 else {
        panic!("function")
    };
    let TypeExpr::Function { params, .. } = &accept.params[0].ty.0 else {
        panic!("callable")
    };
    assert_eq!(params[0].ownership, ParameterOwnership::Consume);
    assert!(params[1..]
        .iter()
        .all(|parameter| parameter.ownership == ParameterOwnership::Borrow));
    let formatted = format_source(source, &parsed.program);
    let reparsed = parse(&formatted);
    assert!(reparsed.errors.is_empty(), "{:?}", reparsed.errors);
    assert!(program_eq_ignoring_spans(
        &parsed.program,
        &reparsed.program
    ));
}

#[test]
fn bare_consume_lambda_parameter_remains_an_identifier() {
    let source = "fn make() { |consume| consume }";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let Item::Function(make) = &parsed.program.items[0].0 else {
        panic!("function")
    };
    let Some((Expr::Lambda { params, .. }, _)) = make.body.trailing_expr.as_deref() else {
        panic!("lambda")
    };
    assert_eq!(params[0].name.name.as_str(), "consume");
    assert_eq!(params[0].ownership, None);
    let formatted = format_source(source, &parsed.program);
    let reparsed = parse(&formatted);
    assert!(reparsed.errors.is_empty(), "{:?}", reparsed.errors);
    assert!(program_eq_ignoring_spans(
        &parsed.program,
        &reparsed.program
    ));
}

#[test]
fn repeated_parameter_names_are_refused_at_the_second_name() {
    for source in [
        "fn f(a: i64, a: i64) {}",
        "trait F { fn f(self, a: i32, a: i64); }",
        "extern { fn f(a: i64, a: i64); }",
    ] {
        let parsed = parse(source);
        let second = source.rfind("a:").unwrap();
        assert!(
            parsed.errors.iter().any(|error| {
                error.kind == hew_parser::ParseDiagnosticKind::DuplicateParameter
                    && error.span == (second..second + 1)
            }),
            "{source}: {:?}",
            parsed.errors
        );
    }
}

#[test]
fn repeated_wildcard_parameters_bind_nothing_and_are_accepted() {
    for source in [
        "fn f(_: i64, _: i64) -> i64 { 1 }",
        "trait F { fn f(self, _: i32, _: i64); }",
        "type R {} impl R { fn f(self, _: i64, _: i64) -> i64 { 7 } }",
        "extern { fn f(_: i64, _: i64); }",
    ] {
        let parsed = parse(source);
        assert!(parsed.errors.is_empty(), "{source}: {:?}", parsed.errors);
    }
    let parsed = parse("fn f(_: i64, a: i64, _: i64, a: i64) {}");
    let duplicates: Vec<_> = parsed
        .errors
        .iter()
        .filter(|error| error.kind == hew_parser::ParseDiagnosticKind::DuplicateParameter)
        .collect();
    assert_eq!(duplicates.len(), 1, "{:?}", parsed.errors);
}

#[test]
fn a_wildcard_is_never_read_as_a_value() {
    for (source, read) in [
        ("fn f(_: i64, _: i64) -> i64 { _ }", "_ }"),
        ("fn f(_: i64) -> i64 { _ * 2 }", "_ *"),
        ("fn main() { let g = |_: i64| _ + 1; }", "_ +"),
        ("fn main() { let _ = 5; println(_); }", "_)"),
        ("fn f(_: i64) -> string { f\"{_}\" }", "_}"),
    ] {
        let parsed = parse(source);
        let start = source.rfind(read).unwrap();
        let refusals: Vec<_> = parsed
            .errors
            .iter()
            .map(|error| (error.kind.clone(), error.span.clone()))
            .collect();
        assert_eq!(
            refusals,
            [(
                hew_parser::ParseDiagnosticKind::WildcardValue,
                start..start + 1
            )],
            "{source}"
        );
    }
    let source = "fn f(_: i64, _: string) -> i64 { 1 }
fn main() {
    _ = f(1, \"a\");
    let _ = f(2, \"b\");
    let g = |_: i64| 7;
    for _ in 0..2 { println(g(0)); }
    match 3 { 1 => println(1), _ => println(2) }
}
";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let formatted = format_source(source, &parsed.program);
    let reparsed = parse(&formatted);
    assert!(reparsed.errors.is_empty(), "{:?}", reparsed.errors);
    assert!(program_eq_ignoring_spans(
        &parsed.program,
        &reparsed.program
    ));
}

#[test]
fn nowait_is_argument_free_and_qualifiers_are_contextual() {
    let source = "#[nowait] fn send(nowait: i64) -> i64 { nowait }";
    let parsed = parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let formatted = format_source(source, &parsed.program);
    assert!(formatted.contains("#[nowait]"));
    for invalid in ["#[nowait(1)] fn bad() {}", "#[nowait] type Bad {}"] {
        assert!(!parse(invalid).errors.is_empty(), "{invalid}");
    }
}

#[test]
fn contradictory_effects_recover_at_the_rest_of_the_signature() {
    for pair in ["nowait, suspends", "suspends, nowait", "nowait, nowait"] {
        let parsed = parse(&format!("fn f(g: fn[{pair}]()) {{ g() }} fn main() {{}}"));
        assert_eq!(parsed.errors.len(), 1, "{:?}", parsed.errors);
        assert_eq!(parsed.program.items.len(), 2);
    }
}
