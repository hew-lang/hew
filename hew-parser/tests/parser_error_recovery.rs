use hew_parser::ast::Ident;
use hew_parser::ast::{CallArg, Expr, Item, Pattern, Stmt};

#[test]
fn missing_const_expression_reports_unexpected_eof() {
    for visibility in ["", "pub ", "package "] {
        for ty in ["i64", "Answer", "config.Answer"] {
            let complete = format!("{visibility}const answer: {ty} = 42;");
            let parsed = hew_parser::parse(&complete);
            assert!(
                parsed.errors.is_empty(),
                "complete initializer must parse: {complete:?}: {:?}",
                parsed.errors
            );
            for expression in ["", "-", "!", "1 +", "1 * (", "("] {
                let source = format!("{visibility}const answer: {ty} = {expression}");
                let parsed = hew_parser::parse(&source);
                assert!(
                    parsed
                        .errors
                        .iter()
                        .any(|error| error.severity == hew_parser::Severity::Error),
                    "missing expression was silently discarded: {source:?}"
                );
            }
        }
    }
}

#[test]
fn malformed_macro_interpolation_keeps_nested_diagnostics() {
    for hole in ["[", "(", ")", "]", "{", "([)]"] {
        // A failure in the interpolation's token-tree parser must not turn
        // the whole invocation into a silently discarded, parse-clean item.
        for suffix in ["", ")", "); fn main() {}"] {
            let source = format!("c!(f\"{{{hole}}}\"{suffix}");
            let parsed = hew_parser::parse(&source);
            assert!(
                parsed
                    .errors
                    .iter()
                    .any(|e| e.severity == hew_parser::Severity::Error),
                "invalid macro interpolation was accepted: {source:?}"
            );
        }
    }
}

/// `=~` was removed: regex matching goes through `Pattern.is_match`
/// or a match arm with a regex literal pattern.  The parser emits
/// `E_REGEX_OP_REMOVED` with a hint pointing at the match-arm form.
#[test]
fn removed_regex_match_op_is_rejected() {
    let source = r#"fn main() { let x = "hi" =~ re"a"; }"#;
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "expected `=~` to be rejected, got clean parse"
    );
    assert!(
        result
            .errors
            .iter()
            .any(|e| e.message.contains("E_REGEX_OP_REMOVED")),
        "expected E_REGEX_OP_REMOVED in errors, got: {:?}",
        result.errors
    );
}

/// Companion to `removed_regex_match_op_is_rejected`: `!~` is also gone.
#[test]
fn removed_regex_not_match_op_is_rejected() {
    let source = r#"fn main() { let x = "hi" !~ re"a"; }"#;
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "expected `!~` to be rejected, got clean parse"
    );
    assert!(
        result
            .errors
            .iter()
            .any(|e| e.message.contains("E_REGEX_OP_REMOVED")),
        "expected E_REGEX_OP_REMOVED in errors, got: {:?}",
        result.errors
    );
}

#[test]
fn pure_fn_modifier_is_rejected() {
    let source = r"pure fn foo() -> i64 { return 1; }";
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "expected `pure fn` to be rejected, got clean parse"
    );
}

#[test]
fn normal_fn_still_parses() {
    let source = r"fn foo() -> i64 { return 1; }";
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "expected normal `fn` to parse cleanly, got {:?}",
        result.errors
    );
}

/// Accept side of §3.3: the supported replacement (`Pattern.is_match`) parses
/// cleanly. Pairs with the reject tests above so the removal is exercised
/// from both directions.
#[test]
fn pattern_is_match_method_call_parses() {
    let source = r#"fn main() { let p = re"a"; let x = p.is_match("hi"); p.free(); }"#;
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "expected clean parse of `.is_match()`, got errors: {:?}",
        result.errors
    );
}

/// `Pattern.matches` (the non-boolean iterator form) also parses cleanly.
/// Ensures both replacement methods are accepted by the parser.
#[test]
fn pattern_matches_method_call_parses() {
    let source = r#"fn main() { let p = re"a+"; let ms = p.matches("aab"); p.free(); }"#;
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "expected clean parse of `.matches()`, got errors: {:?}",
        result.errors
    );
}

#[test]
fn missing_param_type_reports_error() {
    let source = r"
        fn demo(a) {}
    ";
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "expected missing type error, got {:?}",
        result.errors
    );
}

#[test]
fn invalid_pub_scope_reports_error() {
    // `pub(package)` and `pub(super)` were removed in favour of standalone
    // `package` and `pub` keywords.  `pub(anything)` no longer has special
    // meaning — `pub` parses as a visibility modifier and the trailing `(...)`
    // is treated as a call expression on the following token, which produces
    // a parse error because a call expression is not a valid item.
    let source = r"
        pub(invalid) fn demo() {}
    ";
    let result = hew_parser::parse(source);
    // The parser must produce at least one error; the exact message may vary
    // because `pub` is consumed as a visibility modifier and the parenthesised
    // suffix is parsed as a statement, not a qualifier.
    assert!(
        !result.errors.is_empty(),
        "pub(invalid) should not parse as a valid item, got no errors",
    );
}

#[test]
fn invalid_char_escape_reports_error() {
    let source = r"
        fn demo() { let c = '\q'; }
    ";
    let result = hew_parser::parse(source);
    assert!(
        result
            .errors
            .iter()
            .any(|err| err.kind == hew_parser::ParseDiagnosticKind::InvalidLiteral),
        "expected invalid escape error, got {:?}",
        result.errors
    );
}

#[test]
fn invalid_enum_decl_reports_error() {
    let source = r"
        enum {}
    ";
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "expected identifier error, got {:?}",
        result.errors
    );
}

#[test]
fn positional_after_named_arg_is_skipped() {
    let source = r"
        fn demo() { foo(a: 1, 2); }
    ";
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "expected positional-after-named error, got {:?}",
        result.errors
    );
    let item = &result.program.items[0].0;
    let args = match item {
        Item::Function(f) => match &f.body.stmts[0].0 {
            Stmt::Expression(expr) => match &expr.0 {
                Expr::Call { args, .. } => args,
                _ => panic!("expected call expression"),
            },
            _ => panic!("expected expression statement"),
        },
        _ => panic!("expected function item"),
    };
    assert_eq!(args.len(), 1, "expected only named args, got {args:?}");
    match &args[0] {
        CallArg::Named { name, .. } => {
            assert_eq!(name.0, Ident::new("a"));
            assert_eq!(&source[name.1.clone()], "a");
        }
        CallArg::Positional(_) => panic!("expected named argument"),
    }
}

/// The `<-` send operator was removed. The lexer has no `LeftArrow` token,
/// so the character sequence is tokenized as `<`
/// followed by `-`. The parser detects adjacent `<` + `-` spans and emits
/// `E_OPERATOR_REMOVED` instead of silently accepting a less-than comparison.
#[test]
fn left_arrow_operator_is_rejected() {
    let source = "fn main() {\n    let w = 1;\n    w <- 42;\n}\n";
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "expected `<-` to be rejected with E_OPERATOR_REMOVED, got clean parse"
    );
    assert!(
        result
            .errors
            .iter()
            .any(|e| e.message.contains("E_OPERATOR_REMOVED")),
        "expected E_OPERATOR_REMOVED in error messages, got: {:?}",
        result.errors
    );
}

/// After emitting `E_OPERATOR_REMOVED` the parser must skip to the statement
/// boundary so that RHS tokens do not produce additional cascading errors.
/// Exactly one error (the `E_OPERATOR_REMOVED` diagnostic) is the target;
/// no follow-on "unexpected token" errors should appear.
#[test]
fn left_arrow_cascade_is_suppressed() {
    // A simple `target <- msg;` statement — after the diagnostic the parser
    // should skip `msg` and `;` without emitting further errors.
    let source = "fn main() {\n    let w = 1;\n    w <- 42;\n}\n";
    let result = hew_parser::parse(source);
    let removed_count = result
        .errors
        .iter()
        .filter(|e| e.message.contains("E_OPERATOR_REMOVED"))
        .count();
    assert_eq!(
        removed_count, 1,
        "expected exactly one E_OPERATOR_REMOVED diagnostic, got: {:?}",
        result.errors
    );
    let total_errors: usize = result
        .errors
        .iter()
        .filter(|e| matches!(e.severity, hew_parser::Severity::Error))
        .count();
    assert_eq!(
        total_errors, 1,
        "expected no cascade errors after E_OPERATOR_REMOVED, got {} total errors: {:?}",
        total_errors, result.errors
    );
}

/// The legacy `spawn (params) => body` lambda-actor syntax was removed.
/// The parser emits `E_SPAWN_LAMBDA_SYNTAX_REMOVED` with a fixit pointing
/// at `actor |params| { body }`.
#[test]
fn legacy_spawn_lambda_syntax_is_rejected() {
    let source = "fn main() {\n    let w = spawn (x: int) => { println(x); };\n    w(1);\n}\n";
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "expected legacy spawn-lambda syntax to be rejected, got clean parse"
    );
    assert!(
        result
            .errors
            .iter()
            .any(|e| e.message.contains("E_SPAWN_LAMBDA_SYNTAX_REMOVED")),
        "expected E_SPAWN_LAMBDA_SYNTAX_REMOVED in error messages, got: {:?}",
        result.errors
    );
}

/// Accept side: `actor |params| { body }` is the new lambda-actor syntax.
#[test]
fn actor_lambda_syntax_parses_cleanly() {
    let source =
        "fn main() {\n    let w = actor |x: int| {\n        println(x);\n    };\n    w(42);\n}\n";
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "expected `actor |params| {{ body }}` to parse cleanly, got: {:?}",
        result.errors
    );
}

// ── `<-` adjacency rule: which forms trigger E_OPERATOR_REMOVED ───────────
//
// The detector fires when `<` and `-` are adjacent at the byte level (no
// whitespace between them).  This precisely matches the legacy `<-` operator
// while leaving `x < -y` (space between `<` and `-`) unaffected.
//
// Form matrix (source text → expected behaviour):
//   x<-y    (tight, no spaces)   → E_OPERATOR_REMOVED
//   x <- y  (send with spaces)   → E_OPERATOR_REMOVED
//   x <-y   (space before only)  → E_OPERATOR_REMOVED
//   x< -y   (space after only)   → parses as comparison x < (-y)
//   x < -y  (full spaces)        → parses as comparison x < (-y)

fn has_removed_operator_error(source: &str) -> bool {
    hew_parser::parse(source)
        .errors
        .iter()
        .any(|e| e.message.contains("E_OPERATOR_REMOVED"))
}

fn parses_without_operator_removed_error(source: &str) -> bool {
    !has_removed_operator_error(source)
}

/// Form 1: `x<-y` (no surrounding spaces) must trigger `E_OPERATOR_REMOVED`.
#[test]
fn tight_left_arrow_triggers_removed_operator() {
    // The `<` and `-` tokens are byte-adjacent; this is the legacy send form.
    let source = "fn f(x: int, y: int) { x<-y; }";
    assert!(
        has_removed_operator_error(source),
        "expected E_OPERATOR_REMOVED for `x<-y`, got clean parse"
    );
}

/// Form 2: `x <- y` (space before `<`, no space between `<` and `-`) must trigger.
#[test]
fn send_with_surrounding_spaces_triggers_removed_operator() {
    let source = "fn f(x: int, y: int) { x <- y; }";
    assert!(
        has_removed_operator_error(source),
        "expected E_OPERATOR_REMOVED for `x <- y`, got clean parse"
    );
}

/// Form 3: `x <-y` (space before `<`, no space between `<` and `-`) must trigger.
#[test]
fn send_with_space_before_triggers_removed_operator() {
    let source = "fn f(x: int, y: int) { x <-y; }";
    assert!(
        has_removed_operator_error(source),
        "expected E_OPERATOR_REMOVED for `x <-y`, got clean parse"
    );
}

/// Form 4: `x< -y` (no space before `<`, space between `<` and `-`) must NOT trigger.
/// This is comparison (`x` less-than negative `y`).
#[test]
fn comparison_space_after_lt_parses_normally() {
    // Space between `<` and `-` means they are not byte-adjacent; the parser
    // treats this as `x < (-y)` (less-than applied to negation).
    let source = "fn f(x: int, y: int) -> bool { x< -y }";
    assert!(
        parses_without_operator_removed_error(source),
        "expected `x< -y` to parse as comparison, but got E_OPERATOR_REMOVED"
    );
}

/// Form 5: `x < -y` (spaces on both sides) must NOT trigger `E_OPERATOR_REMOVED`.
#[test]
fn comparison_full_spaces_parses_normally() {
    let source = "fn f(x: int, y: int) -> bool { x < -y }";
    assert!(
        parses_without_operator_removed_error(source),
        "expected `x < -y` to parse as comparison, but got E_OPERATOR_REMOVED"
    );
}

/// `Point { x, .. }` (a struct rest-pattern) is not supported: the parser
/// must report an error for the `..` rather than panic.
#[test]
fn struct_rest_pattern_does_not_panic() {
    let source = r"type Point {
    x: i64;
    y: i64;
}

fn main() -> i64 {
    let p = Point { x: 3, y: 4 };
    match p {
        Point { x, .. } => x,
    }
}
";
    let result = hew_parser::parse(source);
    assert!(
        result.errors.is_empty(),
        "record rest pattern should parse cleanly: {:?}",
        result.errors
    );
    let Item::Function(function) = &result.program.items[1].0 else {
        panic!("expected main function");
    };
    let Some((Expr::Match { arms, .. }, _)) = function.body.trailing_expr.as_deref() else {
        panic!("expected trailing match expression");
    };
    let Pattern::NominalPath {
        payload: Some(hew_parser::ast::NominalPatternPayload::Record { fields, rest }),
        ..
    } = &arms[0].pattern.0
    else {
        panic!("expected struct pattern");
    };
    assert_eq!(fields.len(), 1);
    assert!(rest.is_some());
}

// `ask` is an identifier, so `ask foo()` has two adjacent expressions and
// the parser reports an unexpected token after `ask`.
#[test]
fn ask_prefix_call_form_rejects() {
    let source = r"fn f() { let x = ask foo(); }";
    let result = hew_parser::parse(source);
    assert!(
        !result.errors.is_empty(),
        "`ask foo()` should not parse as a valid expression"
    );
}

/// Unclosed blocks past the nesting limit report the limit once and the end
/// of input once, not once per open block.
#[test]
fn unclosed_deep_nesting_reports_each_failure_once() {
    let source = format!("fn main() {}\n", "{".repeat(400));
    // The compiler parses on a large stack; so does this test.
    let errors = std::thread::Builder::new()
        .stack_size(64 * 1024 * 1024)
        .spawn(move || hew_parser::parse(&source).errors)
        .unwrap()
        .join()
        .unwrap();
    assert!(!errors.is_empty());
    assert!(errors.len() <= 3, "{} errors: {errors:?}", errors.len());
}

/// A run of characters the lexer rejects is one diagnostic covering the run.
#[test]
fn a_run_of_rejected_characters_is_one_error() {
    let source = "fn main() {}\n\u{1}\u{2}\u{3}\u{4}\n";
    let errors = hew_parser::parse(source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].span, 13..17);
}

/// A run of stray closing braces after an item is one error.
#[test]
fn a_run_of_stray_closers_is_one_error() {
    let source = format!("fn main() {{}}{}\n", "}".repeat(300));
    let errors = hew_parser::parse(&source).errors;
    assert_eq!(errors.len(), 1, "{errors:?}");
}

/// A run of one stray token in a block or an argument list (`;;;`, `,,,`)
/// is one error, not one or two per token.
#[test]
fn a_run_of_stray_tokens_in_a_block_is_one_error() {
    for source in [
        format!("fn main() {{ {} }}\n", ";".repeat(300)),
        format!("fn main() {{ f({}) }}\n", ",".repeat(300)),
    ] {
        let errors = hew_parser::parse(&source).errors;
        assert!(!errors.is_empty());
        assert!(errors.len() <= 3, "{} errors: {errors:?}", errors.len());
    }
}

/// Recovery from a failed expression consumes only the `}` it failed at, so
/// the following members report no cascade.
#[test]
fn recovery_keeps_the_closing_brace_of_the_block() {
    let source = "actor A {\n    receive fn go() {\n        1 + -\n    }}\n    receive fn stop() {}\n}\nfn bad( {}\n";
    let failed_at = source.find("}}").unwrap();
    let bad_at = source.find("fn bad").unwrap();
    let errors = hew_parser::parse(source).errors;
    assert!(
        errors.iter().any(|e| e.span.start == failed_at),
        "{errors:?}"
    );
    assert!(
        errors
            .iter()
            .all(|e| e.span.start == failed_at || e.span.start >= bad_at),
        "{errors:?}"
    );
}

#[test]
fn malformed_let_statement_reports_a_single_error_and_recovers() {
    let single = "fn main() { let x = 1 + ); }";
    let parsed = hew_parser::parse(single);
    assert_eq!(
        parsed.errors.len(),
        1,
        "expected a single error on malformed let statement, got: {:?}",
        parsed.errors
    );

    let followed = "fn main() {\n    let x = 1 + )\n    let y = 2;\n}\n";
    let parsed = hew_parser::parse(followed);
    assert_eq!(
        parsed.errors.len(),
        1,
        "expected recovery at following `let` without cascade, got: {:?}",
        parsed.errors
    );
    let Item::Function(func) = &parsed.program.items[0].0 else {
        panic!("expected function");
    };
    assert_eq!(func.body.stmts.len(), 1);
}

#[test]
fn statement_and_expression_spans_exclude_trailing_whitespace() {
    let source = "fn main() {\n    let unused = 42;\n    let sum = 1 + 2 ;\n}\n";
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let Item::Function(func) = &parsed.program.items[0].0 else {
        panic!("expected function");
    };
    let (_, first_span) = &func.body.stmts[0];
    assert_eq!(&source[first_span.clone()], "let unused = 42;");

    let (Stmt::Let { pattern, value, .. }, second_span) = &func.body.stmts[1] else {
        panic!("expected second let");
    };
    assert_eq!(&source[pattern.1.clone()], "sum");
    assert_eq!(&source[value.as_ref().unwrap().1.clone()], "1 + 2");
    assert_eq!(&source[second_span.clone()], "let sum = 1 + 2 ;");
}

/// A call still being written is one report, and the declarations around it
/// stay in the tree with the call in its body.
#[test]
fn an_unfinished_expr_keeps_the_declarations_around_it() {
    for (statement, reports) in [
        ("tidy(", 1),
        ("tidy(1, ", 1),
        ("tidy(name: ", 1),
        ("tidy(1, count: 2", 1),
        ("tidy(1;", 1),
        ("let held = tidy(", 1),
        ("return tidy(", 1),
        ("held = tidy(", 1),
        ("held.push(tidy(", 1),
        ("let held = [1, tidy(", 1),
        ("let held = (tidy(2) + tidy(", 1),
        ("tidy<i64>(", 1),
        ("if held { tidy( }", 1),
        ("tidy(\n        let next = 1;", 1),
        ("let held = tidy(1,\n        var next = 1;", 1),
        ("tidy(1 + ", 1),
    ] {
        let source = format!(
            "fn before() {{}}
actor Svc {{
    var held: i64 = 0;
    receive fn go() {{
        {statement}
    }}
    fn tidy(name: i64, count: i64) -> i64 {{ name + count }}
}}
fn after() {{}}
"
        );
        let parsed = hew_parser::parse(&source);
        assert_eq!(
            parsed.errors.len(),
            reports,
            "{statement}: {:?}",
            parsed.errors
        );
        let [Item::Function(before), Item::Actor(actor), Item::Function(after)] = &parsed
            .program
            .items
            .iter()
            .map(|(item, _)| item)
            .collect::<Vec<_>>()[..]
        else {
            panic!("{statement}: {:?}", parsed.program.items);
        };
        assert_eq!(
            (before.name, after.name),
            (Ident::new("before"), Ident::new("after"))
        );
        assert_eq!(
            (actor.methods.len(), actor.receive_fns.len()),
            (1, 1),
            "{statement}"
        );
        let body = format!("{:?}", actor.receive_fns[0].body);
        assert!(body.contains("tidy"), "{statement}: {body}");
    }
}

#[test]
fn a_call_the_input_ends_in_keeps_its_open_bodies() {
    for (source, kind) in [
        ("fn go() { tidy(", "Function"),
        ("fn go() { if held { let x = tidy(1, ", "Function"),
        ("actor Svc { fn tidy() {} receive fn go() { tidy(", "Actor"),
        ("impl Svc { fn go(self) { self.tidy(", "Impl"),
        ("trait Svc { fn go(self) { self.tidy(", "Trait"),
    ] {
        let parsed = hew_parser::parse(source);
        assert_eq!(parsed.errors.len(), 1, "{source}: {:?}", parsed.errors);
        let items = format!("{:?}", parsed.program.items);
        assert!(items.starts_with(&format!("[({kind}")), "{source}: {items}");
        assert!(items.contains("tidy"), "{source}: {items}");
    }
}

/// An unfinished call waives the end of its own statement alone.
#[test]
fn an_unfinished_expr_does_not_excuse_a_later_statement() {
    let source = "fn go() {\n    tidy(\n    let a = 1\n    let b = 2;\n}\nfn after() {}\n";
    let parsed = hew_parser::parse(source);
    assert_eq!(parsed.errors.len(), 2, "{:?}", parsed.errors);
    assert_eq!(parsed.errors[1].message, "missing `;`");
}

/// `value.` with no member yet is one report, and what follows still parses.
#[test]
fn a_member_access_still_being_typed_keeps_its_receiver() {
    for statement in [
        "held.\n        let next = 1;",
        "held.\n        return;",
        "held.\n        while next { }",
        "held.;",
        "held.",
        "let next = held.\n        let last = 1;",
        "tidy(held.);",
        "tidy(held., 1);",
        "held.first.\n        for x in held { }",
    ] {
        let source = format!("fn go() {{\n        {statement}\n}}\nfn after() {{}}\n");
        let parsed = hew_parser::parse(&source);
        let [error] = parsed.errors.as_slice() else {
            panic!("{statement}: {:?}", parsed.errors);
        };
        assert_eq!(error.message, "expected a field or method name after `.`");
        let [(Item::Function(go), _), (Item::Function(_), _)] = parsed.program.items.as_slice()
        else {
            panic!("{statement}: {:?}", parsed.program.items);
        };
        assert!(format!("{:?}", go.body).contains("held"), "{statement}");
    }

    let parsed = hew_parser::parse("fn go() { held.let; }");
    assert!(parsed.errors[0].message.contains("reserved word"));
}

/// An operator that still waits for its right operand, or a `.` for a variant,
/// is one report. The statement keeps its name and its left operand.
#[test]
fn an_operator_still_waiting_for_its_operand_keeps_the_left_one() {
    for (statement, message) in [
        ("let next = held + ;", "expected expression, found `;`"),
        (
            "let next = held +\n        let last = 1;",
            "expected expression, found `let`",
        ),
        (
            "let next = tidy(held == .);",
            "expected a variant name after `.`",
        ),
        (
            "let next = held.get(.);",
            "expected a variant name after `.`",
        ),
        ("let next = held == .;", "expected a variant name after `.`"),
        (
            "let next = held == .\n        tidy(1);",
            "expected a variant name after `.`",
        ),
        (
            "if held == . { let next = 1; }",
            "expected a variant name after `.`",
        ),
        (
            "if held == .\n        let next = 1;",
            "expected a variant name after `.`",
        ),
        (
            "while held.\n        let next = 1;",
            "expected a field or method name after `.`",
        ),
        (
            "let next = 1 < 2 && held != .;",
            "expected a variant name after `.`",
        ),
    ] {
        let source = format!("fn go() {{\n        {statement}\n}}\nfn after() {{}}\n");
        let parsed = hew_parser::parse(&source);
        let [error] = parsed.errors.as_slice() else {
            panic!("{statement}: {:?}", parsed.errors);
        };
        assert_eq!(error.message, message, "{statement}");
        let [(Item::Function(go), _), (Item::Function(_), _)] = parsed.program.items.as_slice()
        else {
            panic!("{statement}: {:?}", parsed.program.items);
        };
        let body = format!("{:?}", go.body);
        assert!(
            body.contains("held") && body.contains("next"),
            "{statement}: {body}"
        );
    }
}
