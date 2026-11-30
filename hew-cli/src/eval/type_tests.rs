use std::collections::HashMap;

use super::repl::{find_type_query_expr_type, CliEvalError, ReplSession};
use super::session::Session;

fn type_of(session: &mut ReplSession, expr: &str) -> String {
    session.eval(&format!(":type {expr}"), "<repl>").unwrap()
}

#[test]
fn eval_type_command_preserves_numeric_int_identity() {
    assert_eq!(type_of(&mut ReplSession::new(), "42"), "i64\n");
}

#[test]
fn eval_type_command_uses_session_item() {
    let mut session = ReplSession::new();
    session.add_item_for_test("fn give_int() -> i64 { 42 }");

    assert_eq!(type_of(&mut session, "give_int()"), "i64\n");
}

#[test]
fn eval_type_command_fails_closed_when_no_type_info_exists() {
    let session = Session::new();
    let source = session.build_type_query("42");
    let empty_expr_types = HashMap::new();

    assert!(find_type_query_expr_type(&source, &empty_expr_types).is_none());
}

#[test]
fn eval_type_command_reports_type_errors_not_unknown() {
    let mut session = ReplSession::new();

    assert!(matches!(
        session.eval(":type missing_name_for_type_query", "<repl>"),
        Err(CliEvalError::DiagnosticsRendered)
    ));
}

#[test]
fn eval_type_command_infers_trailing_expression_of_block_body() {
    let mut session = ReplSession::new();

    assert_eq!(type_of(&mut session, "let x = [1, 2]; x.len()"), "i64\n");
    assert_eq!(type_of(&mut session, "let x = 1; println(x)"), "()\n");
}

#[test]
fn eval_generator_expression_displays_yield_and_return_types() {
    let mut session = ReplSession::new();

    assert_eq!(
        session.eval("gen { yield 1; yield 2; }", "<repl>").unwrap(),
        "<generator yielding i64, returning ()>\n"
    );
}

#[test]
fn eval_string_generator_expression_displays_yield_type() {
    let mut session = ReplSession::new();

    assert_eq!(
        session.eval(r#"gen { yield "x"; }"#, "<repl>").unwrap(),
        "<generator yielding string, returning ()>\n"
    );
}
