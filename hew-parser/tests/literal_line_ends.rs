//! A carriage return inside a literal body is part of the literal's value:
//! a literal that spans a CR LF line end holds both characters.

use hew_parser::ast::{Expr, Item, Literal, Stmt};
use hew_parser::parse;

fn let_initializer(src: &str) -> Expr {
    let result = parse(src);
    assert!(
        result.errors.is_empty(),
        "unexpected parse errors: {:?}",
        result.errors
    );
    let Item::Function(function) = &result.program.items[0].0 else {
        panic!("expected a function item");
    };
    let Stmt::Let {
        value: Some(value), ..
    } = &function.body.stmts[0].0
    else {
        panic!("expected a let statement with an initializer");
    };
    value.0.clone()
}

#[test]
fn string_body_keeps_the_carriage_return_of_a_crlf_line_end() {
    let value = let_initializer("fn main() {\r\n    let s = \"a\r\nb\";\r\n}\r\n");
    assert!(
        matches!(&value, Expr::Literal(Literal::String(text)) if text == "a\r\nb"),
        "{value:?}"
    );
}

#[test]
fn raw_string_body_keeps_the_carriage_return_of_a_crlf_line_end() {
    let value = let_initializer("fn main() {\r\n    let s = r\"a\r\nb\";\r\n}\r\n");
    assert!(
        matches!(&value, Expr::Literal(Literal::String(text)) if text == "a\r\nb"),
        "{value:?}"
    );
}
