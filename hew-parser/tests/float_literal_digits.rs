//! The digits on each side of a float's point take `_` after their first
//! digit, as an integer literal's do. A `_` directly after the point starts a
//! field name, and the exponent's digits take no `_`.

use hew_parser::ast::{Expr, Ident, Item, Literal, Stmt};
use hew_parser::parse;

fn initializer(src: &str) -> Result<Expr, usize> {
    let result = parse(&format!("fn main() {{\n    let x = {src};\n}}\n"));
    if !result.errors.is_empty() {
        return Err(result.errors.len());
    }
    let Item::Function(function) = &result.program.items[0].0 else {
        panic!("expected a function item");
    };
    let Stmt::Let {
        value: Some(value), ..
    } = &function.body.stmts[0].0
    else {
        panic!("expected a let statement with an initializer");
    };
    Ok(value.0.clone())
}

#[test]
fn underscores_follow_the_first_digit_on_each_side_of_the_point() {
    for (src, expected) in [
        ("1_.5", 1.5),
        ("1.5_", 1.5),
        ("1.0__5", 1.05),
        ("1_000.000_5", 1000.0005),
        ("2.5_e-2", 0.025),
    ] {
        let value = initializer(src);
        assert!(
            matches!(&value, Ok(Expr::Literal(Literal::Float(float)))
                if float.to_bits() == f64::to_bits(expected)),
            "{src}: {value:?}"
        );
    }
}

#[test]
fn underscore_after_the_point_names_a_field() {
    let value = initializer("1._5");
    let Ok(Expr::FieldAccess { object, field }) = &value else {
        panic!("expected a field access: {value:?}");
    };
    assert_eq!(field.0, Ident::new("_5"));
    assert!(
        matches!(&object.0, Expr::Literal(Literal::Integer { value: 1, .. })),
        "{object:?}"
    );
}

#[test]
fn exponent_digits_take_no_underscore() {
    for src in ["1.5e1_0", "1.5e_1"] {
        assert_eq!(initializer(src).err(), Some(1), "{src} is one error");
    }
}
