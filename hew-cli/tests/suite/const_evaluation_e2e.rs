//! A constant has the value that the running program computes for the same
//! expression, and is refused when the program would trap.

use crate::support;

use proptest::prelude::*;
use proptest::strategy::ValueTree as _;
use proptest::test_runner::{Config, TestRunner};
use std::collections::BTreeSet;
use std::fmt::Write as _;
use std::process::Command;
use support::{
    assert_success, describe_output, require_codegen, run_hew_in, strip_ansi, tempdir, LINK,
};

const EXPRESSIONS: usize = 400;

const INTEGERS: [(&str, u32, bool); 10] = [
    ("i8", 8, true),
    ("i16", 16, true),
    ("i32", 32, true),
    ("i64", 64, true),
    ("isize", 64, true),
    ("u8", 8, false),
    ("u16", 16, false),
    ("u32", 32, false),
    ("u64", 64, false),
    ("usize", 64, false),
];
const OTHERS: [&str; 5] = ["bool", "f32", "f64", "duration", "string"];

/// One expression, as a constant initializer and as code whose operands the
/// compiler does not know.
#[derive(Debug, Clone)]
struct Expression {
    constant: String,
    running: String,
    /// `None` for an operand that never needs parentheses.
    precedence: Option<u8>,
}

fn integer(ty: &str) -> Option<(u32, bool)> {
    let found = INTEGERS.iter().find(|(name, ..)| *name == ty)?;
    Some((found.1, found.2))
}

fn values(ty: &str) -> Vec<String> {
    let listed: &[&str] = match ty {
        "bool" => &["true", "false"],
        "f32" | "f64" => &[
            "0.0", "-0.0", "1.0", "0.1", "-1.5", "7.5", "1.0e30", "1.0e-40",
        ],
        "duration" => &["0ns", "3ns", "500ms", "-2s", "100h"],
        "string" => &[r#""""#, r#""a""#, r#""b""#],
        _ => {
            let (bits, signed) = integer(ty).unwrap();
            let max = (1i128 << (bits - u32::from(signed))) - 1;
            let min = if signed { -max - 1 } else { 0 };
            return [
                min,
                min + 1,
                min / 2,
                -7,
                -2,
                -1,
                0,
                1,
                2,
                3,
                7,
                8,
                9,
                31,
                32,
                63,
                64,
                max - 1,
                max,
            ]
            .into_iter()
            .filter(|value| (min..=max).contains(value))
            .map(|value| value.to_string())
            .collect();
        }
    };
    listed.iter().map(ToString::to_string).collect()
}

fn name(ty: &str, index: usize) -> String {
    format!("{}_{index}", ty.to_uppercase())
}

/// An operand. Where `named`, no literal stands for it, because the operator
/// around it would not tell a literal its type.
fn operand(ty: &'static str, named: bool) -> BoxedStrategy<Expression> {
    let values = values(ty);
    (0..values.len(), any::<bool>())
        .prop_map(move |(index, literal)| Expression {
            constant: if literal && !named {
                values[index].clone()
            } else {
                name(ty, index)
            },
            running: format!("given_{ty}({})", values[index]),
            precedence: None,
        })
        .boxed()
}

fn binary(
    (left, operator, right): (Expression, &str, Expression),
    precedence: Option<u8>,
) -> Expression {
    let join = |left_text: &str, right_text: &str| {
        // A chain of operators of one precedence needs no parentheses, and the
        // compiler evaluates it by other code than a nested expression.
        let chained = precedence.is_some() && left.precedence == precedence;
        let left_text = match left.precedence {
            Some(_) if !chained => format!("({left_text})"),
            _ => left_text.to_string(),
        };
        let right_text = match right.precedence {
            Some(_) => format!("({right_text})"),
            None => right_text.to_string(),
        };
        format!("{left_text} {operator} {right_text}")
    };
    Expression {
        constant: join(&left.constant, &right.constant),
        running: join(&left.running, &right.running),
        precedence: Some(precedence.unwrap_or(0)),
    }
}

fn operators(
    left: &'static str,
    right: &'static str,
    operators: &'static [&'static str],
    precedence: Option<u8>,
    depth: u32,
    named: bool,
) -> BoxedStrategy<Expression> {
    // Only the chosen operator builds the strategies of its operands.
    Just(())
        .prop_flat_map(move |()| {
            (
                expression(left, depth, named),
                prop::sample::select(operators),
                expression(right, depth, named),
            )
        })
        .prop_map(move |parts| binary(parts, precedence))
        .boxed()
}

fn unary(
    operator: &'static str,
    ty: &'static str,
    depth: u32,
    named: bool,
) -> BoxedStrategy<Expression> {
    Just(())
        .prop_flat_map(move |()| expression(ty, depth, named))
        .prop_map(move |inner| Expression {
            constant: format!("{operator}({})", inner.constant),
            running: format!("{operator}({})", inner.running),
            precedence: None,
        })
        .boxed()
}

fn expression(ty: &'static str, depth: u32, named: bool) -> BoxedStrategy<Expression> {
    if depth == 0 {
        return operand(ty, named);
    }
    let depth = depth - 1;
    let same = |list, precedence| operators(ty, ty, list, precedence, depth, named);
    let mut choices = vec![(1, operand(ty, named))];
    match ty {
        "bool" => {
            choices.push((3, same(&["&&", "||", "&", "|", "^", "==", "!="], None)));
            choices.push((1, unary("!", ty, depth, named)));
            let compared = INTEGERS.iter().map(|(name, ..)| *name).chain(OTHERS);
            for ty in compared.filter(|ty| *ty != "bool") {
                let list = &["<", "<=", ">", ">=", "==", "!="];
                choices.push((1, operators(ty, ty, list, None, depth, true)));
            }
        }
        "f32" | "f64" => {
            choices.push((2, same(&["+", "-"], Some(1))));
            choices.push((2, same(&["*", "/", "%"], Some(2))));
            choices.push((1, unary("-", ty, depth, named)));
        }
        "duration" => {
            choices.push((2, same(&["+", "-"], Some(1))));
            choices.push((1, operators(ty, "i64", &["*", "/"], Some(2), depth, named)));
            choices.push((1, operators("i64", ty, &["*"], Some(2), depth, named)));
            choices.push((1, unary("-", ty, depth, named)));
        }
        "string" => choices.push((2, same(&["+"], Some(1)))),
        _ => {
            const SUMS: &[&str] = &["+", "-", "&+", "&-"];
            const PRODUCTS: &[&str] = &["*", "/", "%", "&*"];
            const SHIFTS: &[&str] = &["<<", ">>"];
            const BITS: &[&str] = &["&", "|", "^"];
            let groups = [
                (SUMS, Some(1)),
                (PRODUCTS, Some(2)),
                (SHIFTS, Some(3)),
                (BITS, None),
            ];
            for (list, precedence) in groups {
                choices.push((3, same(list, precedence)));
            }
            let (bits, signed) = integer(ty).unwrap();
            choices.push((2, unary("~", ty, depth, named)));
            if signed {
                choices.push((1, unary("-", ty, depth, named)));
            }
            // The operands meet at the wider type. An `i64` constant would
            // take the narrower one where its value fits.
            let narrower = INTEGERS.iter().filter(|(other, width, sign)| {
                !other.ends_with("size") && *sign == signed && *width < bits
            });
            if !matches!(ty, "i64" | "isize" | "usize") {
                for (other, ..) in narrower {
                    for (list, precedence) in groups {
                        choices.push((1, operators(other, ty, list, precedence, depth, true)));
                        choices.push((1, operators(ty, other, list, precedence, depth, true)));
                    }
                }
            }
        }
    }
    proptest::strategy::Union::new_weighted(choices).boxed()
}

/// The constants that `hew check` refuses. It stops after a number of errors,
/// so the rest is checked again without them.
fn refused(dir: &std::path::Path, declarations: &str, constants: &[String]) -> BTreeSet<usize> {
    let before = declarations.lines().count();
    let mut refused = BTreeSet::new();
    loop {
        let left: Vec<_> = (0..constants.len())
            .filter(|index| !refused.contains(index))
            .collect();
        let mut source = declarations.to_string();
        for index in &left {
            source.push_str(&constants[*index]);
        }
        source.push_str("fn main() {}\n");
        std::fs::write(dir.join("constants.hew"), source).unwrap();
        let output = run_hew_in(dir, &["check", "constants.hew"]);
        if output.status.success() {
            return refused;
        }
        let text = describe_output(&output);
        let found = refused.len();
        for line in strip_ansi(&text).lines() {
            let Some((_, error)) = line.split_once("constants.hew:") else {
                continue;
            };
            if !error.contains("error[") {
                continue;
            }
            assert!(error.contains("error[E_CONST_INITIALIZER]"), "{text}");
            let number: usize = error.split(':').next().unwrap().parse().unwrap();
            refused.insert(left[number - 1 - before]);
        }
        assert!(refused.len() > found, "{text}");
    }
}

#[test]
fn a_constant_has_the_value_that_the_program_computes() {
    require_codegen();
    let types = INTEGERS.iter().map(|(name, ..)| *name).chain(OTHERS);
    let mut declarations = String::new();
    let mut given = String::new();
    for ty in types.clone() {
        for (index, value) in values(ty).iter().enumerate() {
            let _ = writeln!(declarations, "const {}: {ty} = {value};", name(ty, index));
        }
        let _ = writeln!(given, "fn given_{ty}(value: {ty}) -> {ty} {{ value }}");
    }

    let any = prop::sample::select(types.collect::<Vec<_>>())
        .prop_flat_map(|ty| (Just(ty), expression(ty, 3, false)));
    let mut runner = TestRunner::new(Config::default());
    let expressions: Vec<_> = (0..EXPRESSIONS)
        .map(|_| any.new_tree(&mut runner).unwrap().current())
        .collect();
    let constants: Vec<_> = expressions
        .iter()
        .enumerate()
        .map(|(index, (ty, text))| format!("const C{index}: {ty} = {};\n", text.constant))
        .collect();

    let dir = tempdir();
    let refused = refused(dir.path(), &declarations, &constants);
    let mut source = format!("import std.os;\n{declarations}{given}");
    let mut main = String::new();
    for (index, (ty, text)) in expressions.iter().enumerate() {
        let _ = writeln!(source, "fn f{index}() -> {ty} {{ {} }}", text.running);
        let constant = if refused.contains(&index) {
            String::new()
        } else {
            source.push_str(&constants[index]);
            format!("{{C{index}}}")
        };
        let _ = writeln!(
            main,
            r#"    if chosen == "{index}" {{ println(f"{constant}|{{f{index}()}}"); }}"#
        );
    }
    let _ = writeln!(
        source,
        "fn main() {{\n    let chosen = os.args()[1];\n{main}}}"
    );
    std::fs::write(dir.path().join("running.hew"), source).unwrap();
    let program = format!("running{}", std::env::consts::EXE_SUFFIX);
    let output = run_hew_in(dir.path(), &["build", LINK, "running.hew", "-o", &program]);
    assert_success(&output, "build the running expressions");

    let mut wrong = Vec::new();
    for (index, (ty, text)) in expressions.iter().enumerate() {
        let mut command = Command::new(dir.path().join(&program));
        let output = command.arg(index.to_string()).output().unwrap();
        let printed = String::from_utf8_lossy(&output.stdout);
        let agrees = match printed.trim_end_matches('\n').split_once('|') {
            Some((constant, running)) => !refused.contains(&index) && constant == running,
            None => refused.contains(&index) && !output.status.success(),
        };
        if !agrees {
            let refused = refused.contains(&index);
            wrong.push(format!(
                "{ty}: {}\n  refused as a constant: {refused}\n  constant|running: {}{}",
                text.constant,
                printed.trim_end(),
                String::from_utf8_lossy(&output.stderr)
                    .lines()
                    .next()
                    .unwrap_or("")
            ));
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
    // Both answers must be common, or the comparison shows little.
    let share = EXPRESSIONS / 10;
    assert!(
        (share..EXPRESSIONS - share).contains(&refused.len()),
        "{}",
        refused.len()
    );
}
