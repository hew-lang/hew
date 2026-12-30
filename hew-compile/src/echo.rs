//! How an interactive host shows the value of an expression.

use std::ops::Range;

use hew_parser::ast::Item;
use hew_types::{Ty, TypeCheckOutput};

use crate::{FrontendDiagnostic, FrontendDiagnosticKind};

/// The rendering chosen for one evaluated expression.
///
/// A host starts with [`Echo::Display`]. When the checker refuses the
/// generated rendering, [`Echo::next`] picks the next one for that type.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub enum Echo {
    /// The type's own `Display` text.
    #[default]
    Display,
    /// The structural `{:?}` rendering of records, enums and collections.
    Debug,
    /// The type's name, for values with no text such as actors and closures.
    Type(String),
    /// Nothing: the expression produces no value.
    Silent,
    /// Nothing, whatever the value is: a host that only wants its type.
    Discard,
}

/// Generated source around an expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EchoWrapper {
    pub before: String,
    pub after: String,
    /// Whether the expression itself runs between the two parts. Showing a
    /// variable reads it in place, so looking at a value never consumes it.
    pub evaluates: bool,
}

impl Echo {
    /// The rendering to try after the checker refused this one for a value of
    /// type `ty`; `None` when the refusal is the author's to fix.
    #[must_use]
    pub fn next(&self, ty: &Ty) -> Option<Self> {
        if *self == Self::Discard {
            return None;
        }
        if matches!(ty, Ty::Unit | Ty::Never) {
            return (*self != Self::Silent).then_some(Self::Silent);
        }
        match self {
            Self::Display => Some(Self::Debug),
            Self::Debug => Some(Self::Type(ty.user_facing().to_string())),
            Self::Type(_) | Self::Silent | Self::Discard => None,
        }
    }

    /// The source to generate around `expression`.
    #[must_use]
    pub fn wrap(&self, expression: &str) -> EchoWrapper {
        let expression = expression.trim();
        let place = is_place(expression);
        // Statements before a final value need a block of their own.
        let (open, close) = if is_block_body(expression) {
            ("{ ", " }")
        } else {
            ("", "")
        };
        let evaluated = |before: &str, after: &str| EchoWrapper {
            before: format!("{before}{open}"),
            after: format!("{close}{after}"),
            evaluates: true,
        };
        let shown = |statement: String| EchoWrapper {
            before: statement,
            after: String::new(),
            evaluates: false,
        };
        match self {
            Self::Display => evaluated("println(", ");"),
            Self::Debug if place => shown(format!("println(f\"{{{expression}:?}}\");")),
            Self::Debug => evaluated("{ let __hew_echo = ", "; println(f\"{__hew_echo:?}\"); }"),
            Self::Type(name) => {
                let name = name.replace('\\', "\\\\").replace('"', "\\\"");
                let note = format!("println(\"<{name}>\");");
                if place {
                    shown(note)
                } else {
                    evaluated("{ let _ = ", &format!("; {note} }}"))
                }
            }
            // A block-shaped expression needs no terminator, and the parser
            // warns about one.
            Self::Silent if !open.is_empty() || expression.ends_with('}') => evaluated("", ""),
            Self::Silent => evaluated("", ";"),
            Self::Discard => evaluated("let _ = ", ";"),
        }
    }
}

/// Whether `input` is statements followed by a final value, as in
/// `let x = [1, 2]; x.len()`.
#[must_use]
pub fn is_block_body(input: &str) -> bool {
    let parsed = hew_parser::parse(&format!("fn main() {{\n{input}\n}}\n"));
    if !parsed.errors.is_empty() || parsed.program.items.len() != 1 {
        return false;
    }
    let Some((Item::Function(function), _)) = parsed.program.items.first() else {
        return false;
    };
    !function.body.stmts.is_empty() && function.body.trailing_expr.is_some()
}

/// The type of the outermost root-file expression within `span`. In a block
/// body that is the final expression, the one its value comes from.
#[must_use]
pub fn type_within(checked: &TypeCheckOutput, span: &Range<usize>) -> Option<Ty> {
    checked
        .expr_types
        .iter()
        .filter(|(key, _)| key.module_idx == 0 && key.start >= span.start && key.end <= span.end)
        .max_by_key(|(key, _)| (key.end, key.end - key.start))
        .map(|(_, ty)| ty.clone())
}

/// Whether the checker refused to show a value: an error starting in root-file
/// code that `generated` accepts, or a missing trait in the author's
/// `expression`, which is where printing an uncalled function is reported.
/// If the author wrote that mistake, the next way to show the value repeats it.
pub fn refuses(
    diagnostics: &[FrontendDiagnostic],
    expression: &Range<usize>,
    generated: impl Fn(usize) -> bool,
) -> bool {
    diagnostics.iter().any(|diagnostic| {
        matches!(&diagnostic.kind, FrontendDiagnosticKind::Type(error)
            if error.source_module.is_none()
                && error.severity == hew_types::error::Severity::Error
                && (generated(error.span.start)
                    || error.kind == hew_types::error::TypeErrorKind::BoundsNotSatisfied
                        && expression.contains(&error.span.start)))
    })
}

/// Whether `expression` only names a variable or a field of one.
fn is_place(expression: &str) -> bool {
    let tokens = hew_lexer::lex(expression);
    tokens.len() % 2 == 1
        && tokens.iter().enumerate().all(|(index, (token, _))| {
            if index % 2 == 0 {
                matches!(token, hew_lexer::Token::Identifier(_))
            } else {
                matches!(token, hew_lexer::Token::Dot)
            }
        })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_variable_is_shown_in_place_and_other_expressions_run_once() {
        assert!(!Echo::Debug.wrap("point").evaluates);
        assert!(!Echo::Type("Conn".into()).wrap("self_ref.conn").evaluates);
        for expression in ["spawn Counter", "f()", "point.x()", "1 + 2", "."] {
            assert!(Echo::Debug.wrap(expression).evaluates, "{expression}");
        }
    }

    #[test]
    fn a_block_body_is_wrapped_once() {
        let wrapped = Echo::Display.wrap("let x = 1; x + 2");
        assert_eq!(
            (wrapped.before.as_str(), wrapped.after.as_str()),
            ("println({ ", " });")
        );
        assert!(!is_block_body("{ let x = 1; x + 2 }"));
        assert!(!is_block_body("let x = 1;"));
    }

    #[test]
    fn renderings_end_with_the_type_name_or_silence() {
        let mut echo = Echo::default();
        let mut seen = 0;
        while let Some(next) = echo.next(&Ty::I64) {
            echo = next;
            seen += 1;
        }
        assert_eq!((echo, seen), (Echo::Type("i64".into()), 2));
        assert_eq!(Echo::Display.next(&Ty::Unit), Some(Echo::Silent));
        assert_eq!(Echo::Silent.next(&Ty::Unit), None);
    }
}
