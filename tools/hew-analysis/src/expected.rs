//! What the source around the cursor lets a completion be: a type, or a
//! variant of the enum that is expected there.

use hew_lexer::Token;
use hew_parser::ast::{FnDecl, Item};
use hew_parser::ParseResult;
use hew_types::{BuiltinType, Ty, TypeCheckOutput};

use crate::completions::{
    enum_variants, plain_item, record_literal, trailing_identifier, type_head_at,
};
use crate::method_lookup::{find_receiver, lookup_type_def_for_receiver};
use crate::{CompletionItem, CompletionKind};

/// Whether a type is written at `offset`: after `->`, or after the `:` of a
/// binding, a parameter or a declared field.
pub(crate) fn expects_type(source: &str, offset: usize) -> bool {
    let tokens: Vec<_> = hew_lexer::lex(&source[..offset])
        .into_iter()
        .map(|(token, _)| token)
        .collect();
    match tokens.as_slice() {
        [.., Token::Arrow] => return true,
        [.., Token::Let | Token::Var | Token::Const, Token::Identifier(_), Token::Colon] => {
            return true
        }
        [.., Token::Colon] => {}
        _ => return false,
    }
    let mut depth = 0_usize;
    let Some(open) = tokens.iter().rposition(|token| match token {
        Token::RightParen | Token::RightBrace | Token::RightBracket => {
            depth += 1;
            false
        }
        Token::LeftParen | Token::LeftBrace | Token::LeftBracket if depth > 0 => {
            depth -= 1;
            false
        }
        Token::LeftParen | Token::LeftBrace | Token::LeftBracket => true,
        _ => false,
    }) else {
        return false;
    };
    // `fn name<T>(` and `type Name<T> {` open a declaration's body.
    let mut before = &tokens[..open];
    if matches!(before.last(), Some(Token::Greater)) {
        let Some(less) = before
            .iter()
            .rposition(|token| matches!(token, Token::Less))
        else {
            return false;
        };
        before = &before[..less];
    }
    match tokens[open] {
        Token::LeftParen => {
            matches!(before, [.., Token::Fn, Token::Identifier(_)])
        }
        Token::LeftBrace => {
            matches!(before, [.., Token::Type, Token::Identifier(_)])
        }
        _ => false,
    }
}

/// The variants that a leading dot can name where `offset` stands.
pub(crate) fn expected_variants(
    source: &str,
    parsed: &ParseResult,
    tc: &TypeCheckOutput,
    dot: usize,
) -> Option<Vec<CompletionItem>> {
    let before = source[..dot].trim_end();
    if let Some(compared) = before
        .strip_suffix("==")
        .or_else(|| before.strip_suffix("!="))
    {
        let (_, ty) = find_receiver(tc, compared.trim_end().len())?;
        return variants_of(tc, ty);
    }
    if before.ends_with(['(', ',', ':']) {
        if let Some(ty) = crate::signature_help::expected_argument(source, tc, dot) {
            return variants_of(tc, &ty);
        }
    }
    if let Some(labelled) = before.strip_suffix(':') {
        let label = trailing_identifier(labelled.trim_end())?;
        let (_, record, _) = record_literal(source, tc, dot)?;
        return variants_of(tc, record.fields.get(label)?);
    }
    let written = if let Some(binding) = before.strip_suffix('=') {
        // `let shade: Colour = .`
        let statement = &binding[binding.rfind([';', '{', '}']).map_or(0, |at| at + 1)..];
        statement.split_once(':')?.1
    } else if trailing_identifier(before) == Some("return") {
        let function = functions(parsed)
            .find(|function| function.fn_span.start <= dot && dot < function.fn_span.end)?;
        source.get(function.return_type.as_ref()?.1.clone())?
    } else {
        return None;
    };
    written_variants(tc, written)
}

fn functions(parsed: &ParseResult) -> impl Iterator<Item = &FnDecl> {
    parsed
        .program
        .items
        .iter()
        .flat_map(|(item, _)| match item {
            Item::Function(function) => std::slice::from_ref(function),
            Item::Impl(block) => block.methods.as_slice(),
            Item::Actor(actor) => actor.methods.as_slice(),
            _ => &[],
        })
}

/// The variants of the enum that `written` spells, such as
/// `catalog.Category` or `Option<i64>`.
fn written_variants(tc: &TypeCheckOutput, written: &str) -> Option<Vec<CompletionItem>> {
    let (_, nominal, _) = type_head_at(written, tc)?;
    if let Some(definition) = nominal.and_then(|id| tc.type_defs.get(&id)) {
        return enum_variants(definition);
    }
    let name = written.split('<').next()?.trim();
    [BuiltinType::Option, BuiltinType::Result]
        .into_iter()
        .find(|builtin| builtin.canonical_name() == name)
        .and_then(|builtin| builtin_variants(builtin, &[]))
}

/// The variants of a value's type, when it is an enum.
pub(crate) fn variants_of(tc: &TypeCheckOutput, ty: &Ty) -> Option<Vec<CompletionItem>> {
    if let Some(definition) = lookup_type_def_for_receiver(tc, ty) {
        if let Some(variants) = enum_variants(&definition) {
            return Some(variants);
        }
    }
    let arguments = match ty {
        Ty::Named { args, .. } => args.as_slice(),
        _ => &[],
    };
    builtin_variants(ty.named_builtin()?, arguments)
}

fn builtin_variants(builtin: BuiltinType, arguments: &[Ty]) -> Option<Vec<CompletionItem>> {
    let family = builtin.generic_enum()?;
    let variants = family.variants.iter().map(|variant| {
        let payload: Vec<_> = variant
            .payload_type_args
            .iter()
            .filter_map(|&index| {
                arguments
                    .get(index)
                    .map(|ty| ty.user_facing().to_string())
                    .or_else(|| family.type_params.get(index).map(ToString::to_string))
            })
            .collect();
        CompletionItem {
            detail: (!payload.is_empty()).then(|| format!("({})", payload.join(", "))),
            ..plain_item(variant.name.to_string(), CompletionKind::Constant)
        }
    });
    Some(variants.collect())
}

/// Whether the dot at `dot` starts a value, as in `.Some(1)`, rather than
/// reading a member of what stands before it.
pub(crate) fn starts_a_value(source: &str, dot: usize) -> bool {
    let before = source[..dot].trim_end();
    before.is_empty()
        || before.ends_with(['(', ',', ':', '{', ';', '[', '=', '|', '&'])
        || before.ends_with("=>")
        || trailing_identifier(before)
            .is_some_and(|word| matches!(word, "return" | "yield" | "else"))
}
