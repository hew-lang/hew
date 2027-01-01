//! Hand-written recursive-descent parser with Pratt precedence for operator expressions.

// The parser is split across sibling submodules by grammar area. Each area is a
// fresh `impl Parser` block (Rust permits multiple inherent impls within a crate)
// reaching the shared cursor/error primitives in `core` and the `Parser` fields
// defined below via `self.`. The AST types and `Token` are re-exported
// `pub(crate)` so each area submodule picks them up through `use super::*`.
pub(crate) use crate::ast::{
    ActorDecl, ActorInit, ArrayElement, AssocTypeBinding, Attribute, AttributeArg, BinaryOp,
    BinaryStep, Block, CallArg, ChildClause, ChildKind, ChildSpec, CompositeGroup,
    CompoundAssignOp, ConditionItem, ConstDecl, ConstParam, ConstParamTy, ContextVariantExpr,
    ContextVariantPattern, ContextVariantRecord, ElseBlock, Expr, ExternBlock, ExternFnDecl,
    FieldDecl, FieldLabel, FnDecl, Ident, ImplDecl, ImplTypeAlias, ImportDecl, ImportName,
    ImportSpec, IntRadix, Intensity, Item, LambdaParam, Literal, MachineDecl, MachineEvent,
    MachineRegion, MachineState, MachineTransition, MachineTransitionBodyForm, MachineTrigger,
    MatchArm, NamingCase, NominalPatternPayload, OverflowFallback, OverflowPolicy, Param, Path,
    Pattern, PatternField, Program, QualifiedAssocPath, ReceiveFnDecl, RecordDecl, RecordKind,
    ResourceMarker, RestartPolicy, SelectArm, Span, Spanned, Stmt, StopBound, StringPart,
    SupervisorDecl, SupervisorStrategy, TimeoutClause, TraitBound, TraitDecl, TraitItem,
    TraitMethod, TypeAliasDecl, TypeBodyItem, TypeDecl, TypeDeclKind, TypeExpr, TypeParam, UnaryOp,
    VariantDecl, VariantKind, Visibility, WhereClause, WherePredicate, WireFieldMeta, WireMetadata,
    WireReserved,
};
pub(crate) use hew_lexer::{sym, LexError, Token};
use serde::Serialize;
use std::cell::Cell;
use std::rc::Rc;
use std::sync::Arc;

use crate::macro_syntax::{Fragment, FragmentInputs, FragmentKind, TokenContexts};

mod actor_machine_supervisor;
mod attributes;
mod core;
mod example;
mod expressions;
mod fragments;
mod items;
mod macros;
mod patterns;
mod precedence;
mod recovery;
mod regex_patterns;
mod statements;
mod types;
mod wire;

pub use example::Example;
pub(crate) use expressions::is_decimal_with_exponent;
pub use fragments::{
    parse_fragment, parse_generated, parse_generated_fragment, FragmentParseResult,
};

// Re-export the precedence free fns so the area submodules reach them through
// `use super::*` (the Pratt parser in `expressions` and the clone-prefix probe
// in `core` call them as bare names).
pub(crate) use precedence::{
    infix_bp, prefix_bp, token_begins_clone_operand, token_to_binop, CAST_BP, CONDITION_OPERAND_BP,
    TASK_PREFIX_BP, UNARY_BP,
};

// `break`'s statement-vs-expression terminator selector lives in `statements`
// (alongside the label/value parsing helpers it drives) but is consumed by
// `expressions`'s `Token::Break` desugar too, so it is re-exported here like
// the `precedence` free fns above.
pub(crate) use statements::BreakValuePosition;

// The closed attribute table (HEW-SPEC-2026 §12.6) — `AttrPosition` and
// `Parser::validate_attributes_for` are used from every area submodule that
// consumes `#[...]` attributes.
pub(crate) use attributes::AttrPosition;

/// Whether `text` is exactly one import-path segment, so `import a.<text>;`
/// parses. Package names are checked against this, so every published name
/// can be imported.
#[must_use]
pub fn is_import_path_segment(text: &str) -> bool {
    match hew_lexer::lex_fragment(text).as_slice() {
        [(token, span)] => {
            span.start == 0 && span.end == text.len() && Parser::is_import_path_segment_token(token)
        }
        _ => false,
    }
}

#[cfg(test)]
mod tests;

pub(crate) type ParsedTraitBoundArgs = (Option<Vec<Spanned<TypeExpr>>>, Vec<AssocTypeBinding>);
pub(crate) type StructInitFields = (
    Vec<(Ident, Spanned<Expr>)>,
    Vec<FieldLabel>,
    Option<Box<Spanned<Expr>>>,
);
/// The keys of a `spawn` or supervisor child and their written labels.
pub(crate) type ConstructionKeys = (Vec<(Ident, Spanned<Expr>)>, Vec<FieldLabel>);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TypeParseContext {
    Ordinary,
    ExternSignature,
}

/// Parse an integer literal string, returning both value and radix.
///
/// Handles hex (`0x`), octal (`0o`), binary (`0b`) prefixes and underscore separators.
///
/// The value is the exact mathematical magnitude in an `i128` carrier (D421),
/// so every Hew integer type -- including `u64::MAX` and `i64::MIN` -- is
/// representable. Range admission belongs to the checker against the
/// contextual type; the parser only rejects a magnitude beyond the carrier.
pub(crate) fn parse_int_literal(s: &str) -> Result<(i128, IntRadix), std::num::ParseIntError> {
    let cleaned: String = s.chars().filter(|c| *c != '_').collect();
    if let Some(hex) = cleaned
        .strip_prefix("0x")
        .or_else(|| cleaned.strip_prefix("0X"))
    {
        i128::from_str_radix(hex, 16).map(|v| (v, IntRadix::Hex))
    } else if let Some(oct) = cleaned
        .strip_prefix("0o")
        .or_else(|| cleaned.strip_prefix("0O"))
    {
        i128::from_str_radix(oct, 8).map(|v| (v, IntRadix::Octal))
    } else if let Some(bin) = cleaned
        .strip_prefix("0b")
        .or_else(|| cleaned.strip_prefix("0B"))
    {
        i128::from_str_radix(bin, 2).map(|v| (v, IntRadix::Binary))
    } else {
        cleaned.parse::<i128>().map(|v| (v, IntRadix::Decimal))
    }
}

/// Parse a duration literal source string (e.g. `"60s"`, `"5m"`, `"100ms"`)
/// into exact nanoseconds. Fractions below nanosecond precision and values
/// outside the signed duration range are refused, without floating-point
/// conversion. All consumers use this unit interpretation.
#[must_use]
pub fn parse_duration_ns(s: &str) -> Option<i64> {
    parse_duration_literal(s)
}

/// The message for an integer literal that does not parse. The span already
/// marks the literal, so a long one is quoted only by its start: a generated
/// literal of a million digits would otherwise fill the terminal.
pub(crate) fn invalid_int_literal_message(literal: &str) -> String {
    const SHOWN: usize = 32;
    match literal.char_indices().nth(SHOWN) {
        Some((cut, _)) => format!(
            "invalid integer literal '{}…' ({} characters)",
            &literal[..cut],
            literal.chars().count()
        ),
        None => format!("invalid integer literal '{literal}'"),
    }
}

pub(crate) fn parse_duration_literal(s: &str) -> Option<i64> {
    let cleaned = s.replace('_', "");
    let (number, unit) = hew_lexer::DURATION_UNITS
        .iter()
        .find_map(|&(suffix, unit)| cleaned.strip_suffix(suffix).map(|n| (n, unit)))?;
    let (negative, number) = number
        .strip_prefix('-')
        .map_or((false, number), |number| (true, number));
    let (whole, fraction) = number.split_once('.').unwrap_or((number, ""));
    let whole = whole.parse::<u128>().ok()?.checked_mul(unit)?;
    let fraction = fraction.trim_end_matches('0');
    let nanos = if fraction.is_empty() {
        whole
    } else {
        let scale = 10_u128.checked_pow(u32::try_from(fraction.len()).ok()?)?;
        let coefficient = fraction.parse::<u128>().ok()?;
        // Reduce before multiplying: exact fractions must not overflow an
        // intermediate product when their final nanosecond value fits.
        let (mut left, mut right) = (scale, unit);
        while right != 0 {
            (left, right) = (right, left % right);
        }
        let denominator = scale / left;
        if coefficient % denominator != 0 {
            return None;
        }
        whole.checked_add((coefficient / denominator).checked_mul(unit / left)?)?
    };
    let nanos = i128::try_from(nanos).ok()?;
    i64::try_from(if negative { -nanos } else { nanos }).ok()
}

/// Resolve a `#[max_heap(…)]` attribute's argument(s) to a byte count.
///
/// Accepted forms and their `args` representation after `parse_attributes`:
/// - `#[max_heap(1024)]`  → `[Positional("1024")]`               → 1024 bytes
/// - `#[max_heap(512 b)]` → `[Positional("512"), Positional("b")]`   → 512 bytes
/// - `#[max_heap(2 kb)]`  → `[Positional("2"),   Positional("kb")]`  → 2048 bytes
/// - `#[max_heap(1 mb)]`  → `[Positional("1"),   Positional("mb")]`  → 1 048 576 bytes
///
/// Returns `Ok(bytes)` on success, `Err(message)` on unsupported suffix or bad integer.
pub(crate) fn resolve_max_heap_args(args: &[AttributeArg]) -> Result<u64, String> {
    match args {
        // Bare integer: `#[max_heap(1024)]`
        [AttributeArg::Positional(n)] => n
            .parse::<u64>()
            .map_err(|_| format!("invalid integer in `#[max_heap]`: `{n}`")),
        // Integer + unit suffix: `#[max_heap(2 kb)]`
        [AttributeArg::Positional(n), AttributeArg::Positional(unit)] => {
            let base: u64 = n
                .parse::<u64>()
                .map_err(|_| format!("invalid integer in `#[max_heap]`: `{n}`"))?;
            match unit.as_str() {
                "b" => Ok(base),
                "kb" => base
                    .checked_mul(1024)
                    .ok_or_else(|| format!("`#[max_heap]` value overflows u64: {n} kb")),
                "mb" => base
                    .checked_mul(1024 * 1024)
                    .ok_or_else(|| format!("`#[max_heap]` value overflows u64: {n} mb")),
                other => Err(format!(
                    "unsupported unit `{other}` in `#[max_heap]`; accepted suffixes: b, kb, mb \
                     (gb and larger are not supported)"
                )),
            }
        }
        _ => Err(
            "`#[max_heap]` requires exactly one argument: a byte count optionally followed by \
             a unit (b, kb, mb)"
                .to_string(),
        ),
    }
}

/// Strip surrounding quotes from a `StringLit` or `RawString` token value.
///
/// Handles `r"..."` (raw) and `"..."` (regular) forms, returning the inner content.
pub(crate) fn unquote_str(s: &str) -> &str {
    s.strip_prefix("r\"")
        .or_else(|| s.strip_prefix('"'))
        .and_then(|s| s.strip_suffix('"'))
        .unwrap_or(s)
}

/// Returns true if the attribute name designates an actor lifecycle hook.
/// These attributes are permitted on plain `fn` declarations inside an
/// actor body; all other attributes on such fns are rejected.
///
/// The parameterized form `#[on(<event>)]` uses a single attribute name
/// `on` with the hook kind as a positional argument. Recognized events
/// are `start`, `stop`, `crash`, `exit`, and `down` (HEW-SPEC-2026 §12.6).
/// Validation of the event identifier and
/// per-event signature shape lives in the type-checker
/// (`hew-types::check::items`).
pub(crate) fn is_lifecycle_hook_attr(name: &str) -> bool {
    name == "on"
}

/// The literal an escape sequence appears in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum EscapeContext {
    /// A string or character literal.
    Text,
    /// An `f"..."` string, which also escapes `{` and `}`.
    Interpolated,
    /// A `b"..."` literal, where `\xHH` is one byte.
    Bytes,
}

/// What one character or escape sequence of a literal body decodes to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Decoded {
    Scalar(char),
    Byte(u8),
}

const TEXT_ESCAPES: &str =
    "escapes are `\\n`, `\\t`, `\\r`, `\\0`, `\\\\`, `\\\"`, `\\'`, `\\xHH` and `\\u{...}`";
const INTERPOLATED_ESCAPES: &str =
    "escapes are `\\n`, `\\t`, `\\r`, `\\0`, `\\\\`, `\\\"`, `\\'`, \
     `\\{`, `\\}`, `\\xHH` and `\\u{...}`";

/// One escape sequence the decoder refuses.
struct EscapeError {
    message: String,
    hint: String,
}

impl EscapeError {
    fn new(message: impl Into<String>, hint: impl Into<String>) -> Self {
        Self {
            message: message.into(),
            hint: hint.into(),
        }
    }
}

/// Decode the escape sequence that starts with the backslash at `chars[idx]`.
///
/// Every quoted literal shares this one escape table: `\n`, `\t`, `\r`, `\0`,
/// `\\`, `\"`, `\'`, `\xHH` and `\u{H...}`, with `\{` and `\}` in f-strings.
/// Anything else is refused rather than kept as written. Returns the number of
/// chars the sequence spans together with its value.
fn decode_escape(
    chars: &[(usize, char)],
    idx: usize,
    context: EscapeContext,
) -> (usize, Result<Decoded, EscapeError>) {
    debug_assert_eq!(chars[idx].1, '\\');
    let escapes = if context == EscapeContext::Interpolated {
        INTERPOLATED_ESCAPES
    } else {
        TEXT_ESCAPES
    };
    let Some((_, next)) = chars.get(idx + 1).copied() else {
        return (
            1,
            Err(EscapeError::new(
                "a backslash must start an escape sequence",
                escapes,
            )),
        );
    };
    let scalar = match next {
        'n' => '\n',
        't' => '\t',
        'r' => '\r',
        '0' => '\0',
        '\\' => '\\',
        '"' => '"',
        '\'' => '\'',
        '{' | '}' if context == EscapeContext::Interpolated => next,
        '{' | '}' => {
            return (
                2,
                Err(EscapeError::new(
                    format!("unknown escape `\\{next}`"),
                    "braces need no escape outside an `f\"...\"` string",
                )),
            );
        }
        'x' => {
            let digits: Vec<u32> = chars[idx + 2..]
                .iter()
                .take(2)
                .map_while(|&(_, ch)| ch.to_digit(16))
                .collect();
            if let [hi, lo] = digits[..] {
                let value = u8::try_from(hi * 16 + lo).expect("two hex digits fit in a byte");
                if context == EscapeContext::Bytes {
                    return (4, Ok(Decoded::Byte(value)));
                }
                // Outside `b"..."` a `\xHH` is a character, and only ASCII
                // reads the same as a byte and as a scalar.
                if value >= 0x80 {
                    return (
                        4,
                        Err(EscapeError::new(
                            format!("`\\x{value:02X}` is not ASCII; outside `b\"...\"` `\\x` takes 00 to 7F"),
                            format!(
                                "write the character U+{value:04X} as `\\u{{{value:X}}}`, or the byte in a `b\"...\"` literal"
                            ),
                        )),
                    );
                }
                return (4, Ok(Decoded::Scalar(char::from(value))));
            }
            return (
                2 + digits.len(),
                Err(EscapeError::new(
                    "`\\x` takes exactly two hex digits",
                    "write a byte as `\\x41`, or any Unicode scalar as `\\u{...}`",
                )),
            );
        }
        'u' => return decode_unicode_escape(chars, idx),
        '\n' | '\r' => {
            return (
                2,
                Err(EscapeError::new(
                    "a backslash cannot continue a line",
                    "a string literal may span lines as written; to split a long line \
                     without a newline, join two literals with `+`",
                )),
            );
        }
        other => {
            return (
                2,
                Err(EscapeError::new(
                    format!("unknown escape `\\{other}`"),
                    escapes,
                )),
            );
        }
    };
    (2, Ok(Decoded::Scalar(scalar)))
}

/// Decode `\u{H...}`: one to six hex digits naming a Unicode scalar value.
fn decode_unicode_escape(
    chars: &[(usize, char)],
    idx: usize,
) -> (usize, Result<Decoded, EscapeError>) {
    const FORM: &str = "write a Unicode escape as `\\u{...}` with one to six hex digits";
    if chars.get(idx + 2).map(|c| c.1) != Some('{') {
        return (
            2,
            Err(EscapeError::new("a Unicode escape needs braces", FORM)),
        );
    }
    let mut consumed = 3; // backslash, u, {
    let mut hex = String::new();
    let mut found_close = false;
    let mut non_hex = false;
    while let Some(&(_, ch)) = chars.get(idx + consumed) {
        if ch == '}' {
            consumed += 1;
            found_close = true;
            break;
        } else if ch == '"' || ch == '\n' {
            break;
        } else if ch.is_ascii_hexdigit() && !non_hex {
            hex.push(ch);
        } else {
            non_hex = true;
        }
        consumed += 1;
    }
    let refused = |message: &str| (consumed, Err(EscapeError::new(message, FORM)));
    if !found_close {
        return refused("invalid Unicode escape: missing `}` in \\u{...}");
    }
    if non_hex {
        return refused("invalid Unicode escape: non-hex digit in \\u{...}");
    }
    if hex.is_empty() {
        return refused("invalid Unicode escape: \\u{} must contain 1–6 hex digits");
    }
    if hex.len() > 6 {
        return refused("invalid Unicode escape: \\u{...} must have at most 6 hex digits");
    }
    let codepoint = u32::from_str_radix(&hex, 16).expect("checked hex digits");
    if (0xD800..=0xDFFF).contains(&codepoint) {
        return refused(
            "invalid Unicode escape: surrogate codepoints (U+D800–U+DFFF) are not valid Unicode scalars",
        );
    }
    match char::from_u32(codepoint) {
        Some(scalar) => (consumed, Ok(Decoded::Scalar(scalar))),
        None => refused("invalid Unicode escape: codepoint exceeds U+10FFFF"),
    }
}

/// Decode a literal body, passing each character or escape to `push` and
/// reporting every refused escape against its own source span. `body_start`
/// is the body's offset in the source.
fn decode_body(
    body: &str,
    body_start: usize,
    context: EscapeContext,
    errors: &mut Vec<ParseError>,
    mut push: impl FnMut(Decoded),
) {
    let chars: Vec<_> = body.char_indices().collect();
    let mut idx = 0;
    while idx < chars.len() {
        if chars[idx].1 != '\\' {
            push(Decoded::Scalar(chars[idx].1));
            idx += 1;
            continue;
        }
        let (consumed, decoded) = decode_escape(&chars, idx, context);
        match decoded {
            Ok(value) => push(value),
            Err(error) => errors.push(escape_error(&chars, idx, consumed, body, body_start, error)),
        }
        idx += consumed;
    }
}

fn escape_error(
    chars: &[(usize, char)],
    idx: usize,
    consumed: usize,
    body: &str,
    body_start: usize,
    error: EscapeError,
) -> ParseError {
    let start = body_start + chars[idx].0;
    let end = body_start + chars.get(idx + consumed).map_or(body.len(), |&(at, _)| at);
    ParseError {
        fixes: Vec::new(),
        message: error.message,
        span: start..end,
        hint: Some(error.hint),
        severity: Severity::Error,
        kind: ParseDiagnosticKind::InvalidLiteral,
    }
}

/// Decode the body of a string literal.
pub(crate) fn decode_text(body: &str, body_start: usize, errors: &mut Vec<ParseError>) -> String {
    let mut out = String::with_capacity(body.len());
    decode_body(body, body_start, EscapeContext::Text, errors, |decoded| {
        if let Decoded::Scalar(scalar) = decoded {
            out.push(scalar);
        }
    });
    out
}

/// Decode the body of a byte string literal: `\xHH` is one byte, and every
/// other character or escape contributes its UTF-8 encoding.
pub(crate) fn decode_bytes(body: &str, body_start: usize, errors: &mut Vec<ParseError>) -> Vec<u8> {
    let mut out = Vec::with_capacity(body.len());
    decode_body(
        body,
        body_start,
        EscapeContext::Bytes,
        errors,
        |decoded| match decoded {
            Decoded::Scalar(scalar) => {
                let mut buffer = [0; 4];
                out.extend_from_slice(scalar.encode_utf8(&mut buffer).as_bytes());
            }
            Decoded::Byte(byte) => out.push(byte),
        },
    );
    out
}

/// Decode the body of a character literal, which holds exactly one character
/// or escape. `literal` is the whole token, quotes included.
pub(crate) fn decode_char(
    literal: &str,
    literal_start: usize,
    errors: &mut Vec<ParseError>,
) -> Option<char> {
    let body = literal
        .strip_prefix('\'')
        .and_then(|body| body.strip_suffix('\''))
        .unwrap_or(literal);
    let refused_before = errors.len();
    let mut scalars = Vec::new();
    decode_body(
        body,
        literal_start + 1,
        EscapeContext::Text,
        errors,
        |decoded| {
            if let Decoded::Scalar(scalar) = decoded {
                scalars.push(scalar);
            }
        },
    );
    if errors.len() > refused_before {
        return None;
    }
    if let [scalar] = scalars[..] {
        return Some(scalar);
    }
    let message = if scalars.is_empty() {
        "empty character literal"
    } else {
        "a character literal holds exactly one character"
    };
    errors.push(ParseError {
        fixes: Vec::new(),
        message: message.to_string(),
        span: literal_start..literal_start + literal.len(),
        hint: Some("write text as a string literal, such as \"ab\"".to_string()),
        severity: Severity::Error,
        kind: ParseDiagnosticKind::InvalidLiteral,
    });
    None
}

/// Normalize a `re"..."` token into the regex pattern string.
///
/// Regex literals use different escape semantics from Hew string literals:
/// backslashes are passed through verbatim to the regex engine (so `re"\s+"`
/// is whitespace, `re"\."` is a literal dot). Only the delimiter escape
/// `\"` is consumed to allow a literal double-quote inside the pattern.
/// Any other two-character `\x` sequence is emitted as-is (both backslash
/// and the next character) so regex operators like `\d`, `\w`, `\b`,
/// `(?P<name>...)` named groups, and anchors survive unchanged.
///
/// `raw` must be the full token text including the `re"` prefix and `"` suffix.
pub(crate) fn normalize_regex_literal(raw: &str) -> String {
    // Strip re" prefix and " suffix.
    let inner = raw
        .strip_prefix("re\"")
        .and_then(|s| s.strip_suffix('"'))
        .unwrap_or(raw);

    let mut out = String::with_capacity(inner.len());
    let mut chars = inner.chars();
    while let Some(c) = chars.next() {
        if c == '\\' {
            match chars.next() {
                Some('"') => out.push('"'), // delimiter escape: \" → "
                Some(next) => {
                    // All other backslash sequences: pass through both characters.
                    out.push('\\');
                    out.push(next);
                }
                None => out.push('\\'), // trailing lone backslash — pass through
            }
        } else {
            out.push(c);
        }
    }
    out
}

/// Split an interpolated string into literal segments and parsed expression
/// segments.
///
/// * `raw` — the full token text including delimiters (e.g. `f"hello {x}"`)
/// * `prefix_len` — bytes to strip from the front (2 for `f"`, 1 for `` ` ``)
/// * `suffix_len` — bytes to strip from the end (1 for `"` or `` ` ``)
/// * `expr_open` — the marker that opens an expression (`"{"` or `"${"`)
/// * `span_start` — byte offset of the token in the original source
#[expect(
    clippy::too_many_lines,
    reason = "string interpolation parsing and escape diagnostics are handled together"
)]
fn split_string_parts(
    raw: &str,
    prefix_len: usize,
    suffix_len: usize,
    expr_open: &str,
    span_start: usize,
    errors: &mut Vec<ParseError>,
    mut parse: impl FnMut(&str, usize) -> (Option<Spanned<Expr>>, Vec<ParseError>),
) -> Vec<StringPart> {
    let inner = &raw[prefix_len..raw.len() - suffix_len];
    let inner_offset = span_start + prefix_len;
    let mut parts = Vec::new();
    let mut literal_buf = String::new();
    let chars: Vec<(usize, char)> = inner.char_indices().collect();
    let mut idx = 0;

    while idx < chars.len() {
        let (byte_pos, c) = chars[idx];

        // Handle escape sequences — prevents `\{` from opening an expression
        if c == '\\' {
            let (consumed, decoded) = decode_escape(&chars, idx, EscapeContext::Interpolated);
            match decoded {
                Ok(Decoded::Scalar(scalar)) => literal_buf.push(scalar),
                Ok(Decoded::Byte(_)) => unreachable!("only a byte string decodes to bytes"),
                Err(error) => {
                    errors.push(escape_error(
                        &chars,
                        idx,
                        consumed,
                        inner,
                        inner_offset,
                        error,
                    ));
                }
            }
            idx += consumed;
            continue;
        }

        if inner[byte_pos..].starts_with(expr_open) {
            if !literal_buf.is_empty() {
                parts.push(StringPart::Literal(std::mem::take(&mut literal_buf)));
            }

            let open_char_len = expr_open.chars().count();
            idx += open_char_len;

            let expr_start_byte = if idx < chars.len() {
                chars[idx].0
            } else {
                inner.len()
            };

            // Detect Python-style `{{` doubled-brace — invalid in Hew.
            //
            // Hew uses `\{` / `\}` for literal braces, not `{{` / `}}`.
            // When `expr_open` is `{` and the very next character is also `{`,
            // the user is most likely applying Python-style escaping.  Emit a
            // clear diagnostic and skip the entire interpolation so that no
            // cascade errors are produced from the block-expression parse.
            if expr_open == "{" {
                if let Some(&(_, '{')) = chars.get(idx) {
                    let abs_open = inner_offset + byte_pos;
                    errors.push(ParseError {
                        fixes: Vec::new(),
                        message: "f-string interpolation opened with `{{`; literal braces in Hew \
                             use `\\{` and `\\}`, not `{{` and `}}`"
                            .to_string(),
                        span: abs_open..abs_open + 2,
                        hint: Some(
                            "to include a literal `{` in an f-string, write `\\{`".to_string(),
                        ),
                        severity: Severity::Error,
                        kind: ParseDiagnosticKind::InvalidLiteral,
                    });
                    // Skip from the second `{` through the matching closing `}`.
                    let end = hew_lexer::interpolation_end(inner.as_bytes(), expr_start_byte);
                    idx = chars.partition_point(|&(byte, _)| byte < end);
                    // Advance past the closing `}`.
                    if idx < chars.len() {
                        idx += 1;
                    }
                    continue;
                }
            }

            // The lexer's scan finds the matching `}`, so both read the same
            // expression, quoted literals and all.
            let expr_end_byte = hew_lexer::interpolation_end(inner.as_bytes(), expr_start_byte);
            idx = chars.partition_point(|&(byte, _)| byte < expr_end_byte);

            // Skip the closing `}`
            if idx < chars.len() {
                idx += 1;
            }

            let raw_expr_text = &inner[expr_start_byte..expr_end_byte];
            let trimmed_expr_text = raw_expr_text.trim_end();
            let (expr_text, structural) = if let Some(value) = trimmed_expr_text.strip_suffix(":?")
            {
                (value.trim_end(), true)
            } else {
                (raw_expr_text, false)
            };
            if expr_text.trim().is_empty() {
                errors.push(ParseError {
                    fixes: Vec::new(),
                    message: "empty interpolation expression".to_string(),
                    span: (inner_offset + expr_start_byte)..(inner_offset + expr_end_byte),
                    hint: None,
                    severity: Severity::Error,
                    kind: ParseDiagnosticKind::InvalidLiteral,
                });
            } else if !expr_text.is_empty() {
                // Parse the sub-expression with its spans pre-shifted to
                // absolute source positions.  Every AST node span and every
                // diagnostic emitted by the sub-parser therefore refers to the
                // original source without any further rebasing.
                let base = inner_offset + expr_start_byte;
                let (parsed, parse_errors) = parse(expr_text, base);
                let reported = !parse_errors.is_empty();
                // The interpolation's text is the whole sub-source, so its
                // "end of input" is the `}` that closes it.
                errors.extend(parse_errors.into_iter().map(|mut error| {
                    if let Some(rest) = error.message.strip_prefix("unexpected end of input, ") {
                        error.message =
                            format!("{rest} before the `}}` that ends the interpolation");
                    }
                    error
                }));
                if let Some(spanned_expr) = parsed {
                    parts.push(if structural {
                        StringPart::StructuralExpr(spanned_expr)
                    } else {
                        StringPart::Expr(spanned_expr)
                    });
                } else if !reported {
                    errors.push(ParseError {
                        fixes: Vec::new(),
                        message: "failed to parse interpolation expression".to_string(),
                        span: (inner_offset + expr_start_byte)..(inner_offset + expr_end_byte),
                        hint: None,
                        severity: Severity::Error,
                        kind: ParseDiagnosticKind::InvalidLiteral,
                    });
                }
            }
            continue;
        }

        literal_buf.push(c);
        idx += 1;
    }

    if !literal_buf.is_empty() {
        parts.push(StringPart::Literal(literal_buf));
    }

    parts
}

/// Expression ranges inside an interpolated string, using its ordinary scanner.
#[must_use]
pub fn interpolation_spans(raw: &str, offset: usize, errors: &mut Vec<ParseError>) -> Vec<Span> {
    let mut spans = Vec::new();
    split_string_parts(raw, 2, 1, "{", offset, errors, |text, base| {
        let span = base..base + text.len();
        spans.push(span.clone());
        (
            Some((Expr::Literal(Literal::Bool(false)), span)),
            Vec::new(),
        )
    });
    spans
}

impl Parser<'_> {
    pub(crate) fn parse_string_parts(&mut self, raw: &str, offset: usize) -> Vec<StringPart> {
        let mut errors = Vec::new();
        let parts = split_string_parts(raw, 2, 1, "{", offset, &mut errors, |text, base| {
            let mut parser = Parser::with_contexts(text, base, Arc::clone(&self.contexts))
                .with_fragments(self.fragments.within(base..base + text.len()));
            if let Some(expander) = &self.expander {
                parser = parser.with_expander(Rc::clone(expander), self.macro_source.clone());
            }
            let expression = parser.parse_expr();
            if expression.is_some() && parser.errors.is_empty() {
                parser.refuse_interpolation_tail();
            }
            (expression, parser.errors)
        });
        self.errors.extend(errors);
        parts
    }

    /// An interpolation holds exactly one expression, optionally followed by
    /// `:?`, which the scanner has already removed. Anything left after the
    /// expression is an error rather than text to drop.
    fn refuse_interpolation_tail(&mut self) {
        let Some(token) = self.peek() else {
            return;
        };
        let start = self.peek_span().start;
        let end = self
            .tokens
            .last()
            .map_or(self.last_token_end, |(_, span)| span.end);
        let (message, hint) = if matches!(token, Token::Colon) {
            (
                "f-string interpolation accepts only the `:?` format specifier".to_string(),
                "format the value before interpolating it, for example with \
                 string `.pad_left` and `.pad_right`, or `fmt.fixed` and `fmt.to_hex` from `std.fmt`",
            )
        } else {
            (
                format!("unexpected {token} after the interpolated expression"),
                "an f-string interpolation holds a single expression",
            )
        };
        self.error_at_with_kind_and_hint(
            message,
            start..end,
            hint,
            ParseDiagnosticKind::InvalidLiteral,
        );
    }
}

/// Maximum nesting depth for recursive parse functions.
pub(crate) const MAX_DEPTH: usize = 256;

/// RAII guard that decrements the parser recursion depth on drop.
///
/// Holds a cloned `Rc` of the depth counter so that `&mut self` reborrows
/// in parse methods cannot invalidate the reference — eliminating the
/// use-after-invalidation UB that a raw-pointer approach would introduce.
#[derive(Debug)]
pub(crate) struct RecursionGuard(Rc<Cell<usize>>);

impl Drop for RecursionGuard {
    fn drop(&mut self) {
        let cell = &*self.0;
        cell.set(cell.get() - 1);
    }
}

/// Where a bare path followed by `{` may open a record literal. See
/// [`Parser::struct_literal_rule`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum StructLiteralRule {
    /// Every record literal form, shorthand fields included.
    Allowed,
    /// As `Allowed`, in an expression that the `=>` of its arm ends.
    AllowedBeforeArrow,
    /// A record literal, except one whose body is empty (`{}`) or a single
    /// shorthand field (`{ name }`), which reads as the following block.
    ExplicitFieldsOnly,
    /// No bare record literal: the `{` opens the following block.
    Forbidden,
}

impl StructLiteralRule {
    pub(crate) fn allows_every_form(self) -> bool {
        matches!(self, Self::Allowed | Self::AllowedBeforeArrow)
    }
}

/// Restores the struct-literal rule to its previous value on drop.
/// Holds the shared cell directly (not a `&mut Parser`) so it survives every
/// early `return`/`?` path inside a delimited-expression arm without borrowing
/// the parser for its whole lifetime.
pub(crate) struct NoStructLiteralGuard {
    cell: Rc<Cell<StructLiteralRule>>,
    prev: StructLiteralRule,
}

impl Drop for NoStructLiteralGuard {
    fn drop(&mut self) {
        self.cell.set(self.prev);
    }
}

/// Restores the `block_arm_body` restriction to its previous value on drop.
/// Same shape as [`NoStructLiteralGuard`]: it holds the shared cell so the
/// restriction is lifted on every early `return`/`?` path out of the arm body.
pub(crate) struct BlockArmBodyGuard {
    cell: Rc<Cell<bool>>,
    prev: bool,
}

impl Drop for BlockArmBodyGuard {
    fn drop(&mut self) {
        self.cell.set(self.prev);
    }
}

/// Snapshot of parser position for speculative (backtracking) parses.
pub(crate) struct SavedPos {
    pos: usize,
    error_count: usize,
    angle_mutation_count: usize,
    contextual_keyword_count: usize,
    recovered_span_count: usize,
    /// Preserves `last_token_end` so a backtracking restore does not leave a
    /// stale end position that would corrupt EOF-based span calculations.
    last_token_end: usize,
    unfinished_expr: Option<usize>,
    unclosed_body: Option<usize>,
    refused_name_count: usize,
}

/// Parser state wrapping a token stream.
#[derive(Debug)]
pub struct Parser<'src> {
    // Fields are `pub(crate)` so the per-grammar-area `impl Parser` blocks in the
    // sibling submodules can read them through `self.`. This is a visibility-only
    // promotion — the fields stay crate-internal and behaviour is unchanged.
    pub(crate) tokens: Vec<(Token<'src>, Span)>,
    pub(crate) pos: usize,
    /// Token index of the closing `}` of the outermost block whose `///`
    /// lines have already become plain comments. Blocks nested inside it
    /// need no second pass.
    pub(crate) plain_doc_until: usize,
    pub(crate) errors: Vec<ParseError>,
    pub(crate) contextual_keyword_starts: Vec<usize>,
    pub(crate) recovered_spans: Vec<Span>,
    pub(crate) depth: Rc<Cell<usize>>,
    /// Index in `errors` of the one "maximum nesting depth exceeded" report.
    /// Past the limit every nested construct fails, so later failures add
    /// nothing; an index past `errors.len()` was rolled back with them.
    pub(crate) depth_error: Option<usize>,
    /// The token an unfinished expression was reported at. What was read of it
    /// stands, so the list and statement around it end there without a further
    /// report.
    pub(crate) unfinished_expr: Option<usize>,
    /// The declaration a missing `}` was reported at. Every body still open
    /// ends there without a further report.
    pub(crate) unclosed_body: Option<usize>,
    /// Reserved words already refused as names. Uses of such a name are read
    /// as the name, so the refusal is reported once.
    pub(crate) refused_names: Vec<&'static str>,
    /// Where each character the lexer refused ends, in source order.
    pub(crate) refused_characters: Vec<Span>,
    /// Stack of token rewrites (`eat_closing_angle`, refused foreign
    /// spellings), so a speculative parse can roll them back.
    pub(crate) angle_mutations: Vec<(usize, (Token<'src>, Span))>,
    /// True while parsing an impl-method parameter list that accepts bare
    /// `self` as sugar for a `Self` receiver parameter.
    pub(crate) allow_implicit_self_params: bool,
    /// Which record literals a bare path followed by `{` may open here.
    ///
    /// `Forbidden` holds in an `if`/`while` condition or `match` scrutinee at
    /// the top level (outside any bracketing delimiter): the `{` opens the
    /// then-block / loop body / match arms, so `if flag { }` must not read
    /// `flag { }` as an empty literal. `ExplicitFieldsOnly` holds where an
    /// expression is followed by a block but a record literal is still
    /// admitted (`if let` scrutinee, `for` iterable): there `{ name }` is the
    /// body block reading `name`, so a lone shorthand field does not open a
    /// literal. The rule returns to `Allowed` the moment we descend into a
    /// delimited sub-expression (`(...)`, `[...]`, call args, index, struct
    /// body), so `if (Foo { a: 1 }).b {…}` still parses.
    ///
    /// Held in an `Rc<Cell<_>>` (like `depth`) so a `NoStructLiteralGuard`
    /// can restore the previous value on drop without borrowing the parser for
    /// its whole lifetime.
    pub(crate) struct_literal_rule: Rc<Cell<StructLiteralRule>>,
    /// Set for exactly one `parse_expr_bp` call: the body of a match arm whose
    /// opening token starts a block (`{`, `if`, `match`, …). Such an arm needs
    /// no trailing comma, so the token after its closing `}` is the next arm's
    /// pattern — and a pattern may open with `.` (`.Ok(v) => …`). Without this,
    /// the postfix loop reads that `.` as member access on the block and the
    /// arm swallows the next pattern.
    ///
    /// `parse_expr_bp` takes and clears it, so the restriction applies to the
    /// arm body itself and never to expressions nested inside it.
    pub(crate) block_arm_body: Rc<Cell<bool>>,
    /// Set for the one `parse_expr_bp` call that parses a block-like form at
    /// statement start: the form ends at its `}`, with no postfix or infix
    /// continuation. Taken on entry, so nested expressions parse normally.
    pub(crate) statement_block: Cell<bool>,
    /// The source the tokens were lexed from, and the byte offset their spans
    /// carry, so a rule can ask whether two tokens share a line.
    pub(crate) source: &'src str,
    pub(crate) source_offset: usize,
    pub(crate) contexts: Arc<TokenContexts>,
    pub(crate) fragments: FragmentInputs,
    pub(crate) expander: Option<crate::macro_syntax::SharedExpander>,
    pub(crate) macro_source: std::path::PathBuf,
    /// End byte of the most recently consumed token (absolute).
    ///
    /// For a full-program parse this starts at 0.  For an f-string sub-parser
    /// it is initialized to the byte offset of the extracted expression in the
    /// original source — so token spans are already absolute at construction —
    /// and then updated on every `advance()`.
    ///
    /// `peek_span()` falls back to `last_token_end..last_token_end` at EOF so
    /// that span-end calculations like `let end = self.peek_span().start` in
    /// `parse_primary` return the correct position even when no token follows —
    /// in particular in f-string sub-parsers that parse a short expression with
    /// no trailing delimiter.
    pub(crate) last_token_end: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
}

/// How a diagnostic names the end of the input where a token was expected.
pub(crate) const END_OF_FILE: &str = "end of file";

/// Structured discriminant for parse diagnostics.
///
/// Carries only the payload that lets a client act programmatically on the
/// error class without re-parsing the human-readable `message` field.
/// `Other` covers every error site that does not yet have a dedicated variant;
/// the `message` field on `ParseError` already holds the full text.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind")]
pub enum ParseDiagnosticKind {
    /// An ordinary method was declared inside a type or enum body.
    TypeMethodInDecl,
    /// A reserved keyword was used as a declaration name.
    ReservedName,
    /// A declaration member needs a semicolon.
    MemberTerminator,
    /// A mark follows a body that already ends its member or arm.
    SeparatorAfterBody,
    /// A list element needs a comma.
    ListSeparator,
    /// Actor state needs an explicit immutable or mutable binding.
    ActorFieldBinding,
    /// A legacy `::` separator was used where dotted path syntax is required.
    LegacyPathSeparator,
    /// Rust-style `::<...>` generic application was used instead of Hew syntax.
    LegacyTurbofish,
    /// A removed glob import was used instead of an explicit selection.
    ImportGlobRemoved,
    /// `-> () fails E` spells out the unit a failing function omits.
    UnitFailsArrow,
    /// A retired `#[json(..)]`/`#[yaml(..)]` attribute or `json(..)`/`yaml(..)`
    /// wire modifier; `#[serial(..)]` replaces them.
    LegacySerialSpelling,
    RaceRemoved,
    /// `spawn A { k: v }`: spawn keys are written in braces.
    LegacySpawnArgs,
    /// `child c: A(k: v)`: supervisor child keys are written in braces.
    LegacyChildArgs,
    SupervisorPoolRetired,
    SupervisorSetTemplate,
    /// `on E { a, b }:`: a transition head binds event fields in braces.
    LegacyEventHead,
    /// `spawn A {}`: an empty key list is written without braces.
    EmptyKeyBraces,
    /// `spawn A { ..base }`: an actor has no value to spread from.
    SpawnBase,
    /// A token was present but a different token was required.
    UnexpectedToken {
        /// What the parser required (e.g. `";"`, `"identifier"`).
        expected: String,
        /// What was actually found (e.g. `"}"`, `"end of file"`).
        got: String,
    },
    /// The input ended while more tokens were required.
    UnexpectedEof,
    /// A literal value (integer, float, character, byte, string interpolation) was malformed.
    InvalidLiteral,
    /// Source text that forms no token: a character outside the language or
    /// a block comment that never closes.
    InvalidToken,
    /// An expression was required but the current token cannot start one.
    MissingExpression {
        /// The token (or `"end of file"`) that was encountered.
        got: String,
    },
    /// A pattern was required but the current token cannot start one.
    InvalidPattern {
        /// The token (or `"end of file"`) that was encountered.
        got: String,
    },
    /// Capture mutability is inferred; the explicit prefix has been retired.
    LegacyPrivateCapture,
    /// Pipe-closure syntax is malformed or incomplete.
    ClosurePipeSyntax,
    /// Retired `for await` syntax; `for` waits per item on its own.
    ForAwait,
    /// Two parameters of one declaration share a name.
    DuplicateParameter,
    /// `_` was read as a value; it only discards one.
    WildcardValue,
    /// A record literal named more than one `..base`.
    DuplicateRecordBase,
    /// A metadata scope omitted the opening parenthesis.
    MetadataParentheses,
    /// A testing attribute has an invalid literal, arity or named argument.
    AttributeArgument,
    /// `&T` was written outside an `extern` function signature.
    BorrowOutsideExtern,
    DeferredDeclType,
    DeferredDeclPattern,
    /// Every other error not yet assigned a structured variant.
    Other,
}

impl ParseDiagnosticKind {
    /// Returns a stable string identifier suitable for use in LSP `data` payloads.
    #[must_use]
    pub fn as_kind_str(&self) -> &'static str {
        match self {
            Self::TypeMethodInDecl => "E_TYPE_METHOD_IN_DECL",
            Self::MemberTerminator => "E_MEMBER_TERMINATOR",
            Self::SeparatorAfterBody => "E_SEPARATOR_AFTER_BODY",
            Self::ListSeparator => "E_LIST_SEPARATOR",
            Self::ActorFieldBinding => "E_ACTOR_FIELD_BINDING",
            Self::LegacyPathSeparator => "E_PATH_LEGACY_SEPARATOR",
            Self::LegacyTurbofish => "E_LEGACY_TURBOFISH",
            Self::ImportGlobRemoved => "E_IMPORT_GLOB_REMOVED",
            Self::UnitFailsArrow => "E_FAILS_UNIT_ARROW",
            Self::LegacySerialSpelling => "E_SERIAL_LEGACY_SPELLING",
            Self::RaceRemoved => "E_RACE_REMOVED",
            Self::LegacySpawnArgs => "E_SPAWN_PAREN_ARGS",
            Self::LegacyChildArgs => "E_CHILD_PAREN_ARGS",
            Self::SupervisorPoolRetired => "E_SUPERVISOR_POOL_RETIRED",
            Self::SupervisorSetTemplate => "E_SUPERVISOR_SET_TEMPLATE",
            Self::LegacyEventHead => "E_EVENT_HEAD_PARENS",
            Self::EmptyKeyBraces => "E_EMPTY_KEY_BRACES",
            Self::SpawnBase => "E_SPAWN_BASE",
            // Running out of input reads the same to the user whichever
            // construct was open, so it reports one code.
            Self::UnexpectedEof => "E_UNEXPECTED_EOF",
            Self::UnexpectedToken { got, .. }
            | Self::MissingExpression { got }
            | Self::InvalidPattern { got }
                if got == END_OF_FILE =>
            {
                "E_UNEXPECTED_EOF"
            }
            Self::UnexpectedToken { .. } => "E_UNEXPECTED_TOKEN",
            Self::InvalidLiteral => "E_INVALID_LITERAL",
            Self::InvalidToken => "E_INVALID_TOKEN",
            Self::MissingExpression { .. } => "E_EXPECTED_EXPRESSION",
            Self::InvalidPattern { .. } => "E_EXPECTED_PATTERN",
            Self::LegacyPrivateCapture => "E_CAPTURE_INFERRED",
            Self::ClosurePipeSyntax => "E_CLOSURE_PIPE_SYNTAX",
            Self::ForAwait => "E_FOR_AWAIT",
            Self::DuplicateParameter => "E_DUPLICATE_PARAMETER",
            Self::WildcardValue => "E_WILDCARD_VALUE",
            Self::DuplicateRecordBase => "E_RECORD_ONE_BASE",
            Self::MetadataParentheses => "E_META_PARENS",
            Self::ReservedName => "E_RESERVED_NAME",
            Self::AttributeArgument => "E_ATTRIBUTE_ARGUMENT",
            Self::BorrowOutsideExtern => "E_BORROW_OUTSIDE_EXTERN",
            Self::DeferredDeclType => "E_DEFERRED_DECL_TYPE",
            Self::DeferredDeclPattern => "E_DEFERRED_DECL_PATTERN",
            Self::Other => "E_SYNTAX",
        }
    }

    /// One-line reference description for generated diagnostic documentation.
    #[must_use]
    pub const fn doc_summary(&self) -> &'static str {
        match self {
            Self::TypeMethodInDecl => {
                "Method declared directly inside a `type` or `enum` body; move it to an `impl` block."
            }
            Self::MemberTerminator => "Declaration member is missing a terminating semicolon.",
            Self::SeparatorAfterBody => {
                "Extra separator follows a block body that already ends its member or arm."
            }
            Self::ListSeparator => "List elements are missing a comma separator.",
            Self::ActorFieldBinding => {
                "Actor state field must be introduced with `let` or `var`."
            }
            Self::LegacyPathSeparator => {
                "Retired `::` path separator used; write `.` instead."
            }
            Self::LegacyTurbofish => {
                "Retired `::<...>` turbofish syntax used; write `<...>` instead."
            }
            Self::ImportGlobRemoved => {
                "Retired glob import (`*`) used; name the imported items explicitly."
            }
            Self::UnitFailsArrow => {
                "Failing function spelled `-> () fails E`; omit `-> ()` and write `fails E`."
            }
            Self::LegacySerialSpelling => {
                "Retired `#[json(..)]` / `#[yaml(..)]` attribute or modifier; use `#[serial(..)]`."
            }
            Self::RaceRemoved => "Use `select` for first completion or `std.concurrency.first_ok` for first success.",
            Self::LegacySpawnArgs => {
                "`spawn` arguments used parentheses; write `spawn A { k: v }` with braces."
            }
            Self::SupervisorPoolRetired => "The `pool` declaration and `simple_one_for_one` strategy are retired. Use `children` under an ordinary restart strategy.",
            Self::SupervisorSetTemplate => "A `children` key template requires a `count:` clause.",
            Self::LegacyChildArgs => {
                "Supervisor `child` arguments used parentheses; write `child c: A { k: v }` with braces."
            }
            Self::LegacyEventHead => {
                "Machine transition head bound event fields in parentheses; use braces `on E { ... }:`."
            }
            Self::EmptyKeyBraces => "Empty key list wrote `{}`; omit empty braces.",
            Self::SpawnBase => "`spawn` does not accept `..base` record spread syntax.",
            Self::UnexpectedToken { .. } => "Encountered a token different from what the grammar expected.",
            Self::UnexpectedEof => "Input ended before the current syntactic form was complete.",
            Self::InvalidLiteral => "Numeric, character, byte, or string literal is malformed.",
            Self::InvalidToken => "Source text does not form a valid Hew lexical token.",
            Self::MissingExpression { .. } => "Expected an expression at this position.",
            Self::InvalidPattern { .. } => "Expected a valid pattern at this position.",
            Self::LegacyPrivateCapture => {
                "Retired explicit capture mutability prefix; capture mutability is inferred."
            }
            Self::ClosurePipeSyntax => "Closure parameter list `|...|` is malformed or incomplete.",
            Self::ForAwait => "Retired `for await` syntax; `for` awaits items on its own.",
            Self::DuplicateParameter => "Declaration defines two parameters with the same name.",
            Self::WildcardValue => "`_` was read as a value; `_` may only discard a binding.",
            Self::DuplicateRecordBase => "Record literal specifies more than one `..base` spread.",
            Self::MetadataParentheses => "`with` requires parentheses around the metadata bindings.",
            Self::ReservedName => "Reserved keyword was used as a declaration identifier.",
            Self::BorrowOutsideExtern => {
                "`&T` was written outside an `extern` function signature."
            }
            Self::AttributeArgument => {
                "Attribute carries an invalid literal, arity, or named argument."
            }
            Self::DeferredDeclType => "Deferred declaration syntax used an unsupported type form.",
            Self::DeferredDeclPattern => {
                "Deferred declaration syntax used an unsupported pattern form."
            }
            Self::Other => "General syntax error without a dedicated structured variant.",
        }
    }

    /// Construct one representative value for every [`ParseDiagnosticKind`]
    /// variant, in declaration order, for exhaustive checks and generated docs.
    #[must_use]
    pub fn all_sample_variants() -> Vec<Self> {
        vec![
            Self::TypeMethodInDecl,
            Self::ReservedName,
            Self::MemberTerminator,
            Self::SeparatorAfterBody,
            Self::ListSeparator,
            Self::ActorFieldBinding,
            Self::LegacyPathSeparator,
            Self::LegacyTurbofish,
            Self::ImportGlobRemoved,
            Self::UnitFailsArrow,
            Self::LegacySerialSpelling,
            Self::RaceRemoved,
            Self::LegacySpawnArgs,
            Self::LegacyChildArgs,
            Self::SupervisorPoolRetired,
            Self::SupervisorSetTemplate,
            Self::LegacyEventHead,
            Self::EmptyKeyBraces,
            Self::SpawnBase,
            Self::UnexpectedToken {
                expected: ";".into(),
                got: "}".into(),
            },
            Self::UnexpectedEof,
            Self::InvalidLiteral,
            Self::InvalidToken,
            Self::MissingExpression { got: ";".into() },
            Self::InvalidPattern { got: ";".into() },
            Self::LegacyPrivateCapture,
            Self::ClosurePipeSyntax,
            Self::ForAwait,
            Self::DuplicateParameter,
            Self::WildcardValue,
            Self::DuplicateRecordBase,
            Self::MetadataParentheses,
            Self::BorrowOutsideExtern,
            Self::AttributeArgument,
            Self::DeferredDeclType,
            Self::DeferredDeclPattern,
            Self::Other,
        ]
    }
}

#[derive(Debug, Clone)]
pub struct ParseError {
    /// Exact fix alternatives produced with the diagnostic.
    pub fixes: Vec<crate::diagnostic::DiagnosticFix>,
    pub message: String,
    pub span: Span,
    /// Optional actionable suggestion for fixing the error.
    pub hint: Option<String>,
    pub severity: Severity,
    /// Structured discriminant that clients can use without re-parsing `message`.
    pub kind: ParseDiagnosticKind,
}

#[derive(Debug, Clone)]
pub struct ParseResult {
    pub program: Program,
    pub errors: Vec<ParseError>,
    /// Byte starts of `fails` and `return error` markers admitted by this parse.
    pub contextual_keyword_starts: Vec<usize>,
    /// Source the parser skipped while recovering from an error. No AST node
    /// covers it, so no later stage has facts for its names.
    pub recovered_spans: Vec<Span>,
}

// ── Public API ──

/// Parse a Hew source file into an AST with error reporting.
#[must_use]
pub fn parse(source: &str) -> ParseResult {
    let mut parser = Parser::new(source);
    let program = parser.parse_program();
    ParseResult {
        program,
        errors: parser.errors,
        contextual_keyword_starts: parser.contextual_keyword_starts,
        recovered_spans: parser.recovered_spans,
    }
}

/// Parse a Hew program from an already-lexed token stream.
///
/// Every span indexes `source`, but the tokens need not follow its order: a
/// host that runs a script as a program supplies the entry function around the
/// author's statements while each of those keeps its own position.
#[must_use]
pub fn parse_tokens(source: &str, raw_tokens: &[(Token<'_>, hew_lexer::Span)]) -> ParseResult {
    let mut parser = Parser::from_tokens(source, 0, Arc::default(), raw_tokens);
    let program = parser.parse_program();
    ParseResult {
        program,
        errors: parser.errors,
        contextual_keyword_starts: parser.contextual_keyword_starts,
        recovered_spans: parser.recovered_spans,
    }
}

pub use attributes::{
    is_builtin_attribute, is_substrate_attribute, is_valid_receive_attribute, SUBSTRATE_ATTRIBUTES,
};

#[cfg(test)]
mod diagnostic_kind_totality_tests {
    use rustc_hash::FxHashSet as HashSet;

    use super::ParseDiagnosticKind;

    #[test]
    fn every_parse_diagnostic_kind_has_unique_code_and_summary() {
        let mut seen = HashSet::default();
        for kind in ParseDiagnosticKind::all_sample_variants() {
            let code = kind.as_kind_str();
            assert!(!code.is_empty(), "empty code for {kind:?}");
            assert!(
                !code.chars().any(char::is_whitespace) && !code.contains('{'),
                "parse diagnostic code must be a canonical token: {code:?}"
            );
            assert!(
                seen.insert(code),
                "duplicate parse diagnostic code {code:?}"
            );
            assert!(
                !kind.doc_summary().trim().is_empty(),
                "missing doc summary for parse code {code}"
            );
        }
    }
}
