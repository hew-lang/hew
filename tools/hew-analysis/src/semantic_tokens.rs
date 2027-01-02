//! Semantic token analysis for Hew source code.
//!
//! Produces absolute byte-offset tokens from lexer output; the caller converts
//! them to the protocol's delta-encoded UTF-16 form.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use hew_lexer::{Span, Token};
use hew_parser::contextual::{ContextualPosition, CONTEXTUAL_WORDS};
use hew_parser::ParseResult;
use hew_types::check::scope::Resolution;
use hew_types::{DeclarationKind, Ty, TypeCheckOutput};

use crate::describe::Viewed;
use crate::{token_modifiers, token_types, OffsetSpan, SemanticToken};

/// Classify a single lexer token into a semantic token type index.
fn classify_token(token: &Token<'_>) -> Option<u32> {
    if token.is_keyword() {
        return Some(token_types::KEYWORD);
    }
    if token.is_operator() {
        return Some(token_types::OPERATOR);
    }
    match token {
        Token::Integer(_) | Token::Float(_) | Token::Duration(_) => Some(token_types::NUMBER),
        Token::StringLit(_)
        | Token::RawString(_)
        | Token::InterpolatedString(_)
        | Token::RegexLiteral(_)
        | Token::CharLit(_)
        | Token::ByteStringLit(_) => Some(token_types::STRING),

        Token::Identifier(_) | Token::Label(_) => Some(token_types::VARIABLE),

        // Doc comments are tokens, unlike regular comments.
        Token::DocComment(_) | Token::InnerDocComment(_) => Some(token_types::COMMENT),

        _ => None,
    }
}

/// Keywords that introduce a named declaration — the identifier immediately
/// following one of these tokens is a declaration site.
fn is_function_decl_context(prev: Option<&Token<'_>>) -> bool {
    matches!(prev, Some(Token::Fn | Token::Receive))
}

fn is_type_decl_context(prev: Option<&Token<'_>>) -> bool {
    prev.is_some_and(Token::is_type_decl_keyword)
}

/// Whether the previous token (`:` or `->`) makes the next identifier likely a type name.
fn is_type_annotation_context(prev: Option<&Token<'_>>) -> bool {
    matches!(prev, Some(Token::Colon | Token::Arrow | Token::Is))
}

/// Build semantic tokens from Hew source code alone.
///
/// Returns a list of [`SemanticToken`] values with **absolute byte offsets**
/// (`start` is a byte offset into `source`, `length` is in bytes).  The token
/// type and modifier fields use the constants from [`crate::token_types`] and
/// [`crate::token_modifiers`]. With no checker output, identifiers are
/// classified by the lexical shape around them.
#[must_use]
pub fn build_semantic_tokens(source: &str) -> Vec<SemanticToken> {
    build_tokens(source, &hew_parser::parse(source), None)
}

/// Build tokens from the parser's and checker's facts for the same source
/// snapshot. The parser decides which words are syntax; the checker's
/// resolutions decide what each name is.
#[must_use]
pub fn build_semantic_tokens_with_analysis(
    source: &str,
    parsed: &ParseResult,
    type_output: Option<&TypeCheckOutput>,
) -> Vec<SemanticToken> {
    build_tokens(source, parsed, type_output)
}

/// What the checker published for the name starting at each offset of the
/// open file.
struct NameFacts<'a> {
    viewed: Viewed<'a>,
    /// The resolution of the narrowest segment starting there, with its end.
    resolutions: HashMap<usize, (usize, Resolution)>,
    /// Starts of written type annotations. A builtin type has no resolution of
    /// its own, but the checker resolved the annotation that spells it.
    annotations: HashSet<usize>,
    /// Starts of a trait receiver written `self`: the checker resolves it to
    /// the `Self` binder, though the token names the receiver value.
    receivers: HashSet<usize>,
    parameters: HashSet<hew_types::env::TypeBindingId>,
    /// The names of this file's own declarations.
    declared: HashSet<&'a str>,
    /// The import statements.
    imports: Vec<Span>,
}

fn name_facts<'a>(
    source: &'a str,
    parsed: &'a ParseResult,
    output: &'a TypeCheckOutput,
) -> NameFacts<'a> {
    let mut resolutions: HashMap<usize, (usize, Resolution)> = HashMap::default();
    for (key, resolution) in &output.resolutions {
        if key.module_idx != 0 || key.start >= key.end {
            continue;
        }
        resolutions
            .entry(key.start)
            .and_modify(|entry| {
                if key.end < entry.0 {
                    *entry = (key.end, *resolution);
                }
            })
            .or_insert((key.end, *resolution));
    }
    let mut annotations = HashSet::default();
    let mut receivers = HashSet::default();
    for (key, ty) in &output.resolved_annotation_types {
        if key.module_idx != 0 || key.start >= key.end {
            continue;
        }
        annotations.insert(key.start);
        if let (hew_types::ResolvedTy::TypeParam { name }, Some(written)) =
            (ty, source.get(key.start..key.end))
        {
            if name.is_receiver() && name.spelling.as_str() != written.trim_end() {
                receivers.insert(key.start);
            }
        }
    }
    let parameters = crate::identity::parameters(parsed)
        .into_iter()
        .filter_map(|parameter| resolutions.get(&parameter.name_span.start))
        .filter_map(|(_, resolution)| match resolution {
            Resolution::Local(binding) => Some(*binding),
            _ => None,
        })
        .collect();
    let imports = parsed
        .program
        .items
        .iter()
        .filter(|(item, _)| matches!(item, hew_parser::ast::Item::Import(_)))
        .map(|(_, span)| Span {
            start: span.start,
            end: span.end,
        })
        .collect();
    let defs = &output.defs;
    let declared = defs
        .ids()
        .filter(|id| {
            defs.site(*id)
                .is_some_and(|site| site.module() == output.viewed_source())
        })
        .map(|id| defs.name(id).as_str())
        .collect();
    NameFacts {
        viewed: Viewed {
            read: None,
            source,
            parsed,
            output,
        },
        resolutions,
        annotations,
        receivers,
        parameters,
        declared,
        imports,
    }
}

/// The token kind and modifiers of a name in code the checker read.
fn checked_name_kind(
    facts: &NameFacts,
    name: &str,
    span: OffsetSpan,
    prev: Option<&Token<'_>>,
    next: Option<&Token<'_>>,
) -> (u32, u32) {
    if facts.receivers.contains(&span.start) {
        return (token_types::PARAMETER, 0);
    }
    let resolved = facts
        .resolutions
        .get(&span.start)
        .map(|(_, resolution)| *resolution);
    // `left` in `Pair { left: 1 }`, or in the declaration of its variant.
    if resolved.is_none()
        && matches!(next, Some(Token::Colon))
        && !matches!(prev, Some(Token::Let | Token::Var | Token::Const))
    {
        return (token_types::PROPERTY, 0);
    }
    let imported = facts
        .imports
        .iter()
        .any(|import| import.start <= span.start && span.end <= import.end);
    let named = || facts.viewed.named(name, span);
    let (kind, modifiers) = if let Some(resolution) =
        resolved.or_else(|| (imported || facts.declared.contains(name)).then(named)?)
    {
        resolution_kind(facts, resolution)
    } else if facts.annotations.contains(&span.start) {
        (token_types::TYPE, 0)
    } else if imported {
        (token_types::NAMESPACE, 0)
    } else {
        (token_types::VARIABLE, 0)
    };
    // A call names a function, whatever else the checker could publish about
    // it: builtins have no declaration of their own.
    match (kind, next, prev) {
        (
            token_types::VARIABLE | token_types::PARAMETER,
            Some(Token::LeftParen),
            Some(Token::Dot),
        ) => (token_types::METHOD, modifiers),
        (token_types::VARIABLE | token_types::PARAMETER, Some(Token::LeftParen), _) => {
            (token_types::FUNCTION, modifiers)
        }
        _ => (kind, modifiers),
    }
}

/// The token kind and modifiers a resolved name has.
fn resolution_kind(facts: &NameFacts, resolution: Resolution) -> (u32, u32) {
    let kind = match resolution {
        Resolution::Nominal(_) | Resolution::Builtin(_) => token_types::TYPE,
        Resolution::Param(_) => token_types::TYPE_PARAMETER,
        Resolution::Local(binding) if facts.parameters.contains(&binding) => token_types::PARAMETER,
        Resolution::Local(_) => token_types::VARIABLE,
        Resolution::Module(_) => token_types::NAMESPACE,
        Resolution::Variant(..) => token_types::ENUM_MEMBER,
        Resolution::Field(..) => token_types::PROPERTY,
        Resolution::Member(_) => token_types::METHOD,
        Resolution::Def(id) => match facts.viewed.output.defs.kind(id) {
            DeclarationKind::Const => {
                return (token_types::VARIABLE, token_modifiers::READONLY);
            }
            DeclarationKind::Variant
            | DeclarationKind::MachineState
            | DeclarationKind::MachineEvent => token_types::ENUM_MEMBER,
            DeclarationKind::Type
            | DeclarationKind::TypeAlias
            | DeclarationKind::Record
            | DeclarationKind::Trait
            | DeclarationKind::CallableType
            | DeclarationKind::Actor
            | DeclarationKind::ActorRequestType
            | DeclarationKind::ActorResponseType
            | DeclarationKind::ActorStreamType
            | DeclarationKind::Supervisor
            | DeclarationKind::Machine
            | DeclarationKind::MachineEventType
            | DeclarationKind::RequestProtocol => token_types::TYPE,
            _ => token_types::FUNCTION,
        },
    };
    (kind, 0)
}

/// Classify an identifier by the tokens around it. This is the whole story
/// when no checker output exists.
fn lexical_identifier_kind(name: &str, prev: Option<&Token<'_>>, next: Option<&Token<'_>>) -> u32 {
    if is_function_decl_context(prev) {
        return token_types::FUNCTION;
    }
    if is_type_decl_context(prev) {
        return token_types::TYPE;
    }
    if Ty::is_well_known_type_name(name)
        || (is_type_annotation_context(prev) && name.starts_with(|c: char| c.is_ascii_uppercase()))
    {
        return token_types::TYPE;
    }
    if matches!(next, Some(Token::LeftParen)) {
        return token_types::FUNCTION;
    }
    token_types::VARIABLE
}

/// Source the checker never sees: macro declarations, whose templates are
/// token trees until a call expands them, and source the parser skipped while
/// recovering from an error.
fn unchecked_ranges(parsed: &ParseResult) -> Vec<std::ops::Range<usize>> {
    parsed
        .program
        .items
        .iter()
        .filter(|(item, _)| matches!(item, hew_parser::ast::Item::Macro(_)))
        .map(|(_, span)| span.clone())
        .chain(parsed.recovered_spans.iter().cloned())
        .collect()
}

/// Whether the contextual table lets an editor without a parser colour this
/// spelling as a keyword wherever it appears.
fn is_anywhere_word(name: &str) -> bool {
    CONTEXTUAL_WORDS
        .iter()
        .any(|entry| entry.position == ContextualPosition::Anywhere && entry.word == name)
}

/// The tokens of `source`, with each f-string split into the tokens of its
/// interpolations and, as `None`, the text around them.
fn tokens_and_text(source: &str) -> Vec<(Option<Token<'_>>, Span)> {
    let mut code = hew_lexer::lex_with_interpolations(source)
        .into_iter()
        .peekable();
    let mut out = Vec::new();
    for (token, span) in hew_lexer::lex(source) {
        if !matches!(token, Token::InterpolatedString(_)) {
            code.next();
            out.push((Some(token), span));
            continue;
        }
        let mut text = span.start;
        let add_text = |out: &mut Vec<_>, start: usize, end: usize| {
            if !source[start..end].trim().is_empty() {
                out.push((None, Span { start, end }));
            }
        };
        while let Some((token, inner)) = code.next_if(|(_, inner)| inner.start < span.end) {
            add_text(&mut out, text, inner.start);
            text = inner.end;
            out.push((Some(token), inner));
        }
        add_text(&mut out, text, span.end);
    }
    out
}

fn build_tokens(
    source: &str,
    parsed: &ParseResult,
    type_output: Option<&TypeCheckOutput>,
) -> Vec<SemanticToken> {
    let lexer_tokens = tokens_and_text(source);
    let contextual_starts: HashSet<usize> =
        parsed.contextual_keyword_starts.iter().copied().collect();
    let facts = type_output.map(|output| name_facts(source, parsed, output));
    let unchecked = unchecked_ranges(parsed);
    let mut result = Vec::new();

    for (i, (token, span)) in lexer_tokens.iter().enumerate() {
        let Some(token) = token else {
            result.push(SemanticToken {
                start: span.start,
                length: span.end - span.start,
                token_type: token_types::STRING,
                modifiers: 0,
            });
            continue;
        };
        let Some(mut token_type) = classify_token(token) else {
            continue;
        };
        let prev = i
            .checked_sub(1)
            .and_then(|idx| lexer_tokens[idx].0.as_ref());
        let next = lexer_tokens.get(i + 1).and_then(|(next, _)| next.as_ref());
        let mut modifiers: u32 = 0;
        if let Token::Identifier(name) = token {
            let word = OffsetSpan {
                start: span.start,
                end: span.end,
            };
            token_type = if contextual_starts.contains(&span.start) {
                token_types::KEYWORD
            } else if is_function_decl_context(prev) {
                match facts
                    .as_ref()
                    .and_then(|facts| facts.viewed.named(name, word))
                {
                    Some(Resolution::Member(_)) => token_types::METHOD,
                    _ => token_types::FUNCTION,
                }
            } else if is_type_decl_context(prev) {
                token_types::TYPE
            } else if unchecked.iter().any(|range| range.contains(&span.start)) {
                // Neither the parser nor the checker reads this text as code.
                // Colour it the way an editor without a parser does.
                if is_anywhere_word(name) {
                    token_types::KEYWORD
                } else {
                    lexical_identifier_kind(name, prev, next)
                }
            } else if let Some(facts) = &facts {
                let (kind, more) = checked_name_kind(facts, name, word, prev, next);
                modifiers = more;
                kind
            } else {
                lexical_identifier_kind(name, prev, next)
            };
        } else if let (true, Some(facts)) =
            (hew_parser::parser::Parser::is_ident_token(token), &facts)
        {
            // A contextual keyword written as a name (`let after = 0`) is the
            // name when the checker resolved exactly that span.
            if let Some((end, resolution)) = facts.resolutions.get(&span.start) {
                if *end == span.end {
                    (token_type, modifiers) = resolution_kind(facts, *resolution);
                }
            }
        }

        let length = span.end - span.start;

        if matches!(token, Token::Identifier(_)) {
            if prev.is_some_and(Token::is_decl_keyword) {
                modifiers |= token_modifiers::DECLARATION;
            }
            if matches!(prev, Some(Token::Const)) {
                modifiers |= token_modifiers::READONLY;
            }
        }

        // Mark labels at definition sites ('label:) with DECLARATION modifier.
        if matches!(token, Token::Label(_)) && matches!(next, Some(Token::Colon)) {
            modifiers |= token_modifiers::DECLARATION;
        }

        result.push(SemanticToken {
            start: span.start,
            length,
            token_type,
            modifiers,
        });
    }

    // Regular comments are skipped by the lexer and live in the gaps between
    // tokens (which hold only whitespace and comments), so scan each gap.
    let mut prev_end = 0usize;
    for (_, span) in &lexer_tokens {
        scan_comments(source, prev_end, span.start, &mut result);
        if span.end > prev_end {
            prev_end = span.end;
        }
    }
    scan_comments(source, prev_end, source.len(), &mut result);

    result.sort_by_key(|token| token.start);
    result
}

/// Emit COMMENT tokens for `//` line comments and `/* */` (nestable) block
/// comments in `source[start..end]`. The range is a gap between lexer tokens,
/// so it contains only whitespace and comments — there are no string literals
/// to confuse `//` / `/*` detection. Offsets are absolute byte offsets.
fn scan_comments(source: &str, start: usize, end: usize, out: &mut Vec<SemanticToken>) {
    let bytes = source.as_bytes();
    let end = end.min(bytes.len());
    let mut i = start;
    while i < end {
        if bytes[i] == b'/' && i + 1 < end && bytes[i + 1] == b'/' {
            let mut j = i + 2;
            while j < end && bytes[j] != b'\n' {
                j += 1;
            }
            out.push(SemanticToken {
                start: i,
                length: j - i,
                token_type: token_types::COMMENT,
                modifiers: 0,
            });
            i = j;
        } else if bytes[i] == b'/' && i + 1 < end && bytes[i + 1] == b'*' {
            let mut depth = 1usize;
            let mut j = i + 2;
            while j < end && depth > 0 {
                if j + 1 < end && bytes[j] == b'/' && bytes[j + 1] == b'*' {
                    depth += 1;
                    j += 2;
                } else if j + 1 < end && bytes[j] == b'*' && bytes[j + 1] == b'/' {
                    depth -= 1;
                    j += 2;
                } else {
                    j += 1;
                }
            }
            out.push(SemanticToken {
                start: i,
                length: j - i,
                token_type: token_types::COMMENT,
                modifiers: 0,
            });
            i = j;
        } else {
            i += 1;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn failure_words_keep_their_callable_and_expression_context() {
        use token_types::{FUNCTION, KEYWORD, VARIABLE};

        let source = r#"// Erreur 🧪
fn fails() {}
fn convert(f: fn(i64) -> i64 fails string) fails string {
    let fails = 4;
    let error = "failed";
    let fail = |value: i64| -> i64 fails string {
        if value == fails { return /* context */ error "unlucky"; }
        value
    };
    if fails == 4 { return error error; }
}
fn ordinary(error: i64) -> i64 { return error; }
gen fn countdown() -> i64 fails string {
    yield 1;
    return error "closed";
}
"#;
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let tokens = build_semantic_tokens(source);
        assert_eq!(
            tokens,
            build_semantic_tokens_with_analysis(source, &parsed, None)
        );

        let kinds: Vec<_> = tokens
            .iter()
            .filter(|token| {
                matches!(
                    &source[token.start..token.start + token.length],
                    "fails" | "error"
                )
            })
            .map(|token| token.token_type)
            .collect();
        assert_eq!(
            kinds,
            [
                FUNCTION, KEYWORD, KEYWORD, VARIABLE, VARIABLE, KEYWORD, VARIABLE, KEYWORD,
                VARIABLE, KEYWORD, VARIABLE, VARIABLE, VARIABLE, KEYWORD, KEYWORD,
            ]
        );
    }

    #[test]
    fn an_unfinished_failure_clause_keeps_its_keyword() {
        let source = "fn read() -> i64 fails";
        let parsed = hew_parser::parse(source);
        assert!(!parsed.errors.is_empty());
        let tokens = build_semantic_tokens_with_analysis(source, &parsed, None);
        let marker = tokens.last().expect("failure marker token");
        assert_eq!(&source[marker.start..marker.start + marker.length], "fails");
        assert_eq!(marker.token_type, token_types::KEYWORD);
    }

    #[test]
    fn private_is_only_a_keyword_at_record_field_modifiers() {
        let source = r"// Cache créés
type Slot {
    private /* module only */ value: i64;
    private: i64;
}
type Other { private private: i64; }
fn private(slot: Slot) -> i64 { slot.private }
enum Mode { Ready { private: i64; } }
";
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let tokens = build_semantic_tokens(source);
        assert_eq!(
            tokens,
            build_semantic_tokens_with_analysis(source, &parsed, None)
        );

        let kinds: Vec<_> = tokens
            .iter()
            .filter(|token| &source[token.start..token.start + token.length] == "private")
            .map(|token| token.token_type)
            .collect();
        assert_eq!(
            kinds,
            [
                token_types::KEYWORD,
                token_types::VARIABLE,
                token_types::KEYWORD,
                token_types::VARIABLE,
                token_types::FUNCTION,
                token_types::VARIABLE,
                token_types::VARIABLE,
            ]
        );
    }

    #[test]
    fn source_tokens_recognize_private_fields_with_contextual_names() {
        let source = "type Slot { private state: i64; }";
        let tokens = build_semantic_tokens(source);
        let modifier = tokens
            .iter()
            .find(|token| &source[token.start..token.start + token.length] == "private")
            .expect("private modifier token");
        assert_eq!(modifier.token_type, token_types::KEYWORD);
    }

    #[test]
    fn let_statement_tokens() {
        let tokens = build_semantic_tokens("let x = 42;");
        assert!(!tokens.is_empty());
        assert_eq!(tokens[0].token_type, token_types::KEYWORD);
        assert_eq!(tokens[0].start, 0);
        assert_eq!(tokens[0].length, 3);
        assert_eq!(tokens[1].token_type, token_types::VARIABLE);
        assert_eq!(tokens[1].start, 4);
        assert_eq!(tokens[1].length, 1);
        assert_ne!(
            tokens[1].modifiers & token_modifiers::DECLARATION,
            0,
            "x should have DECLARATION modifier"
        );
    }

    #[test]
    fn line_and_block_comments_are_emitted() {
        let source = "// hi\nlet x = 1; /* mid */\n/* multi\nline */ fn f() {}";
        let tokens = build_semantic_tokens(source);
        let comments: Vec<_> = tokens
            .iter()
            .filter(|t| t.token_type == token_types::COMMENT)
            .collect();
        // `// hi`, `/* mid */`, and the multi-line `/* multi\nline */`.
        assert_eq!(comments.len(), 3, "expected three comment tokens");
        // Tokens stay sorted by absolute start offset.
        assert!(tokens.windows(2).all(|w| w[0].start <= w[1].start));
        // First comment covers exactly `// hi`.
        assert_eq!(comments[0].start, 0);
        assert_eq!(comments[0].length, 5);
    }

    #[test]
    fn slash_in_string_is_not_a_comment() {
        // A `//` inside a string literal must not be treated as a comment, and
        // division `/` stays an operator — neither lands in a token gap.
        let tokens = build_semantic_tokens("let s = \"a // b\"; let q = 6 / 2;");
        assert!(
            tokens.iter().all(|t| t.token_type != token_types::COMMENT),
            "no comment tokens expected"
        );
    }

    #[test]
    fn const_gets_readonly_modifier() {
        let tokens = build_semantic_tokens("const Y = 1;");
        let y = &tokens[1];
        assert_eq!(y.token_type, token_types::VARIABLE);
        assert_ne!(y.modifiers & token_modifiers::DECLARATION, 0);
        assert_ne!(y.modifiers & token_modifiers::READONLY, 0);
    }

    #[test]
    fn async_is_a_variable_identifier() {
        let tokens = build_semantic_tokens("let async = 1;");
        let async_tok = tokens.iter().find(|token| token.start == 4).unwrap();
        assert_eq!(async_tok.token_type, token_types::VARIABLE);
    }

    #[test]
    fn function_and_type_declarations() {
        let tokens = build_semantic_tokens("fn calc(v: i32) -> i32 { v }");
        let calc = tokens.iter().find(|t| t.start == 3).unwrap();
        assert_eq!(calc.token_type, token_types::FUNCTION);
    }

    #[test]
    fn nominal_type_declaration_name_is_type_and_declaration() {
        let source = "type Point {\n    x: i32;\n    y: i32;\n}\n";
        let point = build_semantic_tokens(source)
            .into_iter()
            .find(|t| &source[t.start..t.start + t.length] == "Point")
            .expect("Point should produce a token");
        assert_eq!(point.token_type, token_types::TYPE);
        assert_ne!(point.modifiers & token_modifiers::DECLARATION, 0);
    }

    #[test]
    fn machine_state_name_gets_declaration_modifier() {
        let source = "machine Traffic { state Red {} }";
        let red = build_semantic_tokens(source)
            .into_iter()
            .find(|t| &source[t.start..t.start + t.length] == "Red")
            .expect("Red should produce a token");
        assert_eq!(red.token_type, token_types::VARIABLE);
        assert_ne!(red.modifiers & token_modifiers::DECLARATION, 0);
    }

    #[test]
    fn param_type_annotation_classified_as_type() {
        let tokens = build_semantic_tokens("fn f(x: i32) {}");
        let i32_tok = tokens.iter().find(|t| t.start == 8).unwrap();
        assert_eq!(
            i32_tok.token_type,
            token_types::TYPE,
            "i32 in parameter type should be TYPE"
        );
    }

    #[test]
    fn return_type_classified_as_type() {
        let tokens = build_semantic_tokens("fn f() -> f64 { 0.0 }");
        let f64_tok = tokens
            .iter()
            .find(|t| {
                t.token_type == token_types::TYPE
                    && &"fn f() -> f64 { 0.0 }"[t.start..t.start + t.length] == "f64"
            })
            .expect("f64 return type should be classified as TYPE");
        assert_eq!(f64_tok.token_type, token_types::TYPE);
    }

    #[test]
    fn let_type_annotation_classified_as_type() {
        let tokens = build_semantic_tokens("let x: u8 = 0;");
        let u8_tok = tokens
            .iter()
            .find(|t| {
                let text = &"let x: u8 = 0;"[t.start..t.start + t.length];
                text == "u8"
            })
            .expect("u8 type annotation should produce a token");
        assert_eq!(
            u8_tok.token_type,
            token_types::TYPE,
            "u8 in let type annotation should be TYPE"
        );
    }

    #[test]
    fn user_type_after_colon_classified_as_type() {
        let tokens = build_semantic_tokens("fn f(p: Point) {}");
        let point_tok = tokens
            .iter()
            .find(|t| {
                let text = &"fn f(p: Point) {}"[t.start..t.start + t.length];
                text == "Point"
            })
            .expect("Point type should produce a token");
        assert_eq!(
            point_tok.token_type,
            token_types::TYPE,
            "PascalCase identifier after `:` should be TYPE"
        );
    }

    #[test]
    fn lowercase_identifier_after_colon_stays_variable() {
        // In struct init or named args, `name: value` — value stays VARIABLE
        let source = "fn f() { let x = Foo { name: val }; }";
        let tokens = build_semantic_tokens(source);
        let val_tok = tokens
            .iter()
            .find(|t| &source[t.start..t.start + t.length] == "val")
            .expect("val should produce a token");
        assert_eq!(
            val_tok.token_type,
            token_types::VARIABLE,
            "lowercase identifier after `:` in struct init should stay VARIABLE"
        );
    }

    #[test]
    fn all_primitive_types_classified() {
        for (ty, _) in hew_types::ty::PRIMITIVE_ALIASES.iter().filter(|(name, _)| {
            hew_types::Ty::from_name(name)
                .is_some_and(|ty| !matches!(ty, hew_types::Ty::Unit | hew_types::Ty::Never))
        }) {
            let source = format!("fn f(x: {ty}) {{}}");
            let tokens = build_semantic_tokens(&source);
            let ty_tok = tokens
                .iter()
                .find(|t| &source[t.start..t.start + t.length] == *ty)
                .unwrap_or_else(|| panic!("{ty} should produce a token"));
            assert_eq!(
                ty_tok.token_type,
                token_types::TYPE,
                "{ty} should be classified as TYPE"
            );
        }
    }

    #[test]
    fn function_call_classified_as_function() {
        let source = "fn main() { println(\"hello\"); }";
        let tokens = build_semantic_tokens(source);
        let println_tok = tokens
            .iter()
            .find(|t| &source[t.start..t.start + t.length] == "println")
            .expect("println should produce a token");
        assert_eq!(
            println_tok.token_type,
            token_types::FUNCTION,
            "identifier followed by `(` should be classified as FUNCTION"
        );
    }

    #[test]
    fn method_call_classified_as_function() {
        let source = "foo.bar(1)";
        let tokens = build_semantic_tokens(source);
        let bar_tok = tokens
            .iter()
            .find(|t| &source[t.start..t.start + t.length] == "bar")
            .expect("bar should produce a token");
        assert_eq!(
            bar_tok.token_type,
            token_types::FUNCTION,
            "method call should be classified as FUNCTION"
        );
    }

    #[test]
    fn variable_without_parens_stays_variable() {
        let source = "let x = y;";
        let tokens = build_semantic_tokens(source);
        let y_tok = tokens
            .iter()
            .find(|t| &source[t.start..t.start + t.length] == "y")
            .expect("y should produce a token");
        assert_eq!(
            y_tok.token_type,
            token_types::VARIABLE,
            "plain variable should stay VARIABLE"
        );
    }

    #[test]
    fn char_and_byte_string_literals_are_classified_as_strings() {
        let source = "let c = 'a'; let bytes = b\"hi\";";
        let tokens = build_semantic_tokens(source);
        for literal in ["'a'", "b\"hi\""] {
            let token = tokens
                .iter()
                .find(|t| &source[t.start..t.start + t.length] == literal)
                .unwrap_or_else(|| panic!("{literal} should produce a token"));
            assert_eq!(
                token.token_type,
                token_types::STRING,
                "{literal} should be classified as STRING"
            );
        }
    }

    #[test]
    fn wrapping_arithmetic_operators_are_classified_as_operators() {
        let source = "let x = a &+ b; let y = a &- b; let z = a &* b;";
        let tokens = build_semantic_tokens(source);
        for op in ["&+", "&-", "&*"] {
            let token = tokens
                .iter()
                .find(|t| &source[t.start..t.start + t.length] == op)
                .unwrap_or_else(|| panic!("{op} should produce a token"));
            assert_eq!(
                token.token_type,
                token_types::OPERATOR,
                "{op} should be classified as OPERATOR"
            );
        }
    }

    #[test]
    fn label_definition_gets_declaration_modifier() {
        // @outer: loop { break @outer; }
        let tokens = build_semantic_tokens("@outer: loop { break @outer; }");
        let labels: Vec<_> = tokens
            .iter()
            .filter(|t| t.token_type == token_types::VARIABLE)
            .collect();
        assert!(
            labels.len() >= 2,
            "expected at least two label tokens, got {}",
            labels.len()
        );
        let def_label = &labels[0];
        assert_ne!(
            def_label.modifiers & token_modifiers::DECLARATION,
            0,
            "label at definition site should have DECLARATION modifier"
        );
        let use_label = &labels[1];
        assert_eq!(
            use_label.modifiers & token_modifiers::DECLARATION,
            0,
            "label at usage site should not have DECLARATION modifier"
        );
    }

    fn checked_tokens(source: &str) -> (Vec<SemanticToken>, hew_parser::ParseResult) {
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let mut checker =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]));
        let output = checker.check_program(&parsed.program);
        let tokens = build_semantic_tokens_with_analysis(source, &parsed, Some(&output));
        (tokens, parsed)
    }

    fn kind_of(source: &str, tokens: &[SemanticToken], text: &str, nth: usize) -> u32 {
        tokens
            .iter()
            .filter(|t| &source[t.start..t.start + t.length] == text)
            .nth(nth)
            .unwrap_or_else(|| panic!("no token {nth} for `{text}`"))
            .token_type
    }

    #[test]
    fn resolutions_decide_type_and_variable() {
        let source = "type Point { x: i32; }\nfn main() { let p = Point { x: 1 }; let Range = 3; let after = 0; let q = Range + after; }\n";
        let (tokens, _) = checked_tokens(source);
        // Constructing a record names a type; a binding that borrows a
        // builtin's spelling is still a variable.
        assert_eq!(kind_of(source, &tokens, "Point", 1), token_types::TYPE);
        assert_eq!(kind_of(source, &tokens, "Range", 0), token_types::VARIABLE);
        assert_eq!(kind_of(source, &tokens, "Range", 1), token_types::VARIABLE);
        // A contextual keyword used as a name stays a name.
        assert_eq!(kind_of(source, &tokens, "after", 0), token_types::VARIABLE);
        assert_eq!(kind_of(source, &tokens, "after", 1), token_types::VARIABLE);
    }

    #[test]
    fn unresolved_names_do_not_fall_back_to_spelling_with_checker_output() {
        let source = "fn main() { let x = Missing + undefined_call(1); }";
        let parsed = hew_parser::parse(source);
        let mut checker =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]));
        let output = checker.check_program(&parsed.program);
        let tokens = build_semantic_tokens_with_analysis(source, &parsed, Some(&output));
        assert_eq!(
            kind_of(source, &tokens, "Missing", 0),
            token_types::VARIABLE
        );
    }

    #[test]
    fn contextual_words_are_keywords_exactly_where_the_parser_reads_them() {
        let source = r#"
fn take(consume owned: string, consume: i64) -> i64 {
    let f: fn[once, send, suspends](consume string) -> i64 = |consume value: string| 1;
    defer err { }
    let send = 0;
    let nowait = 0;
    let consume = 1;
    let handle = 2;
    let err = 3;
    let waiters = 4;
    let unbounded = 5;
    let capacity = 6;
    let r = work() handle e { 0 };
    consume + handle + err
}
fn work() -> i64 fails string { return error "no"; }
"#;
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let tokens = build_semantic_tokens(source);
        let keyword =
            |text: &str, nth: usize| kind_of(source, &tokens, text, nth) == token_types::KEYWORD;
        // Parsed as syntax.
        assert!(keyword("consume", 0), "parameter modifier");
        assert!(keyword("once", 0));
        assert!(keyword("suspends", 0));
        assert!(keyword("send", 0));
        assert!(keyword("handle", 1), "handle clause");
        assert!(keyword("err", 0), "defer err");
        // Parsed as ordinary names.
        assert!(!keyword("consume", 1), "parameter named consume");
        assert!(!keyword("handle", 0), "binding named handle");
        assert!(!keyword("err", 1), "binding named err");
        assert!(!keyword("send", 1), "binding named send");
        assert!(!keyword("nowait", 0), "binding named nowait");
        assert!(!keyword("waiters", 0), "binding named waiters");
        assert!(!keyword("capacity", 0), "binding named capacity");
        assert!(!keyword("unbounded", 0), "binding named unbounded");
    }

    const CONTEXTUAL_SITES: &str = r#"
import std.restart;

type Slot { private value: i64; }

#[wire]
type Record { added: string @2 repeated; }

actor Counter {
    let n: i64;
    mailbox { capacity: 8; overflow: coalesce(n); fallback: drop_new; }
    receive fn ping(consume msg: string) -> i64 { 1 }
}

actor Bounded {
    mailbox { capacity: 4; waiters: 2; overflow: block; }
    receive fn go() {}
}

actor Unbounded {
    mailbox unbounded;
    receive fn go() {}
}

actor Dropping {
    mailbox { capacity: 4; overflow: drop_old; }
    receive fn go() {}
}

actor Failing {
    let key: i64;
    mailbox { capacity: 4; overflow: coalesce(key); fallback: fail; }
    receive fn go() {}
}

supervisor Root {
    strategy: one_for_one;
    intensity: 5 within 60s;
    backoff: restart.immediate();
    child a: Counter { n: 0 } restart: permanent stop: 1s backoff: restart.immediate();
    child b: Counter { n: 1 } wired_to: { peer: a };
    children ws: Counter { n: 2 } count: 4 max: 8;
}

machine Light {
    events { Tick; Resume; }
    emits { Done; }
    state Off;
    parallel state Both {
        region left {
            initial state Low;
            final state High;
        }
    }
    final state Dead {
        entry { emit Done; }
    }
    always: Off => Dead when false;
    on completion: Both => Dead;
    on Tick: Off => Off reenter;
    on Resume: Dead => Both history;
    default { state }
}

macro forward {
    #[()] $m: method fails => items { fn $m.name() {} }
}

macro double {
    ($e:expr) => expr { $e + $e }
}

fn risky() -> i64 fails string { return error "bad"; }

fn run(original: string) -> i64 fails string {
    defer err { println("failed"); }
    let copy = clone original;
    let r = risky() handle problem { 0 };
    r
}

fn twice(f: fn[once, clone, suspends]() -> i64) -> i64 { 1 }
fn invoke(f: fn[send, nowait]() -> i64) -> i64 { f() }

trait Step { fn[suspends] go(self); }
interface Reader { receive fn read() -> i64; }

fn pick(rx: Stream<i64>) -> i64 {
    let r = select {
        v from rx.recv() => v,
        after 1s => 0,
    };
    scope within 5s { }
    r
}
"#;

    /// Every word in the contextual table is promoted at a site the parser
    /// reads, and nothing outside the lexer and contextual tables is.
    #[test]
    fn every_contextual_site_the_parser_reads_is_a_keyword() {
        let source = CONTEXTUAL_SITES;
        let parsed = hew_parser::parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let tokens = build_semantic_tokens_with_analysis(source, &parsed, None);
        let promoted: std::collections::BTreeSet<&str> = tokens
            .iter()
            .filter(|t| t.token_type == token_types::KEYWORD)
            .map(|t| &source[t.start..t.start + t.length])
            .collect();
        for word in hew_parser::contextual::CONTEXTUAL_WORDS {
            assert!(
                promoted.contains(word.word),
                "`{}` should be promoted: {promoted:?}",
                word.word
            );
        }
        for spelling in &promoted {
            let known = hew_parser::contextual::CONTEXTUAL_WORDS
                .iter()
                .any(|w| w.word == *spelling)
                || hew_lexer::ALL_KEYWORDS.contains(spelling);
            assert!(known, "`{spelling}` is promoted but is in no table");
        }
    }

    #[test]
    fn checker_output_keeps_every_type_and_call_the_lexical_pass_finds() {
        let source = "trait Shape { fn area(self) -> f64; }
type Point { x: i32; y: i32; }
enum Color { Red; Rgb(i64, i64, i64); }
actor Counter { let n: i64; receive fn bump(by: i64) -> i64 { n + by } }
fn id<T: Send>(v: T) -> T { v }
fn show(p: Point, c: Color, d: dyn Shape, v: Vec<i32>, m: HashMap<string, Point>) -> Option<Point> {
    let a: i32 = p.x;
    let b = id<i64>(3);
    let q = Point { x: 1, y: 2 };
    println(\"hi\");
    let n = v.len();
    let c2 = Color.Rgb(1, 2, 3);
    let k = spawn Counter { n: 0 };
    let r: Result<i32, string> = .Ok(1);
    .Some(q)
}
impl Point { fn sum(self) -> i32 { self.x + self.y } }
fn main() { let p = Point { x: 1, y: 2 }; let t = p.sum(); }
";
        let (checked, _) = checked_tokens(source);
        let lexical = build_semantic_tokens(source);
        assert_eq!(checked.len(), lexical.len());
        for (checked, lexical) in checked.iter().zip(&lexical) {
            let text = &source[lexical.start..lexical.start + lexical.length];
            if matches!(
                lexical.token_type,
                token_types::TYPE | token_types::FUNCTION
            ) {
                let called = source[lexical.start + lexical.length..].starts_with('(');
                assert_eq!(
                    token_types::basic(checked.token_type, called),
                    lexical.token_type,
                    "`{text}` at {} changed kind with checker output",
                    lexical.start
                );
            }
        }
        // The trait receiver is a value, though the checker resolves it to `Self`.
        assert_eq!(kind_of(source, &checked, "self", 0), token_types::PARAMETER);
    }

    #[test]
    fn checker_names_declarations_pattern_paths_and_spawn_targets() {
        let source = "enum Shape { Circle(i64); Square(i64); }
actor Counter { let n: i64; receive fn bump(by: i64) -> i64 { n + by } }
type Pair<T> { first: T; second: T; }
fn first_of<T>(p: Pair<T>) -> T { p.first }
fn area(s: Shape) -> i64 {
    match s {
        Shape.Circle(r) => r * r,
        Shape.Square(w) => w * w,
    }
}
fn main() { let k = spawn Counter { n: 0 }; let p = Pair { first: 1, second: 2 }; }
";
        let (tokens, _) = checked_tokens(source);
        // `type Pair<T>` and `fn first_of<T>` declare their parameters.
        assert_eq!(
            kind_of(source, &tokens, "T", 0),
            token_types::TYPE_PARAMETER
        );
        assert_eq!(
            kind_of(source, &tokens, "T", 3),
            token_types::TYPE_PARAMETER
        );
        // The enum named by a variant pattern's path.
        assert_eq!(kind_of(source, &tokens, "Shape", 2), token_types::TYPE);
        assert_eq!(kind_of(source, &tokens, "Shape", 3), token_types::TYPE);
        // The actor a spawn names.
        assert_eq!(kind_of(source, &tokens, "Counter", 1), token_types::TYPE);
    }

    #[test]
    fn machine_event_payload_annotations_are_types() {
        let source = "type Visitor { name: string; }
machine Door {
    events {
        Open { by: Visitor; }
        Close;
    }
    state Shut;
    state Ajar { by: Visitor; }
    on Open { by }: Shut => Ajar { by: by }
    on Close: Ajar => Shut;
    default { state }
}
";
        let (tokens, _) = checked_tokens(source);
        // The event payload field's annotation, then the state field's.
        assert_eq!(kind_of(source, &tokens, "Visitor", 1), token_types::TYPE);
        assert_eq!(kind_of(source, &tokens, "Visitor", 2), token_types::TYPE);
        // States and events in a transition header take the kind of the
        // identity the checker published for them, not a lexical guess.
        let parsed = hew_parser::parse(source);
        let output =
            hew_types::Checker::new(hew_types::module_registry::ModuleRegistry::new(vec![]))
                .check_program(&parsed.program);
        let facts = name_facts(source, &parsed, &output);
        for (name, nth) in [
            ("Shut", 1),
            ("Shut", 2),
            ("Ajar", 1),
            ("Ajar", 2),
            ("Open", 1),
        ] {
            let start = source
                .match_indices(name)
                .nth(nth)
                .map(|(start, _)| start)
                .unwrap();
            let (_, resolution) = facts.resolutions[&start];
            assert!(
                matches!(resolution, Resolution::Variant(..)),
                "{name} #{nth}: {resolution:?}"
            );
            assert_eq!(
                kind_of(source, &tokens, name, nth),
                token_types::ENUM_MEMBER
            );
        }
    }

    #[test]
    fn macro_templates_take_lexical_kinds_and_distinctive_keywords() {
        let source = "macro make {
    ($e:expr) => expr { Vec.new().len() + within($e) }
}
fn within(n: i64) -> i64 { n }
fn main() { let p = make!(1); }
";
        let (tokens, _) = checked_tokens(source);
        // The checker never reads a template: its names keep their lexical
        // kinds, and a word an editor colours anywhere is a keyword there too.
        assert_eq!(kind_of(source, &tokens, "Vec", 0), token_types::TYPE);
        assert_eq!(kind_of(source, &tokens, "within", 0), token_types::KEYWORD);
        assert_eq!(kind_of(source, &tokens, "within", 1), token_types::FUNCTION);
        // The rule's expansion category, which the parser reads.
        assert_eq!(kind_of(source, &tokens, "expr", 1), token_types::KEYWORD);
    }

    /// Every name in `source` that has one of the listed kinds, in order.
    fn names_by_kind(source: &str) -> Vec<(String, &'static str)> {
        let (tokens, _) = checked_tokens(source);
        tokens
            .iter()
            .map(|token| {
                (
                    source[token.start..token.start + token.length].to_string(),
                    token_types::LEGEND[token.token_type as usize],
                )
            })
            .collect()
    }

    #[test]
    fn names_show_what_they_denote() {
        let source = "import std.fs;
enum Shape { Dot; Circle(i64); Pair { left: i64; right: i64; } }
fn pair(self_: Shape) -> Shape { Shape.Pair { left: 1, right: 2 } }
type Sized<T> { shape: T; }
const LIMIT: i64 = 3;
trait Area { fn area(self) -> i64; }
impl Area for Shape { fn area(self) -> i64 { LIMIT } }
fn show(sized: Sized<Shape>) -> i64 {
    let shape = Shape.Circle(1);
    match shape { .Dot => 0, .Circle(r) => r + sized.shape.area(), .Pair { left: l, right: r } => l + r }
}
";
        let names = names_by_kind(source);
        let kinds = |name: &str| {
            names
                .iter()
                .filter(|(text, _)| text == name)
                .map(|(_, kind)| *kind)
                .collect::<Vec<_>>()
        };
        assert_eq!(kinds("Dot"), ["enumMember"; 2]);
        assert_eq!(kinds("Circle"), ["enumMember"; 3]);
        assert_eq!(kinds("std"), ["namespace"]);
        assert_eq!(kinds("left"), ["property"; 3]);
        assert_eq!(kinds("T"), ["typeParameter"; 2]);
        assert_eq!(kinds("sized"), ["parameter"; 2]);
        assert_eq!(
            kinds("shape"),
            ["property", "variable", "variable", "property"]
        );
        assert_eq!(kinds("area"), ["method"; 3]);
        assert_eq!(kinds("show"), ["function"]);
        assert_eq!(kinds("LIMIT"), ["variable"; 2]);
    }

    #[test]
    fn code_inside_an_f_string_is_coloured_as_code() {
        let source = "fn show(n: i64) -> string { f\"n: {n + 1}, {f\"é{n}\"}\" }";
        let names = names_by_kind(source);
        let from = names
            .iter()
            .position(|(text, _)| text.starts_with("f\""))
            .unwrap();
        let shown: Vec<_> = names[from..]
            .iter()
            .map(|(text, kind)| (text.as_str(), *kind))
            .collect();
        assert_eq!(
            shown,
            [
                ("f\"n: {", "string"),
                ("n", "parameter"),
                ("+", "operator"),
                ("1", "number"),
                ("}, {f\"é{", "string"),
                ("n", "parameter"),
                ("}\"}\"", "string"),
            ]
        );
    }
}
