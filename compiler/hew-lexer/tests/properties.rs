//! Generated sources and what the lexer must make of them. A source is built
//! together with the tokens it spells, so the generator is the oracle.

use hew_lexer::{
    lex, lex_with_interpolations, LexError, Lexer, Span, Token, ALL_KEYWORDS, DURATION_UNITS,
    KEYWORDS, OPERATORS,
};
use proptest::collection::vec;
use proptest::prelude::*;
use proptest::sample::select;

const DELIMITERS: &[&str] = &["(", ")", "{", "}", "[", "]", ";", ",", ":"];

#[derive(Debug, Clone, Copy, PartialEq)]
enum Kind {
    /// A keyword, operator or delimiter, named by its spelling alone.
    Fixed,
    Name,
    Integer,
    Float,
    Duration,
    Label,
    Text,
    Raw,
    Bytes,
    Regex,
    Interpolated,
    Char,
    Doc,
    InnerDoc,
}

impl Kind {
    fn matches(self, token: &Token<'_>, text: &str) -> bool {
        match (self, token) {
            (Self::Fixed, token) => token.to_string() == format!("`{text}`"),
            (Self::Name, Token::Identifier(got))
            | (Self::Integer, Token::Integer(got))
            | (Self::Float, Token::Float(got))
            | (Self::Duration, Token::Duration(got))
            | (Self::Label, Token::Label(got))
            | (Self::Text, Token::StringLit(got))
            | (Self::Raw, Token::RawString(got))
            | (Self::Bytes, Token::ByteStringLit(got))
            | (Self::Regex, Token::RegexLiteral(got))
            | (Self::Interpolated, Token::InterpolatedString(got))
            | (Self::Char, Token::CharLit(got))
            | (Self::Doc, Token::DocComment(got))
            | (Self::InnerDoc, Token::InnerDocComment(got)) => *got == text,
            _ => false,
        }
    }
}

/// A token's kind with where its text starts and ends.
type Placed = (Kind, usize, usize);

/// Source text, its tokens, and its tokens with each f-string replaced by the
/// tokens of its interpolations.
#[derive(Debug, Clone, Default)]
struct Source {
    text: String,
    tokens: Vec<Placed>,
    expanded: Vec<Placed>,
}

impl Source {
    fn token(kind: Kind, text: String) -> Self {
        let place = (kind, 0, text.len());
        Self {
            text,
            tokens: vec![place],
            expanded: vec![place],
        }
    }

    fn trivia(text: impl Into<String>) -> Self {
        Self {
            text: text.into(),
            ..Self::default()
        }
    }

    fn push(&mut self, next: &Self) {
        let base = self.text.len();
        let moved = |&(kind, start, end): &Placed| (kind, base + start, base + end);
        self.tokens.extend(next.tokens.iter().map(moved));
        self.expanded.extend(next.expanded.iter().map(moved));
        self.text.push_str(&next.text);
    }

    fn join(parts: &[Self]) -> Self {
        let mut joined = Self::default();
        for part in parts {
            joined.push(part);
        }
        joined
    }
}

fn block_comment() -> impl Strategy<Value = String> {
    let text = prop_oneof![
        3 => "[^*/]{0,6}",
        1 => select(vec!["* ", "/ ", "** ", "}", "{", "\""]).prop_map(str::to_owned),
    ];
    text.prop_map(|body| format!("/*{body}*/"))
        .prop_recursive(3, 12, 4, |inner| {
            vec(prop_oneof![inner, "[^*/]{0,6}"], 0..4)
                .prop_map(|parts| format!("/*{}*/", parts.concat()))
        })
}

/// What may stand between two tokens. It starts with a space or a line end, so
/// it separates any two of them.
fn trivia() -> impl Strategy<Value = Source> {
    let more = prop_oneof![
        "[ \t\r\n]{0,3}",
        "// [^\n]{0,8}\n",
        "////[^\n]{0,8}\n",
        block_comment(),
    ];
    (select(vec![" ", "\n", "\r\n", "\t"]), vec(more, 0..3))
        .prop_map(|(first, rest)| Source::trivia(format!("{first}{}", rest.concat())))
}

fn plain_token() -> impl Strategy<Value = Source> {
    let fixed: Vec<&str> = ALL_KEYWORDS
        .iter()
        .copied()
        .chain(OPERATORS.iter().map(|&(spelling, _)| spelling))
        .chain([";", ",", ":"])
        .collect();
    let name = "[a-zA-Z_][a-zA-Z0-9_]{0,5}"
        .prop_filter("a keyword", |name| !ALL_KEYWORDS.contains(&name.as_str()));
    let integer = prop_oneof![
        "[0-9][0-9_]{0,4}",
        "0[xX][0-9a-fA-F][0-9a-fA-F_]{0,4}",
        "0[oO][0-7][0-7_]{0,4}",
        "0[bB][01][01_]{0,4}",
    ];
    let duration = (
        r"[0-9][0-9_]{0,3}(\.[0-9][0-9_]{0,3})?",
        select(DURATION_UNITS),
    )
        .prop_map(|(amount, (unit, _))| format!("{amount}{unit}"));
    let quoted = r#"([^"\\]|\\[\\"'{}ntx\n]){0,6}"#;
    let token = |kind| move |text| Source::token(kind, text);
    prop_oneof![
        6 => select(fixed).prop_map(|text| Source::token(Kind::Fixed, text.to_owned())),
        6 => name.prop_map(token(Kind::Name)),
        1 => integer.prop_map(token(Kind::Integer)),
        1 => r"[0-9][0-9_]{0,3}\.[0-9][0-9_]{0,3}([eE][+-]?[0-9]{1,3})?"
            .prop_map(token(Kind::Float)),
        1 => duration.prop_map(token(Kind::Duration)),
        1 => "@[a-zA-Z_][a-zA-Z0-9_]{0,5}".prop_map(token(Kind::Label)),
        1 => quoted.prop_map(|body| Source::token(Kind::Text, format!("\"{body}\""))),
        1 => quoted.prop_map(|body| Source::token(Kind::Bytes, format!("b\"{body}\""))),
        1 => quoted.prop_map(|body| Source::token(Kind::Regex, format!("re\"{body}\""))),
        1 => "[^\"]{0,6}".prop_map(|body| Source::token(Kind::Raw, format!("r\"{body}\""))),
        1 => r#"([^'\\\n]|\\[\\"'{}ntx]){0,4}"#
            .prop_map(|body| Source::token(Kind::Char, format!("'{body}'"))),
    ]
}

/// A doc comment takes the rest of its line, so its line end comes with it.
fn doc_comment() -> impl Strategy<Value = Source> {
    prop_oneof![
        "///([^/\n][^\n]{0,8})?".prop_map(|text| (Kind::Doc, text)),
        "//![^\n]{0,8}".prop_map(|text| (Kind::InnerDoc, text)),
    ]
    .prop_map(|(kind, text)| {
        let mut source = Source::token(kind, text);
        source.text.push('\n');
        source
    })
}

fn sequence(token: impl Strategy<Value = Source>) -> impl Strategy<Value = Source> {
    vec((trivia(), token), 0..5).prop_map(|parts| {
        let parts: Vec<_> = parts.into_iter().flat_map(<[Source; 2]>::from).collect();
        Source::join(&parts)
    })
}

/// An f-string around `inner`, or `inner` between brackets. Both keep the
/// braces of an interpolation in pairs.
fn nested(inner: impl Strategy<Value = Source> + Clone + 'static) -> BoxedStrategy<Source> {
    let text = r#"([^"\\{]|\\["\\{}nrt0]|\\u\{[0-9a-fA-F]{1,4}\}){0,4}"#;
    let holes = vec((text, sequence(inner.clone())), 0..3);
    let interpolated = (holes, text).prop_map(|(holes, tail)| {
        let mut source = Source::trivia("f\"");
        for (text, hole) in &holes {
            source.push(&Source::trivia(format!("{text}{{")));
            source.push(hole);
            source.push(&Source::trivia(" }"));
        }
        source.push(&Source::trivia(format!("{tail}\"")));
        source.tokens = vec![(Kind::Interpolated, 0, source.text.len())];
        source
    });
    let pairs = select(vec![("(", ")"), ("[", "]"), ("{", "}")]);
    let bracketed = (pairs, sequence(inner)).prop_map(|((open, close), inside)| {
        Source::join(&[
            Source::token(Kind::Fixed, open.to_owned()),
            inside,
            Source::trivia(" "),
            Source::token(Kind::Fixed, close.to_owned()),
        ])
    });
    prop_oneof![interpolated, bracketed].boxed()
}

fn source() -> impl Strategy<Value = Source> {
    let token =
        prop_oneof![9 => plain_token(), 1 => doc_comment()].prop_recursive(3, 24, 4, nested);
    (sequence(token), trivia()).prop_map(|(tokens, end)| Source::join(&[tokens, end]))
}

fn check(
    source: &str,
    lexed: &[(Token<'_>, Span)],
    expected: &[Placed],
) -> Result<(), TestCaseError> {
    for ((token, span), &(kind, start, end)) in lexed.iter().zip(expected) {
        prop_assert_eq!((span.start, span.end), (start, end), "{:?}", token);
        let text = &source[start..end];
        prop_assert!(kind.matches(token, text), "{:?} lexed as {:?}", text, token);
        prop_assert_ne!(token.to_string(), "", "a diagnostic can name every token");
    }
    prop_assert_eq!(lexed.len(), expected.len());
    Ok(())
}

/// Pieces that open, close or almost open a literal or comment.
fn broken_source() -> impl Strategy<Value = String> {
    let hazards = select(vec![
        "\"", "'", "\\", "{", "}", "{{", "}}", "f\"", "r\"", "re\"", "b\"", "/*", "*/", "//",
        "///", "\n", "\r", "\\u{", "0x", "1e", "1.", "1.0e", "@", "#", "`", "\u{feff}", "é", "x",
        " ",
    ])
    .prop_map(str::to_owned);
    vec(prop_oneof![6 => hazards, 1 => "\\PC{0,3}"], 0..24).prop_map(|parts| parts.concat())
}

proptest! {
    #[test]
    fn a_source_lexes_as_the_tokens_that_spell_it(source in source(), mark in any::<bool>()) {
        let source = if mark {
            Source::join(&[Source::trivia("\u{FEFF}"), source])
        } else {
            source
        };
        let lexed = lex(&source.text);
        check(&source.text, &lexed, &source.tokens)?;
        prop_assert_eq!(Lexer::new(&source.text).collect::<Vec<_>>().len(), lexed.len());
        check(&source.text, &lex_with_interpolations(&source.text), &source.expanded)?;
    }

    /// Whatever the input, the lexer ends, and it drops nothing but white
    /// space and comments.
    #[test]
    fn every_byte_is_in_a_token_or_between_two(source in broken_source()) {
        let source = format!("x{source}");
        let end = Span { start: source.len(), end: source.len() };
        let mut at = 0;
        let lexed = lex(&source);
        for (token, _) in &lexed {
            prop_assert_ne!(token.to_string(), "", "a diagnostic can name every token");
        }
        for span in lexed.into_iter().map(|(_, span)| span).chain([end]) {
            prop_assert!(at <= span.start && (span.start < span.end || span == end));
            let between = &source[at..span.start];
            prop_assert_eq!(lex(between), [], "dropped {:?}", between);
            at = span.end;
        }
        // Text that isn't well formed may expand to any tokens, but it ends.
        let _ = lex_with_interpolations(&source);
    }

    #[test]
    fn a_literal_cut_short_is_refused_whole(
        body in r#"[^"\\{}]{0,6}"#,
        prefix in select(vec!["", "f", "r", "re", "b"]),
        comment in block_comment(),
    ) {
        let refused = |text: &str, error| {
            assert_eq!(lex(text), [(Token::Error(error), Span { start: 0, end: text.len() })]);
        };
        refused(&format!("{prefix}\"{body}"), LexError::UnterminatedString);
        refused(&comment[..comment.len() - 2], LexError::UnterminatedBlockComment);
    }
}

/// The tables and the lexer's patterns each spell a token once.
#[test]
fn every_tabled_spelling_is_one_token_of_its_category() {
    let one = |spelling| {
        let lexed = lex(spelling);
        assert_eq!(lexed.len(), 1, "{spelling}: {lexed:?}");
        assert!(Kind::Fixed.matches(&lexed[0].0, spelling), "{lexed:?}");
        lexed.into_iter().next().unwrap().0
    };
    for &(spelling, category) in KEYWORDS {
        let token = one(spelling);
        assert_eq!(token.keyword_category(), Some(category), "{spelling}");
        assert_eq!(token.operator_category(), None, "{spelling}");
    }
    for &(spelling, category) in OPERATORS {
        let token = one(spelling);
        assert_eq!(token.operator_category(), Some(category), "{spelling}");
        assert!(!token.is_keyword(), "{spelling}");
    }
    for &spelling in DELIMITERS {
        let token = one(spelling);
        assert_eq!(token.operator_category(), None, "{spelling}");
        assert!(!token.is_keyword(), "{spelling}");
    }
}
