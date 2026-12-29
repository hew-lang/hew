//! Hew language lexer using logos derive macros.
//!
//! Tokenizes Hew source code into a stream of [`Token`] values with byte-offset
//! [`Span`] information. Built on the [`logos`] crate for compile-time DFA
//! generation.

use logos::Logos;
use std::collections::HashMap;

pub mod symbol;

pub use symbol::{sym, Symbol, SyntaxContext};

/// Byte-offset span within source text.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Span {
    /// Start byte offset (inclusive).
    pub start: usize,
    /// End byte offset (exclusive).
    pub end: usize,
}

/// Each duration literal suffix with the nanoseconds one unit holds, in the
/// order the [`Token::Duration`] pattern accepts them.
pub const DURATION_UNITS: &[(&str, u128)] = &[
    ("ns", 1),
    ("us", 1_000),
    ("ms", 1_000_000),
    ("s", 1_000_000_000),
    ("m", 60_000_000_000),
    ("h", 3_600_000_000_000),
];

/// The prefixes written before `"` that select a string literal form:
/// interpolated, raw, regex and byte strings.
pub const STRING_PREFIXES: &[&str] = &["f", "r", "re", "b"];

/// A logos lexer over `source` that skips a leading UTF-8 byte-order mark.
/// Spans stay offsets into `source` itself.
fn source_lexer(source: &str) -> logos::Lexer<'_, Token<'_>> {
    let mut lexer = Token::lexer(source);
    if source.starts_with('\u{FEFF}') {
        lexer.bump('\u{FEFF}'.len_utf8());
    }
    lexer
}

/// Lex a whole source file into a vector of (token, span) pairs, skipping
/// whitespace, comments and a leading byte-order mark. A span the lexer
/// refuses produces [`Token::Error`] with the reason.
#[must_use]
pub fn lex(source: &str) -> Vec<(Token<'_>, Span)> {
    collect_tokens(source_lexer(source))
}

/// Lex text taken from inside a file, such as an f-string interpolation. A
/// byte-order mark marks only the start of a file, so here it is refused like
/// any other stray character.
#[must_use]
pub fn lex_fragment(source: &str) -> Vec<(Token<'_>, Span)> {
    collect_tokens(Token::lexer(source))
}

/// Lex a source file as [`lex`] does, with the tokens of every f-string's
/// interpolations in place of the f-string. The literal text of an f-string
/// names nothing, so a search for the uses of a name reads these tokens.
#[must_use]
pub fn lex_with_interpolations(source: &str) -> Vec<(Token<'_>, Span)> {
    fn expand<'s>(tokens: Vec<(Token<'s>, Span)>, base: usize, out: &mut Vec<(Token<'s>, Span)>) {
        for (token, span) in tokens {
            let start = base + span.start;
            let Token::InterpolatedString(raw) = token else {
                out.push((
                    token,
                    Span {
                        start,
                        end: base + span.end,
                    },
                ));
                continue;
            };
            let bytes = raw.as_bytes();
            let mut at = "f\"".len();
            while at < bytes.len() {
                match bytes[at] {
                    b'\\' if bytes[at..].starts_with(b"\\u{") => {
                        at = interpolation_end(bytes, at + 3) + 1;
                    }
                    b'\\' => at += 2,
                    b'{' => {
                        let end = interpolation_end(bytes, at + 1);
                        expand(lex_fragment(&raw[at + 1..end]), start + at + 1, out);
                        at = end + 1;
                    }
                    _ => at += 1,
                }
            }
        }
    }
    let mut out = Vec::new();
    expand(lex(source), 0, &mut out);
    out
}

fn collect_tokens<'src>(lexer: logos::Lexer<'src, Token<'src>>) -> Vec<(Token<'src>, Span)> {
    lexer
        .spanned()
        .map(|(result, span)| {
            (
                result.unwrap_or_else(Token::Error),
                Span {
                    start: span.start,
                    end: span.end,
                },
            )
        })
        .collect()
}

/// Wrapper around the logos lexer iterator with span tracking.
pub struct Lexer<'src> {
    inner: logos::SpannedIter<'src, Token<'src>>,
}

impl std::fmt::Debug for Lexer<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Lexer").finish_non_exhaustive()
    }
}

impl<'src> Lexer<'src> {
    /// Create a new lexer over `source`.
    #[must_use]
    pub fn new(source: &'src str) -> Self {
        Self {
            inner: source_lexer(source).spanned(),
        }
    }
}

impl<'src> Iterator for Lexer<'src> {
    type Item = (Token<'src>, Span);

    fn next(&mut self) -> Option<Self::Item> {
        self.inner.next().map(|(result, span)| {
            let tok = result.unwrap_or_else(Token::Error);
            (
                tok,
                Span {
                    start: span.start,
                    end: span.end,
                },
            )
        })
    }
}

// ---------------------------------------------------------------------------
// Refusals
// ---------------------------------------------------------------------------

/// Why the lexer refused a span of source.
///
/// The lexer owns the spelling rules, so it also names what a refused
/// spelling got wrong; [`LexError::describe`] renders that for diagnostics.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum LexError {
    /// No token starts with this character.
    #[default]
    UnexpectedCharacter,
    /// A `/* ... */` comment reaches the end of the file without its `*/`.
    UnterminatedBlockComment,
    /// A string, byte string, raw string, regex or f-string reaches the end
    /// of the file without its closing `"`.
    UnterminatedString,
    /// A character literal reaches the end of its line without its closing `'`.
    UnterminatedChar,
    /// Letters or digits directly follow a numeric literal (`1u8`, `2.0f32`,
    /// `5sec`). Numeric literals take no suffix.
    NumericSuffix,
    /// An exponent follows a whole number (`1e10`). An exponent needs a
    /// fractional part (`1.0e10`).
    ExponentWithoutFraction,
    /// `0x`, `0o` or `0b` is followed by no digit, or by a digit outside its
    /// radix (`0b102`).
    InvalidRadixDigit,
}

impl LexError {
    /// The diagnostic message and an optional hint for a refused `slice`.
    #[must_use]
    pub fn describe(self, slice: &str) -> (String, Option<&'static str>) {
        match self {
            Self::UnexpectedCharacter => match slice.chars().next() {
                Some(character) if !character.is_ascii() && character.is_alphanumeric() => (
                    format!("`{character}` cannot appear in a name"),
                    Some("names use ASCII letters, digits and `_`; non-ASCII text belongs in string literals"),
                ),
                Some('`') => (
                    "a string is not written with backticks".to_string(),
                    Some("write `\"text\"`, or `f\"total: {value}\"` to put values in it"),
                ),
                Some(quote @ ('\u{201c}' | '\u{201d}' | '\u{2018}' | '\u{2019}')) => (
                    format!("`{quote}` is a typographic quote"),
                    Some("write strings with a plain `\"` and characters with a plain `'`"),
                ),
                Some('#') => (
                    "unexpected character `#`".to_string(),
                    Some("a comment starts with `//`, and an attribute is written `#[name]`"),
                ),
                Some(character) if !character.is_control() && !character.is_whitespace() => {
                    (format!("unexpected character `{character}`"), None)
                }
                Some(character) => (
                    format!("unexpected character `{}`", character.escape_unicode()),
                    None,
                ),
                None => ("unexpected character".to_string(), None),
            },
            Self::UnterminatedBlockComment => (
                "unterminated block comment".to_string(),
                Some("close every `/*` with `*/`; block comments nest"),
            ),
            Self::UnterminatedString => (
                "unterminated string literal".to_string(),
                Some("close the literal with `\"`; write `\\\"` for a quote inside it"),
            ),
            Self::UnterminatedChar => (
                "unterminated character literal".to_string(),
                Some("close the literal with `'` on the same line"),
            ),
            Self::NumericSuffix => (
                format!("numeric literal `{slice}` has a suffix"),
                Some(
                    "numeric literals take no type suffix: annotate the binding \
                     (`let x: u8 = 1;`) or cast (`1 as u8`); a duration takes one \
                     unit of `ns`, `us`, `ms`, `s`, `m` or `h`",
                ),
            ),
            Self::ExponentWithoutFraction => (
                format!("`{slice}` has an exponent but no fractional part"),
                Some("write the float with a fractional part, such as `1.0e10`"),
            ),
            Self::InvalidRadixDigit => (
                format!("invalid digit in integer literal `{slice}`"),
                Some(
                    "`0x` takes hexadecimal digits, `0o` octal digits and `0b` binary \
                     digits, starting with a digit; `_` may separate later digits",
                ),
            ),
        }
    }
}

// ---------------------------------------------------------------------------
// Comment callbacks (block comments nest)
// ---------------------------------------------------------------------------

fn line_comment<'s>(_lex: &mut logos::Lexer<'s, Token<'s>>) -> logos::Skip {
    logos::Skip
}

fn block_comment<'s>(lex: &mut logos::Lexer<'s, Token<'s>>) -> logos::FilterResult<(), LexError> {
    let bytes = lex.remainder().as_bytes();
    if let Some(end) = block_comment_end(bytes, 0) {
        lex.bump(end);
        logos::FilterResult::Skip
    } else {
        // Unterminated — bump rest so we don't loop forever.
        lex.bump(bytes.len());
        logos::FilterResult::Error(LexError::UnterminatedBlockComment)
    }
}

/// The index just past the `*/` that closes a block comment whose body starts
/// at `start`, counting nested `/* ... */` pairs, or `None` when the input
/// ends first.
fn block_comment_end(bytes: &[u8], start: usize) -> Option<usize> {
    let mut depth: u32 = 1;
    let mut i = start;
    while i < bytes.len() {
        if bytes[i..].starts_with(b"/*") {
            depth += 1;
            i += 2;
        } else if bytes[i..].starts_with(b"*/") {
            depth -= 1;
            if depth == 0 {
                return Some(i + 2);
            }
            i += 2;
        } else {
            i += 1;
        }
    }
    None
}

// ---------------------------------------------------------------------------
// Quoted literal callbacks
// ---------------------------------------------------------------------------

fn skip_quoted(bytes: &[u8], mut i: usize, quote: u8, escapes: bool) -> usize {
    i += 1;
    while i < bytes.len() {
        if escapes && bytes[i] == b'\\' {
            i = (i + 2).min(bytes.len());
        } else if bytes[i] == quote {
            return i + 1;
        } else {
            i += 1;
        }
    }
    i
}

/// Scan a `"`-delimited body after its opening prefix. With `escapes`, a
/// backslash takes the next character with it, so `\"` never closes the
/// literal; the parser decodes and checks each escape. The body may span lines.
fn quoted_body<'s>(
    lex: &mut logos::Lexer<'s, Token<'s>>,
    escapes: bool,
) -> Result<&'s str, LexError> {
    let bytes = lex.remainder().as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        match bytes[i] {
            b'\\' if escapes => i += 2,
            b'"' => {
                lex.bump(i + 1);
                return Ok(lex.slice());
            }
            _ => i += 1,
        }
    }
    lex.bump(bytes.len());
    Err(LexError::UnterminatedString)
}

fn escaped_string<'s>(lex: &mut logos::Lexer<'s, Token<'s>>) -> Result<&'s str, LexError> {
    quoted_body(lex, true)
}

fn raw_string<'s>(lex: &mut logos::Lexer<'s, Token<'s>>) -> Result<&'s str, LexError> {
    quoted_body(lex, false)
}

/// Scan a character literal after its opening `'`. The literal ends at the
/// next unescaped `'` on the same line; the parser checks that it holds
/// exactly one character or escape.
fn char_literal<'s>(lex: &mut logos::Lexer<'s, Token<'s>>) -> Result<&'s str, LexError> {
    match char_body_end(lex.remainder().as_bytes(), 0) {
        Ok(end) => {
            lex.bump(end);
            Ok(lex.slice())
        }
        Err(stop) => {
            lex.bump(stop);
            Err(LexError::UnterminatedChar)
        }
    }
}

/// The index just past the `'` that closes a character literal whose body
/// starts at `start`, or `Err` with where the scan stopped: at the end of the
/// line, or of the input.
fn char_body_end(bytes: &[u8], start: usize) -> Result<usize, usize> {
    let mut i = start;
    while i < bytes.len() {
        match bytes[i] {
            b'\n' => break,
            b'\\' if matches!(bytes.get(i + 1), Some(b'\n') | None) => break,
            b'\\' => i += 2,
            b'\'' => return Ok(i + 1),
            _ => i += 1,
        }
    }
    Err(i.min(bytes.len()))
}

fn interpolated_string<'s>(lex: &mut logos::Lexer<'s, Token<'s>>) -> Result<&'s str, LexError> {
    let bytes = lex.remainder().as_bytes();
    if let Some(end) = InterpolationScan::new(bytes).body_end(0) {
        lex.bump(end);
        Ok(lex.slice())
    } else {
        lex.bump(bytes.len());
        Err(LexError::UnterminatedString)
    }
}

/// Where the expression of an `f"..."` interpolation ends: the index of the
/// `}` that closes the `{` just before `start`, or `bytes.len()` when none
/// does. The expression is read by the lexer's own rules: braces nest, a
/// quoted literal (`"..."`, `r"..."`, `b"..."`, `re"..."`, `'...'` or a nested
/// `f"..."`) is skipped whole, and so is a `//` or `/* ... */` comment, so a
/// brace or quote inside any of them belongs to it. The lexer and the parser
/// both find interpolations with this scan.
#[must_use]
pub fn interpolation_end(bytes: &[u8], start: usize) -> usize {
    InterpolationScan::new(bytes).interpolation_end(start)
}

/// The scans behind `f"..."` bodies and their interpolations.
///
/// An unclosed `{{` is read as text and the scan resumes after it, so the
/// same nested body or interpolation can be asked for again from an outer
/// retry. Each answer depends only on its start, so it is kept: without
/// that, nested unclosed `f"{{` bodies rescan the rest of the input once per
/// retry at every level, which is exponential in the nesting.
struct InterpolationScan<'b> {
    bytes: &'b [u8],
    bodies: HashMap<usize, Option<usize>>,
    interpolations: HashMap<usize, usize>,
}

impl<'b> InterpolationScan<'b> {
    fn new(bytes: &'b [u8]) -> Self {
        Self {
            bytes,
            bodies: HashMap::new(),
            interpolations: HashMap::new(),
        }
    }

    /// The index just past the `"` that closes an `f"..."` body starting at
    /// `start`, or `None` when the input ends first. The parser refuses `{{`
    /// and names it; when no `}` closes it, the `{{` is read as text so the
    /// literal still ends at its own `"`.
    fn body_end(&mut self, start: usize) -> Option<usize> {
        if let Some(&end) = self.bodies.get(&start) {
            return end;
        }
        let bytes = self.bytes;
        let mut i = start;
        let mut end = None;
        while i < bytes.len() {
            match bytes[i] {
                b'\\' => i += 2,
                b'{' => {
                    let close = self.interpolation_end(i + 1);
                    i = if close == bytes.len() && bytes.get(i + 1) == Some(&b'{') {
                        i + 2
                    } else {
                        close + 1
                    };
                }
                b'"' => {
                    end = Some(i + 1);
                    break;
                }
                _ => i += 1,
            }
        }
        self.bodies.insert(start, end);
        end
    }

    /// See [`interpolation_end`].
    fn interpolation_end(&mut self, start: usize) -> usize {
        if let Some(&end) = self.interpolations.get(&start) {
            return end;
        }
        let bytes = self.bytes;
        let mut depth: usize = 1;
        let mut i = start;
        let mut end = bytes.len();
        while i < bytes.len() {
            // A literal prefix is a prefix only where a token starts.
            let token_start =
                i == 0 || !(bytes[i - 1].is_ascii_alphanumeric() || bytes[i - 1] == b'_');
            match bytes[i] {
                b'\\' => i += 2,
                b'{' => {
                    depth += 1;
                    i += 1;
                }
                b'}' => {
                    depth -= 1;
                    if depth == 0 {
                        end = i;
                        break;
                    }
                    i += 1;
                }
                b'/' if bytes.get(i + 1) == Some(&b'/') => {
                    i = bytes[i..]
                        .iter()
                        .position(|&byte| byte == b'\n')
                        .map_or(bytes.len(), |line_end| i + line_end);
                }
                b'/' if bytes.get(i + 1) == Some(&b'*') => {
                    i = block_comment_end(bytes, i + 2).unwrap_or(bytes.len());
                }
                b'r' if token_start && bytes.get(i + 1) == Some(&b'"') => {
                    i = skip_quoted(bytes, i + 1, b'"', false);
                }
                b'f' if token_start && bytes.get(i + 1) == Some(&b'"') => {
                    i = self.body_end(i + 2).unwrap_or(bytes.len());
                }
                b'\'' => i = char_body_end(bytes, i + 1).unwrap_or_else(|stop| stop),
                b'"' => i = skip_quoted(bytes, i, b'"', true),
                _ => i += 1,
            }
        }
        self.interpolations.insert(start, end);
        end
    }
}

// ---------------------------------------------------------------------------
// Numeric literal callbacks
// ---------------------------------------------------------------------------

/// Check an integer spelling that the number pattern took greedily together
/// with any letters, digits and `_` that follow it.
fn integer_literal<'s>(lex: &mut logos::Lexer<'s, Token<'s>>) -> Result<&'s str, LexError> {
    let text = lex.slice();
    let radix = match text.as_bytes().get(..2) {
        Some(b"0x" | b"0X") => Some(16),
        Some(b"0o" | b"0O") => Some(8),
        Some(b"0b" | b"0B") => Some(2),
        _ => None,
    };
    if let Some(radix) = radix {
        let digits = &text[2..];
        let starts_with_digit = digits.chars().next().is_some_and(|c| c.is_digit(radix));
        if starts_with_digit && digits.chars().all(|c| c == '_' || c.is_digit(radix)) {
            return Ok(text);
        }
        return Err(LexError::InvalidRadixDigit);
    }
    let digits_end = text
        .find(|c: char| !(c.is_ascii_digit() || c == '_'))
        .unwrap_or(text.len());
    let suffix = &text[digits_end..];
    if suffix.is_empty() {
        return Ok(text);
    }
    let exponent = suffix.strip_prefix(['e', 'E']);
    if let Some(exponent) = exponent {
        if !exponent.is_empty() && exponent.bytes().all(|b| b.is_ascii_digit()) {
            return Err(LexError::ExponentWithoutFraction);
        }
        if exponent.is_empty() {
            // `1e-5` and `1e+5`: the sign and digits lexed apart from `1e`.
            let rest = lex.remainder().as_bytes();
            if let [b'+' | b'-', next, ..] = rest {
                if next.is_ascii_digit() {
                    let digits = rest[1..].iter().take_while(|b| b.is_ascii_digit()).count();
                    lex.bump(1 + digits);
                    return Err(LexError::ExponentWithoutFraction);
                }
            }
        }
    }
    Err(LexError::NumericSuffix)
}

/// Check a float spelling taken together with any letters, digits and `_`
/// that follow its optional exponent.
fn float_literal<'s>(lex: &mut logos::Lexer<'s, Token<'s>>) -> Result<&'s str, LexError> {
    let text = lex.slice();
    let bytes = text.as_bytes();
    let point = text.find('.').expect("float pattern contains a point");
    let mut end = point + 1;
    while end < bytes.len() && (bytes[end].is_ascii_digit() || bytes[end] == b'_') {
        end += 1;
    }
    if matches!(bytes.get(end), Some(b'e' | b'E')) {
        let mut exponent = end + 1;
        if matches!(bytes.get(exponent), Some(b'+' | b'-')) {
            exponent += 1;
        }
        let digits = bytes[exponent..]
            .iter()
            .take_while(|b| b.is_ascii_digit())
            .count();
        if digits > 0 {
            end = exponent + digits;
        }
    }
    if end == bytes.len() {
        Ok(text)
    } else {
        Err(LexError::NumericSuffix)
    }
}

/// Whether a number after a tuple field `.` is a tuple index as written:
/// `0`, or decimal digits with no leading zero, `_` or radix prefix.
#[must_use]
pub fn is_tuple_index(text: &str) -> bool {
    match text.as_bytes() {
        [b'0'] => true,
        [b'1'..=b'9', rest @ ..] => rest.iter().all(u8::is_ascii_digit),
        _ => false,
    }
}

/// Split a float token that follows a tuple field `.` into its two tuple
/// positions: `t.0.1` lexes `0.1` as one float, which is the indexes `0` and
/// `1`. Returns `None` for a float with an exponent or suffix; the caller
/// checks each part with [`is_tuple_index`].
#[must_use]
pub fn tuple_index_pair(float: &str) -> Option<(&str, &str)> {
    let (first, second) = float.split_once('.')?;
    let digits =
        |part: &str| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit() || b == b'_');
    (digits(first) && digits(second)).then_some((first, second))
}

// ---------------------------------------------------------------------------
// Token enum
// ---------------------------------------------------------------------------

/// A single token produced by the Hew lexer.
#[derive(Logos, Debug, Clone, PartialEq, Eq, Hash)]
#[logos(error = LexError)]
#[logos(skip r"[ \t\r\n]+")] // skip whitespace
                             // Line comments (non-doc) are handled by the _LineComment variant below.
pub enum Token<'src> {
    // ── Keywords ──────────────────────────────────────────────────────
    #[token("let")]
    Let,
    #[token("var")]
    Var,
    #[token("const")]
    Const,
    #[token("mut")]
    Mut,
    #[token("fn")]
    Fn,
    #[token("macro")]
    Macro,
    #[token("if")]
    If,
    #[token("else")]
    Else,
    #[token("match")]
    Match,
    #[token("loop")]
    Loop,
    #[token("for")]
    For,
    #[token("while")]
    While,
    #[token("break")]
    Break,
    #[token("continue")]
    Continue,
    #[token("return")]
    Return,
    #[token("import")]
    Import,
    #[token("pub")]
    Pub,
    #[token("package")]
    Package,
    #[token("indirect")]
    Indirect,
    #[token("enum")]
    Enum,
    #[token("trait")]
    Trait,
    #[token("impl")]
    Impl,
    #[token("actor")]
    Actor,
    #[token("supervisor")]
    Supervisor,
    #[token("child")]
    Child,
    #[token("restart")]
    Restart,
    #[token("strategy")]
    Strategy,
    #[token("permanent")]
    Permanent,
    #[token("transient")]
    Transient,
    #[token("temporary")]
    Temporary,
    #[token("one_for_one")]
    OneForOne,
    #[token("one_for_all")]
    OneForAll,
    #[token("rest_for_one")]
    RestForOne,
    #[token("simple_one_for_one")]
    SimpleOneForOne,
    #[token("with")]
    With,
    #[token("scope")]
    Scope,
    #[token("fork")]
    Fork,
    #[token("spawn")]
    Spawn,
    #[token("await")]
    Await,
    #[token("receive")]
    Receive,
    #[token("init")]
    Init,
    #[token("type")]
    Type,
    #[token("dyn")]
    Dyn,
    #[token("move")]
    Move,
    #[token("true")]
    True,
    #[token("false")]
    False,
    #[token("reserved")]
    Reserved,
    #[token("optional")]
    Optional,
    #[token("deprecated")]
    Deprecated,
    #[token("unsafe")]
    Unsafe,
    #[token("extern")]
    Extern,
    #[token("in")]
    In,
    #[token("select")]
    Select,
    #[token("race")]
    Race,
    #[token("after")]
    After,
    #[token("gen")]
    Gen,
    #[token("yield")]
    Yield,
    #[token("where")]
    Where,
    #[token("defer")]
    Defer,
    #[token("as")]
    As,
    #[token("machine")]
    Machine,
    #[token("state")]
    State,
    #[token("event")]
    Event,
    #[token("on")]
    On,
    #[token("when")]
    When,
    #[token("entry")]
    Entry,
    #[token("exit")]
    Exit,
    #[token("is")]
    Is,

    // ── Multi-char operators (must precede single-char) ───────────────
    #[token("==")]
    EqualEqual,
    #[token("!=")]
    NotEqual,
    #[token("=>")]
    FatArrow,
    #[token("->")]
    Arrow,
    #[token("<<=")]
    LessLessEqual,
    #[token(">>=")]
    GreaterGreaterEqual,
    #[token("<<")]
    LessLess,
    #[token(">>")]
    GreaterGreater,
    #[token("<=")]
    LessEqual,
    #[token(">=")]
    GreaterEqual,
    #[token("&&")]
    AmpAmp,
    #[token("||")]
    PipePipe,
    #[token("&=")]
    AmpEqual,
    #[token("|=")]
    PipeEqual,
    #[token("^=")]
    CaretEqual,
    #[token("..=")]
    DotDotEqual,
    #[token("..")]
    DotDot,
    #[token("::")]
    DoubleColon,
    #[token("#[")]
    HashBracket,

    // ── Wrapping arithmetic operators ─────────────────────────────────
    // These are SINGLE tokens, not `&` followed by `+`/`-`/`*`.
    // Logos uses maximal munch: `&+` with no whitespace between the
    // characters lexes as `AmpPlus` (wrapping add), while `& +` (with
    // whitespace) lexes as two tokens `Ampersand` + `Plus`. This is the
    // disambiguation rule: spacing determines operator identity.
    #[token("&+")]
    AmpPlus,
    #[token("&-")]
    AmpMinus,
    #[token("&*")]
    AmpStar,

    // ── Compound assignment ───────────────────────────────────────────
    #[token("+=")]
    PlusEqual,
    #[token("-=")]
    MinusEqual,
    #[token("*=")]
    StarEqual,
    #[token("/=")]
    SlashEqual,
    #[token("%=")]
    PercentEqual,

    // ── Single-char operators ─────────────────────────────────────────
    #[token("+")]
    Plus,
    #[token("-")]
    Minus,
    #[token("*")]
    Star,
    #[token("/")]
    Slash,
    #[token("%")]
    Percent,
    #[token("=")]
    Equal,
    #[token("!")]
    Bang,
    #[token("$")]
    Dollar,
    #[token("<")]
    Less,
    #[token(">")]
    Greater,
    #[token("?")]
    Question,
    #[token("??")]
    QuestionQuestion,
    #[token("?.")]
    QuestionDot,
    #[token("|")]
    Pipe,
    #[token("&")]
    Ampersand,
    #[token("^")]
    Caret,
    #[token("~")]
    Tilde,
    #[token("@")]
    At,
    #[token(".")]
    Dot,

    // ── Delimiters ────────────────────────────────────────────────────
    #[token("(")]
    LeftParen,
    #[token(")")]
    RightParen,
    #[token("{")]
    LeftBrace,
    #[token("}")]
    RightBrace,
    #[token("[")]
    LeftBracket,
    #[token("]")]
    RightBracket,
    #[token(";")]
    Semicolon,
    #[token(",")]
    Comma,
    #[token(":")]
    Colon,
    /// Loop label, e.g. `@outer`.
    #[regex(r"@[a-zA-Z_][a-zA-Z0-9_]*")]
    Label(&'src str),

    // ── Literals ──────────────────────────────────────────────────────
    /// Unit-bearing duration, including exact decimal fractions such as `0.25s`.
    /// The suffix alternation spells [`DURATION_UNITS`].
    #[regex(r"[0-9][0-9_]*(\.[0-9][0-9_]*)?(ns|us|ms|[smh])", priority = 5)]
    Duration(&'src str),

    /// Floating-point literal: digits, a point, digits and an optional
    /// exponent. The pattern also takes any letters, digits and `_` that
    /// follow, so a suffix is refused as part of the literal.
    #[regex(
        r"[0-9][0-9_]*\.[0-9][0-9_]*([eE][+-]?[0-9]+)?[a-zA-Z0-9_]*",
        float_literal,
        priority = 4
    )]
    Float(&'src str),

    /// Integer literal: decimal, or `0x` hex, `0o` octal and `0b` binary, with
    /// optional `_` separators after the first digit. The pattern also takes
    /// any letters, digits and `_` that follow, so a suffix or a digit outside
    /// the radix is refused as part of the literal.
    #[regex(r"[0-9][0-9a-zA-Z_]*", integer_literal, priority = 3)]
    Integer(&'src str),

    /// Interpolated string literal `f"..."`.
    #[regex(r#"f""#, interpolated_string)]
    InterpolatedString(&'src str),

    /// Raw string literal `r"..."`: no escape processing, so it cannot
    /// contain `"`.
    #[token("r\"", raw_string)]
    RawString(&'src str),

    /// Regex literal `re"..."`.
    #[token("re\"", escaped_string)]
    RegexLiteral(&'src str),

    /// Byte string literal `b"..."`.
    #[token("b\"", escaped_string)]
    ByteStringLit(&'src str),

    /// Regular string literal `"..."` with escape sequences.
    #[token("\"", escaped_string)]
    StringLit(&'src str),

    /// Character literal `'a'`, `'\n'`, `'\u{1F600}'`, `'\x41'`, etc. The
    /// lexer takes everything up to the closing `'` on the same line; the
    /// parser decodes the single character or escape it must hold.
    #[token("'", char_literal)]
    CharLit(&'src str),

    /// Identifier. Keywords have higher priority via `#[token]`.
    #[regex(r"[a-zA-Z_][a-zA-Z0-9_]*")]
    Identifier(&'src str),

    // ── Block comments (nested) ───────────────────────────────────────
    #[regex(r"/\*", block_comment)]
    _BlockComment,

    // ── Line comments ─────────────────────────────────────────────────
    /// Regular line comment (skipped).
    #[regex(r"//[^\n]*", line_comment, priority = 1, allow_greedy = true)]
    _LineComment,

    /// Outer doc comment (`/// ...`). Four or more slashes make a plain
    /// line comment: the longer `//` match wins over the three slashes here.
    #[regex(r"///([^/\n][^\n]*)?", priority = 5, allow_greedy = true)]
    DocComment(&'src str),

    /// Inner doc comment (`//! ...`).
    #[regex(r"//![^\n]*", priority = 5, allow_greedy = true)]
    InnerDocComment(&'src str),

    /// A span the lexer refuses, with the reason.
    Error(LexError),
}

impl std::fmt::Display for Token<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Some(kw) = self.keyword_str() {
            return write!(f, "`{kw}`");
        }
        match self {
            // Delimiters and punctuation
            Token::LeftParen => f.write_str("`(`"),
            Token::RightParen => f.write_str("`)`"),
            Token::LeftBrace => f.write_str("`{`"),
            Token::RightBrace => f.write_str("`}`"),
            Token::LeftBracket => f.write_str("`[`"),
            Token::RightBracket => f.write_str("`]`"),
            Token::Semicolon => f.write_str("`;`"),
            Token::Comma => f.write_str("`,`"),
            Token::Colon => f.write_str("`:`"),
            Token::Dot => f.write_str("`.`"),
            Token::DotDot => f.write_str("`..`"),
            Token::DotDotEqual => f.write_str("`..=`"),
            Token::DoubleColon => f.write_str("`::`"),
            Token::HashBracket => f.write_str("`#[`"),
            Token::At => f.write_str("`@`"),
            // Operators
            Token::Plus => f.write_str("`+`"),
            Token::Minus => f.write_str("`-`"),
            Token::Star => f.write_str("`*`"),
            Token::Slash => f.write_str("`/`"),
            Token::Percent => f.write_str("`%`"),
            Token::Equal => f.write_str("`=`"),
            Token::EqualEqual => f.write_str("`==`"),
            Token::NotEqual => f.write_str("`!=`"),
            Token::Less => f.write_str("`<`"),
            Token::Greater => f.write_str("`>`"),
            Token::LessEqual => f.write_str("`<=`"),
            Token::GreaterEqual => f.write_str("`>=`"),
            Token::Bang => f.write_str("`!`"),
            Token::Dollar => f.write_str("`$`"),
            Token::AmpAmp => f.write_str("`&&`"),
            Token::PipePipe => f.write_str("`||`"),
            Token::Pipe => f.write_str("`|`"),
            Token::Ampersand => f.write_str("`&`"),
            Token::Caret => f.write_str("`^`"),
            Token::Tilde => f.write_str("`~`"),
            Token::Question => f.write_str("`?`"),
            Token::QuestionQuestion => f.write_str("`??`"),
            Token::QuestionDot => f.write_str("`?.`"),
            Token::FatArrow => f.write_str("`=>`"),
            Token::Arrow => f.write_str("`->`"),

            Token::LessLess => f.write_str("`<<`"),
            Token::GreaterGreater => f.write_str("`>>`"),
            // Wrapping arithmetic operators
            Token::AmpPlus => f.write_str("`&+`"),
            Token::AmpMinus => f.write_str("`&-`"),
            Token::AmpStar => f.write_str("`&*`"),
            // Compound assignment
            Token::PlusEqual => f.write_str("`+=`"),
            Token::MinusEqual => f.write_str("`-=`"),
            Token::StarEqual => f.write_str("`*=`"),
            Token::SlashEqual => f.write_str("`/=`"),
            Token::PercentEqual => f.write_str("`%=`"),
            Token::AmpEqual => f.write_str("`&=`"),
            Token::PipeEqual => f.write_str("`|=`"),
            Token::CaretEqual => f.write_str("`^=`"),
            Token::LessLessEqual => f.write_str("`<<=`"),
            Token::GreaterGreaterEqual => f.write_str("`>>=`"),
            // Literals and identifiers
            Token::Identifier(name) => write!(f, "identifier `{name}`"),
            Token::Integer(val) => write!(f, "integer `{val}`"),
            Token::Float(val) => write!(f, "float `{val}`"),
            Token::StringLit(_) => f.write_str("string literal"),
            Token::CharLit(_) => f.write_str("char literal"),
            Token::InterpolatedString(_) => f.write_str("interpolated string"),
            Token::RawString(_) => f.write_str("raw string"),
            Token::ByteStringLit(_) => f.write_str("byte string literal"),
            Token::RegexLiteral(_) => f.write_str("regex literal"),
            Token::Duration(val) => write!(f, "duration `{val}`"),
            Token::Label(name) => write!(f, "label `{name}`"),
            Token::DocComment(_) => f.write_str("doc comment"),
            Token::InnerDocComment(_) => f.write_str("inner doc comment"),
            Token::_BlockComment | Token::_LineComment => f.write_str("comment"),
            Token::Error(_) => f.write_str("unrecognized token"),
            // Keywords are handled by the `keyword_str()` early return above.
            _ => unreachable!(),
        }
    }
}

// ---------------------------------------------------------------------------
// Keyword table — single source of truth
// ---------------------------------------------------------------------------
//
// To add a new keyword: add ONE entry to the `define_keywords!` invocation
// below, naming its category. This generates `Token::keyword_str()`,
// `Token::keyword_category()`, `Token::is_keyword()` and `KEYWORDS`.
// `cargo xtask syntax-data` exports the table to `docs/syntax-data.json`.

/// The keywords the language still uses, for editors to offer.
pub fn current_keywords() -> impl Iterator<Item = &'static str> {
    KEYWORDS
        .iter()
        .filter(|(_, category)| *category != KeywordCategory::Retired)
        .map(|(keyword, _)| *keyword)
}

/// What a keyword is for. Editors scope whole categories, so each category is
/// the finest split any editor grammar needs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KeywordCategory {
    ControlFlow,
    Declarations,
    /// `mut`: written only in raw-pointer types, never as a binding modifier.
    PointerMutability,
    Actors,
    /// The supervisor block's structural words.
    Supervisor,
    /// The permanence a child's `restart:` clause names.
    RestartPolicy,
    /// The strategy a supervisor's `strategy:` clause names.
    SupervisorStrategy,
    /// Wire layout declarations (`reserved`).
    Wire,
    /// Field-level wire attributes (`optional`, `deprecated`).
    WireField,
    Machine,
    Logical,
    Other,
    /// Words still reserved after their syntax was retired; the parser answers
    /// each with a migration diagnostic.
    Retired,
}

impl KeywordCategory {
    /// The key this category carries in `docs/syntax-data.json`.
    #[must_use]
    pub const fn key(self) -> &'static str {
        match self {
            Self::ControlFlow => "control_flow",
            Self::Declarations => "declarations",
            Self::PointerMutability => "pointer_mutability",
            Self::Actors => "actors",
            Self::Supervisor => "supervisor",
            Self::RestartPolicy => "restart_policy",
            Self::SupervisorStrategy => "supervisor_strategy",
            Self::Wire => "wire",
            Self::WireField => "wire_field",
            Self::Machine => "machine",
            Self::Logical => "logical",
            Self::Other => "other",
            Self::Retired => "retired",
        }
    }
}

macro_rules! define_keywords {
    ($($variant:ident => $str:literal : $category:ident),* $(,)?) => {
        impl Token<'_> {
            /// If this token is a keyword, return its source string; otherwise `None`.
            #[must_use]
            pub fn keyword_str(&self) -> Option<&'static str> {
                match self {
                    $(Token::$variant => Some($str),)*
                    _ => None,
                }
            }

            /// The keyword category of this token, or `None` when it is not a keyword.
            #[must_use]
            pub fn keyword_category(&self) -> Option<KeywordCategory> {
                match self {
                    $(Token::$variant => Some(KeywordCategory::$category),)*
                    _ => None,
                }
            }

            /// Returns `true` if this token is a language keyword.
            #[must_use]
            pub fn is_keyword(&self) -> bool {
                self.keyword_str().is_some()
            }
        }

        /// Every keyword with its category, in definition order. This is the
        /// single source of truth for the set of Hew keywords.
        pub const KEYWORDS: &[(&str, KeywordCategory)] =
            &[$(($str, KeywordCategory::$category)),*];

        /// The keyword spellings alone, in definition order.
        pub const ALL_KEYWORDS: &[&str] = &[$($str),*];
    };
}

define_keywords! {
    Let        => "let" : Declarations,
    Var        => "var" : Declarations,
    Const      => "const" : Declarations,
    Mut        => "mut" : PointerMutability,
    Fn         => "fn" : Declarations,
    Macro      => "macro" : Declarations,
    If         => "if" : ControlFlow,
    Else       => "else" : ControlFlow,
    Match      => "match" : ControlFlow,
    Loop       => "loop" : ControlFlow,
    For        => "for" : ControlFlow,
    While      => "while" : ControlFlow,
    Break      => "break" : ControlFlow,
    Continue   => "continue" : ControlFlow,
    Return     => "return" : ControlFlow,
    Import     => "import" : Declarations,
    Pub        => "pub" : Declarations,
    Package    => "package" : Declarations,
    Indirect   => "indirect" : Declarations,
    Enum       => "enum" : Declarations,
    Trait      => "trait" : Declarations,
    Impl       => "impl" : Declarations,
    Actor      => "actor" : Actors,
    Supervisor => "supervisor" : Supervisor,
    Child      => "child" : Supervisor,
    Restart    => "restart" : Supervisor,
    Strategy   => "strategy" : Supervisor,
    Permanent  => "permanent" : RestartPolicy,
    Transient  => "transient" : RestartPolicy,
    Temporary  => "temporary" : RestartPolicy,
    OneForOne  => "one_for_one" : SupervisorStrategy,
    OneForAll  => "one_for_all" : SupervisorStrategy,
    RestForOne => "rest_for_one" : SupervisorStrategy,
    SimpleOneForOne => "simple_one_for_one" : Retired,
    With       => "with" : ControlFlow,
    Scope      => "scope" : ControlFlow,
    Fork       => "fork" : Actors,
    Spawn      => "spawn" : Actors,
    Await      => "await" : ControlFlow,
    Receive    => "receive" : Actors,
    Init       => "init" : Actors,
    Type       => "type" : Declarations,
    Dyn        => "dyn" : Other,
    Move       => "move" : Actors,
    True       => "true" : Logical,
    False      => "false" : Logical,
    Reserved   => "reserved" : Wire,
    Optional   => "optional" : WireField,
    Deprecated => "deprecated" : WireField,
    Unsafe     => "unsafe" : Other,
    Extern     => "extern" : Declarations,
    In         => "in" : ControlFlow,
    Select     => "select" : ControlFlow,
    Race       => "race" : Retired,
    After      => "after" : ControlFlow,
    Gen        => "gen" : Declarations,
    Yield      => "yield" : ControlFlow,
    Where      => "where" : Declarations,
    Defer      => "defer" : ControlFlow,
    As         => "as" : Declarations,
    Machine    => "machine" : Machine,
    State      => "state" : Machine,
    Event      => "event" : Machine,
    On         => "on" : Machine,
    When       => "when" : Machine,
    Entry      => "entry" : Machine,
    Exit       => "exit" : Machine,
    Is         => "is" : Other,
}

// ---------------------------------------------------------------------------
// Operator table — single source of truth
// ---------------------------------------------------------------------------

/// How an operator token is grouped. `Other` holds punctuation that is
/// syntax-significant but not an operator in the semantic-token sense.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OperatorCategory {
    Arithmetic,
    Arrow,
    Assignment,
    Bitwise,
    Comparison,
    Logical,
    Optional,
    Range,
    Other,
}

impl OperatorCategory {
    /// The key this category carries in `docs/syntax-data.json`.
    #[must_use]
    pub const fn key(self) -> &'static str {
        match self {
            Self::Arithmetic => "arithmetic",
            Self::Arrow => "arrow",
            Self::Assignment => "assignment",
            Self::Bitwise => "bitwise",
            Self::Comparison => "comparison",
            Self::Logical => "logical",
            Self::Optional => "optional",
            Self::Range => "range",
            Self::Other => "other",
        }
    }
}

macro_rules! define_operators {
    ($($variant:ident => $str:literal : $category:ident),* $(,)?) => {
        impl Token<'_> {
            /// The operator category of this token, or `None` when it is not
            /// one of the tabled operators or punctuation marks.
            #[must_use]
            pub fn operator_category(&self) -> Option<OperatorCategory> {
                match self {
                    $(Token::$variant => Some(OperatorCategory::$category),)*
                    _ => None,
                }
            }
        }

        /// Every operator spelling with its category, in definition order.
        pub const OPERATORS: &[(&str, OperatorCategory)] =
            &[$(($str, OperatorCategory::$category)),*];
    };
}

define_operators! {
    Plus                => "+" : Arithmetic,
    Minus               => "-" : Arithmetic,
    Star                => "*" : Arithmetic,
    Slash               => "/" : Arithmetic,
    Percent             => "%" : Arithmetic,
    AmpPlus             => "&+" : Arithmetic,
    AmpMinus            => "&-" : Arithmetic,
    AmpStar             => "&*" : Arithmetic,
    Arrow               => "->" : Arrow,
    FatArrow            => "=>" : Arrow,
    Equal               => "=" : Assignment,
    PlusEqual           => "+=" : Assignment,
    MinusEqual          => "-=" : Assignment,
    StarEqual           => "*=" : Assignment,
    SlashEqual          => "/=" : Assignment,
    PercentEqual        => "%=" : Assignment,
    AmpEqual            => "&=" : Assignment,
    PipeEqual           => "|=" : Assignment,
    CaretEqual          => "^=" : Assignment,
    LessLessEqual       => "<<=" : Assignment,
    GreaterGreaterEqual => ">>=" : Assignment,
    Ampersand           => "&" : Bitwise,
    Pipe                => "|" : Bitwise,
    Caret               => "^" : Bitwise,
    Tilde               => "~" : Bitwise,
    LessLess            => "<<" : Bitwise,
    GreaterGreater      => ">>" : Bitwise,
    EqualEqual          => "==" : Comparison,
    NotEqual            => "!=" : Comparison,
    Less                => "<" : Comparison,
    LessEqual           => "<=" : Comparison,
    Greater             => ">" : Comparison,
    GreaterEqual        => ">=" : Comparison,
    AmpAmp              => "&&" : Logical,
    PipePipe            => "||" : Logical,
    Bang                => "!" : Logical,
    Question            => "?" : Optional,
    QuestionDot         => "?." : Optional,
    QuestionQuestion    => "??" : Optional,
    DotDot              => ".." : Range,
    DotDotEqual         => "..=" : Range,
    At                  => "@" : Other,
    Dot                 => "." : Other,
    DoubleColon         => "::" : Other,
    HashBracket         => "#[" : Other,
    Dollar              => "$" : Other,
}

impl Token<'_> {
    /// Returns `true` if this token is an operator (arithmetic, comparison,
    /// logical, bitwise, assignment, arrow, optional or range).
    #[must_use]
    pub fn is_operator(&self) -> bool {
        self.operator_category()
            .is_some_and(|category| category != OperatorCategory::Other)
    }

    /// Returns `true` if this keyword introduces a named declaration —
    /// the identifier immediately following is a declaration site.
    #[must_use]
    pub fn is_decl_keyword(&self) -> bool {
        matches!(
            self,
            Token::Let
                | Token::Var
                | Token::Const
                | Token::Fn
                | Token::Receive
                | Token::Actor
                | Token::Enum
                | Token::Trait
                | Token::Supervisor
                | Token::Type
                | Token::Machine
                | Token::State
        )
    }

    /// Returns `true` if this keyword introduces a type declaration —
    /// the identifier immediately following is a type name.
    #[must_use]
    pub fn is_type_decl_keyword(&self) -> bool {
        matches!(
            self,
            Token::Actor
                | Token::Enum
                | Token::Trait
                | Token::Supervisor
                | Token::Type
                | Token::Machine
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Helper: collect just the token variants from a source string.
    fn tokens(src: &str) -> Vec<Token<'_>> {
        lex(src).into_iter().map(|(t, _)| t).collect()
    }

    #[test]
    fn interpolations_are_lexed_at_their_own_offsets() {
        let source = r#"g(f"é \u{abc} a {x.y:?} \{no} {h(f"{deep}")}", z)"#;
        let names: Vec<_> = lex_with_interpolations(source)
            .into_iter()
            .filter_map(|(token, span)| match token {
                Token::Identifier(name) => {
                    assert_eq!(&source[span.start..span.end], name);
                    Some(name)
                }
                _ => None,
            })
            .collect();
        assert_eq!(names, ["g", "x", "y", "h", "deep", "z"]);
    }

    #[test]
    fn keywords() {
        assert_eq!(
            tokens("fn let var return if else match"),
            vec![
                Token::Fn,
                Token::Let,
                Token::Var,
                Token::Return,
                Token::If,
                Token::Else,
                Token::Match
            ]
        );
    }

    #[test]
    fn keyword_diet_words_are_identifiers() {
        assert_eq!(
            tokens("async try catch cooperate foreign super budget default emit pool"),
            vec![
                Token::Identifier("async"),
                Token::Identifier("try"),
                Token::Identifier("catch"),
                Token::Identifier("cooperate"),
                Token::Identifier("foreign"),
                Token::Identifier("super"),
                Token::Identifier("budget"),
                Token::Identifier("default"),
                Token::Identifier("emit"),
                Token::Identifier("pool"),
            ]
        );
    }

    #[test]
    fn retired_keywords_stay_reserved_without_advertising_active_syntax() {
        for (word, token) in [
            ("race", Token::Race),
            ("simple_one_for_one", Token::SimpleOneForOne),
        ] {
            assert_eq!(token.keyword_category(), Some(KeywordCategory::Retired));
            assert_eq!(tokens(word), [token]);
        }
    }

    #[test]
    fn fork_keyword() {
        assert_eq!(tokens("fork"), vec![Token::Fork]);
    }

    #[test]
    fn keyword_table_matches_lexed_spellings() {
        // The table and the `#[token]` attributes spell each keyword once
        // each; lexing every entry proves they name the same token.
        for &(kw, _) in KEYWORDS {
            let toks = tokens(kw);
            assert_eq!(
                toks.len(),
                1,
                "expected exactly one token for keyword `{kw}`"
            );
            assert_eq!(
                toks[0].keyword_str(),
                Some(kw),
                "keyword_str() mismatch for `{kw}`"
            );
        }
    }

    #[test]
    fn operator_table_matches_lexed_spellings() {
        for &(op, category) in OPERATORS {
            let toks = tokens(op);
            assert_eq!(toks.len(), 1, "expected exactly one token for `{op}`");
            assert_eq!(
                toks[0].operator_category(),
                Some(category),
                "operator category mismatch for `{op}`"
            );
        }
    }

    #[test]
    fn wrapping_and_optional_dot_are_operators() {
        for src in ["&+", "&-", "&*", "?."] {
            assert!(tokens(src)[0].is_operator(), "`{src}` is an operator");
        }
        for src in [".", "@", "::", "#[", "$"] {
            assert!(!tokens(src)[0].is_operator(), "`{src}` is punctuation");
        }
    }

    #[test]
    fn operators_multi_char() {
        assert_eq!(
            tokens("== != => -> <= >= && || ..= .. :: #["),
            vec![
                Token::EqualEqual,
                Token::NotEqual,
                Token::FatArrow,
                Token::Arrow,
                Token::LessEqual,
                Token::GreaterEqual,
                Token::AmpAmp,
                Token::PipePipe,
                Token::DotDotEqual,
                Token::DotDot,
                Token::DoubleColon,
                Token::HashBracket,
            ]
        );
    }

    #[test]
    fn compound_assignment() {
        assert_eq!(
            tokens("+= -= *= /= %="),
            vec![
                Token::PlusEqual,
                Token::MinusEqual,
                Token::StarEqual,
                Token::SlashEqual,
                Token::PercentEqual
            ]
        );
    }

    #[test]
    fn float_literals() {
        assert_eq!(
            tokens("3.14 0.5 1.0e10 2.5E-3"),
            vec![
                Token::Float("3.14"),
                Token::Float("0.5"),
                Token::Float("1.0e10"),
                Token::Float("2.5E-3"),
            ]
        );
    }

    #[test]
    fn raw_and_interpolated_strings() {
        assert_eq!(
            tokens(r#"r"raw\nstring" f"hello {name}""#),
            vec![
                Token::RawString(r#"r"raw\nstring""#),
                Token::InterpolatedString("f\"hello {name}\""),
            ]
        );
    }

    #[test]
    fn interpolated_string_allows_nested_string_literals() {
        assert_eq!(
            tokens(r#"f"x={func("a")}""#),
            vec![Token::InterpolatedString(r#"f"x={func("a")}""#)]
        );
    }

    #[test]
    fn interpolation_reads_comments_and_nested_fstrings_by_lexer_rules() {
        for source in [
            "f\"{x // }\n}\"",
            "f\"{x /* } /* } */ } */}\"",
            r#"f"{f"{"}"}"}""#,
            r#"f"{f"{x}" + "}"}""#,
            r#"f"{b"}" == r"}"}""#,
        ] {
            assert_eq!(
                tokens(source),
                vec![Token::InterpolatedString(source)],
                "{source:?}"
            );
        }
        // A brace in a comment does not close the interpolation.
        assert_eq!(interpolation_end(b"{x // }\n} tail", 1), 8);
        // `f` and `r` are literal prefixes only where a token starts.
        assert_eq!(interpolation_end(br#"{elf"{"} tail"#, 1), 7);
    }

    #[test]
    fn interpolation_comment_left_open_ends_the_literal_unterminated() {
        assert_eq!(
            tokens("f\"{x /* }\""),
            vec![Token::Error(LexError::UnterminatedString)]
        );
    }

    #[test]
    fn only_a_newline_ends_a_line_comment_or_character_literal() {
        // A carriage return is whitespace: CR LF endings read as LF, and a
        // lone CR ends neither form.
        assert_eq!(
            tokens("a // note\r\nb"),
            vec![Token::Identifier("a"), Token::Identifier("b")]
        );
        assert_eq!(tokens("a // note\rb"), vec![Token::Identifier("a")]);
        assert_eq!(tokens("'\r'"), vec![Token::CharLit("'\r'")]);
        assert_eq!(
            tokens("'a\n'"),
            vec![
                Token::Error(LexError::UnterminatedChar),
                Token::Error(LexError::UnterminatedChar)
            ]
        );
    }

    #[test]
    fn doubled_brace_ends_the_literal_at_its_own_quote() {
        // `{{` is refused by the parser, which names it; the literal still
        // ends at its closing quote rather than running on as unterminated.
        assert_eq!(
            tokens(r#"f"a {{ b" x"#),
            vec![
                Token::InterpolatedString(r#"f"a {{ b""#),
                Token::Identifier("x"),
            ]
        );
    }

    #[test]
    fn nested_unclosed_interpolations_scan_each_start_once() {
        // Each unclosed `{{` once rescanned the rest of the input at every
        // nesting level; twenty levels never finished.
        let level = r#"f"{{{{n{{{{"#;
        let source = format!("{}\"", level.repeat(20));
        let tokens = lex(&source);
        assert!(!tokens.is_empty());
        assert_eq!(tokens.last().map(|(_, span)| span.end), Some(source.len()));
    }

    #[test]
    fn interpolated_string_still_stops_at_outer_quote() {
        assert_eq!(
            tokens(r#"f"x={func("a")}" "tail""#),
            vec![
                Token::InterpolatedString(r#"f"x={func("a")}""#),
                Token::StringLit(r#""tail""#),
            ]
        );
    }

    #[test]
    fn regex_literals_tokenize() {
        // Basic regex literal with whitespace class
        assert_eq!(
            tokens(r#"re"\s+""#),
            vec![Token::RegexLiteral(r#"re"\s+""#)]
        );
        // Dot escape — a literal dot in regex
        assert_eq!(tokens(r#"re"\.""#), vec![Token::RegexLiteral(r#"re"\.""#)]);
        // Escaped quote inside regex literal
        assert_eq!(
            tokens(r#"re"^\"quoted\"$""#),
            vec![Token::RegexLiteral(r#"re"^\"quoted\"$""#)]
        );
        // Named capture group
        assert_eq!(
            tokens(r#"re"(?P<token>.+)""#),
            vec![Token::RegexLiteral(r#"re"(?P<token>.+)""#)]
        );
        // Multiple regex literals separated by whitespace
        assert_eq!(
            tokens(r#"re"^[0-9]+$" re"https?://""#),
            vec![
                Token::RegexLiteral(r#"re"^[0-9]+$""#),
                Token::RegexLiteral(r#"re"https?://""#),
            ]
        );
    }

    #[test]
    fn every_tabled_suffix_and_prefix_lexes_as_its_literal() {
        for (suffix, _) in DURATION_UNITS {
            let literal = format!("7{suffix}");
            assert_eq!(tokens(&literal), vec![Token::Duration(&literal)]);
        }
        for prefix in STRING_PREFIXES {
            let literal = format!("{prefix}\"x\"");
            let lexed = tokens(&literal);
            assert!(
                matches!(
                    lexed.as_slice(),
                    [Token::InterpolatedString(_)
                        | Token::RawString(_)
                        | Token::RegexLiteral(_)
                        | Token::ByteStringLit(_)]
                ),
                "`{literal}` lexed as {lexed:?}"
            );
        }
    }

    #[test]
    fn duration_literals() {
        assert_eq!(
            tokens("100ms 5s 1h 200ns 50us 30m"),
            vec![
                Token::Duration("100ms"),
                Token::Duration("5s"),
                Token::Duration("1h"),
                Token::Duration("200ns"),
                Token::Duration("50us"),
                Token::Duration("30m"),
            ]
        );
        assert_eq!(
            tokens("0.25s 1.5ms 0.1us 2_000.000_001ms 0.1ns"),
            vec![
                Token::Duration("0.25s"),
                Token::Duration("1.5ms"),
                Token::Duration("0.1us"),
                Token::Duration("2_000.000_001ms"),
                Token::Duration("0.1ns"),
            ]
        );
    }

    #[test]
    fn identifiers_vs_keywords() {
        assert_eq!(
            tokens("foo fn bar let _priv"),
            vec![
                Token::Identifier("foo"),
                Token::Fn,
                Token::Identifier("bar"),
                Token::Let,
                Token::Identifier("_priv"),
            ]
        );
    }

    #[test]
    fn delimiters() {
        assert_eq!(
            tokens("( ) { } [ ] ; , :"),
            vec![
                Token::LeftParen,
                Token::RightParen,
                Token::LeftBrace,
                Token::RightBrace,
                Token::LeftBracket,
                Token::RightBracket,
                Token::Semicolon,
                Token::Comma,
                Token::Colon,
            ]
        );
    }

    #[test]
    fn comments_are_skipped() {
        assert_eq!(
            tokens("a // line comment\nb /* block */ c"),
            vec![
                Token::Identifier("a"),
                Token::Identifier("b"),
                Token::Identifier("c")
            ]
        );
    }

    #[test]
    fn doc_comments_emitted() {
        let toks = tokens("/// doc line\na");
        assert_eq!(
            toks,
            vec![Token::DocComment("/// doc line"), Token::Identifier("a")]
        );
    }

    #[test]
    fn four_or_more_slashes_are_a_plain_comment() {
        assert_eq!(tokens("//// banner\na"), vec![Token::Identifier("a")]);
        assert_eq!(tokens("///////\na"), vec![Token::Identifier("a")]);
        assert_eq!(
            tokens("///\na"),
            vec![Token::DocComment("///"), Token::Identifier("a")]
        );
    }

    #[test]
    fn a_fragment_does_not_skip_a_byte_order_mark() {
        assert!(matches!(lex_fragment("\u{FEFF}n")[0].0, Token::Error(_)));
        assert!(matches!(lex("\u{FEFF}n")[0].0, Token::Identifier("n")));
    }

    #[test]
    fn a_leading_byte_order_mark_is_skipped() {
        let source = "\u{FEFF}let x";
        let lexed = lex(source);
        assert_eq!(lexed[0], (Token::Let, Span { start: 3, end: 6 }));
        assert_eq!(
            Lexer::new(source).next(),
            Some((Token::Let, Span { start: 3, end: 6 }))
        );
        // Only the first character of a file may be a byte-order mark.
        assert!(matches!(
            lex("let \u{FEFF}x")[1].0,
            Token::Error(LexError::UnexpectedCharacter)
        ));
    }

    #[test]
    fn inner_doc_comments_emitted() {
        let toks = tokens("//! inner doc\na");
        assert_eq!(
            toks,
            vec![
                Token::InnerDocComment("//! inner doc"),
                Token::Identifier("a")
            ]
        );
    }

    #[test]
    fn regular_comments_still_skipped() {
        let toks = tokens("a // regular\nb");
        assert_eq!(toks, vec![Token::Identifier("a"), Token::Identifier("b")]);
    }

    #[test]
    fn nested_block_comments() {
        assert_eq!(
            tokens("x /* outer /* inner */ still comment */ y"),
            vec![Token::Identifier("x"), Token::Identifier("y")]
        );
    }

    #[test]
    fn unterminated_block_comment_emits_error_token() {
        assert!(
            tokens("/* unterminated").contains(&Token::Error(LexError::UnterminatedBlockComment))
        );
    }

    #[test]
    fn unterminated_quoted_literals_name_their_reason() {
        for source in ["\"open", "b\"open", "r\"open", "re\"open", "f\"open {x}"] {
            assert_eq!(
                tokens(source),
                vec![Token::Error(LexError::UnterminatedString)],
                "{source}"
            );
        }
        assert_eq!(
            tokens("'a\nb"),
            vec![
                Token::Error(LexError::UnterminatedChar),
                Token::Identifier("b")
            ]
        );
    }

    #[test]
    fn string_bodies_span_lines_and_keep_every_escape_for_the_parser() {
        assert_eq!(
            tokens("\"one\ntwo\" \"a\\\nb\" \"\\\"\""),
            vec![
                Token::StringLit("\"one\ntwo\""),
                Token::StringLit("\"a\\\nb\""),
                Token::StringLit("\"\\\"\""),
            ]
        );
    }

    #[test]
    fn char_literal_takes_its_whole_line_body() {
        assert_eq!(
            tokens(r"'ab' '\'' '\u{1F600}' ''"),
            vec![
                Token::CharLit("'ab'"),
                Token::CharLit(r"'\''"),
                Token::CharLit(r"'\u{1F600}'"),
                Token::CharLit("''"),
            ]
        );
    }

    #[test]
    fn numeric_suffixes_are_refused_with_the_literal() {
        for source in ["1u8", "2.0f32", "5sec", "7f", "1.0e1_0", "00x5"] {
            assert_eq!(
                tokens(source),
                vec![Token::Error(LexError::NumericSuffix)],
                "{source}"
            );
        }
        for source in ["1e10", "1E3", "2e-3", "4e+2"] {
            assert_eq!(
                tokens(source),
                vec![Token::Error(LexError::ExponentWithoutFraction)],
                "{source}"
            );
        }
        for source in ["0x", "0b102", "0o8", "0x_FF", "0xG", "0b"] {
            assert_eq!(
                tokens(source),
                vec![Token::Error(LexError::InvalidRadixDigit)],
                "{source}"
            );
        }
    }

    #[test]
    fn numeric_neighbours_keep_their_tokens() {
        assert_eq!(
            tokens("5s 100ms 1.5s 1..5 0x1e10 1_000 0b1_ 1.0.max"),
            vec![
                Token::Duration("5s"),
                Token::Duration("100ms"),
                Token::Duration("1.5s"),
                Token::Integer("1"),
                Token::DotDot,
                Token::Integer("5"),
                Token::Integer("0x1e10"),
                Token::Integer("1_000"),
                Token::Integer("0b1_"),
                Token::Float("1.0"),
                Token::Dot,
                Token::Identifier("max"),
            ]
        );
    }

    #[test]
    fn tuple_index_pair_splits_digit_parts() {
        assert_eq!(tuple_index_pair("0.1"), Some(("0", "1")));
        assert_eq!(tuple_index_pair("12.3"), Some(("12", "3")));
        assert_eq!(tuple_index_pair("0.01"), Some(("0", "01")));
        assert_eq!(tuple_index_pair("1_0.2"), Some(("1_0", "2")));
        assert_eq!(tuple_index_pair("1.0e5"), None);
    }

    #[test]
    fn tuple_index_is_plain_decimal() {
        for index in ["0", "1", "12", "99999999999999999999"] {
            assert!(is_tuple_index(index), "{index}");
        }
        for spelling in ["00", "01", "1_0", "0x1", "0b1", "1_", ""] {
            assert!(!is_tuple_index(spelling), "{spelling}");
        }
    }

    #[test]
    fn span_tracking() {
        let result = lex("fn main");
        assert_eq!(result.len(), 2);
        assert_eq!(result[0], (Token::Fn, Span { start: 0, end: 2 }));
        assert_eq!(
            result[1],
            (Token::Identifier("main"), Span { start: 3, end: 7 })
        );
    }

    #[test]
    fn lexer_struct_iteration() {
        let mut lexer = Lexer::new("let x = 42;");
        assert_eq!(lexer.next().map(|(t, _)| t), Some(Token::Let));
        assert_eq!(lexer.next().map(|(t, _)| t), Some(Token::Identifier("x")));
        assert_eq!(lexer.next().map(|(t, _)| t), Some(Token::Equal));
        assert_eq!(lexer.next().map(|(t, _)| t), Some(Token::Integer("42")));
        assert_eq!(lexer.next().map(|(t, _)| t), Some(Token::Semicolon));
        assert!(lexer.next().is_none());
    }

    #[test]
    fn wrapping_ops_single_token() {
        // `&+`, `&-`, `&*` with no whitespace each lex as a single wrapping-op
        // token, NOT as `Ampersand` followed by `Plus`/`Minus`/`Star`.
        assert_eq!(tokens("&+"), vec![Token::AmpPlus]);
        assert_eq!(tokens("&-"), vec![Token::AmpMinus]);
        assert_eq!(tokens("&*"), vec![Token::AmpStar]);
    }

    #[test]
    fn wrapping_ops_spaced_are_two_tokens() {
        // `& +` (with whitespace) is `Ampersand` + `Plus` — NOT a wrapping op.
        // This is the disambiguation rule: spacing determines operator identity.
        assert_eq!(tokens("& +"), vec![Token::Ampersand, Token::Plus]);
        assert_eq!(tokens("& -"), vec![Token::Ampersand, Token::Minus]);
        assert_eq!(tokens("& *"), vec![Token::Ampersand, Token::Star]);
    }

    #[test]
    fn wrapping_ops_in_expression_context() {
        // Verify that `a &+ b` lexes correctly in a typical use position.
        assert_eq!(
            tokens("a &+ b"),
            vec![
                Token::Identifier("a"),
                Token::AmpPlus,
                Token::Identifier("b"),
            ]
        );
        assert_eq!(
            tokens("x &- 1"),
            vec![Token::Identifier("x"), Token::AmpMinus, Token::Integer("1"),]
        );
        assert_eq!(
            tokens("m &* n"),
            vec![
                Token::Identifier("m"),
                Token::AmpStar,
                Token::Identifier("n"),
            ]
        );
    }

    #[test]
    fn unsafe_keyword_recognised() {
        // `unsafe` must lex to Token::Unsafe, not an identifier.
        assert_eq!(tokens("unsafe"), vec![Token::Unsafe]);
        // Verify keyword_str round-trip.
        assert_eq!(Token::Unsafe.keyword_str(), Some("unsafe"));
        // Identifiers that start with "unsafe" must not be mistaken for the keyword.
        assert_eq!(tokens("unsafe_ptr"), vec![Token::Identifier("unsafe_ptr")]);
    }

    #[test]
    fn is_operator_covers_wrapping_arithmetic() {
        assert!(Token::AmpPlus.is_operator());
        assert!(Token::AmpMinus.is_operator());
        assert!(Token::AmpStar.is_operator());
    }

    #[test]
    fn is_decl_keyword_covers_named_declarations() {
        // Every keyword that introduces a named binding must return true.
        assert!(Token::Let.is_decl_keyword());
        assert!(Token::Var.is_decl_keyword());
        assert!(Token::Const.is_decl_keyword());
        assert!(Token::Fn.is_decl_keyword());
        assert!(Token::Actor.is_decl_keyword());
        assert!(Token::Enum.is_decl_keyword());
        assert!(Token::Trait.is_decl_keyword());
        assert!(Token::Supervisor.is_decl_keyword());
        assert!(Token::Type.is_decl_keyword());
        // `machine` introduces a named state-machine type — must be included.
        assert!(Token::Machine.is_decl_keyword());
        // `state` introduces a named state declaration inside a machine body.
        assert!(Token::State.is_decl_keyword());
        // A non-decl keyword must return false.
        assert!(!Token::If.is_decl_keyword());
        assert!(!Token::Return.is_decl_keyword());
    }

    #[test]
    fn is_type_decl_keyword_covers_type_declarations() {
        // Every keyword that introduces a named type must return true.
        assert!(Token::Actor.is_type_decl_keyword());
        assert!(Token::Enum.is_type_decl_keyword());
        assert!(Token::Trait.is_type_decl_keyword());
        assert!(Token::Supervisor.is_type_decl_keyword());
        assert!(Token::Type.is_type_decl_keyword());
        // `machine` declares a named type — must be included.
        assert!(Token::Machine.is_type_decl_keyword());
        // Non-type-decl keywords must return false.
        assert!(!Token::Let.is_type_decl_keyword());
        assert!(!Token::Fn.is_type_decl_keyword());
        assert!(!Token::If.is_type_decl_keyword());
    }

    #[test]
    fn struct_lexes_as_identifier() {
        assert_eq!(tokens("struct"), vec![Token::Identifier("struct")]);
    }

    #[test]
    fn keyword_category_matches_keywords_table() {
        for &(spelling, expected) in KEYWORDS {
            let lexed = tokens(spelling);
            assert_eq!(lexed.len(), 1, "keyword `{spelling}` must lex as one token");
            assert_eq!(lexed[0].keyword_category(), Some(expected), "{spelling}");
        }
        assert_eq!(Token::Identifier("foo").keyword_category(), None);
        assert_eq!(Token::Plus.keyword_category(), None);
    }
}
