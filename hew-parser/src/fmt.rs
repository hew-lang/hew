//! Pretty-printer that converts an AST back to canonical Hew source text.

pub mod fidelity;

use std::fmt::Write as _;
use std::ops::Range;

use finl_unicode::categories::CharacterCategories;

use crate::ast::{
    sym, ActorDecl, ActorInit, Attribute, AttributeArg, BinaryOp, BinaryStep, Block, CallArg,
    ChildClause, ChildSpec, CompoundAssignOp, ConditionItem, ConstDecl, ElseBlock, Expr,
    ExternBlock, ExternFnDecl, FieldDecl, FieldLabel, FnDecl, Ident, ImplDecl, ImportDecl,
    ImportSpec, IntRadix, Item, LambdaParam, Literal, MachineDecl, MachineState, MachineTransition,
    MachineTransitionBodyForm, MachineTrigger, MailboxDecl, MatchArm, NamingCase,
    NominalPatternPayload, OverflowPolicy, Param, ParameterOwnership, Path, Pattern, PatternField,
    Program, QualifiedAssocPath, ReceiveFnDecl, RecordDecl, RecordKind, RestartPolicy, SelectArm,
    Span, Spanned, Stmt, StopBound, StringPart, SupervisorDecl, SupervisorStrategy, TimeoutClause,
    TraitBound, TraitDecl, TraitItem, TraitMethod, TypeAliasDecl, TypeBodyItem, TypeDecl,
    TypeDeclKind, TypeExpr, TypeParam, UnaryOp, VariantDecl, VariantKind, Visibility, WhereClause,
    WireMetadata, WireReserved,
};

/// Format a duration in nanoseconds to the most natural unit suffix.
fn format_duration_ns(ns: i64) -> String {
    if ns == 0 {
        return "0ns".to_string();
    }
    if ns % 3_600_000_000_000 == 0 {
        format!("{}h", ns / 3_600_000_000_000)
    } else if ns % 60_000_000_000 == 0 {
        format!("{}m", ns / 60_000_000_000)
    } else if ns % 1_000_000_000 == 0 {
        format!("{}s", ns / 1_000_000_000)
    } else if ns % 1_000_000 == 0 {
        format!("{}ms", ns / 1_000_000)
    } else if ns % 1_000 == 0 {
        format!("{}us", ns / 1_000)
    } else {
        format!("{ns}ns")
    }
}

/// Format an AST [`Program`] as canonical Hew source text (comments are not preserved).
#[must_use]
pub fn format_program(program: &Program) -> String {
    let mut f = Formatter::with_tokens("", &[], Vec::new());
    f.format_program(program);
    f.output
}

/// Render expanded syntax with display-only hygiene context annotations.
#[must_use]
pub fn format_expanded_program(program: &Program) -> String {
    let mut f = Formatter::with_tokens("", &[], Vec::new());
    f.show_contexts = true;
    f.format_program(program);
    f.output
}

/// Render one expanded declaration with hygiene contexts.
#[must_use]
pub fn format_expanded_item(item: &Item, span: &Span) -> String {
    let mut f = Formatter::with_tokens("", &[], Vec::new());
    f.show_contexts = true;
    f.format_item(item, span.start, span.end);
    f.output
}

/// Render one expanded default trait method with hygiene contexts.
#[must_use]
pub fn format_expanded_trait_method(method: &TraitMethod) -> String {
    let mut f = Formatter::with_tokens("", &[], Vec::new());
    f.show_contexts = true;
    f.format_trait_method(method);
    f.output
}

/// Render one expanded expression with hygiene contexts.
#[must_use]
pub fn format_expanded_expression(expr: &Expr, span: &Span) -> String {
    let mut f = Formatter::with_tokens("", &[], Vec::new());
    f.show_contexts = true;
    f.format_expr(&(expr.clone(), span.clone()));
    f.output
}

/// Format one expression as canonical Hew source text: the text a failed
/// `assert` reports for its condition.
#[must_use]
pub fn format_expression(expr: &Spanned<Expr>) -> String {
    let mut f = Formatter::with_tokens("", &[], Vec::new());
    f.format_expr(expr);
    f.output
}

/// Format one type annotation as canonical Hew source text, for a diagnostic
/// that suggests how to respell the declaration carrying it.
#[must_use]
pub fn format_type(ty: &Spanned<TypeExpr>) -> String {
    let mut f = Formatter::with_tokens("", &[], Vec::new());
    f.format_type_expr(ty);
    f.output
}

/// Lex `source` once into `(token, start..end)` pairs for formatter passes.
pub(crate) fn lex_source(source: &str) -> Vec<(hew_lexer::Token<'_>, Range<usize>)> {
    hew_lexer::Lexer::new(source)
        .map(|(token, span)| (token, span.start..span.end))
        .collect()
}

/// Format an AST [`Program`] as canonical Hew source text, preserving comments from `source`.
#[must_use]
pub fn format_source(source: &str, program: &Program) -> String {
    let tokens = lex_source(source);
    let crlf = fidelity::uses_crlf_from_tokens(source, &tokens);
    format_source_with_tokens(source, program, &tokens, crlf)
}

/// Which commas between a list's brackets separate its items. Those inside
/// nested brackets never do.
enum ListCommas<T> {
    Every,
    /// Type and parameter lists, where `<` always opens type arguments.
    OutsideAngles,
    /// Expression lists, where only the parser can tell the type arguments of
    /// `f<A, B>()` from the comparisons `a < b, c > d`. Gives the span of an
    /// item's expression.
    OutsideExprs(fn(&T) -> &Span),
}

fn is_doc_comment(token: &hew_lexer::Token<'_>) -> bool {
    matches!(
        token,
        hew_lexer::Token::DocComment(_) | hew_lexer::Token::InnerDocComment(_)
    )
}

/// Whether `text` written right after `before` still reads as the same tokens.
fn stays_apart(before: &str, text: &str) -> bool {
    let joined = format!("{before}{text}");
    let spans = |source| {
        hew_lexer::lex(source)
            .into_iter()
            .map(|(_, span)| (span.start, span.end))
    };
    spans(&joined).eq(spans(before).chain(std::iter::once((before.len(), joined.len()))))
}

fn format_source_with_tokens(
    source: &str,
    program: &Program,
    tokens: &[(hew_lexer::Token<'_>, Range<usize>)],
    crlf: bool,
) -> String {
    // Doc comments travel with the other comments, so they keep their place
    // among attributes and declarations exactly as written.
    let comments = extract_comments_from_tokens(source, tokens, true);
    // The lexer yields doc comments as tokens. Here they are comments only, so
    // a lookup for the token at or after a position never lands on one.
    let tokens: Vec<_> = tokens
        .iter()
        .filter(|(token, _)| !is_doc_comment(token))
        .cloned()
        .collect();
    let mut f = Formatter::with_tokens(source, &tokens, comments);
    f.format_program(program);
    f.flush_comments_before(usize::MAX);
    with_line_endings(f.output, crlf)
}

/// `text` with every line break between its tokens written as `\r\n` when
/// `crlf`, else `\n`. Breaks inside literals are program content and stay.
fn with_line_endings(text: String, crlf: bool) -> String {
    if !crlf && !text.contains('\r') {
        return text;
    }
    let tokens = lex_source(&text);
    let mut out = String::with_capacity(text.len());
    let mut gap_start = 0;
    for (start, end) in line_ending_spans_from_tokens(text.len(), &tokens) {
        out.push_str(&normalize_layout_line_endings(
            &text[gap_start..start],
            crlf,
        ));
        out.push_str(&text[start..end]);
        gap_start = end;
    }
    out
}

/// Normalize a layout gap, including comments. Consume the whole CR run
/// before each LF so normalization is idempotent even for `\r\r\n`.
/// Standalone CRs remain comment content; callers exclude literal and raw
/// macro spans, whose bytes are program content.
fn normalize_layout_line_endings(text: &str, crlf: bool) -> String {
    let mut out = String::with_capacity(text.len());
    for ch in text.chars() {
        if ch == '\n' {
            while out.ends_with('\r') {
                out.pop();
            }
            if crlf {
                out.push('\r');
            }
        }
        out.push(ch);
    }
    out
}

/// Contents protected from layout normalization. Raw macro token trees are
/// observable through `stringify!`, so their line endings must stay verbatim,
/// just like a string literal. Doc tokens, however, include a terminal CR
/// that belongs to their following line break.
pub(crate) fn line_ending_spans_from_tokens(
    text_len: usize,
    tokens: &[(hew_lexer::Token<'_>, Range<usize>)],
) -> Vec<(usize, usize)> {
    use hew_lexer::Token;

    let mut spans = Vec::with_capacity(tokens.len() + 1);
    let mut index = 0;
    while index < tokens.len() {
        let raw_macro = match tokens.get(index..index + 3) {
            Some([(Token::Identifier(name), _), (Token::Bang, _), (Token::LeftParen, _)]) => {
                !crate::macro_syntax::is_builtin_macro(name)
                    || index > 0 && matches!(tokens[index - 1].0, Token::Dot)
            }
            Some([(Token::Macro, _), (name, _), (Token::LeftBrace, _)]) => {
                crate::parser::Parser::is_ident_token(name)
            }
            _ => false,
        };
        if raw_macro {
            let mut depth = 0usize;
            let close = tokens[index + 2..].iter().position(|(token, _)| {
                match token {
                    Token::LeftParen
                    | Token::LeftBrace
                    | Token::LeftBracket
                    | Token::HashBracket => depth += 1,
                    Token::RightParen | Token::RightBrace | Token::RightBracket => {
                        depth = depth.saturating_sub(1);
                    }
                    _ => {}
                }
                depth == 0
            });
            if let Some(close) = close {
                let close = index + 2 + close;
                spans.push((tokens[index].1.start, tokens[close].1.end));
                index = close + 1;
                continue;
            }
        }
        let (token, span) = &tokens[index];
        let end = match token {
            Token::DocComment(t) | Token::InnerDocComment(t) => {
                span.start + t.trim_end_matches('\r').len()
            }
            _ => span.end,
        };
        spans.push((span.start, end));
        index += 1;
    }
    spans.push((text_len, text_len));
    spans
}

/// Format `program` with the comments of `source`, refusing any output that
/// would not reprint `source` faithfully.
///
/// # Errors
///
/// Returns the [`fidelity::FidelityError`] describing how the formatted text
/// would differ from `source` beyond layout.
pub fn format_checked(source: &str, program: &Program) -> Result<String, fidelity::FidelityError> {
    let raw_tokens = hew_lexer::lex(source);
    let source_tokens: Vec<_> = raw_tokens
        .iter()
        .map(|(token, span)| (token.clone(), span.start..span.end))
        .collect();
    let crlf = fidelity::uses_crlf_from_tokens(source, &source_tokens);
    let formatted = format_source_with_tokens(source, program, &source_tokens, crlf);
    fidelity::check_with_tokens(source, &raw_tokens, &source_tokens, crlf, &formatted)?;
    Ok(formatted)
}

struct Formatter<'a> {
    output: String,
    show_contexts: bool,
    indent: usize,
    source: &'a str,
    /// The source's tokens without its doc comments, which are in `comments`.
    tokens: &'a [(hew_lexer::Token<'a>, Range<usize>)],
    /// For each opening bracket token, the index of its closing token.
    closers: rustc_hash::FxHashMap<usize, usize>,
    /// For each closing bracket token, the index of its opening token.
    openers: rustc_hash::FxHashMap<usize, usize>,
    /// Opening parentheses already printed, or owned as syntax by the
    /// expression's parent (a call's parentheses around a sole argument).
    printed_parens: rustc_hash::FxHashSet<usize>,
    /// Depth of f-string interpolations being printed; their expressions sit
    /// inside one string token, so the formatter chooses their parentheses.
    interpolation_depth: usize,
    /// Keep every branch of a multiline `if` chain in the same layout.
    multiline_else_if: bool,
    comments: Vec<Comment>,
    next_comment: usize,
    prev_source_pos: usize,
}

impl<'a> Formatter<'a> {
    fn with_tokens(
        source: &'a str,
        tokens: &'a [(hew_lexer::Token<'a>, Range<usize>)],
        comments: Vec<Comment>,
    ) -> Self {
        let mut closers = rustc_hash::FxHashMap::default();
        let mut open = Vec::new();
        for (index, (token, _)) in tokens.iter().enumerate() {
            match token {
                hew_lexer::Token::LeftParen
                | hew_lexer::Token::LeftBracket
                | hew_lexer::Token::LeftBrace
                | hew_lexer::Token::HashBracket => open.push(index),
                hew_lexer::Token::RightParen
                | hew_lexer::Token::RightBracket
                | hew_lexer::Token::RightBrace => {
                    if let Some(opener) = open.pop() {
                        closers.insert(opener, index);
                    }
                }
                _ => {}
            }
        }
        let openers = closers
            .iter()
            .map(|(&open, &close)| (close, open))
            .collect();
        Self {
            output: String::new(),
            show_contexts: false,
            indent: 0,
            source,
            tokens,
            closers,
            openers,
            printed_parens: rustc_hash::FxHashSet::default(),
            interpolation_depth: 0,
            multiline_else_if: false,
            comments,
            next_comment: 0,
            prev_source_pos: 0,
        }
    }

    /// Index of the first source token starting at or after `pos`.
    fn token_at_or_after(&self, pos: usize) -> usize {
        self.tokens.partition_point(|(_, span)| span.start < pos)
    }

    /// Include a leading modifier when the AST span starts at the declaration keyword.
    fn start_with_modifier(&self, start: usize, modifiers: &[hew_lexer::Token<'_>]) -> usize {
        let preceding = self
            .token_at_or_after(start)
            .checked_sub(1)
            .and_then(|index| self.tokens.get(index));
        match preceding {
            Some((token, span)) if modifiers.contains(token) => span.start,
            _ => start,
        }
    }

    /// The first source token of a method, including attributes and visibility.
    fn method_start(&self, method: &FnDecl) -> usize {
        let start = self.start_with_modifier(
            method.fn_span.start,
            &[hew_lexer::Token::Pub, hew_lexer::Token::Package],
        );
        member_start(&method.attributes, start)
    }

    /// Start of the first source token at or after `from` and before `to`
    /// that satisfies `wanted`.
    fn find_token(
        &self,
        from: usize,
        to: usize,
        wanted: impl Fn(&hew_lexer::Token<'_>) -> bool,
    ) -> Option<usize> {
        self.tokens[self.token_at_or_after(from)..]
            .iter()
            .take_while(|(_, span)| span.start < to)
            .find(|(token, _)| wanted(token))
            .map(|(_, span)| span.start)
    }

    /// The grouping parentheses the source wraps around the expression at
    /// `span`, outermost first, as (open token, open, close) positions. The
    /// AST drops them, so the formatter reads them back from the tokens. A
    /// span may stop short of the `)` that closes a parenthesized last
    /// operand, so a layer's `)` may follow further `)` opened inside it.
    fn source_parens(&self, span: &Span) -> Vec<(usize, usize, usize)> {
        let mut layers = Vec::new();
        if self.source.is_empty() || span.start >= span.end || self.interpolation_depth > 0 {
            return layers;
        }
        let first = self.token_at_or_after(span.start);
        let end = self.token_at_or_after(span.end);
        if first == 0 || first >= end {
            return layers;
        }
        // The expression's last token; a span may reach just past a `)` it
        // does not own, or stop short of one it does.
        let mut last = end - 1;
        let mut open = first - 1;
        loop {
            if !matches!(self.tokens[open].0, hew_lexer::Token::LeftParen)
                || self.printed_parens.contains(&open)
                || self.is_call_paren(open)
            {
                break;
            }
            let Some(&close) = self.closers.get(&open) else {
                break;
            };
            if close < last {
                // A span can start inside its first operand's parentheses:
                // this group belongs to that operand, so look further out.
                if open == 0 {
                    break;
                }
                open -= 1;
                continue;
            }
            // The parser also treats a single element with a trailing comma
            // as a group. Any intervening closers must belong to inner groups.
            let encloses = close >= last
                && (last + 1..close).all(|i| {
                    (i + 1 == close && matches!(self.tokens[i].0, hew_lexer::Token::Comma))
                        || (matches!(self.tokens[i].0, hew_lexer::Token::RightParen)
                            && self.openers.get(&i).is_some_and(|&o| o > open))
                });
            if !encloses {
                break;
            }
            layers.push((open, self.tokens[open].1.start, self.tokens[close].1.start));
            last = close;
            if open == 0 {
                break;
            }
            open -= 1;
        }
        layers.reverse();
        layers
    }

    /// The start of the `name:` clause whose value is at `value`, two tokens
    /// before it: a comment after the `:` stays there.
    fn clause_start(&self, value: &Span) -> usize {
        self.token_at_or_after(value.start)
            .checked_sub(2)
            .and_then(|index| self.tokens.get(index))
            .map_or(value.start, |(_, span)| span.start)
    }

    /// Where the source text of the expression at `span` starts: at the
    /// outermost `(` written around it, or at the expression itself.
    fn source_start(&self, span: &Span) -> usize {
        self.source_parens(span)
            .first()
            .map_or(span.start, |&(_, open, _)| open)
    }

    /// Whether the source already parenthesizes the expression at `span`,
    /// so the formatter must not add its own layer.
    fn source_parenthesizes(&self, span: &Span) -> bool {
        !self.source_parens(span).is_empty()
    }

    /// Whether the formatter chooses parentheses for the expression at
    /// `span` from precedence. An expression read from source keeps exactly
    /// the parentheses written around it, since they parsed to this very
    /// tree; only a synthesized expression needs the formatter to decide.
    fn chooses_parens(&self, span: &Span) -> bool {
        self.source.is_empty() || span.start >= span.end || self.interpolation_depth > 0
    }

    /// Mark the argument parentheses of the call at `span`, its last `)`,
    /// as the call's own syntax rather than grouping.
    fn own_call_parens(&mut self, span: &Span) {
        let end = self.token_at_or_after(span.end);
        if end == 0 || !matches!(self.tokens[end - 1].0, hew_lexer::Token::RightParen) {
            return;
        }
        if let Some(&open) = self.openers.get(&(end - 1)) {
            self.printed_parens.insert(open);
        }
    }

    /// Whether the `(` token at `open` opens a call's argument list: it
    /// directly follows a name or a closing bracket, where a grouping
    /// parenthesis cannot stand.
    fn is_call_paren(&self, open: usize) -> bool {
        let Some((previous, _)) = open.checked_sub(1).map(|i| &self.tokens[i]) else {
            return false;
        };
        let after_dot = open >= 2 && matches!(self.tokens[open - 2].0, hew_lexer::Token::Dot);
        // `name from (source)` in a `select` arm: nothing else puts `from`
        // straight after a pattern.
        if matches!(previous, hew_lexer::Token::Identifier("from"))
            && open >= 2
            && matches!(
                self.tokens[open - 2].0,
                hew_lexer::Token::Identifier(_) | hew_lexer::Token::RightParen
            )
        {
            return false;
        }
        // `when` can be a contextual name, but also introduces a machine
        // guard. Calls mark their own parentheses before formatting arguments;
        // treating a guard's first group as a call would discard it.
        (crate::parser::Parser::is_ident_token(previous)
            && (!matches!(previous, hew_lexer::Token::When) || after_dot))
            || matches!(
                previous,
                hew_lexer::Token::RightParen
                    | hew_lexer::Token::RightBracket
                    | hew_lexer::Token::Question
            )
            || (after_dot
                && self.source[self.tokens[open - 1].1.clone()].starts_with(char::is_alphabetic))
    }

    /// The first `{` at or after `from`, before `to`.
    fn find_open_brace(&self, from: usize, to: usize) -> Option<usize> {
        self.find_token(from, to, |t| matches!(t, hew_lexer::Token::LeftBrace))
    }

    /// The first `}` at or after `from`, before `before`; `before` when none.
    fn find_block_close(&self, from: usize, before: usize) -> usize {
        let end = before.min(self.source.len());
        self.find_token(from, end, |t| matches!(t, hew_lexer::Token::RightBrace))
            .unwrap_or(end)
    }

    fn has_comments(&self) -> bool {
        !self.comments.is_empty()
    }

    // ------------------------------------------------------------------
    // Helpers
    // ------------------------------------------------------------------

    /// Append `s`. Each token of `s` that is the formatter's copy of the
    /// next source token first emits the comments written before that
    /// token, so a comment keeps its place between the same two tokens.
    fn write_ident(&mut self, ident: Ident) {
        self.write(ident.name.as_str());
        if self.show_contexts && ident.ctx != crate::ast::SyntaxContext::ROOT {
            let _ = write!(self.output, "/*ctx:{}*/", ident.ctx.row());
        }
    }

    fn write(&mut self, s: &str) {
        if self.source.is_empty() || !s.contains(|c: char| !c.is_whitespace()) {
            self.output.push_str(s);
            return;
        }
        let mut written = 0;
        for (_, span) in hew_lexer::Lexer::new(s) {
            let Some(mut at) = self.source_cursor() else {
                break;
            };
            let text = &s[span.start..span.end];
            // The source may spell this token as the front of a longer one:
            // a type list's `>` is half of a `>>`, a closure's `|` half of `||`.
            // A `,` or `;` the formatter drops, as after a block arm, is
            // stepped over.
            while !self.source[at.clone()].starts_with(text)
                && matches!(&self.source[at.clone()], "," | ";")
                && !matches!(text, "," | ";")
            {
                let next = self.token_at_or_after(at.end);
                let Some((_, span)) = self.tokens.get(next) else {
                    break;
                };
                at = span.clone();
            }
            if !self.source[at.clone()].starts_with(text) {
                continue;
            }
            let source_span = at.start..at.start + text.len();
            let pending = self
                .comments
                .get(self.next_comment)
                .is_some_and(|c| c.span.start < source_span.start);
            if pending {
                self.output.push_str(&s[written..span.start]);
                self.flush_inline_comments(source_span.start);
                written = if self.output.ends_with(char::is_whitespace) {
                    span.start
                } else {
                    // Keep the space the fragment put before this token.
                    s[written..span.start].trim_end().len() + written
                };
                if self.output.ends_with(char::is_whitespace) {
                    written = span.start;
                }
            }
            self.prev_source_pos = source_span.end;
        }
        self.output.push_str(&s[written..]);
    }

    /// The rest of the source token the cursor is in, or the whole next
    /// token when the cursor sits between tokens.
    fn source_cursor(&self) -> Option<Span> {
        let pos = self.prev_source_pos;
        let index = self.token_at_or_after(pos);
        if let Some((_, inside)) = index.checked_sub(1).and_then(|i| self.tokens.get(i)) {
            if inside.start < pos && pos < inside.end {
                return Some(pos..inside.end);
            }
        }
        self.tokens.get(index).map(|(_, span)| span.clone())
    }

    fn writeln(&mut self, s: &str) {
        self.write_indent();
        self.output.push_str(s);
        self.output.push('\n');
    }

    fn newline(&mut self) {
        self.output.push('\n');
    }

    /// Indent, unless a comment flushed just before already began the line.
    fn write_indent_at_line_start(&mut self) {
        if self.output.is_empty() || self.output.ends_with('\n') {
            self.write_indent();
        }
    }

    fn write_indent(&mut self) {
        for _ in 0..self.indent {
            self.output.push_str("    ");
        }
    }

    /// Write a comma-separated list using a per-item formatting closure.
    fn comma_sep<T>(&mut self, items: &[T], mut fmt_item: impl FnMut(&mut Self, &T)) {
        for (i, item) in items.iter().enumerate() {
            if i > 0 {
                self.write_token(", ", |t| matches!(t, hew_lexer::Token::Comma));
            }
            fmt_item(self, item);
        }
    }

    /// Write `open`, the items separated by commas, then `close`. When the
    /// source list between the bracket tokens `bounds` breaks across lines,
    /// keep one item per line. Nested groups lay out their own line breaks;
    /// `commas` tells the list's own commas from those inside its items. The
    /// broken layout ends the last item with a comma when `last_comma`.
    #[expect(
        clippy::too_many_arguments,
        reason = "one list printer for every bracket kind"
    )]
    fn delimited_list<T>(
        &mut self,
        open: &str,
        close: &str,
        items: &[T],
        bounds: Option<(usize, usize)>,
        commas: &ListCommas<T>,
        last_comma: bool,
        mut fmt_item: impl FnMut(&mut Self, &T),
    ) {
        let layout = bounds.and_then(|(open_token, close_token)| {
            let multiline = self.list_has_line_break(open_token, close_token);
            let starts = self.list_item_starts(open_token, close_token, items, commas);
            (multiline && starts.len() == items.len()).then_some((starts, open_token, close_token))
        });
        let Some((starts, open_token, close_token)) = layout else {
            // An empty list closes against its opener, as in `Empty {}`.
            let empty = items.is_empty();
            self.write(if empty { open.trim_end() } else { open });
            self.comma_sep(items, fmt_item);
            let mut close = close;
            if let Some((_, close_token)) = bounds {
                // A kept trailing comma goes before the comments after it.
                if let (Some(rest), Some((hew_lexer::Token::Comma, comma))) = (
                    close.trim_start().strip_prefix(','),
                    close_token.checked_sub(1).and_then(|i| self.tokens.get(i)),
                ) {
                    let comma = comma.clone();
                    self.flush_inline_comments(comma.start);
                    self.trim_trailing_spaces();
                    self.write(",");
                    self.prev_source_pos = comma.end;
                    close = rest;
                }
                // The cursor stops at the closer; writing it moves past.
                let close_pos = self.tokens[close_token].1.start;
                self.flush_inline_comments(close_pos);
                self.prev_source_pos = self.prev_source_pos.max(close_pos);
            }
            // A comment before the closer already ends with its space.
            if empty || self.output.ends_with(' ') {
                self.write(close.trim_start());
            } else {
                self.write(close);
            }
            return;
        };
        self.write(open.trim_end());
        self.newline();
        self.indent += 1;
        self.prev_source_pos = self.tokens[open_token].1.end;
        let last = items.len().saturating_sub(1);
        for (i, (item, start)) in items.iter().zip(starts).enumerate() {
            self.begin_member(start, false);
            self.write_indent();
            fmt_item(self, item);
            if i < last || last_comma {
                self.write(",");
            }
            self.newline();
        }
        let close_pos = self.tokens[close_token].1.start;
        self.flush_comments_before(close_pos);
        self.indent -= 1;
        self.write_indent();
        self.prev_source_pos = self.prev_source_pos.max(close_pos);
        // Every item already ends with its comma.
        self.write(close.trim_start().trim_start_matches(','));
    }

    /// Whether the list has a line break outside its nested bracket groups,
    /// including any line or multiline comments between its items.
    fn list_has_line_break(&self, open: usize, close: usize) -> bool {
        let mut index = open;
        while index < close {
            // `index` is a token at the list's own level; the next one
            // follows its nested group, when it opens one.
            let after = self
                .closers
                .get(&index)
                .filter(|_| index != open)
                .copied()
                .unwrap_or(index);
            let gap = self.tokens[after].1.end..self.tokens[after + 1].1.start;
            if self.source[gap].contains('\n') {
                return true;
            }
            index = after + 1;
        }
        false
    }

    /// Start of each comma-separated item between the bracket tokens `open`
    /// and `close`, skipping nested brackets, lambda parameter lists and type
    /// argument lists. A trailing comma adds no item.
    fn list_item_starts<T>(
        &self,
        open: usize,
        close: usize,
        items: &[T],
        commas: &ListCommas<T>,
    ) -> Vec<usize> {
        let angles = matches!(commas, ListCommas::OutsideAngles);
        let mut starts = Vec::new();
        let mut index = open + 1;
        let mut at_item_start = true;
        let mut angle_depth = 0usize;
        while index < close {
            let (token, span) = &self.tokens[index];
            if at_item_start {
                starts.push(span.start);
                at_item_start = false;
                // A lambda's `|a, b|` parameters hold commas of their own.
                let mut lambda = index;
                if matches!(token, hew_lexer::Token::Move) {
                    lambda += 1;
                }
                if lambda < close && matches!(self.tokens[lambda].0, hew_lexer::Token::Pipe) {
                    index = lambda + 1;
                    while index < close && !matches!(self.tokens[index].0, hew_lexer::Token::Pipe) {
                        index += 1;
                    }
                    index += 1;
                    continue;
                }
            }
            match token {
                hew_lexer::Token::Comma if angle_depth == 0 => {
                    at_item_start = match commas {
                        ListCommas::OutsideExprs(expr) => items
                            .get(starts.len() - 1)
                            .map(expr)
                            .is_none_or(|own| span.start < own.start || own.end <= span.end),
                        ListCommas::Every | ListCommas::OutsideAngles => true,
                    }
                }
                hew_lexer::Token::Less if angles => angle_depth += 1,
                hew_lexer::Token::Greater if angles && angle_depth > 0 => angle_depth -= 1,
                hew_lexer::Token::GreaterGreater if angles => {
                    angle_depth = angle_depth.saturating_sub(2);
                }
                _ => {
                    if let Some(&closer) = self.closers.get(&index) {
                        index = closer;
                    }
                }
            }
            index += 1;
        }
        starts
    }

    /// The bracket tokens of the list that ends the expression at `span`
    /// (a call's `(…)`, an array's `[…]`, a record literal's `{…}`).
    fn trailing_list(&self, span: &Span, closer: &str) -> Option<(usize, usize)> {
        let first = self.token_at_or_after(span.start);
        let end = self.token_at_or_after(span.end);
        // A span may stop just before its closer or run just past it.
        [end.checked_sub(1), Some(end)]
            .into_iter()
            .flatten()
            .filter(|&close| {
                close < self.tokens.len() && self.source[self.tokens[close].1.clone()] == *closer
            })
            .find_map(|close| {
                self.openers
                    .get(&close)
                    .filter(|&&open| open >= first)
                    .map(|&open| (open, close))
            })
    }

    /// The bracket tokens of the first `(…)` at or after `from`, outside any
    /// `<…>` generic parameter list: a declaration's parameter list.
    fn params_list(&self, from: usize) -> Option<(usize, usize)> {
        if self.source.is_empty() {
            return None;
        }
        let mut angle_depth = 0usize;
        for index in self.token_at_or_after(from)..self.tokens.len() {
            match self.tokens[index].0 {
                hew_lexer::Token::Less => angle_depth += 1,
                hew_lexer::Token::Greater => angle_depth = angle_depth.saturating_sub(1),
                hew_lexer::Token::GreaterGreater => angle_depth = angle_depth.saturating_sub(2),
                hew_lexer::Token::LeftParen if angle_depth == 0 => {
                    return self.closers.get(&index).map(|&close| (index, close));
                }
                hew_lexer::Token::LeftBrace | hew_lexer::Token::Semicolon => return None,
                _ => {}
            }
        }
        None
    }

    /// `{ ..base, name: value, ... }` — the one record-literal body spelling.
    /// The base comes first: it supplies every field the literal does not name,
    /// so reading it first reads the value in the order it is built.
    /// Write one named field initializer, keeping the shorthand `name` when
    /// the source wrote it that way and `name: value` otherwise.
    fn write_field_init(&mut self, name: Ident, label: Option<&FieldLabel>, value: &Spanned<Expr>) {
        self.write_ident(name);
        if !label.is_some_and(|label| label.shorthand) {
            self.write(": ");
            self.format_expr(value);
        }
    }

    /// Write a named field list's initializers separated by `, `.
    fn write_field_inits(&mut self, fields: &[(Ident, Spanned<Expr>)], labels: &[FieldLabel]) {
        for (i, (name, value)) in fields.iter().enumerate() {
            if i > 0 {
                self.write(", ");
            }
            self.write_field_init(*name, labels.get(i), value);
        }
    }

    fn format_record_literal_body(
        &mut self,
        fields: &[(Ident, Spanned<Expr>)],
        labels: &[FieldLabel],
        base: Option<&Spanned<Expr>>,
        bounds: Option<(usize, usize)>,
    ) {
        let fields: Vec<_> = fields
            .iter()
            .enumerate()
            .map(|(i, field)| (field, labels.get(i)))
            .collect();
        let write_field =
            |f: &mut Self,
             ((name, value), label): &(&(Ident, Spanned<Expr>), Option<&FieldLabel>)| {
                f.write_field_init(*name, *label, value);
            };
        let Some(base) = base else {
            self.delimited_list(
                " { ",
                " }",
                &fields,
                bounds,
                &ListCommas::OutsideExprs(|((_, value), _)| &value.1),
                true,
                write_field,
            );
            return;
        };
        let Some((false, dots)) = self.record_base_dots(&base.1) else {
            // Comments between the `{` and a leading base stay before its `..`.
            self.write(" {");
            if let Some((_, dots)) = self.record_base_dots(&base.1) {
                self.flush_inline_comments(dots);
            }
            self.write_base_space();
            self.format_spread(base);
            self.flush_comments_before_token_after(base.1.end);
            if !fields.is_empty() {
                self.trim_trailing_spaces();
                self.write(", ");
            }
            self.comma_sep(&fields, write_field);
            self.close_record_literal();
            return;
        };
        let split = fields
            .iter()
            .position(|(_, label)| label.is_some_and(|label| label.span.start > dots))
            .unwrap_or(fields.len());
        let (before, after) = fields.split_at(split);
        let next = self.token_after_record_base(base);
        let comma = self
            .tokens
            .get(next)
            .filter(|(token, _)| matches!(token, hew_lexer::Token::Comma))
            .map(|(_, span)| span.clone());
        let past_base = comma
            .as_ref()
            .or_else(|| {
                self.tokens
                    .get(next.saturating_sub(1))
                    .map(|(_, span)| span)
            })
            .map_or(base.1.end, |span| span.end);
        // A base written after a field moves first, unless a comment sits
        // beside it: moving the base would part the two.
        let has_own_comment = self.has_comment_before(dots)
            || (comma.is_some()
                && self
                    .tokens
                    .get(next + 1)
                    .is_some_and(|(_, span)| self.has_comment_before(span.start)));
        if has_own_comment {
            self.write(" { ");
            self.comma_sep(before, write_field);
            self.write(", ");
            self.flush_inline_comments(dots);
            self.format_spread(base);
            if comma.is_some() {
                self.write(",");
            }
            if !after.is_empty() {
                self.write(" ");
                self.comma_sep(after, write_field);
            }
        } else {
            self.write(" {");
            self.write_base_space();
            self.format_hoisted_base(base, dots);
            self.trim_trailing_spaces();
            self.write(", ");
            self.comma_sep(before, write_field);
            if after.is_empty() {
                // Comments after the last field stay after it.
                self.flush_inline_comments(dots);
                self.trim_trailing_spaces();
                self.prev_source_pos = past_base;
            } else {
                self.write_token(", ", |t| matches!(t, hew_lexer::Token::Comma));
                self.prev_source_pos = past_base;
                self.comma_sep(after, write_field);
            }
        }
        self.close_record_literal();
    }

    /// Write a record literal's `}`, which starts its line after a line comment.
    fn close_record_literal(&mut self) {
        self.flush_before_next_token(|t| matches!(t, hew_lexer::Token::RightBrace));
        if !self.output.trim_end_matches(' ').ends_with('\n') {
            self.trim_trailing_spaces();
            self.write(" ");
        }
        self.write("}");
    }

    /// The index of the token after a record base and its parentheses.
    fn token_after_record_base(&self, base: &Spanned<Expr>) -> usize {
        let mut index = self.token_at_or_after(base.1.end);
        while matches!(
            self.tokens.get(index),
            Some((hew_lexer::Token::RightParen, _))
        ) {
            index += 1;
        }
        index
    }

    /// Write `..value`: a record base or an array spread.
    fn format_spread(&mut self, value: &Spanned<Expr>) {
        self.write("..");
        self.format_after_dots(value);
    }

    /// Write the operand of a `..` or `..=` just printed. One that itself
    /// starts with a dot (`.Variant`) keeps a space before it, since `...` is
    /// a different token.
    fn format_after_dots(&mut self, operand: &Spanned<Expr>) {
        let start = self.output.len();
        self.format_expr(operand);
        if self.output[start..].starts_with('.') {
            self.output.insert(start, ' ');
        }
    }

    fn write_base_space(&mut self) {
        if !self.output.ends_with([' ', '\n']) {
            self.write(" ");
        }
    }

    /// Print a base the source wrote after the fields, `..` at `dots`, ahead
    /// of them. Only the comments from its `..` to the token after it go
    /// with it; those among the fields wait for the fields, and the source
    /// cursor comes back to them.
    fn format_hoisted_base(&mut self, base: &Spanned<Expr>, dots: usize) {
        let end = self
            .tokens
            .get(self.token_after_record_base(base))
            .map_or(self.source.len(), |(_, span)| span.start);
        let low = self
            .comments
            .partition_point(|c| c.span.start < dots)
            .max(self.next_comment);
        let high = self
            .comments
            .partition_point(|c| c.span.start < end)
            .max(low);
        let own: Vec<Comment> = self.comments.drain(low..high).collect();
        let rest = std::mem::replace(&mut self.comments, own);
        let (next_comment, cursor) = (self.next_comment, self.prev_source_pos);
        self.next_comment = 0;
        self.prev_source_pos = dots;
        self.format_spread(base);
        self.flush_inline_comments(end);
        self.comments = rest;
        self.next_comment = next_comment;
        self.prev_source_pos = cursor;
    }

    /// Whether the source wrote the field at `field` as its own token after
    /// an integer and a `.`, which would merge into a float if printed
    /// without a space.
    fn integer_then_field_token(&self, field: usize) -> bool {
        let index = self.token_at_or_after(field);
        self.tokens.get(index).is_some_and(|(token, span)| {
            span.start == field
                && matches!(
                    token,
                    hew_lexer::Token::Integer(_) | hew_lexer::Token::Float(_)
                )
        }) && index >= 2
            && matches!(self.tokens[index - 1].0, hew_lexer::Token::Dot)
            && matches!(self.tokens[index - 2].0, hew_lexer::Token::Integer(_))
    }

    /// Emit the comments between the pipes of a closure, or a lambda actor,
    /// written `| |` with no parameters, whose span starts at `start`.
    fn flush_comments_in_empty_pipes(&mut self, start: usize) {
        let mut index = self.token_at_or_after(start);
        while matches!(
            self.tokens.get(index),
            Some((hew_lexer::Token::Actor | hew_lexer::Token::Move, _))
        ) {
            index += 1;
        }
        if let (Some((hew_lexer::Token::Pipe, _)), Some((hew_lexer::Token::Pipe, close))) =
            (self.tokens.get(index), self.tokens.get(index + 1))
        {
            let close = close.start;
            self.flush_inline_comments(close);
        }
    }

    /// Whether a comment ends between the previous token and `pos`, the
    /// start of a token.
    fn has_comment_before(&self, pos: usize) -> bool {
        let index = self.token_at_or_after(pos);
        let previous_end = index.checked_sub(1).map_or(0, |i| self.tokens[i].1.end);
        self.comments
            .iter()
            .any(|c| c.span.start >= previous_end && c.span.end <= pos)
    }

    /// The offset of a record base's `..`, and whether the base is written
    /// first in its braces (after `{`) rather than after the fields.
    fn record_base_dots(&self, base: &Span) -> Option<(bool, usize)> {
        let mut index = self.token_at_or_after(base.start).checked_sub(1)?;
        while matches!(self.tokens.get(index)?.0, hew_lexer::Token::LeftParen) {
            index = index.checked_sub(1)?;
        }
        let (dots, span) = self.tokens.get(index)?;
        let (before, _) = self.tokens.get(index.checked_sub(1)?)?;
        matches!(dots, hew_lexer::Token::DotDot)
            .then(|| (matches!(before, hew_lexer::Token::LeftBrace), span.start))
    }

    fn format_qualified_assoc_path(&mut self, assoc: &QualifiedAssocPath) {
        if self.output.ends_with('<') {
            self.write(" ");
        }
        self.write("<");
        self.format_type_expr(&assoc.base);
        self.write(" as ");
        self.format_path(&assoc.trait_path);
        if let Some(args) = &assoc.trait_args {
            self.write("<");
            self.comma_sep(args, Formatter::format_type_expr);
            self.write(">");
        }
        self.write(">");
        for member in &assoc.members {
            self.write(".");
            self.write_ident(*member);
        }
    }

    fn format_path(&mut self, path: &Path) {
        self.write(&path.to_string());
    }

    fn write_visibility(&mut self, vis: Visibility) {
        match vis {
            Visibility::Private => {}
            Visibility::Pub => self.write("pub "),
            Visibility::Package => self.write("package "),
        }
    }

    /// Emit an outer (`///`) or inner (`//!`) doc-comment block, one line per
    /// `\n` in the stored content. The parser strips the prefix and one
    /// leading space; we add them back. Empty lines emit the prefix alone,
    /// matching parser input.
    fn write_doc_comment(&mut self, doc: &str, prefix: &str) {
        for line in doc.split('\n') {
            self.write_indent();
            if line.is_empty() {
                self.write(prefix);
                self.write("\n");
            } else {
                self.write(prefix);
                self.write(" ");
                self.write(line);
                self.write("\n");
            }
        }
    }

    /// Emit a declaration's doc comment from the AST. With source, doc
    /// comments are flushed in place like any other comment instead.
    fn write_outer_doc(&mut self, doc: Option<&String>) {
        if !self.source.is_empty() {
            return;
        }
        if let Some(d) = doc {
            self.write_doc_comment(d, "///");
        }
    }

    // ------------------------------------------------------------------
    // Comment flushing
    // ------------------------------------------------------------------

    fn flush_comments_before(&mut self, pos: usize) {
        while self.next_comment < self.comments.len()
            && self.comments[self.next_comment].span.start < pos
        {
            self.flush_one_comment();
        }
    }

    fn flush_block_end_comments(&mut self, scope_end: usize) {
        if self.has_comments() {
            let brace = self.find_block_close(self.prev_source_pos, scope_end);
            // Comments in `[prev_source_pos, brace)` whose source column is at
            // or before the closing `}`'s column are typed at outer indent and
            // logically document the next branch in an `if/else if/else` chain
            // (or a similar trailing construct), e.g.
            //     if cond {
            //         body
            //     // documents next branch
            //     } else if other {
            // Emit those at the outer indent so they round-trip stably; emit
            // anything at deeper column with the inner indent (the default).
            let brace_col = source_column(self.source, brace);
            while self.next_comment < self.comments.len()
                && self.comments[self.next_comment].span.start < brace
            {
                let c_start = self.comments[self.next_comment].span.start;
                let outer = !is_trailing_comment(self.source, c_start)
                    && source_column(self.source, c_start) <= brace_col
                    && self.indent > 0;
                if outer {
                    self.indent -= 1;
                    self.flush_one_comment();
                    self.indent += 1;
                } else {
                    self.flush_one_comment();
                }
            }
            // The cursor stops at the `}` itself; writing it moves past.
            if brace < self.source.len() {
                self.prev_source_pos = brace;
            }
        }
    }

    /// Emit exactly one pending comment (the next one) using the comment-flush
    /// rules that `flush_comments_before` applies. Caller is responsible for
    /// any indent adjustment around the call.
    fn flush_one_comment(&mut self) {
        let idx = self.next_comment;
        if is_trailing_comment(self.source, self.comments[idx].span.start) {
            if self.output.ends_with('\n') {
                self.output.pop();
            }
            self.write(" ");
        } else {
            let gap_start = self.prev_source_pos.min(self.source.len());
            let gap_end = self.comments[idx].span.start.min(self.source.len());
            if gap_start < gap_end {
                let newlines = self.source[gap_start..gap_end]
                    .chars()
                    .filter(|&c| c == '\n')
                    .count();
                if self.prev_source_pos > 0 && newlines > 1 && !self.output.ends_with("\n\n") {
                    self.newline();
                }
            }
            self.write_indent();
        }

        let text = self.comments[idx].text.clone();
        self.write(&text);
        self.newline();
        self.prev_source_pos = self.comments[idx].span.end;
        self.next_comment += 1;
    }

    fn flush_comments_and_separate(&mut self, pos: usize, needs_blank_line: bool) {
        let had_comments = self.next_comment;
        self.flush_comments_before(pos);
        let flushed_comments = self.next_comment > had_comments;
        if needs_blank_line && !flushed_comments && !self.output.ends_with("\n\n") {
            self.newline();
        }
        if flushed_comments {
            self.keep_blank_line_before(pos);
        }
    }

    /// Whether the author left a blank line directly before `pos`, or before
    /// the doc comments that open the declaration at `pos`. Doc comments come
    /// from the lexer, so a string whose text looks like one is never taken
    /// for one.
    fn blank_line_before(&self, pos: usize) -> bool {
        let mut pos = pos.min(self.source.len());
        let mut index = self.comments.partition_point(|c| c.span.start < pos);
        while let Some(comment) = index.checked_sub(1).map(|i| &self.comments[i]) {
            let own_line_doc = comment.text.starts_with("///")
                && !is_trailing_comment(self.source, comment.span.start)
                && self.source[comment.span.end..pos].trim().is_empty();
            if !own_line_doc {
                break;
            }
            pos = comment.span.start;
            index -= 1;
        }
        let before = &self.source[..pos];
        let leading = &before[before.trim_end().len()..];
        leading.matches('\n').count() > 1
    }

    /// After flushing comments, keep a blank line the author left between
    /// the last of them and the declaration at `pos`.
    fn keep_blank_line_before(&mut self, pos: usize) {
        let gap = self.source.get(self.prev_source_pos..pos).unwrap_or("");
        if gap.matches('\n').count() > 1 && !self.output.ends_with("\n\n") {
            self.newline();
        }
    }

    /// Emit the comments before `pos` from inside an expression. The
    /// expression continues after them on a continuation line, so a comment
    /// keeps its place between the same two tokens: a trailing comment stays
    /// on the line it trails and an own-line comment gets its own line.
    fn flush_inline_comments(&mut self, pos: usize) {
        if self
            .comments
            .get(self.next_comment)
            .is_none_or(|c| c.span.start >= pos)
        {
            return;
        }
        while let Some(comment) = self.comments.get(self.next_comment) {
            if comment.span.start >= pos {
                break;
            }
            let text = comment.text.clone();
            let trailing = is_trailing_comment(self.source, comment.span.start);
            let line_comment = text.starts_with("//")
                || (text.contains('\n')
                    && self.source[comment.span.end..]
                        .chars()
                        .take_while(|c| c.is_whitespace())
                        .any(|c| c == '\n'));
            self.prev_source_pos = comment.span.end;
            self.next_comment += 1;
            while self.output.ends_with(' ') {
                self.output.pop();
            }
            if trailing && !self.output.ends_with('\n') {
                self.write(" ");
            } else {
                if !self.output.ends_with('\n') {
                    self.newline();
                }
                self.indent += 1;
                self.write_indent();
                self.indent -= 1;
            }
            self.write(&text);
            if line_comment {
                self.newline();
            } else {
                self.write(" ");
            }
        }
        if self.output.ends_with('\n') {
            self.indent += 1;
            self.write_indent();
            self.indent -= 1;
        }
    }

    /// Emit, inside an expression, the comments before the first token at
    /// or after `pos`: those between a receiver and its `.member`.
    fn flush_comments_before_token_after(&mut self, pos: usize) {
        if let Some(rest) = self.source.get(pos..) {
            let mut tokens = hew_lexer::Lexer::new(rest);
            if let Some((_, span)) = tokens.find(|(token, _)| !is_doc_comment(token)) {
                self.flush_inline_comments(pos + span.start);
            }
        }
    }

    /// When the next source token after the cursor satisfies `wanted`, emit
    /// the comments before it inside the current expression and move the
    /// cursor past it, so the formatter's copy of that token keeps its place.
    fn flush_before_next_token(&mut self, wanted: impl Fn(&hew_lexer::Token<'_>) -> bool) {
        let index = self.token_at_or_after(self.prev_source_pos);
        if let Some((token, span)) = self.tokens.get(index) {
            if wanted(token) {
                let start = span.start;
                self.flush_inline_comments(start);
                // The cursor stays at the token; writing it moves past.
                self.prev_source_pos = start;
            }
        }
    }

    /// Drop spaces at the end of the output, unless they are the indent of
    /// an otherwise empty line.
    fn trim_trailing_spaces(&mut self) {
        // Look back only over the trailing whitespace: the line has content
        // exactly when that run stops at something other than a newline. A
        // scan from the line start would cost the whole line on every call.
        let line_has_content = self
            .output
            .chars()
            .rev()
            .find(|c| *c == '\n' || !c.is_whitespace())
            .is_some_and(|c| c != '\n');
        if line_has_content {
            let kept = self.output.trim_end_matches(' ').len();
            self.output.truncate(kept);
        }
    }

    /// Write ` else ` for the next `else`. A comment the author put between
    /// the closing `}` and `else` keeps its line, so `else` starts its own,
    /// unless the comment shares the line of both.
    fn write_else(&mut self) {
        let index = self.token_at_or_after(self.prev_source_pos);
        let Some((hew_lexer::Token::Else, span)) = self.tokens.get(index) else {
            self.write(" else ");
            return;
        };
        let (start, end) = (span.start, span.end);
        let pending = self
            .comments
            .get(self.next_comment)
            .is_some_and(|c| c.span.start < start);
        let previous_end = index.checked_sub(1).map_or(0, |i| self.tokens[i].1.end);
        if pending && !self.source[previous_end..start].contains('\n') {
            // `} /* note */ else` stays on one line.
            self.write(" ");
            self.flush_inline_comments(start);
            self.trim_trailing_spaces();
            self.write(" else ");
        } else if pending {
            self.newline();
            self.flush_comments_before(start);
            self.write_indent();
            self.write("else ");
        } else {
            self.write(" else ");
        }
        self.prev_source_pos = end;
    }

    /// Write `text`, the formatter's copy of the next source token when that
    /// token satisfies `wanted`, after the comments that precede the token.
    fn write_token(&mut self, text: &str, wanted: impl Fn(&hew_lexer::Token<'_>) -> bool) {
        self.flush_before_next_token(wanted);
        // After a flushed comment the output already ends in a space.
        let text = if self.output.ends_with(' ') {
            text.trim_start()
        } else {
            text
        };
        if text.starts_with([';', ',']) {
            self.trim_trailing_spaces();
        }
        self.write(text);
    }

    /// Start a member of a declaration body whose first source token is at
    /// `start`, emitting the comments before it. With source, the member is
    /// preceded by a blank line exactly when the author left one before it
    /// (or before its leading comments); a synthesized program uses
    /// `canonical_blank_line` instead.
    fn begin_member(&mut self, start: usize, canonical_blank_line: bool) {
        if self.source.is_empty() {
            if canonical_blank_line && !self.output.ends_with("\n\n") {
                self.newline();
            }
            return;
        }
        // A trailing comment stays on the line of the member before.
        while self
            .comments
            .get(self.next_comment)
            .is_some_and(|c| c.span.start < start && is_trailing_comment(self.source, c.span.start))
        {
            self.flush_one_comment();
        }
        let lead = self
            .comments
            .get(self.next_comment)
            .map_or(start, |c| c.span.start.min(start));
        if self.blank_line_before(lead)
            && !self.output.ends_with("\n\n")
            && !self.output.ends_with("{\n")
        {
            self.newline();
        }
        if lead < start {
            self.flush_comments_before(start);
            self.keep_blank_line_before(start);
        }
        self.prev_source_pos = self.prev_source_pos.max(start);
    }

    /// Finish a member that ends at `end` without a block of its own, so a
    /// comment gap after it is measured from its last token.
    fn end_member(&mut self, end: usize) {
        self.prev_source_pos = self.prev_source_pos.max(end);
    }

    /// The source spelling of the literal at `span`: exactly one literal
    /// token, optionally negated. `None` when there is no source or the span
    /// does not cover a literal token (a node the parser synthesized).
    fn literal_spelling(&self, span: &Span) -> Option<String> {
        let text = self.source.get(span.clone())?;
        let tokens = hew_lexer::lex(text);
        let (negated, literal) = match tokens.as_slice() {
            [(literal, _)] => (false, literal),
            [(hew_lexer::Token::Minus, _), (literal, _)] => (true, literal),
            _ => return None,
        };
        let spelling = match literal {
            hew_lexer::Token::Integer(t)
            | hew_lexer::Token::Float(t)
            | hew_lexer::Token::Duration(t)
            | hew_lexer::Token::StringLit(t)
            | hew_lexer::Token::RawString(t)
            | hew_lexer::Token::ByteStringLit(t)
            | hew_lexer::Token::RegexLiteral(t)
            | hew_lexer::Token::InterpolatedString(t)
            | hew_lexer::Token::CharLit(t) => *t,
            hew_lexer::Token::True => "true",
            hew_lexer::Token::False => "false",
            _ => return None,
        };
        Some(if negated {
            format!("-{spelling}")
        } else {
            spelling.to_string()
        })
    }

    /// Reprint the attributes that open the item starting at `item_start`,
    /// in source order and spelling. Declarations that fold their attributes
    /// into flags use this so `#[resource] #[opaque]` and `#[max_heap(64 kb)]`
    /// survive as written. Returns `false` when there is no source to read.
    fn format_item_attributes(&mut self, item_start: usize) -> bool {
        let Some(rest) = self
            .source
            .get(item_start..)
            .filter(|_| !self.source.is_empty())
        else {
            return false;
        };
        let mut tokens = hew_lexer::Lexer::new(rest).peekable();
        loop {
            match tokens.peek() {
                // A doc comment prints in place with the other comments.
                Some((hew_lexer::Token::DocComment(_), _)) => {
                    tokens.next();
                }
                Some((hew_lexer::Token::HashBracket, span)) => {
                    let start = item_start + span.start;
                    let mut depth = 0usize;
                    let mut end = start;
                    for (token, span) in tokens.by_ref() {
                        match token {
                            hew_lexer::Token::HashBracket | hew_lexer::Token::LeftBracket => {
                                depth += 1;
                            }
                            hew_lexer::Token::RightBracket => depth -= 1,
                            _ => {}
                        }
                        end = item_start + span.end;
                        if depth == 0 {
                            break;
                        }
                    }
                    self.flush_comments_before(start);
                    let text = self.attribute_text(&(start..end));
                    self.write_indent();
                    self.write(&text);
                    self.newline();
                }
                Some((_, span)) => {
                    // Doc comments between the attributes and the keyword.
                    self.flush_comments_before(item_start + span.start);
                    return true;
                }
                None => return true,
            }
        }
    }

    /// The attribute at `span` with canonical spacing and its source
    /// spelling (`#[timeout(1000ms)]` stays in milliseconds). [`Self::write`]
    /// puts its comments in place, doc comments included.
    fn attribute_text(&self, span: &Span) -> String {
        let mut out = String::new();
        // Where the last two tokens start in `out`.
        let mut before: Option<usize> = None;
        let mut last: Option<usize> = None;
        for (kind, token) in hew_lexer::lex(&self.source[span.clone()]) {
            if is_doc_comment(&kind) {
                continue;
            }
            let text = &self.source[span.start + token.start..span.start + token.end];
            if let Some(start) = last {
                let previous = &out[start..];
                let tight = previous != ","
                    && (matches!(previous, "#[" | "(" | ".")
                        || matches!(text, ")" | "]" | "," | "(" | "." | ":"));
                // `1 . 5` and `. .` are other tokens once they touch.
                let recent = &out[before.unwrap_or(start)..];
                if !(tight && stays_apart(recent, text)) {
                    out.push(' ');
                }
            }
            before = last.replace(out.len());
            out.push_str(text);
        }
        out
    }

    /// Whether the expression at `span` is a `break` or `continue` written
    /// without braces in expression position.
    fn is_bare_control_flow(&self, span: &Span) -> bool {
        self.source.get(span.clone()).is_some_and(|text| {
            matches!(
                hew_lexer::Lexer::new(text).next(),
                Some((hew_lexer::Token::Break | hew_lexer::Token::Continue, _))
            )
        })
    }

    /// The source spelling of each element of the `bytes [..]` literal at
    /// `span`, when the source holds exactly `len` integer elements.
    fn byte_array_spellings(&self, span: &Span, len: usize) -> Option<Vec<String>> {
        let text = self.source.get(span.clone())?;
        let elements: Vec<String> = hew_lexer::lex(text)
            .into_iter()
            .filter_map(|(token, _)| match token {
                hew_lexer::Token::Integer(t) => Some(t.to_string()),
                _ => None,
            })
            .collect();
        (elements.len() == len).then_some(elements)
    }

    // ------------------------------------------------------------------
    // Program
    // ------------------------------------------------------------------

    fn format_program(&mut self, program: &Program) {
        if let Some(doc) = program
            .module_doc
            .as_ref()
            .filter(|_| self.source.is_empty())
        {
            for line in doc.split('\n') {
                if line.is_empty() {
                    self.write("//!\n");
                } else {
                    self.write("//! ");
                    self.write(line);
                    self.write("\n");
                }
            }
            if !program.items.is_empty() {
                self.write("\n");
            }
        }
        for (i, item) in program.items.iter().enumerate() {
            // Consecutive imports and constants stay packed unless the author
            // separated them with a blank line.
            let separate = i > 0
                && !((matches!(item.0, Item::Import(_))
                    && matches!(program.items[i - 1].0, Item::Import(_))
                    || matches!(item.0, Item::Const(_))
                        && matches!(program.items[i - 1].0, Item::Const(_)))
                    && !self.blank_line_before(item.1.start));
            self.flush_comments_and_separate(item.1.start, separate);
            self.prev_source_pos = item.1.start;
            self.format_item(&item.0, item.1.start, item.1.end);
            // Only advance if format_item didn't already advance past the item
            // (block-containing items advance via flush_block_end_comments).
            if self.prev_source_pos < item.1.start {
                self.prev_source_pos = item.1.end;
            }
        }
    }

    // ------------------------------------------------------------------
    // Items
    // ------------------------------------------------------------------

    fn format_item(&mut self, item: &Item, span_start: usize, span_end: usize) {
        // These declarations do not retain their leading attributes in the AST.
        if matches!(
            item,
            Item::Import(_)
                | Item::Const(_)
                | Item::TypeAlias(_)
                | Item::Impl(_)
                | Item::ExternBlock(_)
                | Item::Supervisor(_)
                | Item::Record(_)
                | Item::MacroCall(_)
        ) {
            self.format_item_attributes(span_start);
        }
        match item {
            Item::MacroCall(call) => {
                self.write_indent();
                self.format_macro_call(call);
                self.newline();
            }
            Item::Macro(_) => {
                self.write_indent();
                let token_start = self.token_at_or_after(span_start);
                let token_end = self.tokens[token_start..]
                    .iter()
                    .take_while(|(_, span)| span.start < span_end)
                    .last()
                    .map_or(span_start, |(_, span)| span.end);
                if let Some(source) = self.source.get(span_start..token_end) {
                    // Macro syntax is retained verbatim, including comments
                    // inside its token trees. Keep the item boundary at its
                    // final token so a comment before the following item stays
                    // available to the normal comment flusher.
                    self.output.push_str(source);
                }
                self.newline();
                self.prev_source_pos = token_end;
                while self.next_comment < self.comments.len()
                    && self.comments[self.next_comment].span.start < token_end
                {
                    self.next_comment += 1;
                }
            }
            Item::Import(decl) => self.format_import(decl, span_start..span_end),
            Item::Const(decl) => self.format_const(decl),
            Item::TypeDecl(decl) => self.format_type_decl(decl, span_start, span_end),
            Item::TypeAlias(decl) => self.format_type_alias(decl),
            Item::Trait(decl) => self.format_trait(decl, span_start, span_end),
            Item::Impl(decl) => self.format_impl(decl, span_end),
            Item::Function(decl) => self.format_fn(decl, span_end),
            Item::ExternBlock(decl) => self.format_extern_block(decl, span_end),
            Item::Actor(decl) => self.format_actor(decl, span_start, span_end),
            Item::Supervisor(decl) => self.format_supervisor(decl, span_start, span_end),
            Item::Machine(decl) => self.format_machine(decl, span_start, span_end),
            Item::Record(decl) => self.format_record(decl),
        }
    }

    fn format_import(&mut self, decl: &ImportDecl, span: Span) {
        // Macro-only selections are consumed during expansion. Empty import
        // selections are compiler bookkeeping, not legal source syntax.
        if self.show_contexts
            && matches!(&decl.spec, Some(ImportSpec::Names(names)) if names.is_empty())
        {
            return;
        }
        self.write_indent();
        self.write("import ");
        if let Some(file_path) = &decl.file_path {
            // Keep raw prefixes and escape spelling, and write the whole
            // token so comments on either side remain anchored.
            let spelling = self
                .tokens
                .get(self.token_at_or_after(self.prev_source_pos))
                .and_then(|(_, span)| self.literal_spelling(span))
                .unwrap_or_else(|| string_literal(file_path));
            self.write(&spelling);
        } else {
            self.format_path(&decl.path);
            if let Some(spec) = &decl.spec {
                self.write(".");
                match spec {
                    ImportSpec::Names(names) => {
                        let bounds = self
                            .find_open_brace(span.start, span.end)
                            .map(|open| self.token_at_or_after(open))
                            .and_then(|open| self.closers.get(&open).map(|&close| (open, close)));
                        let close = if decl.selection_trailing_comma {
                            ",}"
                        } else {
                            "}"
                        };
                        self.delimited_list(
                            "{",
                            close,
                            names,
                            bounds,
                            &ListCommas::Every,
                            decl.selection_trailing_comma,
                            |f, n| {
                                f.write_ident(n.name);
                                if let Some(alias) = &n.alias {
                                    f.write(" as ");
                                    f.write_ident(*alias);
                                }
                            },
                        );
                    }
                }
            }
        }
        // Whole-module alias (`import path as alias;`, `import "f.hew" as
        // alias;`). The parser only accepts this for the whole-module and
        // file forms, so it never coexists with a `.{ }` spec.
        if let Some(alias) = &decl.module_alias {
            self.write(" as ");
            self.write_ident(*alias);
        }
        self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
    }

    fn format_const(&mut self, decl: &ConstDecl) {
        self.write_outer_doc(decl.doc_comment.as_ref());
        self.write_indent();
        self.write_visibility(decl.visibility);
        self.write("const ");
        self.write_ident(decl.name);
        self.write(": ");
        self.format_type_expr(&decl.ty);
        self.write(" = ");
        self.format_expr(&decl.value);
        self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
    }

    fn format_type_alias(&mut self, decl: &TypeAliasDecl) {
        self.write_outer_doc(decl.doc_comment.as_ref());
        self.write_indent();
        self.write_visibility(decl.visibility);
        self.write("type ");
        self.write_ident(decl.name);
        self.format_opt_type_params(decl.type_params.as_ref());
        self.write(" = ");
        self.format_type_expr(&decl.ty);
        self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
    }

    fn format_record(&mut self, decl: &RecordDecl) {
        self.write_outer_doc(decl.doc_comment.as_ref());
        self.write_indent();
        self.write_visibility(decl.visibility);
        self.write("type ");
        self.write_ident(decl.name);
        self.format_opt_type_params(decl.type_params.as_ref());
        self.format_opt_where_clause(decl.where_clause.as_ref());
        match &decl.kind {
            RecordKind::Named(fields) => {
                self.write(" {\n");
                self.indent += 1;
                for field in fields {
                    self.write_outer_doc(field.doc_comment.as_ref());
                    self.write_indent();
                    self.write_ident(field.name);
                    self.write(": ");
                    self.format_type_expr(&field.ty);
                    self.write(";");
                    self.write("\n");
                }
                self.indent -= 1;
                self.write_indent();
                self.write("}\n");
            }
            RecordKind::Tuple(field_types) => {
                self.write("(");
                for (i, ty) in field_types.iter().enumerate() {
                    self.format_type_expr(ty);
                    if i + 1 < field_types.len() {
                        self.write(", ");
                    }
                }
                self.write(");\n");
            }
        }
    }

    fn format_type_decl(&mut self, decl: &TypeDecl, span_start: usize, span_end: usize) {
        if let Some(wire) = &decl.wire {
            self.format_wire_type_decl(decl, wire, span_start, span_end);
            return;
        }
        self.write_outer_doc(decl.doc_comment.as_ref());
        if !self.format_item_attributes(span_start) {
            self.format_type_decl_attributes(decl);
        }
        self.write_indent();
        self.write_visibility(decl.visibility);
        if decl.is_indirect {
            self.write("indirect ");
        }
        match decl.kind {
            TypeDeclKind::Struct => self.write("type "),
            TypeDeclKind::Enum => self.write("enum "),
        }
        self.write_ident(decl.name);
        self.format_opt_type_params(decl.type_params.as_ref());
        self.format_opt_where_clause(decl.where_clause.as_ref());
        self.write(" {\n");
        self.indent += 1;
        for item in &decl.body {
            match item {
                TypeBodyItem::Field {
                    private_span,
                    name,
                    ty,
                    attributes,
                    doc_comment,
                    span,
                } => {
                    // flush inline comments that appear before this field
                    self.flush_comments_before(span.start);
                    // position at item start so the blank-line heuristic in
                    // the trailing-comment flush below counts only newlines
                    // between the field name and any trailing comment
                    self.prev_source_pos = span.start;
                    self.write_outer_doc(doc_comment.as_ref());
                    self.format_attributes(attributes);
                    self.write_indent();
                    if private_span.is_some() {
                        self.write("private ");
                    }
                    self.write_ident(*name);
                    self.write(": ");
                    self.format_type_expr(ty);
                    self.write(";");
                    self.newline();
                    // flush any trailing comment on this line; span.end is the
                    // first token of the next item (or closing brace), so any
                    // comment between content and span.end is captured here
                    self.flush_comments_before(span.end);
                    self.prev_source_pos = self.prev_source_pos.max(span.end);
                }
                TypeBodyItem::Variant(v) => {
                    // flush inline comments that appear before this variant
                    self.flush_comments_before(v.span.start);
                    // position at item start so the blank-line heuristic in
                    // the trailing-comment flush below counts only newlines
                    // between the variant name and any trailing comment
                    self.prev_source_pos = v.span.start;
                    self.format_variant(v);
                    // flush any trailing comment on this line; v.span.end is
                    // the first token of the next item (or closing brace), so
                    // any comment between content and v.span.end is captured
                    self.flush_comments_before(v.span.end);
                    self.prev_source_pos = self.prev_source_pos.max(v.span.end);
                }
            }
        }
        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }
        self.indent -= 1;
        self.writeln("}");
    }

    /// The attributes a type declaration folds into flags, for a program
    /// with no source to reprint them from.
    fn format_type_decl_attributes(&mut self, decl: &TypeDecl) {
        if decl.is_open {
            self.write_indent();
            self.write("#[open]\n");
        }
        match decl.resource_marker {
            crate::ast::ResourceMarker::None => {}
            crate::ast::ResourceMarker::Resource => {
                self.write_indent();
                self.write("#[resource]\n");
            }
            crate::ast::ResourceMarker::Linear => {
                self.write_indent();
                self.write("#[linear]\n");
            }
        }
        if decl.repr_c {
            self.write_indent();
            self.write("#[repr(C)]\n");
        }
        if decl.is_opaque {
            self.write_indent();
            self.write("#[opaque]\n");
        }
        if let Some(lang_item) = &decl.lang_item {
            self.write_indent();
            self.write("#[lang_item(\"");
            self.write(lang_item);
            self.write("\")]\n");
        }
        self.format_serial_case_attr(decl.serial_case);
    }

    fn format_wire_type_decl(
        &mut self,
        decl: &TypeDecl,
        wire: &WireMetadata,
        span_start: usize,
        span_end: usize,
    ) {
        if !self.format_item_attributes(span_start) {
            self.format_wire_attributes(decl, wire);
        }
        self.write_indent();
        self.write_visibility(decl.visibility);
        if decl.is_indirect {
            self.write("indirect ");
        }
        match decl.kind {
            TypeDeclKind::Struct => self.write("type "),
            TypeDeclKind::Enum => self.write("enum "),
        }
        self.write_ident(decl.name);
        self.format_opt_type_params(decl.type_params.as_ref());
        self.format_opt_where_clause(decl.where_clause.as_ref());
        self.write(" {\n");
        self.indent += 1;
        match decl.kind {
            TypeDeclKind::Struct => {
                // `reserved` clauses print among the fields where they were
                // written; the AST keeps them in a separate list.
                let mut reserved = wire.reserved.iter().peekable();
                for (i, item) in decl.body.iter().enumerate() {
                    if let TypeBodyItem::Field {
                        name,
                        ty,
                        attributes,
                        span,
                        ..
                    } = item
                    {
                        while let Some(clause) = reserved.next_if(|c| c.span.start < span.start) {
                            self.format_wire_reserved(clause);
                        }
                        self.flush_comments_before(span.start);
                        self.prev_source_pos = span.start;
                        self.format_attributes(attributes);
                        self.write_indent();
                        self.write_ident(*name);
                        self.write(": ");
                        self.format_type_expr(ty);
                        // Emit wire field metadata
                        if let Some(meta) = wire.field_meta.get(i) {
                            if meta.field_number_explicit {
                                self.write(" @");
                                self.write(&meta.field_number.to_string());
                            }
                            self.format_wire_field_modifiers(
                                meta.is_optional,
                                meta.is_deprecated,
                                meta.is_repeated,
                            );
                        }
                        self.write(";");
                        self.newline();
                        self.flush_comments_before(span.end);
                        self.prev_source_pos = self.prev_source_pos.max(span.end);
                    }
                }
                for clause in reserved {
                    self.format_wire_reserved(clause);
                }
            }
            TypeDeclKind::Enum => {
                let mut reserved = wire.reserved.iter().peekable();
                for item in &decl.body {
                    if let TypeBodyItem::Variant(v) = item {
                        while let Some(clause) = reserved.next_if(|c| c.span.start < v.span.start) {
                            self.format_wire_reserved(clause);
                        }
                        self.flush_comments_before(v.span.start);
                        self.prev_source_pos = v.span.start;
                        self.format_variant(v);
                        self.flush_comments_before(v.span.end);
                        self.prev_source_pos = self.prev_source_pos.max(v.span.end);
                    }
                }
                for clause in reserved {
                    self.format_wire_reserved(clause);
                }
            }
        }
        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }
        self.indent -= 1;
        self.writeln("}");
    }

    fn format_wire_reserved(&mut self, clause: &WireReserved) {
        self.flush_comments_before(clause.span.start);
        self.prev_source_pos = clause.span.start;
        self.write_indent();
        self.write("reserved ");
        for (i, n) in clause.numbers.iter().enumerate() {
            if i > 0 {
                self.write(", ");
            }
            self.write("@");
            self.write(&n.to_string());
        }
        self.write(";");
        self.newline();
        self.prev_source_pos = self.prev_source_pos.max(clause.span.end);
    }

    /// The attributes a wire declaration folds into its metadata, for a
    /// program with no source to reprint them from.
    fn format_wire_attributes(&mut self, decl: &TypeDecl, wire: &WireMetadata) {
        if decl.is_open {
            self.write_indent();
            self.write("#[open]\n");
        }
        if let Some(lang_item) = &decl.lang_item {
            self.write_indent();
            self.write("#[lang_item(\"");
            self.write(lang_item);
            self.write("\")]\n");
        }
        self.format_serial_case_attr(decl.serial_case);
        self.format_wire_attribute(wire);
    }

    fn format_wire_attribute(&mut self, wire: &WireMetadata) {
        self.write_indent();
        if let Some(version) = wire.version {
            writeln!(self.output, "#[wire(version = {version})]").unwrap();
        } else {
            self.write("#[wire]\n");
        }
    }

    fn format_serial_case_attr(&mut self, case: Option<NamingCase>) {
        if let Some(case) = case {
            self.write_indent();
            writeln!(self.output, "#[serial(case = \"{}\")]", case.as_str()).unwrap();
        }
    }

    fn format_wire_field_modifiers(
        &mut self,
        is_optional: bool,
        is_deprecated: bool,
        is_repeated: bool,
    ) {
        if is_optional {
            self.write(" optional");
        }
        if is_deprecated {
            self.write(" deprecated");
        }
        if is_repeated {
            self.write(" repeated");
        }
    }

    fn format_variant(&mut self, v: &VariantDecl) {
        self.write_outer_doc(v.doc_comment.as_ref());
        self.write_indent();
        self.write_ident(v.name);
        match &v.kind {
            VariantKind::Unit => {}
            VariantKind::Tuple(fields) => {
                if !fields.is_empty() {
                    self.write("(");
                    self.comma_sep(fields, Formatter::format_type_expr);
                    self.write(")");
                }
            }
            VariantKind::Struct(fields) => {
                self.write(" { ");
                for (name, ty) in fields {
                    self.write_ident(*name);
                    self.write(": ");
                    self.format_type_expr(ty);
                    self.write("; ");
                }
                self.write("}");
            }
        }
        let explicit_tag = v.tag.filter(|_| v.tag_explicit);
        if let Some(tag) = explicit_tag {
            self.write(" @");
            self.write(&tag.to_string());
        }
        if !matches!(v.kind, VariantKind::Struct(_)) || explicit_tag.is_some() {
            self.write(";");
        }
        self.newline();
    }

    fn format_trait(&mut self, decl: &TraitDecl, span_start: usize, span_end: usize) {
        self.write_outer_doc(decl.doc_comment.as_ref());
        if !self.format_item_attributes(span_start) {
            if let Some(key) = &decl.lang_item {
                self.write_indent();
                self.write(&format!("#[lang_item(\"{key}\")]\n"));
            }
        }
        self.write_indent();
        self.write_visibility(decl.visibility);
        self.write("trait ");
        self.write_ident(decl.name);
        self.format_opt_type_params(decl.type_params.as_ref());
        if let Some(supers) = &decl.super_traits {
            self.write(": ");
            self.format_trait_bound_list(supers);
        }
        self.write(" {\n");
        self.indent += 1;
        for (i, item) in decl.items.iter().enumerate() {
            match item {
                TraitItem::Method(m) => {
                    self.begin_member(member_start(&m.attributes, m.span.start), i > 0);
                    self.format_trait_method(m);
                    self.end_member(m.span.end);
                }
                TraitItem::AssociatedType {
                    name,
                    bounds,
                    default,
                    span,
                } => {
                    self.begin_member(span.start, i > 0);
                    self.write_indent();
                    self.write("type ");
                    self.write_ident(*name);
                    if !bounds.is_empty() {
                        self.write(": ");
                        self.format_trait_bound_list(bounds);
                    }
                    if let Some(def) = default {
                        self.write(" = ");
                        self.format_type_expr(def);
                    }
                    self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
                    self.end_member(span.end);
                }
            }
        }
        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }
        self.indent -= 1;
        self.writeln("}");
    }

    fn format_trait_method(&mut self, m: &TraitMethod) {
        self.write_outer_doc(m.doc_comment.as_ref());
        if m.attributes.is_empty() {
            if let Some(key) = &m.lang_item {
                self.write_indent();
                self.write(&format!("#[lang_item(\"{key}\")]\n"));
            }
        } else {
            self.format_attributes(&m.attributes);
        }
        self.flush_after_attributes(&m.attributes);
        self.write_indent();
        self.write(if m.suspends { "fn[suspends] " } else { "fn " });
        self.write_ident(m.name);
        if m.consumes_self {
            self.format_opt_type_params(m.type_params.as_ref());
            self.write("(consume self");
            let rest = m.params.get(1..).unwrap_or(&[]);
            if !rest.is_empty() {
                self.write(", ");
            }
            self.format_params(rest);
            self.write(")");
            if let Some(ret) = m.return_type.as_ref() {
                self.format_return_clause(ret);
            }
            self.format_opt_where_clause(m.where_clause.as_ref());
        } else {
            self.format_fn_signature(
                m.span.start,
                m.type_params.as_ref(),
                &m.params,
                m.return_type.as_ref(),
                m.where_clause.as_ref(),
            );
        }
        if let Some(body) = &m.body {
            self.write(" ");
            self.format_block(body, m.span.end);
            self.newline();
        } else {
            self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
        }
    }

    fn format_impl(&mut self, decl: &ImplDecl, span_end: usize) {
        self.write_outer_doc(decl.doc_comment.as_ref());
        self.write_indent();
        self.write("impl");
        self.format_opt_type_params(decl.type_params.as_ref());
        self.write(" ");
        if let Some(bound) = &decl.trait_bound {
            self.format_trait_bound(bound);
            self.write(" for ");
        }
        self.format_type_expr(&decl.target_type);
        self.format_opt_where_clause(decl.where_clause.as_ref());
        // An empty body (`impl Error for E {}`) stays on one line unless a
        // comment sits inside it.
        let body_comment = self.next_comment < self.comments.len()
            && self.comments[self.next_comment].span.start
                < self.find_block_close(self.prev_source_pos, span_end);
        if decl.type_aliases.is_empty() && decl.methods.is_empty() && !body_comment {
            self.write(" {}\n");
            return;
        }
        self.write(" {\n");
        self.indent += 1;
        // Aliases and methods print in source order; the AST keeps them in
        // separate lists.
        let mut members: Vec<(usize, Result<&crate::ast::ImplTypeAlias, &FnDecl>)> = decl
            .type_aliases
            .iter()
            .map(|alias| (alias.span.start, Ok(alias)))
            .chain(decl.methods.iter().map(|m| (self.method_start(m), Err(m))))
            .collect();
        members.sort_by_key(|(start, _)| *start);
        for (i, (start, member)) in members.iter().enumerate() {
            self.begin_member(*start, i > 0);
            match member {
                Ok(alias) => {
                    self.write_indent();
                    self.write("type ");
                    self.write_ident(alias.name);
                    self.write(" = ");
                    self.format_type_expr(&alias.ty);
                    self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
                    self.end_member(alias.span.end);
                }
                Err(method) => self.format_fn(method, span_end),
            }
        }
        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }
        self.indent -= 1;
        self.writeln("}");
    }

    fn format_extern_block(&mut self, decl: &ExternBlock, span_end: usize) {
        self.write_indent();
        self.write("extern");
        let abi = if self.source.is_empty() {
            Some(format!("\"{}\"", decl.abi))
        } else {
            self.tokens
                .get(self.token_at_or_after(self.prev_source_pos))
                .and_then(|(_, span)| self.literal_spelling(span))
        };
        if let Some(abi) = abi {
            self.write(" ");
            self.write(&abi);
        }
        self.write(" {\n");
        self.indent += 1;
        for f in &decl.functions {
            // flush inline comments that appear before this fn
            self.flush_comments_before(f.span.start);
            // position at fn start so the blank-line heuristic in the
            // trailing-comment flush below counts only newlines between
            // the fn declaration and any trailing comment on its line
            self.prev_source_pos = f.span.start;
            self.format_extern_fn(f);
            // flush any trailing comment on this fn's line; f.span.end
            // is the first byte after the trailing `;`, so any same-line
            // comment falls in the range [f.span.start, f.span.end)
            self.flush_comments_before(f.span.end);
            self.prev_source_pos = self.prev_source_pos.max(f.span.end);
        }
        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }
        self.indent -= 1;
        self.writeln("}");
    }

    fn format_extern_fn(&mut self, f: &ExternFnDecl) {
        self.format_attributes(&f.attributes);
        self.write_indent();
        self.write("fn ");
        self.write_ident(f.name);
        self.write("(");
        self.format_params(&f.params);
        if f.is_variadic {
            if !f.params.is_empty() {
                self.write(", ");
            }
            self.write("...");
        }
        self.write(")");
        if let Some(ret) = &f.return_type {
            self.write(" -> ");
            self.format_type_expr(ret);
        }
        self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
    }

    fn format_actor(&mut self, decl: &ActorDecl, span_start: usize, span_end: usize) {
        self.write_outer_doc(decl.doc_comment.as_ref());
        if !self.format_item_attributes(span_start) {
            if let Some(owner) = &decl.wire_owner {
                self.write_indent();
                self.write(&format!("#[wire(owner = \"{owner}\")]\n"));
            }
            if decl.is_confined {
                self.write_indent();
                self.write("#[confined]\n");
            }
            if decl.is_background {
                self.write_indent();
                self.write("#[background]\n");
            }
            if let Some(bytes) = decl.max_heap_bytes {
                self.write_indent();
                self.write(&format!("#[max_heap({bytes})]\n"));
            }
        }
        self.write_indent();
        self.write_visibility(decl.visibility);
        self.write(if decl.is_interface {
            "interface "
        } else {
            "actor "
        });
        self.write_ident(decl.name);
        if !decl.type_params.is_empty() {
            self.format_opt_type_params(Some(&decl.type_params));
        }
        if let Some(supers) = &decl.super_traits {
            self.write(": ");
            self.format_trait_bound_list(supers);
        }
        self.write(" {\n");
        self.indent += 1;
        // Members print in source order. The AST groups them by kind, so the
        // spans recover the order the author wrote; with no source (a
        // synthesized program) the stable sort keeps the grouping.
        let mut members: Vec<(usize, ActorMember<'_>)> = Vec::new();
        members.extend(
            decl.fields
                .iter()
                .map(|f| (f.span.start, ActorMember::Field(f))),
        );
        if let Some(span) = &decl.mailbox_span {
            members.push((span.start, ActorMember::Mailbox));
        } else if decl.mailbox.is_some() {
            members.push((0, ActorMember::Mailbox));
        }
        if let Some(init) = &decl.init {
            members.push((init.span.start, ActorMember::Init(init)));
        }
        members.extend(decl.receive_fns.iter().map(|r| {
            (
                member_start(&r.attributes, r.span.start),
                ActorMember::Receive(r),
            )
        }));
        members.extend(
            decl.methods
                .iter()
                .map(|m| (self.method_start(m), ActorMember::Method(m))),
        );
        members.sort_by_key(|(start, _)| *start);

        let mut previous_was_field = false;
        for (i, (start, member)) in members.iter().enumerate() {
            let is_field = matches!(member, ActorMember::Field(_));
            self.begin_member(*start, i > 0 && !(is_field && previous_was_field));
            previous_was_field = is_field;
            match member {
                ActorMember::Field(field) => {
                    self.format_field_decl(field);
                    self.end_member(field.span.end);
                }
                ActorMember::Mailbox => {
                    self.format_actor_mailbox(decl);
                    if let Some(span) = &decl.mailbox_span {
                        self.end_member(span.end);
                    }
                }
                ActorMember::Init(init) => self.format_actor_init(init, span_end),
                ActorMember::Receive(recv) => {
                    self.format_receive_fn(recv, span_end, decl.is_interface);
                }
                ActorMember::Method(method) => self.format_fn(method, span_end),
            }
        }

        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }
        self.indent -= 1;
        self.writeln("}");
    }

    fn format_actor_mailbox(&mut self, decl: &ActorDecl) {
        use crate::ast::{MailboxField, OverflowFallback};
        let Some(mailbox) = &decl.mailbox else {
            return;
        };
        self.write_indent();
        let MailboxDecl::Bounded {
            capacity,
            waiters,
            overflow,
            fields,
        } = mailbox
        else {
            self.write("mailbox unbounded;\n");
            return;
        };
        if fields.is_empty() {
            self.write("mailbox ");
            self.format_expr(capacity);
            self.write(";\n");
            return;
        }
        let multiline = decl.mailbox_span.as_ref().is_some_and(|span| {
            self.source
                .get(span.clone())
                .is_some_and(|text| text.contains('\n'))
                || self.has_comment_before(span.end)
        });
        self.write("mailbox {");
        if multiline {
            self.write("\n");
            self.indent += 1;
        }
        for (field, span) in fields {
            if multiline {
                self.begin_member(span.start, false);
                self.write_indent();
            } else {
                self.write(" ");
            }
            match field {
                MailboxField::Capacity => {
                    self.write("capacity: ");
                    self.format_expr(capacity);
                }
                MailboxField::Waiters => {
                    self.write("waiters: ");
                    if let Some(expr) = waiters {
                        self.format_expr(expr);
                    }
                }
                MailboxField::Overflow => {
                    self.write("overflow: ");
                    let Some(policy) = overflow else { return };
                    match policy {
                        OverflowPolicy::DropNew => self.write("drop_new"),
                        OverflowPolicy::DropOld => self.write("drop_old"),
                        OverflowPolicy::Block => self.write("block"),
                        OverflowPolicy::Fail => self.write("fail"),
                        OverflowPolicy::Coalesce { key_field, .. } => {
                            self.write("coalesce(");
                            self.write_ident(*key_field);
                            self.write(")");
                        }
                    }
                }
                MailboxField::Fallback => {
                    if let Some(OverflowPolicy::Coalesce {
                        fallback: Some(policy),
                        ..
                    }) = overflow
                    {
                        self.write("fallback: ");
                        self.write(match policy {
                            OverflowFallback::DropNew => "drop_new",
                            OverflowFallback::DropOld => "drop_old",
                            OverflowFallback::Fail => "fail",
                        });
                    }
                }
            }
            self.write(";");
            if multiline {
                self.write("\n");
                self.end_member(span.end);
            }
        }
        if multiline {
            if let Some(span) = &decl.mailbox_span {
                self.flush_block_end_comments(span.end);
            }
            self.indent -= 1;
            self.writeln("}");
        } else {
            self.write(" }\n");
        }
    }

    #[expect(clippy::too_many_lines, reason = "machine formatting has many clauses")]
    fn format_machine(&mut self, decl: &MachineDecl, span_start: usize, span_end: usize) {
        if !self.format_item_attributes(span_start) {
            if let Some(wire) = &decl.wire {
                self.format_wire_attribute(wire);
            }
        }
        self.write_indent();
        self.write_visibility(decl.visibility);
        self.write("machine ");
        self.write_ident(decl.name);
        if !decl.type_params.is_empty() || !decl.const_params.is_empty() {
            self.write("<");
            let mut first = true;
            for param in &decl.type_params {
                if !first {
                    self.write(", ");
                }
                first = false;
                self.write_ident(param.name);
                if !param.bounds.is_empty() {
                    self.write(": ");
                    self.format_trait_bound_list(&param.bounds);
                }
            }
            for param in &decl.const_params {
                if !first {
                    self.write(", ");
                }
                first = false;
                self.write("const ");
                self.write_ident(param.name);
                self.write(": ");
                match param.ty {
                    crate::ast::ConstParamTy::Usize => self.write("usize"),
                }
                if let Some(default) = param.default {
                    self.write(" = ");
                    self.write(&default.to_string());
                }
            }
            self.write(">");
        }
        self.format_opt_where_clause(decl.where_clause.as_ref());
        self.write(" {\n");
        self.indent += 1;

        // Composite-group membership: substates owned by a composite are
        // re-emitted inside their `state Composite { … }` block (driven by the
        // side-table), not as flat top-level states.
        let composite_members: rustc_hash::FxHashSet<Ident> = decl
            .composite_groups
            .iter()
            .flat_map(|g| {
                g.members.iter().copied().chain(
                    g.regions
                        .iter()
                        .flat_map(|region| region.members.iter().copied()),
                )
            })
            .collect();

        // Sections and members print in source order; a synthesized machine
        // keeps the canonical order the list is built in.
        let mut members: Vec<(usize, MachineMember<'_>)> = Vec::new();
        // A section written empty (`events {}`) still prints: dropping it
        // would change the source's tokens.
        let events_at =
            self.body_section(span_start, span_end, "events", &hew_lexer::Token::LeftBrace);
        if !decl.events.is_empty() || events_at > 0 {
            members.push((events_at, MachineMember::Events));
        }
        let emits_at =
            self.body_section(span_start, span_end, "emits", &hew_lexer::Token::LeftBrace);
        if !decl.emits.is_empty() || emits_at > 0 {
            members.push((emits_at, MachineMember::Emits));
        }
        members.extend(
            decl.states
                .iter()
                .filter(|state| !composite_members.contains(&state.name))
                .map(|state| (state.span.start, MachineMember::State(state))),
        );
        members.extend(
            decl.composite_groups
                .iter()
                .filter(|group| !composite_members.contains(&group.name))
                .map(|group| (group.span.start, MachineMember::Composite(group))),
        );
        members.extend(
            decl.transitions
                .iter()
                .map(|t| (t.span.start, MachineMember::Transition(t))),
        );
        if decl.has_default {
            let at = self.body_section(
                span_start,
                span_end,
                "default",
                &hew_lexer::Token::LeftBrace,
            );
            members.push((at, MachineMember::Default));
        }
        // Without source the section keywords have no position, so keep the
        // canonical order the list was built in.
        if !self.source.is_empty() {
            members.sort_by_key(|(start, _)| *start);
        }

        let mut previous: Option<std::mem::Discriminant<MachineMember<'_>>> = None;
        for (start, member) in &members {
            let kind = std::mem::discriminant(member);
            // Canonically, a blank line separates sections and composites.
            let canonical = previous
                .is_some_and(|p| p != kind || matches!(member, MachineMember::Composite(_)));
            previous = Some(kind);
            self.begin_member(*start, canonical);
            match member {
                MachineMember::Events => {
                    self.format_machine_events("events", &decl.events, span_end);
                }
                MachineMember::Emits => self.format_machine_events("emits", &decl.emits, span_end),
                MachineMember::State(state) => {
                    self.format_machine_leaf_state(state);
                    self.end_member(state.span.end);
                }
                MachineMember::Composite(group) => {
                    self.format_machine_composite(decl, group, span_end, false);
                    self.end_member(group.span.end);
                }
                MachineMember::Transition(transition) => {
                    self.write_indent();
                    self.format_machine_transition(transition, span_end);
                    self.newline();
                    self.end_member(transition.span.end);
                }
                MachineMember::Default => {
                    self.write_indent();
                    self.write("default { state }\n");
                    let close = self.find_block_close(*start, span_end);
                    self.end_member(close + 1);
                }
            }
        }
        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }

        self.indent -= 1;
        self.writeln("}");
    }

    /// Start of the body section keyword `word` directly inside the
    /// declaration's braces: a machine's `events`, `emits` and `default`
    /// open a `{` body, so a state of that name is not taken for one; a
    /// supervisor's `strategy` and `intensity` are followed by `:`. 0 without
    /// source.
    fn body_section(
        &self,
        start: usize,
        end: usize,
        word: &str,
        follower: &hew_lexer::Token<'_>,
    ) -> usize {
        let mut depth = 0usize;
        let first = self.token_at_or_after(start);
        for (index, (token, span)) in self.tokens.iter().enumerate().skip(first) {
            if span.start >= end {
                break;
            }
            match token {
                hew_lexer::Token::LeftBrace => depth += 1,
                hew_lexer::Token::RightBrace => depth = depth.saturating_sub(1),
                _ if depth == 1
                    && self.source[span.clone()] == *word
                    && self
                        .tokens
                        .get(index + 1)
                        .is_some_and(|(next, _)| next == follower) =>
                {
                    return span.start;
                }
                _ => {}
            }
        }
        0
    }

    /// Emit an `events { … }` or `emits { … }` header, placing each
    /// comment before the declaration it precedes.
    fn format_machine_events(
        &mut self,
        keyword: &str,
        events: &[crate::ast::MachineEvent],
        span_end: usize,
    ) {
        let open = self.find_open_brace(self.prev_source_pos, span_end);
        self.write_indent();
        self.write(keyword);
        self.write(" {\n");
        if let Some(open) = open {
            self.prev_source_pos = open + 1;
        }
        self.indent += 1;
        for event in events {
            self.begin_member(event.span.start, false);
            self.write_indent();
            self.write_ident(event.name);
            self.format_machine_field_list(&event.fields);
            self.write("\n");
            self.end_member(event.span.end);
        }
        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }
        self.indent -= 1;
        self.write_indent();
        self.write("}\n");
    }

    /// Emit `{ name: Type; … }` after an event/state name, or `;` when empty.
    fn format_machine_field_list(&mut self, fields: &[(Ident, Spanned<TypeExpr>)]) {
        if fields.is_empty() {
            self.write(";");
        } else {
            self.write(" { ");
            for (i, (name, ty)) in fields.iter().enumerate() {
                if i > 0 {
                    self.write(" ");
                }
                self.write_ident(*name);
                self.write(": ");
                self.format_type_expr(ty);
                self.write(";");
            }
            self.write(" }");
        }
    }

    /// Emit one leaf `state` declaration (fields + entry/exit).
    fn format_machine_leaf_state(&mut self, state: &MachineState) {
        self.write_indent();
        if state.is_final {
            self.write("final ");
        }
        self.write("state ");
        self.write_ident(state.name);
        let has_entry_exit = state.entry.is_some() || state.exit.is_some();
        if has_entry_exit {
            self.write(" {\n");
            self.indent += 1;
            for (name, ty) in &state.fields {
                self.write_indent();
                self.write_ident(*name);
                self.write(": ");
                self.format_type_expr(ty);
                self.write(";\n");
            }
            if let Some(entry) = &state.entry {
                self.write_indent();
                self.write("entry ");
                self.format_block(entry, self.source.len());
                self.newline();
            }
            if let Some(exit) = &state.exit {
                self.write_indent();
                self.write("exit ");
                self.format_block(exit, self.source.len());
                self.newline();
            }
            self.indent -= 1;
            self.write_indent();
            self.write("}\n");
        } else if !state.fields.is_empty() {
            self.write(" {");
            for (name, ty) in &state.fields {
                self.write(" ");
                self.write_ident(*name);
                self.write(": ");
                self.format_type_expr(ty);
                self.write(";");
            }
            self.write(" }\n");
        } else {
            self.write(";\n");
        }
    }

    /// Emit one machine transition head + body in the `=>` / `reenter` surface.
    /// Caller writes the leading indent.
    fn format_machine_transition(&mut self, transition: &MachineTransition, span_end: usize) {
        match transition.trigger {
            MachineTrigger::Event(name) => {
                self.write("on ");
                self.write_ident(name);
            }
            MachineTrigger::Completion => self.write("on completion"),
            MachineTrigger::Always => self.write("always"),
        }
        if !transition.event_bindings.is_empty() {
            self.write(" { ");
            for (i, (name, _)) in transition.event_bindings.iter().enumerate() {
                if i > 0 {
                    self.write(", ");
                }
                self.write_ident(*name);
            }
            self.write(" }");
        }
        self.write(": ");
        // Source states are patterns and have no contextual form, so they are
        // always emitted bare. The target's leading `.` comes from the AST's
        // authored-spelling flag — never inferred from the body expression,
        // which is not the authority for it and does not exist in the
        // block/payload-shorthand forms.
        self.format_machine_state_path(&transition.source_path, transition.source_state);
        self.write_token(" => ", |t| matches!(t, hew_lexer::Token::FatArrow));
        if transition.target_is_contextual {
            self.write(".");
        }
        self.format_machine_state_path(&transition.target_path, transition.target_state);
        if transition.history {
            self.write(" history");
        }
        if transition.reenter {
            self.write(" reenter");
        }
        if let Some(guard) = &transition.guard {
            self.write(" when ");
            self.format_expr(guard);
        }
        let body_expr = &transition.body.0;
        match transition.body_form {
            MachineTransitionBodyForm::Implicit => self.write(";"),
            MachineTransitionBodyForm::PayloadShorthand => {
                // The head already wrote the target name (with its authored
                // dot); the shorthand re-emits only the payload field list.
                // Bare targets carry a `StructInit`, contextual ones a
                // `ContextVariant` record — both name the target state.
                let payload = match body_expr {
                    Expr::StructInit {
                        path,
                        fields,
                        field_labels,
                        base,
                        ..
                    } if path.as_single() == Some(transition.target_state) => {
                        Some((fields, field_labels, base.as_deref()))
                    }
                    Expr::ContextVariant(context) if context.name == transition.target_state => {
                        context.record.as_ref().map(|record| {
                            (&record.fields, &record.field_labels, record.base.as_deref())
                        })
                    }
                    _ => None,
                };
                if let Some((fields, labels, base)) = payload {
                    self.format_record_literal_body(fields, labels, base, None);
                } else {
                    self.write(" { ");
                    self.format_expr(&(body_expr.clone(), transition.body.1.clone()));
                    self.write(" }");
                }
            }
            MachineTransitionBodyForm::Block => {
                self.write(" ");
                if let Expr::Block(block) = body_expr {
                    self.format_block(block, span_end);
                } else {
                    self.write("{ ");
                    self.format_expr(&(body_expr.clone(), transition.body.1.clone()));
                    self.write(" }");
                }
            }
        }
    }

    fn format_machine_state_path(&mut self, path: &[Ident], leaf: Ident) {
        if path.is_empty() {
            self.write_ident(leaf);
            return;
        }
        for (index, part) in path.iter().enumerate() {
            if index > 0 {
                self.write(".");
            }
            self.write_ident(*part);
        }
    }

    /// Re-emit the authored compound and its direct children in source order.
    fn format_machine_composite(
        &mut self,
        decl: &MachineDecl,
        group: &crate::ast::CompositeGroup,
        span_end: usize,
        initial: bool,
    ) {
        self.write_indent();
        if initial {
            self.write("initial ");
        }
        self.write(if group.regions.is_empty() {
            "state "
        } else {
            "parallel state "
        });
        self.write_ident(group.name);
        self.write(" {\n");
        self.indent += 1;

        for (name, ty) in &group.fields {
            self.write_indent();
            self.write_ident(*name);
            self.write(": ");
            self.format_type_expr(ty);
            self.write(";\n");
        }
        if let Some(entry) = &group.entry {
            self.write_indent();
            self.write("entry ");
            self.format_block(entry, self.source.len());
            self.newline();
        }
        if let Some(exit) = &group.exit {
            self.write_indent();
            self.write("exit ");
            self.format_block(exit, self.source.len());
            self.newline();
        }

        let mut inner: Vec<(usize, MachineMember<'_>)> = group
            .members
            .iter()
            .filter_map(|member| {
                decl.states
                    .iter()
                    .find(|state| state.name == *member)
                    .map(|state| (state.span.start, MachineMember::State(state)))
                    .or_else(|| {
                        decl.composite_groups
                            .iter()
                            .find(|child| child.name == *member)
                            .map(|child| (child.span.start, MachineMember::Composite(child)))
                    })
            })
            .chain(
                group
                    .parent_transitions
                    .iter()
                    .map(|rule| (rule.span.start, MachineMember::Transition(rule))),
            )
            .collect();
        inner.sort_by_key(|(start, _)| *start);
        for (start, item) in inner {
            let start = self.start_with_modifier(start, &[hew_lexer::Token::Identifier("initial")]);
            self.begin_member(start, false);
            match item {
                MachineMember::State(state) => {
                    self.write_indent();
                    if group.initial_value.is_none() && group.initial == Some(state.name) {
                        self.write("initial ");
                    }
                    let own_fields: Vec<_> = state.fields.iter().collect();
                    self.format_machine_substate(state.name, &own_fields, state, span_end);
                    self.end_member(state.span.end);
                }
                MachineMember::Composite(child) => {
                    self.format_machine_composite(
                        decl,
                        child,
                        span_end,
                        group.initial_value.is_none() && group.initial == Some(child.name),
                    );
                    self.end_member(child.span.end);
                }
                MachineMember::Transition(rule) => {
                    self.write_indent();
                    self.format_machine_transition(rule, span_end);
                    self.newline();
                    self.end_member(rule.span.end);
                }
                _ => unreachable!("a compound contains only states and rules"),
            }
        }
        for region in &group.regions {
            self.format_machine_region(decl, region, span_end);
        }
        if let Some(value) = &group.initial_value {
            self.write_indent();
            self.write("initial ");
            self.format_expr(value);
            self.write(";\n");
        }
        if self.has_comments() {
            self.flush_block_end_comments(group.span.end);
        }

        self.indent -= 1;
        self.write_indent();
        self.write("}\n");
    }

    /// Emit a substate declaration inside a composite block. The `initial`
    /// modifier (when present) is already written by the caller.
    fn format_machine_substate(
        &mut self,
        name: Ident,
        own_fields: &[&(Ident, Spanned<TypeExpr>)],
        state: &MachineState,
        _span_end: usize,
    ) {
        if state.is_final {
            self.write("final ");
        }
        self.write("state ");
        self.write_ident(name);
        let has_entry_exit = state.entry.is_some() || state.exit.is_some();
        if has_entry_exit {
            self.write(" {\n");
            self.indent += 1;
            for (fname, ty) in own_fields {
                self.write_indent();
                self.write_ident(*fname);
                self.write(": ");
                self.format_type_expr(ty);
                self.write(";\n");
            }
            if let Some(entry) = &state.entry {
                self.write_indent();
                self.write("entry ");
                self.format_block(entry, self.source.len());
                self.newline();
            }
            if let Some(exit) = &state.exit {
                self.write_indent();
                self.write("exit ");
                self.format_block(exit, self.source.len());
                self.newline();
            }
            self.indent -= 1;
            self.write_indent();
            self.write("}\n");
        } else if !own_fields.is_empty() {
            self.write(" {");
            for (fname, ty) in own_fields {
                self.write(" ");
                self.write_ident(*fname);
                self.write(": ");
                self.format_type_expr(ty);
                self.write(";");
            }
            self.write(" }\n");
        } else {
            self.write(";\n");
        }
    }

    fn format_field_decl(&mut self, f: &FieldDecl) {
        self.write_outer_doc(f.doc_comment.as_ref());
        self.write_indent();
        if f.is_mutable {
            self.write("var ");
        } else {
            self.write("let ");
        }
        self.write_ident(f.name);
        self.write(": ");
        self.format_type_expr(&f.ty);
        if let Some(default) = &f.default {
            self.write(" = ");
            self.format_expr(default);
        }
        self.write(";\n");
    }

    fn format_actor_init(&mut self, init: &ActorInit, scope_end: usize) {
        self.write_indent();
        self.write("init(");
        self.format_params(&init.params);
        self.write(") ");
        self.format_block(&init.body, scope_end);
        self.newline();
    }

    /// Emit, each on its own line, the comments between a declaration's
    /// attributes and its first keyword.
    fn flush_after_attributes(&mut self, attrs: &[Attribute]) {
        if let Some(end) = attrs.iter().map(|a| a.span.end).max() {
            let keyword = self.find_token(end, self.source.len(), |_| true);
            if let Some(start) = keyword {
                self.flush_comments_before(start);
            }
        }
    }

    fn format_attributes(&mut self, attrs: &[Attribute]) {
        for attr in attrs {
            self.flush_comments_before(attr.span.start);
            // A macro's written arguments are raw tokens: the attribute prints
            // as written, its whitespace and comments included.
            let written_call = match attr.args.as_slice() {
                [AttributeArg::Tokens(call)] => Some(call).filter(|call| {
                    matches!(
                        &call.input,
                        crate::macro_syntax::TokenTree::Group { span, .. }
                            if self.source.get(span.start..).is_some_and(|t| t.starts_with('('))
                    )
                }),
                _ => None,
            };
            if written_call.is_some() {
                // Comments inside are part of that text.
                self.write_indent();
                self.output.push_str(&self.source[attr.span.clone()]);
                self.newline();
                self.next_comment = self
                    .comments
                    .partition_point(|c| c.span.start < attr.span.end)
                    .max(self.next_comment);
                self.prev_source_pos = attr.span.end;
                continue;
            }
            if self
                .source
                .get(attr.span.clone())
                .is_some_and(|t| t.starts_with("#["))
            {
                let text = self.attribute_text(&attr.span);
                self.write_indent();
                self.write(&text);
                self.newline();
                continue;
            }
            self.write_indent();
            self.write("#[");
            self.write(&attr.name);
            if !attr.args.is_empty() {
                self.write("(");
                for (i, arg) in attr.args.iter().enumerate() {
                    if i > 0 {
                        self.write(", ");
                    }
                    match arg {
                        AttributeArg::Positional(s) => {
                            // If the value contains characters that are not valid
                            // in a bare identifier (e.g. `.` in `"math.sqrt"`),
                            // re-quote it as a string literal so the output round-trips.
                            let needs_quotes = attr.name == "export"
                                || s.chars().any(|c| !c.is_alphanumeric() && c != '_');
                            if needs_quotes {
                                self.write("\"");
                                self.write(s);
                                self.write("\"");
                            } else {
                                self.write(s);
                            }
                        }
                        AttributeArg::KeyValue { key, value } => {
                            self.write(key);
                            self.write(if attr.name == "blocking_on" {
                                ": "
                            } else {
                                " = "
                            });
                            // Attribute values retain literal contents in the
                            // AST. Emit them bare only when lexing preserves a
                            // single identifier or the same integer value.
                            let tokens = hew_lexer::lex(value);
                            // A serial key is data, always a string literal.
                            let bare = attr.name != "serial"
                                && match tokens.as_slice() {
                                    [(hew_lexer::Token::Identifier(name), _)] => *name == value,
                                    [(hew_lexer::Token::Integer(integer), _)] => *integer == value,
                                    _ => false,
                                };
                            if bare {
                                self.write(value);
                            } else {
                                self.write("\"");
                                self.write(value);
                                self.write("\"");
                            }
                        }
                        AttributeArg::Duration(ns) => self.write(&format_duration_ns(*ns)),
                        AttributeArg::Tokens(call) => {
                            if let crate::macro_syntax::TokenTree::Group { children, .. } =
                                &call.input
                            {
                                let mut source = String::new();
                                for tree in children {
                                    tree.write_source(&mut source);
                                }
                                self.write(source.trim());
                            }
                        }
                    }
                }
                self.write(")");
            }
            self.write("]\n");
        }
    }

    fn format_receive_fn(&mut self, recv: &ReceiveFnDecl, scope_end: usize, is_interface: bool) {
        self.write_outer_doc(recv.doc_comment.as_ref());
        self.format_attributes(&recv.attributes);
        self.flush_after_attributes(&recv.attributes);
        self.write_indent();

        if recv.is_generator {
            self.write("receive gen fn ");
        } else {
            self.write("receive fn ");
        }
        self.write_ident(recv.name);
        self.format_fn_signature(
            recv.span.start,
            recv.type_params.as_ref(),
            &recv.params,
            recv.return_type.as_ref(),
            recv.where_clause.as_ref(),
        );
        if is_interface {
            self.write_token(";", |t| matches!(t, hew_lexer::Token::Semicolon));
            self.end_member(recv.span.end);
        } else {
            self.write(" ");
            self.format_block(&recv.body, scope_end);
        }
        self.newline();
    }

    /// Write the clause of `supervisor App(config: T)`. The declaration does
    /// not record an empty one, so that is found in the source.
    fn format_supervisor_config(
        &mut self,
        decl: &SupervisorDecl,
        span_start: usize,
        span_end: usize,
    ) {
        if !decl.params.is_empty() {
            self.write("(");
            self.format_params(&decl.params);
            self.write(")");
        } else if let Some(bounds) = self
            .find_token(span_start, span_end, |t| {
                matches!(t, hew_lexer::Token::Supervisor)
            })
            .and_then(|keyword| self.params_list(keyword))
        {
            self.delimited_list(
                "(",
                ")",
                &decl.params,
                Some(bounds),
                &ListCommas::OutsideAngles,
                true,
                Self::format_param,
            );
        }
    }

    fn format_supervisor(&mut self, decl: &SupervisorDecl, span_start: usize, span_end: usize) {
        enum Member<'a> {
            Strategy,
            Intensity,
            Backoff,
            Child(&'a ChildSpec),
            Method(&'a FnDecl),
        }
        self.write_indent();
        self.write_visibility(decl.visibility);
        self.write("supervisor ");
        self.write_ident(decl.name);
        if !decl.type_params.is_empty() {
            self.format_opt_type_params(Some(&decl.type_params));
        }
        self.format_supervisor_config(decl, span_start, span_end);
        self.write(" {\n");
        self.indent += 1;

        // Clauses and children print in source order. Write `strategy:` only
        // when the declaration carries one: materializing the default would
        // rewrite the program instead of formatting it.
        let mut clauses: Vec<(usize, Member<'_>)> = Vec::new();
        if decl.strategy.is_some() {
            clauses.push((
                self.body_section(span_start, span_end, "strategy", &hew_lexer::Token::Colon),
                Member::Strategy,
            ));
        }
        if decl.intensity.is_some() {
            clauses.push((
                self.body_section(span_start, span_end, "intensity", &hew_lexer::Token::Colon),
                Member::Intensity,
            ));
        }
        if let Some(backoff) = &decl.backoff {
            clauses.push((self.clause_start(&backoff.1), Member::Backoff));
        }
        clauses.extend(
            decl.children
                .iter()
                .map(|child| (child.span.start, Member::Child(child))),
        );
        clauses.extend(
            decl.methods
                .iter()
                .map(|method| (self.method_start(method), Member::Method(method))),
        );
        clauses.sort_by_key(|(start, _)| *start);

        let mut previous_was_body = false;
        for (i, (start, member)) in clauses.into_iter().enumerate() {
            let body = matches!(member, Member::Child(_) | Member::Method(_));
            self.begin_member(start, body && (i == 0 || !previous_was_body));
            previous_was_body = body;
            match member {
                Member::Child(child) => {
                    self.format_child_spec(child);
                    self.end_member(child.span.end);
                    continue;
                }
                Member::Method(method) => {
                    self.format_fn(method, method.fn_span.end);
                    self.end_member(method.fn_span.end);
                    continue;
                }
                Member::Strategy => {
                    self.write_indent();
                    self.write("strategy: ");
                    match decl.strategy {
                        Some(SupervisorStrategy::OneForOne) => self.write("one_for_one"),
                        Some(SupervisorStrategy::OneForAll) => self.write("one_for_all"),
                        Some(SupervisorStrategy::RestForOne) => self.write("rest_for_one"),
                        None => {}
                    }
                }
                Member::Intensity => {
                    if let Some(intensity) = &decl.intensity {
                        self.write_indent();
                        self.write("intensity: ");
                        self.format_expr(&intensity.restarts);
                        self.write(" within ");
                        self.format_expr(&intensity.window);
                    }
                }
                Member::Backoff => {
                    self.write_indent();
                    self.write("backoff: ");
                    self.format_expr(decl.backoff.as_ref().expect("present backoff"));
                }
            }
            self.write(";\n");
        }
        if self.has_comments() {
            self.flush_block_end_comments(span_end);
        }

        self.indent -= 1;
        self.writeln("}");
    }

    fn format_machine_region(
        &mut self,
        decl: &MachineDecl,
        region: &crate::ast::MachineRegion,
        span_end: usize,
    ) {
        self.write_indent();
        self.write("region ");
        self.write_ident(region.name);
        self.write(" {\n");
        self.indent += 1;
        for member in &region.members {
            if let Some(state) = decl.states.iter().find(|state| state.name == *member) {
                self.write_indent();
                if region.initial_value.is_none() && region.initial == state.name {
                    self.write("initial ");
                }
                let own_fields: Vec<_> = state.fields.iter().collect();
                self.format_machine_substate(state.name, &own_fields, state, span_end);
                self.end_member(state.span.end);
            } else if let Some(child) = decl
                .composite_groups
                .iter()
                .find(|child| child.name == *member)
            {
                self.format_machine_composite(
                    decl,
                    child,
                    span_end,
                    region.initial_value.is_none() && region.initial == child.name,
                );
                self.end_member(child.span.end);
            }
        }
        if let Some(value) = &region.initial_value {
            self.write_indent();
            self.write("initial ");
            self.format_expr(value);
            self.write(";\n");
        }
        for rule in &region.parent_transitions {
            self.write_indent();
            self.format_machine_transition(rule, span_end);
            self.newline();
            self.end_member(rule.span.end);
        }
        self.indent -= 1;
        self.write_indent();
        self.write("}\n");
    }

    fn format_child_spec(&mut self, spec: &ChildSpec) {
        self.write_indent();
        self.write(match spec.kind {
            crate::ast::ChildKind::Set => "children ",
            crate::ast::ChildKind::Static => "child ",
        });
        self.write_ident(spec.name);
        self.write(": ");
        self.format_path(&spec.actor_type);
        if !spec.type_args.is_empty() {
            self.write("<");
            self.comma_sep(&spec.type_args, |formatter, ty| {
                formatter.format_type_expr(ty);
            });
            self.write(">");
        }
        if spec.has_template && spec.args.is_empty() {
            self.write(" {}");
        } else if !spec.args.is_empty() {
            self.format_record_literal_body(&spec.args, &spec.arg_labels, None, None);
        }
        // Suffix clauses are order-independent; reprint them as written. A
        // child built without a recorded order prints arity first, since it
        // binds to the template the braces just described.
        let order: &[ChildClause] = if spec.clause_order.is_empty() {
            &[
                ChildClause::Count,
                ChildClause::Max,
                ChildClause::Restart,
                ChildClause::Backoff,
                ChildClause::Stop,
                ChildClause::WiredTo,
            ]
        } else {
            &spec.clause_order
        };
        for clause in order {
            self.format_child_clause(spec, *clause);
        }
        self.write(";\n");
    }

    fn format_child_clause(&mut self, spec: &ChildSpec, clause: ChildClause) {
        match clause {
            ChildClause::Count => {
                if let Some(count) = &spec.count {
                    self.write(" count: ");
                    self.format_expr(count);
                }
            }
            ChildClause::Max => {
                if let Some(max) = &spec.max {
                    self.write(" max: ");
                    self.format_expr(max);
                }
            }
            ChildClause::Restart => {
                if let Some(restart) = &spec.restart {
                    self.write(" restart: ");
                    self.write(match restart {
                        RestartPolicy::Permanent => "permanent",
                        RestartPolicy::Transient => "transient",
                        RestartPolicy::Temporary => "temporary",
                    });
                }
            }
            ChildClause::Backoff => {
                if let Some(backoff) = &spec.backoff {
                    self.write(" backoff: ");
                    self.format_expr(backoff);
                }
            }
            ChildClause::Stop => match &spec.stop {
                Some(StopBound::Within(stop)) => {
                    self.write(" stop: ");
                    if matches!(&stop.0, Expr::Literal(Literal::Duration(0))) {
                        self.write("0s");
                    } else {
                        self.format_expr(stop);
                    }
                }
                Some(StopBound::Unbounded(word)) => {
                    self.write(" stop: ");
                    self.format_expr(word);
                }
                None => {}
            },
            ChildClause::WiredTo => {
                if let Some(wired_to) = spec.wired_to.as_ref().filter(|w| !w.is_empty()) {
                    self.write(" wired_to: { ");
                    let mut labels = spec.wired_labels.iter();
                    self.comma_sep(wired_to, |f, (key, sibling)| {
                        f.write(key);
                        if !labels.next().is_some_and(|label| label.shorthand) {
                            f.write(": ");
                            f.write(sibling);
                        }
                    });
                    self.write(" }");
                }
            }
        }
    }

    fn format_fn(&mut self, decl: &FnDecl, span_end: usize) {
        self.write_outer_doc(decl.doc_comment.as_ref());
        self.format_attributes(&decl.attributes);
        self.flush_after_attributes(&decl.attributes);
        self.write_indent();
        self.write_visibility(decl.visibility);

        if decl.is_generator {
            self.write("gen ");
        }
        self.write("fn ");
        self.write_ident(decl.name);
        // An inherent-impl `consume self` receiver is materialized as the
        // leading `self: Self` parameter; emit the `consume self` spelling and
        // skip that synthetic first parameter, mirroring the type-body formatter.
        if decl.consumes_self {
            self.format_opt_type_params(decl.type_params.as_ref());
            self.write("(consume self");
            let rest = decl.params.get(1..).unwrap_or(&[]);
            if !rest.is_empty() {
                self.write(", ");
            }
            self.format_params(rest);
            self.write(")");
            if let Some(ret) = decl.return_type.as_ref() {
                self.format_return_clause(ret);
            }
            self.format_opt_where_clause(decl.where_clause.as_ref());
        } else {
            self.format_fn_signature(
                decl.fn_span.start,
                decl.type_params.as_ref(),
                &decl.params,
                decl.return_type.as_ref(),
                decl.where_clause.as_ref(),
            );
        }
        self.write(" ");
        self.format_block(&decl.body, span_end);
        self.newline();
    }

    // ------------------------------------------------------------------
    // Types
    // ------------------------------------------------------------------

    /// Write a declaration's return clause. A function that only fails
    /// prints the short form `fails E`; everything else prints `-> T`.
    fn format_return_clause(&mut self, ret: &Spanned<TypeExpr>) {
        if let Some(error) = Self::unit_fallible_error(&ret.0) {
            self.write(" fails ");
            self.format_type_expr(error);
        } else {
            self.write(" -> ");
            self.format_type_expr(ret);
        }
    }

    /// The error type of `() fails E`, which prints as `fails E`.
    fn unit_fallible_error(ty: &TypeExpr) -> Option<&Spanned<TypeExpr>> {
        match ty {
            TypeExpr::Fallible { success, error } if matches!(&success.0, TypeExpr::Tuple(elems) if elems.is_empty()) => {
                Some(error)
            }
            _ => None,
        }
    }

    /// One parameter list and optional reply, shared by `fn` and `actor` types.
    fn format_callable_type<T>(
        &mut self,
        head: &str,
        params: &[T],
        return_type: &Spanned<TypeExpr>,
        format_parameter: impl FnMut(&mut Self, &T),
    ) {
        self.write(head);
        self.write("(");
        self.comma_sep(params, format_parameter);
        self.write(")");
        // An omitted return type is unit; keep a unit the author wrote out.
        let written_unit = self.source.get(return_type.1.clone()).is_some_and(|t| {
            let mut tokens = hew_lexer::Lexer::new(t).map(|(token, _)| token);
            matches!(
                (tokens.next(), tokens.next(), tokens.next()),
                (
                    Some(hew_lexer::Token::LeftParen),
                    Some(hew_lexer::Token::RightParen),
                    None
                )
            )
        });
        if written_unit || !matches!(return_type.0, TypeExpr::Tuple(ref elems) if elems.is_empty())
        {
            self.format_return_clause(return_type);
        }
    }

    /// `T fails E`. A callable success type groups, or the clause would be
    /// read as its own return's.
    fn format_fallible_type(&mut self, success: &Spanned<TypeExpr>, error: &Spanned<TypeExpr>) {
        let grouped = matches!(
            success.0,
            TypeExpr::Function { .. } | TypeExpr::ActorFn { .. }
        );
        if grouped {
            self.write("(");
        }
        self.format_type_expr(success);
        if grouped {
            self.write(")");
        }
        self.write(" fails ");
        self.format_type_expr(error);
    }

    fn format_type_expr(&mut self, ty: &Spanned<TypeExpr>) {
        if let TypeExpr::Array { element, size } = &ty.0 {
            // The length keeps its written radix and digits: `[T; 0o17]`.
            let length = self
                .array_length_spelling(&ty.1)
                .unwrap_or_else(|| size.to_string());
            self.with_source_parens(&ty.1, |f| {
                f.write("[");
                f.format_type_expr(element);
                f.write("; ");
                f.write(&length);
                f.write("]");
            });
            return;
        }
        self.with_source_parens(&ty.1, |f| f.format_type_expr_bare(&ty.0));
    }

    /// The source spelling of the length of the array type at `span`: the
    /// integer token just before its closing `]`.
    fn array_length_spelling(&self, span: &Span) -> Option<String> {
        let tokens = hew_lexer::lex(self.source.get(span.clone())?);
        let close = tokens
            .iter()
            .rposition(|(t, _)| matches!(t, hew_lexer::Token::RightBracket))?;
        match &tokens.get(close.checked_sub(1)?)?.0 {
            hew_lexer::Token::Integer(text) => Some((*text).to_string()),
            _ => None,
        }
    }

    fn format_type_expr_bare(&mut self, ty: &TypeExpr) {
        match ty {
            TypeExpr::Named { path, type_args } => {
                self.format_path(path);
                if let Some(args) = type_args {
                    self.write("<");
                    self.comma_sep(args, Formatter::format_type_expr);
                    self.write(">");
                }
            }
            TypeExpr::QualifiedAssocPath(assoc) => self.format_qualified_assoc_path(assoc),
            TypeExpr::Result { ok, err } => {
                self.write("Result<");
                self.format_type_expr(ok);
                self.write(", ");
                self.format_type_expr(err);
                self.write(">");
            }
            TypeExpr::Fallible { success, error } => self.format_fallible_type(success, error),
            TypeExpr::Option(inner) => {
                self.write("Option<");
                self.format_type_expr(inner);
                self.write(">");
            }
            TypeExpr::Tuple(elems) => {
                self.write("(");
                self.comma_sep(elems, Formatter::format_type_expr);
                self.write(")");
            }
            TypeExpr::Array { element, size } => {
                self.write("[");
                self.format_type_expr(element);
                self.write("; ");
                self.write(&size.to_string());
                self.write("]");
            }
            TypeExpr::Slice(inner) => {
                self.write("[");
                self.format_type_expr(inner);
                self.write("]");
            }
            TypeExpr::Function {
                capabilities,
                type_params,
                params,
                return_type,
            } => {
                self.write("fn");
                self.format_callable_qualifiers(*capabilities);
                self.format_opt_type_params(type_params.as_ref());
                self.format_callable_type("", params, return_type, Self::format_callable_parameter);
            }
            TypeExpr::ActorFn {
                params,
                return_type,
            } => self.format_callable_type("actor", params, return_type, |f, p| {
                f.format_type_expr(p);
            }),
            TypeExpr::Pointer {
                is_mutable,
                pointee,
            } => {
                self.write(if *is_mutable { "*mut " } else { "*const " });
                self.format_type_expr(pointee);
            }
            TypeExpr::Borrow(inner) => {
                self.write("&");
                self.format_type_expr(inner);
            }
            TypeExpr::TraitObject(bounds) => {
                self.write("dyn ");
                if bounds.len() == 1 {
                    self.format_trait_bound(&bounds[0]);
                } else {
                    self.write("(");
                    for (i, bound) in bounds.iter().enumerate() {
                        if i > 0 {
                            self.write(" + ");
                        }
                        self.format_trait_bound(bound);
                    }
                    self.write(")");
                }
            }
            TypeExpr::Infer => {
                self.write("_");
            }
        }
    }

    /// The AST stores guarantees independently of their source order.
    /// Print the original list so each comment stays with its qualifier.
    fn format_callable_qualifiers(&mut self, capabilities: crate::ast::CallableCapabilities) {
        if capabilities == crate::ast::CallableCapabilities::default() {
            return;
        }
        let open = self.token_at_or_after(self.prev_source_pos);
        let Some(&close) = self
            .closers
            .get(&open)
            .filter(|_| matches!(self.tokens[open].0, hew_lexer::Token::LeftBracket))
        else {
            // A synthesized type has no source tokens.
            self.write(&capabilities.to_string());
            return;
        };
        let qualifiers: Vec<_> = self.tokens[open + 1..close]
            .iter()
            .filter(|(token, _)| !matches!(token, hew_lexer::Token::Comma))
            .map(|(_, span)| &self.source[span.clone()])
            .collect();
        self.delimited_list(
            "[",
            "]",
            &qualifiers,
            Some((open, close)),
            &ListCommas::Every,
            true,
            |f, word| f.write(word),
        );
    }

    fn format_callable_parameter(
        &mut self,
        parameter: &crate::ast::CallableParameter<Spanned<TypeExpr>>,
    ) {
        if parameter.ownership == ParameterOwnership::Consume {
            self.write("consume ");
        }
        self.format_type_expr(&parameter.ty);
    }

    /// Format `<type_params>(params) -> return_type where clause`.
    /// Write a signature whose declaration starts at `from` in the source.
    fn format_fn_signature(
        &mut self,
        from: usize,
        type_params: Option<&Vec<TypeParam>>,
        params: &[Param],
        return_type: Option<&Spanned<TypeExpr>>,
        where_clause: Option<&WhereClause>,
    ) {
        self.format_opt_type_params(type_params);
        let bounds = self.params_list(from);
        self.delimited_list(
            "(",
            ")",
            params,
            bounds,
            &ListCommas::OutsideAngles,
            true,
            Self::format_param,
        );
        if let Some(ret) = return_type {
            if let Some(error) = Self::unit_fallible_error(&ret.0) {
                self.write(" fails ");
                self.format_type_expr(error);
            } else {
                self.write_token(" -> ", |t| matches!(t, hew_lexer::Token::Arrow));
                self.format_type_expr(ret);
            }
            if ret.1.start < ret.1.end {
                self.prev_source_pos = self.prev_source_pos.max(ret.1.end);
            }
        }
        self.format_opt_where_clause(where_clause);
    }

    fn format_opt_type_params(&mut self, params: Option<&Vec<TypeParam>>) {
        if let Some(params) = params {
            self.write("<");
            self.comma_sep(params, |f, p| {
                f.write_ident(p.name);
                if !p.bounds.is_empty() {
                    f.write(": ");
                    f.format_trait_bound_list(&p.bounds);
                }
            });
            self.write(">");
        }
    }

    fn format_trait_bound(&mut self, bound: &TraitBound) {
        self.format_path(&bound.path);
        if bound.type_args.is_some() || !bound.assoc_type_bindings.is_empty() {
            self.write("<");
            let mut needs_comma = false;
            if let Some(args) = &bound.type_args {
                for arg in args {
                    if needs_comma {
                        self.write(", ");
                    }
                    self.format_type_expr(arg);
                    needs_comma = true;
                }
            }
            for binding in &bound.assoc_type_bindings {
                if needs_comma {
                    self.write(", ");
                }
                self.write_ident(binding.name);
                self.write(" = ");
                self.format_type_expr(&binding.ty);
                needs_comma = true;
            }
            self.write(">");
        }
    }

    fn format_trait_bound_list(&mut self, bounds: &[TraitBound]) {
        for (i, b) in bounds.iter().enumerate() {
            if i > 0 {
                self.write(" + ");
            }
            self.format_trait_bound(b);
        }
    }

    fn format_opt_where_clause(&mut self, clause: Option<&WhereClause>) {
        if let Some(clause) = clause {
            self.write_token(" where ", |t| matches!(t, hew_lexer::Token::Where));
            self.comma_sep(&clause.predicates, |f, pred| {
                f.flush_inline_comments(pred.ty.1.start);
                f.format_type_expr(&pred.ty);
                f.write(": ");
                f.format_trait_bound_list(&pred.bounds);
            });
        }
    }

    fn format_params(&mut self, params: &[Param]) {
        self.comma_sep(params, Self::format_param);
    }

    fn format_param(&mut self, p: &Param) {
        if p.name.name == sym::SELF_VALUE
            && matches!(
                &p.ty.0,
                TypeExpr::Named {
                    path,
                    type_args: None,
                } if path.as_single().is_some_and(|ident| ident.name == sym::SELF_TYPE)
            )
        {
            if p.is_mutable {
                self.write("var ");
            }
            self.write("self");
            return;
        }
        // `consume` precedes `var` in the surface grammar
        // (`fn sink(consume var c: Conn)`); emit it first so the
        // formatted output reparses to the same ownership disposition.
        // The `self` fast-path above never reaches here, and `consume
        // self` is rejected by the parser, so an affine receiver is
        // never mis-printed with a `consume` modifier.
        if p.is_consume {
            self.write("consume ");
        }
        if p.is_mutable {
            self.write("var ");
        }
        self.write_ident(p.name);
        self.write(": ");
        self.format_type_expr(&p.ty);
        if let Some(default) = &p.default {
            self.write(" = ");
            self.format_expr(default);
        }
    }

    // ------------------------------------------------------------------
    // Blocks & statements
    // ------------------------------------------------------------------

    fn format_block(&mut self, block: &Block, scope_end: usize) {
        // A comment between a header and its `{` stays before the brace.
        let open = self.find_open_brace(self.prev_source_pos, scope_end);
        if let Some(open) = open {
            self.flush_inline_comments(open);
        }
        // Empty-block fast path: render `{}` on a single line when the block
        // has no statements, no trailing expression, and no comments fall
        // inside the block's source range. Multi-line `{\n}` is semantically
        // identical but stretches absolute byte offsets of every later
        // expression; that has surfaced a latent cross-module span-collision
        // bug in the type-checker → codegen `(start, end)` lookup tables
        // (see PR feat/actor-edges-phase-alpha-cow-envelopes / quic_service
        // smoke regression). Keeping empty blocks single-line also matches
        // common formatter conventions (rustfmt, gofmt) and is round-trip
        // stable.
        if block.stmts.is_empty() && block.trailing_expr.is_none() {
            let bytes = self.source.as_bytes();
            let from = self.prev_source_pos.min(bytes.len());
            // Some callers pass `self.source.len()` (no tighter bound), and
            // the parser has been observed to produce inverted spans for
            // empty function bodies (item.span.end < item.span.start). Be
            // defensive: clamp to source length and fall back to source end
            // when the supplied scope is degenerate.
            let to_raw = scope_end.min(bytes.len());
            let to = if to_raw > from { to_raw } else { bytes.len() };
            if from < to {
                // Locate this block's opening `{` and matching `}` in source.
                if let Some(open_idx) = self.find_open_brace(from, to) {
                    let close_idx = self.find_block_close(open_idx + 1, to);
                    // find_block_close returns `to` when no `}` was found in
                    // range; only collapse when we actually located the brace.
                    if close_idx < to {
                        // Check whether ANY comment falls inside the block's
                        // source range. We must scan forward from
                        // `next_comment` because some comments may have been
                        // logically classified earlier even though they sit
                        // inside this block in source (e.g. doc comments
                        // attached to earlier siblings can land here).
                        let mut comment_inside = false;
                        let mut i = self.next_comment;
                        while i < self.comments.len() {
                            let cs = self.comments[i].span.start;
                            if cs >= close_idx {
                                break;
                            }
                            if cs >= open_idx {
                                comment_inside = true;
                                break;
                            }
                            i += 1;
                        }
                        if !comment_inside {
                            self.write("{}");
                            self.prev_source_pos = close_idx + 1;
                            return;
                        }
                    }
                }
            }
        }
        self.write("{\n");
        self.indent += 1;
        if let Some(open) = open {
            self.prev_source_pos = open + 1;
        }
        for (index, stmt) in block.stmts.iter().enumerate() {
            self.flush_comments_before(self.source_start(&stmt.1));
            self.format_stmt(&stmt.0);
            // A final `if`/`match` is the block's value unless a `;` ends it,
            // so the source's `;` stays to keep the value discarded.
            let discards_final_value = index + 1 == block.stmts.len()
                && block.trailing_expr.is_none()
                && matches!(
                    stmt.0,
                    Stmt::If { .. } | Stmt::IfLet { .. } | Stmt::Match { .. }
                );
            if discards_final_value && self.output.ends_with('\n') {
                self.output.pop();
                self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
            }
            self.prev_source_pos = self.prev_source_pos.max(stmt.1.end);
        }
        if let Some(trailing) = &block.trailing_expr {
            self.flush_comments_before(self.source_start(&trailing.1));
            self.write_indent();
            self.format_expr(trailing);
            self.newline();
            self.prev_source_pos = self.prev_source_pos.max(trailing.1.end);
        }
        self.flush_block_end_comments(scope_end);
        self.indent -= 1;
        self.write_indent();
        self.write("}");
    }

    fn format_gen_block(&mut self, body: &Block) {
        self.write("gen ");
        if self.can_format_gen_block_inline(body) {
            self.format_gen_block_inline(body);
        } else {
            self.format_block(body, self.source.len());
        }
    }

    fn can_format_gen_block_inline(&self, body: &Block) -> bool {
        let item_count = body.stmts.len() + usize::from(body.trailing_expr.is_some());
        item_count <= 2
            && !self.next_block_has_comments()
            && body
                .stmts
                .iter()
                .all(|(stmt, _)| Self::can_format_stmt_inline(stmt))
            && body
                .trailing_expr
                .as_deref()
                .is_none_or(|(expr, _)| Self::can_format_expr_inline(expr))
    }

    /// A handler block holding one short expression stays on one line:
    /// `x handle _ { 0 }`.
    fn can_format_handler_inline(&self, block: &Block) -> bool {
        const MAX_INLINE_HANDLER_BYTES: usize = 40;
        block.stmts.is_empty()
            && !self.next_block_has_comments()
            && block.trailing_expr.as_deref().is_some_and(|trailing| {
                // Measure the printed form, not the source, so a second pass
                // over the output reaches the same decision.
                Self::can_format_expr_inline(&trailing.0)
                    && format_expression(trailing).len() <= MAX_INLINE_HANDLER_BYTES
            })
    }

    fn next_block_has_comments(&self) -> bool {
        if self.comments.is_empty() {
            return false;
        }
        let Some((open, close)) = self.next_block_bounds() else {
            return false;
        };
        self.comments[self.next_comment..]
            .iter()
            .any(|comment| comment.span.start > open && comment.span.start < close)
    }

    fn next_block_bounds(&self) -> Option<(usize, usize)> {
        let from = self.prev_source_pos.min(self.source.len());
        let open = self.find_open_brace(from, self.source.len())?;
        let close = self.find_block_close(open + 1, self.source.len());
        (close < self.source.len()).then_some((open, close))
    }

    fn can_format_stmt_inline(stmt: &Stmt) -> bool {
        match stmt {
            Stmt::Let { value, .. } | Stmt::Var { value, .. } => value
                .as_ref()
                .is_none_or(|(expr, _)| Self::can_format_expr_inline(expr)),
            Stmt::Assign { target, value, .. } => {
                Self::can_format_expr_inline(&target.0) && Self::can_format_expr_inline(&value.0)
            }
            Stmt::Return(value) => value
                .as_ref()
                .is_none_or(|(expr, _)| Self::can_format_expr_inline(expr)),
            Stmt::Break { .. } | Stmt::Continue { .. } => true,
            Stmt::Defer { body: expr, .. } => Self::can_format_expr_inline(&expr.0),
            Stmt::Expression(expr) => Self::can_format_expr_inline(&expr.0),
            Stmt::If { .. }
            | Stmt::IfLet { .. }
            | Stmt::Match { .. }
            | Stmt::Loop { .. }
            | Stmt::For { .. }
            | Stmt::While { .. }
            | Stmt::WhileLet { .. } => false,
        }
    }

    fn can_format_expr_inline(expr: &Expr) -> bool {
        crate::stack::ensure_sufficient_stack(|| Self::can_format_expr_inline_inner(expr))
    }

    #[expect(
        clippy::too_many_lines,
        reason = "the exhaustive expression-shape classifier stays readable as one match"
    )]
    fn can_format_expr_inline_inner(expr: &Expr) -> bool {
        match expr {
            Expr::Literal(_)
            | Expr::Ident(_)
            | Expr::QualifiedAssoc(_)
            | Expr::ChainValue
            | Expr::RegexLiteral(_)
            | Expr::ByteStringLiteral(_)
            | Expr::MacroCall(_)
            | Expr::MacroInvocation { .. }
            | Expr::ByteArrayLiteral(_)
            | Expr::Yield(None)
            | Expr::Return(None) => true,
            Expr::ContextVariant(context) => context.record.as_ref().is_none_or(|record| {
                record
                    .fields
                    .iter()
                    .all(|(_, expr)| Self::can_format_expr_inline(&expr.0))
                    && record
                        .base
                        .as_ref()
                        .is_none_or(|expr| Self::can_format_expr_inline(&expr.0))
            }),
            Expr::Tuple(exprs) => exprs
                .iter()
                .all(|(expr, _)| Self::can_format_expr_inline(expr)),
            Expr::Array(elements) => elements
                .iter()
                .all(|element| Self::can_format_expr_inline(&element.expr().0)),
            Expr::MapLiteral { entries } => entries.iter().all(|(key, value)| {
                Self::can_format_expr_inline(&key.0) && Self::can_format_expr_inline(&value.0)
            }),
            Expr::ArrayRepeat { value, count } => {
                Self::can_format_expr_inline(&value.0) && Self::can_format_expr_inline(&count.0)
            }
            Expr::Unary { operand, .. }
            | Expr::ReturnError(operand)
            | Expr::Clone(operand)
            | Expr::Await(operand)
            | Expr::Yield(Some(operand))
            | Expr::Return(Some(operand)) => Self::can_format_expr_inline(&operand.0),
            Expr::Binary { first, steps } => Expr::binary_operands(first, steps)
                .all(|operand| Self::can_format_expr_inline(&operand.0)),
            Expr::PostfixTry(operand) => Self::can_format_expr_inline(&operand.0),
            Expr::Coalesce { left, right } => {
                Self::can_format_expr_inline(&left.0) && Self::can_format_expr_inline(&right.0)
            }
            Expr::OptionalChain { receiver, body } => {
                Self::can_format_expr_inline(&receiver.0) && Self::can_format_expr_inline(&body.0)
            }
            Expr::Handle {
                operand: left,
                body: right,
                ..
            }
            | Expr::Is {
                lhs: left,
                rhs: right,
            } => Self::can_format_expr_inline(&left.0) && Self::can_format_expr_inline(&right.0),
            Expr::Call { function, args, .. } => {
                Self::can_format_expr_inline(&function.0)
                    && args
                        .iter()
                        .all(|arg| Self::can_format_expr_inline(&arg.expr().0))
            }
            Expr::MethodCall { receiver, args, .. } => {
                Self::can_format_expr_inline(&receiver.0)
                    && args
                        .iter()
                        .all(|arg| Self::can_format_expr_inline(&arg.expr().0))
            }
            Expr::FieldAccess { object, .. } | Expr::GenericApplySuffix { target: object, .. } => {
                Self::can_format_expr_inline(&object.0)
            }
            Expr::Index { object, index } => {
                Self::can_format_expr_inline(&object.0) && Self::can_format_expr_inline(&index.0)
            }
            Expr::Cast { expr, .. } => Self::can_format_expr_inline(&expr.0),
            Expr::Range { start, end, .. } => {
                start
                    .as_ref()
                    .is_none_or(|expr| Self::can_format_expr_inline(&expr.0))
                    && end
                        .as_ref()
                        .is_none_or(|expr| Self::can_format_expr_inline(&expr.0))
            }
            Expr::StructInit { fields, base, .. } => {
                fields
                    .iter()
                    .all(|(_, expr)| Self::can_format_expr_inline(&expr.0))
                    && base
                        .as_ref()
                        .is_none_or(|expr| Self::can_format_expr_inline(&expr.0))
            }
            Expr::RecordInitSuffix {
                target,
                fields,
                base,
                ..
            } => {
                Self::can_format_expr_inline(&target.0)
                    && fields
                        .iter()
                        .all(|(_, expr)| Self::can_format_expr_inline(&expr.0))
                    && base
                        .as_ref()
                        .is_none_or(|expr| Self::can_format_expr_inline(&expr.0))
            }
            Expr::InterpolatedString(parts) => parts.iter().all(|part| match part {
                StringPart::Literal(_) => true,
                StringPart::Expr((expr, _)) | StringPart::StructuralExpr((expr, _)) => {
                    Self::can_format_expr_inline(expr)
                }
            }),
            Expr::Block(_)
            | Expr::If { .. }
            | Expr::IfLet { .. }
            | Expr::Match { .. }
            | Expr::Lambda { .. }
            | Expr::Spawn { .. }
            | Expr::SpawnLambdaActor { .. }
            | Expr::With { .. }
            | Expr::Scope { .. }
            | Expr::ForkChild { .. }
            | Expr::ForkBlock { .. }
            | Expr::ScopeDeadline { .. }
            | Expr::Select { .. }
            | Expr::UnsafeBlock(_)
            | Expr::MachineEmit { .. }
            | Expr::GenBlock { .. } => false,
        }
    }

    fn format_short_conditional(
        &mut self,
        condition: &Spanned<Expr>,
        then_expr: &Spanned<Expr>,
        else_expr: Option<&Spanned<Expr>>,
    ) -> bool {
        let Some(else_expr) = else_expr else {
            return false;
        };
        let (Expr::Block(then_block), Expr::Block(else_block)) = (&then_expr.0, &else_expr.0)
        else {
            return false;
        };
        if !then_block.stmts.is_empty() || !else_block.stmts.is_empty() {
            return false;
        }
        let (Some(then_value), Some(else_value)) = (
            then_block.trailing_expr.as_deref(),
            else_block.trailing_expr.as_deref(),
        ) else {
            return false;
        };
        if [condition, then_value, else_value]
            .iter()
            .any(|value| !Self::can_format_expr_inline(&value.0))
            || self.comments[self.next_comment..].iter().any(|comment| {
                comment.span.start >= condition.1.start && comment.span.start < else_expr.1.end
            })
        {
            return false;
        }
        let prefix = self.output.rsplit('\n').next().map_or(0, str::len);
        let width = prefix
            + [condition, then_value, else_value]
                .iter()
                .map(|value| format_expression(value).len())
                .sum::<usize>()
            + "if  {  } else {  }".len();
        if width > 100 {
            return false;
        }
        self.write("if ");
        self.format_cond_expr(condition);
        self.write(" ");
        self.format_gen_block_inline(then_block);
        self.write_else();
        self.format_gen_block_inline(else_block);
        true
    }

    fn format_gen_block_inline(&mut self, body: &Block) {
        self.write("{");
        if !body.stmts.is_empty() || body.trailing_expr.is_some() {
            self.write(" ");
            for (stmt, _) in &body.stmts {
                self.format_stmt_inline(stmt);
                self.write(" ");
            }
            if let Some(expr) = body.trailing_expr.as_deref() {
                self.format_expr(expr);
                self.write(" ");
            }
        }
        self.write("}");
    }

    fn format_let_pattern(&mut self, pattern: &Spanned<Pattern>) {
        // The parser represents `_ = value;` as a wildcard let statement.
        // Preserve its spelling rather than introducing a keyword, including
        // inside inline generator blocks.
        let bare_discard = !self.source.is_empty()
            && matches!(pattern.0, Pattern::Wildcard)
            && self
                .token_at_or_after(pattern.1.start)
                .checked_sub(1)
                .and_then(|index| self.tokens.get(index))
                .is_some_and(|(token, _)| !matches!(token, hew_lexer::Token::Let));
        if !bare_discard {
            self.write("let ");
        }
        self.format_pattern(pattern);
    }

    fn format_stmt_inline(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Let {
                pattern,
                ty,
                value,
                else_block,
            } => {
                self.format_let_pattern(pattern);
                if let Some(ty) = ty {
                    self.write(": ");
                    self.format_type_expr(ty);
                }
                if let Some(expr) = value {
                    self.write(" = ");
                    self.format_expr(expr);
                }
                if let Some(else_block) = else_block {
                    self.write_else();
                    self.format_block(else_block, self.source.len());
                }
            }
            Stmt::Var {
                name, ty, value, ..
            } => {
                self.write("var ");
                self.write_ident(*name);
                if let Some(ty) = ty {
                    self.write(": ");
                    self.format_type_expr(ty);
                }
                if let Some(expr) = value {
                    self.write(" = ");
                    self.format_expr(expr);
                }
            }
            Stmt::Assign { target, op, value } => {
                self.format_expr(target);
                if let Some(op) = op {
                    self.write(" ");
                    self.write(compound_assign_op_str(*op));
                    self.write(" ");
                } else {
                    self.write(" = ");
                }
                self.format_expr(value);
            }
            Stmt::Break { label } => {
                self.write("break");
                if let Some(label) = label {
                    self.write(" @");
                    self.write_ident(*label);
                }
            }
            Stmt::Continue { label } => {
                self.write("continue");
                if let Some(label) = label {
                    self.write(" @");
                    self.write_ident(*label);
                }
            }
            Stmt::Return(value) => {
                self.write("return");
                if let Some(expr) = value {
                    self.write(" ");
                    self.format_expr(expr);
                }
            }
            Stmt::Defer { body, failure_only } => {
                self.write(if *failure_only {
                    "defer err "
                } else {
                    "defer "
                });
                self.format_expr(body);
            }
            Stmt::Expression(expr) => {
                self.format_expr(expr);
            }
            Stmt::If { .. }
            | Stmt::IfLet { .. }
            | Stmt::Match { .. }
            | Stmt::Loop { .. }
            | Stmt::For { .. }
            | Stmt::While { .. }
            | Stmt::WhileLet { .. } => {
                unreachable!("non-inline statement reached gen block inline formatter")
            }
        }
        self.write(";");
    }

    #[expect(clippy::too_many_lines, reason = "match on all Stmt variants")]
    fn format_stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Let {
                pattern,
                ty,
                value,
                else_block,
            } => {
                self.write_indent();
                self.format_let_pattern(pattern);
                if let Some(ty) = ty {
                    self.write(": ");
                    self.format_type_expr(ty);
                }
                if let Some(val) = value {
                    self.write(" = ");
                    self.format_expr(val);
                }
                if let Some(else_block) = else_block {
                    self.write_else();
                    self.format_block(else_block, self.source.len());
                }
                self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
            }
            Stmt::Var {
                name, ty, value, ..
            } => {
                self.write_indent();
                self.write("var ");
                self.write_ident(*name);
                if let Some(ty) = ty {
                    self.write(": ");
                    self.format_type_expr(ty);
                }
                if let Some(val) = value {
                    self.write(" = ");
                    self.format_expr(val);
                }
                self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
            }
            Stmt::Assign { target, op, value } => {
                self.write_indent();
                self.format_expr(target);
                if let Some(op) = op {
                    self.write(" ");
                    self.write(compound_assign_op_str(*op));
                    self.write(" ");
                } else {
                    self.write(" = ");
                }
                self.format_expr(value);
                self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
            }
            Stmt::If {
                condition,
                then_block,
                else_block,
            } => {
                self.write_indent();
                self.write("if ");
                self.format_cond_expr(condition);
                self.write(" ");
                self.format_block(then_block, self.source.len());
                if let Some(eb) = else_block {
                    self.format_else_block(eb);
                }
                self.newline();
            }
            Stmt::IfLet {
                conditions,
                body,
                else_body,
            } => {
                self.write_indent();
                self.write("if ");
                self.format_condition(conditions);
                self.write(" ");
                self.format_block(body, self.source.len());
                if let Some(else_block) = else_body {
                    self.write_else();
                    self.format_expr(else_block);
                }
                self.newline();
            }
            Stmt::Match { scrutinee, arms } => {
                self.write_indent();
                self.write("match ");
                self.format_cond_expr(scrutinee);
                self.write(" {\n");
                self.indent += 1;
                // advance past the opening `{` so the blank-line heuristic in
                // flush_comments_before counts only lines within the block;
                // search from the scrutinee's end to the first arm's pattern start
                if self.has_comments() {
                    let search_from = scrutinee.1.end.min(self.source.len());
                    let search_to = arms
                        .first()
                        .map_or(self.source.len(), |a| a.pattern.1.start);
                    if let Some(open) = self.find_open_brace(search_from, search_to) {
                        self.prev_source_pos = open + 1;
                    }
                }
                for arm in arms {
                    self.flush_comments_before(arm.pattern.1.start);
                    self.format_match_arm(arm);
                    self.prev_source_pos = self.prev_source_pos.max(arm.body.1.end);
                }
                if self.has_comments() {
                    let close = self.find_block_close(self.prev_source_pos, self.source.len());
                    self.flush_comments_before(close);
                    if close < self.source.len() {
                        self.prev_source_pos = close;
                    }
                }
                self.indent -= 1;
                self.write_indent();
                self.write("}\n");
            }
            Stmt::Loop { label, body } => {
                self.write_indent();
                if let Some(label) = label {
                    self.write("@");
                    self.write_ident(*label);
                    self.write(": ");
                }
                self.write("loop ");
                self.format_block(body, self.source.len());
                self.newline();
            }
            Stmt::For {
                label,
                pattern,
                iterable,
                body,
            } => {
                self.write_indent();
                if let Some(label) = label {
                    self.write("@");
                    self.write_ident(*label);
                    self.write(": ");
                }
                self.write("for ");
                self.format_pattern(pattern);
                self.write(" in ");
                self.format_expr(iterable);
                self.write(" ");
                self.format_block(body, self.source.len());
                self.newline();
            }
            Stmt::While {
                label,
                condition,
                body,
                ..
            } => {
                self.write_indent();
                if let Some(label) = label {
                    self.write("@");
                    self.write_ident(*label);
                    self.write(": ");
                }
                self.write("while ");
                self.format_cond_expr(condition);
                self.write(" ");
                self.format_block(body, self.source.len());
                self.newline();
            }
            Stmt::WhileLet {
                label,
                conditions,
                body,
            } => {
                self.write_indent();
                if let Some(label) = label {
                    self.write("@");
                    self.write_ident(*label);
                    self.write(": ");
                }
                self.write("while ");
                self.format_condition(conditions);
                self.write(" ");
                self.format_block(body, self.source.len());
                self.newline();
            }
            Stmt::Break { label } => {
                self.write_indent();
                self.write("break");
                if let Some(label) = label {
                    self.write(" @");
                    self.write_ident(*label);
                }
                self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
            }
            Stmt::Continue { label } => {
                self.write_indent();
                self.write("continue");
                if let Some(label) = label {
                    self.write(" @");
                    self.write_ident(*label);
                }
                self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
            }
            Stmt::Return(val) => {
                self.write_indent();
                self.write("return");
                if let Some(val) = val {
                    self.write(" ");
                    self.format_expr(val);
                }
                self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
            }
            Stmt::Expression(expr) => {
                self.write_indent();
                self.format_expr(expr);
                if matches!(expr.0, Expr::SpawnLambdaActor { .. })
                    && !matches!(
                        self.tokens.get(self.token_at_or_after(expr.1.end)),
                        Some((hew_lexer::Token::Semicolon, _))
                    )
                {
                    self.write("\n");
                    return;
                }
                self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
            }
            Stmt::Defer {
                body: expr,
                failure_only,
            } => {
                self.write_indent();
                self.write(if *failure_only {
                    "defer err "
                } else {
                    "defer "
                });
                self.format_expr(expr);
                // Block expressions already end with `}`, no semicolon.
                if matches!(expr.0, Expr::Block(_)) {
                    self.write("\n");
                } else {
                    self.write_token(";\n", |t| matches!(t, hew_lexer::Token::Semicolon));
                }
            }
        }
    }

    fn format_else_block(&mut self, eb: &ElseBlock) {
        if eb.is_if {
            if let Some(if_stmt) = &eb.if_stmt {
                self.write_else();
                // Print the inner `if` without leading indent (it's on the same line).
                // Only `Stmt::If` and `Stmt::IfLet` are valid here by parser construction
                // (see parser.rs: `else if`/`else if let` branches). Every other `Stmt`
                // variant is enumerated explicitly so that adding a new control-flow
                // statement forces a design decision at this dispatch site instead of
                // silently falling through to `format_stmt` and re-indenting.
                match &if_stmt.0 {
                    Stmt::If {
                        condition,
                        then_block,
                        else_block,
                    } => {
                        self.write("if ");
                        self.format_expr(condition);
                        self.write(" ");
                        self.format_block(then_block, self.source.len());
                        if let Some(eb) = else_block {
                            self.format_else_block(eb);
                        }
                    }
                    Stmt::IfLet {
                        conditions,
                        body,
                        else_body,
                    } => {
                        self.write("if ");
                        self.format_condition(conditions);
                        self.write(" ");
                        self.format_block(body, self.source.len());
                        if let Some(else_block) = else_body {
                            self.write_else();
                            self.format_expr(else_block);
                        }
                    }
                    Stmt::Let { .. }
                    | Stmt::Var { .. }
                    | Stmt::Assign { .. }
                    | Stmt::Match { .. }
                    | Stmt::Loop { .. }
                    | Stmt::For { .. }
                    | Stmt::While { .. }
                    | Stmt::WhileLet { .. }
                    | Stmt::Break { .. }
                    | Stmt::Continue { .. }
                    | Stmt::Return(_)
                    | Stmt::Defer { body: _, .. }
                    | Stmt::Expression(_) => {
                        // Parser invariant: `else if`/`else if let` are the only shapes
                        // that populate `ElseBlock::if_stmt`. Reaching this arm means the
                        // AST was hand-built or corrupted; fall back to `format_stmt` so
                        // we still produce valid source, and log via `debug_assert!` so
                        // tests surface the invariant break.
                        debug_assert!(
                            false,
                            "format_else_block: non-if stmt in else-if position: {:?}",
                            &if_stmt.0
                        );
                        self.format_stmt(&if_stmt.0);
                    }
                }
            }
        } else if let Some(block) = &eb.block {
            self.write_else();
            self.format_block(block, self.source.len());
        }
    }

    /// Whether an arm body ends at its opening block's `}` without a comma.
    /// The parser decides from the body's first token, so a block that a
    /// postfix or operator continues (`{ p }.n`) counts as well.
    fn is_block_arm_expr(&self, body: &Spanned<Expr>) -> bool {
        if !crate::parser::Parser::is_block_expr(&leftmost_operand(body).0) {
            return false;
        }
        if self.source.is_empty() {
            return true;
        }
        matches!(
            self.tokens
                .get(self.token_at_or_after(body.1.start))
                .map(|(token, _)| token),
            Some(
                hew_lexer::Token::LeftBrace
                    | hew_lexer::Token::If
                    | hew_lexer::Token::Match
                    | hew_lexer::Token::Unsafe
                    | hew_lexer::Token::Select
                    | hew_lexer::Token::With
                    | hew_lexer::Token::Scope
                    | hew_lexer::Token::Fork
            )
        )
    }

    fn format_match_arm(&mut self, arm: &MatchArm) {
        self.write_indent();
        self.format_pattern(&arm.pattern);
        if let Some(guard) = &arm.guard {
            self.write(" if ");
            self.format_expr(guard);
        }
        self.write_token(" => ", |t| matches!(t, hew_lexer::Token::FatArrow));
        self.format_expr(&arm.body);
        if !self.is_block_arm_expr(&arm.body) {
            self.write(",");
        }
        self.newline();
    }

    // ------------------------------------------------------------------
    // Expressions
    // ------------------------------------------------------------------

    fn format_task_operand(&mut self, operand: &Spanned<Expr>) {
        if matches!(operand.0, Expr::PostfixTry(_) | Expr::Cast { .. })
            && !self.source_parenthesizes(&operand.1)
        {
            self.write("(");
            self.format_expr(operand);
            self.write(")");
        } else {
            self.format_expr_prec(operand, 26, false);
        }
    }

    /// Return `true` when `expr` must be parenthesised before a postfix operator
    /// (`.field`, `.method()`, `[index]`, `?`).
    ///
    /// Postfix operators bind at the highest precedence in the Pratt loop.  Any
    /// expression at a strictly lower precedence level — binary ops, prefix unary
    /// ops, `as` casts, range, `is`, `await`, `clone` — must be wrapped in parens so that
    /// re-parsing produces the same AST.  Delimited forms (literals, identifiers,
    /// tuples, arrays, blocks, calls, other postfix) are already unambiguous.
    ///
    /// A `StructInit` receiver also needs parens: in `if`/`while` condition or
    /// `match` scrutinee position a bare struct literal is suppressed (the `{`
    /// opens the block), so `(Foo { a: 1 }).b` must keep its parens to re-parse
    /// as a field access. Emitting them unconditionally is always correct — in
    /// non-condition position the parens are merely redundant, not wrong.
    fn needs_receiver_parens(expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::Binary { .. }
                | Expr::Coalesce { .. }
                | Expr::OptionalChain { .. }
                | Expr::PostfixTry(_)
                | Expr::Handle { .. }
                | Expr::ReturnError(_)
                | Expr::Unary { .. }
                | Expr::Clone(_)
                | Expr::Range { .. }
                | Expr::Is { .. }
                | Expr::Await(_)
                | Expr::Cast { .. }
                | Expr::StructInit { .. }
        )
    }

    /// Return `true` when `expr` must be parenthesised as the operand of a
    /// unary prefix (`!`, `-`, `~`, `*`): every binary form and the
    /// `as` cast bind looser than the prefix (§12.2), so `-(x as u8)` keeps
    /// its parentheses.
    fn needs_prefix_operand_parens(expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::Binary { .. }
                | Expr::Is { .. }
                | Expr::Range { .. }
                | Expr::Cast { .. }
                | Expr::Coalesce { .. }
                | Expr::Handle { .. }
                | Expr::ReturnError(_)
        )
    }

    /// Return `true` when `expr` must be parenthesised as the operand of `as`.
    /// A prefix operator binds tighter than the cast (§12.2), so `-x as u8`
    /// needs none; binary forms bind looser and keep their parentheses.
    fn needs_cast_operand_parens(expr: &Expr) -> bool {
        !matches!(
            expr,
            Expr::Unary { .. } | Expr::Clone(_) | Expr::Await(_) | Expr::Cast { .. }
        ) && Self::needs_receiver_parens(expr)
    }

    /// Format an expression that appears as the object/receiver of a postfix
    /// operation (`.`, `[]`, `?`), adding parentheses when required for correct
    /// re-parsing.
    /// Keep a try separate from a following `.` or `?` token.
    fn format_try_adjacent_receiver(&mut self, expr: &Spanned<Expr>) {
        self.format_receiver(expr);
        if matches!(expr.0, Expr::PostfixTry(_)) && self.output.ends_with('?') {
            self.write(" ");
        }
    }

    fn format_receiver(&mut self, expr: &Spanned<Expr>) {
        if Self::needs_receiver_parens(&expr.0) && self.chooses_parens(&expr.1) {
            self.write("(");
            self.format_expr(expr);
            self.write(")");
        } else {
            self.format_expr(expr);
        }
    }

    /// Format an `if`/`while` condition or `match` scrutinee, wrapping a direct
    /// struct literal in parens so it re-parses correctly.
    ///
    /// In condition/scrutinee position the parser suppresses bare struct
    /// literals (the `{` opens the block / loop body / match arms), so a struct
    /// literal that is the direct condition must keep its parens: `if (Foo {
    /// a: 1 }) {}` and `match (Foo { a: 1 }) { … }` would otherwise format to
    /// `if Foo { a: 1 } {}` / `match Foo { a: 1 } { … }`, which re-parse with
    /// the struct body swallowing the block. Only a direct `StructInit` needs
    /// this — every other condition form (binary ops, calls, blocks, nested
    /// `if`/`match`) re-parses unchanged.
    /// Print an `if` / `while` condition (§12.5) as written: `&&`-joined
    /// operands, each either `let PATTERN = expr` or a boolean expression.
    fn format_condition(&mut self, conditions: &[ConditionItem]) {
        for (index, item) in conditions.iter().enumerate() {
            if index > 0 {
                self.write(" && ");
            }
            match item {
                ConditionItem::Let { pattern, expr } => {
                    self.write("let ");
                    self.format_pattern(pattern);
                    self.write(" = ");
                    self.format_expr(expr);
                }
                ConditionItem::Expr(expr) => self.format_cond_expr(expr),
            }
        }
    }

    fn format_cond_expr(&mut self, expr: &Spanned<Expr>) {
        if matches!(expr.0, Expr::StructInit { .. }) && self.chooses_parens(&expr.1) {
            self.write("(");
            self.format_expr(expr);
            self.write(")");
        } else {
            self.format_expr(expr);
        }
    }

    /// Write a binary operator with its surrounding spaces. A range prints
    /// tight (`0..n`) when both operands are atoms and spaced
    /// (`a + 1 .. b.len() - 1`) otherwise.
    /// Every operator in a chain shares one precedence, and each operand
    /// after the first sits on the right of its operator.
    fn format_binary_chain(&mut self, first: &Spanned<Expr>, steps: &[BinaryStep]) {
        let prec = binop_precedence(steps[0].op);
        self.format_expr_prec(first, prec, false);
        let mut left = first;
        for step in steps {
            self.write_binary_op(step.op, left, &step.right);
            self.format_expr_prec(&step.right, prec, true);
            left = &step.right;
        }
    }

    fn write_binary_op(&mut self, op: BinaryOp, left: &Spanned<Expr>, right: &Spanned<Expr>) {
        let tight = matches!(op, BinaryOp::Range | BinaryOp::RangeInclusive)
            && self.is_range_atom(left)
            && self.is_range_atom(right);
        if tight {
            self.write(binary_op_str(op));
        } else {
            self.write(" ");
            self.write(binary_op_str(op));
            self.write(" ");
        }
    }

    /// Whether a range operand reads as a single unit: a literal, a name, a
    /// field access, or a call whose callee and arguments are themselves
    /// atoms. A parenthesized operand is compound.
    fn is_range_atom(&self, expr: &Spanned<Expr>) -> bool {
        crate::stack::ensure_sufficient_stack(|| self.is_range_atom_inner(expr))
    }

    fn is_range_atom_inner(&self, expr: &Spanned<Expr>) -> bool {
        if self.source_parenthesizes(&expr.1) {
            return false;
        }
        match &expr.0 {
            Expr::Literal(_) | Expr::Ident(_) => true,
            Expr::Unary {
                op: UnaryOp::Negate,
                operand,
            } => matches!(operand.0, Expr::Literal(_)),
            Expr::FieldAccess { object, .. } => self.is_range_atom(object),
            Expr::Call { function, args, .. } => {
                self.is_range_atom(function)
                    && args.iter().all(|arg| self.is_range_atom(arg.expr()))
            }
            Expr::MethodCall { receiver, args, .. } => {
                self.is_range_atom(receiver)
                    && args.iter().all(|arg| self.is_range_atom(arg.expr()))
            }
            _ => false,
        }
    }

    /// Format an expression with precedence tracking for correct parenthesization.
    ///
    /// `parent_prec` is the precedence of the enclosing binary operator (0 at top level).
    /// `is_right` indicates this expression is the right operand of its parent binary op.
    fn format_expr_prec(&mut self, expr: &Spanned<Expr>, parent_prec: u8, is_right: bool) {
        if self.source_parenthesizes(&expr.1) {
            self.format_expr(expr);
        } else {
            crate::stack::ensure_sufficient_stack(|| {
                self.format_expr_prec_bare(expr, parent_prec, is_right);
            });
        }
    }

    /// [`Self::format_expr_prec`] for an expression the source does not
    /// parenthesize.
    fn format_expr_prec_bare(&mut self, expr: &Spanned<Expr>, parent_prec: u8, is_right: bool) {
        if let Expr::Binary { first, steps } = &expr.0 {
            let prec = binop_precedence(steps[0].op);
            // Need parens when:
            // 1. Our precedence is lower than the parent (tighter parent binds first)
            // 2. Same precedence AND we're on the right side (handles non-associative like a-b-c)
            let needs_parens = (prec < parent_prec || (prec == parent_prec && is_right))
                && self.chooses_parens(&expr.1);
            if needs_parens {
                self.write("(");
            }
            self.format_binary_chain(first, steps);
            if needs_parens {
                self.write(")");
            }
        } else if let Expr::Is { lhs, rhs } = &expr.0 {
            let prec = binop_precedence(BinaryOp::Equal);
            let needs_parens = (prec < parent_prec || (prec == parent_prec && is_right))
                && self.chooses_parens(&expr.1);
            if needs_parens {
                self.write("(");
            }
            self.format_expr_prec(lhs, prec, false);
            self.write(" is ");
            self.format_expr_prec(rhs, prec, true);
            if needs_parens {
                self.write(")");
            }
        } else {
            let needs_parens = matches!(
                expr.0,
                Expr::Coalesce { .. } | Expr::Handle { .. } | Expr::ReturnError(_)
            ) && parent_prec > 0
                && self.chooses_parens(&expr.1);
            if needs_parens {
                self.write("(");
            }
            self.format_expr(expr);
            if needs_parens {
                self.write(")");
            }
        }
    }

    fn format_expr(&mut self, expr: &Spanned<Expr>) {
        self.with_source_parens(&expr.1, |f| {
            crate::stack::ensure_sufficient_stack(|| f.format_expr_unparenthesized(expr));
        });
    }

    fn with_source_parens(&mut self, span: &Span, format: impl FnOnce(&mut Self)) {
        let mut parens = self.source_parens(span);
        // Brackets emitted by a containing list already belong to that list.
        parens.retain(|&(_, open, _)| open >= self.prev_source_pos);
        for &(token, open, _) in &parens {
            self.printed_parens.insert(token);
            self.flush_inline_comments(open);
            self.write("(");
        }
        format(self);
        for &(open, _, close) in parens.iter().rev() {
            let close_token = self.closers[&open];
            if matches!(self.tokens[close_token - 1].0, hew_lexer::Token::Comma) {
                self.write(",");
            }
            self.flush_inline_comments(close);
            self.write(")");
            self.prev_source_pos = self.prev_source_pos.max(close + 1);
        }
        if span.start < span.end {
            self.prev_source_pos = self.prev_source_pos.max(span.end);
        }
    }

    fn format_macro_call(&mut self, call: &crate::macro_syntax::MacroCall) {
        if let Some((_, start)) = call.path.segments.first() {
            self.flush_inline_comments(start.start);
            self.prev_source_pos = start.start;
        }
        self.format_path(&call.path);
        self.write("!");
        // The macro observes its raw token tree, including every comment in it.
        call.input.write_source(&mut self.output);
        let end = call.input.span().end;
        while self
            .comments
            .get(self.next_comment)
            .is_some_and(|c| c.span.start < end)
        {
            self.next_comment += 1;
        }
        self.prev_source_pos = end;
    }

    #[expect(clippy::too_many_lines, reason = "match on all Expr variants")]
    fn format_expr_unparenthesized(&mut self, expr: &Spanned<Expr>) {
        // A block flushes its own comments statement by statement, and its
        // span can start inside the braces.
        if !matches!(expr.0, Expr::Block(_)) {
            self.flush_inline_comments(expr.1.start);
        }
        match &expr.0 {
            Expr::MacroCall(call) => self.format_macro_call(call),
            Expr::Binary { first, steps } => self.format_binary_chain(first, steps),
            Expr::Unary { op, operand } => {
                match op {
                    UnaryOp::Not => self.write("!"),
                    UnaryOp::Negate => self.write("-"),
                    UnaryOp::BitNot => self.write("~"),
                    UnaryOp::RawDeref => self.write("*"),
                }
                let needs_parens = Self::needs_prefix_operand_parens(&operand.0)
                    && self.chooses_parens(&operand.1);
                if needs_parens {
                    self.write("(");
                }
                self.format_expr(operand);
                if needs_parens {
                    self.write(")");
                }
            }
            Expr::Literal(lit) => self.format_literal(lit, &expr.1),
            Expr::Ident(name) => self.write_ident(*name),
            Expr::ContextVariant(context) => {
                self.write(".");
                self.write_ident(context.name);
                if let Some(record) = &context.record {
                    self.format_record_literal_body(
                        &record.fields,
                        &record.field_labels,
                        record.base.as_deref(),
                        None,
                    );
                }
            }
            Expr::GenericApplySuffix { target, type_args } => {
                if matches!(
                    &target.0,
                    Expr::Ident(_)
                        | Expr::FieldAccess { .. }
                        | Expr::QualifiedAssoc(_)
                        | Expr::GenericApplySuffix { .. }
                ) {
                    self.format_expr(target);
                } else {
                    self.format_receiver(target);
                }
                self.write("<");
                self.comma_sep(type_args, Formatter::format_type_expr);
                self.write(">");
            }
            Expr::RecordInitSuffix {
                target,
                fields,
                field_labels,
                base,
            } => {
                self.format_receiver(target);
                self.format_record_literal_body(
                    fields,
                    field_labels,
                    base.as_deref(),
                    self.trailing_list(&expr.1, "}"),
                );
            }
            Expr::QualifiedAssoc(assoc) => self.format_qualified_assoc_path(assoc),
            Expr::Clone(operand) => {
                self.write("clone ");
                self.format_expr(operand);
            }
            Expr::Tuple(elems) => {
                let bounds = self.trailing_list(&expr.1, ")");
                self.delimited_list(
                    "(",
                    ")",
                    elems,
                    bounds,
                    &ListCommas::OutsideExprs(|e| &e.1),
                    true,
                    Formatter::format_expr,
                );
            }
            Expr::Array(elements) => {
                let bounds = self.trailing_list(&expr.1, "]");
                self.delimited_list(
                    "[",
                    "]",
                    elements,
                    bounds,
                    &ListCommas::OutsideExprs(|e| &e.expr().1),
                    true,
                    |f, element| {
                        if element.is_spread() {
                            f.format_spread(element.expr());
                        } else {
                            f.format_expr(element.expr());
                        }
                    },
                );
            }
            Expr::ArrayRepeat { value, count } => {
                self.write("[");
                self.format_expr(value);
                self.write("; ");
                self.format_expr(count);
                self.write("]");
            }
            Expr::Block(block) if self.is_bare_control_flow(&expr.1) => {
                // `=> break` desugars to a one-statement block; the source
                // wrote the keyword alone, so print it that way.
                match block.stmts.first().map(|(stmt, _)| stmt) {
                    Some(Stmt::Break { label }) => {
                        self.write("break");
                        if let Some(label) = label {
                            self.write(" @");
                            self.write_ident(*label);
                        }
                    }
                    Some(Stmt::Continue { label }) => {
                        self.write("continue");
                        if let Some(label) = label {
                            self.write(" @");
                            self.write_ident(*label);
                        }
                    }
                    _ => self.format_block(block, self.source.len()),
                }
            }
            Expr::Block(block) => {
                self.format_block(block, self.source.len());
            }
            Expr::If {
                condition,
                then_block,
                else_block,
            } => {
                let multiline = std::mem::take(&mut self.multiline_else_if);
                if multiline
                    || !self.format_short_conditional(condition, then_block, else_block.as_deref())
                {
                    self.write("if ");
                    self.format_cond_expr(condition);
                    self.write(" ");
                    self.format_expr(then_block);
                    if let Some(eb) = else_block {
                        self.write_else();
                        self.multiline_else_if = matches!(eb.0, Expr::If { .. });
                        self.format_expr(eb);
                    }
                }
            }
            Expr::IfLet {
                conditions,
                body,
                else_body,
            } => {
                self.write("if ");
                self.format_condition(conditions);
                self.write(" ");
                self.format_block(body, self.source.len());
                if let Some(else_block) = else_body {
                    self.write_else();
                    self.format_expr(else_block);
                }
            }
            Expr::Match { scrutinee, arms } => {
                self.write("match ");
                self.format_cond_expr(scrutinee);
                self.write(" {\n");
                self.indent += 1;
                // advance past the opening `{` so the blank-line heuristic in
                // flush_comments_before counts only lines within the block;
                // search from the scrutinee's end to the first arm's pattern start
                if self.has_comments() {
                    let search_from = scrutinee.1.end.min(self.source.len());
                    let search_to = arms
                        .first()
                        .map_or(self.source.len(), |a| a.pattern.1.start);
                    if let Some(open) = self.find_open_brace(search_from, search_to) {
                        self.prev_source_pos = open + 1;
                    }
                }
                for arm in arms {
                    self.flush_comments_before(arm.pattern.1.start);
                    self.format_match_arm(arm);
                    self.prev_source_pos = self.prev_source_pos.max(arm.body.1.end);
                }
                if self.has_comments() {
                    let close = self.find_block_close(self.prev_source_pos, self.source.len());
                    self.flush_comments_before(close);
                    if close < self.source.len() {
                        self.prev_source_pos = close;
                    }
                }
                self.indent -= 1;
                self.write_indent();
                self.write("}");
            }
            Expr::Lambda {
                is_move,
                type_params,
                params,
                return_type,
                body,
            } => {
                if *is_move {
                    self.write("move ");
                }
                self.write("|");
                self.format_opt_type_params(type_params.as_ref());
                if type_params.is_some() && !params.is_empty() {
                    self.write(" ");
                }
                self.format_lambda_params(params);
                if params.is_empty() && type_params.is_none() {
                    self.flush_comments_in_empty_pipes(expr.1.start);
                }
                self.write("|");
                if let Some(ret) = return_type {
                    self.write(" -> ");
                    self.format_type_expr(ret);
                    self.write(" ");
                    if matches!(body.0, Expr::Block(_)) {
                        self.format_expr(body);
                    } else {
                        self.write("{ ");
                        self.format_expr(body);
                        self.write(" }");
                    }
                } else {
                    self.write(" ");
                    self.format_expr(body);
                }
            }
            Expr::Spawn {
                target,
                type_args,
                args,
                arg_labels,
                empty_keys,
            } => {
                self.write("spawn ");
                self.format_expr(target);
                if !type_args.is_empty() {
                    self.write("<");
                    self.comma_sep(type_args, Formatter::format_type_expr);
                    self.write(">");
                }
                // Keep empty member-start keys so a following method call
                // cannot become part of the dotted target.
                if *empty_keys {
                    self.write(" {}");
                } else if !args.is_empty() {
                    self.format_record_literal_body(
                        args,
                        arg_labels,
                        None,
                        self.trailing_list(&expr.1, "}"),
                    );
                }
            }
            Expr::SpawnLambdaActor {
                is_move,
                params,
                return_type,
                body,
            } => {
                self.write("actor ");
                if *is_move {
                    self.write("move ");
                }
                self.write("|");
                self.format_lambda_params(params);
                if params.is_empty() {
                    self.flush_comments_in_empty_pipes(expr.1.start);
                }
                self.write("|");
                if let Some(ret) = return_type {
                    self.write(" -> ");
                    self.format_type_expr(ret);
                }
                self.write(" ");
                self.format_expr(body);
            }
            Expr::With { bindings, body } => {
                self.write("with ");
                let bounds = self.params_list(expr.1.start);
                self.delimited_list(
                    "(",
                    ")",
                    bindings,
                    bounds,
                    &ListCommas::OutsideExprs(|b| &b.value.1),
                    true,
                    |f, binding| {
                        f.format_expr(&binding.key);
                        f.write_token(": ", |t| matches!(t, hew_lexer::Token::Colon));
                        f.format_expr(&binding.value);
                    },
                );
                self.write(" ");
                self.format_block(body, self.source.len());
            }
            Expr::Scope { body } => {
                self.write("scope ");
                self.format_block(body, self.source.len());
            }
            Expr::ForkChild { expr } => {
                self.write("fork ");
                self.format_task_operand(expr);
            }
            Expr::ForkBlock { body } => {
                self.write("fork ");
                self.format_block(body, self.source.len());
            }
            Expr::ScopeDeadline { duration, body } => {
                self.write("scope within ");
                self.format_expr(duration);
                self.write(" ");
                self.format_block(body, self.source.len());
            }
            Expr::InterpolatedString(parts) => {
                // The source spelling keeps escapes and interpolation layout.
                if let Some(spelling) = self.literal_spelling(&expr.1) {
                    self.write(&spelling);
                    return;
                }
                self.write("f\"");
                for part in parts {
                    match part {
                        StringPart::Literal(s) => {
                            self.write(&escape_fstring_literal(s));
                        }
                        StringPart::Expr(expr) => {
                            self.write("{");
                            self.interpolation_depth += 1;
                            self.format_expr(expr);
                            self.interpolation_depth -= 1;
                            self.write("}");
                        }
                        StringPart::StructuralExpr(expr) => {
                            self.write("{");
                            self.interpolation_depth += 1;
                            self.format_expr(expr);
                            self.interpolation_depth -= 1;
                            self.write(":?}");
                        }
                    }
                }
                self.write("\"");
            }
            Expr::Call {
                function,
                type_args,
                args,
                ..
            } => {
                // Add parens around a FieldAccess callee so that `(rec.f)(args)` — a
                // function call through a fn-typed field — formats as `(rec.f)(args)` and
                // re-parses as `Call { FieldAccess }`, not as a `MethodCall`. The two forms
                // are syntactically distinct (different AST nodes, different checker paths);
                // normalizing them would break the round-trip property.
                let needs_callee_parens = (matches!(function.0, Expr::Lambda { .. })
                    || (type_args.is_none() && matches!(function.0, Expr::FieldAccess { .. })))
                    && self.chooses_parens(&function.1);
                if needs_callee_parens {
                    self.write("(");
                }
                self.format_expr(function);
                if needs_callee_parens {
                    self.write(")");
                }
                if let Some(type_args) = type_args {
                    self.write("<");
                    self.comma_sep(type_args, Formatter::format_type_expr);
                    self.write(">");
                }
                self.own_call_parens(&expr.1);
                let bounds = self.trailing_list(&expr.1, ")");
                self.format_call_args(args, bounds);
            }
            Expr::MacroInvocation { name, args } => {
                self.write(name.name.as_str());
                self.write("!");
                self.own_call_parens(&expr.1);
                let bounds = self.trailing_list(&expr.1, ")");
                self.delimited_list(
                    "(",
                    ")",
                    args,
                    bounds,
                    &ListCommas::OutsideExprs(|e| &e.1),
                    true,
                    Self::format_expr,
                );
            }
            Expr::MethodCall {
                receiver,
                method,
                args,
            } => {
                self.format_try_adjacent_receiver(receiver);
                self.flush_comments_before_token_after(receiver.1.end);
                self.write(".");
                self.write_ident(method.0);
                self.own_call_parens(&expr.1);
                let bounds = self.trailing_list(&expr.1, ")");
                self.format_call_args(args, bounds);
            }
            Expr::StructInit {
                path,
                fields,
                field_labels,
                type_args,
                base,
            } => {
                self.format_path(path);
                if let Some(type_args) = type_args {
                    self.write("<");
                    self.comma_sep(type_args, Formatter::format_type_expr);
                    self.write(">");
                }
                self.format_record_literal_body(
                    fields,
                    field_labels,
                    base.as_deref(),
                    self.trailing_list(&expr.1, "}"),
                );
            }
            Expr::Select { arms, timeout } => {
                self.write("select {\n");
                self.indent += 1;
                for arm in arms {
                    self.format_select_arm(arm);
                }
                if let Some(t) = timeout {
                    self.format_timeout(t);
                }
                self.flush_block_end_comments(expr.1.end);
                self.indent -= 1;
                self.write_indent();
                self.write("}");
            }
            Expr::UnsafeBlock(block) => {
                self.write("unsafe ");
                self.format_block(block, self.source.len());
            }
            Expr::Yield(val) => {
                self.write("yield");
                if let Some(val) = val {
                    self.write(" ");
                    self.format_expr(val);
                }
            }
            Expr::Return(val) => {
                self.write("return");
                if let Some(val) = val {
                    self.write(" ");
                    self.format_expr(val);
                }
            }
            Expr::ReturnError(value) => {
                self.write("return error ");
                self.format_expr(value);
            }
            Expr::FieldAccess { object, field } => {
                // Consecutive numeric fields otherwise merge into a float
                // token: `(outer.0).1` must not become `outer.0.1`.
                let numeric_receiver = match &object.0 {
                    Expr::FieldAccess { field, .. } => field
                        .0
                        .name
                        .as_str()
                        .starts_with(|c: char| c.is_ascii_digit()),
                    Expr::Literal(Literal::Integer { .. }) => true,
                    _ => false,
                };
                if numeric_receiver
                    && field
                        .0
                        .name
                        .as_str()
                        .starts_with(|c: char| c.is_ascii_digit())
                    && self.chooses_parens(&object.1)
                {
                    self.write("(");
                    self.format_expr(object);
                    self.write(")");
                } else {
                    self.format_try_adjacent_receiver(object);
                    // A numeric field the source wrote as its own token, as in
                    // `0.\n8` or `t.0.\n1`, stays apart from the digits before
                    // it: `0.8` would lex as one float. So does a field spelled
                    // like an exponent: the parser refuses `82.e7`.
                    let reads_as_float = self.integer_then_field_token(field.1.start)
                        || (matches!(
                            object.0,
                            Expr::Literal(Literal::Integer {
                                radix: IntRadix::Decimal,
                                ..
                            })
                        ) && crate::parser::is_decimal_with_exponent(&format!(
                            "0{}",
                            field.0.name.as_str()
                        )));
                    if numeric_receiver
                        && self.output.ends_with(|c: char| c.is_ascii_digit())
                        && reads_as_float
                    {
                        self.write(" ");
                    }
                }
                self.flush_comments_before_token_after(object.1.end);
                self.write(".");
                self.flush_inline_comments(field.1.start);
                self.write_ident(field.0);
            }
            Expr::Index { object, index } => {
                self.format_receiver(object);
                self.write("[");
                self.format_expr(index);
                self.write("]");
            }
            Expr::Cast { expr, ty } => {
                if Self::needs_cast_operand_parens(&expr.0) && self.chooses_parens(&expr.1) {
                    self.write("(");
                    self.format_expr(expr);
                    self.write(")");
                } else {
                    self.format_expr(expr);
                }
                self.write(" as ");
                self.format_type_expr(ty);
            }
            Expr::PostfixTry(expr) => {
                self.format_try_adjacent_receiver(expr);
                self.write("?");
            }
            Expr::OptionalChain { receiver, body } => {
                self.format_try_adjacent_receiver(receiver);
                self.write("?");
                self.format_expr(body);
            }
            Expr::ChainValue => {}
            Expr::Coalesce { left, right } => {
                self.format_expr_prec(left, 1, false);
                self.write(" ?? ");
                if matches!(right.0, Expr::Handle { .. }) {
                    self.write("(");
                    self.format_expr(right);
                    self.write(")");
                } else {
                    self.format_expr(right);
                }
            }
            Expr::Handle {
                operand,
                error,
                body,
            } => {
                self.format_expr_prec(operand, 1, false);
                self.write(" handle ");
                match error.0 {
                    Some(name) => self.write_ident(name),
                    None => self.write("_"),
                }
                self.write(" ");
                match &body.0 {
                    Expr::Block(block) if self.can_format_handler_inline(block) => {
                        self.format_gen_block_inline(block);
                    }
                    _ => self.format_expr(body),
                }
            }
            Expr::Range {
                start,
                end,
                inclusive,
            } => {
                let spaced = matches!((start, end), (Some(s), Some(e)) if !self.is_range_atom(s) || !self.is_range_atom(e));
                if let Some(s) = start {
                    self.format_expr(s);
                }
                let op = if *inclusive { "..=" } else { ".." };
                if spaced {
                    self.write(" ");
                    self.write(op);
                    self.write(" ");
                } else {
                    self.write(op);
                }
                if let Some(e) = end {
                    self.format_after_dots(e);
                }
            }
            Expr::Await(inner) => {
                self.write("await ");
                self.format_task_operand(inner);
            }
            Expr::RegexLiteral(_) | Expr::ByteStringLiteral(_)
                if self.literal_spelling(&expr.1).is_some() =>
            {
                let spelling = self.literal_spelling(&expr.1).unwrap_or_default();
                self.write(&spelling);
            }
            Expr::RegexLiteral(pattern) => {
                self.write("re\"");
                self.write(&escape_regex_pattern(pattern));
                self.write("\"");
            }
            Expr::ByteStringLiteral(data) => {
                self.write("b\"");
                self.write(&escape_byte_string(data));
                self.write("\"");
            }
            Expr::ByteArrayLiteral(data) => {
                // Each element prints as the source spelled it (`4`, `0x04`).
                let spelled = self.byte_array_spellings(&expr.1, data.len());
                self.write("bytes [");
                for (i, &b) in data.iter().enumerate() {
                    if i > 0 {
                        self.write(", ");
                    }
                    match &spelled {
                        Some(elements) => self.write(&elements[i]),
                        None => self.write(&format!("0x{b:02x}")),
                    }
                }
                self.write("]");
            }
            Expr::MapLiteral { entries } => {
                self.write("{");
                self.comma_sep(entries, |f, (key, value)| {
                    f.format_expr(key);
                    f.write(": ");
                    f.format_expr(value);
                });
                self.write("}");
            }
            Expr::Is { .. } => self.format_expr_prec_bare(expr, 0, false),
            Expr::MachineEmit {
                event_name,
                fields,
                field_labels,
            } => {
                self.write("emit ");
                self.write_ident(*event_name);
                if !fields.is_empty() {
                    self.write(" { ");
                    self.write_field_inits(fields, field_labels);
                    self.write(" }");
                }
            }
            Expr::GenBlock { body } => {
                self.format_gen_block(body);
            }
        }
    }

    fn format_select_arm(&mut self, arm: &SelectArm) {
        self.flush_comments_before(arm.binding.1.start);
        self.write_indent_at_line_start();
        self.format_pattern(&arm.binding);
        self.write(" from ");
        self.format_expr(&arm.source);
        self.write_token(" => ", |t| matches!(t, hew_lexer::Token::FatArrow));
        self.format_expr(&arm.body);
        if !self.is_block_arm_expr(&arm.body) {
            self.write(",");
        }
        self.newline();
    }

    fn format_timeout(&mut self, tc: &TimeoutClause) {
        // The arm before may end in a `,` the formatter dropped.
        let mut index = self.token_at_or_after(self.prev_source_pos);
        while matches!(self.tokens.get(index), Some((hew_lexer::Token::Comma, _))) {
            index += 1;
        }
        if let Some((hew_lexer::Token::After, span)) = self.tokens.get(index) {
            let start = span.start;
            self.flush_comments_before(start);
        }
        self.write_indent_at_line_start();
        self.write("after ");
        self.format_expr(&tc.duration);
        self.write_token(" => ", |t| matches!(t, hew_lexer::Token::FatArrow));
        self.format_expr(&tc.body);
        if !self.is_block_arm_expr(&tc.body) {
            self.write(",");
        }
        self.newline();
    }

    /// Write a call's parenthesized arguments; `bounds` are the source's
    /// `(` and `)` tokens.
    fn format_call_args(&mut self, args: &[CallArg], bounds: Option<(usize, usize)>) {
        self.delimited_list(
            "(",
            ")",
            args,
            bounds,
            &ListCommas::OutsideExprs(|arg| &arg.expr().1),
            true,
            |f, arg| match arg {
                CallArg::Named { name, value } => {
                    f.write_ident(name.0);
                    f.write(": ");
                    f.format_expr(value);
                }
                CallArg::Positional(e) => f.format_expr(e),
            },
        );
    }

    fn format_lambda_params(&mut self, params: &[LambdaParam]) {
        self.comma_sep(params, |f, p| {
            let consume = p.ownership == Some(ParameterOwnership::Consume);
            // A parameter starts at its `consume`, the token before its name.
            let start = if consume {
                f.token_at_or_after(p.name_span.start)
                    .checked_sub(1)
                    .and_then(|index| f.tokens.get(index))
                    .map_or(p.name_span.start, |(_, span)| span.start)
            } else {
                p.name_span.start
            };
            f.flush_inline_comments(start);
            if consume {
                f.write("consume ");
            }
            f.write_ident(p.name);
            if let Some(ty) = &p.ty {
                f.write(": ");
                f.format_type_expr(ty);
            }
        });
    }

    /// Print a literal as the source spelled it (`0x04`, `1_000`, `3000ms`,
    /// `"\u{3000}"`); the AST holds only its value. A synthesized literal
    /// with no source token prints its canonical spelling.
    fn format_literal(&mut self, lit: &Literal, span: &Span) {
        use std::fmt::Write;
        if let Some(spelling) = self.literal_spelling(span) {
            self.write(&spelling);
            return;
        }
        match lit {
            Literal::Integer { value, radix } => {
                // Radix forms print the magnitude with an explicit sign: the
                // `i128` carrier's two's-complement rendering ("{:X}" of -1) is
                // 32 hex digits and would not round trip through the parser.
                let sign = if *value < 0 { "-" } else { "" };
                let magnitude = value.unsigned_abs();
                match radix {
                    IntRadix::Hex => {
                        let _ = write!(self.output, "{sign}0x{magnitude:X}");
                    }
                    IntRadix::Octal => {
                        let _ = write!(self.output, "{sign}0o{magnitude:o}");
                    }
                    IntRadix::Binary => {
                        let _ = write!(self.output, "{sign}0b{magnitude:b}");
                    }
                    IntRadix::Decimal => {
                        let _ = write!(self.output, "{value}");
                    }
                }
            }
            Literal::Float(f) => {
                let s = f.to_string();
                self.write(&s);
                // Ensure there's always a decimal point for clarity.
                if !s.contains('.') {
                    self.write(".0");
                }
            }
            Literal::String(s) => {
                self.write("\"");
                self.write(&escape_string(s));
                self.write("\"");
            }
            Literal::Bool(b) => self.write(if *b { "true" } else { "false" }),
            Literal::Char(c) => {
                let mut buf = String::new();
                escape_char_literal(*c, &mut buf);
                self.write("'");
                self.write(&buf);
                self.write("'");
            }
            Literal::Duration(ns) => {
                if *ns >= 3_600_000_000_000 && *ns % 3_600_000_000_000 == 0 {
                    let _ = write!(self.output, "{}h", *ns / 3_600_000_000_000);
                } else if *ns >= 60_000_000_000 && *ns % 60_000_000_000 == 0 {
                    let _ = write!(self.output, "{}m", *ns / 60_000_000_000);
                } else if *ns >= 1_000_000_000 && *ns % 1_000_000_000 == 0 {
                    let _ = write!(self.output, "{}s", *ns / 1_000_000_000);
                } else if *ns >= 1_000_000 && *ns % 1_000_000 == 0 {
                    let _ = write!(self.output, "{}ms", *ns / 1_000_000);
                } else if *ns >= 1_000 && *ns % 1_000 == 0 {
                    let _ = write!(self.output, "{}us", *ns / 1_000);
                } else {
                    let _ = write!(self.output, "{ns}ns");
                }
            }
        }
    }

    // ------------------------------------------------------------------
    // Patterns
    // ------------------------------------------------------------------

    fn format_pattern(&mut self, pat: &Spanned<Pattern>) {
        // Grouping parentheses around a pattern are dropped by the parser,
        // as around an expression; read them back from the tokens.
        let parens = self.source_parens(&pat.1);
        for &(token, open, _) in &parens {
            self.printed_parens.insert(token);
            self.flush_inline_comments(open);
            self.write("(");
        }
        self.flush_inline_comments(pat.1.start);
        self.format_pattern_kind(pat);
        for &(_, _, close) in parens.iter().rev() {
            self.flush_inline_comments(close);
            self.write(")");
            self.prev_source_pos = self.prev_source_pos.max(close + 1);
        }
        if pat.1.start < pat.1.end {
            self.prev_source_pos = self.prev_source_pos.max(pat.1.end);
        }
    }

    fn format_pattern_kind(&mut self, pat: &Spanned<Pattern>) {
        match &pat.0 {
            Pattern::Wildcard => self.write("_"),
            Pattern::Literal(lit) => self.format_literal(lit, &pat.1),
            Pattern::Identifier(name) => self.write_ident(*name),
            // A one-segment constructor with no operands is written bare.
            Pattern::NominalPath {
                path,
                payload: Some(NominalPatternPayload::Tuple(patterns)),
            } if path.segments.len() == 1 && patterns.is_empty() => self.format_path(path),
            Pattern::NominalPath { path, payload } => {
                self.format_path(path);
                self.format_nominal_pattern_payload(payload.as_ref());
            }
            Pattern::ContextVariant(context) => {
                self.write(".");
                self.write_ident(context.name);
                self.format_nominal_pattern_payload(context.payload.as_ref());
            }
            Pattern::RecordShorthand { fields, rest } => {
                self.format_record_pattern_fields(fields, rest.as_ref());
            }
            Pattern::Tuple(patterns) => {
                self.write("(");
                self.comma_sep(patterns, Formatter::format_pattern);
                self.write(")");
            }
            Pattern::Or(alternatives) => {
                for (index, alternative) in alternatives.iter().enumerate() {
                    if index > 0 {
                        self.write_token(" | ", |t| matches!(t, hew_lexer::Token::Pipe));
                    }
                    self.format_pattern(alternative);
                }
            }
            Pattern::Regex {
                pattern, binding, ..
            } => {
                self.write("re\"");
                self.write(&escape_regex_pattern(pattern));
                self.write("\"");
                if let Some((name, _)) = binding {
                    self.write_token(" as ", |t| matches!(t, hew_lexer::Token::As));
                    self.write(name.name.as_str());
                }
            }
            Pattern::Range {
                start,
                end,
                inclusive,
            } => {
                self.format_literal(&start.0, &start.1);
                self.write(if *inclusive { "..=" } else { ".." });
                self.format_literal(&end.0, &end.1);
            }
        }
    }

    fn format_nominal_pattern_payload(&mut self, payload: Option<&NominalPatternPayload>) {
        match payload {
            None => {}
            Some(NominalPatternPayload::Tuple(patterns)) => {
                self.write("(");
                self.comma_sep(patterns, Formatter::format_pattern);
                self.write(")");
            }
            Some(NominalPatternPayload::Record { fields, rest }) => {
                self.write(" ");
                self.format_record_pattern_fields(fields, rest.as_ref());
            }
        }
    }

    fn format_pattern_field(&mut self, f: &PatternField) {
        self.write_ident(f.name);
        if let Some(pat) = &f.pattern {
            self.write(": ");
            self.format_pattern(pat);
        }
    }

    fn format_record_pattern_fields(
        &mut self,
        fields: &[PatternField],
        rest: Option<&Range<usize>>,
    ) {
        if fields.is_empty() && rest.is_none() {
            self.write("{}");
            return;
        }
        self.write("{ ");
        self.comma_sep(fields, Self::format_pattern_field);
        if rest.is_some() {
            if !fields.is_empty() {
                self.write(", ");
            }
            self.write("..");
        }
        self.write(" }");
    }
}

// ---------------------------------------------------------------------------
// String helpers
// ---------------------------------------------------------------------------

fn binary_op_str(op: BinaryOp) -> &'static str {
    match op {
        BinaryOp::Add => "+",
        BinaryOp::Subtract => "-",
        BinaryOp::Multiply => "*",
        BinaryOp::Divide => "/",
        BinaryOp::Modulo => "%",
        BinaryOp::Equal => "==",
        BinaryOp::NotEqual => "!=",
        BinaryOp::Less => "<",
        BinaryOp::LessEqual => "<=",
        BinaryOp::Greater => ">",
        BinaryOp::GreaterEqual => ">=",
        BinaryOp::And => "&&",
        BinaryOp::Or => "||",
        BinaryOp::BitAnd => "&",
        BinaryOp::BitOr => "|",
        BinaryOp::BitXor => "^",
        BinaryOp::Shl => "<<",
        BinaryOp::Shr => ">>",
        BinaryOp::Range => "..",
        BinaryOp::RangeInclusive => "..=",
        BinaryOp::WrappingAdd => "&+",
        BinaryOp::WrappingSub => "&-",
        BinaryOp::WrappingMul => "&*",
    }
}

/// Use the parser's binding powers so formatting cannot change operator grouping.
fn binop_precedence(op: BinaryOp) -> u8 {
    use hew_lexer::Token;

    let token = match op {
        BinaryOp::Or => Token::PipePipe,
        BinaryOp::BitOr => Token::Pipe,
        BinaryOp::BitXor => Token::Caret,
        BinaryOp::BitAnd => Token::Ampersand,
        BinaryOp::And => Token::AmpAmp,
        BinaryOp::Equal => Token::EqualEqual,
        BinaryOp::NotEqual => Token::NotEqual,
        BinaryOp::Less => Token::Less,
        BinaryOp::LessEqual => Token::LessEqual,
        BinaryOp::Greater => Token::Greater,
        BinaryOp::GreaterEqual => Token::GreaterEqual,
        BinaryOp::Range => Token::DotDot,
        BinaryOp::RangeInclusive => Token::DotDotEqual,
        BinaryOp::Shl => Token::LessLess,
        BinaryOp::Shr => Token::GreaterGreater,
        BinaryOp::Add => Token::Plus,
        BinaryOp::Subtract => Token::Minus,
        BinaryOp::WrappingAdd => Token::AmpPlus,
        BinaryOp::WrappingSub => Token::AmpMinus,
        BinaryOp::Multiply => Token::Star,
        BinaryOp::Divide => Token::Slash,
        BinaryOp::Modulo => Token::Percent,
        BinaryOp::WrappingMul => Token::AmpStar,
    };
    crate::parser::infix_bp(&token)
        .expect("binary operator has an infix binding power")
        .0
}

fn compound_assign_op_str(op: CompoundAssignOp) -> &'static str {
    match op {
        CompoundAssignOp::Add => "+=",
        CompoundAssignOp::Subtract => "-=",
        CompoundAssignOp::Multiply => "*=",
        CompoundAssignOp::Divide => "/=",
        CompoundAssignOp::Modulo => "%=",
        CompoundAssignOp::BitAnd => "&=",
        CompoundAssignOp::BitOr => "|=",
        CompoundAssignOp::BitXor => "^=",
        CompoundAssignOp::Shl => "<<=",
        CompoundAssignOp::Shr => ">>=",
    }
}

/// Returns `true` for non-ASCII Unicode scalars that should be emitted raw
/// (readable, unambiguous in source), following the rustfmt/gofmt convention.
///
/// The escape-vs-preserve decision is derived from the authoritative Unicode
/// `General_Category` so the predicate stays correct as new codepoints are
/// assigned and avoids the drift-prone hand-maintained range list it replaces.
///
/// Escapes (returns `false`) when the character belongs to any of:
/// - **Cc** (Control): U+0080–U+009F C1 controls and the ASCII controls
///   (the caller already gates `is_control()` before reaching here, but
///   `finl_unicode::is_control()` is the normative source for the Cc set).
/// - **Cf** (Format): soft hyphen, zero-width spaces, all `BiDi` controls
///   (U+202A–U+202E, U+2066–U+2069), deprecated format/shaping controls
///   (U+206A–U+206F), Mongolian vowel separator (U+180E), word joiners,
///   interlinear annotations, BOM, tag block — the Trojan-Source/confusable
///   class.
/// - **Co** (Private Use): U+E000–U+F8FF BMP PUA; supplementary PUA planes.
/// - **Cn** (Unassigned): no defined rendering — fail-closed.
/// - **Zl** (Line Separator): U+2028.
/// - **Zp** (Paragraph Separator): U+2029.
///
/// Also escapes (returns `false`) scalars that `General_Category` alone does
/// not catch but which still render as nothing or as a blank in source:
/// - **`Default_Ignorable_Code_Point`**: variation selectors (U+FE00–FE0F,
///   U+E0100–E01EF), the combining grapheme joiner (U+034F), Hangul fillers
///   (U+115F–1160), the tag block (U+E0000–E0FFF), and the rest of the
///   property. Many of these have a *readable* `General_Category` (Mn/Lo/So)
///   yet emit nothing, so a category-only predicate leaks them raw.
/// - **Blank-looking scalars**: BRAILLE PATTERN BLANK (U+2800) and the Hangul
///   fillers, which occupy width but show nothing — a confusable/space-spoof
///   vector.
///
/// Preserves (returns `true`) everything else: letters (L*), marks (M*),
/// numbers (N*), punctuation (P*), symbols (S*), and space separators (Zs) —
/// including accented letters (`é`), CJK (`世`), arrows (`→`), em dashes
/// (`—`), and similar readable Unicode.
///
/// Note: Cs (Surrogate) codepoints are not valid Rust `char` values and
/// therefore never reach this function.
#[must_use]
pub fn is_printable_non_ascii(c: char) -> bool {
    debug_assert!(!c.is_ascii(), "only call for non-ASCII chars");

    // Escape the C categories that are invisible, confusable, or unrendered.
    if c.is_control() // Cc — C1 controls (U+0080–U+009F) and ASCII controls
        || c.is_format() // Cf — all Format characters (BiDi, soft-hyphen, ZWJ, shaping, tags, …)
        || c.is_private_use() // Co — Private Use Areas
        || c.is_unassigned() // Cn — no assigned rendering, fail-closed
        || c.is_separator_line() // Zl — U+2028
        || c.is_separator_paragraph() // Zp — U+2029
        || is_default_ignorable(c) // renders as nothing despite a readable category
        || is_blank_looking(c)
    // occupies width but shows nothing (Braille blank, Hangul fillers)
    {
        return false;
    }

    true
}

/// Unicode `Default_Ignorable_Code_Point` property (from
/// `DerivedCoreProperties.txt`).  `finl_unicode` 1.5 exposes only
/// `General_Category`, so this property is encoded explicitly.  These scalars
/// are rendered as nothing by conforming renderers; several (e.g. U+FE0F
/// VARIATION SELECTOR-16, U+034F COMBINING GRAPHEME JOINER) sit in *readable*
/// categories (Mn/Lo/So) and so escape the `General_Category` gate, yet still
/// emit raw and act as confusable/Trojan-Source vectors.  Escaping them keeps
/// the formatted source visually faithful.
fn is_default_ignorable(c: char) -> bool {
    matches!(c as u32,
        0x00AD                              // SOFT HYPHEN
        | 0x034F                            // COMBINING GRAPHEME JOINER
        | 0x061C                            // ARABIC LETTER MARK
        | 0x115F..=0x1160                   // HANGUL CHOSEONG/JUNGSEONG FILLER
        | 0x17B4..=0x17B5                   // KHMER VOWEL INHERENT AQ/AA
        | 0x180B..=0x180F                   // MONGOLIAN FVS1-4 + VOWEL SEPARATOR
        | 0x200B..=0x200F                   // ZERO WIDTH SPACE … RLM
        | 0x202A..=0x202E                   // BiDi embedding/override controls
        | 0x2060..=0x206F                   // WORD JOINER … deprecated format/shaping
        | 0x3164                            // HANGUL FILLER
        | 0xFE00..=0xFE0F                   // VARIATION SELECTOR-1 … -16
        | 0xFEFF                            // ZERO WIDTH NO-BREAK SPACE / BOM
        | 0xFFA0                            // HALFWIDTH HANGUL FILLER
        | 0xFFF0..=0xFFF8                   // unassigned specials (ignorable)
        | 0x1BCA0..=0x1BCA3                 // SHORTHAND FORMAT CONTROLS
        | 0x1D173..=0x1D17A                 // MUSICAL SYMBOL BEGIN/END controls
        | 0xE0000..=0xE0FFF                 // TAGS + VARIATION SELECTORS SUPPLEMENT
    )
}

/// Scalars that occupy advance width but render as a blank box of nothing and
/// are **not** already caught by `is_default_ignorable`.  The Hangul fillers
/// (U+115F/U+1160/U+3164/U+FFA0) are blank-looking too but carry the
/// `Default_Ignorable` property, so they are handled there; the only addition
/// here is the Braille blank, whose `General_Category` is the readable `So`.
fn is_blank_looking(c: char) -> bool {
    c == '\u{2800}' // BRAILLE PATTERN BLANK
}

/// Escape a single character for use inside a double-quoted string or
/// f-string literal part.
///
/// Covers the full escape set the parser resolves:
///   `\n \t \r \\ \" \0 \xNN \u{...}`
///
/// • Named escapes for the six ASCII control chars the parser recognizes by
///   name (`\n`, `\t`, `\r`, `\\`, `\"`, `\0`).
/// • `\xNN` (two lowercase hex digits) for any other non-printable ASCII byte
///   (code point < 0x20 or == 0x7F).
/// • Printable ASCII and readable non-ASCII Unicode pass through verbatim.
///   "Readable" means: NOT a control character, NOT a Format/Separator
///   Unicode category, NOT a private-use codepoint — per `is_printable_non_ascii`.
/// • `\u{HHHH}` (uppercase hex, no leading zeros beyond the minimum) for
///   invisible/confusable non-ASCII (zero-width spaces, `BiDi` overrides, C1
///   controls, etc.).
///
/// This follows the rustfmt/gofmt convention: preserve readable Unicode
/// (`é`, `→`, `世`, `—`) verbatim; escape only what is genuinely invisible
/// or confusable in source text.
///
/// `fstring_braces`: when `true`, also escape `{` and `}` as `\{` / `\}` so
/// they survive round-trip inside an f-string interpolation boundary.
fn escape_str_char(c: char, out: &mut String, fstring_braces: bool) {
    match c {
        '\\' => out.push_str("\\\\"),
        '"' => out.push_str("\\\""),
        '\n' => out.push_str("\\n"),
        '\t' => out.push_str("\\t"),
        '\r' => out.push_str("\\r"),
        '\0' => out.push_str("\\0"),
        '{' if fstring_braces => out.push_str("\\{"),
        '}' if fstring_braces => out.push_str("\\}"),
        c if c.is_ascii() => {
            let b = c as u8;
            if b < 0x20 || b == 0x7f {
                // Non-printable ASCII not covered by a named escape above.
                let _ = write!(out, "\\x{b:02x}");
            } else {
                out.push(c);
            }
        }
        c if c.is_control() => {
            // Non-ASCII control chars (C1 range U+0080–U+009F, NEL U+0085).
            let cp = c as u32;
            let _ = write!(out, "\\u{{{cp:X}}}");
        }
        c if is_printable_non_ascii(c) => {
            // Readable non-ASCII: preserve verbatim (é, →, 世, —, …).
            out.push(c);
        }
        c => {
            // Invisible or confusable non-ASCII (zero-width, BiDi, private-use, …).
            let cp = c as u32;
            let _ = write!(out, "\\u{{{cp:X}}}");
        }
    }
}

/// `s` as a Hew string literal, quoted and escaped the way `hew fmt` writes
/// it. Code that generates Hew source should spell strings with this rather
/// than another language's quoting, whose escapes Hew does not share.
#[must_use]
pub fn string_literal(s: &str) -> String {
    format!("\"{}\"", escape_string(s))
}

fn escape_string(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 4);
    for c in s.chars() {
        escape_str_char(c, &mut out, false);
    }
    out
}

/// Escape the literal-text parts of an f-string (`f"…"`).
///
/// The lexer has already resolved all escape sequences to their byte values
/// (e.g. `\n` → a real newline) before storing them in `StringPart::Literal`.
/// The formatter must re-escape those bytes so that re-parsing yields the
/// same value.  An f-string literal part has the same escape set as a plain
/// string *plus* `{` and `}`, which delimit interpolation holes and must be
/// written as `\{` / `\}` to survive round-trip.
fn escape_fstring_literal(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 4);
    for c in s.chars() {
        escape_str_char(c, &mut out, true);
    }
    out
}

/// Escape a regex literal pattern (`re"…"`) for re-emission.
///
/// Regex backslash sequences (`\s`, `\d`, `\u{…}`, …) are passed through
/// verbatim because the pattern reaches the engine unchanged save for the
/// delimiter escape `\"` — see `normalize_regex_literal`. A raw invisible or
/// confusable scalar that appears literally in the pattern is rewritten to a
/// `\u{…}` regex escape: the `regex` engine treats `\u{202E}` as the U+202E
/// codepoint, so the match semantics are identical while the source stays
/// visually faithful. This routes regex literals through the same
/// invisible/confusable policy as string, f-string, byte-string, and char
/// literals, closing the bypass where a raw RLO inside `re"…"` would be emitted
/// verbatim.
fn escape_regex_pattern(pattern: &str) -> String {
    let mut out = String::with_capacity(pattern.len());
    let mut chars = pattern.chars();
    while let Some(c) = chars.next() {
        if c == '\\' {
            // Preserve the regex escape (both chars) verbatim.
            out.push('\\');
            if let Some(next) = chars.next() {
                out.push(next);
            } else {
                out.push('\\');
            }
        } else if c == '"' {
            out.push_str("\\\"");
        } else if c.is_ascii() {
            out.push(c);
        } else if c.is_control() || !is_printable_non_ascii(c) {
            // Non-ASCII control or invisible/confusable scalar: emit a \u{…}
            // regex escape, which the engine maps to the same codepoint.
            let cp = c as u32;
            let _ = write!(out, "\\u{{{cp:X}}}");
        } else {
            // Readable non-ASCII (é, →, 世, …): preserve verbatim.
            out.push(c);
        }
    }
    out
}

fn escape_byte_string(data: &[u8]) -> String {
    if let Ok(s) = std::str::from_utf8(data) {
        return escape_string(s);
    }

    let mut out = String::with_capacity(data.len());
    for &b in data {
        match b {
            b'\\' => out.push_str("\\\\"),
            b'"' => out.push_str("\\\""),
            b'\n' => out.push_str("\\n"),
            b'\t' => out.push_str("\\t"),
            b'\r' => out.push_str("\\r"),
            b'\0' => out.push_str("\\0"),
            b' '..=b'!' | b'#'..=b'[' | b']'..=b'~' => out.push(b as char),
            _ => {
                let _ = write!(out, "\\x{b:02x}");
            }
        }
    }
    out
}

/// Escape a single character for use inside a single-quoted char literal
/// (`'…'`).
///
/// Shares the invisible/confusable escape policy with [`escape_str_char`]: the
/// only differences are that `'` (not `"`) is the delimiter that must be
/// backslash-escaped, and `{`/`}` need no escaping (a char literal has no
/// interpolation). Routing char literals through the same policy closes the
/// bypass where a raw U+202E (RLO) or U+FE0F (VS-16) char literal would
/// otherwise be emitted verbatim.
fn escape_char_literal(c: char, out: &mut String) {
    match c {
        '\\' => out.push_str("\\\\"),
        '\'' => out.push_str("\\'"),
        '\n' => out.push_str("\\n"),
        '\t' => out.push_str("\\t"),
        '\r' => out.push_str("\\r"),
        '\0' => out.push_str("\\0"),
        c if c.is_ascii() => {
            let b = c as u8;
            if b < 0x20 || b == 0x7f {
                let _ = write!(out, "\\x{b:02x}");
            } else {
                out.push(c);
            }
        }
        c if c.is_control() => {
            // Non-ASCII control chars (C1 range U+0080–U+009F, NEL U+0085).
            let cp = c as u32;
            let _ = write!(out, "\\u{{{cp:X}}}");
        }
        c if is_printable_non_ascii(c) => {
            // Readable non-ASCII: preserve verbatim (é, →, 世, —, …).
            out.push(c);
        }
        c => {
            // Invisible or confusable non-ASCII (zero-width, BiDi, variation
            // selectors, Default_Ignorable, …).
            let cp = c as u32;
            let _ = write!(out, "\\u{{{cp:X}}}");
        }
    }
}

// ---------------------------------------------------------------------------
// Comment extraction
// ---------------------------------------------------------------------------

/// One member of a machine body, in the order the source declares it.
enum MachineMember<'a> {
    Events,
    Emits,
    State(&'a MachineState),
    Composite(&'a crate::ast::CompositeGroup),
    Transition(&'a MachineTransition),
    Default,
}

/// One member of an actor body, in the order the source declares it.
enum ActorMember<'a> {
    Field(&'a FieldDecl),
    Mailbox,
    Init(&'a ActorInit),
    Receive(&'a ReceiveFnDecl),
    Method(&'a FnDecl),
}

/// First source byte of a declaration whose keyword starts at `keyword`,
/// counting any attributes written before it.
fn member_start(attributes: &[Attribute], keyword: usize) -> usize {
    attributes
        .iter()
        .map(|a| a.span.start)
        .chain(std::iter::once(keyword))
        .min()
        .unwrap_or(keyword)
}

#[derive(Debug, Clone)]
pub struct Comment {
    pub text: String,
    pub span: Range<usize>,
}

/// The comments of `source` with their byte positions, taken from the
/// lexer: the trivia between its tokens, plus doc-comment tokens when
/// `include_doc_comments` is set. Strings, raw strings, characters and
/// f-string interpolations can therefore never be mistaken for comments.
#[must_use]
pub fn extract_comments(source: &str, include_doc_comments: bool) -> Vec<Comment> {
    let tokens = lex_source(source);
    extract_comments_from_tokens(source, &tokens, include_doc_comments)
}

pub(crate) fn extract_comments_from_tokens(
    source: &str,
    tokens: &[(hew_lexer::Token<'_>, Range<usize>)],
    include_doc_comments: bool,
) -> Vec<Comment> {
    let mut comments = Vec::new();
    let mut gap_start = 0;
    for (token, span) in tokens {
        trivia_comments(source, gap_start, span.start, &mut comments);
        if include_doc_comments && is_doc_comment(token) {
            let text = source[span.start..span.end].trim_end_matches('\r');
            comments.push(Comment {
                text: text.to_string(),
                span: span.start..span.start + text.len(),
            });
        }
        gap_start = span.end;
    }
    trivia_comments(source, gap_start, source.len(), &mut comments);
    comments
}

/// The comments in `source[start..end]`, a gap the lexer skipped, which
/// holds only whitespace and comments.
fn trivia_comments(source: &str, start: usize, end: usize, out: &mut Vec<Comment>) {
    let gap = &source.as_bytes()[..end];
    let mut i = start;
    while i < end {
        if gap[i..].starts_with(b"//") {
            let len = gap[i..].iter().position(|&b| b == b'\n').unwrap_or(end - i);
            let text = source[i..i + len].trim_end_matches('\r');
            out.push(Comment {
                text: text.to_string(),
                span: i..i + text.len(),
            });
            i += len;
        } else if gap[i..].starts_with(b"/*") {
            let comment_start = i;
            let mut depth = 0usize;
            while i < end {
                if gap[i..].starts_with(b"/*") {
                    depth += 1;
                    i += 2;
                } else if gap[i..].starts_with(b"*/") {
                    depth -= 1;
                    i += 2;
                    if depth == 0 {
                        break;
                    }
                } else {
                    i += 1;
                }
            }
            out.push(Comment {
                text: source[comment_start..i].to_string(),
                span: comment_start..i,
            });
        } else {
            i += 1;
        }
    }
}

fn is_trailing_comment(source: &str, comment_start: usize) -> bool {
    let bytes = source.as_bytes();
    let mut i = comment_start;
    while i > 0 && bytes[i - 1] != b'\n' {
        i -= 1;
    }
    // A leading byte-order mark is not code; the formatted file drops it.
    source[i..comment_start]
        .chars()
        .any(|c| !(c.is_whitespace() || (i == 0 && c == '\u{FEFF}')))
}

/// Source column (0-based) of `pos` within its line. Used by the block-end
/// comment dedent heuristic to decide whether a comment is at outer or inner
/// indent — a comment at or before the closing `}`'s column documents the
/// next branch in an if/else-if chain (or similar) and must be re-emitted at
/// outer indent so the chain idiom round-trips.
fn source_column(source: &str, pos: usize) -> usize {
    let bytes = source.as_bytes();
    let end = pos.min(bytes.len());
    let mut i = end;
    while i > 0 && bytes[i - 1] != b'\n' {
        i -= 1;
    }
    end - i
}

/// The operand an expression's source begins with: the receiver of a postfix
/// chain or the left side of an operator, followed while it starts where the
/// whole expression does.
fn leftmost_operand(mut expr: &Spanned<Expr>) -> &Spanned<Expr> {
    loop {
        let inner: &Spanned<Expr> = match &expr.0 {
            Expr::FieldAccess { object, .. } | Expr::Index { object, .. } => object,
            Expr::MethodCall { receiver, .. } | Expr::OptionalChain { receiver, .. } => receiver,
            Expr::Call { function, .. } => function,
            Expr::Binary { first, .. } => first,
            Expr::Coalesce { left, .. } => left,
            Expr::Cast { expr: inner, .. } | Expr::PostfixTry(inner) => inner,
            Expr::Await(inner) => inner,
            Expr::Is { lhs, .. } => lhs,
            Expr::Range {
                start: Some(start), ..
            } => start,
            _ => return expr,
        };
        if inner.1.start != expr.1.start {
            return expr;
        }
        expr = inner;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parse;

    #[test]
    fn callable_qualifiers_keep_their_written_order() {
        for qualifiers in ["nowait, send", "send, nowait", "send, clone, suspends"] {
            let input = format!("fn use_it(f: fn[{qualifiers}]() -> bool) {{}}\n");
            let parsed = parse(&input);
            assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
            assert_eq!(format_checked(&input, &parsed.program).unwrap(), input);
        }
    }

    /// A final `match` or `if` followed by `;` is a discarded statement,
    /// not the block's value; formatting keeps the `;` that says so.
    #[test]
    fn a_final_block_statement_keeps_its_discarding_semicolon() {
        // The trailing `;` draws an "unnecessary semicolon" warning, so this
        // formats past warnings rather than through `roundtrip_source`.
        let format = |source: &str| format_source(source, &parse(source).program);
        let source =
            "fn main() { let p = 1; match p { 1 => println(\"a\"), _ => println(\"b\"), }; }\n";
        let formatted = format(source);
        assert_eq!(
            formatted,
            concat!(
                "fn main() {\n",
                "    let p = 1;\n",
                "    match p {\n",
                "        1 => println(\"a\"),\n",
                "        _ => println(\"b\"),\n",
                "    };\n",
                "}\n"
            )
        );
        assert_eq!(format(&formatted), formatted);
        let tail_if = "fn pick(c: bool) {\n    if c {\n        println(1)\n    } else {\n        println(2)\n    };\n}\n";
        assert_eq!(format(tail_if), tail_if);
    }

    fn roundtrip(src: &str) -> String {
        let result = parse(src);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        format_program(&result.program)
    }

    #[test]
    fn blocking_on_keeps_the_interrupt_label() {
        let source = r#"extern "C" { #[blocking_on(c,interrupt :wake)] fn query(c: Conn); }"#;
        let parsed = parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        for output in [
            roundtrip(source),
            super::format_source(source, &parsed.program),
        ] {
            assert!(
                output.contains("#[blocking_on(c, interrupt: wake)]"),
                "{output}"
            );
            assert_eq!(roundtrip(&output), output);
        }
    }

    #[test]
    fn runtime_attribute_values_survive_formatting() {
        let source = r#"
            impl TlsStream {
                #[runtime(family = TlsAttachLocal, symbol = hew_tls_attach_native,
                    lowering = actor_ingress, target = native,
                    classification = "non-declarable-stdlib", receiver = opaque,
                    data = on_data, close = on_close)]
                fn attach() {}
            }
        "#;
        let parsed = parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let formatted = format_program(&parsed.program);
        let reparsed = parse(&formatted);
        assert!(
            reparsed.errors.is_empty(),
            "{:?}\n{formatted}",
            reparsed.errors
        );
        let Item::Impl(before) = &parsed.program.items[0].0 else {
            panic!("expected original implementation");
        };
        let Item::Impl(after) = &reparsed.program.items[0].0 else {
            panic!("expected formatted implementation");
        };
        assert_eq!(
            before.methods[0].attributes[0].args,
            after.methods[0].attributes[0].args
        );
        assert_eq!(format_program(&reparsed.program), formatted);
    }

    #[test]
    fn simple_function() {
        let src = "fn main() -> i32 {\n    0\n}\n";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn qualified_trait_arguments_round_trip_in_types_and_expressions() {
        let source =
            "fn project(x: <T as Tagged<Option<i64>>>.Item) { <T as Tagged<i64>>.Item {}; }\n";
        let parsed = parse(source);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let formatted = format_checked(source, &parsed.program)
            .expect("qualified projection should format faithfully");
        assert!(
            formatted.contains("<T as Tagged<Option<i64>>>.Item"),
            "{formatted}"
        );
        assert!(
            formatted.contains("<T as Tagged<i64>>.Item {}"),
            "{formatted}"
        );
    }

    #[test]
    fn unit_machine_emit_uses_bare_spelling() {
        let source = "machine M { events { Go; } emits { Ready; } state Idle; on Go: Idle => Idle { emit Ready; Idle } }\n";
        let parsed = parse(source);
        assert!(parsed.errors.is_empty(), "errors: {:?}", parsed.errors);
        let formatted = format_checked(source, &parsed.program)
            .expect("unit emit spelling should format faithfully");
        assert!(formatted.contains("emit Ready;"), "formatted:\n{formatted}");
        assert!(format_program(&parsed.program).contains("emit Ready;"));
        let reparsed = parse(&formatted);
        assert!(
            reparsed.errors.is_empty(),
            "errors: {:?}\n{formatted}",
            reparsed.errors
        );
        assert_eq!(format_source(&formatted, &reparsed.program), formatted);
    }

    #[test]
    fn comments_after_macro_items_stay_before_the_next_item() {
        for (source, expected) in [
            (
                "macro twice { ($value:expr) => expr { $value + $value } }\n\n// Entry point.\nfn main() { println(twice!(2)); }\n",
                "// Entry point.\nfn main",
            ),
            (
                "macro twice { ($value:expr) => expr { $value + $value } }\n\n// Second macro.\nmacro thrice { ($value:expr) => expr { $value + $value + $value } }\n",
                "// Second macro.\nmacro thrice",
            ),
            (
                "macro twice { ($value:expr) => expr { $value + $value } }\n\n/// Doc comment.\nfn main() { println(twice!(2)); }\n",
                "/// Doc comment.\nfn main",
            ),
        ] {
            let parsed = parse(source);
            assert!(parsed.errors.is_empty(), "errors: {:?}", parsed.errors);
            let formatted = format_source(source, &parsed.program);
            assert!(formatted.contains(expected), "comment was absorbed or moved:\n{formatted}");
            let reparsed = parse(&formatted);
            assert!(reparsed.errors.is_empty(), "errors: {:?}\n{formatted}", reparsed.errors);
            assert_eq!(format_source(&formatted, &reparsed.program), formatted);
        }
    }

    #[test]
    fn doc_comment_before_impl_block_is_preserved() {
        // Regression test for #3238: the formatter's item model attached
        // `doc_comment` to every other item kind (fn/struct/enum/trait) but
        // not to `impl`, so a `///` comment immediately preceding an `impl`
        // block was collected by the parser and then dropped on the floor.
        let src = "\
enum Foo {
    A;
}

/// Doc comment for Foo Display.
impl Display for Foo {
    fn fmt(f: Foo) -> string {
        match f {
            .A => \"a\",
        }
    }
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn fibonacci() {
        let src = "\
fn fibonacci(n: i32) -> i32 {
    if n <= 1 { n } else { fibonacci(n - 1) + fibonacci(n - 2) }
}

fn main() -> i32 {
    let result = fibonacci(10);
    println(result);
    0
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn actor_declaration() {
        let src = "\
actor Counter {
    let count: i32;

    receive fn increment() {
        self.count = self.count + 1;
    }

    receive fn get_count() -> i32 {
        self.count
    }
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn enum_declaration() {
        let src = "\
enum Colour {
    Red;
    Green;
    Blue;
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn extern_block() {
        let src = "\
extern \"C\" {
    fn puts(s: string) -> i32;
    fn exit(code: i32);
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn extern_rt_block_roundtrip() {
        let src = "\
extern \"rt\" {
    fn println(s: string);
    fn print(s: string);
    fn assert(cond: bool);
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn pub_type_alias_roundtrip() {
        // `format_type_alias` emits `write_visibility` before `type`; a `pub`
        // top-level alias must survive format -> reparse rather than
        // silently losing its visibility modifier.
        let src = "\
pub type Label = string;

fn main() {
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn pub_supervisor_roundtrip() {
        // `format_supervisor` must emit the visibility modifier: a file import
        // publishes only `pub` declarations, so dropping it here turns a
        // formatted supervisor invisible to its importer.
        let src = "\
pub actor Worker {
    let id: i64;

    receive fn identify() -> i64 {
        id
    }
}

pub supervisor Inner {
    strategy: one_for_one;

    child worker: Worker { id: 23 } restart: temporary;
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn parameterized_type_alias_roundtrip() {
        // `format_type_alias` calls `format_opt_type_params` between the
        // alias name and `=`; a generic alias's type-parameter list must
        // round-trip through format -> reparse.
        let src = "\
type Pair<T> = (T, T);

fn main() {
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn preserves_consume_modifier_on_extern_param() {
        // `consume` pins by-move ownership on an affine boundary parameter;
        // the formatter must emit it so the surface ownership disposition
        // survives a format → reparse round-trip. Regression: the modifier
        // was silently dropped, turning a boundary `consume` into an
        // inferred borrow and breaking the corpus round-trip (RAII-2 #1295).
        let src = "\
extern \"C\" {
    fn sink(consume c: Conn) -> i32;
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn preserves_consume_before_var_param_order() {
        // Surface grammar is `consume var name: T` — `consume` precedes
        // `var`. The formatter must reproduce that order so the reparse
        // recovers both the move disposition and the mutable binding.
        let src = "\
fn drain(consume var c: Conn) -> i32 {
    0
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn preserves_trait_consuming_self_and_consume_param() {
        let src = "\
trait Fluent {
    fn with_child(consume self, consume child: Child) -> Self;
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    fn roundtrip_source(src: &str) -> String {
        let result = parse(src);
        assert!(
            result.errors.is_empty(),
            "parse errors: {:?}",
            result.errors
        );
        format_source(src, &result.program)
    }

    #[test]
    fn short_conditional_values_stay_compact_and_roundtrip() {
        let source = "fn sign(x: i64) -> i64 {\n    if x < 0 {\n        -1\n    } else {\n        1\n    }\n}\n";
        let formatted = roundtrip_source(source);
        assert_eq!(
            formatted,
            "fn sign(x: i64) -> i64 {\n    if x < 0 { -1 } else { 1 }\n}\n"
        );
        assert_eq!(roundtrip_source(&formatted), formatted);
        let parsed = parse(source);
        assert!(format_checked(source, &parsed.program).is_ok());
    }

    #[test]
    fn conditional_comments_and_statement_blocks_keep_their_layout() {
        for source in [
            "fn choose(x: bool) -> i64 {\n    if x {\n        // selected\n        1\n    } else {\n        2\n    }\n}\n",
            "fn choose(x: bool) -> i64 {\n    if x {\n        1\n    } // reason\n    else {\n        2\n    }\n}\n",
            "fn choose(x: bool) -> i64 {\n    if x {\n        println(1);\n        1\n    } else {\n        2\n    }\n}\n",
        ] {
            let parsed = parse(source);
            let formatted = format_checked(source, &parsed.program).expect("preserve source behaviour and comments");
            assert!(formatted.contains("if x {\n"), "{formatted}");
            assert_eq!(roundtrip_source(&formatted), formatted);
        }
    }

    #[test]
    fn short_fails_form_round_trips() {
        let short =
            "fn load(path: string) fails LoadError {\n    return error LoadError.Missing;\n}\n";
        assert_eq!(roundtrip_source(short), short);

        // A success type other than unit keeps its arrow.
        let valued = "fn load(path: string) -> string fails LoadError {\n    path\n}\n";
        assert_eq!(roundtrip_source(valued), valued);
    }

    #[test]
    fn fn_types_spell_the_failure_edge_like_declarations() {
        for source in [
            "fn apply(f: fn(i64) -> i64 fails string, x: i64) -> i64 fails string {\n    f(x)?\n}\n",
            "fn run(step: fn() fails string) fails string {\n    step()?\n}\n",
            // A callable success type groups, or the clause would be its own.
            "fn make() -> (fn(i64) -> i64) fails string {\n    return error \"none\";\n}\n",
            "fn make() -> fn(i64) -> i64 fails string {\n    |x| x\n}\n",
        ] {
            assert_eq!(roundtrip_source(source), source);
        }
    }

    #[test]
    fn full_range_and_negative_literals_round_trip_in_every_radix() {
        // The `i128` carrier renders negatives as their two's-complement form
        // under `{:X}`, so radix output prints an explicit sign and magnitude.
        // Each spelling must survive format-and-reparse unchanged.
        for source in [
            "fn main() {\n    let a: u64 = 18446744073709551615;\n}\n",
            "fn main() {\n    let a: u64 = 0xFFFFFFFFFFFFFFFF;\n}\n",
            "fn main() {\n    let a: u64 = 0o1777777777777777777777;\n}\n",
            "fn main() {\n    let a: u8 = 0b11111111;\n}\n",
            "fn main() {\n    let a: i64 = -9223372036854775808;\n}\n",
            "fn main() {\n    match x {\n        -0x10 => 0,\n        _ => 1,\n    }\n}\n",
        ] {
            let once = roundtrip_source(source);
            assert_eq!(once, source, "first format changed the source");
            assert_eq!(
                roundtrip_source(&once),
                once,
                "format is not idempotent for {source:?}"
            );
        }
    }

    #[test]
    fn preserves_leading_comment() {
        let src = "\
// A greeting function
fn greet() {
    println(\"hello\");
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn preserves_trailing_comment() {
        let src = "\
fn main() -> i32 {
    let x = 5; // init value
    println(x);
    0
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn preserves_comment_between_items() {
        let src = "\
fn foo() -> i32 {
    1
}

// Bar does something else
fn bar() -> i32 {
    2
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn preserves_comment_inside_block() {
        let src = "\
fn main() -> i32 {
    // compute result
    let x = 5;
    0
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn hex_literal_preserved() {
        let src = "fn main() {\n    let x = 0xFF;\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn binary_literal_preserved() {
        let src = "fn main() {\n    let x = 0b1010;\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn octal_literal_preserved() {
        let src = "fn main() {\n    let x = 0o77;\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn await_prefix_syntax() {
        // `await` expressions round-trip independently of the function modifier.
        let src = "fn main() {\n    let x = await foo();\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn async_gen_fn_roundtrip() {
        let src = "gen fn stream() -> i32 {\n    yield 1;\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn pub_const_preserved() {
        let src = "pub const MAX: i32 = 100;\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn named_call_args_preserved() {
        let src = "\
fn main() {
    foo(name: 42, value: 10);
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn operator_precedence_parens() {
        // Lower-precedence operand on the right of higher-precedence op needs parens
        let src = "fn main() {\n    let x = a * (b + c);\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn optional_recovery_preserves_grouping_under_unary_and_binary_operators() {
        for source in [
            "fn main() {\n    let value = (a ?? b) ?? c;\n}\n",
            "fn main() {\n    let value = a ?? b ?? c;\n}\n",
            "fn main() {\n    let value = -(a ?? b);\n}\n",
            "fn main() {\n    let value = (a ?? b) + c;\n}\n",
        ] {
            assert_eq!(roundtrip(source), source);
        }
    }

    #[test]
    fn identity_preserves_operator_grouping() {
        for expression in [
            "!(left is right)",
            "(left is right) + offset",
            "left is (middle is right)",
            "left is (a && b)",
            "(a == b) & mask",
            "a || (b..c)",
        ] {
            let source = format!("fn main() {{\n    let value = {expression};\n}}\n");
            assert_eq!(roundtrip(&source), source);
        }
    }

    #[test]
    fn operator_same_precedence_right_assoc() {
        // a - (b - c) must keep parens (same precedence, right operand)
        let src = "fn main() {\n    let x = a - (b - c);\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn enum_all_variants_terminate() {
        let src = "\
enum Colour {
    Red;
    Green;
    Blue;
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn wire_enum_roundtrips() {
        let src = "\
#[wire]
enum Status {
    Pending @0;
    Active @1;
    Completed @2;
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn wire_enum_with_serial_case_roundtrips() {
        let src = "\
#[serial(case = \"camelCase\")]
#[wire]
enum Status {
    PendingReview @0;
    ActiveNow @1;
    Completed @2;
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn wire_type_serial_key_roundtrips() {
        let src = "\
#[wire]
type Msg {
    #[serial(key = \"addedName\")]
    added: String @2 repeated;
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn wire_type_roundtrips_byte_stably() {
        let src = "\
#[wire]
type Msg {
    id: i64 @1;
    name: Option<String> @2 optional;
    tags: Vec<String> @3 repeated;
    reserved @4;
}
";
        let formatted = roundtrip(src);
        assert!(
            !formatted.contains("struct"),
            "formatted wire type should not contain struct: {formatted}"
        );
        assert_eq!(formatted, src);
        assert_eq!(roundtrip(&formatted), formatted);
    }

    #[test]
    fn enum_inline_comments_preserved() {
        let src = "\
pub enum IoError {
    // The target path does not exist.
    NotFound(int);
    // The process lacks permission for the operation.
    PermissionDenied(int);
    Other(int); // catch-all
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn struct_field_comments_preserved() {
        let src = "\
type Config {
    // The server port to bind on.
    port: int;
    host: string; // hostname or IP
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn match_arm_comments_preserved() {
        let src = "\
fn classify(e: IoError) -> string {
    match e {
        // file not found
        IoError.NotFound(_) => \"missing\",
        IoError.PermissionDenied(_) => \"denied\", // access error
        _ => \"other\",
    }
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn match_arm_trailing_on_last_arm() {
        let src = "\
fn classify(e: IoError) -> string {
    match e {
        IoError.NotFound(_) => \"missing\",
        _ => \"error\", // catch-all trailing
    }
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn drops_optional_block_arm_commas_in_nested_match_and_select() {
        let source = "\
fn score() -> i64 {
    select {
        reply from fetch() => {
            match reply {
                .Some(value) => {
                    value
                }, // delivered value
                .None => 0,
            }
        },
        after 1s => {
            -1
        },
    }
}
";
        let expected = source
            .replace("}, // delivered value", "} // delivered value")
            .replace("        },\n", "        }\n");
        let formatted = roundtrip_source(source);
        assert_eq!(formatted, expected);
        assert_eq!(roundtrip_source(&formatted), formatted);
    }

    #[test]
    fn match_expr_arm_comments_preserved() {
        let src = "\
fn main() -> string {
    let msg = match get_error() {
        // success path
        IoError.NotFound(_) => \"not found\",
        _ => \"error\",
    };
    msg
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn short_handler_block_stays_on_one_line() {
        let src = "\
fn f(r: Result<i64, string>) -> i64 {
    let a = r handle _ { 0 };
    let b = r handle problem { problem.len() };
    a + b
}
";
        assert_eq!(roundtrip_source(src), src);
        let expanded = "\
fn f(r: Result<i64, string>) -> i64 {
    r handle _ {
        0
    }
}
";
        let collapsed = "\
fn f(r: Result<i64, string>) -> i64 {
    r handle _ { 0 }
}
";
        assert_eq!(roundtrip_source(expanded), collapsed);
    }

    #[test]
    fn handler_block_inline_decision_is_stable_at_the_length_limit() {
        // The limit applies to the printed form, so source spacing that the
        // formatter rewrites cannot flip the decision on a second pass.
        let tight = "\
fn f(r: Result<i64, string>) -> string {
    r handle _ { concat_words(first_word,second_word_xyz) }
}
";
        let once = roundtrip_source(tight);
        assert_eq!(roundtrip_source(&once), once);
        let spaced = "\
fn f(r: Result<i64, string>) -> string {
    r handle _ { concat_words(first_word, second_word_xyz) }
}
";
        assert_eq!(roundtrip_source(spaced), once);
    }

    #[test]
    fn multi_statement_handler_block_stays_expanded() {
        let src = "\
fn f(r: Result<i64, string>) -> i64 {
    r handle _ {
        println(\"failed\");
        0
    }
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn handler_block_with_comment_stays_expanded() {
        let src = "\
fn f(r: Result<i64, string>) -> i64 {
    r handle _ {
        // fall back to zero
        0
    }
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn empty_block_collapses_to_single_line() {
        // Regression: multi-line empty blocks (e.g. `.Ok(_) => {\n        },`)
        // shift absolute byte offsets of every later expression and have
        // surfaced cross-module span-collision crashes in codegen. Empty
        // blocks must be rendered as `{}` on one line, matching the rustfmt
        // / gofmt convention.
        let src = "\
fn assert_ok(result: Result<(), int>) {
    match result {
        Ok(_) => {}
        Err(e) => panic(\"op failed\"),
    }
}

fn empty_fn() {}
";
        let expected = "\
fn assert_ok(result: Result<(), int>) {
    match result {
        Ok(_) => {}
        Err(e) => panic(\"op failed\"),
    }
}

fn empty_fn() {}
";
        assert_eq!(roundtrip_source(src), expected);
        // Idempotence on the collapsed form.
        assert_eq!(roundtrip_source(expected), expected);
    }

    #[test]
    fn combined_comments_idempotent() {
        let src = "\
// module-level comment
enum Status {
    // ok variant
    Ok;
    // error variant
    Err(int); // with payload
}

type Cfg {
    // host to connect to
    host: string;
    port: int; // default 8080
}

fn handle(s: Status) -> int {
    match s {
        // success
        Status.Ok => 0,
        // failure
        Status.Err(code) => code,
    }
}
";
        let once = roundtrip_source(src);
        assert_eq!(once, src, "first pass must preserve comments");
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn preserves_comment_above_else_if_branch_header() {
        let src = "\
fn classify(x: int) -> int {
    if x == 0 {
        0
    // documents the next branch
    } else if x == 1 { 1 } else { -1 }
}
";
        let once = roundtrip_source(src);
        let expected = "\
fn classify(x: int) -> int {
    if x == 0 {
        0
    // documents the next branch
    } else if x == 1 {
        1
    } else {
        -1
    }
}
";
        assert_eq!(once, expected, "comment must stay with the next branch");
        assert!(format_checked(src, &parse(src).program).is_ok());
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn preserves_comment_above_else_branch_header() {
        let src = "\
fn classify(x: int) -> int {
    if x == 0 {
        0
    // fallback case
    } else {
        -1
    }
}
";
        let once = roundtrip_source(src);
        assert_eq!(once, src, "first pass must preserve comment");
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn preserves_long_else_if_chain_comments() {
        let src = "\
fn lookup(errno: int) -> int {
    // ENOENT
    if errno == 2 {
        1
    // EACCES
    } else if errno == 13 {
        2
    // EEXIST
    } else if errno == 17 { 3 } else { 0 }
}
";
        let once = roundtrip_source(src);
        let expected = "\
fn lookup(errno: int) -> int {
    // ENOENT
    if errno == 2 {
        1
    // EACCES
    } else if errno == 13 {
        2
    // EEXIST
    } else if errno == 17 {
        3
    } else {
        0
    }
}
";
        assert_eq!(once, expected, "comments must stay with their branches");
        assert!(format_checked(src, &parse(src).program).is_ok());
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn preserves_comment_above_match_arm_block_close() {
        let src = "\
fn handle(x: int) -> int {
    match x {
        0 => {
            1
        // documents next arm
        }
        _ => 2,
    }
}
";
        let once = roundtrip_source(src);
        assert_eq!(once, src, "first pass must preserve comment");
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn preserves_trailing_comment_on_extern_fn() {
        let src = "\
extern \"C\" {
    fn foo(x: i32) -> i32; // returns the value untouched
    fn bar(y: i32);
}
";
        let once = roundtrip_source(src);
        assert_eq!(once, src, "first pass must preserve trailing comment");
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn preserves_trailing_comment_on_last_extern_fn() {
        let src = "\
extern \"C\" {
    fn foo(x: i32) -> i32;
    fn bar(y: i32) -> i32; // last fn trailing comment
}
";
        let once = roundtrip_source(src);
        assert_eq!(
            once, src,
            "first pass must preserve trailing comment on last fn"
        );
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn preserves_leading_comment_above_extern_fn() {
        let src = "\
extern \"C\" {
    fn first(x: i32) -> i32;
    // groups the read variants
    fn read_u8(buf: i32) -> i32;
    fn read_u16(buf: i32) -> i32;
}
";
        let once = roundtrip_source(src);
        assert_eq!(once, src, "first pass must preserve leading comment");
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn preserves_internal_abi_marker_on_extern_fn() {
        let src = "\
extern \"C\" {
    fn hew_stream_last_error() -> string;
    fn hew_stream_last_errno() -> i32; // INTERNAL-ABI: OS errno from thread-local; 0 when none recorded
}
";
        let once = roundtrip_source(src);
        assert_eq!(
            once, src,
            "INTERNAL-ABI marker must remain on the fn it documents"
        );
        let twice = roundtrip_source(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    #[test]
    fn scope_block_roundtrips() {
        let src = "\
fn main() {
    scope {
        1
    };
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn fork_child_forms_roundtrip() {
        let src = "\
fn main() {
    let child = fork run();
    fork run_other();
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn nested_scope_roundtrips() {
        let src = "\
fn main() {
    scope {
        let worker = fork run();
        fork audit();
        worker
    };
}
";
        assert_eq!(roundtrip(src), src);
    }

    // ── StructInit with explicit type args (F1 formatter coverage) ────────

    #[test]
    fn struct_init_explicit_type_arg_formats_correctly() {
        // The formatter must emit `Name<T> { ... }` when type_args is Some.
        let src = "\
type Wrapper<T> {
    value: T;
}

fn main() {
    let w = Wrapper<String> { value: \"hello\" };
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn struct_init_without_type_arg_formats_unchanged() {
        // The formatter must emit `Name { ... }` (no `<>`) when type_args is None.
        let src = "\
type Wrapper<T> {
    value: T;
}

fn main() {
    let w = Wrapper { value: \"hello\" };
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn extern_symbol_attribute_round_trips_in_extern_block() {
        // `#[extern_symbol("…")]` on an `extern "C"` fn
        // must survive a parse/format round-trip. The string contains `{T}`
        // which is non-identifier-shaped, so the formatter re-quotes it.
        let src = "\
extern \"C\" {
    #[extern_symbol(\"hew_vec_push_{T}\")]
    fn hew_vec_push(v: ptr, x: ptr);
}
";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn extern_symbol_attribute_round_trips_on_impl_method() {
        let src = "\
impl<T> Vec<T> {
    #[extern_symbol(\"hew_vec_push_{T}\")]
    fn push(self, x: T) {
    }
}
";
        assert_eq!(roundtrip(src), src);
    }

    // ── escape_str_char: escape-sequence faithfulness (P0) ──────────────────

    /// Named escape sequences that the lexer resolved to their byte values must
    /// re-emit as the named escape, NOT as a raw byte.
    #[test]
    fn escape_string_roundtrips_named_escapes() {
        // The lexer stores a literal newline byte; escape_string must emit \n.
        assert_eq!(escape_string("\n"), "\\n");
        assert_eq!(escape_string("\t"), "\\t");
        assert_eq!(escape_string("\r"), "\\r");
        assert_eq!(escape_string("\\"), "\\\\");
        assert_eq!(escape_string("\""), "\\\"");
        assert_eq!(escape_string("\0"), "\\0");
    }

    /// \xNN escape for non-printable ASCII outside the named set.
    #[test]
    fn escape_string_roundtrips_xnn_control() {
        // U+0001 SOH — non-printable ASCII, not in named set.
        assert_eq!(escape_string("\x01"), "\\x01");
        // U+001F US — highest C0 below space, not in named set.
        assert_eq!(escape_string("\x1f"), "\\x1f");
        // U+007F DEL.
        assert_eq!(escape_string("\x7f"), "\\x7f");
    }

    /// \u{...} escape for non-ASCII invisible/confusable characters.
    #[test]
    fn escape_string_escapes_invisible_unicode() {
        // U+200B zero-width space (Format Cf) — must be escaped.
        assert_eq!(escape_string("\u{200B}"), "\\u{200B}");
        // U+202E right-to-left override (BiDi Cf) — must be escaped.
        assert_eq!(escape_string("\u{202E}"), "\\u{202E}");
        // U+FEFF byte order mark (Cf) — must be escaped.
        assert_eq!(escape_string("\u{FEFF}"), "\\u{FEFF}");
        // U+2028 line separator (Zl) — must be escaped.
        assert_eq!(escape_string("\u{2028}"), "\\u{2028}");
        // U+2029 paragraph separator (Zp) — must be escaped.
        assert_eq!(escape_string("\u{2029}"), "\\u{2029}");
        // U+00AD soft hyphen (Cf) — must be escaped.
        assert_eq!(escape_string("\u{AD}"), "\\u{AD}");
    }

    // ── escape_str_char: preserve-readable-Unicode (A176) ───────────────────

    /// Readable non-ASCII Unicode must pass through verbatim.
    #[test]
    fn escape_string_preserves_readable_unicode() {
        // Accented letter.
        assert_eq!(escape_string("é"), "é");
        // Arrow symbol.
        assert_eq!(escape_string("→"), "→");
        // CJK ideograph.
        assert_eq!(escape_string("世"), "世");
        // Em dash.
        assert_eq!(escape_string("—"), "—");
        // Mixed: readable Unicode adjacent to ASCII.
        assert_eq!(escape_string("café"), "café");
        assert_eq!(escape_string("résumé"), "résumé");
    }

    /// `is_printable_non_ascii` classifies readable chars as printable.
    #[test]
    fn is_printable_non_ascii_true_for_readable() {
        assert!(is_printable_non_ascii('é'), "accented letter");
        assert!(is_printable_non_ascii('→'), "arrow");
        assert!(is_printable_non_ascii('世'), "CJK");
        assert!(is_printable_non_ascii('—'), "em dash");
        assert!(is_printable_non_ascii('π'), "greek letter");
        assert!(is_printable_non_ascii('£'), "pound sign");
        assert!(is_printable_non_ascii('©'), "copyright sign");
    }

    /// `is_printable_non_ascii` classifies invisible/confusable chars as non-printable.
    #[test]
    fn is_printable_non_ascii_false_for_invisible() {
        assert!(!is_printable_non_ascii('\u{200B}'), "zero-width space");
        assert!(!is_printable_non_ascii('\u{200D}'), "zero-width joiner");
        assert!(!is_printable_non_ascii('\u{202E}'), "rtl override");
        assert!(!is_printable_non_ascii('\u{FEFF}'), "BOM");
        assert!(!is_printable_non_ascii('\u{2028}'), "line separator");
        assert!(!is_printable_non_ascii('\u{2029}'), "paragraph separator");
        assert!(!is_printable_non_ascii('\u{00AD}'), "soft hyphen");
        assert!(!is_printable_non_ascii('\u{E000}'), "private use start");
        assert!(!is_printable_non_ascii('\u{FFF0}'), "specials block");
        // Previously-missed Cf chars (deprecated format/shaping controls).
        assert!(
            !is_printable_non_ascii('\u{206A}'),
            "U+206A INHIBIT SYMMETRIC SWAPPING (Cf)"
        );
        assert!(
            !is_printable_non_ascii('\u{206B}'),
            "U+206B ACTIVATE SYMMETRIC SWAPPING (Cf)"
        );
        assert!(
            !is_printable_non_ascii('\u{206C}'),
            "U+206C INHIBIT ARABIC FORM SHAPING (Cf)"
        );
        assert!(
            !is_printable_non_ascii('\u{206D}'),
            "U+206D ACTIVATE ARABIC FORM SHAPING (Cf)"
        );
        assert!(
            !is_printable_non_ascii('\u{206E}'),
            "U+206E NATIONAL DIGIT SHAPES (Cf)"
        );
        assert!(
            !is_printable_non_ascii('\u{206F}'),
            "U+206F NOMINAL DIGIT SHAPES (Cf)"
        );
        assert!(
            !is_printable_non_ascii('\u{180E}'),
            "U+180E MONGOLIAN VOWEL SEPARATOR (Cf)"
        );
    }

    // ── property tests: category-derived escape/preserve classification ──────

    /// Every non-ASCII char in `General_Category` Cf (Format) must be escaped.
    /// Cf contains the Trojan-Source / confusable class — all must be escaped.
    #[test]
    fn property_all_cf_chars_escape() {
        let leaked: Vec<char> = (0x80u32..=0x0010_FFFFu32)
            .filter_map(char::from_u32)
            .filter(|c| c.is_format() && is_printable_non_ascii(*c))
            .collect();
        assert!(
            leaked.is_empty(),
            "Cf chars incorrectly marked printable: {:?}",
            leaked
                .iter()
                .map(|c| format!("U+{:04X}", *c as u32))
                .collect::<Vec<_>>()
        );
    }

    /// Every non-ASCII char in `General_Category` Cc (Control) must be escaped.
    #[test]
    fn property_all_cc_chars_escape() {
        let leaked: Vec<char> = (0x80u32..=0x0010_FFFFu32)
            .filter_map(char::from_u32)
            .filter(|c| c.is_control() && is_printable_non_ascii(*c))
            .collect();
        assert!(
            leaked.is_empty(),
            "Cc chars incorrectly marked printable: {:?}",
            leaked
                .iter()
                .map(|c| format!("U+{:04X}", *c as u32))
                .collect::<Vec<_>>()
        );
    }

    /// Every non-ASCII char in `General_Category` Co (Private Use) must be escaped.
    #[test]
    fn property_all_co_chars_escape() {
        let leaked: Vec<char> = (0x80u32..=0x0010_FFFFu32)
            .filter_map(char::from_u32)
            .filter(|c| c.is_private_use() && is_printable_non_ascii(*c))
            .collect();
        assert!(
            leaked.is_empty(),
            "Co (Private Use) chars incorrectly marked printable: {:?}",
            leaked
                .iter()
                .map(|c| format!("U+{:04X}", *c as u32))
                .collect::<Vec<_>>()
        );
    }

    /// Zl (U+2028) and Zp (U+2029) must be escaped.
    #[test]
    fn property_zl_zp_escape() {
        assert!(
            !is_printable_non_ascii('\u{2028}'),
            "U+2028 LINE SEPARATOR (Zl) must be escaped"
        );
        assert!(
            !is_printable_non_ascii('\u{2029}'),
            "U+2029 PARAGRAPH SEPARATOR (Zp) must be escaped"
        );
    }

    /// A sample of L* / N* / P* / S* / M* chars must be preserved raw.
    /// These are the readable categories that idiomatic source may contain.
    #[test]
    fn property_readable_categories_preserved() {
        let readable_samples: &[(char, &str)] = &[
            // Letters (L*)
            ('é', "U+00E9 LATIN SMALL LETTER E WITH ACUTE (Ll)"),
            ('π', "U+03C0 GREEK SMALL LETTER PI (Ll)"),
            ('世', "U+4E16 CJK UNIFIED IDEOGRAPH-4E16 (Lo)"),
            ('Ñ', "U+00D1 LATIN CAPITAL LETTER N WITH TILDE (Lu)"),
            (
                'ǅ',
                "U+01C5 LATIN CAPITAL LETTER D WITH SMALL LETTER Z WITH CARON (Lt)",
            ),
            ('ˈ', "U+02C8 MODIFIER LETTER VERTICAL LINE (Lm)"),
            // Numbers (N*)
            ('²', "U+00B2 SUPERSCRIPT TWO (No)"),
            ('Ⅲ', "U+2162 ROMAN NUMERAL THREE (Nl)"),
            ('١', "U+0661 ARABIC-INDIC DIGIT ONE (Nd)"),
            // Punctuation (P*)
            ('«', "U+00AB LEFT-POINTING DOUBLE ANGLE QUOTATION MARK (Pi)"),
            (
                '»',
                "U+00BB RIGHT-POINTING DOUBLE ANGLE QUOTATION MARK (Pf)",
            ),
            ('—', "U+2014 EM DASH (Pd)"),
            ('·', "U+00B7 MIDDLE DOT (Po)"),
            // Symbols (S*)
            ('©', "U+00A9 COPYRIGHT SIGN (So)"),
            ('→', "U+2192 RIGHTWARDS ARROW (Sm)"),
            ('£', "U+00A3 POUND SIGN (Sc)"),
            // Marks (M*)
            ('\u{0300}', "U+0300 COMBINING GRAVE ACCENT (Mn)"),
        ];
        for &(c, label) in readable_samples {
            assert!(
                is_printable_non_ascii(c),
                "{label} must be preserved raw (got escaped)"
            );
        }
    }

    // ── Default_Ignorable + blank-looking scalars (completeness) ─────────────

    /// Representatives of every `Default_Ignorable` range — plus the
    /// blank-looking Braille pattern — must escape, even the ones whose
    /// `General_Category` is readable (Mn/Lo/So) and would otherwise slip past
    /// the category gate.
    #[test]
    fn property_default_ignorable_and_blank_escape() {
        let must_escape: &[(char, &str)] = &[
            ('\u{00AD}', "U+00AD SOFT HYPHEN (Cf)"),
            (
                '\u{034F}',
                "U+034F COMBINING GRAPHEME JOINER (Mn, readable cat)",
            ),
            ('\u{061C}', "U+061C ARABIC LETTER MARK (Cf)"),
            ('\u{115F}', "U+115F HANGUL CHOSEONG FILLER (Lo, blank)"),
            ('\u{1160}', "U+1160 HANGUL JUNGSEONG FILLER (Lo, blank)"),
            ('\u{17B4}', "U+17B4 KHMER VOWEL INHERENT AQ (Cf)"),
            (
                '\u{180B}',
                "U+180B MONGOLIAN FREE VARIATION SELECTOR ONE (Mn)",
            ),
            ('\u{180E}', "U+180E MONGOLIAN VOWEL SEPARATOR (Cf)"),
            ('\u{200B}', "U+200B ZERO WIDTH SPACE (Cf)"),
            ('\u{200D}', "U+200D ZERO WIDTH JOINER (Cf)"),
            ('\u{202E}', "U+202E RIGHT-TO-LEFT OVERRIDE (Cf)"),
            ('\u{2060}', "U+2060 WORD JOINER (Cf)"),
            (
                '\u{2800}',
                "U+2800 BRAILLE PATTERN BLANK (So, blank-looking)",
            ),
            ('\u{3164}', "U+3164 HANGUL FILLER (Lo, blank)"),
            (
                '\u{FE0F}',
                "U+FE0F VARIATION SELECTOR-16 (Mn, readable cat)",
            ),
            ('\u{FE00}', "U+FE00 VARIATION SELECTOR-1 (Mn)"),
            ('\u{FEFF}', "U+FEFF ZERO WIDTH NO-BREAK SPACE / BOM (Cf)"),
            ('\u{FFA0}', "U+FFA0 HALFWIDTH HANGUL FILLER (Lo, blank)"),
            (
                '\u{1D173}',
                "U+1D173 MUSICAL SYMBOL BEGIN BEAM (Cf, supplementary)",
            ),
            (
                '\u{E0100}',
                "U+E0100 VARIATION SELECTOR-17 (Mn, supplement)",
            ),
            ('\u{E0001}', "U+E0001 LANGUAGE TAG (Cf, tag block)"),
        ];
        for &(c, label) in must_escape {
            assert!(
                !is_printable_non_ascii(c),
                "{label} must be escaped (got preserved)"
            );
            // The string-escape path must emit a \u{…} escape, never the raw char.
            let escaped = escape_string(&c.to_string());
            assert_eq!(
                escaped,
                format!("\\u{{{:X}}}", c as u32),
                "{label} must escape via escape_string"
            );
        }
    }

    /// Exhaustive: every scalar in the explicit `Default_Ignorable` ranges escapes.
    #[test]
    fn property_all_default_ignorable_ranges_escape() {
        let ranges: &[(u32, u32)] = &[
            (0x00AD, 0x00AD),
            (0x034F, 0x034F),
            (0x061C, 0x061C),
            (0x115F, 0x1160),
            (0x17B4, 0x17B5),
            (0x180B, 0x180F),
            (0x200B, 0x200F),
            (0x202A, 0x202E),
            (0x2060, 0x206F),
            (0x3164, 0x3164),
            (0xFE00, 0xFE0F),
            (0xFEFF, 0xFEFF),
            (0xFFA0, 0xFFA0),
            (0xFFF0, 0xFFF8),
            (0x1BCA0, 0x1BCA3),
            (0x1D173, 0x1D17A),
            (0xE0000, 0xE0FFF),
        ];
        let leaked: Vec<char> = ranges
            .iter()
            .flat_map(|&(lo, hi)| lo..=hi)
            .filter_map(char::from_u32)
            .filter(|c| !c.is_ascii() && is_printable_non_ascii(*c))
            .collect();
        assert!(
            leaked.is_empty(),
            "Default_Ignorable scalars incorrectly preserved: {:?}",
            leaked
                .iter()
                .map(|c| format!("U+{:04X}", *c as u32))
                .collect::<Vec<_>>()
        );
    }

    // ── char + regex literal escape parity (FIX 3: bypass surfaces) ──────────

    /// A char literal containing an invisible/confusable scalar must escape via
    /// the shared policy, not pass through raw.
    #[test]
    fn char_literal_escapes_invisible() {
        let mut out = String::new();
        escape_char_literal('\u{202E}', &mut out);
        assert_eq!(out, "\\u{202E}", "RLO in char literal must escape");

        out.clear();
        escape_char_literal('\u{FE0F}', &mut out);
        assert_eq!(out, "\\u{FE0F}", "VS-16 in char literal must escape");

        out.clear();
        escape_char_literal('\u{200B}', &mut out);
        assert_eq!(out, "\\u{200B}", "ZWSP in char literal must escape");
    }

    /// Char literals with readable Unicode and named escapes are preserved.
    #[test]
    fn char_literal_preserves_readable_and_named() {
        let cases: &[(char, &str)] = &[
            ('é', "é"),
            ('世', "世"),
            ('→', "→"),
            ('\n', "\\n"),
            ('\'', "\\'"),
            ('\\', "\\\\"),
            ('a', "a"),
        ];
        for &(c, expected) in cases {
            let mut out = String::new();
            escape_char_literal(c, &mut out);
            assert_eq!(out, expected, "char {c:?} formatted wrong");
        }
    }

    /// A char literal round-trips through parse → format with the invisible
    /// scalar escaped, and is idempotent.
    #[test]
    fn char_literal_invisible_round_trips_escaped() {
        let raw_src = "fn f() -> char {\n    '\u{202E}'\n}\n";
        let formatted = roundtrip(raw_src);
        assert!(
            formatted.contains("'\\u{202E}'"),
            "RLO char literal must format escaped; got: {formatted:?}"
        );
        let twice = roundtrip(&formatted);
        assert_eq!(twice, formatted, "char-literal escape must be idempotent");
    }

    /// A regex literal containing an invisible scalar must escape it to a
    /// `\u{…}` regex escape (semantically identical to the engine), while
    /// preserving readable Unicode and regex backslash escapes verbatim.
    #[test]
    fn regex_literal_escapes_invisible_preserves_escapes() {
        // Raw RLO inside the pattern → \u{202E}.
        assert_eq!(
            escape_regex_pattern("a\u{202E}b"),
            "a\\u{202E}b",
            "RLO in regex must escape to \\u{{202E}}"
        );
        // Readable Unicode preserved verbatim.
        assert_eq!(
            escape_regex_pattern("café→世"),
            "café→世",
            "readable Unicode in regex preserved"
        );
        // Regex backslash escapes preserved verbatim.
        assert_eq!(
            escape_regex_pattern("\\s+\\d*"),
            "\\s+\\d*",
            "regex backslash escapes preserved"
        );
        // Quote escaped, VS-16 escaped.
        assert_eq!(
            escape_regex_pattern("x\u{FE0F}\"y"),
            "x\\u{FE0F}\\\"y",
            "VS-16 escaped and quote escaped in regex"
        );
    }

    #[test]
    fn regex_arm_object_round_trips_before_a_guard() {
        let src = r#"fn f(text: string) -> string {
    match text {
        re"(?P<x>a*)" as m if m.x != "" => m.x,
        _ => "",
    }
}
"#;
        assert_eq!(roundtrip(src), src);
    }

    /// A regex literal with an invisible scalar round-trips through parse →
    /// format with the scalar escaped, and is idempotent.
    #[test]
    fn regex_literal_invisible_round_trips_escaped() {
        let raw_src = "fn f() {\n    let r = re\"a\u{202E}b\";\n}\n";
        let formatted = roundtrip(raw_src);
        assert!(
            formatted.contains("re\"a\\u{202E}b\""),
            "RLO regex literal must format escaped; got: {formatted:?}"
        );
        let twice = roundtrip(&formatted);
        assert_eq!(twice, formatted, "regex-literal escape must be idempotent");
    }

    // ── full parse/format round-trip for Unicode string literals ────────────

    /// A string literal containing readable Unicode must survive a parse/format
    /// cycle unchanged (formatter preserves raw Unicode rather than escaping it).
    #[test]
    fn string_literal_readable_unicode_round_trips() {
        let src = "fn greet() -> string {\n    \"café → résumé\"\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    /// Idempotency: running the formatter twice on a source with readable Unicode
    /// must produce the same output both times.
    #[test]
    fn string_literal_readable_unicode_idempotent() {
        let src = "fn greet() -> string {\n    \"世界 — hello → world\"\n}\n";
        let once = roundtrip(src);
        assert_eq!(
            once, src,
            "first pass must preserve readable Unicode verbatim"
        );
        let twice = roundtrip(&once);
        assert_eq!(twice, once, "second pass must be idempotent");
    }

    /// A string literal containing an invisible Unicode character must have that
    /// character escaped after formatting, and remain stable on a second pass.
    #[test]
    fn string_literal_invisible_unicode_escaped_and_idempotent() {
        // Source contains a literal zero-width space (U+200B) inside the string.
        // After formatting, it must appear as \u{200B}.
        let raw_src = "fn test() -> string {\n    \"hello\u{200B}world\"\n}\n";
        let formatted = roundtrip(raw_src);
        assert!(
            formatted.contains("\\u{200B}"),
            "zero-width space must be escaped; got: {formatted:?}"
        );
        // Second pass must not change anything.
        let twice = roundtrip(&formatted);
        assert_eq!(twice, formatted, "must be idempotent after escaping");
    }

    /// f-string literals with readable Unicode survive round-trip.
    #[test]
    fn fstring_literal_readable_unicode_round_trips() {
        let src = "fn greet(name: string) -> string {\n    f\"bonjour {name} — café\"\n}\n";
        assert_eq!(roundtrip(src), src);
    }

    #[test]
    fn supervisor_backoff_expression_roundtrips_in_source_order() {
        let source = "supervisor Team(config: Config) {\n    intensity: config.limit + 5 within 2 * config.initial;\n    backoff: restart.exponential(initial: config.initial, maximum: 5s);\n\n    child worker: Worker;\n}\n";
        assert_eq!(roundtrip(source), source);
    }

    #[test]
    fn child_clauses_reprint_in_source_order() {
        let canonical = "supervisor Gateway {\n    backoff: restart.exponential(initial: 100ms, maximum: 5s);\n\n    child upstream: Client { url: url } restart: permanent backoff: restart.exponential(initial: 1s, maximum: 1m);\n    child cache: Cache restart: transient backoff: restart.immediate() stop: 5s;\n}\n";
        assert_eq!(roundtrip(canonical), canonical);
        let reordered = "supervisor Gateway {\n    backoff: restart.exponential(initial: 100ms, maximum: 5s);\n\n    child upstream: Client { url: url } backoff: restart.exponential(initial: 1s, maximum: 1m) restart: permanent;\n    child cache: Cache stop: 5s wired_to: { z: upstream, upstream, a: a } backoff: restart.immediate() restart: transient;\n}\n";
        assert_eq!(roundtrip(reordered), reordered);
    }

    #[test]
    fn background_actor_roundtrips() {
        let source = "#[background]\nactor Refresher {\n    receive fn run() {\n        sleep(1h);\n    }\n}\n";
        assert_eq!(roundtrip(source), source);
    }

    #[test]
    fn stop_none_roundtrips_beside_other_clauses() {
        let source = "supervisor Store {\n    strategy: one_for_one;\n\n    child journal: Journal restart: permanent stop: none;\n    child cache: Cache stop: 1s;\n    child index: Index;\n}\n";
        assert_eq!(roundtrip(source), source);
    }

    #[test]
    fn generic_supervisor_and_child_arguments_roundtrip() {
        let source = "supervisor Group<T: Send>(seed: Vec<T>) {\n    child worker: module.Worker<Vec<T>> { value: seed };\n}\n";
        let formatted = roundtrip(source);
        let parsed = parse(&formatted);
        assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
        let Item::Supervisor(supervisor) = &parsed.program.items[0].0 else {
            panic!("supervisor lost by formatting")
        };
        assert_eq!(supervisor.type_params[0].name, Ident::new("T"));
        assert_eq!(supervisor.type_params[0].bounds[0].path.to_string(), "Send");
        assert_eq!(
            supervisor.children[0].actor_type.to_string(),
            "module.Worker"
        );
        assert!(
            matches!(&supervisor.children[0].type_args[0].0, TypeExpr::Named { path, type_args: Some(args) } if path.to_string() == "Vec" && args.len() == 1)
        );
        assert_eq!(roundtrip(&formatted), formatted);
    }

    // ── supervisor config-param round-trip ───────────────────────────────────

    /// A supervisor with a config param must preserve the param and all
    /// config.field references in the body through `hew fmt`. The formatter
    /// previously dropped the `(config: T)` clause, silently breaking the body.
    #[test]
    fn supervisor_config_param_roundtrips() {
        let src = "\
type AppConfig {
    size: i64;
    label: string;
}

actor Cache {
    var capacity: i64;
    var name: string;
    receive fn get_cap(_n: i64) -> i64 {
        capacity;
        name.len()
    }
}

supervisor App(config: AppConfig) {
    strategy: one_for_one;
    intensity: 3 within 60s;

    child cache: Cache { capacity: config.size, name: config.label };
}

fn main() -> i64 {
    let cfg = AppConfig { size: 5, label: \"hi\" };
    let sup = spawn App { config: cfg };
    let _c = sup.cache;
    supervisor_stop(sup);
    0
}
";
        let formatted = roundtrip(src);
        assert!(
            formatted.contains("supervisor App(config: AppConfig)"),
            "hew fmt must preserve the supervisor config param; got:\n{formatted}"
        );
        assert!(
            formatted.contains("config.size"),
            "hew fmt must preserve config.size reference in body; got:\n{formatted}"
        );
        assert!(
            formatted.contains("config.label"),
            "hew fmt must preserve config.label reference in body; got:\n{formatted}"
        );
        // Idempotency: a second pass must not change the output.
        let twice = roundtrip(&formatted);
        assert_eq!(
            twice, formatted,
            "supervisor config-param format must be idempotent"
        );
    }

    /// A supervisor WITHOUT a config param must not emit an empty `()` clause —
    /// the formatter must be silent when there are no params.
    #[test]
    fn supervisor_without_config_param_no_parens() {
        let src = "\
supervisor Simple {
    strategy: one_for_one;
}
";
        let formatted = roundtrip(src);
        assert!(
            !formatted.contains("supervisor Simple("),
            "supervisor with no config params must not emit parens; got:\n{formatted}"
        );
    }

    #[test]
    fn transition_body_forms_keep_their_shape_under_a_head_binding() {
        // A head binding changes nothing about how the guard and body print:
        // each body form prints as it does without one.
        let src = "\
machine Socket {
    events {
        Connect { fd: i64; }
    }

    state Idle;
    state Active { h: Handle; }

    on Connect { fd }: Idle => _ when fd > 0 {
        Socket.Active { h: Handle { fd: fd } }
    }
    on Connect { fd }: Active => Active when fd > 0 { h: Handle { fd: fd } }
    on Connect { fd }: Active => Active reenter { ..state, h: Handle { fd: fd } }
    on Connect { fd }: Active => Idle;
}
";
        let formatted = roundtrip(src);
        assert_eq!(formatted, src);
    }

    #[test]
    fn impl_block_doc_comment_is_preserved() {
        let src = "\
enum Foo {
    A;
}

/// Doc comment for Foo Display.
impl Display for Foo {
    fn fmt(f: Foo) -> string {
        match f {
            .A => \"a\",
        }
    }
}
";
        let formatted = roundtrip(src);
        assert!(
            formatted.contains("/// Doc comment for Foo Display."),
            "doc comment on an impl block must survive formatting; got:\n{formatted}"
        );
        assert_eq!(roundtrip(&formatted), formatted);
    }

    /// A comment in the attribute of a macro item ends its line there too.
    #[test]
    fn comments_in_a_macro_items_attribute_keep_their_line() {
        for comment in ["// one", "/// one"] {
            let src = format!("#[note(a, {comment}\n    b)]\nnamed!()\n");
            assert_eq!(roundtrip_source(&src), src);
        }
    }

    /// A comment after a raw macro item belongs to the gap before the next
    /// item: it keeps its place and blank lines, and takes the item indent.
    #[test]
    fn comments_after_macro_items_keep_their_place() {
        let src = "\
macro twice {
    ($value:expr) => expr { $value + $value }
}

// Second macro.
macro thrice {
    ($value:expr) => expr { $value + $value + $value }
}

// Entry point.
fn main() {
    println(twice!(2) + thrice!(1));
}
";
        assert_eq!(roundtrip_source(src), src);

        let misindented = src.replace("// Entry point.", "        // Entry point.");
        assert_eq!(roundtrip_source(&misindented), src);
    }

    /// A blank line before a doc comment that follows a macro declaration or
    /// an item-macro invocation is kept, as between any other items.
    #[test]
    fn doc_comment_after_macro_items_keeps_blank_line() {
        let src = "\
/// first
macro one {
    () => expr { 1 }
}

/// second
macro id_type {
    ($name:ident) => items {
        type $name {
            value: i64;
        }
    }
}

id_type!(UserId)

/// third
fn main() {
    println(one!());
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    /// The blank line in front of a `pub` or `package` impl member is kept like
    /// the one in front of a private member; the visibility keyword opens the
    /// member.
    #[test]
    fn blank_line_before_visible_impl_member_is_kept() {
        let src = "\
impl Counter {
    fn a(self) -> i64 {
        self.count
    }

    pub fn b(self) -> i64 {
        self.count + 1
    }

    package fn c(self) -> i64 {
        self.count + 2
    }
    pub fn d(self) -> i64 {
        self.count + 3
    }

    #[inline]
    pub fn e(self) -> i64 {
        self.count + 4
    }
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    /// `string_literal` spells every scalar so the parser reads it back
    /// unchanged; generated source relies on it (fuzz crash 32da688bae1d
    /// came from quoting a string with JSON escapes instead).
    #[test]
    fn string_literal_reads_back_every_scalar() {
        let specials = [
            '\u{7F}',
            '\u{85}',
            '\u{A0}',
            '\u{200B}',
            '\u{202E}',
            '\u{2028}',
            '\u{FEFF}',
            '\u{FFFD}',
            '\u{E000}',
            '\u{10FFFF}',
        ];
        let text: String = (0u8..0x80).map(char::from).chain(specials).collect();
        for value in [text.as_str(), "", "{}", "\\u0001", "é→世"] {
            let src = format!("const S: string = {};", string_literal(value));
            let result = parse(&src);
            assert!(result.errors.is_empty(), "{src:?}: {:?}", result.errors);
            let Item::Const(decl) = &result.program.items[0].0 else {
                panic!("expected a const in {src:?}");
            };
            assert!(
                matches!(&decl.value.0, Expr::Literal(Literal::String(read)) if read == value),
                "{src:?} read back as {:?}",
                decl.value.0
            );
        }
    }

    /// A string whose last line reads like a doc comment is not one: the
    /// blank line inside it does not separate the next declaration, so
    /// formatting reaches a fixed point (fuzz crash fb48c9f55eb8).
    #[test]
    fn doc_comment_text_inside_string_does_not_separate_imports() {
        let src = "import\"\n///\";import\"\n\n///\";import\"\";";
        let formatted = roundtrip_source(src);
        assert_eq!(
            formatted,
            "import \"\n///\";\nimport \"\n\n///\";\nimport \"\";\n"
        );
        assert_eq!(roundtrip_source(&formatted), formatted);
    }

    /// Doc comments still carry the blank line in front of them, and a blank
    /// line between a doc comment and its declaration does not count.
    #[test]
    fn blank_line_before_doc_commented_const_is_kept() {
        let src = "\
const A: i64 = 1;

/// B
///
/// more
const B: i64 = 2;
/// C
const C: i64 = 3;
";
        assert_eq!(roundtrip_source(src), src);
    }

    /// `reserved` clauses print where they were written among the wire
    /// fields, one clause per source clause, with their comments.
    #[test]
    fn wire_reserved_clauses_keep_their_position() {
        let src = "\
#[wire]
type First {
    reserved @1;
    a: i64 @2;
}

#[wire]
type Middle {
    a: i64 @1;
    reserved @2, @4;
    c: i64 @3;
}

#[wire]
type Last {
    a: i64 @1;
    // retired in v2
    reserved @2;
}

#[wire]
type Split {
    a: i64 @1; // first
    reserved @2; // gone
    reserved @5;
    c: i64 @3;
}

#[wire]
enum Choice {
    reserved @0;
    First @1;
    // retired in v2
    reserved @2, @4;
    Value(i64) @3;
    reserved @5;
}
";
        assert_eq!(roundtrip_source(src), src);
    }

    #[test]
    fn generic_wire_and_machine_metadata_survive_both_formatter_paths() {
        for source in [
            "#[wire(version = 3)]\ntype Packet<T: Clone> where T: Serializable { reserved @1; value: T; }\n",
            "#[wire]\nenum Choice<T> where T: Serializable { First; reserved @1; Value(T) @9; Named { value: T; } }\n",
            "#[wire]\nindirect enum Tree<T> where T: Serializable { Empty; Node { value: T; next: Option<Tree<T>>; } }\n",
            "#[wire(version = 3)]\npub machine Cache<T> where T: Serializable { events { Store { value: T; } Clear; } state Empty; state Full { value: T; } on Store: _ => Full { value: event.value } on Clear: _ => Empty; }\n",
        ] {
            let parsed = parse(source);
            assert!(parsed.errors.is_empty(), "{source}: {:?}", parsed.errors);
            for formatted in [format_source(source, &parsed.program), format_program(&parsed.program)] {
                let reparsed = parse(&formatted);
                assert!(reparsed.errors.is_empty(), "{formatted}: {:?}", reparsed.errors);
                assert!(
                    crate::ast_eq::program_eq_ignoring_spans(&parsed.program, &reparsed.program),
                    "wire metadata changed: {formatted}"
                );
                assert_eq!(format_source(&formatted, &reparsed.program), formatted);
            }
        }
    }

    /// Consecutive imports stay packed; a blank line the author left between
    /// two imports is kept, and the item after the imports is separated.
    #[test]
    fn consecutive_imports_keep_source_grouping() {
        let packed = "\
import std.fs;
import std.string;
import std.math;

fn main() {}
";
        assert_eq!(roundtrip_source(packed), packed);

        let grouped = "\
import std.fs;

import std.string;
import std.math;

fn main() {}
";
        assert_eq!(roundtrip_source(grouped), grouped);

        let unseparated = "import std.fs;\nfn main() {}\n";
        assert_eq!(
            roundtrip_source(unseparated),
            "import std.fs;\n\nfn main() {}\n"
        );
    }

    #[test]
    fn format_checked_rejects_stale_program_that_disagrees_with_source() {
        let stale = parse("fn main() { 1 - 2 }");
        assert_eq!(
            format_checked("fn main() { 1 + 2 }", &stale.program),
            Err(fidelity::FidelityError::AstChanged)
        );
    }
}
