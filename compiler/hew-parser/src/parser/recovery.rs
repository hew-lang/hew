//! Help for text that is not Hew: spellings carried over from other
//! languages, missing `;` and unbalanced braces.
//!
//! A refusal here rewrites the token it names to the Hew spelling where there
//! is one, so the rest of the file still parses and one mistake gives one
//! diagnostic.

use super::{Expr, Parser, Span, Spanned, Token, TypeExpr, TypeParseContext};
use crate::diagnostic::{Applicability, DiagnosticFix, TextEdit};
use crate::parser::{ParseDiagnosticKind, ParseError, Severity};

/// Types other languages write before a local's name, as in `int x = 5;`.
const LEADING_LOCAL_TYPES: &[&str] = &[
    "auto", "int", "long", "uint", "float", "double", "bool", "boolean", "char", "str", "string",
    "String", "i8", "i16", "i32", "i64", "isize", "u8", "u16", "u32", "u64", "usize", "f32", "f64",
    "final", "val",
];

/// Hew's own primitive types, which show which half of `i64 a` is the type.
const PRIMITIVE_TYPES: &[&str] = &[
    "i8", "i16", "i32", "i64", "isize", "u8", "u16", "u32", "u64", "usize", "f32", "f64", "bool",
    "char", "string", "bytes", "duration",
];

/// Reports past this many are no longer matched against every token before
/// them, so a malformed file costs no quadratic time.
const SCANNED_ERRORS: usize = 100;

/// Where each line of a source starts, and its indentation.
struct Lines(Vec<(usize, usize)>);

impl Lines {
    fn new(source: &str) -> Self {
        let mut start = 0;
        Self(
            source
                .split_inclusive('\n')
                .map(|line| {
                    let indent = line.len() - line.trim_start_matches([' ', '\t']).len();
                    let facts = (start, indent);
                    start += line.len();
                    facts
                })
                .collect(),
        )
    }

    /// The line number of `at`, its line's indentation, and whether `at` is
    /// the first thing on that line.
    fn facts(&self, at: usize) -> (usize, usize, bool) {
        let line = self.0.partition_point(|(start, _)| *start <= at);
        let (start, indent) = self.0[line.saturating_sub(1)];
        (line, indent, start + indent == at)
    }
}

impl<'src> Parser<'src> {
    /// Report a refused spelling with the edit that writes it in Hew.
    pub(crate) fn error_with_fix(
        &mut self,
        message: impl Into<String>,
        span: Span,
        hint: impl Into<String>,
        fix: DiagnosticFix,
    ) {
        self.push_error(ParseError {
            fixes: vec![fix],
            message: message.into(),
            span,
            hint: Some(hint.into()),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::Other,
        });
    }

    /// Read the token at `index` as `token` from here on.
    fn rewrite_token(&mut self, index: usize, token: Token<'src>) {
        let span = self.tokens[index].1.clone();
        let original = std::mem::replace(&mut self.tokens[index], (token, span));
        self.angle_mutations.push((index, original));
    }

    fn refuse_spelling(&mut self, message: &str, hint: &str, span: Span, written: &str) {
        let title = if written.is_empty() {
            format!("Remove `{}`", self.source_text(span.clone()).trim_end())
        } else {
            format!("Write `{}`", written.trim_end())
        };
        self.error_with_fix(
            message,
            span.clone(),
            hint,
            DiagnosticFix::replace(title, span, written, Applicability::MachineApplicable),
        );
    }

    /// Report a `;` missing after the previous token, where the statement or
    /// declaration ends with its line or its block. Returns the empty span the
    /// `;` belongs at, so the caller goes on as though it were there.
    pub(crate) fn supply_missing_semicolon(&mut self) -> Option<Span> {
        let ends_here = self.peek() == Some(&Token::RightBrace)
            || (!self.at_end() && !self.peek_on_same_line());
        if !ends_here || self.foreign_syntax_hint().is_some() {
            return None;
        }
        let at = self.last_token_end..self.last_token_end;
        let got = self.found_text();
        self.push_error(ParseError {
            fixes: vec![DiagnosticFix::replace(
                "Insert `;`",
                at.clone(),
                ";",
                Applicability::MachineApplicable,
            )],
            message: "missing `;`".to_string(),
            span: at.clone(),
            hint: Some("end the line with `;`".to_string()),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::UnexpectedToken {
                expected: "`;`".to_string(),
                got,
            },
        });
        Some(at)
    }

    /// Whether the cursor stands on a declaration at the left margin: inside
    /// a body, that means the body's `}` is missing.
    pub(crate) fn at_margin_declaration(&self) -> bool {
        let declares = match self.peek() {
            Some(
                Token::Fn
                | Token::Pub
                | Token::Type
                | Token::Enum
                | Token::Trait
                | Token::Impl
                | Token::Import
                | Token::Supervisor,
            ) => true,
            Some(Token::Actor | Token::Machine) => {
                self.peek_at(self.pos + 1).is_some_and(Self::is_ident_token)
            }
            _ => false,
        };
        declares
            && self.source_offset == 0
            && self.pos > 0
            && self
                .source
                .get(..self.peek_span().start)
                .is_some_and(|before| before.ends_with('\n'))
    }

    /// Report the `}` missing before the declaration at the cursor. Every body
    /// still open ends here with the same mistake, so only the first reports.
    pub(crate) fn supply_missing_close(&mut self) -> Span {
        if self.unclosed_body != Some(self.pos) {
            let found = self.found_text();
            let hint = self.unclosed_brace_hint();
            let span = self.peek_span();
            self.push_error(ParseError {
                fixes: Vec::new(),
                message: format!("expected `}}`, found {found}"),
                span,
                hint,
                severity: Severity::Error,
                kind: ParseDiagnosticKind::UnexpectedToken {
                    expected: "`}`".to_string(),
                    got: found,
                },
            });
            self.unclosed_body = Some(self.pos);
        }
        self.last_token_end..self.last_token_end
    }

    /// Name the `{` that has no `}` before the cursor. A `}` indented less
    /// than the line of the `{` it closes was written for an outer block, so
    /// that `{` is the likelier mistake than the outermost open one.
    pub(crate) fn unclosed_brace_hint(&self) -> Option<String> {
        if self.source_offset != 0 || self.errors.len() > SCANNED_ERRORS {
            return None;
        }
        let lines = Lines::new(self.source);
        let mut open: Vec<usize> = Vec::new();
        for (token, span) in &self.tokens[..self.pos.min(self.tokens.len())] {
            match token {
                Token::LeftBrace => open.push(span.start),
                Token::RightBrace => {
                    let Some(opener) = open.pop() else { continue };
                    let (open_line, open_indent, _) = lines.facts(opener);
                    let (close_line, close_indent, leads) = lines.facts(span.start);
                    if leads && close_line != open_line && close_indent < open_indent {
                        return Some(format!(
                            "the `{{` on line {open_line} has no `}}` of its own: the `}}` on line {close_line} is indented for an outer block"
                        ));
                    }
                }
                _ => {}
            }
        }
        let (line, _, _) = lines.facts(*open.last()?);
        Some(format!("the `{{` on line {line} is never closed"))
    }

    /// Whether `error` touches or lies after a character the lexer refused on
    /// the same line. That character left a hole in the statement, so what the
    /// parser makes of the rest of the line repeats the one mistake.
    pub(crate) fn follows_refused_character(&self, error: &ParseError) -> bool {
        let after = self
            .refused_characters
            .partition_point(|refused| refused.end <= error.span.start);
        if self
            .refused_characters
            .get(after)
            .is_some_and(|refused| refused.start <= error.span.end)
        {
            return true;
        }
        let Some(refused) = after
            .checked_sub(1)
            .and_then(|index| self.refused_characters.get(index))
        else {
            return false;
        };
        !self
            .source_text(refused.end..error.span.start)
            .contains('\n')
    }

    /// Refuse a declaration keyword of another language and put the Hew one
    /// in its place, before the item is read.
    pub(crate) fn refuse_foreign_item_keyword(&mut self) {
        let at = if matches!(self.peek(), Some(Token::Pub | Token::Package)) {
            self.pos + 1
        } else {
            self.pos
        };
        let Some(&(Token::Identifier(word), ref span)) = self.tokens.get(at) else {
            return;
        };
        let span = span.clone();
        let next = self.peek_at(at + 1);
        let names_next = next.is_some_and(Self::is_ident_token);
        let through_next = self
            .tokens
            .get(at + 1)
            .map_or(span.clone(), |(_, next)| span.start..next.start);
        match word {
            "struct" | "record" if names_next => {
                self.refuse_spelling(
                    &format!("Hew declares a record with `type`, not `{word}`"),
                    "write `type Name { field: Type; }`",
                    span,
                    "type",
                );
                self.rewrite_token(at, Token::Type);
            }
            "func" | "function" if names_next => {
                self.refuse_spelling(
                    &format!("Hew declares a function with `fn`, not `{word}`"),
                    "write `fn name(value: Type) -> Type { ... }`",
                    span,
                    "fn",
                );
                self.rewrite_token(at, Token::Fn);
            }
            "use" if names_next => {
                self.refuse_spelling(
                    "Hew imports a module with `import`, not `use`",
                    "write `import path.to.module;`",
                    span,
                    "import",
                );
                self.rewrite_token(at, Token::Import);
            }
            "public" | "export"
                if at == self.pos && next.is_some_and(|token| token.keyword_str().is_some()) =>
            {
                self.refuse_spelling(
                    &format!("Hew makes a declaration public with `pub`, not `{word}`"),
                    "write `pub` before the declaration",
                    span,
                    "pub",
                );
                self.rewrite_token(at, Token::Pub);
            }
            "private"
                if at == self.pos && next.is_some_and(|token| token.keyword_str().is_some()) =>
            {
                self.refuse_spelling(
                    "Hew has no `private` keyword",
                    "a declaration is private to its module unless it is marked `pub`",
                    through_next,
                    "",
                );
                self.advance();
            }
            "async" if next == Some(&Token::Fn) => {
                self.refuse_spelling(
                    "Hew has no `async` functions",
                    "any function can wait, so write `fn`; `fork f()` runs a call concurrently and `await` takes its result",
                    through_next,
                    "",
                );
                // The visibility written before `async` belongs to the `fn`.
                if at > self.pos {
                    let visibility = self.tokens[self.pos].0.clone();
                    self.rewrite_token(at, visibility);
                }
                self.advance();
            }
            _ => {}
        }
    }

    /// The help for a token that starts no declaration.
    pub(crate) fn foreign_item_hint(&self) -> Option<&'static str> {
        match self.peek()? {
            Token::RightBrace => Some(
                "no `{` is open here; remove this `}`, or check the braces of the declaration above",
            ),
            Token::Let | Token::Var | Token::Identifier("static") => Some(
                "a value outside a function is a constant with a type, as in `const LIMIT: i64 = 5;`",
            ),
            Token::Identifier("use" | "using" | "include" | "require" | "from") => {
                Some("Hew imports a module with `import`, as in `import std.fs;`")
            }
            Token::Identifier("namespace" | "module" | "mod") => Some(
                "a file is already a module, named by its path; remove this line",
            ),
            Token::If | Token::For | Token::While | Token::Loop | Token::Match | Token::Return => {
                Some("statements belong inside a function, as in `fn main() { ... }`")
            }
            Token::Identifier(_)
                if matches!(
                    self.peek_at(self.pos + 1),
                    Some(Token::LeftParen | Token::Dot | Token::Equal)
                ) =>
            {
                Some("statements belong inside a function, as in `fn main() { ... }`")
            }
            _ => None,
        }
    }

    /// Refuse a statement written as another language writes it. Returns
    /// whether it did; the cursor then stands on the rewritten statement or
    /// after the refused one.
    pub(crate) fn refuse_foreign_statement(&mut self) -> bool {
        let start = self.pos;
        let span = self.peek_span();
        let next = self.peek_at(start + 1);
        match self.peek() {
            Some(Token::Const) if next.is_some_and(Self::is_ident_token) => {
                self.refuse_spelling(
                    "`const` declares a module-level constant, not a local",
                    "write `let` for a local that never changes, or move the `const` out of the function",
                    span,
                    "let",
                );
                self.rewrite_token(start, Token::Let);
                true
            }
            Some(Token::Fn) if next.is_some_and(Self::is_ident_token) => {
                self.error_with_hint(
                    "a function cannot be declared inside another function".to_string(),
                    "move it to the top level, or bind a closure: `let double = |x: i64| x * 2;`",
                );
                self.skip_refused_block_statement();
                true
            }
            Some(&Token::Identifier(word)) => {
                self.refuse_foreign_control_flow(word) || self.refuse_foreign_local(word)
            }
            _ => false,
        }
    }

    /// Refuse a control-flow word Hew does not have, with its whole statement.
    fn refuse_foreign_control_flow(&mut self, word: &str) -> bool {
        let start = self.pos;
        let span = self.peek_span();
        let next = self.peek_at(start + 1);
        let name_next = matches!(next, Some(Token::Identifier(_)));
        match word {
            "elif" | "elsif" | "elseif"
                if start.checked_sub(1).and_then(|at| self.peek_at(at))
                    == Some(&Token::RightBrace) =>
            {
                self.refuse_spelling(
                    &format!("Hew writes `else if`, not `{word}`"),
                    "write `else if condition { ... }`",
                    span,
                    "else if",
                );
                self.skip_refused_block_statement();
                while self.eat(&Token::Else) {
                    self.skip_refused_block_statement();
                }
                true
            }
            "try" if next == Some(&Token::LeftBrace) => {
                self.error_with_hint(
                    "Hew has no `try` or `catch`".to_string(),
                    "a call that can fail returns a `Result`: pass the failure on with `call()?`, or recover with `call() handle error { ... }` or `match`",
                );
                self.skip_refused_block_statement();
                while matches!(
                    self.peek(),
                    Some(Token::Identifier("catch" | "except" | "finally"))
                ) {
                    self.skip_refused_block_statement();
                }
                true
            }
            "do" if next == Some(&Token::LeftBrace) => {
                self.error_with_hint(
                    "Hew has no `do` loop".to_string(),
                    "write `loop { ... if done { break; } }`",
                );
                self.skip_refused_block_statement();
                if self.peek() == Some(&Token::While) {
                    self.skip_refused_block_statement();
                }
                true
            }
            "unless" | "until"
                if self.next_on_same_line()
                    && !matches!(next, Some(Token::Dot | Token::Equal | Token::Semicolon))
                    && self.opens_block_before_semicolon() =>
            {
                let hew = if word == "unless" { "if" } else { "while" };
                self.error_with_hint(
                    format!("Hew has no `{word}`"),
                    format!("write `{hew} !(condition) {{ ... }}`"),
                );
                self.skip_refused_block_statement();
                while self.eat(&Token::Else) {
                    self.skip_refused_block_statement();
                }
                true
            }
            "foreach"
                if (name_next || next == Some(&Token::LeftParen))
                    && self.opens_block_before_semicolon() =>
            {
                self.refuse_spelling(
                    "Hew writes `for`, not `foreach`",
                    "write `for item in items { ... }`",
                    span,
                    "for",
                );
                self.rewrite_token(start, Token::For);
                true
            }
            "switch" | "when" | "case"
                if !matches!(next, Some(Token::Dot | Token::Equal | Token::Semicolon))
                    && self.opens_block_before_semicolon() =>
            {
                self.error_with_hint(
                    format!("Hew has no `{word}` statement"),
                    "write `match value { 1 => ..., 2 => ..., _ => ... }`",
                );
                self.skip_refused_block_statement();
                true
            }
            "throw" | "raise" if self.next_starts_operand() => {
                self.error_with_hint(
                    format!("Hew has no exceptions, so no `{word}`"),
                    "declare the failure, as in `fn load() -> i64 fails string`, and leave with `return error \"reason\";`",
                );
                self.skip_refused_block_statement();
                true
            }
            _ => false,
        }
    }

    /// Refuse a local declared by its type or by `:=`, and a call without
    /// parentheses.
    fn refuse_foreign_local(&mut self, word: &'src str) -> bool {
        let start = self.pos;
        let span = self.peek_span();
        let next = self.peek_at(start + 1);
        let after = self.peek_at(start + 2);
        let name_next = matches!(next, Some(Token::Identifier(_)));
        if matches!(
            next,
            Some(Token::StringLit(_) | Token::InterpolatedString(_))
        ) && self.next_on_same_line()
        {
            let hint = if matches!(word, "print" | "echo" | "puts" | "printf" | "say") {
                "write `println(\"...\");`".to_string()
            } else {
                format!("write `{word}(\"...\");`")
            };
            self.error_with_hint(
                "a call needs parentheses around its arguments".to_string(),
                hint,
            );
            self.skip_refused_block_statement();
            return true;
        }
        if LEADING_LOCAL_TYPES.contains(&word)
            && name_next
            && matches!(after, Some(Token::Equal | Token::Semicolon))
        {
            let hint = if PRIMITIVE_TYPES.contains(&word) {
                format!("write `let name: {word} = ...;`, or `var` if it changes")
            } else {
                "write `let name = ...;`, or `var` if it changes; the type is inferred".to_string()
            };
            self.error_with_fix(
                "a local is declared with `let` or `var`",
                span.clone(),
                hint,
                DiagnosticFix::replace(
                    "Declare it with `let`",
                    span,
                    "let",
                    Applicability::MaybeIncorrect,
                ),
            );
            self.rewrite_token(start, Token::Let);
            return true;
        }
        if next == Some(&Token::Colon)
            && after == Some(&Token::Equal)
            && self.tokens[start + 1].1.end == self.tokens[start + 2].1.start
        {
            let operator = self.tokens[start + 1].1.start..self.tokens[start + 2].1.end;
            self.error_with_fix(
                "Hew has no `:=`",
                operator.clone(),
                format!("write `let {word} = ...;`, or `var` if it changes"),
                DiagnosticFix::replace(
                    "Declare it with `let`",
                    span.start..operator.end,
                    format!("let {word} ="),
                    Applicability::MaybeIncorrect,
                ),
            );
            // `x : =` becomes `let x =` in the same three places.
            self.rewrite_token(start, Token::Let);
            self.rewrite_token(start + 1, Token::Identifier(word));
            self.tokens[start + 1].1 = span;
            return true;
        }
        false
    }

    /// Step over a `)` or `]` that no bracket before it opened, where a
    /// statement should end.
    pub(crate) fn refuse_unmatched_close(&mut self) -> Option<Span> {
        let (close, opener) = match self.peek()? {
            Token::RightParen => (")", "("),
            Token::RightBracket => ("]", "["),
            _ => return None,
        };
        if self.errors.len() > SCANNED_ERRORS {
            return None;
        }
        let mut open = 0usize;
        for (token, _) in &self.tokens[..self.pos] {
            match token {
                Token::LeftParen | Token::LeftBracket => open += 1,
                Token::RightParen | Token::RightBracket => open = open.saturating_sub(1),
                _ => {}
            }
        }
        if open > 0 || self.peek_at(self.pos + 1) != Some(&Token::Semicolon) {
            return None;
        }
        let span = self.peek_span();
        self.error_with_fix(
            format!("unmatched `{close}`"),
            span.clone(),
            format!("no `{opener}` is open here; remove this `{close}`"),
            DiagnosticFix::replace(
                format!("Remove `{close}`"),
                span,
                "",
                Applicability::MaybeIncorrect,
            ),
        );
        self.advance();
        let end = self.peek_span();
        self.advance();
        Some(end)
    }

    /// Read `let x := 5` as `let x = 5`, reporting the `:=`.
    pub(crate) fn refuse_walrus(&mut self) {
        if self.peek() != Some(&Token::Colon) || self.peek_at(self.pos + 1) != Some(&Token::Equal) {
            return;
        }
        let span = self.peek_span().start..self.tokens[self.pos + 1].1.end;
        self.refuse_spelling(
            "Hew has no `:=`",
            "write `=`; the type is inferred",
            span,
            "=",
        );
        self.advance();
    }

    /// Read `=>` or `:` before a function's return type as `->`.
    pub(crate) fn refuse_foreign_return_mark(&mut self) -> bool {
        let written = match self.peek() {
            Some(Token::FatArrow) => "=>",
            Some(Token::Colon) => ":",
            _ => return false,
        };
        let before = self.pos.checked_sub(1).and_then(|at| self.peek_at(at));
        let types_next = matches!(
            self.peek_at(self.pos + 1),
            Some(Token::Identifier(_) | Token::LeftParen | Token::LeftBracket)
        );
        let body_follows = matches!(
            self.peek_at(self.pos + 2),
            Some(Token::LeftBrace | Token::Less | Token::Dot | Token::Semicolon)
        );
        if before != Some(&Token::RightParen) || !types_next || !body_follows {
            return false;
        }
        let span = self.peek_span();
        self.refuse_spelling(
            &format!("a return type follows `->`, not `{written}`"),
            "write `fn name(value: Type) -> Type`",
            span,
            if written == ":" { " ->" } else { "->" },
        );
        self.advance();
        true
    }

    /// Read `Vec[i64]` as `Vec<i64>`, reporting the brackets.
    #[expect(
        clippy::option_option,
        reason = "None is a failed parse; Some(None) is a type without arguments"
    )]
    pub(crate) fn refuse_bracketed_type_args(
        &mut self,
        context: TypeParseContext,
    ) -> Option<Option<Vec<Spanned<TypeExpr>>>> {
        let open = self.peek_span();
        if self.peek() != Some(&Token::LeftBracket) || open.start != self.last_token_end {
            return Some(None);
        }
        self.advance();
        let mut args = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightBracket) {
            args.push(self.parse_type_with_context(context)?);
            if !self.eat(&Token::Comma) {
                break;
            }
        }
        let close = self.peek_span();
        self.expect(&Token::RightBracket)?;
        let edit = |span: Span, text: &str| TextEdit {
            span: span.into(),
            new_text: text.to_string(),
        };
        let mut fix = DiagnosticFix::replace(
            "Write `<...>`",
            open.clone(),
            "<",
            Applicability::MachineApplicable,
        );
        fix.edits.push(edit(close.clone(), ">"));
        self.error_with_fix(
            "type arguments are written `<...>`, not `[...]`",
            open.start..close.end,
            "write them as in `Vec<i64>`",
            fix,
        );
        Some(Some(args))
    }

    /// Refuse `fn(x: i64) -> i64 { ... }` as a value and step over it.
    pub(crate) fn refuse_fn_expression(&mut self) -> Expr {
        self.error_with_hint(
            "a function value is written with `|...|`, not `fn`".to_string(),
            "write `|x: i64| x * 2`",
        );
        let mut depth = 0usize;
        while let Some(token) = self.peek() {
            match token {
                Token::LeftParen | Token::LeftBrace | Token::LeftBracket => depth += 1,
                Token::RightBrace if depth == 1 => {
                    self.advance();
                    break;
                }
                Token::RightParen | Token::RightBrace | Token::RightBracket if depth > 0 => {
                    depth -= 1;
                }
                Token::RightParen
                | Token::RightBrace
                | Token::RightBracket
                | Token::Semicolon
                | Token::Comma
                    if depth == 0 =>
                {
                    break;
                }
                _ => {}
            }
            self.advance();
        }
        Expr::Tuple(Vec::new())
    }

    fn next_on_same_line(&self) -> bool {
        let (Some((_, this)), Some((_, next))) =
            (self.tokens.get(self.pos), self.tokens.get(self.pos + 1))
        else {
            return false;
        };
        !self.source_text(this.end..next.start).contains('\n')
    }

    fn next_starts_operand(&self) -> bool {
        self.next_on_same_line()
            && matches!(
                self.peek_at(self.pos + 1),
                Some(Token::StringLit(_) | Token::InterpolatedString(_) | Token::Identifier(_))
            )
    }

    /// Whether the statement at the cursor reaches a `{` before a `;` or `}`.
    fn opens_block_before_semicolon(&self) -> bool {
        self.tokens[self.pos + 1..]
            .iter()
            .find_map(|(token, _)| match token {
                Token::LeftBrace => Some(true),
                Token::Semicolon | Token::RightBrace => Some(false),
                _ => None,
            })
            .unwrap_or(false)
    }

    /// Report a parameter without a type and step over it, so the parameters
    /// after it are still read.
    pub(crate) fn refuse_untyped_parameter(&mut self, name: &str, name_span: &Span) {
        let second = match self.peek() {
            Some(Token::Identifier(second)) => Some((*second, self.peek_span())),
            _ => None,
        };
        let Some((second, second_span)) = second else {
            self.error_at_with_hint(
                format!("parameter `{name}` needs a type"),
                name_span.clone(),
                format!("write `{name}: Type`, as in `{name}: i64`"),
            );
            return;
        };
        self.advance();
        // `i64 a` names the type first and `a i64` last; a primitive type
        // shows which one it is.
        let (parameter, ty) = if PRIMITIVE_TYPES.contains(&second) {
            (name, second)
        } else {
            (second, name)
        };
        let applicability = if PRIMITIVE_TYPES.contains(&ty) {
            Applicability::MachineApplicable
        } else {
            Applicability::MaybeIncorrect
        };
        let span = name_span.start..second_span.end;
        let written = format!("{parameter}: {ty}");
        self.error_with_fix(
            "a parameter is written `name: Type`",
            span.clone(),
            format!("write `{written}`"),
            DiagnosticFix::replace(format!("Write `{written}`"), span, written, applicability),
        );
    }

    /// Read `:` or `->` where a match arm needs `=>`, reporting it once.
    pub(crate) fn refuse_foreign_arm_arrow(&mut self) -> bool {
        let written = match self.peek() {
            Some(Token::Equal) => "=",
            Some(Token::Colon) => ":",
            Some(Token::Arrow) => "->",
            _ => return false,
        };
        let span = self.peek_span();
        self.advance();
        self.refuse_spelling(
            &format!("a match arm is written `pattern => value`, not with `{written}`"),
            "write `=>` between the pattern and its value",
            span,
            "=>",
        );
        true
    }

    /// Refuse an unknown word where a supervisor clause names a policy, and
    /// step over it.
    pub(crate) fn refuse_policy_word(&mut self, clause: &str, policies: &str) {
        let span = self.peek_span();
        if let Some(Token::Identifier(word)) = self.peek() {
            let message = format!("`{word}` is not a supervisor `{clause}:` policy");
            self.advance();
            self.error_at_with_hint(message, span, format!("use {policies}"));
        } else {
            self.error_at_with_hint(
                format!("supervisor `{clause}:` needs a policy"),
                span,
                format!("use {policies}"),
            );
        }
    }

    /// Refuse a token that starts no actor member and step over it.
    pub(crate) fn refuse_actor_member(&mut self) {
        let span = self.peek_span();
        if self.peek() == Some(&Token::Pub) && self.peek_at(self.pos + 1) == Some(&Token::Fn) {
            let hint = "write `receive fn` for a handler other code can call, or `fn` for a helper only the actor calls";
            self.refuse_spelling("an actor's functions take no `pub`", hint, span, "receive");
        } else {
            let found = self.found_text();
            self.error_at_with_hint(
                format!("expected an actor member, found {found}"),
                span,
                "an actor body holds `let` and `var` state, `init`, `receive fn` handlers and `fn` helpers",
            );
        }
        self.advance();
    }

    /// Refuse the header of a C `for (init; test; step)` loop.
    pub(crate) fn refuse_c_for_header(&mut self) -> bool {
        if self.peek() != Some(&Token::LeftParen) {
            return false;
        }
        let mut depth = 0usize;
        let mut semicolons = 0usize;
        let mut foreach = false;
        let mut close = None;
        for (index, (token, _)) in self.tokens.iter().enumerate().skip(self.pos) {
            match token {
                Token::LeftParen | Token::LeftBracket => depth += 1,
                Token::RightParen | Token::RightBracket => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        close = Some(index);
                        break;
                    }
                }
                Token::Semicolon if depth == 1 => semicolons += 1,
                Token::Identifier("of") if depth == 1 => foreach = true,
                Token::LeftBrace | Token::RightBrace => break,
                _ => {}
            }
        }
        let Some(close) = close else { return false };
        let hint = match (semicolons, foreach) {
            (2, _) => "count with a range: `for i in 0..n { ... }`; for any other step use `while`",
            (0, true) => "write `for item in items { ... }`",
            _ => return false,
        };
        let span = self.peek_span().start..self.tokens[close].1.end;
        self.error_at_with_hint(
            "a `for` loop is written `for item in items`".to_string(),
            span,
            hint,
        );
        self.pos = close;
        self.advance();
        true
    }
}
