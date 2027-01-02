//! Shared cursor, token-advance, lookahead, error-recording, and recovery
//! primitives — the `impl Parser` methods every grammar area calls.

#[allow(
    clippy::wildcard_imports,
    reason = "grammar-area submodules share the parent parser namespace via the split"
)]
use super::*;

/// Longest source line a legacy-syntax diagnostic quotes in full.
const LEGACY_QUOTE_MAX: usize = 160;

impl<'src> Parser<'src> {
    #[must_use]
    pub fn new(source: &'src str) -> Self {
        Self::from_tokens(source, 0, Arc::default(), &hew_lexer::lex(source))
    }

    /// Parse text from inside a file (generated source, a macro fragment or
    /// an f-string interpolation) with the contexts assigned by its expander.
    /// Every token span is shifted by `offset`, so spans and errors refer to
    /// the original source.
    #[must_use]
    pub fn with_contexts(source: &'src str, offset: usize, contexts: Arc<TokenContexts>) -> Self {
        Self::from_tokens(source, offset, contexts, &hew_lexer::lex_fragment(source))
    }

    /// A parser over `raw_tokens`, lexed from `source`: a whole file for
    /// [`Parser::new`], text from inside one otherwise.
    pub(super) fn from_tokens(
        source: &'src str,
        offset: usize,
        contexts: Arc<TokenContexts>,
        raw_tokens: &[(Token<'src>, hew_lexer::Span)],
    ) -> Self {
        let mut errors = Vec::new();
        let mut tokens = Vec::new();
        for (index, (mut t, s)) in raw_tokens.iter().cloned().enumerate() {
            let span = (s.start + offset)..(s.end + offset);
            if let Token::Error(reason) = t {
                push_lex_refusal(&mut errors, reason, &source[s.start..s.end], span.clone());
                // A refused literal still stands where a literal was written,
                // so the rest of the statement parses without a cascade.
                match recovery_literal(reason) {
                    Some(stand_in) => t = stand_in,
                    None => continue,
                }
            }

            if matches!(t, Token::DoubleColon)
                && extend_legacy_separator_run(
                    source,
                    &mut errors,
                    raw_tokens.get(index + 1).map(|(token, _)| token),
                    &(s.start..s.end),
                    &span,
                )
            {
                t = Token::Dot;
            } else if matches!(t, Token::DoubleColon) {
                let next = raw_tokens.get(index + 1).map(|(token, _)| token);
                errors.push(legacy_separator_error(
                    source,
                    &(s.start..s.end),
                    next,
                    &span,
                ));

                // Preserve parser recovery without retaining a successful legacy production:
                // `::<` disappears before generic application, while ordinary separators become
                // dots. The recorded hard error still makes the parse fail closed.
                if matches!(next, Some(Token::Less)) {
                    continue;
                }
                t = Token::Dot;
            }

            tokens.push((t, span));
        }
        let refused_characters = errors
            .iter()
            .filter(|error| {
                matches!(error.kind, ParseDiagnosticKind::InvalidToken)
                    && !error.message.starts_with("unterminated")
            })
            .map(|error| error.span.clone())
            .collect();
        Self {
            tokens,
            pos: 0,
            plain_doc_until: 0,
            errors,
            contextual_keyword_starts: Vec::new(),
            recovered_spans: Vec::new(),
            depth: Rc::new(Cell::new(0)),
            depth_error: None,
            unfinished_expr: None,
            unclosed_body: None,
            refused_names: Vec::new(),
            refused_characters,
            angle_mutations: Vec::new(),
            allow_implicit_self_params: false,
            struct_literal_rule: Rc::new(Cell::new(StructLiteralRule::Allowed)),
            block_arm_body: Rc::new(Cell::new(false)),
            statement_block: Cell::new(false),
            source,
            source_offset: offset,
            contexts,
            fragments: FragmentInputs::default(),
            expander: None,
            macro_source: std::path::PathBuf::new(),
            last_token_end: offset,
        }
    }

    // ── Helpers ──
    pub(crate) fn ident_at(&self, spelling: &str, span: &Span) -> Ident {
        Ident {
            name: hew_lexer::Symbol::intern(spelling),
            ctx: self.contexts.at(span),
        }
    }

    /// Whether the current token starts on the same line the previous token
    /// ends on.
    pub(crate) fn peek_on_same_line(&self) -> bool {
        let (Some((_, previous)), Some((_, next))) = (
            self.tokens.get(self.pos.wrapping_sub(1)),
            self.tokens.get(self.pos),
        ) else {
            return false;
        };
        self.source
            .get(previous.end - self.source_offset..next.start - self.source_offset)
            .is_some_and(|between| !between.contains('\n'))
    }

    pub(crate) fn peek(&self) -> Option<&Token<'src>> {
        self.tokens.get(self.pos).map(|(t, _)| t)
    }

    pub(crate) fn peek_span(&self) -> Span {
        self.tokens
            .get(self.pos)
            .map_or(self.last_token_end..self.last_token_end, |(_, s)| s.clone())
    }

    pub(crate) fn advance(&mut self) -> Option<(Token<'src>, Span)> {
        if self.pos < self.tokens.len() {
            let tok = self.tokens[self.pos].clone();
            self.last_token_end = tok.1.end;
            self.pos += 1;
            Some(tok)
        } else {
            None
        }
    }

    pub(crate) fn advance_contextual_keyword(&mut self) {
        if let Some((_, span)) = self.advance() {
            self.contextual_keyword_starts.push(span.start);
        }
    }

    pub(crate) fn expect(&mut self, expected: &Token<'_>) -> Option<Span> {
        if let Some(tok) = self.peek() {
            if std::mem::discriminant(tok) == std::mem::discriminant(expected) {
                let Some((_, span)) = self.advance() else {
                    self.error_unexpected_eof(expected);
                    return None;
                };
                return Some(span);
            }
        }
        if self.after_unfinished_expr()
            && matches!(
                expected,
                Token::RightParen | Token::RightBracket | Token::Semicolon
            )
        {
            return Some(self.last_token_end..self.last_token_end);
        }
        if matches!(expected, Token::Semicolon) {
            if let Some(span) = self
                .refuse_unmatched_close()
                .or_else(|| self.supply_missing_semicolon())
            {
                return Some(span);
            }
        }
        if matches!(expected, Token::RightBrace) {
            if self.at_margin_declaration() {
                return Some(self.supply_missing_close());
            }
            if self.at_end() {
                if let Some(hint) = self.unclosed_brace_hint() {
                    self.error_unexpected_token_with_hint("`}`", "end of file", hint);
                    return None;
                }
            }
        }
        let found = self.found_text();
        // Add a hint when a semicolon is expected but a statement keyword follows
        if matches!(expected, Token::Semicolon) && self.peek_starts_stmt() {
            self.error_unexpected_token_with_hint(
                format!("{expected}"),
                &found,
                "add `;` at the end of the previous statement",
            );
        } else {
            self.error_unexpected_token(format!("{expected}"), &found);
        }
        None
    }

    /// The current token as a diagnostic names it.
    pub(crate) fn found_text(&self) -> String {
        self.peek()
            .map_or_else(|| "end of file".to_string(), ToString::to_string)
    }

    /// Whether the parser stands where an unfinished expression was reported.
    pub(crate) fn after_unfinished_expr(&self) -> bool {
        self.unfinished_expr == Some(self.pos)
    }

    /// Whether the current token begins a statement and no expression.
    pub(crate) fn peek_starts_statement_only(&self) -> bool {
        matches!(
            self.peek(),
            Some(
                Token::Let
                    | Token::Var
                    | Token::For
                    | Token::While
                    | Token::Loop
                    | Token::Defer
                    | Token::Fn
            )
        )
    }

    /// Take a body's closing `}`. A body the input ends in is reported and keeps
    /// what it holds.
    pub(crate) fn close_body(&mut self) -> Option<()> {
        (self.expect(&Token::RightBrace).is_some() || self.at_end()).then_some(())
    }

    pub(crate) fn eat(&mut self, expected: &Token<'_>) -> bool {
        if let Some(tok) = self.peek() {
            if std::mem::discriminant(tok) == std::mem::discriminant(expected) {
                self.advance();
                return true;
            }
        }
        false
    }

    /// Finish a bodyless declaration member. Recover so punctuation migration
    /// can print the same AST in the current spelling.
    pub(crate) fn expect_member_terminator(&mut self, what: &str) {
        if self.eat(&Token::Semicolon) {
            if self.peek() == Some(&Token::Semicolon) {
                let span = self.peek_span();
                self.error_at_with_kind_and_hint(
                    "unnecessary second semicolon".to_string(),
                    span,
                    "remove this separator",
                    ParseDiagnosticKind::SeparatorAfterBody,
                );
                self.advance();
            }
            return;
        }
        let comma = self.peek() == Some(&Token::Comma);
        let end = self.last_token_end;
        let span = if comma { self.peek_span() } else { end..end };
        let article = if matches!(what, "event" | "emission") {
            "an"
        } else {
            "a"
        };
        self.error_at_with_kind_and_hint(
            if comma {
                format!("{article} {what} ends with `;`, not `,`")
            } else {
                format!("{article} {what} ends with `;`")
            },
            span,
            if comma {
                "replace `,` with `;`"
            } else {
                "insert `;` after it"
            },
            ParseDiagnosticKind::MemberTerminator,
        );
        if comma {
            self.advance();
        }
    }

    /// A closing brace already ends a bodied member or arm.
    pub(crate) fn refuse_mark_after_body(&mut self) {
        if matches!(self.peek(), Some(Token::Comma | Token::Semicolon)) {
            let span = self.peek_span();
            let mark = if self.peek() == Some(&Token::Comma) {
                ","
            } else {
                ";"
            };
            self.error_at_with_kind_and_hint(
                format!("`}}` ends this member; remove the `{mark}`"),
                span,
                "remove this separator",
                ParseDiagnosticKind::SeparatorAfterBody,
            );
            self.advance();
        }
    }

    /// Report an arm written `pattern => x += 1` and skip the assignment, so
    /// the arms after it still parse.
    fn refuse_assignment_arm(&mut self, body_start: usize) -> bool {
        use crate::diagnostic::{Applicability, DiagnosticFix, TextEdit};
        let operator = self.peek_span();
        if !self.eat(&Token::Equal) && self.parse_compound_assign_op().is_none() {
            return false;
        }
        let fixes = self
            .parse_expr()
            .map(|(_, value)| {
                let mut fix = DiagnosticFix::replace(
                    "Put the assignment in braces",
                    body_start..body_start,
                    "{ ",
                    Applicability::MachineApplicable,
                );
                fix.edits.push(TextEdit {
                    span: (value.end..value.end).into(),
                    new_text: "; }".to_string(),
                });
                fix
            })
            .into_iter()
            .collect();
        self.push_error(ParseError {
            fixes,
            message: "an assignment is a statement, not the value of an arm".to_string(),
            span: operator,
            hint: Some("put it in braces, as in `{ total += 1; }`".to_string()),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::Other,
        });
        true
    }

    /// `body_start` is where the arm's body begins.
    pub(crate) fn expect_arm_separator(&mut self, body_is_block: bool, body_start: usize) {
        if !body_is_block && self.refuse_assignment_arm(body_start) {
            self.eat(&Token::Comma);
        } else if body_is_block {
            self.eat(&Token::Comma);
            self.refuse_mark_after_body();
        } else if self.peek() == Some(&Token::RightBrace) || self.eat(&Token::Comma) {
            // A final comma is optional in a list.
        } else {
            let semicolon = self.peek() == Some(&Token::Semicolon);
            let span = if semicolon {
                self.peek_span()
            } else {
                let end = self.last_token_end;
                end..end
            };
            self.error_at_with_kind_and_hint(
                if semicolon {
                    "arms are separated by `,`, not `;`"
                } else {
                    "missing `,` between arms"
                }
                .to_string(),
                span,
                if semicolon {
                    "replace `;` with `,`"
                } else {
                    "end the arm with `,`"
                },
                ParseDiagnosticKind::ListSeparator,
            );
            if semicolon {
                self.advance();
            }
        }
    }

    /// Returns true if the current token could start a new statement.
    pub(crate) fn peek_starts_stmt(&self) -> bool {
        matches!(
            self.peek(),
            Some(
                Token::Let
                    | Token::Var
                    | Token::If
                    | Token::For
                    | Token::While
                    | Token::Loop
                    | Token::Return
                    | Token::Break
                    | Token::Continue
                    | Token::Defer
                    | Token::Spawn
                    | Token::Import
                    | Token::Fn
            )
        )
    }

    /// Whether the current token opens a block-like expression that ends its
    /// statement at the closing `}`: a block (not a map literal), `unsafe`,
    /// `with`, `scope`, `select`, `fork { }`, `gen { }` or a lambda `actor`.
    pub(crate) fn peek_opens_statement_block(&self) -> bool {
        match self.peek() {
            Some(Token::Unsafe | Token::With | Token::Scope | Token::Select) => true,
            Some(Token::Fork | Token::Gen) => self.peek_at(self.pos + 1) == Some(&Token::LeftBrace),
            Some(Token::Actor) => {
                matches!(
                    self.peek_at(self.pos + 1),
                    Some(Token::Pipe | Token::PipePipe | Token::Move)
                )
            }
            Some(Token::LeftBrace) => !self.peek_opens_map_literal(),
            _ => false,
        }
    }

    /// Whether the `{` at the cursor opens a map literal (`{"k": v}`).
    pub(crate) fn peek_opens_map_literal(&self) -> bool {
        matches!(self.peek_at(self.pos + 1), Some(Token::StringLit(_)))
            && self.peek_at(self.pos + 2) == Some(&Token::Colon)
    }

    pub(crate) fn at_end(&self) -> bool {
        self.pos >= self.tokens.len()
    }

    /// Peek at the token at an absolute position in the token stream.
    pub(crate) fn peek_at(&self, index: usize) -> Option<&Token<'src>> {
        self.tokens.get(index).map(|(t, _)| t)
    }

    /// Whether the current position is a contextual `clone <operand>` prefix.
    ///
    /// Recognize a contextual value prefix followed by an operand. Method and
    /// function uses keep their ordinary spelling: `x.clone()` and `clone(x)`
    /// remain calls, while `clone x.field` duplicates the postfix chain.
    pub(crate) fn peek_is_value_prefix(&self, prefix: &str) -> bool {
        matches!(self.peek(), Some(Token::Identifier(name)) if *name == prefix)
            && self
                .peek_at(self.pos + 1)
                .is_some_and(token_begins_clone_operand)
    }

    /// Ordinary expressions rooted at a binding named `error` take priority
    /// over the contextual failure-return marker, in either return position,
    /// except that `return error .Variant` names a variant of the function's
    /// error type. `return error.field`, written attached, is refused: after
    /// `return`, `error` begins an error return.
    pub(crate) fn eat_error_return_marker(&mut self) -> bool {
        if !matches!(self.peek(), Some(Token::Identifier("error"))) {
            return false;
        }
        let Some(next) = self.peek_at(self.pos + 1) else {
            return false;
        };
        if matches!(next, Token::Dot) {
            let marker = self.peek_span();
            let dot = self.tokens[self.pos + 1].1.clone();
            if marker.end == dot.start {
                self.error_at_with_hint(
                    "`return error.` reads a binding named `error`, but after `return` the word \
                     `error` begins an error return"
                        .to_string(),
                    marker.start..dot.end,
                    "rename the binding, or write `return error .Variant(..)` for a variant of \
                     the error type",
                );
            }
            self.advance_contextual_keyword();
            return true;
        }
        if infix_bp(next).is_some()
            || matches!(
                next,
                Token::Semicolon
                    | Token::RightBrace
                    | Token::RightParen
                    | Token::RightBracket
                    | Token::Comma
                    | Token::Else
                    | Token::LeftParen
                    | Token::LeftBracket
                    | Token::Question
                    | Token::QuestionQuestion
                    | Token::As
                    | Token::Identifier("handle")
            )
        {
            return false;
        }
        self.advance_contextual_keyword();
        true
    }

    /// Whether the current position begins a `consume <param>` modifier inside a
    /// parameter list. `consume` is a contextual keyword (lexed as an ordinary
    /// identifier, like `clone`): it carries the by-move modifier meaning only
    /// when it *leads* a parameter declaration — i.e. it is immediately followed
    /// by `var`, the receiver `self`, or the parameter name (another
    /// identifier). A bare `consume:` / `consume,` / `consume)` is an ordinary
    /// parameter *named* `consume`, so `fn f(consume: T)`, `x.consume()`, and
    /// `fn consume(...)` are all unaffected. The adjacency check is
    /// precedence-free: two adjacent identifiers (`consume name`) were never a
    /// valid single parameter before, so repurposing the lead identifier cannot
    /// change the meaning of any previously valid program.
    pub(crate) fn peek_is_consume_param_modifier(&self) -> bool {
        matches!(self.peek(), Some(Token::Identifier(name)) if *name == "consume")
            && self
                .peek_at(self.pos + 1)
                .is_some_and(|token| matches!(token, Token::Var) || Self::is_ident_token(token))
    }

    /// Check whether the current token starts with `>` (i.e. is `>`, `>>`, `>=`, or `>>=`).
    /// Used in type-argument / type-parameter parsing so that `Vec<Vec<i32>>`
    /// works without requiring a space before `>>`.
    pub(crate) fn at_closing_angle(&self) -> bool {
        matches!(
            self.peek(),
            Some(
                Token::Greater
                    | Token::GreaterGreater
                    | Token::GreaterEqual
                    | Token::GreaterGreaterEqual
            )
        )
    }

    /// Consume a single `>` from the current token, splitting compound tokens
    /// (`>>`, `>=`, `>>=`) as needed.  Returns `true` if a `>` was consumed.
    pub(crate) fn eat_closing_angle(&mut self) -> bool {
        let Some((tok, span)) = self.tokens.get(self.pos) else {
            return false;
        };
        match tok {
            Token::Greater => {
                // Update last_token_end before advancing so peek_span() at EOF
                // returns the position immediately after the `>` we just consumed.
                // This is the same invariant that advance() maintains; but
                // eat_closing_angle bypasses advance() to avoid re-cloning.
                self.last_token_end = span.end;
                self.pos += 1;
                true
            }
            Token::GreaterGreater => {
                // `>>` → consume first `>`, leave `>` for the outer context.
                // mid is the byte just past the first `>`.
                self.angle_mutations
                    .push((self.pos, self.tokens[self.pos].clone()));
                let mid = span.start + 1;
                let remaining_span = mid..span.end;
                // last use of `span`; NLL ends the borrow here.
                self.last_token_end = mid;
                self.tokens[self.pos] = (Token::Greater, remaining_span);
                true
            }
            Token::GreaterEqual => {
                // `>=` → consume `>`, leave `=`
                self.angle_mutations
                    .push((self.pos, self.tokens[self.pos].clone()));
                let mid = span.start + 1;
                let remaining_span = mid..span.end;
                self.last_token_end = mid;
                self.tokens[self.pos] = (Token::Equal, remaining_span);
                true
            }
            Token::GreaterGreaterEqual => {
                // `>>=` → consume first `>`, leave `>=`
                self.angle_mutations
                    .push((self.pos, self.tokens[self.pos].clone()));
                let mid = span.start + 1;
                let remaining_span = mid..span.end;
                self.last_token_end = mid;
                self.tokens[self.pos] = (Token::GreaterEqual, remaining_span);
                true
            }
            _ => false,
        }
    }

    pub(crate) fn error(&mut self, message: String) {
        let span = self.peek_span();
        self.error_at(message, span);
    }

    /// Record `error`, unless the parser is at the end of input and has
    /// already reported there: every construct still open then fails at the
    /// same place, and the first report says it.
    pub(crate) fn push_error(&mut self, error: ParseError) {
        if self.at_end()
            && self
                .errors
                .last()
                .is_some_and(|last| last.span == error.span)
        {
            return;
        }
        // An unterminated string or character literal runs to the end of its
        // line and takes any closing delimiters there with it, so whatever is
        // still open at the end of the file follows from that one mistake.
        if self.at_end()
            && self.errors.iter().any(|earlier| {
                earlier.message.starts_with("unterminated string literal")
                    || earlier
                        .message
                        .starts_with("unterminated character literal")
            })
        {
            return;
        }
        if self.follows_refused_character(&error) {
            return;
        }
        self.errors.push(error);
    }

    pub(crate) fn error_at(&mut self, message: String, span: Span) {
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint: None,
            severity: Severity::Error,
            kind: ParseDiagnosticKind::Other,
        });
    }

    pub(crate) fn error_with_hint(&mut self, message: String, hint: impl Into<String>) {
        let span = self.peek_span();
        self.error_at_with_hint(message, span, hint);
    }

    /// A tuple has no one-element form: `(x,)` would otherwise read as `x`
    /// while looking like a tuple whose `.0` does not exist.
    pub(crate) fn refuse_one_element_tuple(&mut self, trailing_comma: Option<Span>, what: &str) {
        if let Some(span) = trailing_comma {
            self.error_at_with_hint(
                "a tuple has two or more elements; there is no one-element tuple".to_string(),
                span,
                format!("remove the `,` to write the {what} in parentheses"),
            );
        }
    }

    pub(crate) fn error_at_with_hint(
        &mut self,
        message: String,
        span: Span,
        hint: impl Into<String>,
    ) {
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint: Some(hint.into()),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::Other,
        });
    }

    /// The source text of an absolute span, or `""` outside this source.
    pub(crate) fn source_text(&self, span: Span) -> &'src str {
        span.start
            .checked_sub(self.source_offset)
            .zip(span.end.checked_sub(self.source_offset))
            .and_then(|(start, end)| self.source.get(start..end))
            .unwrap_or("")
    }

    pub(crate) fn error_at_with_kind_and_hint(
        &mut self,
        message: String,
        span: Span,
        hint: impl Into<String>,
        kind: ParseDiagnosticKind,
    ) {
        use crate::diagnostic::{Applicability, DiagnosticFix};
        let replacement = match kind {
            ParseDiagnosticKind::LegacyPrivateCapture => {
                Some(("Remove inferred capture annotation", ""))
            }
            ParseDiagnosticKind::MemberTerminator => Some(("Insert `;` separator", ";")),
            ParseDiagnosticKind::ListSeparator => Some(("Insert `,` separator", ",")),
            ParseDiagnosticKind::SeparatorAfterBody => Some(("Remove extra separator", "")),
            ParseDiagnosticKind::ActorFieldBinding => {
                Some(("Declare immutable actor state", "let "))
            }
            _ => None,
        };
        let fixes = replacement
            .into_iter()
            .map(|(title, text)| {
                DiagnosticFix::replace(title, span.clone(), text, Applicability::MachineApplicable)
            })
            .collect();
        self.push_error(ParseError {
            fixes,
            message,
            span,
            hint: Some(hint.into()),
            severity: Severity::Error,
            kind,
        });
    }

    pub(crate) fn error_closure_pipe_syntax(
        &mut self,
        message: impl Into<String>,
        span: Span,
        hint: impl Into<String>,
    ) {
        self.push_error(ParseError {
            fixes: Vec::new(),
            message: message.into(),
            span,
            hint: Some(hint.into()),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::ClosurePipeSyntax,
        });
    }

    /// Record an `UnexpectedToken` diagnostic at the current position.
    pub(crate) fn error_unexpected_token(
        &mut self,
        expected: impl Into<String>,
        got: impl Into<String>,
    ) {
        let span = self.peek_span();
        self.error_unexpected_token_at(expected, got, span);
    }

    pub(crate) fn error_unexpected_token_at(
        &mut self,
        expected: impl Into<String>,
        got: impl Into<String>,
        span: Span,
    ) {
        let expected = expected.into();
        let got = got.into();
        let message = format!("expected {expected}, found {got}");
        let hint = if expected == "`{`" && self.peek() == Some(&Token::Equal) {
            Some("`=` assigns; compare with `==`".to_string())
        } else if expected == "`{`"
            && matches!(self.peek(), Some(Token::Identifier(_)))
            && self.pos.checked_sub(1).and_then(|at| self.peek_at(at)) == Some(&Token::RightParen)
        {
            Some("a function's body is in `{ ... }`, and its return type follows `->`".to_string())
        } else if expected == "`{`" && self.peek_starts_statement_only() {
            Some("open the block with `{` before this statement".to_string())
        } else if expected == "`:`" && self.peek() == Some(&Token::Equal) {
            Some("write the type, as in `const LIMIT: i64 = 5;`".to_string())
        } else {
            self.foreign_syntax_hint().map(str::to_string)
        };
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint,
            severity: Severity::Error,
            kind: ParseDiagnosticKind::UnexpectedToken { expected, got },
        });
    }

    /// Spellings carried over from other languages that leave the parser at
    /// the current token: name the Hew form instead of only the token.
    pub(crate) fn foreign_syntax_hint(&self) -> Option<&'static str> {
        let previous = self
            .pos
            .checked_sub(1)
            .and_then(|index| self.tokens.get(index))
            .map(|(token, _)| token);
        match (previous, self.peek()?) {
            (Some(Token::EqualEqual | Token::NotEqual), Token::Equal) => {
                Some("Hew compares with `==` and `!=`; there is no `===`")
            }
            (Some(Token::Identifier("new")), Token::Identifier(_)) => Some(
                "Hew has no `new`; build a record with `Name { field: value }`, or call its constructor, as in `Name.new(...)`",
            ),
            (Some(_), Token::Question) if self.peek_at(self.pos + 1).is_some_and(|next| {
                matches!(next, Token::RightParen | Token::Comma | Token::Semicolon | Token::Equal | Token::LeftBrace)
            }) => Some("an optional type is written `Option<Type>`"),
            (_, Token::Loop | Token::While | Token::For) => Some(
                "a loop has no value; declare a `var` before it and assign to that before `break`",
            ),
            (_, Token::Identifier("and")) => Some("Hew writes logical and as `&&`"),
            (_, Token::Identifier("or")) => Some("Hew writes logical or as `||`"),
            (Some(Token::Identifier("not")), _) => {
                Some("Hew negates a condition with `!`, as in `!done`")
            }
            (Some(Token::Bang), Token::LeftBracket)
                if matches!(
                    self.pos.checked_sub(2).and_then(|index| self.tokens.get(index)),
                    Some((Token::Identifier("vec"), _))
                ) =>
            {
                Some("Hew has no `vec!`; a list literal is `[1, 2, 3]`, as in `let v: Vec<i64> = [1, 2, 3];`")
            }
            (Some(Token::RightParen), Token::Colon) => {
                Some("a function's return type follows `->`, as in `fn f(x: i64) -> i64`")
            }
            (Some(Token::Question), _)
                if matches!(self.peek_at(self.pos + 1), Some(Token::Colon)) =>
            {
                Some("Hew has no `? :` operator; write `if condition { a } else { b }`")
            }
            (Some(Token::Plus), Token::Plus | Token::Semicolon)
            | (Some(Token::Minus), Token::Minus | Token::Semicolon)
                if self.previous_two_are_doubled_operator() =>
            {
                Some("Hew has no `++` or `--`; write `i += 1` or `i -= 1`")
            }
            _ => None,
        }
    }

    /// Whether the two tokens before the current one are `++` or `--`.
    fn previous_two_are_doubled_operator(&self) -> bool {
        let at = |back: usize| {
            self.pos
                .checked_sub(back)
                .and_then(|index| self.tokens.get(index))
                .map(|(token, _)| token)
        };
        matches!(
            (at(2), at(1), self.peek()),
            (_, Some(Token::Plus), Some(Token::Plus))
                | (_, Some(Token::Minus), Some(Token::Minus))
                | (Some(Token::Plus), Some(Token::Plus), _)
                | (Some(Token::Minus), Some(Token::Minus), _)
        )
    }

    pub(crate) fn error_unexpected_token_with_hint(
        &mut self,
        expected: impl Into<String>,
        got: impl Into<String>,
        hint: impl Into<String>,
    ) {
        let span = self.peek_span();
        let expected = expected.into();
        let got = got.into();
        let message = format!("expected {expected}, found {got}");
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint: Some(hint.into()),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::UnexpectedToken { expected, got },
        });
    }

    pub(crate) fn error_unexpected_eof(&mut self, context: impl std::fmt::Display) {
        let span = self.peek_span();
        self.push_error(ParseError {
            fixes: Vec::new(),
            message: format!("unexpected end of input, expected {context}"),
            span,
            hint: None,
            severity: Severity::Error,
            kind: ParseDiagnosticKind::UnexpectedEof,
        });
    }

    pub(crate) fn error_invalid_literal(&mut self, message: String) {
        let span = self.peek_span();
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint: None,
            severity: Severity::Error,
            kind: ParseDiagnosticKind::InvalidLiteral,
        });
    }

    /// The value of the float literal `written` at `span`. A value that
    /// rounds to infinity, or a non-zero spelling that rounds to zero, is
    /// refused here but still returned, so parsing goes on. A subnormal
    /// value is accepted.
    pub(crate) fn float_literal_value(&mut self, written: &str, span: Span) -> Option<f64> {
        let cleaned: String = written.chars().filter(|c| *c != '_').collect();
        let parsed = cleaned.parse::<f64>();
        let mantissa = cleaned.split(['e', 'E']).next().unwrap_or_default();
        let nonzero = mantissa.bytes().any(|b| matches!(b, b'1'..=b'9'));
        let message = match parsed {
            Err(_) => format!("invalid float literal '{written}'"),
            Ok(value) if value.is_infinite() || (nonzero && value == 0.0) => {
                format!("float literal `{written}` does not fit in `f64`")
            }
            Ok(value) => return Some(value),
        };
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint: None,
            severity: Severity::Error,
            kind: ParseDiagnosticKind::InvalidLiteral,
        });
        parsed.ok()
    }

    pub(crate) fn error_missing_expression(&mut self, got: impl Into<String>) {
        let got = got.into();
        let span = self.peek_span();
        self.push_error(ParseError {
            fixes: Vec::new(),
            message: format!("expected expression, found {got}"),
            span,
            hint: self.foreign_syntax_hint().map(str::to_string),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::MissingExpression { got },
        });
    }

    /// Report that the current token cannot start a pattern.
    ///
    /// A reserved keyword gets a targeted message naming it as reserved, the
    /// same fact [`Self::expect_ident`] reports in a name position. Without it
    /// a reserved word (`let record = 1`, `match x { record => … }`) is
    /// indistinguishable from a typo: the generic form only echoes the raw
    /// token, so the reader has no way to tell "this word is off-limits" from
    /// "the parser did not recognize this token".
    ///
    /// A keyword directly following `let` is a reserved binding name.
    /// Other pattern positions, such as match arms, need a valid pattern.
    pub(crate) fn error_invalid_pattern(&mut self, got: impl Into<String>) {
        let got = got.into();
        let span = self.peek_span();
        let keyword = self.peek().and_then(hew_lexer::Token::keyword_str);
        let (message, hint) = match keyword {
            Some(kw) => (
                format!("expected pattern, found reserved word `{kw}`"),
                Some(format!("`{kw}` cannot be used as a name; choose another")),
            ),
            None => (format!("expected pattern, found {got}"), None),
        };
        if let Some(keyword) = keyword {
            self.refused_names.push(keyword);
        }
        let kind = if keyword.is_some()
            && self.pos.checked_sub(1).and_then(|i| self.peek_at(i)) == Some(&Token::Let)
        {
            ParseDiagnosticKind::ReservedName
        } else {
            ParseDiagnosticKind::InvalidPattern { got }
        };
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint,
            severity: Severity::Error,
            kind,
        });
    }

    pub(crate) fn error_invalid_literal_with_hint(
        &mut self,
        message: String,
        hint: impl Into<String>,
    ) {
        let span = self.peek_span();
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint: Some(hint.into()),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::InvalidLiteral,
        });
    }

    /// The value of the string token at the cursor, in a position that takes
    /// a plain string such as an attribute argument or an import path. A
    /// string literal's escapes are decoded; a raw string is taken as written.
    /// The cursor does not move.
    pub(crate) fn peek_string_value(&mut self) -> Option<String> {
        let start = self.peek_span().start;
        match self.peek()?.clone() {
            Token::StringLit(text) => {
                Some(decode_text(unquote_str(text), start + 1, &mut self.errors))
            }
            Token::RawString(text) => Some(unquote_str(text).to_string()),
            _ => None,
        }
    }

    pub(crate) fn warning_at(&mut self, message: String, span: Span) {
        self.push_error(ParseError {
            fixes: Vec::new(),
            message,
            span,
            hint: None,
            severity: Severity::Warning,
            kind: ParseDiagnosticKind::Other,
        });
    }

    /// Increment recursion depth and return a guard that decrements on drop.
    /// Returns `None` (after recording an error) if `MAX_DEPTH` is exceeded.
    pub(crate) fn enter_recursion(&mut self) -> Option<RecursionGuard> {
        let d = self.depth.get() + 1;
        self.depth.set(d);
        if d > MAX_DEPTH {
            if self.depth_error.is_none_or(|at| at >= self.errors.len()) {
                self.depth_error = Some(self.errors.len());
                self.error("maximum nesting depth exceeded".to_string());
            }
            self.depth.set(d - 1);
            return None;
        }
        Some(RecursionGuard(Rc::clone(&self.depth)))
    }

    /// If the token is a contextual keyword, return its identifier name.
    pub(crate) fn contextual_keyword_name(tok: &Token<'_>) -> Option<&'static str> {
        match tok {
            Token::After => Some("after"),
            Token::Init => Some("init"),
            Token::Child => Some("child"),
            Token::Restart => Some("restart"),
            Token::Strategy => Some("strategy"),
            Token::Permanent => Some("permanent"),
            Token::Transient => Some("transient"),
            Token::Temporary => Some("temporary"),
            Token::OneForOne => Some("one_for_one"),
            Token::OneForAll => Some("one_for_all"),
            Token::RestForOne => Some("rest_for_one"),
            Token::Optional => Some("optional"),
            Token::Deprecated => Some("deprecated"),
            Token::Reserved => Some("reserved"),
            Token::State => Some("state"),
            Token::Event => Some("event"),
            Token::On => Some("on"),
            Token::When => Some("when"),
            // Machine-block keywords that can also appear as external function names
            // or identifiers in other positions.
            Token::Entry => Some("entry"),
            Token::Exit => Some("exit"),
            _ => None,
        }
    }

    pub(crate) fn looks_like_scope_deadline(&self) -> bool {
        if !matches!(self.peek(), Some(Token::After)) {
            return false;
        }
        if !matches!(
            self.tokens.get(self.pos + 1).map(|(token, _)| token),
            Some(Token::LeftParen)
        ) {
            return false;
        }

        let mut paren_depth = 0usize;
        for idx in (self.pos + 1)..self.tokens.len() {
            match &self.tokens[idx].0 {
                Token::LeftParen => paren_depth += 1,
                Token::RightParen => {
                    paren_depth = paren_depth.saturating_sub(1);
                    if paren_depth == 0 {
                        return matches!(
                            self.tokens.get(idx + 1).map(|(token, _)| token),
                            Some(Token::LeftBrace)
                        );
                    }
                }
                _ => {}
            }
        }
        false
    }

    /// Returns true if the token can be used as an identifier (regular or contextual keyword).
    #[must_use]
    pub fn is_ident_token(tok: &Token<'_>) -> bool {
        matches!(tok, Token::Identifier(_)) || Self::contextual_keyword_name(tok).is_some()
    }

    /// Returns true when the current token is a bare `Identifier` matching `kw`.
    ///
    /// Used for machine-body contextual keywords (`events`, `emits`, `reenter`,
    /// `initial`) that are NOT lexer keywords — they tokenize as ordinary
    /// identifiers and only carry keyword meaning inside the machine body, so
    /// they cost nothing in the global identifier namespace.
    pub(crate) fn peek_machine_kw(&self, kw: &str) -> bool {
        matches!(self.peek(), Some(Token::Identifier(name)) if *name == kw)
    }

    /// Consumes the current token iff it is a bare `Identifier` matching `kw`.
    /// See `peek_machine_kw` for the contextual-keyword rationale.
    pub(crate) fn eat_machine_kw(&mut self, kw: &str) -> bool {
        if self.peek_machine_kw(kw) {
            self.advance_contextual_keyword();
            true
        } else {
            false
        }
    }

    pub(crate) fn expect_ident(&mut self) -> Option<Ident> {
        self.expect_ident_spanned().map(|(ident, _)| ident)
    }

    /// Consume an identifier-like word as text, or an empty string after
    /// reporting the error. Attribute names and arguments and wire modifiers
    /// are words, not language names, so they stay text.
    pub(crate) fn expect_word(&mut self) -> String {
        self.expect_ident()
            .map(|ident| ident.to_string())
            .unwrap_or_default()
    }

    /// Consume an identifier and keep its span, for path segments and member
    /// names that tooling points at.
    pub(crate) fn expect_ident_spanned(&mut self) -> Option<Spanned<Ident>> {
        if let Some(fragment) = self.peek_fragment() {
            if let Fragment::Ident(ident) = fragment {
                self.consume_fragment(&ident.1);
                return Some(ident);
            }
            self.invalid_fragment_position(&fragment, "an identifier");
            return None;
        }
        let span = self.peek_span();
        match self.peek() {
            Some(Token::Identifier(name)) => {
                let ident = self.ident_at(name, &span);
                self.advance();
                Some((ident, span))
            }
            Some(tok) => {
                if let Some(name) = Self::contextual_keyword_name(tok) {
                    self.advance();
                    Some((self.ident_at(name, &span), span))
                } else if let Some(kw) = tok.keyword_str() {
                    // Reserved keyword in a name position — emit a targeted
                    // diagnostic so the user knows the word is off-limits.
                    self.refused_names.push(kw);
                    self.error_at_with_kind_and_hint(
                        format!("`{kw}` is a reserved word and cannot be used as a name"),
                        self.peek_span(),
                        "choose another name",
                        ParseDiagnosticKind::ReservedName,
                    );
                    // What follows shows that the word was meant as a name.
                    if matches!(
                        self.peek_at(self.pos + 1),
                        Some(Token::Colon | Token::Equal | Token::LeftParen | Token::Comma)
                    ) {
                        self.advance();
                        return Some((self.ident_at(kw, &span), span));
                    }
                    None
                } else {
                    self.error_unexpected_token("identifier", format!("{tok}"));
                    None
                }
            }
            None => {
                self.error_unexpected_eof("identifier");
                None
            }
        }
    }

    /// Type-declaration keywords admitted as import path segments. Module
    /// files are named after what they declare (`actor.hew`, `machine.hew`),
    /// so these words must be spellable in an import path even though they
    /// are reserved everywhere else. Import path position is unambiguous:
    /// segments only appear directly after `import` or `::`, where no
    /// declaration keyword carries its keyword meaning. Qualifier position
    /// (`machine.Machine` as a type annotation) stays reserved — selective
    /// import (`import a::machine::{Machine};`) is the supported spelling.
    pub(crate) fn import_path_segment_keyword(tok: &Token<'_>) -> Option<&'static str> {
        match tok {
            Token::Actor => Some("actor"),
            Token::Machine => Some("machine"),
            Token::Enum => Some("enum"),
            Token::Supervisor => Some("supervisor"),
            Token::Type => Some("type"),
            Token::Trait => Some("trait"),
            _ => None,
        }
    }

    /// Whether `tok` can stand as one segment of an import path.
    #[must_use]
    pub fn is_import_path_segment_token(tok: &Token<'_>) -> bool {
        matches!(tok, Token::Identifier(_))
            || Self::import_path_segment_keyword(tok).is_some()
            || Self::contextual_keyword_name(tok).is_some()
    }

    pub(crate) fn import_path_segment_text(tok: &Token<'_>) -> Option<String> {
        match tok {
            Token::Identifier(name) => Some((*name).to_string()),
            _ => Self::import_path_segment_keyword(tok)
                .or_else(|| Self::contextual_keyword_name(tok))
                .map(str::to_string),
        }
    }

    pub(crate) fn expect_import_path_segment(&mut self) -> Option<Spanned<Ident>> {
        let span = self.peek_span();
        match self.peek() {
            Some(tok) => {
                if let Some(name) = Self::import_path_segment_keyword(tok) {
                    self.advance();
                    Some((self.ident_at(name, &span), span))
                } else if let Some(name) = Self::contextual_keyword_name(tok) {
                    self.advance();
                    Some((self.ident_at(name, &span), span))
                } else {
                    self.expect_ident_spanned()
                }
            }
            None => self.expect_ident_spanned(),
        }
    }

    /// Skip a body member the parser could not read: tokens up to the next
    /// one that `starts_member` accepts, or the body's closing `}`, at the
    /// body's own level. Nested brace groups (`{…}`) are consumed whole, so
    /// the skip never stops inside a method body, and one bad declaration
    /// does not cascade into an error per token.
    /// Record that the source from byte `start` to the last consumed token was
    /// skipped by error recovery.
    pub(crate) fn note_recovered_from(&mut self, start: usize) {
        if start < self.last_token_end {
            self.recovered_spans.push(start..self.last_token_end);
        }
    }

    /// Byte start of the token at index `pos`.
    pub(crate) fn token_start(&self, pos: usize) -> usize {
        self.tokens
            .get(pos)
            .map_or(self.last_token_end, |(_, span)| span.start)
    }

    /// Skip to the next body member, recording the source from byte `start`
    /// as recovered.
    pub(crate) fn skip_to_body_member(
        &mut self,
        start: usize,
        starts_member: impl Fn(&Token<'_>) -> bool,
    ) {
        let mut depth: usize = 0;
        while let Some(token) = self.peek() {
            match token {
                Token::LeftBrace => depth += 1,
                Token::RightBrace if depth == 0 => break,
                Token::RightBrace => depth -= 1,
                token if depth == 0 && starts_member(token) => break,
                _ => {}
            }
            self.advance();
        }
        self.note_recovered_from(start);
    }

    pub(crate) fn is_match_arm_pattern_start(&self) -> bool {
        match self.peek() {
            Some(Token::Minus) => matches!(
                self.peek_at(self.pos + 1),
                Some(Token::Integer(_) | Token::Float(_) | Token::Duration(_))
            ),
            Some(Token::Dot) => matches!(self.peek_at(self.pos + 1), Some(Token::Identifier(_))),
            Some(
                Token::Identifier(_)
                | Token::LeftParen
                | Token::Integer(_)
                | Token::Float(_)
                | Token::Duration(_)
                | Token::StringLit(_)
                | Token::CharLit(_)
                | Token::RawString(_)
                | Token::RegexLiteral(_)
                | Token::True
                | Token::False,
            ) => true,
            Some(tok) => Self::contextual_keyword_name(tok).is_some(),
            None => false,
        }
    }

    /// Whether tokens at the cursor form a match-arm pattern followed by its
    /// arrow. This disambiguates a pattern after a block-bodied arm from a
    /// postfix or infix continuation of that block (`(...)` or `-value`).
    pub(crate) fn match_arm_pattern_followed_by_arrow(&self) -> bool {
        let Some(mut cursor) = self.match_pattern_atom_end(self.pos) else {
            return false;
        };
        while self.peek_at(cursor) == Some(&Token::Pipe) {
            let Some(next) = self.match_pattern_atom_end(cursor + 1) else {
                return false;
            };
            cursor = next;
        }
        if self.peek_at(cursor) == Some(&Token::FatArrow) {
            return true;
        }
        if self.peek_at(cursor) != Some(&Token::If) {
            return false;
        }

        cursor += 1;
        let mut depth = 0usize;
        while let Some(token) = self.peek_at(cursor) {
            match token {
                Token::FatArrow if depth == 0 => return true,
                Token::LeftParen | Token::LeftBracket | Token::LeftBrace => depth += 1,
                Token::RightParen | Token::RightBracket | Token::RightBrace => {
                    if depth == 0 {
                        return false;
                    }
                    depth -= 1;
                }
                Token::Comma if depth == 0 => return false,
                _ => {}
            }
            cursor += 1;
        }
        false
    }

    /// End of one syntactically possible pattern atom, without parsing or
    /// reporting diagnostics. The caller uses this only to distinguish an
    /// arm followed by `=>` from a block-expression continuation.
    fn match_pattern_atom_end(&self, mut cursor: usize) -> Option<usize> {
        let token = self.peek_at(cursor)?;
        match token {
            Token::Minus
                if matches!(
                    self.peek_at(cursor + 1),
                    Some(Token::Integer(_) | Token::Float(_) | Token::Duration(_))
                ) =>
            {
                cursor += 2;
                return Some(cursor);
            }
            Token::LeftParen | Token::LeftBrace => {
                cursor = self.skip_pattern_group(cursor)?;
                return Some(cursor);
            }
            Token::Dot if matches!(self.peek_at(cursor + 1), Some(Token::Identifier(_))) => {
                cursor += 2;
            }
            Token::Identifier(_)
            | Token::Integer(_)
            | Token::Float(_)
            | Token::StringLit(_)
            | Token::CharLit(_)
            | Token::RawString(_)
            | Token::RegexLiteral(_)
            | Token::True
            | Token::False => cursor += 1,
            tok if Self::contextual_keyword_name(tok).is_some() => cursor += 1,
            _ => return None,
        }

        // Nominal paths and variants may carry tuple or record payloads.
        while self.peek_at(cursor) == Some(&Token::Dot)
            && matches!(self.peek_at(cursor + 1), Some(Token::Identifier(_)))
        {
            cursor += 2;
        }
        if matches!(
            self.peek_at(cursor),
            Some(Token::LeftParen | Token::LeftBrace)
        ) {
            cursor = self.skip_pattern_group(cursor)?;
        }
        Some(cursor)
    }

    /// Skip one balanced parenthesized or braced pattern group.
    fn skip_pattern_group(&self, start: usize) -> Option<usize> {
        let mut depth = 0usize;
        let mut cursor = start;
        while let Some(token) = self.peek_at(cursor) {
            match token {
                Token::LeftParen | Token::LeftBrace | Token::LeftBracket => depth += 1,
                Token::RightParen | Token::RightBrace | Token::RightBracket => {
                    depth -= 1;
                    if depth == 0 {
                        return Some(cursor + 1);
                    }
                }
                _ => {}
            }
            cursor += 1;
        }
        None
    }

    /// Recover after a malformed match arm by consuming the bad arm, then
    /// stopping before the closing `}` or the next arm's pattern.
    pub(crate) fn skip_to_match_arm_boundary(&mut self) {
        let mut depth: usize = 0;
        let mut closed_top_level_block = false;
        while !self.at_end() {
            match self.peek() {
                Some(Token::RightBrace) if depth == 0 => break,
                Some(Token::Comma) if depth == 0 => {
                    self.advance();
                    break;
                }
                Some(Token::LeftBrace) => {
                    depth += 1;
                    closed_top_level_block = false;
                    self.advance();
                }
                Some(Token::RightBrace) => {
                    depth -= 1;
                    self.advance();
                    closed_top_level_block = depth == 0;
                }
                Some(_)
                    if depth == 0
                        && closed_top_level_block
                        && self.is_match_arm_pattern_start() =>
                {
                    break;
                }
                _ => {
                    closed_top_level_block = false;
                    self.advance();
                }
            }
        }
    }

    /// Returns true when the token can start a top-level item.
    pub(crate) fn is_top_level_item_start(tok: &Token<'_>) -> bool {
        matches!(
            tok,
            Token::Fn
                | Token::Pub
                | Token::Package
                | Token::Actor
                | Token::Identifier("interface")
                | Token::Type
                | Token::Trait
                | Token::Impl
                | Token::Import
                | Token::Enum
                | Token::Machine
                | Token::Supervisor
                | Token::Const
                | Token::Indirect
                | Token::Gen
                | Token::Extern
                | Token::HashBracket
                | Token::DocComment(_)
        )
    }

    /// Skip tokens until the next top-level item start or end-of-file.
    /// Always advances at least one token, then skips nested brace groups
    /// wholesale.  Used for error recovery in `parse_program` so a single
    /// bad declaration does not cascade into one error per remaining token.
    pub(crate) fn skip_to_top_level_item_boundary(&mut self) {
        // Consume at least the current (failed) token so we always make
        // forward progress even if it looks like an item-start keyword.
        if !self.at_end() {
            self.advance();
        }
        let mut depth: usize = 0;
        while !self.at_end() {
            match self.peek() {
                Some(Token::LeftBrace) => {
                    depth += 1;
                    self.advance();
                }
                Some(Token::RightBrace) => {
                    if depth == 0 {
                        // Consume the run of stray `}` and stop: one
                        // report covers the run.
                        while self.peek() == Some(&Token::RightBrace) {
                            self.advance();
                        }
                        break;
                    }
                    depth -= 1;
                    self.advance();
                }
                Some(tok) if depth == 0 && Self::is_top_level_item_start(tok) => {
                    break;
                }
                _ => {
                    self.advance();
                }
            }
        }
    }

    pub(crate) fn save_pos(&self) -> SavedPos {
        SavedPos {
            pos: self.pos,
            error_count: self.errors.len(),
            angle_mutation_count: self.angle_mutations.len(),
            contextual_keyword_count: self.contextual_keyword_starts.len(),
            recovered_span_count: self.recovered_spans.len(),
            last_token_end: self.last_token_end,
            unfinished_expr: self.unfinished_expr,
            unclosed_body: self.unclosed_body,
            refused_name_count: self.refused_names.len(),
        }
    }

    #[expect(
        clippy::needless_pass_by_value,
        reason = "SavedPos is consumed to restore parser state"
    )]
    pub(crate) fn restore_pos(&mut self, saved: SavedPos) {
        self.pos = saved.pos;
        self.errors.truncate(saved.error_count);
        self.contextual_keyword_starts
            .truncate(saved.contextual_keyword_count);
        self.recovered_spans.truncate(saved.recovered_span_count);
        self.last_token_end = saved.last_token_end;
        self.unfinished_expr = saved.unfinished_expr;
        self.unclosed_body = saved.unclosed_body;
        self.refused_names.truncate(saved.refused_name_count);
        // Undo any token mutations made since this save point
        while self.angle_mutations.len() > saved.angle_mutation_count {
            let (idx, tok) = self.angle_mutations.pop().unwrap();
            self.tokens[idx] = tok;
        }
    }

    /// Collect consecutive doc comment tokens with the given prefix and return
    /// the concatenated content, or `None` if no matching comments are present.
    pub(crate) fn collect_doc_comments_with_prefix(
        &mut self,
        prefix: &str,
        is_match: fn(&Token<'src>) -> Option<&'src str>,
    ) -> Option<String> {
        let mut lines = Vec::new();
        while let Some(s) = self.peek().and_then(is_match) {
            // A trailing CR belongs to the line ending, including a final
            // unterminated doc line. Match the formatter's comment spelling
            // so LF and CRLF files expose the same documentation content.
            let line = s.trim_end_matches('\r');
            let content = line.strip_prefix(prefix).unwrap_or(line);
            // Strip one leading space if present (conventional formatting)
            let content = content.strip_prefix(' ').unwrap_or(content);
            lines.push(content.to_string());
            self.advance();
        }
        if lines.is_empty() {
            None
        } else {
            Some(lines.join("\n"))
        }
    }

    /// Collect consecutive outer doc comment (`///`) tokens and return
    /// the concatenated content, or `None` if no doc comments are present.
    pub(crate) fn collect_doc_comments(&mut self) -> Option<String> {
        self.collect_doc_comments_with_prefix("///", |t| match t {
            Token::DocComment(s) => Some(s),
            _ => None,
        })
    }

    /// Collect consecutive inner doc comment (`//!`) tokens at the start of
    /// the file and return the concatenated content.
    pub(crate) fn collect_inner_doc_comments(&mut self) -> Option<String> {
        self.collect_doc_comments_with_prefix("//!", |t| match t {
            Token::InnerDocComment(s) => Some(s),
            _ => None,
        })
    }

    /// Treat every `///` line inside the block whose `{` was just consumed as
    /// a plain comment: statements document nothing, so the lines are dropped
    /// from the token stream before the block's statements are parsed. Only
    /// the outermost block scans; the blocks inside it are already clean.
    pub(crate) fn plain_doc_comments_in_block(&mut self) {
        if self.pos <= self.plain_doc_until {
            return;
        }
        let mut depth = 1usize;
        let mut close = self.tokens.len();
        let mut has_doc = false;
        for (index, (token, _)) in self.tokens.iter().enumerate().skip(self.pos) {
            match token {
                Token::LeftBrace => depth += 1,
                Token::RightBrace => {
                    depth -= 1;
                    if depth == 0 {
                        close = index;
                        break;
                    }
                }
                Token::DocComment(_) => has_doc = true,
                _ => {}
            }
        }
        if has_doc {
            let body: Vec<_> = self
                .tokens
                .drain(self.pos..close)
                .filter(|(token, _)| !matches!(token, Token::DocComment(_)))
                .collect();
            close = self.pos + body.len();
            self.tokens.splice(self.pos..self.pos, body);
        }
        self.plain_doc_until = close;
    }
}

/// The literal that stands in for a refused one after its diagnostic.
fn recovery_literal(reason: LexError) -> Option<Token<'static>> {
    match reason {
        LexError::NumericSuffix | LexError::InvalidRadixDigit => Some(Token::Integer("0")),
        LexError::ExponentWithoutFraction => Some(Token::Float("0.0")),
        LexError::UnterminatedString => Some(Token::StringLit("\"\"")),
        LexError::UnterminatedChar => Some(Token::CharLit("' '")),
        LexError::UnexpectedCharacter | LexError::UnterminatedBlockComment => None,
    }
}

/// The quote a typographic one stands for.
fn plain_quote(slice: &str) -> Option<&'static str> {
    match slice {
        "\u{201c}" | "\u{201d}" => Some("\""),
        "\u{2018}" | "\u{2019}" => Some("'"),
        _ => None,
    }
}

/// Record a span the lexer refuses, with the reason the lexer names. A run of
/// unexpected characters is one diagnostic.
fn push_lex_refusal(errors: &mut Vec<ParseError>, reason: LexError, slice: &str, span: Span) {
    let kind = match reason {
        LexError::UnexpectedCharacter | LexError::UnterminatedBlockComment => {
            ParseDiagnosticKind::InvalidToken
        }
        LexError::UnterminatedString
        | LexError::UnterminatedChar
        | LexError::NumericSuffix
        | LexError::ExponentWithoutFraction
        | LexError::InvalidRadixDigit => ParseDiagnosticKind::InvalidLiteral,
    };
    let unexpected = reason == LexError::UnexpectedCharacter;
    if let Some(run) = errors.last_mut().filter(|e| {
        unexpected
            && matches!(e.kind, ParseDiagnosticKind::InvalidToken)
            && e.span.end == span.start
    }) {
        run.span.end = span.end;
        match (run.fixes.first_mut(), plain_quote(slice)) {
            (Some(fix), Some(quote)) => {
                fix.edits[0].span.end = span.end;
                fix.edits[0].new_text.push_str(quote);
            }
            _ => run.fixes.clear(),
        }
        return;
    }
    let (message, hint) = reason.describe(slice);
    let fixes = plain_quote(slice)
        .filter(|_| unexpected)
        .map(|quote| {
            crate::diagnostic::DiagnosticFix::replace(
                "Write a plain quote",
                span.clone(),
                quote,
                crate::diagnostic::Applicability::MachineApplicable,
            )
        })
        .into_iter()
        .collect();
    errors.push(ParseError {
        fixes,
        message,
        span,
        hint: hint.map(str::to_string),
        severity: Severity::Error,
        kind,
    });
}

/// Extend the previous legacy-separator report over the next `::` of the same
/// path: a path is one diagnostic and one fix. `next` is the token after it.
fn extend_legacy_separator_run(
    source: &str,
    errors: &mut [ParseError],
    next: Option<&Token<'_>>,
    at: &std::ops::Range<usize>,
    span: &Span,
) -> bool {
    if matches!(next, Some(Token::Less | Token::Star)) {
        return false;
    }
    let Some(path) = errors
        .last_mut()
        .filter(|error| matches!(error.kind, ParseDiagnosticKind::LegacyPathSeparator))
    else {
        return false;
    };
    let Some(edit) = path
        .fixes
        .first_mut()
        .and_then(|fix| fix.edits.last().cloned().map(|last| (fix, last)))
    else {
        return false;
    };
    let (fix, last) = edit;
    let between = span
        .start
        .checked_sub(last.span.end)
        .and_then(|gap| source.get(at.start.checked_sub(gap)?..at.start));
    match between {
        // `a::::b` has nothing to name between its separators.
        Some("") => {
            if let Some(edit) = fix.edits.last_mut() {
                edit.span.end = span.end;
            }
            path.span.end = span.end;
            true
        }
        Some(segment) if segment.chars().all(is_path_char) => {
            fix.edits.push(crate::diagnostic::TextEdit {
                span: span.clone().into(),
                new_text: ".".to_string(),
            });
            true
        }
        _ => false,
    }
}

fn is_path_char(character: char) -> bool {
    character.is_alphanumeric() || character == '_'
}

/// The path around the `::` at `at`, written with `.`. A path longer than the
/// quote limit is not repeated back.
fn migrated_path(source: &str, at: &std::ops::Range<usize>) -> Option<String> {
    let part = |character: char| is_path_char(character) || character == ':' || character == '.';
    let start = source[..at.start]
        .char_indices()
        .rev()
        .take_while(|(_, character)| part(*character))
        .last()
        .map_or(at.start, |(index, _)| index);
    let end = source[at.end..]
        .char_indices()
        .find(|(_, character)| !part(*character))
        .map_or(source.len(), |(index, _)| at.end + index);
    // After `Vec::<i64>` the rest of the path has no head of its own.
    if source[..start].ends_with('>') {
        return None;
    }
    let path = source[start..end].trim_matches([':', '.']);
    (!path.is_empty() && path.len() <= LEGACY_QUOTE_MAX).then(|| path.replace("::", "."))
}

/// The diagnostic for a legacy `::` at `at` (source-relative).
fn legacy_separator_error(
    source: &str,
    at: &std::ops::Range<usize>,
    next: Option<&Token<'_>>,
    span: &Span,
) -> ParseError {
    use crate::diagnostic::{Applicability, DiagnosticFix};
    let path = migrated_path(source, at);
    let write = |fallback: &str| {
        path.as_ref()
            .map_or_else(|| fallback.to_string(), |path| format!("write `{path}`"))
    };
    let (kind, message, hint, fix) = if matches!(next, Some(Token::Less)) {
        (
            ParseDiagnosticKind::LegacyTurbofish,
            "type arguments follow the name directly, without `::`",
            path.as_ref().map_or_else(
                || "remove the `::`".to_string(),
                |path| format!("write `{path}<...>`"),
            ),
            Some(("Remove `::`", "")),
        )
    } else if matches!(next, Some(Token::Star)) {
        (
            ParseDiagnosticKind::ImportGlobRemoved,
            "an import names the items it brings in; there is no `*`",
            path.as_ref().map_or_else(
                || "write `import path.{ Name };`".to_string(),
                |path| format!("write `import {path}.{{ Name }};`"),
            ),
            None,
        )
    } else {
        (
            ParseDiagnosticKind::LegacyPathSeparator,
            "a path is written with `.`, not `::`",
            write("replace `::` with `.`"),
            Some(("Replace `::` with `.`", ".")),
        )
    };
    ParseError {
        fixes: fix
            .into_iter()
            .map(|(title, text)| {
                DiagnosticFix::replace(title, span.clone(), text, Applicability::MachineApplicable)
            })
            .collect(),
        message: message.to_string(),
        span: span.clone(),
        hint: Some(hint),
        severity: Severity::Error,
        kind,
    }
}
