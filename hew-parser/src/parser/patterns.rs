//! Pattern parsing, match/select arms, and struct-literal disambiguation.

#[allow(
    clippy::wildcard_imports,
    reason = "grammar-area submodules share the parent parser namespace via the split"
)]
use super::*;

impl Parser<'_> {
    // ── Patterns ──

    fn parse_record_pattern_fields(&mut self) -> Option<(Vec<PatternField>, Option<Span>)> {
        let mut fields = Vec::new();
        let mut rest = None;

        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            if self.peek() == Some(&Token::DotDot) {
                let rest_span = self.peek_span();
                self.advance();
                rest = Some(rest_span);

                let had_comma = self.eat(&Token::Comma);
                match self.peek() {
                    Some(Token::RightBrace) if had_comma => {
                        self.error_at(
                            "a record pattern cannot have a trailing comma after `..`".to_string(),
                            self.peek_span(),
                        );
                    }
                    Some(Token::RightBrace) => {}
                    Some(Token::DotDot) => {
                        self.error_at(
                            "duplicate `..` in record pattern".to_string(),
                            self.peek_span(),
                        );
                    }
                    _ => {
                        self.error_at(
                            "record pattern fields must precede `..`".to_string(),
                            self.peek_span(),
                        );
                    }
                }

                while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                    self.advance();
                }
                break;
            }

            let (field_name, name_span) = self.expect_ident_spanned()?;
            let pattern = if self.eat(&Token::Colon) {
                Some(self.parse_pattern()?)
            } else {
                None
            };
            fields.push(PatternField {
                name: field_name,
                name_span,
                pattern,
            });

            if !self.eat(&Token::Comma) {
                break;
            }
        }

        self.expect(&Token::RightBrace)?;
        Some((fields, rest))
    }

    fn reject_positional_rest_pattern(&mut self) -> bool {
        if self.peek() != Some(&Token::DotDot) {
            return false;
        }
        self.error_at(
            "`..` is only allowed in record pattern field lists".to_string(),
            self.peek_span(),
        );
        self.advance();
        true
    }

    pub(crate) fn parse_pattern(&mut self) -> Option<Spanned<Pattern>> {
        let _guard = self.enter_recursion()?;
        let first = self.parse_base_pattern()?;
        if self.peek() != Some(&Token::Pipe) {
            return Some(first);
        }
        // `1 | 2 | 3` is one `Or` over its three alternatives.
        let start = first.1.start;
        let mut alternatives = vec![first];
        while self.eat(&Token::Pipe) {
            alternatives.push(self.parse_base_pattern()?);
        }
        let end = alternatives.last().map_or(start, |last| last.1.end);
        Some((Pattern::Or(alternatives), start..end))
    }

    #[expect(
        clippy::option_option,
        reason = "outer None is parse failure; inner None is a valid unit nominal pattern"
    )]
    fn parse_nominal_pattern_payload(&mut self) -> Option<Option<NominalPatternPayload>> {
        if self.eat(&Token::LeftParen) {
            let mut patterns = Vec::new();
            while !self.at_end() && self.peek() != Some(&Token::RightParen) {
                if self.reject_positional_rest_pattern() {
                    self.eat(&Token::Comma);
                    continue;
                }
                patterns.push(self.parse_pattern()?);
                if !self.eat(&Token::Comma) {
                    break;
                }
            }
            self.expect(&Token::RightParen)?;
            Some(Some(NominalPatternPayload::Tuple(patterns)))
        } else if self.eat(&Token::LeftBrace) {
            let (fields, rest) = self.parse_record_pattern_fields()?;
            Some(Some(NominalPatternPayload::Record { fields, rest }))
        } else {
            Some(None)
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "recursive descent parser requires sequential case handling"
    )]
    pub(crate) fn parse_base_pattern(&mut self) -> Option<Spanned<Pattern>> {
        if let Some(fragment) = self.take_pattern_fragment().ok()? {
            return Some(fragment);
        }
        let _guard = self.enter_recursion()?;
        let start = self.peek_span().start;

        let pattern = match self.peek() {
            Some(Token::Minus)
                if matches!(
                    self.peek_at(self.pos + 1),
                    Some(Token::Integer(_) | Token::Float(_) | Token::Duration(_))
                ) =>
            {
                self.advance(); // consume '-'
                let (next, next_span) = self.advance()?;
                match next {
                    Token::Integer(s) => {
                        if let Ok((value, radix)) = parse_int_literal(s) {
                            Pattern::Literal(Literal::Integer {
                                value: -value,
                                radix,
                            })
                        } else {
                            self.error_invalid_literal_with_hint(
                                invalid_int_literal_message(&format!("-{s}")),
                                "integer literals support decimal, 0x hex, 0o octal, and 0b binary",
                            );
                            return None;
                        }
                    }
                    Token::Float(s) => {
                        let val =
                            self.float_literal_value(&format!("-{s}"), start..next_span.end)?;
                        Pattern::Literal(Literal::Float(val))
                    }
                    Token::Duration(s) => {
                        let Some(nanos) = parse_duration_literal(&format!("-{s}")) else {
                            self.error_invalid_literal(format!("invalid duration literal '-{s}'"));
                            return None;
                        };
                        Pattern::Literal(Literal::Duration(nanos))
                    }
                    _ => unreachable!("negative literal arm accepts only numeric literal tokens"),
                }
            }
            // Leading-dot variants retain their contextual origin in the AST.
            // `DotDot` is a distinct lexer token and never enters this arm.
            Some(Token::Dot)
                if matches!(self.peek_at(self.pos + 1), Some(Token::Identifier(_))) =>
            {
                self.advance(); // consume '.'
                let name_start = self.peek_span().start;
                let name = self.expect_ident()?;
                let name_span = name_start..self.last_token_end;
                let payload = self.parse_nominal_pattern_payload()?;
                Pattern::ContextVariant(ContextVariantPattern {
                    name,
                    name_span,
                    payload,
                })
            }
            Some(Token::Identifier(name)) => {
                let first = self.ident_at(name, &self.peek_span());
                let first_span = self.peek_span();
                self.advance();
                if first.name == sym::UNDERSCORE {
                    Pattern::Wildcard
                } else {
                    let mut segments = vec![(first, first_span)];
                    loop {
                        match self.peek() {
                            Some(Token::Dot)
                                if self.peek_at(self.pos + 1).is_some_and(Self::is_ident_token) => {
                            }
                            _ => break,
                        }
                        self.advance();
                        segments.push(self.expect_ident_spanned()?);
                    }

                    if segments.len() == 1 {
                        if self.eat(&Token::LeftParen) {
                            let mut patterns = Vec::new();
                            while !self.at_end() && self.peek() != Some(&Token::RightParen) {
                                if self.reject_positional_rest_pattern() {
                                    self.eat(&Token::Comma);
                                    continue;
                                }
                                patterns.push(self.parse_pattern()?);
                                if !self.eat(&Token::Comma) {
                                    break;
                                }
                            }
                            self.expect(&Token::RightParen)?;
                            Pattern::NominalPath {
                                path: Path { segments },
                                payload: Some(NominalPatternPayload::Tuple(patterns)),
                            }
                        } else if self.eat(&Token::LeftBrace) {
                            let (fields, rest) = self.parse_record_pattern_fields()?;
                            Pattern::NominalPath {
                                path: Path { segments },
                                payload: Some(NominalPatternPayload::Record { fields, rest }),
                            }
                        } else {
                            Pattern::Identifier(first)
                        }
                    } else {
                        let payload = self.parse_nominal_pattern_payload()?;
                        Pattern::NominalPath {
                            path: Path { segments },
                            payload,
                        }
                    }
                }
            }
            Some(Token::LeftParen) => {
                self.advance();
                if self.eat(&Token::RightParen) {
                    // Unit pattern - represented as empty tuple
                    Pattern::Tuple(Vec::new())
                } else {
                    let mut patterns = vec![self.parse_pattern()?];
                    let mut trailing_comma = None;
                    loop {
                        let comma = self.peek_span();
                        if !self.eat(&Token::Comma) {
                            break;
                        }
                        if self.peek() == Some(&Token::RightParen) {
                            trailing_comma = Some(comma);
                            break;
                        }
                        patterns.push(self.parse_pattern()?);
                    }
                    self.expect(&Token::RightParen)?;

                    if patterns.len() == 1 {
                        self.refuse_one_element_tuple(trailing_comma, "pattern");
                        // Safe: len == 1 guarantees next() yields one element.
                        return Some(patterns.into_iter().next().unwrap());
                    }
                    Pattern::Tuple(patterns)
                }
            }
            // Shorthand record destructure: `{ a, b }` with no type name.
            // The checker infers the record type from the scrutinee type and
            // delegates to the same field-binding path as `Pattern::Struct`.
            Some(Token::LeftBrace) => {
                self.advance(); // consume '{'
                let (fields, rest) = self.parse_record_pattern_fields()?;
                Pattern::RecordShorthand { fields, rest }
            }
            Some(Token::Duration(s)) => {
                let Some(nanos) = parse_duration_literal(s) else {
                    self.error_invalid_literal(format!("invalid duration literal '{s}'"));
                    return None;
                };
                self.advance();
                Pattern::Literal(Literal::Duration(nanos))
            }
            Some(Token::Integer(s)) => {
                if let Ok((val, radix)) = parse_int_literal(s) {
                    self.advance();
                    Pattern::Literal(Literal::Integer { value: val, radix })
                } else {
                    self.error_invalid_literal_with_hint(
                        invalid_int_literal_message(s),
                        "integer literals support decimal, 0x hex, 0o octal, and 0b binary",
                    );
                    return None;
                }
            }
            Some(Token::Float(s)) => {
                let val = self.float_literal_value(s, self.peek_span())?;
                self.advance();
                Pattern::Literal(Literal::Float(val))
            }
            Some(Token::StringLit(s)) => {
                let value =
                    decode_text(unquote_str(s), self.peek_span().start + 1, &mut self.errors);
                self.advance();
                Pattern::Literal(Literal::String(value))
            }
            Some(Token::CharLit(s)) => {
                let value = decode_char(s, self.peek_span().start, &mut self.errors);
                self.advance();
                Pattern::Literal(Literal::Char(value?))
            }
            Some(Token::RawString(s)) => {
                let s = unquote_str(s).to_string();
                self.advance();
                Pattern::Literal(Literal::String(s))
            }
            Some(Token::True) => {
                self.advance();
                Pattern::Literal(Literal::Bool(true))
            }
            Some(Token::False) => {
                self.advance();
                Pattern::Literal(Literal::Bool(false))
            }
            // Regex literal pattern: re"pattern" in a match arm.
            Some(Token::RegexLiteral(s)) => {
                let s = *s;
                let pattern = normalize_regex_literal(s);
                let token = self.peek_span();
                let captures =
                    super::regex_patterns::named_captures(&pattern, token.start, |name| {
                        self.ident_at(name, &token)
                    });
                self.advance();
                Pattern::Regex { pattern, captures }
            }
            // Contextual keywords used as identifiers in patterns
            Some(tok) if Self::contextual_keyword_name(tok).is_some() => {
                let name = Self::contextual_keyword_name(self.peek().unwrap()).unwrap();
                let ident = self.ident_at(name, &self.peek_span());
                self.advance();
                Pattern::Identifier(ident)
            }
            _ => {
                let found = match self.peek() {
                    Some(tok) => format!("{tok}"),
                    None => "end of file".to_string(),
                };
                self.error_invalid_pattern(found);
                return None;
            }
        };

        if let Some(inclusive) = match self.peek() {
            Some(Token::DotDot) => Some(false),
            Some(Token::DotDotEqual) => Some(true),
            _ => None,
        } {
            if let Pattern::Literal(start_literal @ (Literal::Integer { .. } | Literal::Char(_))) =
                &pattern
            {
                let start_literal = (start_literal.clone(), start..self.last_token_end);
                return self.parse_range_pattern_end(start, start_literal, inclusive);
            }
            let operator = self.peek_span();
            self.refuse_range_pattern_bound(start..operator.end);
            return None;
        }

        let end = self.last_token_end;
        Some((pattern, start..end))
    }

    /// The rest of a range pattern after its first bound: the `..` or `..=`
    /// and a literal end bound of the same kind.
    fn parse_range_pattern_end(
        &mut self,
        start: usize,
        start_literal: Spanned<Literal>,
        inclusive: bool,
    ) -> Option<Spanned<Pattern>> {
        let operator = self.peek_span();
        self.advance();
        match self.peek() {
            Some(Token::Integer(_) | Token::CharLit(_) | Token::Minus) => {}
            // `1...5`: the operator ran on into a `.`.
            Some(Token::Dot) if self.peek_span().start == operator.end => {
                self.error_at_with_hint(
                    "`...` is not a range operator".to_string(),
                    start..self.peek_span().end,
                    "write `..=` for an inclusive range or `..` for an exclusive one",
                );
                return None;
            }
            Some(
                Token::FatArrow
                | Token::Equal
                | Token::In
                | Token::Pipe
                | Token::If
                | Token::Comma
                | Token::RightParen
                | Token::RightBrace
                | Token::RightBracket,
            )
            | None => {
                self.error_at_with_hint(
                    "a range pattern needs an end bound; `1..` and `..5` are not patterns"
                        .to_string(),
                    start..operator.end,
                    RANGE_PATTERN_BOUND_HINT,
                );
                // Nothing past the operator was read, so the arm goes on.
                return Some((Pattern::Literal(start_literal.0), start..operator.end));
            }
            Some(_) => {
                let end = self.peek_span().end;
                self.refuse_range_pattern_bound(start..end);
                return None;
            }
        }
        let end_bound = self.parse_base_pattern()?;
        let end_literal = match end_bound.0 {
            Pattern::Literal(literal @ (Literal::Integer { .. } | Literal::Char(_)))
                if std::mem::discriminant(&literal) == std::mem::discriminant(&start_literal.0) =>
            {
                (literal, end_bound.1)
            }
            Pattern::Literal(Literal::Integer { .. } | Literal::Char(_)) => {
                self.error_at_with_hint(
                    "a range pattern's bounds are both integers or both characters".to_string(),
                    start..end_bound.1.end,
                    RANGE_PATTERN_BOUND_HINT,
                );
                return None;
            }
            // A literal range pattern already consumed its own `..`, so
            // `1..=5..=9` arrives here as a nested range.
            Pattern::Range { .. } => {
                self.error_at_with_hint(
                    "a range pattern has one `..` or `..=`".to_string(),
                    start..end_bound.1.end,
                    "write each range as its own pattern, as in `1..=5 | 6..=9`",
                );
                return None;
            }
            _ => {
                self.refuse_range_pattern_bound(start..end_bound.1.end);
                return None;
            }
        };
        let end = self.last_token_end;
        Some((
            Pattern::Range {
                start: start_literal,
                end: end_literal,
                inclusive,
            },
            start..end,
        ))
    }

    /// Refuse a range pattern whose bound is not an integer or character
    /// literal: a float, string, name or constant.
    fn refuse_range_pattern_bound(&mut self, span: Span) {
        self.error_at_with_hint(
            "a range pattern's bounds are integer or character literals".to_string(),
            span,
            RANGE_PATTERN_BOUND_HINT,
        );
    }

    pub(crate) fn parse_match_arm(&mut self) -> Option<MatchArm> {
        let pattern = self.parse_pattern()?;

        let guard = if self.eat(&Token::If) {
            Some(self.parse_expr()?)
        } else {
            None
        };

        if self.peek() == Some(&Token::Equal) {
            self.error_with_hint(
                "expected '=>' in match arm, found '='".to_string(),
                "use '=>' (fat arrow) to separate pattern from body",
            );
            self.advance();
        } else {
            self.expect(&Token::FatArrow)?;
        }
        // Decide block-ness from the tokens that open the arm body, not from
        // the parsed AST: `break`/`continue` desugar to `Expr::Block` (a
        // one-statement block wrapping `Stmt::Break`/`Stmt::Continue`) in
        // expression position, which would otherwise satisfy
        // `is_block_expr` on the *result* and silently make the trailing
        // comma optional after a spelling that has no `{` in the source —
        // opening a hole where a missing comma swallows the next arm's
        // pattern as part of `break`'s value. The token check is local and
        // cannot be fooled by a future desugar.
        //
        // `arm_body_opens_block` also covers brace-bodied constructs such as
        // `if`, `match`, `unsafe`, `scope`, `select` and `fork { ... }`.
        let body_looks_like_block = self.arm_body_opens_block();
        let body = if body_looks_like_block {
            // The arm needs no trailing comma, so the next arm's pattern may
            // follow the closing `}` directly — including a contextual variant
            // pattern, which opens with `.`. Mark the body parse so the postfix
            // loop leaves that `.` for the next arm.
            let _guard = self.set_block_arm_body();
            self.parse_expr()?
        } else {
            self.parse_expr()?
        };
        let append_separator = (!body_looks_like_block && self.peek() == Some(&Token::RightBrace))
            .then_some(self.last_token_end);
        self.expect_arm_separator(body_looks_like_block);

        Some(MatchArm {
            append_separator,
            pattern,
            guard,
            body,
        })
    }

    /// `<pattern> from <source> => <body>` (spec 4.11.1). The source clause is
    /// spelled `from`, a contextual identifier rather than a keyword, so `from`
    /// stays usable as an ordinary name everywhere else.
    ///
    /// An arm refused for a missing `from` is reported once and skipped,
    /// so the arms after it still parse.
    pub(crate) fn parse_select_arm(&mut self) -> Option<ParsedSelectArm> {
        let binding = self.parse_pattern()?;
        if matches!(self.peek(), Some(Token::Identifier(word)) if *word == "from") {
            self.advance_contextual_keyword();
        } else {
            self.error(
                "a select arm binds its source with `from`: `name from source => body`".to_string(),
            );
            self.skip_select_arm();
            return Some(ParsedSelectArm::Skipped);
        }
        let source = self.parse_expr()?;
        self.expect(&Token::FatArrow)?;
        let body_looks_like_block = self.arm_body_opens_block();
        let body = if body_looks_like_block {
            let _guard = self.set_block_arm_body();
            self.parse_expr()?
        } else {
            self.parse_expr()?
        };
        self.expect_arm_separator(body_looks_like_block);

        Some(ParsedSelectArm::Arm(Box::new(SelectArm {
            binding,
            source,
            body,
        })))
    }

    /// Skip the rest of a refused select arm: through its `,`, or up to the
    /// `}` that closes the `select`.
    fn skip_select_arm(&mut self) {
        let mut depth = 0usize;
        while let Some(token) = self.peek() {
            match token {
                Token::LeftParen | Token::LeftBracket | Token::LeftBrace => depth += 1,
                Token::RightBrace if depth == 0 => return,
                Token::RightParen | Token::RightBracket | Token::RightBrace => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 && token == &Token::RightBrace {
                        self.advance();
                        self.eat(&Token::Comma);
                        return;
                    }
                }
                Token::Comma if depth == 0 => {
                    self.advance();
                    return;
                }
                _ => {}
            }
            self.advance();
        }
    }

    // ── Struct-literal disambiguation helpers ──────────────────────────────

    /// Speculatively probe whether the `{` at the current position begins a
    /// struct literal rather than a block statement.
    ///
    /// Contract: caller must have peeked `Token::LeftBrace` but NOT yet
    /// consumed it. This method saves, consumes `{`, inspects one token of
    /// lookahead, then restores position — so the caller's position is
    /// unchanged on return.
    ///
    /// Returns `true` when:
    ///   - the brace is immediately followed by `}` (empty struct literal)
    ///   - the brace is followed by `..` (functional-update-only form)
    ///   - the brace is followed by `ident :` (named field)
    ///   - the brace is followed by `ident ,` (shorthand field; no block
    ///     starts that way)
    ///   - the brace holds exactly `ident }` (a lone shorthand field) and the
    ///     struct-literal rule is `Allowed`; where a block follows the
    ///     expression, `{ name }` is that block
    ///
    /// Returns `false` otherwise (block beginning with a statement, expression,
    /// keyword, etc.).
    pub(crate) fn probe_struct_init_brace(&mut self) -> bool {
        let saved_pos = self.save_pos();
        self.advance(); // consume {
        let probe = match self.peek() {
            // Functional-update-only `Foo { ..base }`.
            Some(Token::DotDot) => true,
            // Empty struct literal `Foo {}`; where a body may follow, as in
            // `for x in xs {}`, the braces are the empty body.
            Some(Token::RightBrace) => self.struct_literal_rule.get() == StructLiteralRule::Allowed,
            Some(tok) if Self::is_ident_token(tok) => {
                self.advance();
                match self.peek() {
                    Some(Token::Colon | Token::Comma) => true,
                    Some(Token::RightBrace) => {
                        self.struct_literal_rule.get() == StructLiteralRule::Allowed
                    }
                    _ => false,
                }
            }
            _ => false,
        };
        self.restore_pos(saved_pos);
        probe
    }
}

/// A select arm, or the report that one was refused and skipped.
pub(crate) enum ParsedSelectArm {
    Arm(Box<SelectArm>),
    Skipped,
}

const RANGE_PATTERN_BOUND_HINT: &str =
    "write both bounds as integer or character literals, as in `1..=5` or `'a'..='z'`";
