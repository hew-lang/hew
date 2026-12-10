//! Block and statement parsing.

#[allow(
    clippy::wildcard_imports,
    reason = "grammar-area submodules share the parent parser namespace via the split"
)]
use super::*;

/// Where a `break` is being parsed — controls where a (refused) operand ends.
/// Shared by the statement parser (`parse_stmt`) and the expression-position
/// desugar (`parse_primary`'s `Token::Break` arm) so the two spellings can
/// never drift apart.
#[derive(Clone, Copy)]
pub(crate) enum BreakValuePosition {
    /// `break;` — an operand would end at the mandatory `;`.
    Statement,
    /// `break` in expression position (e.g. a match-arm body) — no trailing
    /// `;`; an operand would end at whatever ends the surrounding expression,
    /// mirroring `Token::Return` in `parse_primary`.
    Expression,
}

enum BlockExprItem {
    Statement,
    Trailing(Spanned<Expr>),
    Abort,
}

impl Parser<'_> {
    // ── Statements ──

    /// Parses the `'label` suffix shared by `break` and `continue`, in both
    /// statement and expression position.
    pub(crate) fn parse_control_flow_label(&mut self) -> Option<Ident> {
        if let Some(Token::Label(l)) = self.peek() {
            let name = self.ident_at(&l[1..], &self.peek_span());
            self.advance();
            Some(name)
        } else {
            None
        }
    }

    /// True when the next token ends a `break` without starting an operand
    /// expression. `position` decides the terminator set: `;` or a
    /// block-closing `}` (the tail-of-block case, mirroring `Token::Return`'s
    /// statement-position handling below) in statement position, or the same
    /// "cannot begin an expression" stop set `return` uses in expression
    /// position.
    pub(crate) fn break_value_is_absent(&self, position: BreakValuePosition) -> bool {
        match position {
            BreakValuePosition::Statement => {
                matches!(self.peek(), Some(Token::Semicolon | Token::RightBrace))
            }
            BreakValuePosition::Expression => matches!(
                self.peek(),
                Some(
                    Token::Semicolon
                        | Token::RightBrace
                        | Token::RightParen
                        | Token::RightBracket
                        | Token::Comma
                        | Token::Else
                ) | None
            ),
        }
    }

    /// Refuses an operand on `break` with `E_BREAK_VALUE` (HEW-SPEC-2026
    /// §12.4). `break` is a pure control-flow statement: a loop never produces
    /// a value, so an operand has nowhere to go, and accepting it taught a
    /// loop-as-expression model the language does not have.
    ///
    /// The operand is parsed and discarded rather than left on the cursor, so
    /// a refused `break total;` reports one diagnostic instead of cascading
    /// token-mismatch errors through the rest of the statement. Both spellings
    /// of `break` (statement and expression position) route through here, so
    /// neither can accept what the other refuses.
    pub(crate) fn refuse_break_operand(&mut self, position: BreakValuePosition) {
        if self.break_value_is_absent(position) {
            return;
        }
        let operand_start = self.peek_span();
        let span = match self.parse_expr() {
            Some((_, operand_span)) => operand_start.start..operand_span.end,
            // `parse_expr` has already reported why the operand is unparseable;
            // still name the surface so the reader learns `break` takes none.
            None => operand_start,
        };
        self.error_at_with_hint(
            "E_BREAK_VALUE: `break` carries no operand; a loop never produces a value".to_string(),
            span,
            "assign to a `var` before `break`",
        );
    }

    /// Refuses the retired `for await` spelling (HEW-SPEC-2026 §4.12): `for`
    /// waits per item on its own. The word is consumed so the loop still
    /// parses and the reader gets one diagnostic instead of a pattern-position
    /// cascade.
    fn refuse_for_await(&mut self) {
        if self.peek() != Some(&Token::Await) {
            return;
        }
        let span = self.peek_span();
        self.advance();
        self.error_at_with_kind_and_hint(
            "E_FOR_AWAIT: `for` waits for each item on its own; there is no `for await`"
                .to_string(),
            span,
            "delete `await`",
            ParseDiagnosticKind::ForAwait,
        );
    }

    /// Parse `pattern in iterable`. A C-style parenthesised header,
    /// `for (x in items)`, is refused once and parsed as if unwrapped.
    fn parse_for_header(&mut self) -> Option<(Spanned<Pattern>, Spanned<Expr>)> {
        let parenthesised = self.peek() == Some(&Token::LeftParen) && {
            let mut depth = 0usize;
            let mut index = self.pos;
            let mut found = false;
            while let Some((token, _)) = self.tokens.get(index) {
                match token {
                    Token::LeftParen | Token::LeftBracket | Token::LeftBrace => depth += 1,
                    Token::RightParen | Token::RightBracket | Token::RightBrace => {
                        depth = depth.saturating_sub(1);
                        if depth == 0 {
                            break;
                        }
                    }
                    Token::In if depth == 1 => {
                        found = true;
                        break;
                    }
                    Token::Semicolon => break,
                    _ => {}
                }
                index += 1;
            }
            found
        };
        if !parenthesised {
            let pattern = self.parse_pattern()?;
            self.expect(&Token::In)?;
            let iterable = self.parse_for_iterable()?;
            return Some((pattern, iterable));
        }
        let open = self.peek_span();
        self.advance();
        let pattern = self.parse_pattern()?;
        self.expect(&Token::In)?;
        let iterable = self.parse_for_iterable()?;
        let close_end = self.peek_span().end;
        self.expect(&Token::RightParen)?;
        let hint = format!(
            "drop the parentheses: `for {} in {} {{ .. }}`",
            self.source_text(pattern.1.clone()),
            self.source_text(iterable.1.clone()),
        );
        self.error_at_with_hint(
            "a `for` header takes no parentheses".to_string(),
            open.start..close_end,
            hint,
        );
        Some((pattern, iterable))
    }

    /// Refuse `name++;` and `name--;` as one diagnostic, consuming the
    /// statement, instead of two bare parse errors at each `+`.
    fn refuse_increment_statement(&mut self) -> bool {
        let token = |offset: usize| self.tokens.get(self.pos + offset).map(|(token, _)| token);
        let (Some(Token::Identifier(name)), Some(first), Some(second)) =
            (token(0), token(1), token(2))
        else {
            return false;
        };
        let (operator, replacement) = match (first, second) {
            (Token::Plus, Token::Plus) => ("++", "+="),
            (Token::Minus, Token::Minus) => ("--", "-="),
            _ => return false,
        };
        if !matches!(token(3), Some(Token::Semicolon | Token::RightBrace) | None) {
            return false;
        }
        let name = name.to_string();
        let start = self.tokens[self.pos + 1].1.start;
        let end = self.tokens[self.pos + 2].1.end;
        self.advance();
        self.advance();
        self.advance();
        if self.peek() == Some(&Token::Semicolon) {
            self.advance();
        }
        self.error_at_with_hint(
            format!("Hew has no `{operator}` operator"),
            start..end,
            format!("write `{name} {replacement} 1;`"),
        );
        true
    }

    pub(crate) fn parse_block(&mut self) -> Option<Block> {
        if let Some(fragment) = self.peek_fragment() {
            if matches!(fragment, Fragment::Block(_)) {
                return match self.take_expression_fragment().ok().flatten()? {
                    (Expr::Block(block), _) => Some(block),
                    _ => None,
                };
            }
            self.invalid_fragment_position(&fragment, "a block");
            return None;
        }
        self.expect(&Token::LeftBrace)?;
        self.plain_doc_comments_in_block();

        let mut stmts = Vec::new();
        let mut trailing_expr = None;

        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            // Try to parse as statement first.
            let stmt_start_pos = self.pos;
            let stmt_start_errors = self.errors.len();
            if let Some(stmt) = self.parse_stmt() {
                // If this is the last item in the block (`}` follows immediately, no
                // semicolon consumed), and the statement is a value-bearing form (`if`,
                // `if let`, `match`), promote it to the block's trailing expression.
                // These forms produce a value — the HIR/MIR pipeline reads
                // `block.trailing_expr` as the return value of the block; a
                // `Stmt::If`/`Stmt::Match` leaves the return slot uninitialised.
                let at_tail = self.peek() == Some(&Token::RightBrace);
                let is_value_bearing = matches!(
                    stmt.0,
                    Stmt::If { .. } | Stmt::IfLet { .. } | Stmt::Match { .. }
                );
                if at_tail && is_value_bearing {
                    // SAFETY: `is_value_bearing` ensures promote_stmt_to_trailing_expr
                    // will always return Some for these exact variants.
                    let expr = Self::promote_stmt_to_trailing_expr(stmt)
                        .expect("promote_stmt_to_trailing_expr must succeed for If/IfLet/Match");
                    trailing_expr = Some(Box::new(expr));
                    break;
                }
                if is_value_bearing {
                    self.refuse_statement_block_continuation();
                }
                stmts.push(stmt);
                let mut first_semicolon = true;
                while self.peek() == Some(&Token::Semicolon) {
                    let span = self.peek_span();
                    self.advance();
                    if first_semicolon {
                        self.warning_at("unnecessary semicolon".to_string(), span);
                        first_semicolon = false;
                    } else {
                        self.error_at_with_kind_and_hint(
                            "unnecessary second semicolon".to_string(),
                            span,
                            "remove this separator",
                            ParseDiagnosticKind::SeparatorAfterBody,
                        );
                    }
                }
                continue;
            }

            if self.pos > stmt_start_pos || self.errors.len() > stmt_start_errors {
                self.recover_failed_block_statement(stmt_start_pos);
                self.note_recovered_from(self.token_start(stmt_start_pos));
                continue;
            }

            // A block-like expression at statement start ends at its closing
            // `}`, as `if`, `match` and the loops do: what follows begins the
            // next statement, so a `.Ok(x)` tail on the next line is its own
            // expression. Using the block's value needs parentheses.
            if self.peek_opens_statement_block() {
                let before = self.pos;
                if let Some(tail) = self.parse_statement_block(&mut stmts) {
                    trailing_expr = Some(Box::new(tail));
                    break;
                }
                // A refused block (the nesting limit) consumes nothing; skip
                // its opening token so the loop cannot retry it forever.
                if self.pos == before {
                    self.advance();
                }
                continue;
            }

            match self.parse_block_expr_item(&mut stmts) {
                BlockExprItem::Statement => {}
                BlockExprItem::Trailing(expr) => {
                    trailing_expr = Some(Box::new(expr));
                    break;
                }
                BlockExprItem::Abort => return None,
            }
        }

        self.close_body()?;

        Some(Block {
            stmts,
            trailing_expr,
        })
    }

    fn recover_failed_block_statement(&mut self, stmt_start_pos: usize) {
        let mut brace_depth = 0usize;
        while !self.at_end() {
            match self.peek() {
                Some(Token::LeftBrace) => {
                    brace_depth += 1;
                    self.advance();
                }
                Some(Token::RightBrace) => {
                    if brace_depth == 0 {
                        break;
                    }
                    brace_depth -= 1;
                    self.advance();
                    if brace_depth == 0 {
                        break;
                    }
                }
                Some(Token::Semicolon) if brace_depth == 0 => {
                    self.advance();
                    break;
                }
                _ if brace_depth == 0
                    && self.pos > stmt_start_pos
                    && self.peek_starts_statement_only() =>
                {
                    break;
                }
                _ => {
                    self.advance();
                }
            }
        }
        if self.pos == stmt_start_pos && !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            self.advance();
        }
    }

    /// Parse an expression or assignment in a block.
    fn parse_block_expr_item(&mut self, stmts: &mut Vec<Spanned<Stmt>>) -> BlockExprItem {
        if self.refuse_increment_statement() {
            return BlockExprItem::Statement;
        }
        let errors_before = self.errors.len();
        let Some(expr) = self.parse_expr() else {
            // One report covers the failed token and any run of the same
            // token after it (`;;;`, `,,,`): the expression parser's own
            // error when it gave one, else this.
            if self.errors.len() == errors_before {
                let found = match self.peek() {
                    Some(tok) => format!("{tok}"),
                    None => "end of file".to_string(),
                };
                self.error(format!("unexpected {found} in block"));
            }
            // A `}` closes an enclosing construct: consume only the one the
            // expression could not use.
            if let Some((failed, _)) = self.advance() {
                while failed != Token::RightBrace && self.peek() == Some(&failed) {
                    self.advance();
                }
            }
            return BlockExprItem::Statement;
        };

        if let Some(op) = self.parse_compound_assign_op() {
            let Some(value) = self.parse_expr() else {
                return BlockExprItem::Abort;
            };
            if self.expect(&Token::Semicolon).is_none() {
                return BlockExprItem::Abort;
            }
            let span = expr.1.start..value.1.end;
            stmts.push((
                Stmt::Assign {
                    target: expr,
                    op: Some(op),
                    value,
                },
                span,
            ));
        } else if self.eat(&Token::Equal) {
            let Some(value) = self.parse_expr() else {
                return BlockExprItem::Abort;
            };
            if self.expect(&Token::Semicolon).is_none() {
                return BlockExprItem::Abort;
            }
            let span = expr.1.start..value.1.end;
            // `_ = expr;` is the explicit discard: the same statement as
            // `let _ = expr;`, spelled without a binding no one reads.
            if matches!(&expr.0, Expr::Ident(name) if name.name == sym::UNDERSCORE) {
                stmts.push((
                    Stmt::Let {
                        pattern: (Pattern::Wildcard, expr.1.clone()),
                        ty: None,
                        value: Some(value),
                        else_block: None,
                    },
                    span,
                ));
            } else {
                stmts.push((
                    Stmt::Assign {
                        target: expr,
                        op: None,
                        value,
                    },
                    span,
                ));
            }
        } else if self.eat(&Token::Semicolon) {
            while self.peek() == Some(&Token::Semicolon) {
                let semi_span = self.peek_span();
                self.advance();
                self.error_at_with_kind_and_hint(
                    "unnecessary second semicolon".to_string(),
                    semi_span,
                    "remove this separator",
                    ParseDiagnosticKind::SeparatorAfterBody,
                );
            }
            let span = expr.1.clone();
            stmts.push((Stmt::Expression(expr), span));
        } else if self.after_unfinished_call() && self.peek_starts_statement_only() {
            let span = expr.1.clone();
            stmts.push((Stmt::Expression(expr), span));
        } else if Self::is_block_expr(&expr.0) && self.peek() != Some(&Token::RightBrace) {
            // Block-like expressions don't need semicolons.
            let span = expr.1.clone();
            stmts.push((Stmt::Expression(expr), span));
        } else {
            return BlockExprItem::Trailing(expr);
        }

        BlockExprItem::Statement
    }

    /// Parse the block-like expression that opens a statement, without the
    /// postfix and infix continuations an operand would take. It is returned
    /// when it ends the enclosing block (its tail) and pushed onto `stmts`
    /// otherwise.
    fn parse_statement_block(&mut self, stmts: &mut Vec<Spanned<Stmt>>) -> Option<Spanned<Expr>> {
        self.statement_block.set(true);
        let expr = self.parse_expr();
        self.statement_block.set(false);
        let expr = expr?;
        if self.peek() == Some(&Token::RightBrace) {
            return Some(expr);
        }
        self.refuse_statement_block_continuation();
        // A `;` that ends the statement belongs to its span: the checker reads
        // it as the source discarding the block's value on purpose.
        let end = if self.eat(&Token::Semicolon) {
            self.last_token_end
        } else {
            expr.1.end
        };
        let span = expr.1.start..end;
        stmts.push((Stmt::Expression(expr), span));
        None
    }

    /// A statement-start block is not an operand. Refuse what plainly meant
    /// one: a method call (`{ s }.len()`) or a binary-only operator on any
    /// line, and on the block's own line any token that would continue an
    /// expression (`unsafe { f() } - 1`, `{ g }(4)`, `{ v }[0]`). A token that
    /// can start an expression on the next line starts the next statement.
    fn refuse_statement_block_continuation(&mut self) {
        let binary_only = matches!(
            self.peek(),
            Some(
                Token::As
                    | Token::Is
                    | Token::EqualEqual
                    | Token::NotEqual
                    | Token::Less
                    | Token::LessEqual
                    | Token::Greater
                    | Token::GreaterEqual
                    | Token::AmpAmp
                    | Token::PipePipe
                    | Token::QuestionQuestion
                    | Token::Question
                    | Token::Plus
                    | Token::Slash
                    | Token::Percent
                    | Token::Caret
                    | Token::Ampersand
                    | Token::LessLess
                    | Token::GreaterGreater
            )
        );
        let method_call = self.peek() == Some(&Token::Dot)
            && matches!(
                self.peek_at(self.pos + 1),
                Some(Token::Identifier(name)) if name.starts_with(|c: char| c.is_lowercase() || c == '_')
            );
        let same_line_continuation = self.peek_on_same_line()
            && matches!(
                self.peek(),
                Some(
                    Token::Minus
                        | Token::Star
                        | Token::Pipe
                        | Token::LeftParen
                        | Token::LeftBracket
                        | Token::DotDot
                        | Token::DotDotEqual
                )
            );
        if binary_only || method_call || same_line_continuation {
            self.error_with_hint(
                "E_BLOCK_STATEMENT_OPERAND: a block at the start of a statement ends at its `}` \
                 and is not an operand"
                    .to_string(),
                "wrap the block in parentheses to call a method on its value or use it in an expression",
            );
        }
    }

    /// Parse the arm after an `if let`'s `else`, which the caller has already
    /// consumed. The arm is an expression, so `if let` chains with `else if`
    /// and `else if let` exactly as `if` does.
    ///
    /// `else if ..` is parsed as a statement and promoted, which builds the
    /// same tree `{ if .. }` produces and keeps the trailing `if` from
    /// swallowing whatever follows its block.
    fn parse_if_let_else_arm(&mut self) -> Option<Box<Spanned<Expr>>> {
        if self.peek() == Some(&Token::If) {
            let if_stmt = self.parse_stmt()?;
            return Some(Box::new(Self::promote_stmt_to_trailing_expr(if_stmt)?));
        }
        let start = self.peek_span().start;
        let block = self.parse_block()?;
        let end = self.last_token_end;
        Some(Box::new((Expr::Block(block), start..end)))
    }

    /// Convert a value-bearing statement (`Stmt::If`, `Stmt::IfLet`,
    /// `Stmt::Match`) that appears in tail position into the equivalent
    /// expression form, so the block's `trailing_expr` slot can be populated.
    ///
    /// Returns `None` for statement forms that are not value-bearing (i.e.
    /// statements that never reach this function in practice because the caller
    /// guards on `is_value_bearing` first).
    ///
    /// Span notes: `Stmt::If` does not store individual spans for `then_block`
    /// and `else_block`.  We wrap their `Block` values inside `Expr::Block`
    /// nodes and assign each one a span that starts at the end of the
    /// preceding element and ends at the close of the outer statement.  This is
    /// a conservative approximation; diagnostic positions within the blocks are
    /// still anchored by the expressions and statements inside them, so the
    /// wrapper span matters only for coarse messages like "this block has type
    /// T" — where "the if statement" is equally informative.
    pub(crate) fn promote_stmt_to_trailing_expr(stmt: Spanned<Stmt>) -> Option<Spanned<Expr>> {
        let (stmt_kind, stmt_span) = stmt;
        match stmt_kind {
            Stmt::If {
                condition,
                then_block,
                else_block,
            } => {
                // Wrap `then_block: Block` as `Expr::Block` with an empty
                // (zero-length) span.
                //
                // WHY empty span: `Stmt::If` does not store individual block
                // spans; they are consumed inside `parse_block` and not
                // propagated.  Recovering them without modifying `Stmt::If`
                // (which would cascade through HIR/MIR and serialisers) is out
                // of scope for this slice.
                //
                // CONSERVATIVE CORRECTNESS: `span_contains_offset` in
                // completions.rs returns `true` for any empty span, so LSP
                // completions walk both branches unconditionally — matching the
                // pre-promotion behaviour where `collect_locals_from_stmt` for
                // `Stmt::If` also walks both branches without a span guard.
                //
                // WHEN obsolete: once `Stmt::If` carries `then_block_span` and
                // `else_block_span` fields, thread them through here and drop
                // the empty-span approximation.
                //
                // WHAT the real fix looks like: capture `self.peek_span()` at
                // each `parse_block()` call site for `then_block` and `else_block`
                // inside `parse_stmt`, store those ranges on `Stmt::If`, then
                // use them here.
                let block_start = condition.1.end;
                let then_expr = Box::new((Expr::Block(then_block), block_start..block_start));
                let else_expr = else_block
                    .map(|eb| Box::new(Self::convert_else_block_to_expr(eb, stmt_span.end)));
                Some((
                    Expr::If {
                        condition: Box::new(condition),
                        then_block: then_expr,
                        else_block: else_expr,
                    },
                    stmt_span,
                ))
            }
            Stmt::IfLet {
                conditions,
                body,
                else_body,
            } => {
                // Stmt::IfLet and Expr::IfLet share the same `else_body` type.
                Some((
                    Expr::IfLet {
                        conditions,
                        body,
                        else_body,
                    },
                    stmt_span,
                ))
            }
            Stmt::Match { scrutinee, arms } => Some((
                Expr::Match {
                    scrutinee: Box::new(scrutinee),
                    arms,
                },
                stmt_span,
            )),
            _ => None,
        }
    }

    /// Convert an `ElseBlock` (from `Stmt::If`) into a `Spanned<Expr>` usable
    /// as the `else_block` field of `Expr::If`.
    pub(crate) fn convert_else_block_to_expr(
        else_block: ElseBlock,
        parent_end: usize,
    ) -> Spanned<Expr> {
        if let Some(if_stmt) = else_block.if_stmt {
            // `else if ...` — recursively promote the nested `Stmt::If`.
            let span = if_stmt.1.clone();
            if let Some(promoted) = Self::promote_stmt_to_trailing_expr(*if_stmt) {
                return promoted;
            }
            // Fallback: should be unreachable if the nested stmt is Stmt::If.
            (
                Expr::Block(Block {
                    stmts: vec![],
                    trailing_expr: None,
                }),
                span,
            )
        } else if let Some(block) = else_block.block {
            // `else { ... }` — Block has no own span; use an empty span so that
            // span_contains_offset always returns true (empty spans are treated as
            // "universally contained").  This is conservative but correct: callers
            // still consult inner statement spans for finer positioning.
            // See the WHY/WHEN/WHAT on the Stmt::If arm in
            // `promote_stmt_to_trailing_expr` for the full rationale.
            (Expr::Block(block), parent_end..parent_end)
        } else {
            // Malformed ElseBlock — produce an empty block as a safe default.
            (
                Expr::Block(Block {
                    stmts: vec![],
                    trailing_expr: None,
                }),
                parent_end..parent_end,
            )
        }
    }

    /// Parse an `if` / `while` condition (§12.5): one or more operands joined
    /// with `&&`, each either `let PATTERN = expr` or a boolean expression.
    ///
    /// A plain boolean condition parses as a single operand through the
    /// ordinary expression parser, so `a || b && c` keeps its precedence. Once
    /// a `let` joins the chain the operands bind tighter than `&&` and `||`, so
    /// each one ends at its joiner; `||` cannot join a `let` operand and is
    /// refused here rather than silently regrouping the condition.
    pub(crate) fn parse_condition(&mut self) -> Option<Vec<ConditionItem>> {
        let mut items = Vec::new();
        let mut has_let = false;
        if self.eat(&Token::Let) {
            items.push(self.parse_let_condition()?);
            has_let = true;
        } else {
            items.push(ConditionItem::Expr(self.parse_cond_expr()?));
        }
        while self.eat(&Token::AmpAmp) {
            if self.eat(&Token::Let) {
                items.push(self.parse_let_condition()?);
                has_let = true;
            } else {
                items.push(ConditionItem::Expr(self.parse_condition_operand()?));
            }
        }
        if has_let && self.peek() == Some(&Token::PipePipe) {
            self.error_with_hint(
                "E_OR_JOINED_LET_CONDITION: `||` cannot join a `let` pattern in a condition"
                    .to_string(),
                "split the alternatives into separate `if let` arms, or match on the value",
            );
            // Recovery: consume the rest of the condition so the block still
            // parses and the reader gets one diagnostic instead of a cascade.
            while self.eat(&Token::PipePipe) || self.eat(&Token::AmpAmp) {
                let _ = self.eat(&Token::Let);
                items.push(ConditionItem::Expr(self.parse_condition_operand()?));
            }
        }
        Some(items)
    }

    /// Parse one `let PATTERN = expr` condition operand, the `let` already
    /// consumed.
    fn parse_let_condition(&mut self) -> Option<ConditionItem> {
        let pattern = self.parse_pattern()?;
        self.expect(&Token::Equal)?;
        // The scrutinee admits a struct literal (`if let P = Point { x: 1, y: 2 }
        // { … }`) except an empty one or a lone shorthand field: in
        // `if let .Some(v) = opt { v }` the braces are the body. The joiner precedence is capped so the
        // operand ends at `&&`.
        let _guard = self.set_struct_literal_rule(StructLiteralRule::ExplicitFieldsOnly);
        let expr = self.parse_expr_bp(CONDITION_OPERAND_BP)?;
        Some(ConditionItem::Let { pattern, expr })
    }

    /// Parse a `for` loop's iterable. A struct literal reads as one, except an
    /// empty one or a lone shorthand field: in `for i in 0..n { i }` and
    /// `for x in xs {}` the braces are the body.
    fn parse_for_iterable(&mut self) -> Option<Spanned<Expr>> {
        let _guard = self.set_struct_literal_rule(StructLiteralRule::ExplicitFieldsOnly);
        self.parse_expr()
    }

    /// Parse one operand of a pattern condition: an expression that stops at
    /// the `&&` or `||` that joins it to the next operand.
    fn parse_condition_operand(&mut self) -> Option<Spanned<Expr>> {
        let _guard = self.set_no_struct_literal(true);
        self.parse_expr_bp(CONDITION_OPERAND_BP)
    }

    #[expect(clippy::too_many_lines, reason = "parser function with many branches")]
    pub(crate) fn parse_stmt(&mut self) -> Option<Spanned<Stmt>> {
        let _guard = self.enter_recursion()?;
        let start = self.peek_span().start;

        // Check for labeled loop/while: @label: loop/while. A bare @name in
        // expression position is a context-reader candidate.
        if matches!(self.peek(), Some(Token::Label(_)))
            && self.peek_at(self.pos + 1) == Some(&Token::Colon)
        {
            return self.parse_labeled_stmt(start);
        }

        let stmt = match self.peek() {
            Some(Token::Let) => {
                self.advance();

                // `let mut x = …` is the single most common Rust-shaped typo:
                // Hew spells mutability `var`, not `mut`. Recognizing it here,
                // before the pattern parse, lets the whole statement recover
                // as `var name = …` behind one diagnostic. Left to fall
                // through to `parse_pattern`, `mut` matches none of the
                // pattern-start arms — it lands in `error_invalid_pattern`'s
                // reserved-word branch (which tells the user to rename `mut`
                // itself, nonsensically), aborts the `let` parse without
                // consuming `mut`, and the block-statement loop then cascades
                // two more errors resyncing token-by-token.
                if self.peek() == Some(&Token::Mut) {
                    let mut_span = self.peek_span();
                    self.advance();
                    let hint = match self.peek() {
                        Some(Token::Identifier(name)) => {
                            format!(
                                "delete `mut` and change `let` to `var`: write `var {name} = …`"
                            )
                        }
                        _ => "delete `mut` and change `let` to `var`".to_string(),
                    };
                    self.error_at_with_hint(
                        "Hew spells mutability `var`, not `let mut`".to_string(),
                        mut_span,
                        hint,
                    );

                    let (name, name_span) = self.expect_ident_spanned()?;

                    let ty = if self.eat(&Token::Colon) {
                        Some(self.parse_type()?)
                    } else {
                        None
                    };

                    let value = if self.eat(&Token::Equal) {
                        Some(self.parse_expr()?)
                    } else {
                        None
                    };

                    self.expect(&Token::Semicolon)?;

                    let end = self.last_token_end;
                    return Some((
                        Stmt::Var {
                            name,
                            name_span,
                            ty,
                            value,
                        },
                        start..end,
                    ));
                }

                let pattern = self.parse_pattern()?;

                // One place carries error propagation: the `?` operator on the
                // expression. A `?` on the binding name is refused.
                if self.peek() == Some(&Token::Question) {
                    let q_span = self.peek_span();
                    self.error_at_with_hint(
                        "`?` on a `let` binding is not valid; propagation belongs on the \
                         expression"
                            .to_string(),
                        q_span,
                        "write `let value = call()?;`",
                    );
                    return None;
                }

                let ty = if self.eat(&Token::Colon) {
                    Some(self.parse_type()?)
                } else {
                    None
                };

                let value = if self.eat(&Token::Equal) {
                    Some(self.parse_expr()?)
                } else {
                    None
                };

                if value.is_none() {
                    if !matches!(pattern.0, Pattern::Identifier(_)) {
                        self.error_at_with_kind_and_hint(
                            "E_DEFERRED_DECL_PATTERN: a declaration without a value requires a single binding".to_string(),
                            pattern.1.clone(),
                            "initialize the pattern, or declare each binding separately",
                            ParseDiagnosticKind::DeferredDeclPattern,
                        );
                    } else if ty.is_none() {
                        self.error_at_with_kind_and_hint(
                            "E_DEFERRED_DECL_TYPE: a declaration without a value requires an explicit type".to_string(),
                            pattern.1.clone(),
                            "add a type annotation or an initializer",
                            ParseDiagnosticKind::DeferredDeclType,
                        );
                    }
                }

                // `let Pat = expr else { <diverging block> };` — the let-else
                // fallback clause, parsed AFTER the value and BEFORE the
                // terminating `;`. The else block is carried structurally so
                // the checker can enforce that it diverges; it is NOT desugared
                // away here. An `else` with no initialiser (`let x else {…}`)
                // has nothing to bind, so it is rejected.
                let else_block = if self.eat(&Token::Else) {
                    if value.is_none() {
                        self.error(
                            "`let … else { … }` requires an initialiser before the \
                             `else` clause"
                                .to_string(),
                        );
                        return None;
                    }
                    Some(self.parse_block()?)
                } else {
                    None
                };

                self.expect(&Token::Semicolon)?;

                Stmt::Let {
                    pattern,
                    ty,
                    value,
                    else_block,
                }
            }
            Some(Token::Var) => {
                self.advance();
                let (name, name_span) = self.expect_ident_spanned()?;

                let ty = if self.eat(&Token::Colon) {
                    Some(self.parse_type()?)
                } else {
                    None
                };

                let value = if self.eat(&Token::Equal) {
                    Some(self.parse_expr()?)
                } else {
                    None
                };

                self.expect(&Token::Semicolon)?;

                if value.is_none() && ty.is_none() {
                    self.error_at_with_kind_and_hint(
                        "E_DEFERRED_DECL_TYPE: a declaration without a value requires an explicit type".to_string(),
                        name_span.clone(),
                        "add a type annotation or an initializer",
                        ParseDiagnosticKind::DeferredDeclType,
                    );
                }

                Stmt::Var {
                    name,
                    name_span,
                    ty,
                    value,
                }
            }
            // These don't need semicolons (they have blocks)
            Some(Token::If) => {
                self.advance();
                let mut conditions = self.parse_condition()?;
                if conditions
                    .iter()
                    .any(|item| matches!(item, ConditionItem::Let { .. }))
                {
                    let body = self.parse_block()?;
                    let else_body = if self.eat(&Token::Else) {
                        Some(self.parse_if_let_else_arm()?)
                    } else {
                        None
                    };
                    Stmt::IfLet {
                        conditions,
                        body,
                        else_body,
                    }
                } else {
                    let ConditionItem::Expr(condition) = conditions.remove(0) else {
                        unreachable!("a condition with no `let` operand is one expression")
                    };
                    let then_block = self.parse_block()?;

                    let else_block = if self.eat(&Token::Else) {
                        if self.peek() == Some(&Token::If) {
                            // else if
                            let if_stmt = Box::new(self.parse_stmt()?);
                            Some(ElseBlock {
                                is_if: true,
                                if_stmt: Some(if_stmt),
                                block: None,
                            })
                        } else {
                            // else block
                            let block = self.parse_block()?;
                            Some(ElseBlock {
                                is_if: false,
                                if_stmt: None,
                                block: Some(block),
                            })
                        }
                    } else {
                        None
                    };

                    Stmt::If {
                        condition,
                        then_block,
                        else_block,
                    }
                }
            }
            Some(Token::Match) => {
                self.advance();
                let scrutinee = self.parse_cond_expr()?;
                self.expect(&Token::LeftBrace)?;

                let mut arms = Vec::new();
                while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                    let before = self.pos;
                    if let Some(arm) = self.parse_match_arm() {
                        arms.push(arm);
                    } else {
                        self.skip_to_match_arm_boundary();
                        if self.pos == before && !self.at_end() {
                            self.advance();
                        }
                        self.note_recovered_from(self.token_start(before));
                    }
                }

                self.expect(&Token::RightBrace)?;

                Stmt::Match { scrutinee, arms }
            }
            Some(Token::Loop) => {
                self.advance();
                let body = self.parse_block()?;
                Stmt::Loop { label: None, body }
            }
            Some(Token::While) => {
                let keyword_start = self.peek_span().start;
                self.advance();
                let mut conditions = self.parse_condition()?;
                if conditions
                    .iter()
                    .any(|item| matches!(item, ConditionItem::Let { .. }))
                {
                    let body = self.parse_block()?;
                    Stmt::WhileLet {
                        label: None,
                        conditions,
                        body,
                    }
                } else {
                    let ConditionItem::Expr(condition) = conditions.remove(0) else {
                        unreachable!("a condition with no `let` operand is one expression")
                    };
                    let header_span = Some(keyword_start..self.last_token_end);
                    let body = self.parse_block()?;
                    Stmt::While {
                        header_span,
                        label: None,
                        condition,
                        body,
                    }
                }
            }
            Some(Token::For) => {
                self.advance();
                self.refuse_for_await();
                let (pattern, iterable) = self.parse_for_header()?;
                let body = self.parse_block()?;
                Stmt::For {
                    label: None,
                    pattern,
                    iterable,
                    body,
                }
            }
            Some(Token::Break) => {
                self.advance();
                let label = self.parse_control_flow_label();
                self.refuse_break_operand(BreakValuePosition::Statement);
                // Mirrors `Token::Return` below: a statement-position `break`
                // normally ends with `;`, but not when it is the last item in
                // a block (`}` follows) — the `else { break }` / `if c {
                // break }`-tail shape.
                if self.peek() != Some(&Token::RightBrace) {
                    self.expect(&Token::Semicolon)?;
                }
                Stmt::Break { label }
            }
            Some(Token::Continue) => {
                self.advance();
                let label = self.parse_control_flow_label();
                if self.peek() != Some(&Token::RightBrace) {
                    self.expect(&Token::Semicolon)?;
                }
                Stmt::Continue { label }
            }
            Some(Token::Return) => {
                self.advance();
                if self.eat_error_return_marker() {
                    let value = self.parse_expr()?;
                    let end = value.1.end;
                    if self.peek() != Some(&Token::RightBrace) {
                        self.expect(&Token::Semicolon)?;
                    }
                    return Some((
                        Stmt::Expression((Expr::ReturnError(Box::new(value)), start..end)),
                        start..end,
                    ));
                }
                let value = if matches!(self.peek(), Some(Token::Semicolon | Token::RightBrace)) {
                    None
                } else {
                    Some(self.parse_expr()?)
                };
                // A statement-position `return` normally ends with `;`. When it
                // is the last item in a block (`}` follows, no `;`), it is the
                // block's trailing `return` — `parse_block` promotes the
                // resulting `Stmt::Return` to a trailing `Expr::Return`, so do
                // not demand a `;` here. This is the `else { return … }`
                // let-else body and the `if c { return … }`-tail shape.
                if self.peek() != Some(&Token::RightBrace) {
                    self.expect(&Token::Semicolon)?;
                }
                Stmt::Return(value)
            }
            Some(Token::Defer) => {
                self.advance();
                let failure_only = self.peek() == Some(&Token::Identifier("err"));
                if failure_only {
                    self.advance_contextual_keyword();
                }
                // A block body ends the statement, as for if/while/for, so a
                // following `.Ok(x)` tail starts a new expression rather than
                // calling a method on the deferred block.
                let expr = if self.peek() == Some(&Token::LeftBrace) {
                    let start = self.peek_span().start;
                    let block = self.parse_block()?;
                    let end = self.last_token_end;
                    (Expr::Block(block), start..end)
                } else {
                    let expr = self.parse_expr()?;
                    self.expect(&Token::Semicolon)?;
                    expr
                };
                Stmt::Defer {
                    body: Box::new(expr),
                    failure_only,
                }
            }
            _ => {
                // Not a recognized statement keyword - this will be handled by the caller
                return None;
            }
        };

        let end = self.last_token_end;
        Some((stmt, start..end))
    }

    /// Parse a labeled statement: `'label: while ...` or `'label: loop ...`
    pub(crate) fn parse_labeled_stmt(&mut self, start: usize) -> Option<Spanned<Stmt>> {
        let label_tok = self.advance()?;
        let label = if let (Token::Label(l), span) = label_tok {
            self.ident_at(&l[1..], &span)
        } else {
            return None;
        };
        self.expect(&Token::Colon)?;

        let stmt = match self.peek() {
            Some(Token::While) => {
                let keyword_start = self.peek_span().start;
                self.advance();
                let mut conditions = self.parse_condition()?;
                if conditions
                    .iter()
                    .any(|item| matches!(item, ConditionItem::Let { .. }))
                {
                    let body = self.parse_block()?;
                    Stmt::WhileLet {
                        label: Some(label),
                        conditions,
                        body,
                    }
                } else {
                    let ConditionItem::Expr(condition) = conditions.remove(0) else {
                        unreachable!("a condition with no `let` operand is one expression")
                    };
                    let header_span = Some(keyword_start..self.last_token_end);
                    let body = self.parse_block()?;
                    Stmt::While {
                        header_span,
                        label: Some(label),
                        condition,
                        body,
                    }
                }
            }
            Some(Token::Loop) => {
                self.advance();
                let body = self.parse_block()?;
                Stmt::Loop {
                    label: Some(label),
                    body,
                }
            }
            Some(Token::For) => {
                self.advance();
                self.refuse_for_await();
                let (pattern, iterable) = self.parse_for_header()?;
                let body = self.parse_block()?;
                Stmt::For {
                    label: Some(label),
                    pattern,
                    iterable,
                    body,
                }
            }
            _ => {
                self.error("expected `while`, `loop`, or `for` after label".to_string());
                return None;
            }
        };

        let end = self.last_token_end;
        Some((stmt, start..end))
    }

    pub(crate) fn parse_compound_assign_op(&mut self) -> Option<CompoundAssignOp> {
        match self.peek() {
            Some(Token::PlusEqual) => {
                self.advance();
                Some(CompoundAssignOp::Add)
            }
            Some(Token::MinusEqual) => {
                self.advance();
                Some(CompoundAssignOp::Subtract)
            }
            Some(Token::StarEqual) => {
                self.advance();
                Some(CompoundAssignOp::Multiply)
            }
            Some(Token::SlashEqual) => {
                self.advance();
                Some(CompoundAssignOp::Divide)
            }
            Some(Token::PercentEqual) => {
                self.advance();
                Some(CompoundAssignOp::Modulo)
            }
            Some(Token::AmpEqual) => {
                self.advance();
                Some(CompoundAssignOp::BitAnd)
            }
            Some(Token::PipeEqual) => {
                self.advance();
                Some(CompoundAssignOp::BitOr)
            }
            Some(Token::CaretEqual) => {
                self.advance();
                Some(CompoundAssignOp::BitXor)
            }
            Some(Token::LessLessEqual) => {
                self.advance();
                Some(CompoundAssignOp::Shl)
            }
            Some(Token::GreaterGreaterEqual) => {
                self.advance();
                Some(CompoundAssignOp::Shr)
            }
            _ => None,
        }
    }
}
