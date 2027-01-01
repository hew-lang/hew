//! Expression parsing (Pratt precedence), postfix chains, lambdas, and
//! struct-literal initialization.

#[allow(
    clippy::wildcard_imports,
    reason = "grammar-area submodules share the parent parser namespace via the split"
)]
use super::*;
use crate::ast::{MetaBinding, ParameterOwnership};
use crate::chain::Chain;

impl Parser<'_> {
    /// A name or module path without call, index or type argument suffixes.
    fn parse_dotted_name(&mut self) -> Option<Spanned<Expr>> {
        let (name, span) = self.expect_ident_spanned()?;
        let start = span.start;
        let mut path = (Expr::Ident(name), span);
        while self.eat(&Token::Dot) {
            let field = self.expect_ident_spanned()?;
            path = (
                Expr::FieldAccess {
                    object: Chain::new(path),
                    field,
                },
                start..self.last_token_end,
            );
        }
        Some(path)
    }

    fn parse_with_expression(&mut self) -> Option<Expr> {
        let keyword = self.peek_span();
        self.advance();
        if !self.eat(&Token::LeftParen) {
            self.error_at_with_kind_and_hint(
                "`with` requires parentheses around the metadata bindings".into(),
                keyword,
                "write `with (KEY: value) { ... }` and put all bindings inside the parentheses",
                ParseDiagnosticKind::MetadataParentheses,
            );
            return None;
        }
        let mut bindings = Vec::new();
        loop {
            let key = self.parse_dotted_name()?;
            self.expect(&Token::Colon)?;
            let value = self.with_struct_literals_allowed(Self::parse_expr)?;
            bindings.push(MetaBinding { key, value });
            if !self.eat(&Token::Comma) || self.peek() == Some(&Token::RightParen) {
                break;
            }
        }
        self.expect(&Token::RightParen)?;
        Some(Expr::With {
            bindings,
            body: self.parse_block()?,
        })
    }

    // ── Expressions (Pratt Precedence) ──
    /// Decide whether the `<...>` at the cursor is a generic-application
    /// suffix.  The scan is linear and its interior language is deliberately
    /// bounded to identifier/primitive type names, `.`, `,`, and
    /// balanced nested angle brackets.  The outer `>` commits only when the
    /// following token starts a postfix or ends the value expression; once
    /// committed, a later type parse error never backtracks into relational
    /// operators.
    fn generic_apply_suffix_commits(&self) -> bool {
        if self.peek() != Some(&Token::Less) {
            return false;
        }
        let mut depth = 0usize;
        let mut idx = self.pos;
        loop {
            match self.peek_at(idx) {
                Some(Token::Less) => depth += 1,
                Some(Token::Greater) => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        return matches!(
                            self.peek_at(idx + 1),
                            None | Some(
                                Token::LeftParen
                                    | Token::Dot
                                    | Token::LeftBrace
                                    | Token::Semicolon
                                    | Token::Comma
                                    | Token::RightParen
                                    | Token::RightBracket
                                    | Token::RightBrace
                            )
                        );
                    }
                }
                Some(Token::GreaterGreater) if depth >= 2 => {
                    depth -= 2;
                    if depth == 0 {
                        return matches!(
                            self.peek_at(idx + 1),
                            None | Some(
                                Token::LeftParen
                                    | Token::Dot
                                    | Token::LeftBrace
                                    | Token::Semicolon
                                    | Token::Comma
                                    | Token::RightParen
                                    | Token::RightBracket
                                    | Token::RightBrace
                            )
                        );
                    }
                }
                Some(Token::Comma | Token::Dot) => {}
                Some(token) if Self::is_ident_token(token) => {}
                _ => return false,
            }
            idx += 1;
        }
    }

    fn qualified_assoc_path_commits(&self) -> bool {
        if self.peek() != Some(&Token::Less) {
            return false;
        }
        let mut depth = 0usize;
        let mut saw_as = false;
        let mut idx = self.pos;
        loop {
            match self.peek_at(idx) {
                Some(Token::Less) => depth += 1,
                Some(Token::As) if depth == 1 => saw_as = true,
                Some(Token::Greater) => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        return saw_as && self.peek_at(idx + 1) == Some(&Token::Dot);
                    }
                }
                Some(Token::GreaterGreater) if depth >= 2 => {
                    depth -= 2;
                    if depth == 0 {
                        return saw_as && self.peek_at(idx + 1) == Some(&Token::Dot);
                    }
                }
                None => return false,
                _ => {}
            }
            idx += 1;
        }
    }

    fn record_init_suffix_allowed(&mut self, expr: &Expr) -> bool {
        let explicit_generic = matches!(expr, Expr::GenericApplySuffix { .. });
        // A context variant takes one record: `.c{}{}` must not let the second
        // brace group replace the first.
        let eligible = match expr {
            Expr::ContextVariant(context) => context.record.is_none(),
            Expr::GenericApplySuffix { .. } | Expr::QualifiedAssoc(_) => true,
            _ => false,
        };
        // A record literal starts with a name; `(.c) { .. }` is no more one
        // than `(Name) { .. }` is.
        let parenthesized = self
            .pos
            .checked_sub(1)
            .is_some_and(|last| self.peek_at(last) == Some(&Token::RightParen));
        eligible
            && !parenthesized
            && (explicit_generic || !self.no_struct_literal())
            && self.peek() == Some(&Token::LeftBrace)
            && self.probe_struct_init_brace()
    }

    fn parse_record_init_postfix(&mut self, lhs: Spanned<Expr>) -> Option<Spanned<Expr>> {
        let expr_start = lhs.1.start;
        self.advance();
        let (fields, field_labels, base) =
            self.with_struct_literals_allowed(Self::parse_struct_init_fields)?;
        let end = self.last_token_end;
        Some(match lhs {
            (Expr::ContextVariant(mut context), _) => {
                context.record = Some(Box::new(ContextVariantRecord {
                    fields,
                    field_labels,
                    base,
                }));
                (Expr::ContextVariant(context), expr_start..end)
            }
            (Expr::GenericApplySuffix { target, type_args }, _) => {
                if let Some(path) = Path::from_chain(&target) {
                    (
                        Expr::StructInit {
                            path,
                            fields,
                            field_labels,
                            type_args: Some(type_args),
                            base,
                        },
                        expr_start..end,
                    )
                } else {
                    let generic = (
                        Expr::GenericApplySuffix { target, type_args },
                        expr_start..end,
                    );
                    (
                        Expr::RecordInitSuffix {
                            target: crate::chain::Chain::new(generic),
                            fields,
                            field_labels,
                            base,
                        },
                        expr_start..end,
                    )
                }
            }
            other => (
                Expr::RecordInitSuffix {
                    target: crate::chain::Chain::new(other),
                    fields,
                    field_labels,
                    base,
                },
                expr_start..end,
            ),
        })
    }

    fn parse_generic_apply_postfix(&mut self, lhs: Spanned<Expr>) -> Option<Spanned<Expr>> {
        let start = lhs.1.start;
        self.advance();
        let type_args = self.parse_type_args()?;
        let end = self.last_token_end;
        Some((
            Expr::GenericApplySuffix {
                target: Chain::new(lhs),
                type_args,
            },
            start..end,
        ))
    }

    fn parse_qualified_assoc_primary(&mut self) -> Option<Expr> {
        Some(Expr::QualifiedAssoc(Box::new(
            self.parse_qualified_assoc_path(TypeParseContext::Ordinary)?,
        )))
    }

    pub(crate) fn parse_expr(&mut self) -> Option<Spanned<Expr>> {
        let _guard = self.enter_recursion()?;
        self.parse_expr_bp(0)
    }

    /// Count prefix operands as syntactic nesting, just like parentheses.
    fn parse_prefix_operand(&mut self, rbp: u8) -> Option<Spanned<Expr>> {
        let _guard = self.enter_recursion()?;
        self.parse_expr_bp(rbp)
    }

    /// True while a bare identifier directly followed by `{` must be read as an
    /// identifier (block opener) rather than a struct literal — i.e. inside an
    /// `if`/`while` condition or `match` scrutinee at the top level.
    pub(crate) fn no_struct_literal(&self) -> bool {
        self.struct_literal_rule.get() == StructLiteralRule::Forbidden
    }

    /// Set the struct-literal rule to `Forbidden` (`true`) or `Allowed`
    /// (`false`) and return a guard that restores the previous rule on drop.
    pub(crate) fn set_no_struct_literal(&self, value: bool) -> NoStructLiteralGuard {
        self.set_struct_literal_rule(if value {
            StructLiteralRule::Forbidden
        } else {
            StructLiteralRule::Allowed
        })
    }

    /// Set the struct-literal rule and return a guard that restores the
    /// previous rule on drop. Survives every early `return`/`?` path.
    pub(crate) fn set_struct_literal_rule(&self, rule: StructLiteralRule) -> NoStructLiteralGuard {
        NoStructLiteralGuard {
            cell: Rc::clone(&self.struct_literal_rule),
            prev: self.struct_literal_rule.replace(rule),
        }
    }

    /// Mark the next `parse_expr_bp` call as a block-opened match-arm body and
    /// return a guard that clears the mark on drop. See
    /// [`Parser::block_arm_body`].
    pub(crate) fn set_block_arm_body(&self) -> BlockArmBodyGuard {
        let prev = self.block_arm_body.replace(true);
        BlockArmBodyGuard {
            cell: Rc::clone(&self.block_arm_body),
            prev,
        }
    }

    /// Read and clear the block-arm-body mark. Called once at the top of
    /// `parse_expr_bp` so only the outermost parse of the arm body sees it and
    /// expressions nested inside the block keep ordinary postfix parsing.
    pub(crate) fn take_block_arm_body(&self) -> bool {
        self.block_arm_body.replace(false)
    }

    fn parse_if_arm(&mut self, allow_if: bool) -> Option<Spanned<Expr>> {
        let _guard = self.enter_recursion()?;
        if allow_if && self.peek() == Some(&Token::If) {
            self.parse_primary()
        } else {
            let start = self.peek_span().start;
            let block = self.with_struct_literals_allowed(Self::parse_block)?;
            Some((Expr::Block(block), start..self.last_token_end))
        }
    }

    /// Parse an `if`/`while` condition or `match` scrutinee. In this position a
    /// bare identifier directly followed by `{` opens the block, never a struct
    /// literal, so the `no_struct_literal` restriction is set for the duration
    /// of the parse. The restriction is lifted again inside any bracketing
    /// delimiter (see the `(...)`, `[...]`, call-args, index, and struct-body
    /// parse sites), so `if (Foo { a: 1 }).b {…}` and other delimited struct
    /// literals in the condition still parse.
    pub(crate) fn parse_cond_expr(&mut self) -> Option<Spanned<Expr>> {
        let _guard = self.set_no_struct_literal(true);
        self.parse_expr()
    }

    /// Parse a match guard or a `select` source, where `(ready) =>` is the end
    /// of the expression and its arm's arrow, not a closure in the old form.
    pub(crate) fn parse_expr_before_arrow(&mut self) -> Option<Spanned<Expr>> {
        let _guard = self.set_struct_literal_rule(StructLiteralRule::AllowedBeforeArrow);
        self.parse_expr()
    }

    /// Run `f` with the `no_struct_literal` restriction lifted. Used when the
    /// parser descends through an unambiguous delimiter (`(...)`, `[...]`, call
    /// args, index, struct body): the enclosing `{` is no longer the condition's
    /// block, so a struct literal there is no longer ambiguous.
    pub(crate) fn with_struct_literals_allowed<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let _guard = self.set_no_struct_literal(false);
        f(self)
    }

    pub(crate) fn parse_expr_bp(&mut self, min_bp: u8) -> Option<Spanned<Expr>> {
        // Genuine nesting still recurses, up to MAX_DEPTH. Enter through a
        // small frame so the large Pratt/primary frames cannot exhaust the
        // compiler stack before that existing diagnostic is reached.
        crate::stack::ensure_sufficient_stack(|| self.parse_expr_bp_inner(min_bp))
    }

    #[expect(
        clippy::too_many_lines,
        reason = "Pratt parser covers many expression forms"
    )]
    fn parse_expr_bp_inner(&mut self, min_bp: u8) -> Option<Spanned<Expr>> {
        let start = self.peek_span().start;
        // Taken (not read) so the restriction covers this expression only: the
        // statements inside the arm's block parse with ordinary postfix rules.
        let block_arm_body = self.take_block_arm_body();
        let statement_block = self.statement_block.replace(false);

        // `&expr` is not an expression in Hew. `&` is infix bitwise-and and the
        // type-level borrow marker (`&T`, ABI substrate); there is no
        // prefix-reference/borrow expression. Duplication is spelled `clone x`.
        // Catch a leading `&` in operand position with a targeted diagnostic so
        // the reader is pointed at `clone` instead of a generic parse error,
        // then recover by parsing the operand as if the `&` were absent (one
        // diagnostic, no cascade).
        if self.peek() == Some(&Token::Ampersand) {
            self.error_with_hint(
                "`&` is not a prefix operator; Hew has no reference or borrow \
                 expression"
                    .to_string(),
                "to duplicate a value, write `clone x`",
            );
            self.advance()?; // consume `&` and recover on the operand
            return self.parse_prefix_operand(min_bp);
        }

        // Prefix operators
        let mut lhs = if let Some(fragment) = self.take_expression_fragment().ok()? {
            fragment
        } else if self.peek_is_value_prefix("clone") {
            // Contextual `clone <operand>` duplication prefix. `clone` is not a
            // reserved word — it is also a method/free-fn name — so it only acts
            // as the prefix when it sits in operator position immediately
            // followed by an operand token (`peek_is_value_prefix`). Binds at
            // unary precedence so `clone a + b` is `(clone a) + b` and
            // `clone x.field` / `clone foo()` clone the whole postfix chain.
            self.advance_contextual_keyword(); // `clone`
            let operand = self.parse_prefix_operand(UNARY_BP)?;
            let end = self.last_token_end;
            (Expr::Clone(Box::new(operand)), start..end)
        } else if let Some(rbp) = self.peek().and_then(prefix_bp) {
            let (op_tok, _) = self.advance()?;
            match op_tok {
                Token::Bang => {
                    let operand = self.parse_prefix_operand(rbp)?;
                    let end = self.last_token_end;
                    (
                        Expr::Unary {
                            op: UnaryOp::Not,
                            operand: Box::new(operand),
                        },
                        start..end,
                    )
                }
                Token::Minus => {
                    // `-<literal>` stays a unary expression: the `i128` literal
                    // carrier represents every magnitude the checker can admit,
                    // so there is nothing the parser must fold early. HIR folds
                    // it once the checker has picked a concrete width.
                    let operand = self.parse_prefix_operand(rbp)?;
                    let end = self.last_token_end;
                    (
                        Expr::Unary {
                            op: UnaryOp::Negate,
                            operand: Box::new(operand),
                        },
                        start..end,
                    )
                }
                Token::Tilde => {
                    let operand = self.parse_prefix_operand(rbp)?;
                    let end = self.last_token_end;
                    (
                        Expr::Unary {
                            op: UnaryOp::BitNot,
                            operand: Box::new(operand),
                        },
                        start..end,
                    )
                }
                Token::Await => {
                    let operand = self.parse_prefix_operand(rbp)?;
                    let end = operand.1.end;
                    (Expr::Await(Box::new(operand)), start..end)
                }
                Token::Star => {
                    // Raw pointer dereference (`*expr`).  The parser accepts
                    // it; the type checker rejects it with either
                    // `UnsafeOperationRequiresBlock` (outside unsafe) or
                    // `RawPointerOpNotLowered` (inside unsafe).
                    let operand = self.parse_prefix_operand(rbp)?;
                    let end = operand.1.end;
                    (
                        Expr::Unary {
                            op: UnaryOp::RawDeref,
                            operand: Box::new(operand),
                        },
                        start..end,
                    )
                }
                _ => unreachable!("prefix parser dispatches only recognized unary operators"),
            }
        } else {
            self.parse_primary()?
        };

        // The binding power of the binary chain this loop last built, with the
        // end of its span. A later operator at the same power extends the
        // chain; any other form that replaces `lhs` consumes tokens and moves
        // its end, so a parenthesized or postfixed operand starts a new chain.
        let mut open_chain: Option<(u8, usize)> = None;

        // Infix + postfix
        loop {
            // A block-like statement ends at its `}`; only a `handle` clause
            // still attaches to it.
            if statement_block && !matches!(self.peek(), Some(Token::Identifier("handle"))) {
                break;
            }
            // Parenthesized and negative patterns can also begin the next arm
            // after a block body. Stop only when the candidate is followed by
            // the arm arrow, so ordinary calls and subtraction still parse as
            // continuations of the block expression.
            if block_arm_body
                && Self::is_block_expr(&lhs.0)
                && self.match_arm_pattern_followed_by_arrow()
            {
                break;
            }
            if self.record_init_suffix_allowed(&lhs.0) {
                lhs = self.parse_record_init_postfix(lhs)?;
                lhs.1.start = start;
                continue;
            }

            // Try postfix first (highest precedence)
            match self.peek() {
                Some(Token::Dot) => {
                    lhs = self.parse_dot_postfix(lhs)?;
                    lhs.1.start = start;
                    continue;
                }
                Some(Token::LeftParen) => {
                    lhs = self.parse_call_postfix(lhs)?;
                    lhs.1.start = start;
                    continue;
                }
                Some(Token::LeftBracket) => {
                    lhs = self.parse_index_postfix(lhs)?;
                    lhs.1.start = start;
                    continue;
                }
                Some(Token::Question) => {
                    if min_bp > UNARY_BP {
                        break;
                    }
                    self.advance();
                    let end = self.last_token_end;
                    lhs = (Expr::PostfixTry(Chain::new(lhs)), start..end);
                    continue;
                }
                Some(Token::QuestionDot) => {
                    lhs = self.parse_optional_chain(lhs)?;
                    lhs.1.start = start;
                    continue;
                }
                Some(Token::As) => {
                    // `as` binds looser than a prefix operator and tighter
                    // than any binary operator (§12.2).
                    if min_bp > CAST_BP {
                        break;
                    }
                    self.advance();
                    let ty = self.parse_type()?;
                    let end = ty.1.end;
                    lhs = (
                        Expr::Cast {
                            expr: Chain::new(lhs),
                            ty,
                        },
                        start..end,
                    );
                    continue;
                }
                _ => {}
            }

            // Preserve the established bare-function generic call grammar for
            // type arguments outside the bounded dotted-suffix lookahead, such
            // as a unit type. This path commits only after the full type list
            // parses and is immediately followed by a call.
            if self.peek() == Some(&Token::Less) && matches!(lhs.0, Expr::Ident(_)) {
                let saved = self.save_pos();
                self.advance();
                if let Some(type_args) = self.parse_type_args() {
                    if self.peek() == Some(&Token::LeftParen) {
                        self.advance();
                        let args = self.parse_call_args()?;
                        let end = self.last_token_end;
                        lhs = (
                            Expr::Call {
                                function: Chain::new(lhs),
                                type_args: Some(type_args),
                                args,
                                is_tail_call: false,
                            },
                            start..end,
                        );
                        continue;
                    }
                }
                self.restore_pos(saved);
            }

            // Generic application binds to the immediately preceding segment.
            // The bounded scan above is the commitment point; do not restore
            // parser state if the subsequent type parse reports an error.
            if self.generic_apply_suffix_commits() {
                lhs = self.parse_generic_apply_postfix(lhs)?;
                lhs.1.start = start;
                continue;
            }

            // Detect removed `=~` and `!~` regex operators.  The lexer never
            // produced `EqTilde`/`BangTilde` tokens, so the character sequences
            // tokenize as adjacent `=`+`~` or `!`+`~`.  Neither `=` nor `!` has
            // infix binding power, so the loop would break and leave a confusing
            // "expected `;`" error — check here before the infix break.
            {
                let next = self.peek();
                let is_eq_tilde = next == Some(&Token::Equal)
                    && self.peek_at(self.pos + 1) == Some(&Token::Tilde)
                    && {
                        let eq_end = self.peek_span().end;
                        self.tokens
                            .get(self.pos + 1)
                            .is_some_and(|(_, s)| s.start == eq_end)
                    };
                let is_bang_tilde = next == Some(&Token::Bang)
                    && self.peek_at(self.pos + 1) == Some(&Token::Tilde)
                    && {
                        let bang_end = self.peek_span().end;
                        self.tokens
                            .get(self.pos + 1)
                            .is_some_and(|(_, s)| s.start == bang_end)
                    };
                if is_eq_tilde || is_bang_tilde {
                    let op_str = if is_eq_tilde { "=~" } else { "!~" };
                    let op_start = self.peek_span().start;
                    self.advance(); // consume `=` or `!`
                    let op_end = self.peek_span().end;
                    self.advance(); // consume `~`
                    let op_span = op_start..op_end;
                    self.error_at_with_hint(
                        format!(
                            "E_REGEX_OP_REMOVED: Hew has no `{op_str}` operator"
                        ),
                        op_span.clone(),
                        "match on the text, as in `match text { re\"...\" => ..., _ => ... }`, or call `is_match` on a `std.text.regex` pattern",
                    );
                    // The pattern is one literal or name; a condition's `{`
                    // or the statement's `;` after it still belongs to the
                    // construct around the match.
                    if self.peek().is_some_and(token_begins_clone_operand) {
                        self.advance();
                    }
                    lhs = (Expr::Tuple(vec![]), op_span);
                    break;
                }
            }

            // Optional recovery binds below logical/range operators. Defaults
            // associate right: a ?? b ?? c means a ?? (b ?? c).
            // A run is read in a loop, each operand above `??`, and folded
            // from the right, so its length costs no parser recursion.
            if self.peek() == Some(&Token::QuestionQuestion) && min_bp <= 2 {
                let mut operands = vec![(start, lhs)];
                while self.eat(&Token::QuestionQuestion) {
                    let operand_start = self.peek_span().start;
                    operands.push((operand_start, self.parse_expr_bp(3)?));
                }
                let (_, mut right) = operands.pop().expect("a `??` run has a right operand");
                while let Some((left_start, left)) = operands.pop() {
                    let end = right.1.end;
                    right = (
                        Expr::Coalesce {
                            left: Chain::new(left),
                            right: Chain::new(right),
                        },
                        left_start..end,
                    );
                }
                lhs = right;
                continue;
            }
            // `handle` remains a contextual identifier: parameter and function
            // names keep their ordinary meaning outside this infix position.
            if matches!(self.peek(), Some(Token::Identifier("handle"))) && min_bp <= 1 {
                self.advance_contextual_keyword();
                let error_span = self.peek_span();
                let error = self.expect_ident()?;
                let error = (error.name != sym::UNDERSCORE).then_some(error);
                let body_start = self.peek_span().start;
                let body = self.parse_block()?;
                let end = self.last_token_end;
                lhs = (
                    Expr::Handle {
                        operand: Box::new(lhs),
                        error: (error, error_span),
                        body: Box::new((Expr::Block(body), body_start..end)),
                    },
                    start..end,
                );
                continue;
            }

            // Then try infix
            let Some((lbp, rbp)) = self.peek().and_then(infix_bp) else {
                break;
            };
            if lbp < min_bp {
                break;
            }

            // `&& let` joins the next operand of a pattern condition (§12.5),
            // which only `parse_condition` can read. Leave the `&&` for it.
            if self.peek() == Some(&Token::AmpAmp)
                && self.peek_at(self.pos + 1) == Some(&Token::Let)
            {
                break;
            }

            // The removed `<-` send operator lexes as adjacent `<` `-`. Report it
            // and skip to the statement boundary to avoid cascading errors.
            if self.peek() == Some(&Token::Less) {
                let less_end = self.peek_span().end;
                if self.peek_at(self.pos + 1) == Some(&Token::Minus) {
                    let minus_start = self
                        .tokens
                        .get(self.pos + 1)
                        .map_or(usize::MAX, |(_, s)| s.start);
                    if less_end == minus_start {
                        let op_span = self.peek_span().start..minus_start + 1;
                        self.advance(); // consume `<`
                        self.advance(); // consume `-`
                        self.error_at_with_hint(
                            "E_OPERATOR_REMOVED: Hew has no `<-` operator".to_string(),
                            op_span.clone(),
                            "send a message by calling its handler, as in `target.deposit(5)`",
                        );
                        // Skip tokens through the end of the statement to suppress
                        // cascading "unexpected token" diagnostics on the RHS.
                        while !matches!(
                            self.peek(),
                            Some(&Token::Semicolon | &Token::RightBrace) | None
                        ) {
                            self.advance();
                        }
                        // Consume the `;` now so that parse_block treats this as a
                        // fully consumed expression statement rather than seeing the
                        // semicolon as unexpected.
                        if self.peek() == Some(&Token::Semicolon) {
                            self.advance();
                        }
                        // Return a synthetic unit expression so the block parser
                        // completes the statement without entering the error-recovery path.
                        lhs = (Expr::Tuple(vec![]), op_span);
                        break;
                    }
                }
            }

            // `is` is a keyword token (not a symbol), handled as a special infix form.
            if self.peek() == Some(&Token::Is) {
                self.advance(); // consume `is`
                let rhs = self.parse_expr_bp(rbp)?;
                let end = self.last_token_end;
                lhs = (
                    Expr::Is {
                        lhs: Box::new(lhs),
                        rhs: Box::new(rhs),
                    },
                    start..end,
                );
                continue;
            }

            let (op_tok, _) = self.advance()?;
            let Some(op) = token_to_binop(&op_tok) else {
                self.error(format!("invalid binary operator token: {op_tok:?}"));
                return None;
            };
            if matches!(op, BinaryOp::Range | BinaryOp::RangeInclusive) && self.at_open_range_end()
            {
                if op == BinaryOp::RangeInclusive {
                    self.error("an inclusive range requires an end".to_string());
                    return None;
                }
                let end = self.last_token_end;
                lhs = (
                    Expr::Range {
                        start: Some(Box::new(lhs)),
                        end: None,
                        inclusive: false,
                    },
                    start..end,
                );
                continue;
            }
            if self.recover_missing_operand() {
                break;
            }
            let rhs = self.parse_expr_bp(rbp)?;
            let end = self.last_token_end;
            let step = BinaryStep {
                op,
                right: rhs,
                span: start..end,
            };
            let ranged = matches!(op, BinaryOp::Range | BinaryOp::RangeInclusive);
            match &mut lhs {
                (Expr::Binary { steps, .. }, span)
                    if !ranged && open_chain == Some((lbp, span.end)) =>
                {
                    steps.push(step);
                    span.end = end;
                }
                _ => {
                    lhs = (
                        Expr::Binary {
                            first: Box::new(lhs),
                            steps: vec![step],
                        },
                        start..end,
                    );
                }
            }
            open_chain = (!ranged).then_some((lbp, end));
        }

        Some(lhs)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "expression parser with many branches"
    )]
    pub(crate) fn parse_primary(&mut self) -> Option<Spanned<Expr>> {
        if let Some(fragment) = self.take_expression_fragment().ok()? {
            return Some(fragment);
        }
        let token_span = self.peek_span();
        let start = token_span.start;

        let Some(token) = self.peek() else {
            self.error_expected_expression();
            return None;
        };
        let expr = match token {
            Token::DotDot | Token::DotDotEqual => {
                let inclusive = self.peek() == Some(&Token::DotDotEqual);
                self.advance();
                let end = if self.at_open_range_end() {
                    if inclusive {
                        self.error("an inclusive range requires an end".to_string());
                        return None;
                    }
                    None
                } else {
                    Some(Box::new(self.parse_expr_bp(4)?))
                };
                Expr::Range {
                    start: None,
                    end,
                    inclusive,
                }
            }
            // `a...b`: a range operator ran on into a `.`. Refuse the
            // spelling and read the operand after it.
            Token::Dot if self.dot_extends_range_operator() => {
                let operator = self.tokens[self.pos - 1].1.clone();
                self.error_at_with_hint(
                    "`...` is not a range operator".to_string(),
                    operator.start..token_span.end,
                    "write `..=` for an inclusive range or `..` for an exclusive one",
                );
                self.advance();
                return self.parse_primary();
            }
            // The variant's name is still being typed. An empty one stands for
            // it, so the types around it are checked.
            Token::Dot if self.dot_awaits_variant() => {
                self.advance();
                self.error_at(
                    "expected a variant name after `.`".to_string(),
                    token_span.clone(),
                );
                self.unfinished_expr = Some(self.pos);
                Expr::ContextVariant(ContextVariantExpr {
                    name: Ident::new(""),
                    name_span: token_span.end..token_span.end,
                    record: None,
                })
            }
            Token::Dot if self.peek_at(self.pos + 1).is_some_and(Self::is_ident_token) => {
                self.advance();
                let name_start = self.peek_span().start;
                let name = self.expect_ident()?;
                Expr::ContextVariant(ContextVariantExpr {
                    name,
                    name_span: name_start..self.last_token_end,
                    record: None,
                })
            }
            Token::Less if self.qualified_assoc_path_commits() => {
                self.parse_qualified_assoc_primary()?
            }
            Token::Duration(s) => {
                if let Some(nanos) = parse_duration_literal(s) {
                    self.advance();
                    Expr::Literal(Literal::Duration(nanos))
                } else {
                    self.error_invalid_literal_with_hint(
                        "invalid duration literal".to_string(),
                        "use an explicit unit (ns, us, ms, s, m, h) and an exact whole number of nanoseconds in range, such as 0.25s or 100ms",
                    );
                    return None;
                }
            }
            Token::Integer(s) => {
                if let Ok((val, radix)) = parse_int_literal(s) {
                    self.advance();
                    Expr::Literal(Literal::Integer { value: val, radix })
                } else {
                    self.error_invalid_literal_with_hint(
                        invalid_int_literal_message(s),
                        "integer literals support decimal, 0x hex, 0o octal, and 0b binary",
                    );
                    return None;
                }
            }
            Token::Float(s) => {
                let val = self.float_literal_value(s, self.peek_span())?;
                self.advance();
                Expr::Literal(Literal::Float(val))
            }
            Token::StringLit(s) => {
                let value = decode_text(unquote_str(s), start + 1, &mut self.errors);
                self.advance();
                Expr::Literal(Literal::String(value))
            }
            Token::CharLit(s) => {
                let value = decode_char(s, start, &mut self.errors);
                self.advance();
                Expr::Literal(Literal::Char(value?))
            }
            Token::RawString(s) => {
                let s = unquote_str(s).to_string();
                self.advance();
                Expr::Literal(Literal::String(s))
            }
            Token::ByteStringLit(s) => {
                let body = s
                    .strip_prefix("b\"")
                    .and_then(|s| s.strip_suffix('"'))
                    .unwrap_or(s);
                let value = decode_bytes(body, start + 2, &mut self.errors);
                self.advance();
                Expr::ByteStringLiteral(value)
            }
            Token::InterpolatedString(s) => {
                let s = s.to_string();
                self.advance();
                let parts = self.parse_string_parts(&s, start);
                Expr::InterpolatedString(parts)
            }
            Token::RegexLiteral(s) => {
                // Normalize the token: strip delimiters and decode only the
                // delimiter escape `\"`. Regex backslashes are passed through
                // verbatim so `re"\s+"` reaches the engine as `\s+`.
                let pattern = normalize_regex_literal(s);
                self.advance();
                Expr::RegexLiteral(pattern)
            }
            Token::True => {
                self.advance();
                Expr::Literal(Literal::Bool(true))
            }
            Token::False => {
                self.advance();
                Expr::Literal(Literal::Bool(false))
            }
            Token::Label(label) => {
                let name = self.ident_at(label, &self.peek_span());
                self.advance();
                Expr::Ident(name)
            }
            Token::Identifier("capture")
                if self.peek_at(self.pos + 1) == Some(&Token::LeftParen)
                    && self.peek_at(self.pos + 2) == Some(&Token::Var) =>
            {
                self.parse_removed_private_capture_prefix()?;
                self.parse_pipe_lambda(false, start)?
            }
            Token::Identifier(name)
                if *name == "bytes" && self.peek_at(self.pos + 1) == Some(&Token::LeftBracket) =>
            {
                self.advance(); // consume "bytes"
                self.advance(); // consume "["

                let mut values: Vec<u8> = Vec::new();
                while self.peek() != Some(&Token::RightBracket) {
                    let elem_expr = self.parse_expr()?;
                    if let Expr::Literal(Literal::Integer { value, .. }) = &elem_expr.0 {
                        if *value < 0 || *value > 255 {
                            self.error_invalid_literal(format!(
                                "byte value {value} out of range (must be 0..255)"
                            ));
                            return None;
                        }
                        #[expect(
                            clippy::cast_possible_truncation,
                            clippy::cast_sign_loss,
                            reason = "Checked to be 0..=255 above"
                        )]
                        values.push(*value as u8);
                    } else {
                        self.error(
                            "byte array literal elements must be integer literals".to_string(),
                        );
                        return None;
                    }
                    if !self.eat(&Token::Comma) {
                        break;
                    }
                }
                self.expect(&Token::RightBracket)?;
                Expr::ByteArrayLiteral(values)
            }
            // `try { ... }` / `catch { ... }` — retired blocks. Both words are
            // ordinary identifiers now, so only the block form is redirected,
            // and not in condition position: there `if try { .. }` reads the
            // binding `try` and the `{` opens the then block.
            Token::Identifier("try" | "catch")
                if !self.no_struct_literal()
                    && self.peek_at(self.pos + 1) == Some(&Token::LeftBrace) =>
            {
                self.error_with_hint(
                    "Hew has no `try` or `catch`".to_string(),
                    "a call that can fail returns a `Result`: pass the failure on with `call()?`, or recover with `call() handle error { ... }` or `match`",
                );
                return None;
            }
            // `emit Event { field: value }` — a machine transition body's emit
            // statement. `emit` is contextual: only a following name makes it
            // one, so `let emit = 1;` and `emit(x)` stay ordinary identifiers.
            Token::Identifier("emit")
                if self.peek_at(self.pos + 1).is_some_and(Self::is_ident_token) =>
            {
                let head_start = self.peek_span().start;
                self.advance_contextual_keyword();
                let event_name = self.expect_ident()?;
                let mut field_labels = Vec::new();
                let fields = if self.peek() == Some(&Token::LeftBrace) {
                    let open = self.peek_span();
                    self.advance();
                    let mut fields = Vec::new();
                    while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                        let (field_name, field_label, field_val) = self.parse_field_init()?;
                        fields.push((field_name, field_val));
                        field_labels.push(field_label);
                        if !self.eat(&Token::Comma) {
                            break;
                        }
                    }
                    self.expect(&Token::RightBrace)?;
                    // A unit output is emitted by its name alone (§3.11.6:
                    // `FieldInitList` names at least one field).
                    if fields.is_empty() {
                        let head = self
                            .source_text(head_start..open.start)
                            .trim_end()
                            .to_string();
                        self.error_at_with_kind_and_hint(
                            "an empty field list is written without braces".to_string(),
                            open.start..self.last_token_end,
                            format!("write `{head}`"),
                            ParseDiagnosticKind::EmptyKeyBraces,
                        );
                    }
                    fields
                } else {
                    Vec::new()
                };
                Expr::MachineEmit {
                    event_name,
                    fields,
                    field_labels,
                }
            }
            Token::Identifier(name) => {
                if self.is_macro_call()
                    && !(crate::macro_syntax::is_builtin_macro(name)
                        && self.peek_at(self.pos + 1) == Some(&Token::Bang))
                {
                    let call = self.parse_macro_call()?;
                    if self.expander.is_some() {
                        return self.expand_macro_expression(&call);
                    }
                    let end = call.input.span().end;
                    return Some((Expr::MacroCall(Box::new(call)), start..end));
                }
                let name = self.ident_at(name, &self.peek_span());
                let name_span = self.peek_span();
                self.advance();
                // `_` names nothing: a wildcard parameter, pattern or `let`
                // takes a value without binding it. Only the discard
                // statement `_ = expr;` writes it where an expression starts.
                if name.name == sym::UNDERSCORE && self.peek() != Some(&Token::Equal) {
                    self.error_at_with_kind_and_hint(
                        "`_` discards a value and cannot be read".into(),
                        name_span.clone(),
                        "give the value a name to read it",
                        ParseDiagnosticKind::WildcardValue,
                    );
                }

                if self.peek() == Some(&Token::Bang) {
                    self.advance();
                    self.expect(&Token::LeftParen)?;
                    let suspended =
                        (name.name.as_str() == "stringify").then(|| self.expander.take());
                    let args = (|| {
                        let mut args = Vec::new();
                        while self.peek() != Some(&Token::RightParen) {
                            args.push(self.parse_expr()?);
                            if !self.eat(&Token::Comma) {
                                break;
                            }
                        }
                        self.expect(&Token::RightParen)?;
                        Some(args)
                    })();
                    if let Some(expander) = suspended {
                        self.expander = expander;
                    }
                    let args = args?;
                    return Some((
                        Expr::MacroInvocation { name, args },
                        start..self.last_token_end,
                    ));
                }

                // Check for struct initialization — including the explicit-type-arg form
                // `Name<T, ...> { field: expr, ... }`.  We need a speculative parse
                // because `<` is also a comparison operator: only commit when we see
                // a closing `>` **immediately** followed by `{`.
                let explicit_type_args: Option<Vec<Spanned<TypeExpr>>> =
                    if self.peek() == Some(&Token::Less) {
                        let saved_pos = self.save_pos();
                        self.advance(); // consume '<'
                        if let Some(type_args) = self.parse_type_args() {
                            // Accept only if `{` follows (this is a struct init, not a
                            // comparison expression like `if x < y { ... }`).
                            if self.peek() == Some(&Token::LeftBrace) {
                                Some(type_args)
                            } else {
                                self.restore_pos(saved_pos);
                                None
                            }
                        } else {
                            self.restore_pos(saved_pos);
                            None
                        }
                    } else {
                        None
                    };

                if explicit_type_args.is_some() || self.peek() == Some(&Token::LeftBrace) {
                    // In `if`/`while` condition or `match` scrutinee position a
                    // bare identifier followed by `{` opens the block, not a
                    // struct literal — so the probe is suppressed there. The
                    // restriction only applies to the bare-identifier form; the
                    // explicit-type-arg form (`Name<T> { ... }`) is already gated
                    // on `>{` and is unambiguous, so it is left intact.
                    let is_struct_init = explicit_type_args.is_some()
                        || (!self.no_struct_literal() && self.probe_struct_init_brace());

                    if is_struct_init {
                        self.advance(); // consume {
                                        // Inside the struct body the `{` is consumed, so any
                                        // nested bare-ident struct literal is unambiguous again.
                        let (fields, field_labels, base) =
                            self.with_struct_literals_allowed(Self::parse_struct_init_fields)?;
                        Expr::StructInit {
                            path: Path::single(name, name_span),
                            fields,
                            field_labels,
                            type_args: explicit_type_args,
                            base,
                        }
                    } else {
                        Expr::Ident(name)
                    }
                } else {
                    Expr::Ident(name)
                }
            }
            Token::Less => {
                // Speculative parse to detect old generic lambda: <T>(x: T) => expr.
                // Type-parameterized closures are not supported. Detect the form
                // and emit a typed diagnostic.
                let saved_pos = self.save_pos();
                self.advance(); // consume '<'

                let is_old_generic_lambda = if let Some(_type_params) = self.parse_type_params() {
                    if self.peek() == Some(&Token::LeftParen) {
                        self.advance(); // consume '('
                        if self.try_parse_lambda_params().is_some() {
                            if self.expect(&Token::RightParen).is_some() {
                                // Check for optional return type then `=>`
                                if self.eat(&Token::Arrow) {
                                    self.parse_type().is_some()
                                        && self.peek() == Some(&Token::FatArrow)
                                } else {
                                    self.peek() == Some(&Token::FatArrow)
                                }
                            } else {
                                false
                            }
                        } else {
                            false
                        }
                    } else {
                        false
                    }
                } else {
                    false
                };

                self.restore_pos(saved_pos);

                if is_old_generic_lambda {
                    // Consume through the form for error recovery, then emit typed error.
                    self.advance(); // consume '<'
                    self.parse_type_params();
                    self.expect(&Token::LeftParen);
                    self.try_parse_lambda_params();
                    self.expect(&Token::RightParen);
                    self.parse_opt_return_type();
                    if self.eat(&Token::FatArrow) {
                        self.parse_expr();
                    }
                    self.error_closure_pipe_syntax(
                        "E_CLOSURE_PIPE_SYNTAX: a closure has no type parameters".to_string(),
                        start..self.peek_span().start,
                        "write `|x: i64| x * 2`, or declare a generic `fn`",
                    );
                    return None;
                }
                self.error("unexpected '<' at start of expression".to_string());
                return None;
            }
            Token::LeftParen => {
                self.advance();
                let arrow_ends_expr =
                    self.struct_literal_rule.get() == StructLiteralRule::AllowedBeforeArrow;
                // Inside `(...)` the enclosing `{` is no longer the condition's
                // block, so a struct literal here is unambiguous — lift the
                // restriction for the parenthesised sub-expression (e.g.
                // `if (Foo { a: 1 }).b {…}`). Restored on arm exit.
                let _allow_struct = self.set_no_struct_literal(false);

                // Detect and reject old `(params) => body` parenthesized lambda syntax.
                // The current closure form is `|params| body`. Keep the detection here
                // so we can surface a typed diagnostic
                // rather than a cryptic parse error when `=>` is encountered later.
                let saved_pos = self.save_pos();
                let is_old_paren_lambda = if arrow_ends_expr {
                    false
                } else if self.try_parse_lambda_params().is_some() {
                    if self.expect(&Token::RightParen).is_some() {
                        // Check for optional return type annotation then `=>`
                        if self.eat(&Token::Arrow) {
                            self.parse_type().is_some() && self.peek() == Some(&Token::FatArrow)
                        } else {
                            self.peek() == Some(&Token::FatArrow)
                        }
                    } else {
                        false
                    }
                } else {
                    false
                };
                self.restore_pos(saved_pos);

                if is_old_paren_lambda {
                    // Consume through the entire form for error recovery continuity.
                    self.try_parse_lambda_params();
                    self.expect(&Token::RightParen);
                    self.parse_opt_return_type();
                    if self.eat(&Token::FatArrow) {
                        self.parse_expr();
                    }
                    self.error_closure_pipe_syntax(
                        "E_CLOSURE_PIPE_SYNTAX: a closure is written `|params| body`, not with `=>`"
                            .to_string(),
                        start..self.peek_span().start,
                        "write `|x: i64| x * 2`",
                    );
                    return None;
                } else if self.eat(&Token::RightParen) {
                    // Unit tuple
                    Expr::Tuple(Vec::new())
                } else {
                    // Parenthesized expression or tuple
                    let mut exprs = vec![self.parse_expr()?];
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
                        exprs.push(self.parse_expr()?);
                    }
                    self.expect(&Token::RightParen)?;

                    if exprs.len() == 1 {
                        self.refuse_one_element_tuple(trailing_comma, "value");
                        // Safe: len == 1 guarantees next() yields one element.
                        return Some(exprs.into_iter().next().unwrap());
                    }
                    Expr::Tuple(exprs)
                }
            }
            Token::LeftBracket => {
                self.advance();
                // Inside `[...]` the enclosing `{` is no longer the condition's
                // block, so struct literals in array elements are unambiguous.
                let _allow_struct = self.set_no_struct_literal(false);
                if self.eat(&Token::RightBracket) {
                    return Some((Expr::Array(Vec::new()), start..self.last_token_end));
                }

                let first = self.parse_array_element()?;
                if self.peek() == Some(&Token::Semicolon) {
                    let semicolon_span = self.peek_span();
                    self.advance();
                    let count = self.parse_expr()?;
                    self.expect(&Token::RightBracket)?;
                    let ArrayElement::Value(value) = first else {
                        self.error_at(
                            "a repeat literal `[value; count]` repeats one value; \
                             spread `..` splices a collection and has no repeat count"
                                .to_string(),
                            semicolon_span,
                        );
                        return Some((Expr::Array(Vec::new()), start..self.last_token_end));
                    };
                    return Some((
                        Expr::ArrayRepeat {
                            value: Box::new(value),
                            count: Box::new(count),
                        },
                        start..self.last_token_end,
                    ));
                }

                let mut elements = vec![first];
                while self.eat(&Token::Comma) {
                    if self.peek() == Some(&Token::RightBracket) {
                        break;
                    }
                    elements.push(self.parse_array_element()?);
                }

                self.expect(&Token::RightBracket)?;
                Expr::Array(elements)
            }
            Token::Pipe | Token::PipePipe => self.parse_pipe_lambda(false, start)?,
            Token::LeftBrace => {
                // `{"str": expr, ...}` is a map literal, anything else a block;
                // bare `{}` stays a block and the checker coerces it to an empty
                // HashMap where one is expected.
                //
                // A `{` reaching this arm opens a block (or map) even in
                // condition position, so a struct literal inside it is
                // unambiguous: lift `no_struct_literal` until the arm exits.
                let _allow_struct = self.set_no_struct_literal(false);
                if self.peek_opens_map_literal() {
                    self.advance(); // consume '{'
                    self.parse_map_literal_entries()?
                } else {
                    Expr::Block(self.parse_block()?)
                }
            }
            Token::If => {
                self.advance();
                let mut conditions = self.parse_condition()?;
                if conditions
                    .iter()
                    .any(|item| matches!(item, ConditionItem::Let { .. }))
                {
                    let body = self.parse_block()?;
                    let else_body = if self.eat(&Token::Else) {
                        Some(Box::new(self.parse_if_arm(true)?))
                    } else {
                        None
                    };
                    Expr::IfLet {
                        conditions,
                        body,
                        else_body,
                    }
                } else {
                    let ConditionItem::Expr(condition) = conditions.remove(0) else {
                        unreachable!("a condition with no `let` operand is one expression")
                    };
                    let condition = Box::new(condition);
                    let then_block = Box::new(self.parse_if_arm(false)?);
                    let else_block = if self.eat(&Token::Else) {
                        Some(Box::new(self.parse_if_arm(true)?))
                    } else {
                        None
                    };
                    Expr::If {
                        condition,
                        then_block,
                        else_block,
                    }
                }
            }
            Token::Match => {
                self.advance();
                let scrutinee = Box::new(self.parse_cond_expr()?);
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
                Expr::Match { scrutinee, arms }
            }
            // actor [move] |params| [-> Ret] { body }
            // Lambda actor literal (replaces `spawn (...) => ...`).
            Token::Actor => {
                self.advance();

                let is_move = self.eat(&Token::Move);
                if self.peek() == Some(&Token::Identifier("capture")) {
                    self.parse_removed_private_capture_prefix()?;
                }

                let params = if self.eat(&Token::PipePipe) {
                    Vec::new()
                } else {
                    if self.peek() != Some(&Token::Pipe) {
                        self.error_with_hint(
                            "E_SPAWN_LAMBDA_SYNTAX_REMOVED: expected `|` to begin actor parameter list"
                                .to_string(),
                            "use `actor |params| { body }` to declare a lambda actor".to_string(),
                        );
                        return None;
                    }
                    self.advance(); // consume `|`

                    // `| |` is an empty list, as it is for a closure.
                    let params = if self.peek() == Some(&Token::Pipe) {
                        Vec::new()
                    } else {
                        self.try_parse_lambda_params().unwrap_or_default()
                    };

                    self.expect(&Token::Pipe)?;
                    params
                };

                let return_type = self.parse_opt_return_type()?;

                // Lambda actor body must be a braced block; parse_block consumes the `{`.
                if self.peek() != Some(&Token::LeftBrace) {
                    self.error_with_hint(
                        "E_SPAWN_LAMBDA_SYNTAX_REMOVED: expected `{` to begin actor body"
                            .to_string(),
                        "use `actor |params| { body }` — the body must be a braced block"
                            .to_string(),
                    );
                    return None;
                }
                let body_block = self.parse_block()?;
                let body_end = self.last_token_end;
                let body = Box::new((Expr::Block(body_block), start..body_end));

                return Some((
                    Expr::SpawnLambdaActor {
                        is_move,
                        params,
                        return_type,
                        body,
                    },
                    start..self.last_token_end,
                ));
            }
            Token::Spawn => {
                self.advance();

                // Check whether the user wrote the legacy `spawn (params) => body` form.
                // The supported form is `actor |params| { body }`.
                // Consume an optional `move` keyword only to detect legacy syntax; it is not
                // used in the regular `spawn ActorName { ... }` form.
                let _is_move_legacy = self.eat(&Token::Move);

                if self.peek() == Some(&Token::LeftParen) {
                    let saved_pos = self.save_pos();
                    self.advance();
                    let is_legacy_lambda = self.try_parse_lambda_params().is_some() && {
                        self.expect(&Token::RightParen).is_some()
                            && (self.peek() == Some(&Token::FatArrow)
                                || self.peek() == Some(&Token::Arrow))
                    };
                    self.restore_pos(saved_pos);

                    if is_legacy_lambda {
                        // Consume through the entire legacy form so recovery can continue.
                        self.advance(); // (
                        self.try_parse_lambda_params();
                        self.expect(&Token::RightParen);
                        self.parse_opt_return_type();
                        if self.eat(&Token::FatArrow) {
                            self.parse_expr();
                        }
                        self.error_at_with_hint(
                            "E_SPAWN_LAMBDA_SYNTAX_REMOVED: a lambda actor is written `actor |params| { body }`"
                                .to_string(),
                            start..self.peek_span().start,
                            "write `actor |message: string| { println(message); }`",
                        );
                        return None;
                    }
                }

                // Regular spawn: `spawn Actor`, `spawn module.Actor { key: value }`
                // or `spawn Actor<T> { .. }` with explicit type arguments.
                let target = Box::new(self.parse_dotted_name()?);

                // Optional type-argument list `<T, U>` before the keys.
                // A bare `<` here is unambiguous: spawn does not admit
                // comparison in this position (the target is a name, not an
                // expression), so we eagerly parse the angle-bracket list.
                let type_args = if self.eat(&Token::Less) {
                    self.parse_type_args().unwrap_or_default()
                } else {
                    vec![]
                };

                let dotted = matches!(target.0, Expr::FieldAccess { .. });
                let keys_start = self.pos;
                let (args, arg_labels) = self.parse_construction_keys(
                    start,
                    ParseDiagnosticKind::LegacySpawnArgs,
                    dotted,
                )?;
                let empty_keys = dotted
                    && args.is_empty()
                    && self.pos > keys_start
                    && self.peek_at(keys_start) == Some(&Token::LeftBrace);

                Expr::Spawn {
                    target,
                    type_args,
                    args,
                    arg_labels,
                    empty_keys,
                }
            }
            Token::Move => {
                self.advance();
                if self.peek() == Some(&Token::Identifier("capture")) {
                    self.parse_removed_private_capture_prefix()?;
                    self.parse_pipe_lambda(true, start)?
                } else if matches!(self.peek(), Some(Token::Pipe | Token::PipePipe)) {
                    self.parse_pipe_lambda(true, start)?
                } else if self.peek() == Some(&Token::LeftParen) {
                    // Old `move (params) => body` form — detect and diagnose.
                    // Consume through the form for recovery, then emit a typed error.
                    let saved_pos = self.save_pos();
                    self.advance(); // consume '('
                    let is_old_paren_lambda = self.try_parse_lambda_params().is_some()
                        && self.expect(&Token::RightParen).is_some()
                        && (self.peek() == Some(&Token::FatArrow)
                            || self.peek() == Some(&Token::Arrow));
                    self.restore_pos(saved_pos);

                    if is_old_paren_lambda {
                        self.advance(); // consume '('
                        self.try_parse_lambda_params();
                        self.expect(&Token::RightParen);
                        self.parse_opt_return_type();
                        if self.eat(&Token::FatArrow) {
                            self.parse_expr();
                        }
                        self.error_closure_pipe_syntax(
                            "E_CLOSURE_PIPE_SYNTAX: a closure is written `move |params| body`, not with `=>`"
                                .to_string(),
                            start..self.peek_span().start,
                            "write `move |x: i64| x * 2`",
                        );
                        return None;
                    }
                    self.error_closure_pipe_syntax(
                        "E_CLOSURE_PIPE_SYNTAX: expected `|` after `move` to begin a closure"
                            .to_string(),
                        self.peek_span(),
                        "write `move |params| expr`",
                    );
                    return None;
                } else {
                    self.error_closure_pipe_syntax(
                        "E_CLOSURE_PIPE_SYNTAX: expected `|` after `move` to begin a closure"
                            .to_string(),
                        self.peek_span(),
                        "write `move |params| expr`",
                    );
                    return None;
                }
            }
            // gen { yield ...; } — lazy generator block expression.
            // Must be followed immediately by a braced block; `gen fn` (item-level
            // generator functions) is parsed separately and does not reach here.
            // Bare `gen` without a block emits a typed diagnostic.
            Token::Gen if self.peek_at(self.pos + 1) == Some(&Token::LeftBrace) => {
                self.advance(); // consume `gen`
                let body = self.parse_block()?;
                Expr::GenBlock { body }
            }
            Token::Gen => {
                self.advance(); // consume `gen`
                let found = match self.peek() {
                    Some(tok) => format!("`{tok}`"),
                    None => "end of file".to_string(),
                };
                self.error_with_hint(
                    format!("E_GEN_BLOCK_SYNTAX: `gen` must be followed by a block; found {found}"),
                    "write `gen { yield expr; }` to create a generator block".to_string(),
                );
                return None;
            }
            Token::Return => {
                self.advance();
                if self.eat_error_return_marker() {
                    let value = self.parse_expr()?;
                    let end = value.1.end;
                    return Some((Expr::ReturnError(Box::new(value)), start..end));
                }
                // `return [expr]` in expression position. Unlike `Stmt::Return`
                // there is NO trailing `;` here; the operand ends where the
                // surrounding expression ends. Stop on any token that cannot
                // begin an expression (`;` / `}` / `)` / `]` / `,`) or `else`
                // (so a `let Pat = e else { ... }` clause and an
                // `if cond { return } else { ... }` branch are not swallowed),
                // yielding `return` with no value. Mirrors the `Yield` shape.
                let value = if matches!(
                    self.peek(),
                    Some(
                        Token::Semicolon
                            | Token::RightBrace
                            | Token::RightParen
                            | Token::RightBracket
                            | Token::Comma
                            | Token::Else
                    ) | None
                ) {
                    None
                } else {
                    Some(Box::new(self.parse_expr()?))
                };
                Expr::Return(value)
            }
            Token::Break => {
                self.advance();
                // In expression position, wrap the break statement in a block.
                let label = self.parse_control_flow_label();
                self.refuse_break_operand(BreakValuePosition::Expression);
                let stmt_span = start..self.last_token_end;
                Expr::Block(Block {
                    stmts: vec![(Stmt::Break { label }, stmt_span)],
                    trailing_expr: None,
                })
            }
            Token::Continue => {
                self.advance();
                // `continue ['label]` in expression position — same desugar
                // rationale as `Token::Break` above.
                let label = self.parse_control_flow_label();
                let stmt_span = start..self.last_token_end;
                Expr::Block(Block {
                    stmts: vec![(Stmt::Continue { label }, stmt_span)],
                    trailing_expr: None,
                })
            }
            Token::With => self.parse_with_expression()?,
            Token::Scope => {
                self.advance();
                let duration = if matches!(self.peek(), Some(Token::Identifier(word)) if *word == "within")
                {
                    self.advance_contextual_keyword();
                    Some(Box::new(self.parse_cond_expr()?))
                } else {
                    None
                };
                let body = self.parse_block()?;
                match duration {
                    Some(duration) => Expr::ScopeDeadline { duration, body },
                    None => Expr::Scope { body },
                }
            }
            Token::Fork => {
                self.advance();
                if self.peek().is_some_and(Self::is_ident_token)
                    && self.peek_at(self.pos + 1) == Some(&Token::Equal)
                {
                    self.error_with_hint(
                        "a task is bound with `let`, not inside `fork`".to_string(),
                        "write `let name = fork call();`",
                    );
                    return None;
                }
                if self.peek() == Some(&Token::LeftBrace) {
                    Expr::ForkBlock {
                        body: self.parse_block()?,
                    }
                } else {
                    Expr::ForkChild {
                        expr: Box::new(self.parse_expr_bp(TASK_PREFIX_BP)?),
                    }
                }
            }
            Token::After if self.looks_like_scope_deadline() => {
                self.error_with_hint(
                    "deadline clauses have been replaced by a deadline on the scope".to_string(),
                    "use `scope within duration { ... }`",
                );
                return None;
            }
            Token::Unsafe => {
                self.advance();
                if self.peek() != Some(&Token::LeftBrace) {
                    self.error(
                        "expected `{` after `unsafe`; `unsafe` must be followed by a block"
                            .to_string(),
                    );
                    return None;
                }
                Expr::UnsafeBlock(Box::new(self.parse_block()?))
            }
            Token::Select => {
                self.advance();
                self.expect(&Token::LeftBrace)?;

                let mut arms = Vec::new();
                let mut timeout = None;
                while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
                    if self.peek() == Some(&Token::After)
                        || matches!(self.peek(), Some(Token::Identifier(s)) if *s == "after")
                    {
                        self.advance();
                        let duration = self.parse_expr()?;
                        self.expect(&Token::FatArrow)?;
                        let body_looks_like_block = self.arm_body_opens_block();
                        let body = if body_looks_like_block {
                            let _guard = self.set_block_arm_body();
                            self.parse_expr()?
                        } else {
                            self.parse_expr()?
                        };
                        self.expect_arm_separator(body_looks_like_block, body.1.start);
                        timeout = Some(Box::new(TimeoutClause {
                            duration: Box::new(duration),
                            body: Box::new(body),
                        }));
                        break;
                    }
                    if let super::patterns::ParsedSelectArm::Arm(arm) = self.parse_select_arm()? {
                        arms.push(*arm);
                    }
                }

                self.expect(&Token::RightBrace)?;

                Expr::Select { arms, timeout }
            }
            Token::Race => {
                self.error_at_with_kind_and_hint(
                    "`race` has been retired".into(),
                    self.peek_span(),
                    "use `select { value from call() => value, ... }` for first completion or `std.concurrency.first_ok` for first success",
                    ParseDiagnosticKind::RaceRemoved,
                );
                self.advance();
                // Recover through the whole operand list, including nested calls.
                let delimiter = match self.peek() {
                    Some(Token::LeftBracket) => crate::macro_syntax::Delimiter::Bracket,
                    Some(Token::LeftBrace) => crate::macro_syntax::Delimiter::Brace,
                    _ => return None,
                };
                self.parse_token_tree(delimiter)?;
                Expr::Tuple(Vec::new())
            }
            Token::Yield => {
                self.advance();
                let value = if matches!(self.peek(), Some(Token::Semicolon | Token::RightBrace)) {
                    None
                } else {
                    Some(Box::new(self.parse_expr()?))
                };
                Expr::Yield(value)
            }
            // Contextual keywords that can be used as identifiers in expressions
            tok if Self::contextual_keyword_name(tok).is_some() => {
                let name = Self::contextual_keyword_name(tok).unwrap();
                let ident = self.ident_at(name, &self.peek_span());
                self.advance();
                Expr::Ident(ident)
            }
            // `.5` is not a float literal: the point needs a digit before it.
            Token::Dot if self.leading_point_float().is_some() => {
                self.refuse_leading_point_float()?
            }
            Token::Fn if self.peek_at(self.pos + 1) == Some(&Token::LeftParen) => {
                self.refuse_fn_expression()
            }
            tok if tok
                .keyword_str()
                .is_some_and(|word| self.refused_names.contains(&word)) =>
            {
                let name = tok.keyword_str().unwrap_or_default();
                let ident = self.ident_at(name, &self.peek_span());
                self.advance();
                Expr::Ident(ident)
            }
            _ => {
                self.error_expected_expression();
                return None;
            }
        };

        // An identifier is one token even when comments separate it from a
        // generic application or call. Downstream diagnostics use this fact.
        let end = if matches!(expr, Expr::Ident(_)) {
            token_span.end
        } else {
            self.last_token_end
        };
        Some((expr, start..end))
    }

    /// Consume the retired annotation for recovery and offer its exact removal.
    /// Capture access is inferred from the checked body, never from syntax.
    fn parse_removed_private_capture_prefix(&mut self) -> Option<()> {
        let start = self.peek_span().start;
        self.expect(&Token::Identifier("capture"))?;
        self.expect(&Token::LeftParen)?;
        loop {
            self.expect(&Token::Var)?;
            self.expect_ident()?;
            if !self.eat(&Token::Comma) || self.peek() == Some(&Token::RightParen) {
                break;
            }
        }
        self.expect(&Token::RightParen)?;
        self.error_at_with_kind_and_hint(
            "E_CAPTURE_INFERRED: capture mutability is inferred from the body".to_string(),
            start..self.last_token_end,
            "remove `capture(var ...)`; writes update the closure's private snapshot",
            ParseDiagnosticKind::LegacyPrivateCapture,
        );
        Some(())
    }

    pub(crate) fn parse_pipe_lambda(&mut self, is_move: bool, start: usize) -> Option<Expr> {
        let (type_params, params) = if self.eat(&Token::PipePipe) {
            (None, Vec::new())
        } else {
            self.expect(&Token::Pipe)?;
            let type_params = self.parse_opt_type_params()?;
            let params = self.try_parse_pipe_lambda_params().or_else(|| {
                self.error_closure_pipe_syntax(
                    "E_CLOSURE_PIPE_SYNTAX: malformed closure parameter list".to_string(),
                    start..self.peek_span().start,
                    "write parameters as `|name|` or `|name: Type|`",
                );
                None
            })?;
            self.expect(&Token::Pipe).or_else(|| {
                self.error_closure_pipe_syntax(
                    "E_CLOSURE_PIPE_SYNTAX: expected `|` to close closure parameters".to_string(),
                    start..self.peek_span().start,
                    "write `|params| expr`",
                );
                None
            })?;
            (type_params, params)
        };

        let return_type = self.parse_opt_return_type()?;
        let body = if return_type.is_some() {
            if self.peek() != Some(&Token::LeftBrace) {
                self.error_closure_pipe_syntax(
                    "E_CLOSURE_PIPE_SYNTAX: typed pipe closures require a braced body".to_string(),
                    self.peek_span(),
                    "write `|params| -> Type { expr }`",
                );
                return None;
            }
            let body_start = self.peek_span().start;
            let body_block = self.parse_block()?;
            let body_end = self.last_token_end;
            Box::new((Expr::Block(body_block), body_start..body_end))
        } else {
            if matches!(
                self.peek(),
                Some(Token::Semicolon | Token::RightBrace) | None
            ) {
                self.error_closure_pipe_syntax(
                    "E_CLOSURE_PIPE_SYNTAX: closure body is required".to_string(),
                    self.peek_span(),
                    "write `|| expr` or `|| { ... }`",
                );
                return None;
            }
            Box::new(self.parse_expr()?)
        };

        Some(Expr::Lambda {
            is_move,
            type_params,
            params,
            return_type,
            body,
        })
    }

    /// Parse map literal entries after the opening `{` has already been consumed.
    /// Expects at least one `key: value` pair, followed by optional comma-separated pairs.
    pub(crate) fn parse_map_literal_entries(&mut self) -> Option<Expr> {
        let mut entries = Vec::new();
        loop {
            let key = self.parse_expr()?;
            self.expect(&Token::Colon)?;
            let value = self.parse_expr()?;
            entries.push((key, value));

            if self.peek() == Some(&Token::Semicolon) {
                let span = self.peek_span();
                self.error_at_with_kind_and_hint(
                    "list items are separated by `,`, not `;`".to_string(),
                    span,
                    "replace `;` with `,`",
                    ParseDiagnosticKind::ListSeparator,
                );
                self.advance();
            } else if !self.eat(&Token::Comma) {
                break;
            }
            if self.peek() == Some(&Token::RightBrace) {
                break; // trailing comma
            }
        }
        self.expect(&Token::RightBrace)?;
        Some(Expr::MapLiteral { entries })
    }

    pub(crate) fn try_parse_pipe_lambda_params(&mut self) -> Option<Vec<LambdaParam>> {
        let mut params = Vec::new();

        while !self.at_end() && self.peek() != Some(&Token::Pipe) {
            let ownership = if self.peek_is_consume_param_modifier() {
                self.advance_contextual_keyword();
                Some(ParameterOwnership::Consume)
            } else {
                None
            };
            let name_span = self.peek_span();
            let name = self.expect_ident()?;

            let ty = if self.eat(&Token::Colon) {
                Some(self.parse_type()?)
            } else {
                None
            };

            params.push(LambdaParam {
                name,
                ownership,
                ty,
                name_span,
            });

            if !self.eat(&Token::Comma) {
                break;
            }
        }

        Some(params)
    }

    pub(crate) fn try_parse_lambda_params(&mut self) -> Option<Vec<LambdaParam>> {
        let mut params = Vec::new();

        while !self.at_end() && self.peek() != Some(&Token::RightParen) {
            let ownership = if self.peek_is_consume_param_modifier() {
                self.advance_contextual_keyword();
                Some(ParameterOwnership::Consume)
            } else {
                None
            };
            let name_span = self.peek_span();
            let name = self.expect_ident()?;

            let ty = if self.eat(&Token::Colon) {
                Some(self.parse_type()?)
            } else {
                None
            };

            params.push(LambdaParam {
                name,
                ownership,
                ty,
                name_span,
            });

            if !self.eat(&Token::Comma) {
                break;
            }
        }

        Some(params)
    }

    /// `receiver?.body`, where a run `a?.b?.c` nests to the right as
    /// `a?.(b?.c)`. The links are read in a loop and folded from the right,
    /// so a run's length costs no parser recursion.
    fn parse_optional_chain(&mut self, receiver: Spanned<Expr>) -> Option<Spanned<Expr>> {
        let mut links = vec![receiver];
        loop {
            if matches!(
                self.peek_at(self.pos + 1),
                Some(Token::LeftBracket | Token::LeftParen)
            ) {
                self.error(
                    "optional chains require a named member; use `?.get(index)` instead of `?.[index]`"
                        .to_string(),
                );
                return None;
            }
            let placeholder = (
                Expr::ChainValue,
                self.peek_span().start..self.peek_span().start + 1,
            );
            let mut body = self.parse_dot_postfix(placeholder)?;
            loop {
                body = match self.peek() {
                    Some(Token::Dot) => self.parse_dot_postfix(body)?,
                    Some(Token::LeftParen) => self.parse_call_postfix(body)?,
                    Some(Token::LeftBracket) => self.parse_index_postfix(body)?,
                    _ => break,
                };
            }
            links.push(body);
            if self.peek() != Some(&Token::QuestionDot) {
                break;
            }
        }
        let mut body = links.pop().expect("an optional chain has a body");
        while let Some(receiver) = links.pop() {
            let span = receiver.1.start..body.1.end;
            body = (
                Expr::OptionalChain {
                    receiver: Chain::new(receiver),
                    body: Chain::new(body),
                },
                span,
            );
        }
        Some(body)
    }

    /// Refuse a tuple index spelled other than as plain decimal: `t.00`,
    /// `t.0x1` and `t.1_0` would otherwise name a position by another number.
    fn check_tuple_index(&mut self, text: &str, span: &Span) {
        if !hew_lexer::is_tuple_index(text) {
            self.error_at_with_kind_and_hint(
                format!("`{text}` is not a tuple index"),
                span.clone(),
                "write the position as plain decimal digits with no leading zero, such as `0` or `12`",
                ParseDiagnosticKind::InvalidLiteral,
            );
        }
    }

    /// The digits and span of `.5` or `.5e3` written as a number: a `.`
    /// directly followed by a decimal integer, or by one the lexer refused
    /// for its exponent.
    fn leading_point_float(&self) -> Option<(String, Span)> {
        let (Token::Dot, dot) = self.tokens.get(self.pos)? else {
            return None;
        };
        let (token, number) = self.tokens.get(self.pos + 1)?;
        let written = match token {
            Token::Integer(digits) => *digits,
            // The lexer's stand-in for `5e3`, refused for its exponent.
            Token::Float(_) => self.source_text(number.clone()),
            _ => return None,
        };
        (dot.end == number.start && is_decimal_with_exponent(written))
            .then(|| (written.to_string(), dot.start..number.end))
    }

    /// Whether the `.` at the cursor directly follows a `..`, as in `1...5`.
    fn dot_extends_range_operator(&self) -> bool {
        let Some((Token::Dot, dot)) = self.tokens.get(self.pos) else {
            return false;
        };
        self.pos
            .checked_sub(1)
            .and_then(|i| self.tokens.get(i))
            .is_some_and(|(token, operator)| *token == Token::DotDot && operator.end == dot.start)
    }

    /// Whether the token after `..` leaves the range without an end.
    fn at_open_range_end(&self) -> bool {
        matches!(
            self.peek(),
            Some(Token::RightParen | Token::RightBracket | Token::RightBrace | Token::Comma)
        )
    }

    /// Refuse `.5` or `.5e3` at the start of an operand with one diagnostic
    /// that gives the literal, replacing the lexer's exponent refusal.
    fn refuse_leading_point_float(&mut self) -> Option<Expr> {
        let (written, span) = self.leading_point_float()?;
        self.advance();
        let number = self.peek_span();
        self.advance();
        self.errors.retain(|error| error.span != number);
        self.push_error(ParseError {
            fixes: Vec::new(),
            message: format!(
                "`.{written}` is not a number; a float literal needs a digit before its point"
            ),
            span,
            hint: Some(format!("write `0.{written}`")),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::InvalidLiteral,
        });
        Some(Expr::Literal(Literal::Float(0.0)))
    }

    /// `5.` and `5.e3` are not float literals: the point needs a digit after
    /// it. Reports the refusal when the consumed `dot` directly follows a
    /// decimal integer and no field, method or tuple index follows it.
    fn refuse_trailing_point_float(&mut self, lhs: &Spanned<Expr>, dot: &Span) -> bool {
        let Expr::Literal(Literal::Integer {
            radix: IntRadix::Decimal,
            ..
        }) = &lhs.0
        else {
            return false;
        };
        if lhs.1.end != dot.start
            || matches!(self.peek(), Some(Token::Integer(_) | Token::Float(_)))
        {
            return false;
        }
        let exponent_end = self.trailing_point_exponent(dot.end);
        if exponent_end.is_none() && self.peek().is_some_and(Self::is_ident_token) {
            return false;
        }
        let end = exponent_end.unwrap_or(dot.end);
        while self.peek_span().start < end && !self.at_end() {
            self.advance();
        }
        let written = self.source_text(lhs.1.clone());
        let exponent = self.source_text(dot.end..end);
        self.push_error(ParseError {
            fixes: Vec::new(),
            message: format!(
                "`{written}.{exponent}` is not a number; a float literal needs a digit after its point"
            ),
            span: lhs.1.start..end,
            hint: Some(format!("write `{written}.0{exponent}`")),
            severity: Severity::Error,
            kind: ParseDiagnosticKind::InvalidLiteral,
        });
        true
    }

    /// Where an exponent written straight after `5.` ends: `e3`, or `e` then
    /// a sign and digits, all touching. A call such as `5.e3()` is a method.
    fn trailing_point_exponent(&self, after_dot: usize) -> Option<usize> {
        let (Token::Identifier(name), span) = self.tokens.get(self.pos)? else {
            return None;
        };
        if span.start != after_dot {
            return None;
        }
        let mut end = span.end;
        let mut next = self.pos + 1;
        if matches!(*name, "e" | "E") {
            let (Token::Plus | Token::Minus, sign) = self.tokens.get(next)? else {
                return None;
            };
            let (Token::Integer(digits), number) = self.tokens.get(next + 1)? else {
                return None;
            };
            if sign.start != end
                || number.start != sign.end
                || !digits.bytes().all(|b| b.is_ascii_digit())
            {
                return None;
            }
            end = number.end;
            next += 2;
        } else if !is_decimal_with_exponent(&format!("0{name}")) {
            return None;
        }
        let call =
            matches!(self.tokens.get(next), Some((Token::LeftParen, paren)) if paren.start == end);
        (!call).then_some(end)
    }

    #[allow(
        clippy::too_many_lines,
        reason = "single dispatch over all postfix-dot syntactic forms; splitting fragments shared start/cursor state"
    )]
    pub(crate) fn parse_dot_postfix(&mut self, lhs: Spanned<Expr>) -> Option<Spanned<Expr>> {
        let start = lhs.1.start;
        let dot = self.peek_span();
        self.advance(); // consume .

        if self.refuse_trailing_point_float(&lhs, &dot) {
            return Some((Expr::Literal(Literal::Float(0.0)), lhs.1.start..dot.end));
        }

        // Handle tuple index: t.0, t.1, etc.
        if let Some(&Token::Integer(n)) = self.peek() {
            let span = self.peek_span();
            self.check_tuple_index(n, &span);
            let field = (self.ident_at(n, &span), span);
            self.advance();
            let end = self.last_token_end;
            return Some((
                Expr::FieldAccess {
                    object: Chain::new(lhs),
                    field,
                },
                start..end,
            ));
        }

        // `t.0.1` lexes its indexes as the one float `0.1`: two tuple indexes.
        if let Some((first, second)) = self.peek().and_then(|token| match token {
            Token::Float(text) => hew_lexer::tuple_index_pair(text),
            _ => None,
        }) {
            let span = self.peek_span();
            let first_span = span.start..span.start + first.len();
            let second_span = span.end - second.len()..span.end;
            self.check_tuple_index(first, &first_span);
            self.check_tuple_index(second, &second_span);
            let inner = (
                Expr::FieldAccess {
                    object: Chain::new(lhs),
                    field: (self.ident_at(first, &first_span), first_span.clone()),
                },
                start..first_span.end,
            );
            let field = (self.ident_at(second, &second_span), second_span);
            self.advance();
            return Some((
                Expr::FieldAccess {
                    object: Chain::new(inner),
                    field,
                },
                start..span.end,
            ));
        }

        // `value.` with nothing after it is how a member is typed. The receiver
        // stands, so an editor can offer its members.
        let after_dot = self.peek_span();
        if self.peek_fragment().is_none()
            && self.peek_ends_member_access()
            && (self.on_a_later_line(dot.end, after_dot.start)
                || self
                    .peek()
                    .is_none_or(|token| token.keyword_str().is_none()))
        {
            self.error_at("expected a field or method name after `.`".to_string(), dot);
            self.unfinished_expr = Some(self.pos);
            return Some(lhs);
        }

        let method = self.expect_ident_spanned()?;

        // Pure-dot nominal record/record-variant path: `wire.Message.Data { ... }`.
        if self.peek() == Some(&Token::LeftBrace)
            && !self.no_struct_literal()
            && self.probe_struct_init_brace()
        {
            if let Some(mut path) = Path::from_chain(&lhs) {
                path.segments.push(method);
                self.advance();
                let (fields, field_labels, base) =
                    self.with_struct_literals_allowed(Self::parse_struct_init_fields)?;
                let end = self.last_token_end;
                return Some((
                    Expr::StructInit {
                        path,
                        fields,
                        field_labels,
                        type_args: None,
                        base,
                    },
                    start..end,
                ));
            }
        }

        if self.peek() == Some(&Token::LeftParen) {
            self.advance();
            let args = self.parse_call_args()?;
            let end = self.last_token_end;

            Some((
                Expr::MethodCall {
                    receiver: Chain::new(lhs),
                    method,
                    args,
                },
                start..end,
            ))
        } else {
            let end = method.1.end;
            Some((
                Expr::FieldAccess {
                    object: Chain::new(lhs),
                    field: method,
                },
                start..end,
            ))
        }
    }

    /// One item of a bracket literal: `..operand` splices, anything else is a
    /// single element. `..` cannot start an expression, so no range spelling is
    /// shadowed here.
    fn parse_array_element(&mut self) -> Option<ArrayElement> {
        if self.peek() == Some(&Token::DotDot) {
            self.advance();
            let operand = self.parse_expr()?;
            return Some(ArrayElement::Spread(operand));
        }
        Some(ArrayElement::Value(self.parse_expr()?))
    }

    /// The keys of a `spawn` or supervisor child: `{ key: value, key }`, or
    /// nothing. Braces open a key list exactly where they would open a record
    /// literal, so `for x in spawn Gen { n }` reads `{ n }` as the loop body.
    /// `head_start` is where the construct begins, for the fix-it text.
    pub(crate) fn parse_construction_keys(
        &mut self,
        head_start: usize,
        legacy: ParseDiagnosticKind,
        allow_empty: bool,
    ) -> Option<ConstructionKeys> {
        if self.peek() == Some(&Token::LeftParen) {
            return self.parse_legacy_paren_keys(head_start, legacy);
        }
        if self.peek() != Some(&Token::LeftBrace) {
            return Some((Vec::new(), Vec::new()));
        }
        // In `match spawn s.jobs { ... } { ... }`, explicit keys cannot
        // begin an arm. Empty and single shorthand keys also need the
        // following block (or postfix dot) to disambiguate them.
        let keys = if allow_empty && !self.struct_literal_rule.get().allows_every_form() {
            let after = match self.peek_at(self.pos + 1) {
                Some(Token::RightBrace) => Some(self.pos + 2),
                Some(token)
                    if Self::is_ident_token(token)
                        && self.peek_at(self.pos + 2) == Some(&Token::RightBrace) =>
                {
                    Some(self.pos + 3)
                }
                _ => None,
            };
            if let Some(after) = after {
                matches!(self.peek_at(after), Some(Token::LeftBrace | Token::Dot))
            } else {
                self.probe_struct_init_brace()
            }
        } else {
            !self.no_struct_literal() && self.probe_struct_init_brace()
        };
        if !keys {
            return Some((Vec::new(), Vec::new()));
        }
        let open = self.peek_span();
        self.advance();
        let (fields, labels, base) =
            self.with_struct_literals_allowed(Self::parse_struct_init_fields)?;
        if let Some(base) = base {
            self.error_at_with_kind_and_hint(
                "an actor has no value to spread from: `..base` is refused here".to_string(),
                base.1.clone(),
                "remove `..base` and write each key",
                ParseDiagnosticKind::SpawnBase,
            );
        } else if fields.is_empty() && !allow_empty {
            let head = self
                .source_text(head_start..open.start)
                .trim_end()
                .to_string();
            self.error_at_with_kind_and_hint(
                "an empty key list is written without braces".to_string(),
                open.start..self.last_token_end,
                format!("write `{head}`"),
                ParseDiagnosticKind::EmptyKeyBraces,
            );
        }
        Some((fields, labels))
    }

    /// The retired parenthesised key list, `spawn A { k: v, x }`. It recovers to
    /// the same keys the brace form carries, so later checks see them.
    fn parse_legacy_paren_keys(
        &mut self,
        head_start: usize,
        kind: ParseDiagnosticKind,
    ) -> Option<ConstructionKeys> {
        let open = self.peek_span();
        self.advance();
        let _allow_struct = self.set_no_struct_literal(false);
        let mut args = Vec::new();
        let mut labels = Vec::new();
        while !self.at_end() && self.peek() != Some(&Token::RightParen) {
            let (name, label, value) = self.parse_field_init()?;
            args.push((name, value));
            labels.push(label);
            if !self.eat(&Token::Comma) {
                break;
            }
        }
        let close = self.peek_span();
        self.expect(&Token::RightParen)?;
        let head = self
            .source_text(head_start..open.start)
            .trim_end()
            .to_string();
        let inner = self
            .source_text(open.end..close.start)
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ");
        let inner = inner.trim_end_matches(',');
        let fix = if inner.is_empty() {
            head
        } else {
            format!("{head} {{ {inner} }}")
        };
        self.error_at_with_kind_and_hint(
            "keys are written in braces; parentheses hold positional arguments".to_string(),
            open.start..close.end,
            format!("write `{fix}`"),
            kind,
        );
        Some((args, labels))
    }

    /// Parse one named field initializer: `name: expr`, or the shorthand
    /// `name`, which stands for `name: name`.
    ///
    /// The shorthand desugars here, so every later stage sees the explicit
    /// form; the returned label records the spelling.
    pub(crate) fn parse_field_init(&mut self) -> Option<(Ident, FieldLabel, Spanned<Expr>)> {
        let (field_name, span) = self.expect_ident_spanned()?;
        if self.eat(&Token::Colon) {
            let value = self.parse_expr()?;
            return Some((field_name, FieldLabel::explicit(span), value));
        }
        let label = FieldLabel {
            span: span.clone(),
            shorthand: true,
        };
        Some((field_name, label, (Expr::Ident(field_name), span)))
    }

    pub(crate) fn parse_struct_init_fields(&mut self) -> Option<StructInitFields> {
        let mut fields = Vec::new();
        let mut field_labels = Vec::new();
        let mut base: Option<Box<Spanned<Expr>>> = None;
        while !self.at_end() && self.peek() != Some(&Token::RightBrace) {
            if self.peek() == Some(&Token::DotDot) {
                let spread_span = self.peek_span();
                self.advance(); // consume `..`
                let base_expr = self.parse_expr()?;
                if base.is_some() {
                    self.error_at_with_kind_and_hint(
                        "a record literal takes one `..base`; the base supplies every field \
                         the literal does not name"
                            .to_string(),
                        spread_span.start..base_expr.1.end,
                        "name the fields you want from the second value",
                        ParseDiagnosticKind::DuplicateRecordBase,
                    );
                } else {
                    base = Some(Box::new(base_expr));
                }
                if !self.eat(&Token::Comma) {
                    break;
                }
                continue;
            }
            let (field_name, field_label, value) = self.parse_field_init()?;
            fields.push((field_name, value));
            field_labels.push(field_label);

            if self.peek() == Some(&Token::Semicolon) {
                let span = self.peek_span();
                self.error_at_with_kind_and_hint(
                    "list items are separated by `,`, not `;`".to_string(),
                    span,
                    "replace `;` with `,`",
                    ParseDiagnosticKind::ListSeparator,
                );
                self.advance();
            } else if !self.eat(&Token::Comma) {
                break;
            }
        }
        self.expect(&Token::RightBrace)?;
        Some((fields, field_labels, base))
    }

    /// Parse call arguments (positional, then named `name: expr`) and their
    /// closing `)`. A list left open where its
    /// statement or block ends is reported once and keeps its arguments, so
    /// an unfinished call leaves the declarations around it in the tree.
    pub(crate) fn parse_call_args(&mut self) -> Option<Vec<CallArg>> {
        // Call arguments sit inside `(...)`, so a struct literal here is
        // unambiguous even in condition position (`if f(Foo { a: 1 }) {…}`).
        let _allow_struct = self.set_no_struct_literal(false);
        let mut args = Vec::new();
        let mut seen_named = false;

        while self.peek() != Some(&Token::RightParen) && !self.peek_ends_statement() {
            // Check for named arg: identifier followed by colon.
            // We peek at the current token AND the next one to distinguish
            // `name: expr` from a plain expression that starts with an identifier.
            let is_named_arg = self.peek().is_some_and(|t| Self::is_ident_token(t))
                && self.peek_at(self.pos + 1) == Some(&Token::Colon);

            if is_named_arg {
                let name = self.expect_ident_spanned()?;
                self.advance(); // consume ':'
                if self.peek_ends_statement() {
                    break;
                }
                let Some(value) = self.parse_expr() else {
                    break;
                };
                args.push(CallArg::Named { name, value });
                seen_named = true;
                if !self.eat(&Token::Comma) {
                    break;
                }
                continue;
            }

            // Positional argument
            if seen_named {
                self.error("positional arguments must come before named arguments".to_string());
                if self.parse_expr().is_none() {
                    break;
                }
                if !self.eat(&Token::Comma) {
                    break;
                }
                continue;
            }
            match self.parse_expr() {
                Some(expr) => args.push(CallArg::Positional(expr)),
                None => break,
            }
            if !self.eat(&Token::Comma) {
                break;
            }
        }

        if self.expect(&Token::RightParen).is_none() {
            if !self.peek_ends_statement() {
                return None;
            }
            self.unfinished_expr = Some(self.pos);
        }
        Some(args)
    }

    fn error_expected_expression(&mut self) {
        match self.peek().map(|token| format!("{token}")) {
            Some(found) => self.error_missing_expression(found),
            None => self.error_unexpected_eof("expression"),
        }
    }

    /// Whether the current `.` starts a variant that has no name yet.
    fn dot_awaits_variant(&self) -> bool {
        self.peek() == Some(&Token::Dot)
            && match self.tokens.get(self.pos + 1) {
                None
                | Some((
                    Token::Semicolon
                    | Token::RightBrace
                    | Token::RightParen
                    | Token::RightBracket
                    | Token::Comma,
                    _,
                )) => true,
                Some((Token::LeftBrace, _)) if self.no_struct_literal() => true,
                Some((_, next)) => self.on_a_later_line(self.peek_span().end, next.start),
            }
    }

    /// After an operator, whether the statement ends before the right operand.
    /// That is reported here and the left operand stands, so the statement
    /// still declares what it names.
    fn recover_missing_operand(&mut self) -> bool {
        if self.peek_fragment().is_some() || !self.peek_ends_statement() {
            return false;
        }
        self.error_expected_expression();
        self.unfinished_expr = Some(self.pos);
        true
    }

    /// Whether the current token ends the statement or block around an
    /// expression.
    fn peek_ends_statement(&self) -> bool {
        self.at_end()
            || matches!(self.peek(), Some(Token::RightBrace | Token::Semicolon))
            || self.peek_starts_statement_only()
    }

    /// Whether the current token, which cannot name a member, closes the
    /// member access, including an operator after a deleted member name.
    fn peek_ends_member_access(&self) -> bool {
        self.peek_ends_statement()
            || self.peek().and_then(infix_bp).is_some()
            || matches!(
                self.peek(),
                Some(Token::RightParen | Token::RightBracket | Token::Comma)
            )
            || self
                .peek()
                .is_some_and(|token| token.keyword_str().is_some() && !Self::is_ident_token(token))
    }

    /// Whether a line break separates two source positions.
    fn on_a_later_line(&self, from: usize, to: usize) -> bool {
        let start = from.saturating_sub(self.source_offset);
        let end = to.saturating_sub(self.source_offset);
        self.source
            .get(start..end)
            .is_some_and(|between| between.contains('\n'))
    }

    pub(crate) fn parse_call_postfix(&mut self, lhs: Spanned<Expr>) -> Option<Spanned<Expr>> {
        let start = lhs.1.start;
        self.advance(); // consume (

        let args = self.parse_call_args()?;
        let end = self.last_token_end;

        let (function, type_args) = match lhs {
            (Expr::GenericApplySuffix { target, type_args }, _) => (target, Some(type_args)),
            other => (Chain::new(other), None),
        };

        Some((
            Expr::Call {
                function,
                type_args,
                args,
                is_tail_call: false,
            },
            start..end,
        ))
    }

    pub(crate) fn parse_index_postfix(&mut self, lhs: Spanned<Expr>) -> Option<Spanned<Expr>> {
        let start = lhs.1.start;
        self.advance(); // consume [
                        // Index contents sit inside `[...]`, so a struct literal here is
                        // unambiguous even in condition position (`if xs[Foo { a: 1 }.k] {…}`).
        let _allow_struct = self.set_no_struct_literal(false);

        // Range forms in index position (`xs[..]`, `xs[..b]`, `xs[a..]`,
        // `xs[a..b]`, `xs[a..=b]`) become `Expr::Range` so later stages can
        // lower them as slices; anything else stays `Expr::Index`.

        let bracket_start_span = self.peek_span();

        // Form 1: leading `..` or `..=` — open start.
        if matches!(self.peek(), Some(Token::DotDot | Token::DotDotEqual)) {
            let inclusive = matches!(self.peek(), Some(Token::DotDotEqual));
            let dotdot_span = self.peek_span();
            self.advance(); // consume `..` or `..=`
                            // After the `..`, either `]` (xs[..] / xs[..=] — the latter is
                            // ill-formed but we accept it as `..` with a closed inclusive flag
                            // and let the checker complain about the missing endpoint via
                            // type inference) or an expression for the closed end.
            let end_expr = if self.peek() == Some(&Token::RightBracket) {
                None
            } else {
                Some(Box::new(self.parse_expr()?))
            };
            // The range ends at its last token; the `]` belongs to the index.
            let range_span = dotdot_span.start..self.last_token_end;
            self.expect(&Token::RightBracket)?;
            let end_pos = self.last_token_end;
            let range_expr = (
                Expr::Range {
                    start: None,
                    end: end_expr,
                    inclusive,
                },
                range_span,
            );
            return Some((
                Expr::Index {
                    object: Chain::new(lhs),
                    index: Box::new(range_expr),
                },
                start..end_pos,
            ));
        }

        // Parse the start sub-expression with `min_bp = 5` — above the
        // range precedence (3, 4) — so the Pratt loop does NOT fold a
        // trailing `..` / `..=` into a binary range. We then inspect the
        // next token to discriminate `xs[a]` (single-element index) from
        // `xs[a..]` (open-end slice) and `xs[a..b]` / `xs[a..=b]` (closed
        // slice). This lets `xs[a..]` succeed even though the normal
        // Pratt loop would demand a RHS after `..` and bail.
        let first = self.parse_expr_bp(5)?;

        let (inclusive, has_range_op) = match self.peek() {
            Some(Token::DotDot) => (false, true),
            Some(Token::DotDotEqual) => (true, true),
            _ => (false, false),
        };

        if has_range_op {
            // `xs[a..]` / `xs[a..b]` / `xs[a..=b]`.
            let range_start_pos = first.1.start;
            self.advance(); // consume `..` or `..=`
            let end_expr = if self.peek() == Some(&Token::RightBracket) {
                None
            } else {
                // Parse the upper bound at full `parse_expr` precedence
                // so nested expressions (`xs[a..b+1]`) work.
                Some(Box::new(self.parse_expr()?))
            };
            let range_span = range_start_pos..self.last_token_end;
            self.expect(&Token::RightBracket)?;
            let end_pos = self.last_token_end;
            let range_expr = (
                Expr::Range {
                    start: Some(Box::new(first)),
                    end: end_expr,
                    inclusive,
                },
                range_span,
            );
            return Some((
                Expr::Index {
                    object: Chain::new(lhs),
                    index: Box::new(range_expr),
                },
                start..end_pos,
            ));
        }

        // No range operator after the start expression: this is a single-
        // element index (`xs[i]`, `xs[a + b]`, etc.). `parse_expr_bp(5)`
        // already absorbed every infix operator above range precedence,
        // which is the right closure for single-element indexing — range
        // operators in index position go through the branch above.
        let index = first;
        // Silence unused-binding warning: `bracket_start_span` is consulted
        // only by the leading-`..` branch above.
        let _ = bracket_start_span;

        self.expect(&Token::RightBracket)?;
        let end = self.last_token_end;

        Some((
            Expr::Index {
                object: Chain::new(lhs),
                index: Box::new(index),
            },
            start..end,
        ))
    }
}

/// `5`, `5e3`, `5e+3` or `5e-3`: decimal digits with an optional exponent.
pub(crate) fn is_decimal_with_exponent(text: &str) -> bool {
    let (mantissa, exponent) = match text.split_once(['e', 'E']) {
        Some((mantissa, exponent)) => (mantissa, Some(exponent)),
        None => (text, None),
    };
    let digits = |part: &str| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit());
    digits(mantissa)
        && exponent
            .is_none_or(|exponent| digits(exponent.strip_prefix(['+', '-']).unwrap_or(exponent)))
}
