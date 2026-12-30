//! Type-expression, generic-parameter, trait-bound, where-clause, and
//! function-parameter parsing.

#[allow(
    clippy::wildcard_imports,
    reason = "grammar-area submodules share the parent parser namespace via the split"
)]
use super::*;
use crate::ast::{
    CallableCallMode, CallableCapabilities, CallableParameter, CallableWait, ParameterOwnership,
};

impl Parser<'_> {
    fn parse_callable_parameter(
        &mut self,
        context: TypeParseContext,
    ) -> Option<CallableParameter<Spanned<TypeExpr>>> {
        let consume = matches!(self.peek(), Some(Token::Identifier(name)) if *name == "consume");
        if consume && self.peek_at(self.pos + 1) == Some(&Token::Less) {
            // Distinguish an owned associated type from a generic type named
            // `consume`. The ordinary type parser owns both angle grammars.
            let saved = self.save_pos();
            self.advance_contextual_keyword();
            if let Some(ty) = self.parse_type_with_context(context) {
                return Some(CallableParameter {
                    ty,
                    ownership: ParameterOwnership::Consume,
                });
            }
            self.restore_pos(saved);
        }
        let is_consume = consume
            && !matches!(
                self.peek_at(self.pos + 1),
                None | Some(Token::Comma | Token::RightParen | Token::Less | Token::Dot)
            );
        if is_consume {
            self.advance_contextual_keyword();
        }
        Some(CallableParameter {
            ty: self.parse_type_with_context(context)?,
            ownership: ParameterOwnership::from_consume(is_consume),
        })
    }

    fn parse_callable_capabilities(&mut self) -> Option<CallableCapabilities> {
        let mut capabilities = CallableCapabilities::default();
        if !self.eat(&Token::LeftBracket) {
            return Some(capabilities);
        }
        let mut call_seen = false;
        loop {
            let span = self.peek_span();
            match self.peek() {
                Some(Token::Var | Token::Identifier("once")) => {
                    if call_seen {
                        self.error_at(
                            "callable type permits only one of `var` and `once`".into(),
                            span,
                        );
                    }
                    call_seen = true;
                    capabilities.call = if self.eat(&Token::Var) {
                        CallableCallMode::Var
                    } else {
                        self.advance_contextual_keyword();
                        CallableCallMode::Once
                    };
                }
                Some(Token::Identifier("clone")) => {
                    if capabilities.clone {
                        self.error_at("duplicate callable `clone` qualifier".into(), span);
                    }
                    self.advance_contextual_keyword();
                    capabilities.clone = true;
                }
                Some(Token::Identifier("send")) => {
                    if capabilities.send {
                        self.error_at("duplicate callable `send` qualifier".into(), span);
                    }
                    self.advance_contextual_keyword();
                    capabilities.send = true;
                }
                Some(Token::Identifier(word @ ("suspends" | "nowait"))) => {
                    let wait = if *word == "suspends" {
                        CallableWait::Suspends
                    } else {
                        CallableWait::Nowait
                    };
                    if capabilities.wait == wait {
                        self.error_at(format!("duplicate callable `{word}` qualifier"), span);
                    } else if capabilities.wait != CallableWait::Omitted {
                        self.error_at(
                            "callable type permits only one of `suspends` and `nowait`".into(),
                            span,
                        );
                    }
                    self.advance_contextual_keyword();
                    capabilities.wait = wait;
                }
                _ => {
                    self.error_at(
                        "expected callable qualifier `var`, `once`, `clone`, `send`, `nowait` or `suspends`".into(),
                        span,
                    );
                    return None;
                }
            }
            if !self.eat(&Token::Comma) || self.peek() == Some(&Token::RightBracket) {
                break;
            }
        }
        self.expect(&Token::RightBracket)?;
        Some(capabilities)
    }

    // ── Types ──
    pub(crate) fn parse_syntactic_path(&mut self) -> Option<Path> {
        let mut segments = vec![self.expect_ident_spanned()?];
        while self.peek() == Some(&Token::Dot) {
            self.advance();
            segments.push(self.expect_ident_spanned()?);
        }
        Some(Path { segments })
    }

    pub(crate) fn parse_type(&mut self) -> Option<Spanned<TypeExpr>> {
        self.parse_type_with_context(TypeParseContext::Ordinary)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "recursive descent parser requires sequential case handling"
    )]
    pub(crate) fn parse_type_with_context(
        &mut self,
        context: TypeParseContext,
    ) -> Option<Spanned<TypeExpr>> {
        if let Some(fragment) = self.take_type_fragment().ok()? {
            return Some(fragment);
        }
        let _guard = self.enter_recursion()?;
        let start = self.peek_span().start;

        let ty = match self.peek() {
            Some(Token::LeftParen) => {
                self.advance();
                if self.eat(&Token::RightParen) {
                    // Unit type represented as empty tuple
                    TypeExpr::Tuple(Vec::new())
                } else {
                    let mut types = vec![self.parse_type_with_context(context)?];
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
                        types.push(self.parse_type_with_context(context)?);
                    }
                    self.expect(&Token::RightParen)?;

                    if types.len() == 1 {
                        self.refuse_one_element_tuple(trailing_comma, "type");
                        // Safe: len == 1 guarantees next() yields one element.
                        return Some(types.into_iter().next().unwrap());
                    }
                    TypeExpr::Tuple(types)
                }
            }
            Some(Token::LeftBracket) => {
                self.advance();
                let element_type = self.parse_type_with_context(context)?;

                if self.eat(&Token::Semicolon) {
                    // Array: [T; N] - but AST expects u64, not expr for size
                    if let Some(Token::Integer(num_str)) = self.peek() {
                        if let Some(size) = parse_int_literal(num_str)
                            .ok()
                            .and_then(|(v, _)| u64::try_from(v).ok())
                        {
                            self.advance();
                            self.expect(&Token::RightBracket)?;
                            TypeExpr::Array {
                                element: Box::new(element_type),
                                size,
                            }
                        } else {
                            self.error("array size must be integer literal".to_string());
                            return None;
                        }
                    } else {
                        self.error("expected array size".to_string());
                        return None;
                    }
                } else {
                    // Slice: [T]
                    self.expect(&Token::RightBracket)?;
                    TypeExpr::Slice(Box::new(element_type))
                }
            }
            Some(Token::Star) => {
                let star_span = self.peek_span();
                self.advance();
                // v0.5 canonical pointer spelling: `*const T` and `*mut T`.
                // Bare `*T` and legacy `*var T` are explicitly rejected so
                // callers cannot silently get one mutability and assume
                // the other.
                let is_mutable = match self.peek() {
                    Some(Token::Mut) => {
                        self.advance();
                        true
                    }
                    Some(Token::Const) => {
                        self.advance();
                        false
                    }
                    Some(Token::Var) => {
                        let span = self.peek_span();
                        self.error_at(
                            "pointer type uses canonical spelling `*mut T` — \
                             `*var T` is no longer accepted"
                                .to_string(),
                            span,
                        );
                        return None;
                    }
                    _ => {
                        self.error_at(
                            "pointer type must specify mutability: write `*const T` \
                             or `*mut T`"
                                .to_string(),
                            star_span,
                        );
                        return None;
                    }
                };
                let pointee = self.parse_type_with_context(context)?;
                TypeExpr::Pointer {
                    is_mutable,
                    pointee: Box::new(pointee),
                }
            }
            Some(Token::Ampersand) => {
                let ampersand_span = self.peek_span();
                self.advance();
                if matches!(self.peek(), Some(Token::Mut | Token::Var)) {
                    self.advance();
                    self.error_at(
                        "mutable borrow types are not supported; use `*mut T` for FFI or \
                         `T` in ordinary Hew code"
                            .to_string(),
                        ampersand_span,
                    );
                    let inner = self.parse_type_with_context(context)?;
                    TypeExpr::Borrow(Box::new(inner))
                } else {
                    if context == TypeParseContext::Ordinary {
                        self.push_error(ParseError {
                            fixes: Vec::new(),
                            message: "`&T` is only allowed in `extern` function signatures; \
                                      write `T` in ordinary Hew code"
                                .to_string(),
                            span: ampersand_span,
                            hint: None,
                            severity: Severity::Error,
                            kind: ParseDiagnosticKind::BorrowOutsideExtern,
                        });
                    }
                    let inner = self.parse_type_with_context(context)?;
                    TypeExpr::Borrow(Box::new(inner))
                }
            }
            Some(Token::Less) => {
                TypeExpr::QualifiedAssocPath(Box::new(self.parse_qualified_assoc_path(context)?))
            }
            Some(Token::Dyn) => {
                self.advance();
                // dyn TraitName or dyn (Trait1 + Trait2)
                let bounds = if self.eat(&Token::LeftParen) {
                    // Multi-trait: dyn (Trait1 + Trait2 + ...)
                    let mut bounds = Vec::new();
                    loop {
                        let path = self.parse_syntactic_path()?;
                        let (type_args, assoc_type_bindings) = if self.eat(&Token::Less) {
                            self.parse_trait_bound_args_with_context(context)?
                        } else {
                            (None, Vec::new())
                        };
                        bounds.push(TraitBound {
                            path,
                            type_args,
                            assoc_type_bindings,
                        });

                        if !self.eat(&Token::Plus) {
                            break;
                        }
                    }
                    self.expect(&Token::RightParen)?;
                    bounds
                } else {
                    // Single trait: dyn TraitName
                    let path = self.parse_syntactic_path()?;
                    let (type_args, assoc_type_bindings) = if self.eat(&Token::Less) {
                        self.parse_trait_bound_args_with_context(context)?
                    } else {
                        (None, Vec::new())
                    };
                    vec![TraitBound {
                        path,
                        type_args,
                        assoc_type_bindings,
                    }]
                };
                TypeExpr::TraitObject(bounds)
            }
            Some(Token::Actor) => {
                // `actor(M) -> R` — the handle type of an anonymous actor.
                self.advance();
                self.expect(&Token::LeftParen)?;
                let mut params = Vec::new();
                while !self.at_end() && self.peek() != Some(&Token::RightParen) {
                    params.push(self.parse_type_with_context(context)?);
                    if !self.eat(&Token::Comma) {
                        break;
                    }
                }
                self.expect(&Token::RightParen)?;
                let return_type = if self.eat(&Token::Arrow) {
                    Box::new(self.parse_type_with_context(context)?)
                } else {
                    Box::new((TypeExpr::Tuple(Vec::new()), 0..0))
                };
                TypeExpr::ActorFn {
                    params,
                    return_type,
                }
            }
            Some(Token::Fn) => {
                self.advance();
                let capabilities = self.parse_callable_capabilities()?;
                let type_params = self.parse_opt_type_params()?;
                self.expect(&Token::LeftParen)?;

                let mut params = Vec::new();
                while !self.at_end() && self.peek() != Some(&Token::RightParen) {
                    params.push(self.parse_callable_parameter(context)?);
                    if !self.eat(&Token::Comma) {
                        break;
                    }
                }
                self.expect(&Token::RightParen)?;

                // A fn type spells its return exactly as a declaration does,
                // `-> T fails E` and `fails E` included; an omitted return is
                // unit.
                let return_type = Box::new(
                    self.parse_opt_return_type_with_context(context)?
                        .unwrap_or((TypeExpr::Tuple(Vec::new()), 0..0)),
                );

                TypeExpr::Function {
                    capabilities,
                    type_params,
                    params,
                    return_type,
                }
            }
            _ => {
                // Named type: identifier or contextual keyword, with optional qualification
                let (head, head_span) = self.expect_ident_spanned()?;
                // `_` in type position means infer the type
                if head.name == sym::UNDERSCORE {
                    TypeExpr::Infer
                } else {
                    let mut path = Path::single(head, head_span);
                    while self.eat(&Token::Dot) {
                        path.segments.push(self.expect_ident_spanned()?);
                    }
                    let type_args = if self.eat(&Token::Less) {
                        Some(self.parse_type_args_with_context(context)?)
                    } else {
                        self.refuse_bracketed_type_args(context)?
                    };
                    TypeExpr::Named { path, type_args }
                }
            }
        };

        let end = self.peek_span().start;
        Some((ty, start..end))
    }

    pub(crate) fn parse_type_params(&mut self) -> Option<Vec<TypeParam>> {
        let mut params = Vec::new();

        // Detect and reject empty `<>` immediately — a declaration like
        // `pub type Box<>` has no meaningful semantics; the author almost
        // certainly forgot to name the type parameter.
        if self.at_closing_angle() {
            self.error(
                "empty type parameter list: add at least one type parameter, e.g. `<T>`"
                    .to_string(),
            );
            self.eat_closing_angle();
            return None;
        }

        while !self.at_end() && !self.at_closing_angle() {
            let (name, span) = self.expect_ident_spanned()?;

            let bounds = if self.eat(&Token::Colon) {
                self.parse_trait_bound_list()?
            } else {
                Vec::new()
            };

            params.push(TypeParam { name, span, bounds });

            if !self.eat(&Token::Comma) {
                break;
            }
        }

        if !self.eat_closing_angle() {
            self.error("expected '>'".to_string());
            return None;
        }
        Some(params)
    }

    /// Parse `<...>` after `machine Name`, admitting both type parameters
    /// and Phase 0 const-generic parameters (`const N: usize` /
    /// `const N: usize = 16`). The opening `<` has already been consumed.
    ///
    /// Source position convention: all type parameters must appear before
    /// any const parameters in the parameter list (e.g. `<T, U, const N: usize>`).
    /// Mixed orderings such as `<const N: usize, T>` are rejected with a
    /// typed diagnostic to keep the Phase 0 monomorphization key shape
    /// (`type_args` then `const_args`) trivially derivable from source order.
    pub(crate) fn parse_machine_generic_params(
        &mut self,
    ) -> Option<(Vec<TypeParam>, Vec<ConstParam>)> {
        let mut type_params: Vec<TypeParam> = Vec::new();
        let mut const_params: Vec<ConstParam> = Vec::new();
        let mut seen_const = false;

        // Reject empty `<>` immediately (mirrors `parse_type_params`).
        if self.at_closing_angle() {
            self.error(
                "empty type parameter list: add at least one type or const parameter, \
                 e.g. `<T>` or `<const N: usize>`"
                    .to_string(),
            );
            self.eat_closing_angle();
            return None;
        }

        while !self.at_end() && !self.at_closing_angle() {
            if self.eat(&Token::Const) {
                // Const-generic parameter: `const N: usize` or
                // `const N: usize = 16`.
                let name = self.expect_ident()?;
                self.expect(&Token::Colon)?;
                // R269=A: usize only in Phase 0; reject anything else
                // by name. The element type is parsed as an identifier
                // rather than a full `TypeExpr` so the error message
                // can pinpoint the unsupported width.
                let ty_name = self.expect_ident()?;
                let ty = match ty_name.name.as_str() {
                    "usize" => ConstParamTy::Usize,
                    other => {
                        self.error(format!(
                            "only `usize` is supported as a const parameter type \
                             in Phase 0; found `{other}`"
                        ));
                        ConstParamTy::Usize
                    }
                };
                let default = if self.eat(&Token::Equal) {
                    if let Some(Token::Integer(n_str)) = self.peek() {
                        let value = parse_int_literal(n_str)
                            .ok()
                            .and_then(|(v, _)| u64::try_from(v).ok());
                        if value.is_none() {
                            self.error(format!(
                                "invalid default value for const parameter `{name}`: \
                                 must be a non-negative integer fitting in usize"
                            ));
                        }
                        self.advance();
                        value
                    } else {
                        self.error(format!(
                            "expected integer literal as default value for \
                             const parameter `{name}`"
                        ));
                        None
                    }
                } else {
                    None
                };
                const_params.push(ConstParam { name, ty, default });
                seen_const = true;
            } else {
                if seen_const {
                    self.error(
                        "type parameters must precede const parameters in \
                         a machine generic-parameter list"
                            .to_string(),
                    );
                }
                let (name, span) = self.expect_ident_spanned()?;
                let bounds = if self.eat(&Token::Colon) {
                    self.parse_trait_bound_list()?
                } else {
                    Vec::new()
                };
                type_params.push(TypeParam { name, span, bounds });
            }

            if !self.eat(&Token::Comma) {
                break;
            }
        }

        if !self.eat_closing_angle() {
            self.error("expected '>'".to_string());
            return None;
        }
        Some((type_params, const_params))
    }

    /// Parse optional `<T, U: Trait>` type parameters after a name.
    #[expect(
        clippy::option_option,
        reason = "None vs Some(None) vs Some(Some(v)) distinguishes absent, present-but-empty, and present-with-value"
    )]
    pub(crate) fn parse_opt_type_params(&mut self) -> Option<Option<Vec<TypeParam>>> {
        if self.eat(&Token::Less) {
            Some(Some(self.parse_type_params()?))
        } else {
            Some(None)
        }
    }

    /// Parse optional `-> Type` return type annotation.
    #[expect(
        clippy::option_option,
        reason = "None vs Some(None) vs Some(Some(v)) distinguishes absent, present-but-empty, and present-with-value"
    )]
    pub(crate) fn parse_opt_return_type(&mut self) -> Option<Option<Spanned<TypeExpr>>> {
        self.parse_opt_return_type_with_context(TypeParseContext::Ordinary)
    }

    #[expect(
        clippy::option_option,
        reason = "None vs Some(None) vs Some(Some(v)) distinguishes absent, present-but-empty, and present-with-value"
    )]
    pub(crate) fn parse_opt_return_type_with_context(
        &mut self,
        context: TypeParseContext,
    ) -> Option<Option<Spanned<TypeExpr>>> {
        let arrow_start = self.peek_span().start;
        if self.refuse_foreign_return_mark() || self.eat(&Token::Arrow) {
            let success = self.parse_type_with_context(context)?;
            if matches!(self.peek(), Some(Token::Identifier("fails"))) {
                if matches!(context, TypeParseContext::ExternSignature) {
                    self.error_at(
                        "`fails` is a Hew callable return clause, not a foreign ABI declaration"
                            .to_string(),
                        self.peek_span(),
                    );
                    return None;
                }
                let start = success.1.start;
                self.advance_contextual_keyword();
                let error = self.parse_type_with_context(context)?;
                let end = error.1.end;
                if matches!(&success.0, TypeExpr::Tuple(elems) if elems.is_empty()) {
                    self.error_at_with_kind_and_hint(
                        "E_FAILS_UNIT_ARROW: a function that only fails omits `-> ()`".to_string(),
                        arrow_start..end,
                        "write `fails E` without `-> ()`",
                        ParseDiagnosticKind::UnitFailsArrow,
                    );
                }
                Some(Some((
                    TypeExpr::Fallible {
                        success: Box::new(success),
                        error: Box::new(error),
                    },
                    start..end,
                )))
            } else {
                Some(Some(success))
            }
        } else if matches!(self.peek(), Some(Token::Identifier("fails")))
            && !matches!(context, TypeParseContext::ExternSignature)
        {
            // `fn f() fails E` is `fn f() -> () fails E`: a function that
            // only fails needs no success type.
            let start = self.peek_span().start;
            self.advance_contextual_keyword();
            let error = self.parse_type_with_context(context)?;
            let end = error.1.end;
            Some(Some((
                TypeExpr::Fallible {
                    success: Box::new((TypeExpr::Tuple(Vec::new()), start..start)),
                    error: Box::new(error),
                },
                start..end,
            )))
        } else {
            Some(None)
        }
    }

    /// Parse optional `where T: Trait` clause.
    #[expect(
        clippy::option_option,
        reason = "None vs Some(None) vs Some(Some(v)) distinguishes absent, present-but-empty, and present-with-value"
    )]
    pub(crate) fn parse_opt_where_clause(&mut self) -> Option<Option<WhereClause>> {
        if self.peek() == Some(&Token::Where) {
            self.advance();
            Some(Some(self.parse_where_clause()?))
        } else {
            Some(None)
        }
    }

    pub(super) fn parse_qualified_assoc_path(
        &mut self,
        context: TypeParseContext,
    ) -> Option<QualifiedAssocPath> {
        self.advance();
        let base = self.parse_type_with_context(context)?;
        self.expect(&Token::As)?;
        let trait_path = self.parse_syntactic_path()?;
        let trait_args = if self.eat(&Token::Less) {
            Some(self.parse_type_args_with_context(context)?)
        } else {
            None
        };
        if !self.eat_closing_angle() {
            self.error("expected '>' after qualified associated path base".to_string());
            return None;
        }
        self.expect(&Token::Dot)?;
        let mut members = vec![self.expect_ident()?];
        while self.eat(&Token::Dot) {
            members.push(self.expect_ident()?);
        }
        Some(QualifiedAssocPath {
            base: Box::new(base),
            trait_path,
            trait_args,
            members,
        })
    }

    pub(crate) fn parse_type_args(&mut self) -> Option<Vec<Spanned<TypeExpr>>> {
        self.parse_type_args_with_context(TypeParseContext::Ordinary)
    }

    fn parse_type_args_with_context(
        &mut self,
        context: TypeParseContext,
    ) -> Option<Vec<Spanned<TypeExpr>>> {
        let mut args = Vec::new();

        while !self.at_end() && !self.at_closing_angle() {
            args.push(self.parse_type_with_context(context)?);
            if !self.eat(&Token::Comma) {
                break;
            }
        }

        if !self.eat_closing_angle() {
            self.error("expected '>'".to_string());
            return None;
        }
        Some(args)
    }

    pub(crate) fn parse_trait_bound_args(&mut self) -> Option<ParsedTraitBoundArgs> {
        self.parse_trait_bound_args_with_context(TypeParseContext::Ordinary)
    }

    fn parse_trait_bound_args_with_context(
        &mut self,
        context: TypeParseContext,
    ) -> Option<ParsedTraitBoundArgs> {
        let mut type_args = Vec::new();
        let mut assoc_type_bindings = Vec::new();

        while !self.at_end() && !self.at_closing_angle() {
            if matches!(self.peek(), Some(Token::Identifier(_)))
                && self.peek_at(self.pos + 1) == Some(&Token::Equal)
            {
                let name = self.expect_ident()?;
                self.expect(&Token::Equal)?;
                let ty = self.parse_type_with_context(context)?;
                assoc_type_bindings.push(AssocTypeBinding { name, ty });
            } else {
                let arg = self.parse_type_with_context(context)?;
                if !assoc_type_bindings.is_empty() {
                    self.error_at_with_hint(
                        "type argument after an associated type binding".to_string(),
                        arg.1.clone(),
                        "write the type arguments first, then the `Name = Type` bindings",
                    );
                }
                type_args.push(arg);
            }

            if !self.eat(&Token::Comma) {
                break;
            }
        }

        if !self.eat_closing_angle() {
            self.error("expected '>'".to_string());
            return None;
        }
        let type_args = if type_args.is_empty() {
            None
        } else {
            Some(type_args)
        };
        Some((type_args, assoc_type_bindings))
    }

    pub(crate) fn parse_trait_bound(&mut self) -> Option<TraitBound> {
        let path = self.parse_syntactic_path()?;

        let (type_args, assoc_type_bindings) = if self.eat(&Token::Less) {
            self.parse_trait_bound_args()?
        } else {
            (None, Vec::new())
        };

        Some(TraitBound {
            path,
            type_args,
            assoc_type_bindings,
        })
    }

    #[allow(
        clippy::option_option,
        reason = "outer Option is parser error propagation; inner distinguishes colon-present from absent"
    )]
    pub(crate) fn parse_optional_super_traits(&mut self) -> Option<Option<Vec<TraitBound>>> {
        if self.eat(&Token::Colon) {
            Some(Some(self.parse_trait_bound_list()?))
        } else {
            Some(None)
        }
    }

    pub(crate) fn parse_trait_bound_list(&mut self) -> Option<Vec<TraitBound>> {
        let mut bounds = Vec::new();
        loop {
            bounds.push(self.parse_trait_bound()?);
            if !self.eat(&Token::Plus) {
                break;
            }
        }
        Some(bounds)
    }

    pub(crate) fn parse_where_clause(&mut self) -> Option<WhereClause> {
        let mut predicates = Vec::new();

        loop {
            let ty = self.parse_type()?;
            self.expect(&Token::Colon)?;

            let bounds = self.parse_trait_bound_list()?;

            predicates.push(WherePredicate { ty, bounds });

            if !self.eat(&Token::Comma) {
                break;
            }
            // Allow a trailing comma: stop when the next token can't begin a
            // new predicate (e.g. `{` opens a body, `;` closes an extern decl).
            if matches!(
                self.peek(),
                None | Some(Token::LeftBrace | Token::Semicolon)
            ) {
                break;
            }
        }

        Some(WhereClause { predicates })
    }

    pub(crate) fn parse_params(&mut self) -> Vec<Param> {
        self.parse_params_with_context(TypeParseContext::Ordinary)
    }

    pub(crate) fn parse_params_with_context(&mut self, context: TypeParseContext) -> Vec<Param> {
        self.parse_params_with_implicit_self_and_context(false, context)
    }

    pub(crate) fn parse_params_with_implicit_self(
        &mut self,
        allow_implicit_self: bool,
    ) -> Vec<Param> {
        self.parse_params_with_implicit_self_and_context(
            allow_implicit_self,
            TypeParseContext::Ordinary,
        )
    }

    fn parse_parameter_default(&mut self, context: TypeParseContext) -> Option<Spanned<Expr>> {
        if !self.eat(&Token::Equal) {
            return None;
        }
        if context == TypeParseContext::ExternSignature {
            self.error(
                "default arguments belong to Hew-authored declarations, not extern declarations"
                    .to_string(),
            );
        }
        self.parse_expr()
    }

    fn parse_params_with_implicit_self_and_context(
        &mut self,
        allow_implicit_self: bool,
        context: TypeParseContext,
    ) -> Vec<Param> {
        let mut params = Vec::new();
        let mut names = std::collections::HashSet::new();

        while !self.at_param_list_end(context) {
            let is_consume = if self.peek_is_consume_param_modifier() {
                self.advance_contextual_keyword();
                true
            } else {
                false
            };
            let is_mutable = self.eat(&Token::Var);
            let Some((name, name_span)) = self.expect_ident_spanned() else {
                break;
            };

            if name.name == sym::SELF_VALUE {
                let span = self
                    .tokens
                    .get(self.pos.wrapping_sub(1))
                    .map_or(self.peek_span(), |(_, s)| s.clone());
                // `self` and `var self` are both valid implicit receivers.
                // The receiver-mutability axis is the contract carrier for
                // trait methods with mutable receivers (see `Iterator::next`
                // in `std/builtins.hew`); rejecting `var self` here would
                // make the surface unreachable from valid programs.
                if allow_implicit_self && params.is_empty() && self.peek() != Some(&Token::Colon) {
                    if is_consume {
                        // A first-position `consume self` is eaten by
                        // `eat_consume_self_receiver` wherever a receiver is
                        // allowed; reaching here means the surrounding item
                        // has no receiver to consume.
                        self.errors.push(ParseError {
                            fixes: Vec::new(),
                            message: "`consume self` is only valid as the receiver of a method"
                                .to_string(),
                            span: span.clone(),
                            hint: None,
                            severity: Severity::Error,
                            kind: ParseDiagnosticKind::Other,
                        });
                    }
                    params.push(Param {
                        default: None,
                        default_provider: None,
                        name,
                        name_span: name_span.clone(),
                        ty: (
                            TypeExpr::Named {
                                path: Path::single(
                                    Ident::from_symbol(sym::SELF_TYPE),
                                    span.clone(),
                                ),
                                type_args: None,
                            },
                            span,
                        ),
                        is_mutable,
                        is_consume: false,
                        is_receiver: true,
                    });
                    if !self.eat(&Token::Comma) {
                        break;
                    }
                    continue;
                }
                self.errors.push(ParseError {
                    fixes: Vec::new(),
                    message: "`self` is not a valid parameter name in Hew; \
                              write bare `self`, `var self` or `consume self` as the \
                              first parameter of a trait or impl method"
                        .to_string(),
                    span,
                    hint: None,
                    severity: Severity::Error,
                    kind: ParseDiagnosticKind::Other,
                });
                // Consume the optional `: Type` annotation so recovery is clean
                if self.eat(&Token::Colon) {
                    self.parse_type_with_context(context);
                }
                // Skip any trailing comma to continue parsing further params
                if self.eat(&Token::Comma) {
                    continue;
                }
                break;
            }

            if self.eat(&Token::Colon) {
                self.check_parameter_name(&mut names, name, &name_span);
            } else {
                self.refuse_untyped_parameter(name.name.as_str(), &name_span);
                if self.eat(&Token::Comma) {
                    continue;
                }
                break;
            }

            if let Some(ty) = self.parse_type_with_context(context) {
                let default = self.parse_parameter_default(context);
                params.push(Param {
                    default,
                    default_provider: None,
                    name,
                    name_span,
                    ty,
                    is_mutable,
                    is_consume,
                    is_receiver: false,
                });
            }

            if !self.eat(&Token::Comma) {
                break;
            }
        }

        params
    }

    /// Whether the parameter list ends here: at its `)`, or at the C variadic
    /// marker of an extern signature, which the extern block reads (and
    /// refuses in its retired `..` spelling).
    fn at_param_list_end(&self, context: TypeParseContext) -> bool {
        // A body cannot start a parameter. Let the caller diagnose the
        // missing closing parenthesis without first requesting a name.
        self.at_end()
            || matches!(self.peek(), Some(Token::RightParen | Token::LeftBrace))
            || (context == TypeParseContext::ExternSignature && self.peek() == Some(&Token::DotDot))
    }

    /// A `_` parameter takes its argument without naming it, and `_` is
    /// never read as a value, so it may repeat; every other name binds once.
    fn check_parameter_name(
        &mut self,
        names: &mut std::collections::HashSet<Ident>,
        name: Ident,
        span: &Span,
    ) {
        if name.name != sym::UNDERSCORE && !names.insert(name) {
            self.error_at_with_kind_and_hint(
                format!("duplicate parameter `{name}`"),
                span.clone(),
                "give each parameter a distinct name",
                ParseDiagnosticKind::DuplicateParameter,
            );
        }
    }

    /// Recognize and consume a `consume self` receiver at the current
    /// (first-parameter) position, returning `true` when one was eaten.
    ///
    /// One receiver token carries every mode: `self` borrows, `var self`
    /// mutates and `consume self` consumes. The retired `consuming self`
    /// spelling is recognized here only to refuse it with the fix-it, then
    /// treated as the consuming receiver so the rest of the item still parses.
    /// The optional trailing comma is also consumed so the following ordinary
    /// parameters parse cleanly.
    ///
    /// Used by `parse_function` for inherent-impl consuming receivers.
    pub(crate) fn eat_consume_self_receiver(&mut self) -> bool {
        if self.at_end() || self.peek() == Some(&Token::RightParen) {
            return false;
        }
        let retired_spelling =
            matches!(self.peek(), Some(Token::Identifier(s)) if *s == "consuming");
        if !retired_spelling && !self.peek_is_consume_param_modifier() {
            return false;
        }
        let self_at = |offset: usize| {
            matches!(
                self.tokens.get(self.pos + offset),
                Some((Token::Identifier(s), _)) if *s == "self"
            )
        };
        // The receiver set is `self`, `var self` and `consume self`; a
        // consumed receiver changes through a local it moves into, so
        // `consume var self` is refused here and read as `consume self`.
        let var_before_self =
            matches!(self.tokens.get(self.pos + 1), Some((Token::Var, _))) && self_at(2);
        if !var_before_self && !self_at(1) {
            return false;
        }
        if retired_spelling {
            let span = self.peek_span();
            self.error_at_with_hint(
                "`consuming self` is not valid".to_string(),
                span,
                "write `consume self`",
            );
        }
        if retired_spelling {
            self.advance();
        } else {
            self.advance_contextual_keyword();
        }
        if var_before_self {
            let span = self.peek_span();
            self.error_at_with_hint(
                "a consuming receiver is written `consume self`; it has no `var` form".to_string(),
                span,
                "write `consume self` and move it into a local to change it: \
                 `var owned = self;`",
            );
            self.advance(); // var
        }
        self.advance(); // self
        self.eat(&Token::Comma); // optional trailing comma before further params
        true
    }

    /// Returns true if the expression is a block-like construct that doesn't need a trailing semicolon.
    pub(crate) fn is_block_expr(expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::Block(_)
                | Expr::If { .. }
                | Expr::IfLet { .. }
                | Expr::Match { .. }
                | Expr::With { .. }
                | Expr::Scope { .. }
                | Expr::ForkBlock { .. }
                | Expr::ScopeDeadline { .. }
                | Expr::UnsafeBlock(_)
                | Expr::Select { .. }
        )
    }

    /// Returns true if the token at the cursor opens an expression that
    /// `is_block_expr` would accept — decided purely from the source tokens,
    /// without parsing.
    ///
    /// This is the token-side twin of [`Self::is_block_expr`] and must stay in
    /// step with it: one entry here per variant listed there. Callers that need
    /// "is this body block-bodied?" *before* the body is parsed use this, so a
    /// desugar that rewrites a non-block spelling into `Expr::Block` cannot
    /// change the answer.
    pub(crate) fn arm_body_opens_block(&self) -> bool {
        match self.peek() {
            // `if` → Expr::If / Expr::IfLet, `match` → Expr::Match,
            // `unsafe` → Expr::UnsafeBlock, `select` → Expr::Select. Each of
            // these openers has exactly one expression form, so the token alone
            // settles it. Scope may optionally carry a deadline.
            Some(
                Token::If
                | Token::Match
                | Token::Unsafe
                | Token::Select
                | Token::With
                | Token::Scope,
            ) => true,
            // Expr::Block — but a `{` that opens a map literal is not a block,
            // and `parse_primary` splits the two on exactly this lookahead.
            Some(Token::LeftBrace) => !self.peek_opens_map_literal(),
            // Only a brace-delimited fork body is block-like.
            Some(Token::Fork) => self.peek_at(self.pos + 1) == Some(&Token::LeftBrace),
            _ => false,
        }
    }
}
