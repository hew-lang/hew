//! Block and statement lowering.

use super::*;

impl LowerCtx<'_> {
    /// The 1-byte span of the closing `}` of an authored braced construct.
    /// Expanded/synthetic spans (whose span resolves through `source_origins`)
    /// have no authored closing brace of their own and return `None`.
    pub(super) fn closing_brace_span(&self, span: &Span) -> Option<Span> {
        if self
            .source_origins
            .is_some_and(|origins| origins.source_span(span).is_some())
        {
            return None;
        }
        (span.end > span.start).then(|| span.end.saturating_sub(1)..span.end)
    }

    /// Zero-width anchor at the end of `block`'s last item, used when the
    /// enclosing AST node does not carry the block's own closing-brace span
    /// (for example `Stmt::If` with an `else` branch or a tail-position `if`
    /// promoted into `Expr::If`). Cost projection snaps this anchor forward
    /// across whitespace and comments to the block's closing `}`.
    pub(super) fn block_exit_anchor_span(&self, block: &Block) -> Option<Span> {
        let extent = block_extent(block);
        if self
            .source_origins
            .is_some_and(|origins| origins.source_span(&extent).is_some())
        {
            return None;
        }
        (extent.end > extent.start).then_some(extent.end..extent.end)
    }

    /// Closing-brace span for an authored block expression, falling back to a
    /// zero-width anchor when the wrapper span is empty (for example a
    /// tail-position `Stmt::If` promoted to `Expr::If`).
    pub(super) fn block_close_span(&self, span: &Span, block: &Block) -> Option<Span> {
        if let Some(close) = self.closing_brace_span(span) {
            return Some(close);
        }
        if span.end > span.start {
            return None;
        }
        self.block_exit_anchor_span(block)
    }

    pub(super) fn lower_block(&mut self, block: &Block, expected_ty: &ResolvedTy) -> HirBlock {
        self.lower_block_with_close(block, expected_ty, None)
    }

    pub(super) fn lower_block_with_close(
        &mut self,
        block: &Block,
        expected_ty: &ResolvedTy,
        close_span: Option<Span>,
    ) -> HirBlock {
        self.lower_block_items(
            &block.stmts,
            block.trailing_expr.as_deref(),
            expected_ty,
            close_span,
        )
    }

    /// Lower a block's statements and tail, or what is left of them after a
    /// `let ... else` that lends its names to the rest of the block.
    pub(super) fn lower_block_items(
        &mut self,
        stmts: &[Spanned<Stmt>],
        tail: Option<&Spanned<Expr>>,
        expected_ty: &ResolvedTy,
        close_span: Option<Span>,
    ) -> HirBlock {
        let extent = items_extent(stmts, tail);
        self.push_scope();
        let scope = self.ids.scope();
        let prev_scope_id = std::mem::replace(&mut self.current_scope_id, scope);
        let mut statements = Vec::new();
        let mut stopped = false;
        let mut rest = stmts;
        let mut lent = None;
        while let Some(((stmt, span), after)) = rest.split_first() {
            rest = after;
            lent =
                self.lower_lent_let_else(stmt, span, after, tail, expected_ty, close_span.as_ref());
            if lent.is_some() {
                break;
            }
            statements.extend(self.lower_stmt_multi(stmt, span.clone(), expected_ty.clone()));
            // A pattern whose value never arrives binds nothing, so what
            // follows it cannot be lowered. It never runs either.
            if matches!(stmt, Stmt::Let { pattern, .. } if !matches!(pattern.0, Pattern::Identifier(_)))
                && block_diverges(&statements)
            {
                stopped = true;
                break;
            }
        }
        let tail = match lent {
            Some(expr) if matches!(expr.ty, ResolvedTy::Unit | ResolvedTy::Never) => {
                statements.push(HirStmt {
                    node: self.ids.node(),
                    span: expr.span.clone(),
                    kind: HirStmtKind::Expr(expr),
                });
                None
            }
            Some(expr) => Some(Box::new(expr)),
            None => tail
                .filter(|_| !stopped)
                .map(|expr| Box::new(self.lower_expr(expr, IntentKind::Read))),
        };
        // A tail-less block is `Never` when it diverges, as in the checker's
        // `check_block`; otherwise `Unit`.
        let ty = tail.as_ref().map_or_else(
            || {
                if block_diverges(&statements) {
                    ResolvedTy::Never
                } else {
                    ResolvedTy::Unit
                }
            },
            |expr| expr.ty.clone(),
        );
        self.current_scope_id = prev_scope_id;
        self.pop_scope();

        let exit = close_span.map(|span| (self.ids.site(), span));
        HirBlock {
            node: self.ids.node(),
            scope,
            statements,
            tail,
            ty,
            // The AST block carries no span of its own, so the lexical extent
            // is the extent of what it contains: every binding and statement
            // the scope owns lies inside it, which is what scope containment
            // asks. An empty block owns nothing and gets an empty extent.
            span: extent,
            exit,
            continues: false,
        }
    }

    /// Lower a statement. An irrefutable tuple or record pattern produces one
    /// destructure group plus one per nested aggregate field.
    #[expect(
        clippy::too_many_lines,
        reason = "aggregate let validation and checker-plan materialization stay together so \
                  every canonical field is represented in the ordered destructure group"
    )]
    pub(super) fn lower_stmt_multi(
        &mut self,
        stmt: &Stmt,
        span: std::ops::Range<usize>,
        return_ty: ResolvedTy,
    ) -> Vec<HirStmt> {
        // Tuple-let: `let (a, b, ...) = value_expr;`. A let-else (`else_block:
        // Some`) is NOT an irrefutable tuple destructure — it routes through
        // `lower_stmt` → `lower_let_else`, so require `else_block: None` here.
        if let Stmt::Let {
            pattern,
            ty: annotation,
            value: Some(value_expr),
            else_block: None,
        } = stmt
        {
            if let Pattern::Tuple(element_patterns) = &pattern.0 {
                // Lower the tuple value once as the group's sole source.
                let tuple_val = self.lower_expr(value_expr, IntentKind::Consume);
                let tuple_ty = tuple_val.ty.clone();
                if tuple_ty == ResolvedTy::Never
                    || (element_patterns.is_empty() && tuple_ty == ResolvedTy::Unit)
                {
                    return vec![HirStmt {
                        node: self.ids.node(),
                        kind: HirStmtKind::Expr(tuple_val),
                        span,
                    }];
                }

                // Validate the pattern element count against the inferred tuple type.
                let element_tys: Vec<ResolvedTy> = if let ResolvedTy::Tuple(elems) = &tuple_ty {
                    if elems.len() != element_patterns.len() {
                        self.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::TuplePatternArityMismatch {
                                expected: elems.len(),
                                actual: element_patterns.len(),
                            },
                            span.clone(),
                            "tuple pattern element count does not match tuple value arity",
                        ));
                        return vec![HirStmt {
                            node: self.ids.node(),
                            kind: HirStmtKind::Expr(
                                self.unsupported_expr(span, "tuple arity mismatch"),
                            ),
                            span: 0..0,
                        }];
                    }
                    elems.clone()
                } else if annotation.is_none() {
                    // Type not yet resolved — use Unit for each element (diagnostic
                    // already emitted by the checker; HIR does best-effort lowering).
                    vec![ResolvedTy::Unit; element_patterns.len()]
                } else {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::TuplePatternNonTupleValue,
                        span.clone(),
                        "tuple-let pattern requires the right-hand side to have a tuple type",
                    ));
                    return vec![HirStmt {
                        node: self.ids.node(),
                        kind: HirStmtKind::Expr(
                            self.unsupported_expr(span, "tuple pattern on non-tuple"),
                        ),
                        span: 0..0,
                    }];
                };

                let mut stmts = Vec::new();
                self.lower_tuple_pattern_value_into_stmts(
                    element_patterns,
                    tuple_val,
                    &ResolvedTy::Tuple(element_tys),
                    &mut stmts,
                    span,
                );
                return stmts;
            }

            // `let Point { x, y } = value;` or `let { x, y } = value;`
            let source_fields_opt = match &pattern.0 {
                Pattern::RecordShorthand { fields, .. }
                | Pattern::NominalPath {
                    payload: Some(hew_parser::ast::NominalPatternPayload::Record { fields, .. }),
                    ..
                } => Some(fields),
                _ => None,
            };
            if let Some(source_fields) = source_fields_opt {
                let key = self.mk_key(&pattern.1);
                let Some(plan) = self.pattern_plans.get(&key).cloned() else {
                    let _ = self.lower_expr(value_expr, IntentKind::Consume);
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "record pattern".into(),
                            reason: "missing checker PatternPlan".into(),
                        },
                        pattern.1.clone(),
                        "checker did not provide a canonical plan for this record pattern",
                    ));
                    return vec![HirStmt {
                        node: self.ids.node(),
                        kind: HirStmtKind::Expr(
                            self.unsupported_expr(
                                span.clone(),
                                "record pattern missing PatternPlan",
                            ),
                        ),
                        span: span.clone(),
                    }];
                };
                let mut planned_fields = Vec::with_capacity(plan.fields.len());
                for field in plan.fields {
                    let field_ty = match self.checked_fact_type(&field.ty) {
                        Ok(ty) => ty,
                        Err(err) => {
                            let _ = self.lower_expr(value_expr, IntentKind::Consume);
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: field.name.clone(),
                                    reason: format!(
                                        "PatternPlan field type is unresolved ({err:?})"
                                    ),
                                },
                                field.span.clone(),
                                "record pattern plan contains an unresolved field type",
                            ));
                            return vec![HirStmt {
                                node: self.ids.node(),
                                kind: HirStmtKind::Expr(self.unsupported_expr(
                                    span.clone(),
                                    "record PatternPlan field type is unresolved",
                                )),
                                span: span.clone(),
                            }];
                        }
                    };
                    let field_pattern = match field.sub {
                        hew_types::PlanSub::Binding(name) => {
                            (Pattern::Identifier(name), field.span.clone())
                        }
                        hew_types::PlanSub::Wildcard => (Pattern::Wildcard, field.span.clone()),
                        hew_types::PlanSub::Literal(test) => {
                            (test.to_pattern(&field.span), field.span.clone())
                        }
                        hew_types::PlanSub::Nested(_) => {
                            let Some(source_pattern) = source_fields
                                .iter()
                                .find(|source| source.name.name.as_str() == field.name)
                                .and_then(|source| source.pattern.clone())
                            else {
                                let _ = self.lower_expr(value_expr, IntentKind::Consume);
                                self.diagnostics.push(HirDiagnostic::new(
                                    HirDiagnosticKind::CheckerBoundaryViolation {
                                        name: field.name.clone(),
                                        reason: "nested PatternPlan field has no source subpattern"
                                            .into(),
                                    },
                                    field.span.clone(),
                                    "record pattern plan cannot be materialized",
                                ));
                                return vec![HirStmt {
                                    node: self.ids.node(),
                                    kind: HirStmtKind::Expr(self.unsupported_expr(
                                        span.clone(),
                                        "record PatternPlan nested field is missing",
                                    )),
                                    span: span.clone(),
                                }];
                            };
                            source_pattern
                        }
                    };
                    planned_fields.push((field.name, field_ty, field_pattern));
                }

                let rec_val = self.lower_expr(value_expr, IntentKind::Consume);
                if rec_val.ty == ResolvedTy::Never {
                    return vec![HirStmt {
                        node: self.ids.node(),
                        kind: HirStmtKind::Expr(rec_val),
                        span,
                    }];
                }
                let rec_ty = rec_val.ty.clone();
                let mut stmts = Vec::new();
                self.lower_planned_record_pattern_value_into_stmts(
                    planned_fields,
                    rec_val,
                    &rec_ty,
                    &mut stmts,
                    span,
                );
                return stmts;
            }
        }

        // Non-tuple statements: delegate to the single-statement path.
        vec![self.lower_stmt(stmt, span, return_ty)]
    }

    pub(super) fn lower_expression_stmt_kind(&mut self, expr: &Spanned<Expr>) -> HirStmtKind {
        HirStmtKind::Expr(self.lower_expr(expr, IntentKind::Read))
    }

    /// Whether the awaited expression is a suspending `Stream<T>.recv()`.
    pub(super) fn is_stream_recv_await(&self, inner_key: &SpanKey) -> bool {
        matches!(
            self.method_call_rewrites.get(inner_key),
            Some(MethodCallRewrite::RewriteToFunction { descriptor: Some(d), .. })
                if d.is_async_suspending()
                    == Some(hew_types::runtime_call::AsyncSuspendKind::StreamRecv)
        )
    }

    /// Whether the awaited expression is a suspending `Sink<T>.send(x)`.
    pub(super) fn is_stream_send_await(&self, inner_key: &SpanKey) -> bool {
        matches!(
            self.method_call_rewrites.get(inner_key),
            Some(MethodCallRewrite::RewriteToFunction { descriptor: Some(d), .. })
                if d.is_async_suspending()
                    == Some(hew_types::runtime_call::AsyncSuspendKind::SinkSend)
        )
    }

    #[allow(
        clippy::too_many_lines,
        reason = "single large match on stmt variants; splitting would hurt readability"
    )]
    pub(super) fn lower_stmt(
        &mut self,
        stmt: &Stmt,
        span: std::ops::Range<usize>,
        return_ty: ResolvedTy,
    ) -> HirStmt {
        let kind = match stmt {
            Stmt::Let {
                pattern,
                ty,
                value,
                else_block,
            } => {
                if let Some(else_blk) = else_block {
                    if let Some(value_expr) = value {
                        if let Some(stmt) =
                            self.lower_let_else(pattern, value_expr, else_blk, &span)
                        {
                            return stmt;
                        }
                    }
                    // Fail-closed: a let-else with no initializer, or whose
                    // pattern could not be resolved, lowers to an unsupported
                    // marker (diagnostics already pushed by lower_let_else).
                    return HirStmt {
                        node: self.ids.node(),
                        kind: HirStmtKind::Expr(
                            self.unsupported_expr(span.clone(), "let-else lowering"),
                        ),
                        span,
                    };
                }
                if let (Pattern::Wildcard, Some(value_expr)) = (&pattern.0, value.as_ref()) {
                    return HirStmt {
                        node: self.ids.node(),
                        kind: self.lower_expression_stmt_kind(value_expr),
                        span,
                    };
                }
                // `let f = actor |..| { .. }` may name `f` inside its body for
                // recursive self-dispatch (HEW-SPEC §5.9), so the name is bound
                // before the body is lowered; that capture becomes weak.
                //
                if let (
                    Pattern::Identifier(name),
                    Some((Expr::SpawnLambdaActor { .. }, value_span)),
                ) = (&pattern.0, value.as_ref())
                {
                    let binding_ty = self.checked_actor_lambda_handle_ty(value_span);
                    // Pre-bind in the current scope; record the id so
                    // we can detect a self-reference inside the body
                    // walk via builder state.
                    let pre_binding =
                        self.bind_checked(name.to_string(), binding_ty, false, pattern.1.clone());
                    let prior = self
                        .current_actor_self
                        .replace((pre_binding.id, name.to_string()));
                    let lowered_value = self.lower_expr(
                        value.as_ref().expect("value Some checked above"),
                        IntentKind::Consume,
                    );
                    self.current_actor_self = prior;
                    return HirStmt {
                        node: self.ids.node(),
                        kind: HirStmtKind::Let(pre_binding, Some(lowered_value)),
                        span,
                    };
                }
                let value = value
                    .as_ref()
                    .map(|expr| self.lower_expr(expr, IntentKind::Consume));
                let binding_ty = ty.as_ref().map_or_else(
                    || {
                        value
                            .as_ref()
                            .expect("checked valueless binding requires a declared type")
                            .ty
                            .clone()
                    },
                    |ty| self.lower_type(ty),
                );
                let name = self
                    .pattern_name(pattern)
                    .unwrap_or_else(|| "_".to_string());
                let binding = self.bind_checked(name, binding_ty, false, pattern.1.clone());
                HirStmtKind::Let(binding, value)
            }
            Stmt::Var {
                name, ty, value, ..
            } => {
                let value = value
                    .as_ref()
                    .map(|expr| self.lower_expr(expr, IntentKind::Consume));
                let binding_ty = ty.as_ref().map_or_else(
                    || {
                        value
                            .as_ref()
                            .expect("checked valueless binding requires a declared type")
                            .ty
                            .clone()
                    },
                    |ty| self.lower_type(ty),
                );
                let binding = self.bind_checked(name.to_string(), binding_ty, true, span.clone());
                HirStmtKind::Let(binding, value)
            }
            Stmt::Assign { target, op, value } => {
                if let Some(op) = op {
                    self.lower_compound_assignment(target, *op, value, &span)
                } else if let Some(assignment) = self.lower_index_assignment(target, value, &span) {
                    assignment
                } else {
                    let first_store = self.first_stores.contains(&self.mk_key(&target.1));
                    let target = self.lower_expr(target, IntentKind::Modify);
                    if target.ty == ResolvedTy::Never {
                        HirStmtKind::Expr(target)
                    } else {
                        let value = self.lower_expr(value, IntentKind::Consume);
                        if value.ty == ResolvedTy::Never {
                            self.store_diverging_value(target, value, &span)
                        } else {
                            HirStmtKind::Assign {
                                compound: None,
                                target,
                                value: Box::new(value),
                                first_store,
                            }
                        }
                    }
                }
            }
            Stmt::Expression(expr) => self.lower_expression_stmt_kind(expr),
            Stmt::Return(value) => {
                let return_ty = self.current_return_type.clone().unwrap_or(return_ty);
                if let Some(value) = value {
                    let expr = self.lower_expr(value, IntentKind::Consume);
                    if expr.ty == ResolvedTy::Never {
                        return HirStmt {
                            node: self.ids.node(),
                            kind: HirStmtKind::Expr(expr),
                            span,
                        };
                    }
                    let expr = self.apply_result_return_coercion(expr, &span);
                    // TI-5 escape check: a `Task<T>` value must not escape via
                    // return, whether the type was user-written or inferred. The
                    // `lower_type` wall blocks user-written `Task<T>` annotations;
                    // this check closes the inferred-escape path.
                    if matches!(expr.ty, ResolvedTy::Task(_)) {
                        self.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::TaskCannotEscape,
                            value.1.clone(),
                            "a `Task<T>` handle cannot escape via `return`; \
                             await it inside the `scope{}` body with `await name`",
                        ));
                    } else if expr.ty != return_ty
                        && return_ty != ResolvedTy::Unit
                        && !(expr.ty.to_ty().contains_callable()
                            && hew_types::unify::coerce(
                                &mut hew_types::ty::Substitution::new(),
                                &return_ty.to_ty(),
                                &expr.ty.to_ty(),
                            )
                            .is_ok())
                    {
                        self.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::ReturnTypeMismatch {
                                expected: return_ty,
                                actual: expr.ty.clone(),
                            },
                            value.1.clone(),
                            "return expression type differs from function return annotation",
                        ));
                    }
                    HirStmtKind::Return {
                        value: Some(expr),
                        site: Some(self.ids.site()),
                    }
                } else {
                    let value = self
                        .result_return_coercions
                        .contains_key(&self.mk_key(&span))
                        .then(|| {
                            let value = self.make_unit_expr(span.clone());
                            self.apply_result_return_coercion(value, &span)
                        });
                    HirStmtKind::Return {
                        value,
                        site: Some(self.ids.site()),
                    }
                }
            }
            Stmt::If {
                condition,
                then_block,
                else_block,
            } => {
                // Lower a statement-position `if` to `HirStmtKind::Expr` so
                // that sub-expression walkers (e.g. emit-cycle detection) can
                // descend into the branches.  An `else if` chain lowers the
                // nested `if` recursively.
                let lowered_condition = self.lower_expr(condition, IntentKind::Read);
                let then_close = if else_block.is_none() {
                    self.closing_brace_span(&span)
                } else {
                    self.block_exit_anchor_span(then_block)
                };
                let then_hir_block =
                    self.lower_block_with_close(then_block, &ResolvedTy::Unit, then_close);
                let then_ty = then_hir_block.ty.clone();
                let then_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: then_ty.clone(),
                    intent: IntentKind::Read,
                    kind: HirExprKind::Block(then_hir_block),
                    span: span.clone(),
                };
                let else_expr = else_block.as_ref().and_then(|eb| {
                    if eb.is_if {
                        // Any outcome other than `Expr` was already diagnosed.
                        if let Some(inner) = &eb.if_stmt {
                            let inner_hir =
                                self.lower_stmt(&inner.0, inner.1.clone(), ResolvedTy::Unit);
                            match inner_hir.kind {
                                HirStmtKind::Expr(expr) => Some(Box::new(expr)),
                                _ => Some(Box::new(self.unsupported_expr(
                                    inner.1.clone(),
                                    "else-if chain produced non-expression HIR",
                                ))),
                            }
                        } else {
                            None
                        }
                    } else if let Some(block) = &eb.block {
                        let close = self.closing_brace_span(&span);
                        let hir_block =
                            self.lower_block_with_close(block, &ResolvedTy::Unit, close);
                        let else_ty = hir_block.ty.clone();
                        Some(Box::new(HirExpr {
                            node: self.ids.node(),
                            site: self.ids.site(),
                            ty: else_ty.clone(),
                            intent: IntentKind::Read,
                            kind: HirExprKind::Block(hir_block),
                            span: span.clone(),
                        }))
                    } else {
                        None
                    }
                });
                let if_ty = if_branch_result_ty(&then_ty, else_expr.as_ref().map(|e| &e.ty));
                let if_ty = self.callable_join_type(&span, if_ty);
                let if_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: if_ty.clone(),
                    intent: IntentKind::Read,
                    kind: HirExprKind::If {
                        condition: Box::new(lowered_condition),
                        then_expr: Box::new(then_expr),
                        else_expr,
                    },
                    span: span.clone(),
                };
                HirStmtKind::Expr(self.stop_at_divergence(if_expr))
            }
            Stmt::While {
                label,
                condition,
                body,
                ..
            } => {
                // `while cond { body }` — lowered to a HIR `While` expression
                // so that MIR can build the header/body/exit CFG shape.
                let cond_hir = self.lower_expr(condition, IntentKind::Read);
                let close = self.closing_brace_span(&span);
                let body_block = self.lower_block_with_close(body, &ResolvedTy::Unit, close);
                let while_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: ResolvedTy::Unit,
                    intent: IntentKind::Read,
                    kind: HirExprKind::While {
                        label: label.map(|ident| ident.to_string()),
                        condition: Box::new(cond_hir),
                        body: body_block,
                    },
                    span: span.clone(),
                };
                HirStmtKind::Expr(self.stop_at_divergence(while_expr))
            }
            Stmt::WhileLet {
                label,
                conditions,
                body,
            } => {
                // `while <condition> { body }` with a `let` operand is a bare
                // loop whose every iteration re-evaluates the condition and
                // breaks on the fallthrough arm. `break` and `continue` inside
                // `body` target this loop, and the arm body's scope gives
                // per-iteration defer cleanup.
                let body_span = span.clone();
                let match_expr = self.lower_condition_chain(
                    conditions,
                    body,
                    &body_span,
                    ConditionFallthrough::Break,
                    &ResolvedTy::Unit,
                    &span,
                );
                let loop_body = HirBlock {
                    node: self.ids.node(),
                    scope: self.ids.scope(),
                    statements: vec![HirStmt {
                        node: self.ids.node(),
                        kind: HirStmtKind::Expr(match_expr),
                        span: span.clone(),
                    }],
                    tail: None,
                    ty: ResolvedTy::Unit,
                    span: span.clone(),
                    exit: None,
                    continues: false,
                };
                let loop_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: ResolvedTy::Unit,
                    intent: IntentKind::Read,
                    kind: HirExprKind::Loop {
                        label: label.map(|ident| ident.to_string()),
                        body: loop_body,
                    },
                    span: span.clone(),
                };
                HirStmtKind::Expr(loop_expr)
            }
            Stmt::For {
                label,
                pattern,
                iterable,
                body,
            } => {
                let kind = self.lower_for_iter_desugar(
                    pattern,
                    iterable,
                    body,
                    label.map(|label| label.to_string()).as_ref(),
                    span.clone(),
                );
                let for_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: ResolvedTy::Unit,
                    intent: IntentKind::Read,
                    kind,
                    span: span.clone(),
                };
                HirStmtKind::Expr(for_expr)
            }
            Stmt::Match { scrutinee, arms } => {
                let (kind, ty) = self.lower_match_expr(scrutinee, arms, &span);
                let match_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty,
                    intent: IntentKind::Read,
                    kind,
                    span: span.clone(),
                };
                HirStmtKind::Expr(match_expr)
            }
            Stmt::Defer {
                body: body_expr,
                failure_only,
            } => {
                self.defer_body_depth += 1;
                let body = self.lower_expr(body_expr, IntentKind::Read);
                self.defer_body_depth -= 1;
                HirStmtKind::Defer {
                    body: Box::new(body),
                    scope_id: self.current_scope_id,
                    failure_only: *failure_only,
                }
            }
            Stmt::Loop { label, body } => {
                // A loop with no reachable `break` is `Never`, so it unifies
                // with the other branch of an `if` or `match`.
                let loop_ty = if hew_parser::loop_body_has_break(body, *label) {
                    ResolvedTy::Unit
                } else {
                    ResolvedTy::Never
                };
                let close = self.closing_brace_span(&span);
                let body_block = self.lower_block_with_close(body, &ResolvedTy::Unit, close);
                let loop_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: loop_ty,
                    intent: IntentKind::Read,
                    kind: HirExprKind::Loop {
                        label: label.map(|ident| ident.to_string()),
                        body: body_block,
                    },
                    span: span.clone(),
                };
                HirStmtKind::Expr(loop_expr)
            }
            Stmt::Break { label } => {
                let break_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: ResolvedTy::Never,
                    intent: IntentKind::Read,
                    kind: HirExprKind::Break {
                        label: label.map(|ident| ident.to_string()),
                    },
                    span: span.clone(),
                };
                HirStmtKind::Expr(break_expr)
            }
            Stmt::Continue { label } => {
                // `continue;` / `continue @label;` — next iteration of the
                // innermost enclosing loop, or of the nearest enclosing loop
                // with the requested label.
                let continue_expr = HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: ResolvedTy::Never,
                    intent: IntentKind::Read,
                    kind: HirExprKind::Continue {
                        label: label.map(|ident| ident.to_string()),
                    },
                    span: span.clone(),
                };
                HirStmtKind::Expr(continue_expr)
            }
            Stmt::IfLet {
                conditions,
                body,
                else_body,
            } => {
                // A pattern condition in statement position — result type is
                // always Unit. The chain lowers to nested matches and boolean
                // branches; `lower_condition_chain` is the one authority.
                let body_span = span.clone();
                let if_let_expr = self.lower_condition_chain(
                    conditions,
                    body,
                    &body_span,
                    ConditionFallthrough::Else(else_body.as_deref()),
                    &ResolvedTy::Unit,
                    &span,
                );
                HirStmtKind::Expr(if_let_expr)
            }
        };
        HirStmt {
            node: self.ids.node(),
            kind,
            span,
        }
    }

    /// Lower a `let ... else` whose names read the scrutinee where it lies,
    /// with the rest of its block, as the `match` it stands for:
    /// `match scrutinee { PAT => { rest }, _ => <else> }`. The scrutinee stays
    /// borrowed for as long as the names are in scope.
    ///
    /// Returns `None` for any other statement, including a `let ... else` that
    /// takes what it binds; [`Self::lower_let_else`] lowers that one.
    fn lower_lent_let_else(
        &mut self,
        stmt: &Stmt,
        span: &Span,
        rest: &[Spanned<Stmt>],
        tail: Option<&Spanned<Expr>>,
        expected_ty: &ResolvedTy,
        close: Option<&Span>,
    ) -> Option<HirExpr> {
        let Stmt::Let {
            pattern,
            value: Some(scrutinee_expr),
            else_block: Some(else_block),
            ..
        } = stmt
        else {
            return None;
        };
        let leaves = flatten_or_pattern(pattern);
        let lends = leaves.iter().all(|leaf| {
            self.pattern_resolutions
                .get(&self.mk_key(&leaf.1))
                .is_some_and(|arm| arm.scrutinee_read == hew_types::ScrutineeRead::Borrow)
        });
        if !lends {
            return None;
        }
        let extent = items_extent(rest, tail);
        let body_span = if extent.is_empty() {
            span.end..span.end
        } else {
            extent
        };
        let arms: Vec<PatternArm<'_>> = leaves
            .into_iter()
            .map(|leaf| PatternArm {
                pattern: leaf,
                guard: None,
                body: PatternArmBody::Rest {
                    stmts: rest,
                    tail,
                    expected_ty,
                    close: close.cloned(),
                    span: body_span.clone(),
                },
            })
            .collect();
        let scrutinee_hir = self.lower_expr(scrutinee_expr, self.scrutinee_intent(&arms));
        let lowered = self.lower_pattern_arms(&scrutinee_hir, &arms, expected_ty);
        let whole = span.start..body_span.end;
        let else_close = self.closing_brace_span(span);
        let else_hir_block = self.lower_block_with_close(else_block, expected_ty, else_close);
        let Some((hir_arms, result_ty)) = lowered else {
            return Some(self.unsupported_expr(whole, "let-else lowering"));
        };
        let result_ty = result_ty.unwrap_or_else(|| {
            if hir_arms.iter().all(|arm| arm.body.ty == ResolvedTy::Never) {
                ResolvedTy::Never
            } else {
                ResolvedTy::Unit
            }
        });
        let fallthrough = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: else_hir_block.ty.clone(),
            intent: IntentKind::Read,
            kind: HirExprKind::Block(else_hir_block),
            span: span.clone(),
        };
        Some(self.pattern_conditional_match(
            scrutinee_hir,
            hir_arms,
            fallthrough,
            &result_ty,
            &whole,
        ))
    }

    /// Lower `let PAT = scrutinee else { .. };` as
    /// `let tmp = match scrutinee { PAT => <bindings>, _ => <else> };`, then
    /// destructure `tmp` into bindings in the enclosing scope. `<bindings>`
    /// is packed by [`Self::pack_arm_bindings`]. The checker has proven the
    /// else block diverges.
    pub(super) fn lower_let_else(
        &mut self,
        pattern: &Spanned<Pattern>,
        scrutinee_expr: &Spanned<Expr>,
        else_block: &Block,
        span: &Span,
    ) -> Option<HirStmt> {
        let pattern_span = pattern.1.clone();
        let arms: Vec<PatternArm<'_>> = flatten_or_pattern(pattern)
            .into_iter()
            .map(|leaf| PatternArm {
                pattern: leaf,
                guard: None,
                body: PatternArmBody::Bindings(pattern_span.clone()),
            })
            .collect();
        let scrutinee_hir = self.lower_expr(scrutinee_expr, self.scrutinee_intent(&arms));
        if scrutinee_hir.ty == ResolvedTy::Never {
            return Some(HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Expr(scrutinee_hir),
                span: span.clone(),
            });
        }

        // `block_result_ty` only matters to `PatternArmBody::Condition`; our
        // synthesized arms carry `Bindings`, which ignores it.
        let Some((hir_arms, result_ty)) =
            self.lower_pattern_arms(&scrutinee_hir, &arms, &ResolvedTy::Unit)
        else {
            let _ = self.lower_block(else_block, &ResolvedTy::Unit);
            return None;
        };

        // `lower_pattern_arms`'s inference skips `Unit`-typed arms, which is
        // exactly the "no bindings" shape here, so the fallback is correct.
        let packed_ty = result_ty.unwrap_or(ResolvedTy::Unit);

        // Every or-pattern leaf binds the same names (the checker requires
        // it for the shared body to type-check), so any arm's expanded
        // binding list names the escaping shape; sort by name to match
        // `pack_arm_bindings`. The arm owns aggregate projections separately
        // from its body so guards and escaping bindings consume the same facts.
        let mut escapees: Vec<(String, ResolvedTy, Span)> = expand_arm_bindings(
            &hir_arms[0].bindings,
            &hir_arms[0].payload_variant_predicates,
            &hir_arms[0].pattern_bindings,
        )
        .into_iter()
        .map(|(name, _, ty, span)| (name, ty, span))
        .collect();
        escapees.sort_by(|a, b| a.0.cmp(&b.0));

        let close = self.closing_brace_span(span);
        let else_hir_block = self.lower_block_with_close(else_block, &packed_ty, close);
        let else_ty = else_hir_block.ty.clone();
        let fallthrough = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: else_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::Block(else_hir_block),
            span: span.clone(),
        };

        let match_expr =
            self.pattern_conditional_match(scrutinee_hir, hir_arms, fallthrough, &packed_ty, span);

        if !escapees.is_empty() {
            self.pattern_scopes
                .continuations
                .insert(match_expr.site, self.ids.scope());
        }
        let kind = match escapees.len() {
            0 => HirStmtKind::Expr(match_expr),
            1 => {
                let (name, ty, binding_span) =
                    escapees.into_iter().next().expect("checked len == 1");
                let bound = self.bind_checked(name, ty, false, binding_span);
                HirStmtKind::Let(bound, Some(match_expr))
            }
            _ => {
                let fields = escapees
                    .into_iter()
                    .enumerate()
                    .map(|(idx, (name, ty, binding_span))| HirDestructureField {
                        selector: HirDestructureSelector::Tuple(
                            u32::try_from(idx).expect("let-else binding count exceeds u32::MAX"),
                        ),
                        binding: Some(self.bind_checked(name, ty, false, binding_span)),
                        nested: false,
                    })
                    .collect();
                HirStmtKind::Destructure {
                    value: match_expr,
                    fields,
                }
            }
        };

        Some(HirStmt {
            node: self.ids.node(),
            kind,
            span: span.clone(),
        })
    }

    /// An indexed write is the mutation selected by the checker at its target
    /// span. Reuse ordinary collection-call lowering so replacement ownership
    /// and argument evaluation agree with the method spelling.
    pub(super) fn lower_index_assignment(
        &mut self,
        target: &Spanned<Expr>,
        value: &Spanned<Expr>,
        span: &Span,
    ) -> Option<HirStmtKind> {
        let key = self.mk_key(&target.1);
        if self.assign_target_kinds.get(&key) != Some(&AssignTargetKind::Index) {
            return None;
        }
        let Expr::Index { object, index } = &target.0 else {
            return None;
        };
        let family = self
            .resolved_calls
            .get(&key)
            .and_then(|resolved| match resolved.target {
                CallTarget::RuntimeCollection(method) => method.runtime_family(),
                _ => None,
            });
        let family = family?;
        let receiver = self.lower_expr(object, IntentKind::Read);
        let index = self.lower_expr(index, IntentKind::Read);
        let replacement = self.lower_expr(value, IntentKind::Read);
        let kind = self.collection_call_kind(
            family,
            vec![receiver, index, replacement],
            &ResolvedTy::Unit,
            span,
        );
        let write = self.make_expr(kind, ResolvedTy::Unit, IntentKind::Read, span.clone());
        Some(HirStmtKind::Expr(self.stop_at_divergence(write)))
    }

    pub(super) fn lower_compound_assignment(
        &mut self,
        target: &Spanned<Expr>,
        op: CompoundAssignOp,
        value: &Spanned<Expr>,
        span: &Span,
    ) -> HirStmtKind {
        let target_write = self.lower_expr(target, IntentKind::Modify);
        if target_write.ty == ResolvedTy::Never {
            return HirStmtKind::Expr(target_write);
        }
        let rhs = self.lower_expr(value, IntentKind::Read);
        if rhs.ty == ResolvedTy::Never {
            return self.store_diverging_value(target_write, rhs, span);
        }
        let mut base = &target_write;
        while let HirExprKind::FieldAccess { object, .. }
        | HirExprKind::TupleIndex { tuple: object, .. }
        | HirExprKind::SubsumedValue { source: object } = &base.kind
        {
            base = object;
        }
        // BorrowedIndex describes the read policy of an affine element.
        // A compound write still opens that slot and evaluates its index once.
        let indexed = matches!(
            base.kind,
            HirExprKind::Index { .. } | HirExprKind::BorrowedIndex { .. }
        );
        if !indexed && target_write.ty == ResolvedTy::String && op == CompoundAssignOp::Add {
            let kind = self.collection_call_kind(
                hew_types::RuntimeCallFamily::StringAppend,
                vec![target_write, rhs],
                &ResolvedTy::Unit,
                span,
            );
            return HirStmtKind::Expr(self.make_expr(
                kind,
                ResolvedTy::Unit,
                IntentKind::Read,
                span.clone(),
            ));
        }
        let op = op.binary();
        let dispatch = self.arithmetic_dispatch.get(&self.mk_key(span)).copied();
        let (compound, value) = if indexed {
            (Some(crate::HirCompoundOp { op, dispatch }), rhs)
        } else {
            let read = self.lower_expr(target, IntentKind::Read);
            let ty = read.ty.clone();
            (
                None,
                self.make_expr(
                    HirExprKind::Binary {
                        first: Box::new(read),
                        steps: vec![crate::HirBinaryStep {
                            op,
                            dispatch,
                            right: rhs,
                            result: None,
                        }],
                    },
                    ty,
                    IntentKind::Consume,
                    span.clone(),
                ),
            )
        };
        HirStmtKind::Assign {
            compound,
            target: target_write,
            value: Box::new(value),
            first_store: false,
        }
    }

    /// Turn an inclusive slice bound into the exclusive one HIR carries.
    ///
    /// `xs[a..=b]` is `xs[a..b + 1]`; the added checked arithmetic traps on
    /// overflow, and the bounds check downstream is then the single one the
    /// exclusive form already performs.
    pub(super) fn exclusive_slice_bound(&mut self, bound: HirExpr, span: &Span) -> HirExpr {
        let ty = bound.ty.clone();
        let one = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ty.clone(),
            intent: IntentKind::Read,
            kind: HirExprKind::Literal(HirLiteral::Integer(1)),
            span: span.clone(),
        };
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty,
            intent: IntentKind::Read,
            kind: HirExprKind::binary(bound, BinaryOp::Add, one),
            span: span.clone(),
        }
    }
}
