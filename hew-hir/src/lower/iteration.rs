//! Iterator shapes, `for` loop desugaring and range adapters.

use super::*;

impl LowerCtx<'_> {
    pub(super) fn make_range_value(
        &mut self,
        start: HirExpr,
        end: HirExpr,
        inclusive: bool,
        span: Span,
    ) -> HirExpr {
        let ty = ResolvedTy::Named {
            head: hew_types::TypeHead::Builtin(BuiltinType::Range),
            args: vec![start.ty.clone()],
            is_opaque: false,
        };
        self.make_expr(
            HirExprKind::RangeValue {
                start: Box::new(start),
                end: Box::new(end),
                inclusive,
            },
            ty,
            IntentKind::Read,
            span,
        )
    }
    /// A call of a checker-selected impl method on its receiver alone.
    fn make_direct_method_call(
        &mut self,
        target: CallTarget,
        callee_name: String,
        receiver: HirExpr,
        ret_ty: &ResolvedTy,
        span: Span,
    ) -> HirExpr {
        let resolved_ref = self
            .fn_registry
            .get(&callee_name)
            .map_or(ResolvedRef::Unresolved, |entry| ResolvedRef::Item(entry.id));
        let callee_ty = ResolvedTy::Function {
            capabilities: hew_types::CallableCapabilities::FUNCTION_ITEM,
            params: Vec::new(),
            ret: Box::new(ret_ty.clone()),
        };
        let callee = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: callee_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::BindingRef {
                name: callee_name,
                resolved: resolved_ref,
            },
            span: span.clone(),
        };
        let site = self.ids.site();
        HirExpr {
            node: self.ids.node(),
            site,
            ty: ret_ty.clone(),
            intent: IntentKind::Read,
            kind: HirExprKind::Call {
                target,
                callee: Box::new(callee),
                args: vec![receiver],
                evaluation_order: Vec::new(),
            },
            span,
        }
    }

    fn checked_for_type(&mut self, ty: &Ty, role: &str, span: &Span) -> Option<ResolvedTy> {
        match self.checked_fact_type(ty) {
            Ok(resolved) => Some(resolved),
            Err(error) => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: format!("for loop {role}"),
                        reason: error.to_string(),
                    },
                    span.clone(),
                    "checked iterator type failed boundary conversion",
                ));
                None
            }
        }
    }

    /// Lower the checker's selected implicit call without replaying lookup or
    /// attaching a synthetic call to an authored expression span.
    fn lower_checked_for_call(
        &mut self,
        call: &hew_types::CheckedForMethod,
        mut receiver: HirExpr,
        span: &Span,
    ) -> Option<HirExpr> {
        let ret_ty = self.checked_for_type(&call.return_type, "call result", span)?;
        if let CallTarget::DynamicVtable {
            declaring_trait,
            method,
            slot,
        } = call.target
        {
            let vtable_slot = (declaring_trait, method, slot);
            return Some(self.lower_for_vtable_call(call, receiver, vtable_slot, ret_ty, span));
        }
        receiver.intent = if call.requires_mutable_receiver || call.consumes_receiver {
            IntentKind::Consume
        } else {
            IntentKind::Read
        };
        let receiver_ty = receiver.ty.clone();
        let kind = if let Some(receiver_type_param) = call.receiver_parameter {
            let trait_args = call
                .trait_args
                .iter()
                .map(|ty| self.checked_for_type(ty, "trait argument", span))
                .collect::<Option<Vec<_>>>()?;
            if call.requires_mutable_receiver {
                HirExprKind::VarSelfMethodCall {
                    receiver_update: call.receiver_update,
                    receiver: Box::new(receiver),
                    call_target: call.target.clone(),
                    target: HirVarSelfMethodTarget::StaticTrait {
                        receiver_type_param,
                        trait_args,
                    },
                    args: Vec::new(),
                    evaluation_order: Vec::new(),
                    ret_ty: ret_ty.clone(),
                    receiver_ty: receiver_ty.clone(),
                }
            } else {
                self.make_static_trait_dispatch_call(
                    crate::StaticTraitSelf::Receiver(Box::new(receiver)),
                    trait_args,
                    call.target.clone(),
                    receiver_type_param,
                    LoweredCallArgs {
                        args: Vec::new(),
                        evaluation_order: Vec::new(),
                    },
                    ret_ty.clone(),
                    span,
                )
            }
        } else {
            let hew_types::CallTarget::ImplMethod(declaration) = call.target else {
                return None;
            };
            let symbol = self.registered_impl_method_symbol(declaration)?;
            let type_args = call
                .impl_args
                .iter()
                .map(|ty| self.checked_for_type(ty, "impl argument", span))
                .collect::<Option<Vec<_>>>()?;
            let result = if call.requires_mutable_receiver {
                self.make_expr(
                    HirExprKind::VarSelfMethodCall {
                        receiver_update: call.receiver_update,
                        receiver: Box::new(receiver),
                        call_target: call.target.clone(),
                        target: HirVarSelfMethodTarget::Direct,
                        args: Vec::new(),
                        evaluation_order: Vec::new(),
                        ret_ty: ret_ty.clone(),
                        receiver_ty,
                    },
                    ret_ty,
                    IntentKind::Read,
                    span.clone(),
                )
            } else {
                self.make_direct_method_call(
                    call.target.clone(),
                    symbol,
                    receiver,
                    &ret_ty,
                    span.clone(),
                )
            };
            if !type_args.is_empty() {
                self.call_site_type_args.insert(result.site, type_args);
            }
            return Some(result);
        };
        Some(self.make_expr(kind, ret_ty, IntentKind::Read, span.clone()))
    }

    fn lower_for_vtable_call(
        &mut self,
        call: &hew_types::CheckedForMethod,
        mut receiver: HirExpr,
        (declaring_trait, method, slot): (hew_types::DefId, hew_types::DefId, u32),
        ret_ty: ResolvedTy,
        span: &Span,
    ) -> HirExpr {
        receiver.intent = if call.consumes_receiver {
            IntentKind::Consume
        } else {
            IntentKind::Read
        };
        let kind = HirExprKind::CallDynMethod {
            receiver: Box::new(receiver),
            target: call.target.clone(),
            trait_name: self.defs.path(declaring_trait).to_string(),
            method_name: self.defs.name(method).to_string(),
            slot,
            args: Vec::new(),
            evaluation_order: Vec::new(),
            ret_ty: ret_ty.clone(),
            signature: Box::new(hew_types::FnSig {
                return_type: call.return_type.clone(),
                requires_mutable_receiver: call.requires_mutable_receiver,
                consumes_receiver: call.consumes_receiver,
                receiver_update: call.receiver_update,
                ..hew_types::FnSig::default()
            }),
        };
        self.make_expr(kind, ret_ty, IntentKind::Read, span.clone())
    }

    /// Whether an expression is a re-readable *place* — an identifier, or a
    /// field/sequence-index projection rooted in a place.
    ///
    /// Slices (`xs[a..b]`), `HashMap` indexing (`m[k]`),
    /// and `Index::at` trait/dyn rewrites produce fresh values rather
    /// than borrowing a slot, so they are excluded and evaluated once into a
    /// temp by callers instead.
    pub(super) fn for_in_iterable_is_place(&self, expr: &Spanned<Expr>) -> bool {
        hew_parser::stack::ensure_sufficient_stack(|| self.for_in_iterable_is_place_inner(expr))
    }

    fn for_in_iterable_is_place_inner(&self, expr: &Spanned<Expr>) -> bool {
        match &expr.0 {
            Expr::Ident(_) => true,
            Expr::FieldAccess { object, .. } => self.for_in_iterable_is_place(object),
            Expr::Index { object, index } => {
                if matches!(index.0, Expr::Range { .. }) {
                    return false;
                }
                let key = self.mk_key(&expr.1);
                if self.method_call_rewrites.contains_key(&key)
                    || self.dyn_trait_method_calls.contains_key(&key)
                {
                    return false;
                }
                let obj_key = self.mk_key(&object.1);
                let is_hashmap = self.checked_resolved_type(&obj_key).is_some_and(|ty| {
                    matches!(
                        ty.as_ref(),
                        ResolvedTy::Named {
                            head: hew_types::TypeHead::Builtin(BuiltinType::HashMap),
                            ..
                        }
                    )
                }) || self.checked_expr_type(&obj_key).is_some_and(|ty| {
                    matches!(
                        ty.as_ref(),
                        hew_types::Ty::Named {
                            head: hew_types::TypeHead::Builtin(BuiltinType::HashMap),
                            ..
                        }
                    )
                });
                !is_hashmap && self.for_in_iterable_is_place(object)
            }
            _ => false,
        }
    }

    /// Evaluate a place's index operands once, ahead of the place's reads.
    ///
    /// A place source is re-read at each use (length, walk, element) rather
    /// than bound to a temp, because a `Read`-load of an owned place would give
    /// the temp a second owner of the same heap. Only the projection chain is
    /// re-readable, though: an index such as `xs[idx()]` is an arbitrary
    /// expression and must run exactly once. Because place indexing is limited
    /// to sequences whose index is a `BitCopy` integer, each non-literal index
    /// operand is lowered here into an eval-once temp, and every later
    /// lowering of that operand's span reads the temp instead.
    ///
    /// Returns the keys to pass to [`Self::release_place_operands`] once every
    /// read of the place has been lowered.
    pub(super) fn hoist_place_operands(
        &mut self,
        place: &Spanned<Expr>,
        statements: &mut Vec<HirStmt>,
    ) -> Vec<SpanKey> {
        let mut keys = Vec::new();
        self.hoist_place_operands_into(place, statements, &mut keys);
        keys
    }

    fn hoist_place_operands_into(
        &mut self,
        place: &Spanned<Expr>,
        statements: &mut Vec<HirStmt>,
        keys: &mut Vec<SpanKey>,
    ) {
        hew_parser::stack::ensure_sufficient_stack(|| match &place.0 {
            Expr::FieldAccess { object, .. } => {
                self.hoist_place_operands_into(object, statements, keys);
            }
            Expr::Index { object, index } => {
                self.hoist_place_operands_into(object, statements, keys);
                self.hoist_place_operand(index, statements, keys);
            }
            _ => {}
        });
    }

    fn hoist_place_operand(
        &mut self,
        operand: &Spanned<Expr>,
        statements: &mut Vec<HirStmt>,
        keys: &mut Vec<SpanKey>,
    ) {
        if matches!(operand.0, Expr::Literal(_)) {
            return;
        }
        let value = self.lower_expr(operand, IntentKind::Read);
        let name = format!("__hew_place_operand_{}", self.ids.binding().0);
        let binding = self.bind(name, value.ty.clone(), false, operand.1.clone());
        statements.push(HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(binding.clone(), Some(value)),
            span: operand.1.clone(),
        });
        let key = self.mk_key(&operand.1);
        self.hoisted_place_operands.insert(key.clone(), binding);
        keys.push(key);
    }

    /// End the substitution [`Self::hoist_place_operands`] began.
    pub(super) fn release_place_operands(&mut self, keys: Vec<SpanKey>) {
        for key in keys {
            self.hoisted_place_operands.remove(&key);
        }
    }

    /// The eval-once temp standing in for a hoisted place operand, if any.
    pub(super) fn hoisted_place_operand(&mut self, span: &Span) -> Option<HirExpr> {
        let binding = self.hoisted_place_operands.get(&self.mk_key(span))?.clone();
        Some(self.make_binding_ref(
            binding.name.clone(),
            binding.id,
            binding.ty.clone(),
            IntentKind::Read,
            span.clone(),
        ))
    }

    /// Advance the private byte offset before user code, including a labelled
    /// continue or a suspension. The captured string and its byte length stay
    /// fixed for the entire loop.
    fn string_loop_step(
        &mut self,
        container: HirExpr,
        cursor: &HirBinding,
        element: HirBinding,
        span: &Span,
    ) -> [HirStmt; 2] {
        let ty = ResolvedTy::Tuple(vec![ResolvedTy::Char, ResolvedTy::I64]);
        let offset = self.synthetic_binding_ref(&cursor.name, cursor.id, ResolvedTy::I64, span);
        let kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::StringCursorStep,
            vec![container, offset],
            &ty,
            span,
        );
        let step = self.make_expr(kind, ty, IntentKind::Read, span.clone());
        let next_name = format!("__hew_for_next_byte_{}", cursor.id.0);
        let next = self.bind(next_name, ResolvedTy::I64, false, span.clone());
        let next_byte = self.synthetic_binding_ref(&next.name, next.id, ResolvedTy::I64, span);
        let destructure = HirStmt {
            node: self.ids.node(),
            span: span.clone(),
            kind: HirStmtKind::Destructure {
                value: step,
                fields: vec![
                    HirDestructureField {
                        selector: HirDestructureSelector::Tuple(0),
                        binding: Some(element),
                        nested: false,
                    },
                    HirDestructureField {
                        selector: HirDestructureSelector::Tuple(1),
                        binding: Some(next),
                        nested: false,
                    },
                ],
            },
        };
        let target = self.make_binding_ref(
            cursor.name.clone(),
            cursor.id,
            ResolvedTy::I64,
            IntentKind::Modify,
            span.clone(),
        );
        let advance = HirStmt {
            node: self.ids.node(),
            span: span.clone(),
            kind: HirStmtKind::Assign {
                compound: None,
                target,
                value: Box::new(next_byte),
                first_store: false,
            },
        };
        [destructure, advance]
    }

    /// Bind a sequence once and walk its elements. A string advances a private
    /// UTF-8 byte cursor; fixed-width sequences use the range index directly.
    #[expect(
        clippy::too_many_lines,
        clippy::too_many_arguments,
        reason = "one linear expansion: source temp, length, counter, element binding and loop"
    )]
    pub(super) fn lower_for_sequence_index_desugar(
        &mut self,
        sequence: HirExpr,
        element: (&str, &Spanned<Pattern>, &ResolvedTy),
        body: &Block,
        label: Option<&String>,
        span: Span,
        source: (&Span, Option<&Spanned<Expr>>),
        strategy: (hew_types::RuntimeCallFamily, bool),
    ) -> HirExprKind {
        let (var_name, pattern, element_ty) = element;
        let pattern_span = &pattern.1;
        let (length_family, borrowed) = strategy;
        let (iterable_span, place_source) = source;
        let element_ty = element_ty.clone();
        let sequence_ty = sequence.ty.clone();
        let string = length_family == hew_types::RuntimeCallFamily::StringByteLen;

        self.push_scope();
        let block_scope = self.ids.scope();

        let mut statements = Vec::new();
        let mut sequence_ref: Option<(String, BindingId)> = None;
        // A re-read place still evaluates its index operands only once.
        let hoisted = match place_source {
            Some(place) => self.hoist_place_operands(place, &mut statements),
            None => Vec::new(),
        };
        let length_receiver = if let Some(place) = place_source {
            self.lower_expr(place, IntentKind::Read)
        } else {
            let sequence_name = format!("__hew_for_seq_{}", self.ids.binding().0);
            let sequence_binding = self.bind(
                sequence_name.clone(),
                sequence_ty.clone(),
                false,
                iterable_span.clone(),
            );
            let sequence_id = sequence_binding.id;
            statements.push(HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Let(sequence_binding, Some(sequence)),
                span: iterable_span.clone(),
            });
            sequence_ref = Some((sequence_name.clone(), sequence_id));
            self.make_binding_ref(
                sequence_name,
                sequence_id,
                sequence_ty.clone(),
                IntentKind::Read,
                iterable_span.clone(),
            )
        };
        // A walk that lends elements from a place holds it for the whole loop.
        let walks = match place_source {
            Some(place) if borrowed && !string => {
                Some(Box::new(self.lower_expr(place, IntentKind::Read)))
            }
            _ => None,
        };
        let length_kind = self.collection_call_kind(
            length_family,
            vec![length_receiver],
            &ResolvedTy::I64,
            iterable_span,
        );
        let length = self.make_expr(
            length_kind,
            ResolvedTy::I64,
            IntentKind::Read,
            iterable_span.clone(),
        );

        let index_name = format!("__hew_for_index_{}", self.ids.binding().0);
        let index_binding = self.bind(
            index_name.clone(),
            ResolvedTy::I64,
            string,
            iterable_span.clone(),
        );
        let index_id = index_binding.id;
        let start = self.make_i64_literal(0, iterable_span.clone());

        self.push_scope();
        let element_binding = if matches!(pattern.0, Pattern::Identifier(_)) {
            self.bind_checked(
                var_name.to_string(),
                element_ty.clone(),
                false,
                pattern_span.clone(),
            )
        } else {
            self.bind(
                var_name.to_string(),
                element_ty.clone(),
                false,
                pattern_span.clone(),
            )
        };
        let container = match (&sequence_ref, place_source) {
            (Some((name, id)), _) => self.make_binding_ref(
                name.clone(),
                *id,
                sequence_ty,
                IntentKind::Read,
                iterable_span.clone(),
            ),
            (None, Some(place)) => self.lower_expr(place, IntentKind::Read),
            (None, None) => unreachable!("a sequence walk has a temp or a place source"),
        };
        self.release_place_operands(hoisted);
        let mut destructure = Vec::new();
        if !matches!(pattern.0, Pattern::Identifier(_) | Pattern::Wildcard) {
            // The pattern takes the element apart: nothing else names it.
            let mut value = self.synthetic_binding_ref(
                &element_binding.name,
                element_binding.id,
                element_ty.clone(),
                pattern_span,
            );
            value.intent = IntentKind::Consume;
            self.lower_pattern_value_into_stmts(
                pattern,
                value,
                element_ty.clone(),
                &mut destructure,
                pattern_span.clone(),
            );
        }
        let close = self.closing_brace_span(&span);
        let mut loop_body = self.lower_block_with_close(body, &ResolvedTy::Unit, close);
        loop_body.statements.splice(0..0, destructure);
        if string {
            let step =
                self.string_loop_step(container, &index_binding, element_binding, pattern_span);
            loop_body.statements.splice(0..0, step);
        } else {
            let index = self.make_binding_ref(
                index_name,
                index_id,
                ResolvedTy::I64,
                IntentKind::Read,
                iterable_span.clone(),
            );
            let read = if borrowed {
                HirExprKind::BorrowedIndex {
                    container: Box::new(container),
                    index: Box::new(index),
                }
            } else {
                HirExprKind::Index {
                    container: Box::new(container),
                    index: Box::new(index),
                }
            };
            let element = self.make_expr(read, element_ty, IntentKind::Read, pattern_span.clone());
            let element_stmt = HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Let(element_binding, Some(element)),
                span: pattern_span.clone(),
            };
            loop_body.statements.insert(0, element_stmt);
        }
        self.pop_scope();

        let loop_kind = if string {
            let limit_name = format!("__hew_for_byte_limit_{}", index_id.0);
            let limit = self.bind(limit_name, ResolvedTy::I64, false, iterable_span.clone());
            let offset = self.synthetic_binding_ref(
                &index_binding.name,
                index_id,
                ResolvedTy::I64,
                iterable_span,
            );
            let end =
                self.synthetic_binding_ref(&limit.name, limit.id, ResolvedTy::I64, iterable_span);
            statements.push(HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Let(index_binding, Some(start)),
                span: iterable_span.clone(),
            });
            statements.push(HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Let(limit, Some(length)),
                span: iterable_span.clone(),
            });
            let condition = self.make_expr(
                HirExprKind::binary(offset, hew_parser::ast::BinaryOp::Less, end),
                ResolvedTy::Bool,
                IntentKind::Read,
                iterable_span.clone(),
            );
            HirExprKind::While {
                label: label.cloned(),
                condition: Box::new(condition),
                body: loop_body,
            }
        } else {
            let range = self.make_range_value(start, length, false, iterable_span.clone());
            HirExprKind::ForRange {
                label: label.cloned(),
                binding: index_binding,
                range: Box::new(range),
                body: loop_body,
                walks,
            }
        };
        let loop_expr = self.make_expr(loop_kind, ResolvedTy::Unit, IntentKind::Read, span.clone());
        let loop_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(loop_expr),
            span: span.clone(),
        };
        self.pop_scope();

        statements.push(loop_stmt);
        HirExprKind::Block(HirBlock {
            node: self.ids.node(),
            scope: block_scope,
            statements,
            tail: None,
            ty: ResolvedTy::Unit,
            span,
            exit: None,
            continues: false,
        })
    }

    #[expect(
        clippy::too_many_lines,
        reason = "the desugar preserves the specialized collection, stream and checked trait paths"
    )]
    pub(super) fn lower_for_iter_desugar(
        &mut self,
        pattern: &Spanned<Pattern>,
        iterable: &Spanned<Expr>,
        body: &Block,
        label: Option<&String>,
        span: Span,
    ) -> HirExprKind {
        use hew_types::CheckedForLoopKind as Kind;

        let Some(plan) = self.for_loop_plans.get(&self.mk_key(&span)).cloned() else {
            self.missing_checked_fact(
                span,
                "for loop has no checked iteration plan",
                "iterator-runtime-dispatch",
            );
            return HirExprKind::Unsupported("for loop has no checked iteration plan".into());
        };
        let invalid_plan =
            || HirExprKind::Unsupported("checked iteration plan is not representable".into());
        let Some(elem_ty) = self.checked_for_type(&plan.item_type, "item", &iterable.1) else {
            return invalid_plan();
        };
        let (var_name, destructure_pattern) = if let Pattern::Identifier(var_name) = &pattern.0 {
            (var_name.to_string(), None)
        } else {
            (
                format!("__hew_forelem_{}", self.ids.binding().0),
                Some(pattern.clone()),
            )
        };
        let iterable = if matches!(
            plan.kind,
            Kind::Sequence {
                iter_receiver: true,
                ..
            }
        ) {
            let Expr::MethodCall { receiver, .. } = &iterable.0 else {
                return invalid_plan();
            };
            &**receiver
        } else {
            iterable
        };
        let mut iter_init = self.lower_expr(iterable, IntentKind::Read);
        if iter_init.ty == ResolvedTy::Never {
            return HirExprKind::Block(self.make_unit_block(
                Vec::new(),
                Some(iter_init),
                ResolvedTy::Never,
                span,
            ));
        }
        let iter_ty = match &plan.kind {
            Kind::Range => {
                self.push_scope();
                let binding = if destructure_pattern.is_none() {
                    self.bind_checked(var_name, elem_ty, false, pattern.1.clone())
                } else {
                    self.bind(var_name, elem_ty, false, pattern.1.clone())
                };
                let close = self.closing_brace_span(&span);
                let body = self.lower_block_with_close(body, &ResolvedTy::Unit, close);
                self.pop_scope();
                return HirExprKind::ForRange {
                    label: label.cloned(),
                    binding,
                    range: Box::new(iter_init),
                    body,
                    walks: None,
                };
            }
            Kind::Sequence {
                length, borrowed, ..
            } => {
                let source =
                    (*borrowed && self.for_in_iterable_is_place(iterable)).then_some(iterable);
                return self.lower_for_sequence_index_desugar(
                    iter_init,
                    (&var_name, pattern, &elem_ty),
                    body,
                    label,
                    span,
                    (&iterable.1, source),
                    (*length, *borrowed),
                );
            }
            Kind::Stream | Kind::Generator => {
                // The loop owns the handle and takes it from its source.
                // SIR checks that the source is live on this path.
                iter_init.intent = IntentKind::Consume;
                iter_init.ty.clone()
            }
            Kind::Iterator(iterator) => {
                let Some(cursor_ty) =
                    self.checked_for_type(&iterator.cursor_type, "cursor", &iterable.1)
                else {
                    return invalid_plan();
                };
                if let Some(call) = &iterator.into_iter {
                    let Some(init) = self.lower_checked_for_call(call, iter_init, &iterable.1)
                    else {
                        return invalid_plan();
                    };
                    iter_init = init;
                }
                cursor_ty
            }
            Kind::Diverges => unreachable!("the checker gave this iterable the type `!`"),
        };

        self.push_scope();
        let block_scope = self.ids.scope();
        let iter_name = format!("__hew_for_iter_{}", self.ids.binding().0);
        let iter_binding = self.bind(iter_name.clone(), iter_ty.clone(), true, iterable.1.clone());
        let iter_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(iter_binding.clone(), Some(iter_init)),
            span: iterable.1.clone(),
        };

        let next_expr = match plan.kind {
            Kind::Iterator(iterator) => {
                let receiver = self.make_binding_ref(
                    iter_name.clone(),
                    iter_binding.id,
                    iter_ty.clone(),
                    IntentKind::Consume,
                    iterable.1.clone(),
                );
                self.lower_checked_for_call(&iterator.next, receiver, &iterable.1)
                    .unwrap_or_else(|| {
                        self.make_expr(
                            HirExprKind::Unsupported(
                                "checked iterator call is not representable".into(),
                            ),
                            Self::resolved_option_ty(elem_ty.clone()),
                            IntentKind::Read,
                            iterable.1.clone(),
                        )
                    })
            }
            Kind::Stream => {
                // Borrow the stream binding (Read) and emit the layout-witness
                // receive, which SIR lowers as a suspension.
                let stream = self.make_binding_ref(
                    iter_binding.name.clone(),
                    iter_binding.id,
                    iter_binding.ty.clone(),
                    IntentKind::Read,
                    iterable.1.clone(),
                );
                let option_ty = Self::resolved_option_ty(elem_ty.clone());

                let kind = self.collection_call_kind(
                    hew_types::RuntimeCallFamily::StreamNextLayout,
                    vec![stream],
                    &option_ty,
                    &iterable.1,
                );
                self.make_expr(kind, option_ty, IntentKind::Read, iterable.1.clone())
            }
            Kind::Generator => {
                // Borrow the generator binding (Read) and emit the dedicated
                // `GeneratorNext` consumption node — identical to a source-level
                // `g.next()`. The binding stays the sole owner so its scope-exit
                // drop frees the context once on loop exit.
                let receiver = self.make_binding_ref(
                    iter_binding.name.clone(),
                    iter_binding.id,
                    iter_binding.ty.clone(),
                    IntentKind::Read,
                    iterable.1.clone(),
                );
                let option_ty = Self::resolved_option_ty(elem_ty.clone());

                let pull = self.make_expr(
                    HirExprKind::GeneratorNext {
                        receiver: Box::new(receiver),
                        yield_ty: elem_ty.clone(),
                    },
                    option_ty,
                    IntentKind::Read,
                    iterable.1.clone(),
                );
                // The checker keys this synthetic pull by the loop. The
                // iterable expression itself only constructs the generator.
                self.checked_sites.insert(pull.site, self.mk_key(&span));
                pull
            }
            Kind::Range | Kind::Sequence { .. } | Kind::Diverges => {
                unreachable!("these loop kinds do not use a cursor")
            }
        };

        self.push_scope();
        let loop_binding = if destructure_pattern.is_none() {
            self.bind_checked(var_name.clone(), elem_ty.clone(), false, pattern.1.clone())
        } else {
            self.bind(var_name.clone(), elem_ty.clone(), false, pattern.1.clone())
        };
        let some_binding = HirMatchArmBinding {
            span: loop_binding.span.clone(),
            binding: loop_binding.id,
            field_idx: 0,
            name: var_name.clone(),
            ty: elem_ty.clone(),
            origin: loop_binding.origin,
        };
        let mut body_prelude = Vec::new();
        if let Some(destructure_pattern) = &destructure_pattern {
            // The pattern takes the item apart: nothing else names it.
            let elem_ref = self.make_binding_ref(
                var_name.clone(),
                loop_binding.id,
                elem_ty.clone(),
                IntentKind::Consume,
                pattern.1.clone(),
            );
            self.lower_pattern_value_into_stmts(
                destructure_pattern,
                elem_ref,
                elem_ty.clone(),
                &mut body_prelude,
                pattern.1.clone(),
            );
        }
        let close = self.closing_brace_span(&span);
        let mut body_block = self.lower_block_with_close(body, &ResolvedTy::Unit, close);
        if !body_prelude.is_empty() {
            body_prelude.extend(body_block.statements);
            body_block.statements = body_prelude;
        }
        self.pop_scope();
        let body_ty = body_block.ty.clone();
        let some_body = self.make_expr(
            HirExprKind::Block(body_block),
            body_ty,
            IntentKind::Read,
            span.clone(),
        );
        let break_expr = self.make_expr(
            HirExprKind::Break { label: None },
            ResolvedTy::Never,
            IntentKind::Read,
            span.clone(),
        );
        // The cursor's end settles what it can; one left by `break` may still
        // hold linear values and must be consumed by its owner's code.
        let none_body = {
            let cursor = self.make_binding_ref(
                iter_binding.name.clone(),
                iter_binding.id,
                iter_binding.ty.clone(),
                IntentKind::Consume,
                iterable.1.clone(),
            );
            let finished = self.make_expr(
                HirExprKind::SettleCursor {
                    cursor: Box::new(cursor),
                },
                ResolvedTy::Unit,
                IntentKind::Read,
                iterable.1.clone(),
            );
            let statement = HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Expr(finished),
                span: iterable.1.clone(),
            };
            let block = self.make_unit_block(
                vec![statement],
                Some(break_expr),
                ResolvedTy::Never,
                span.clone(),
            );
            self.make_expr(
                HirExprKind::Block(block),
                ResolvedTy::Never,
                IntentKind::Read,
                span.clone(),
            )
        };
        let some_arm_scope = self.ids.scope();
        let match_expr = self.make_expr(
            HirExprKind::Match {
                scrutinee: Box::new(next_expr),
                arms: vec![
                    HirMatchArm {
                        scope: Some(some_arm_scope),
                        predicate: HirMatchArmPredicate::EnumVariant {
                            variant_match: hew_types::VariantMatch {
                                type_name: "Option".to_string(),
                                variant_name: "Some".to_string(),
                            },
                            variant_idx: 0,
                        },
                        bindings: vec![some_binding],
                        payload_predicates: Vec::new(),
                        payload_variant_predicates: Vec::new(),
                        pattern_bindings: Vec::new(),
                        guard: None,
                        body: some_body,
                        takes_scrutinee: false,
                        span: span.clone(),
                    },
                    HirMatchArm {
                        scope: None,
                        predicate: HirMatchArmPredicate::EnumVariant {
                            variant_match: hew_types::VariantMatch {
                                type_name: "Option".to_string(),
                                variant_name: "None".to_string(),
                            },
                            variant_idx: 1,
                        },
                        bindings: Vec::new(),
                        payload_predicates: Vec::new(),
                        payload_variant_predicates: Vec::new(),
                        pattern_bindings: Vec::new(),
                        guard: None,
                        body: none_body,
                        takes_scrutinee: false,
                        span: iterable.1.clone(),
                    },
                ],
            },
            ResolvedTy::Unit,
            IntentKind::Read,
            span.clone(),
        );
        let match_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(match_expr),
            span: span.clone(),
        };
        let loop_body = self.make_unit_block(
            Vec::from([match_stmt]),
            None,
            ResolvedTy::Unit,
            span.clone(),
        );
        // The loop leaves only through its exits; a `while true` would add an
        // exit that keeps the cursor.
        let kind = HirExprKind::Loop {
            label: label.cloned(),
            body: loop_body,
        };
        let loop_expr = self.make_expr(kind, ResolvedTy::Unit, IntentKind::Read, span.clone());
        let loop_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(loop_expr),
            span: span.clone(),
        };
        self.pop_scope();

        HirExprKind::Block(HirBlock {
            node: self.ids.node(),
            scope: block_scope,
            statements: vec![iter_stmt, loop_stmt],
            tail: None,
            ty: ResolvedTy::Unit,
            span,
            exit: None,
            continues: false,
        })
    }
}
