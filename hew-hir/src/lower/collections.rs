//! Tuple, array and map literal lowering and vec higher-order calls.

use super::*;

impl LowerCtx<'_> {
    pub(super) fn lower_tuple_literal(
        &mut self,
        elems: &[Spanned<Expr>],
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        // Checker-authoritative: the type checker has already validated the
        // tuple arity and element types and stored the result type in
        // `expr_types`. HIR does not re-derive the tuple type from the
        // element list.
        let Some(result_ty) = self.checker_expr_ty(span, "tuple literal") else {
            return (
                HirExprKind::Unsupported("tuple literal missing checker result type".into()),
                ResolvedTy::Unit,
            );
        };

        // Lower each element expression. The checker has already validated
        // each element type matches the corresponding tuple slot.
        //
        // Pipe halves (`Sink<T>` / `Stream<T>`) are single-owner on
        // the ownership axis even though they are `BitCopy` on the
        // representation axis. A handle placed into a tuple is MOVED — the
        // tuple takes exclusive ownership. Lower such elements with
        // `IntentKind::Consume` so the MIR dataflow checker transitions the
        // source binding to `Consumed`. Without this, a binding like `rx` stays
        // live after being packed into a tuple, and a subsequent `rx.close()`
        // is not statically refused — producing a double-close at runtime.
        //
        // Non-handle elements keep `Read` (the existing copy/clone semantics).
        let hir_elements: Vec<HirExpr> = elems
            .iter()
            .map(|elem| {
                let intent = if self.checked_span_is_pipe_handle(&elem.1) {
                    IntentKind::Consume
                } else {
                    IntentKind::Read
                };
                self.lower_expr(elem, intent)
            })
            .collect();

        (
            HirExprKind::TupleLiteral {
                elements: hir_elements,
            },
            result_ty,
        )
    }

    pub(super) fn array_literal_ty(&mut self, span: &Span) -> Option<(ResolvedTy, ResolvedTy)> {
        let key = self.mk_key(span);
        let Some(ty) = self.checked_expr_type(&key).map(Cow::into_owned) else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "array literal".to_string(),
                    reason: "missing expr_types entry".to_string(),
                },
                span.clone(),
                "array literal lowering requires its exact checker result type",
            ));
            return None;
        };
        let result_ty = match ResolvedTy::from_ty(&ty) {
            Ok(resolved) => self.restore_type_declaration_facts(resolved),
            Err(err) => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "array literal".to_string(),
                        reason: err.to_string(),
                    },
                    span.clone(),
                    "checker-authoritative array literal type failed boundary conversion",
                ));
                return None;
            }
        };
        match result_ty {
            ResolvedTy::Named {
                args,
                head: hew_types::TypeHead::Builtin(BuiltinType::Vec),
                ..
            } if args.len() == 1 => Some((Self::resolved_vec_ty(args[0].clone()), args[0].clone())),
            ResolvedTy::Array(elem_ty, len) => {
                let elem_ty = *elem_ty;
                Some((ResolvedTy::Array(Box::new(elem_ty.clone()), len), elem_ty))
            }
            ResolvedTy::Bytes => Some((ResolvedTy::Bytes, ResolvedTy::U8)),
            other => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "array literal".to_string(),
                        reason: format!("checker produced non-array type `{other}`"),
                    },
                    span.clone(),
                    "array literal lowering requires its exact checker result type",
                ));
                None
            }
        }
    }

    pub(super) fn checker_expr_ty_if_present(&mut self, span: &Span) -> Option<ResolvedTy> {
        let key = self.mk_key(span);
        self.checked_resolved_type(&key)
            .map(Cow::into_owned)
            .map(|ty| self.restore_type_declaration_facts(ty))
    }

    pub(super) fn is_hashmap_ty(ty: &ResolvedTy) -> bool {
        matches!(
            hew_types::runtime_call::collection_type_arguments(ty),
            Some((BuiltinType::HashMap, _))
        )
    }

    pub(super) fn map_literal_hashmap_ty(
        &mut self,
        span: &Span,
    ) -> Option<(ResolvedTy, ResolvedTy, ResolvedTy)> {
        let key = self.mk_key(span);
        let Some(ty) = self.checked_expr_type(&key).map(Cow::into_owned) else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "map literal".to_string(),
                    reason: "missing expr_types entry".to_string(),
                },
                span.clone(),
                "map literal lowering requires the checker HashMap<K, V> type",
            ));
            return None;
        };
        let result_ty = match ResolvedTy::from_ty(&ty) {
            Ok(resolved) => self.restore_type_declaration_facts(resolved),
            Err(err) => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "map literal".to_string(),
                        reason: err.to_string(),
                    },
                    span.clone(),
                    "checker-authoritative map literal type failed boundary conversion",
                ));
                return None;
            }
        };
        if let Some((BuiltinType::HashMap, args)) =
            hew_types::runtime_call::collection_type_arguments(&result_ty)
        {
            Some((result_ty.clone(), args[0].clone(), args[1].clone()))
        } else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "map literal".to_string(),
                    reason: format!("checker produced non-HashMap type `{result_ty}`"),
                },
                span.clone(),
                "map literal lowering requires the checker HashMap<K, V> type",
            ));
            None
        }
    }

    pub(super) fn make_vec_new_expr(&mut self, vec_ty: ResolvedTy, span: Span) -> HirExpr {
        let kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::Vector(hew_types::VecValueOp::New),
            Vec::new(),
            &vec_ty,
            &span,
        );
        self.make_expr(kind, vec_ty, IntentKind::Read, span)
    }

    pub(super) fn make_hashmap_new_expr(&mut self, hashmap_ty: ResolvedTy, span: Span) -> HirExpr {
        let kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::Map(hew_types::runtime_call::MapValueOp::New),
            Vec::new(),
            &hashmap_ty,
            &span,
        );
        self.make_expr(kind, hashmap_ty, IntentKind::Read, span)
    }

    pub(super) fn make_vec_push_expr(
        &mut self,
        vec_ref: HirExpr,
        elem: HirExpr,
        span: Span,
    ) -> HirExpr {
        let kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::Vector(hew_types::VecValueOp::Push),
            vec![vec_ref, elem],
            &ResolvedTy::Unit,
            &span,
        );
        self.make_expr(kind, ResolvedTy::Unit, IntentKind::Read, span)
    }

    /// The empty buffer a list literal fills: a `Vec`, or a `bytes` buffer
    /// when the literal was checked against `bytes`.
    fn make_sequence_new_expr(&mut self, ty: ResolvedTy, span: Span) -> HirExpr {
        if ty != ResolvedTy::Bytes {
            return self.make_vec_new_expr(ty, span);
        }
        let kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::BytesNew,
            Vec::new(),
            &ResolvedTy::Bytes,
            &span,
        );
        self.make_expr(kind, ResolvedTy::Bytes, IntentKind::Read, span)
    }

    /// Append one list-literal element to the buffer `make_sequence_new_expr`
    /// made.
    fn make_sequence_push_expr(&mut self, target: HirExpr, elem: HirExpr, span: Span) -> HirExpr {
        if target.ty != ResolvedTy::Bytes {
            return self.make_vec_push_expr(target, elem, span);
        }
        let kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::BytesPush,
            vec![target, elem],
            &ResolvedTy::Unit,
            &span,
        );
        self.make_expr(kind, ResolvedTy::Unit, IntentKind::Read, span)
    }

    pub(super) fn make_sequence_literal(
        &mut self,
        elements: Vec<HirExpr>,
        ty: &ResolvedTy,
        span: &Span,
    ) -> HirExprKind {
        let init = self.make_sequence_new_expr(ty.clone(), span.clone());
        let family = if *ty == ResolvedTy::Bytes {
            hew_types::RuntimeCallFamily::BytesPush
        } else {
            hew_types::RuntimeCallFamily::Vector(hew_types::VecValueOp::Push)
        };
        self.make_collection_literal(
            init,
            elements.into_iter().map(|element| vec![element]).collect(),
            &(family, ResolvedTy::Unit),
            span,
        )
    }

    pub(super) fn make_set_literal(
        &mut self,
        elements: Vec<HirExpr>,
        ty: &ResolvedTy,
        span: &Span,
    ) -> HirExprKind {
        use hew_types::runtime_call::SetValueOp;
        let kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::Set(SetValueOp::New),
            Vec::new(),
            ty,
            span,
        );
        let init = self.make_expr(kind, ty.clone(), IntentKind::Read, span.clone());
        self.make_collection_literal(
            init,
            elements.into_iter().map(|element| vec![element]).collect(),
            &(
                hew_types::RuntimeCallFamily::Set(SetValueOp::Insert),
                ResolvedTy::Bool,
            ),
            span,
        )
    }

    pub(super) fn make_map_literal(
        &mut self,
        entries: Vec<(HirExpr, HirExpr)>,
        ty: &ResolvedTy,
        span: &Span,
    ) -> HirExprKind {
        let init = self.make_hashmap_new_expr(ty.clone(), span.clone());
        self.make_collection_literal(
            init,
            entries
                .into_iter()
                .map(|(key, value)| vec![key, value])
                .collect(),
            &(
                hew_types::RuntimeCallFamily::Map(hew_types::runtime_call::MapValueOp::Insert),
                ResolvedTy::Unit,
            ),
            span,
        )
    }

    fn make_collection_literal(
        &mut self,
        init: HirExpr,
        entries: Vec<Vec<HirExpr>>,
        insert: &(hew_types::RuntimeCallFamily, ResolvedTy),
        span: &Span,
    ) -> HirExprKind {
        let ty = init.ty.clone();
        let scope = self.ids.scope();
        self.push_scope();
        let name = format!("__hew_literal_{}", self.ids.binding().0);
        let binding = self.bind_literal_builder(name.clone(), ty.clone(), true, span.clone());
        let id = binding.id;
        let mut statements = vec![HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(binding, Some(init)),
            span: span.clone(),
        }];
        for entry in entries {
            let receiver =
                self.make_binding_ref(name.clone(), id, ty.clone(), IntentKind::Read, span.clone());
            let args = std::iter::once(receiver).chain(entry).collect();
            let kind = self.collection_call_kind(insert.0, args, &insert.1, span);
            let value = self.make_expr(kind, insert.1.clone(), IntentKind::Read, span.clone());
            statements.push(HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Expr(value),
                span: span.clone(),
            });
        }
        let tail = self.make_binding_ref(name, id, ty.clone(), IntentKind::Consume, span.clone());
        self.pop_scope();
        HirExprKind::CollectionLiteralBlock(HirBlock {
            node: self.ids.node(),
            scope,
            statements,
            tail: Some(Box::new(tail)),
            ty,
            span: span.clone(),
            exit: None,
            continues: false,
        })
    }

    /// HIR retains semantic method identity and exact types, never an element ABI.
    pub(super) fn lower_string_range_call(
        &mut self,
        container: HirExpr,
        bounds: (Option<&Spanned<Expr>>, Option<&Spanned<Expr>>),
        inclusive: bool,
        optional: bool,
        result_ty: &ResolvedTy,
        span: &Span,
    ) -> HirExprKind {
        let (start, end) = bounds;
        let start = match start {
            Some(value) => self.lower_expr(value, IntentKind::Read),
            None => self.make_expr(
                HirExprKind::Literal(HirLiteral::Integer(0)),
                ResolvedTy::I64,
                IntentKind::Read,
                span.clone(),
            ),
        };
        let open_end = end.is_none();
        let end = match end {
            Some(value) => self.lower_expr(value, IntentKind::Read),
            None => self.make_expr(
                HirExprKind::Literal(HirLiteral::Integer(0)),
                ResolvedTy::I64,
                IntentKind::Read,
                span.clone(),
            ),
        };
        let inclusive = self.make_expr(
            HirExprKind::Literal(HirLiteral::Bool(inclusive)),
            ResolvedTy::Bool,
            IntentKind::Read,
            span.clone(),
        );
        let open_end = self.make_expr(
            HirExprKind::Literal(HirLiteral::Bool(open_end)),
            ResolvedTy::Bool,
            IntentKind::Read,
            span.clone(),
        );
        let family = if optional {
            hew_types::RuntimeCallFamily::StringGetRange
        } else {
            hew_types::RuntimeCallFamily::StringSliceRange
        };
        self.collection_call_kind(
            family,
            vec![container, start, end, inclusive, open_end],
            result_ty,
            span,
        )
    }

    pub(super) fn collection_call_kind(
        &mut self,
        family: hew_types::RuntimeCallFamily,
        args: Vec<HirExpr>,
        result_ty: &ResolvedTy,
        span: &Span,
    ) -> HirExprKind {
        let callee = self.make_expr(
            HirExprKind::BindingRef {
                name: format!("{family:?}"),
                resolved: ResolvedRef::Builtin(family),
            },
            ResolvedTy::Function {
                capabilities: hew_types::CallableCapabilities::FUNCTION_ITEM,
                params: args
                    .iter()
                    .map(|arg| hew_types::CallableParameter::borrowed(arg.ty.clone()))
                    .collect(),
                ret: Box::new(result_ty.clone()),
            },
            IntentKind::Read,
            span.clone(),
        );
        HirExprKind::Call {
            target: CallTarget::Runtime(family),
            callee: Box::new(callee),
            args,
            evaluation_order: Vec::new(),
        }
    }

    pub(super) fn normalize_collection_call(
        &mut self,
        kind: HirExprKind,
        ty: &ResolvedTy,
        span: &Span,
    ) -> HirExprKind {
        use hew_types::runtime_call::{MapValueOp, SetValueOp};
        use hew_types::{RuntimeCallFamily as Family, VecValueOp};
        match kind {
            HirExprKind::Call {
                target:
                    CallTarget::Runtime(
                        family @ (Family::VecNew | Family::HashMapNew | Family::HashSetNew),
                    ),
                args,
                ..
            } => {
                let family = match family {
                    Family::VecNew => Family::Vector(VecValueOp::New),
                    Family::HashMapNew => Family::Map(MapValueOp::New),
                    Family::HashSetNew => Family::Set(SetValueOp::New),
                    _ => unreachable!("matched a canonical collection constructor"),
                };
                self.collection_call_kind(family, args, ty, span)
            }
            HirExprKind::ResolvedImplCall {
                target:
                    CallTarget::RuntimeCollection(
                        method @ (hew_types::MethodTargetFamily::Vec(hew_types::VecMethod::IsEmpty)
                        | hew_types::MethodTargetFamily::HashMap(
                            hew_types::HashMapMethod::IsEmpty,
                        )
                        | hew_types::MethodTargetFamily::HashSet(
                            hew_types::HashSetMethod::IsEmpty,
                        )),
                    ),
                receiver,
                args,
                ..
            } if args.is_empty() => {
                let family = match method {
                    hew_types::MethodTargetFamily::Vec(_) => Family::Vector(VecValueOp::Len),
                    hew_types::MethodTargetFamily::HashSet(_) => Family::Set(SetValueOp::Len),
                    hew_types::MethodTargetFamily::HashMap(_) => Family::Map(MapValueOp::Len),
                };
                let length =
                    self.collection_call_kind(family, vec![*receiver], &ResolvedTy::I64, span);
                let length =
                    self.make_expr(length, ResolvedTy::I64, IntentKind::Read, span.clone());
                let zero = self.make_i64_literal(0, span.clone());
                HirExprKind::binary(length, BinaryOp::Equal, zero)
            }
            HirExprKind::ResolvedImplCall {
                target: CallTarget::RuntimeCollection(method),
                receiver,
                args,
                ..
            } if method.runtime_family().is_some() => {
                let mut family = method
                    .runtime_family()
                    .expect("matched semantic collection method");
                // The checker admitted this read in borrow mode, so `Some`
                // carries a loan of the slot the collection still owns.
                if self
                    .borrowed_element_option_reads
                    .contains(&SpanKey::in_module(span, self.current_module_idx))
                {
                    if family == Family::Vector(VecValueOp::Get) {
                        family = Family::Vector(VecValueOp::GetBorrow);
                    } else if family == Family::Map(MapValueOp::Get) {
                        family = Family::Map(MapValueOp::GetBorrow);
                    }
                }
                let mut operands = vec![*receiver];
                operands.extend(args);
                self.collection_call_kind(family, operands, ty, span)
            }
            other => other,
        }
    }

    pub(super) fn lower_array_literal(
        &mut self,
        elements: &[ArrayElement],
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let Some((vec_ty, elem_ty)) = self.array_literal_ty(span) else {
            return (
                HirExprKind::Unsupported("array literal missing checker element type".into()),
                ResolvedTy::Unit,
            );
        };

        if matches!(vec_ty, ResolvedTy::Array(_, _)) {
            // The checker refuses a spread against a fixed-size array type, so
            // every element here contributes exactly one slot.
            let elements = elements
                .iter()
                .map(|element| self.lower_expr(element.expr(), IntentKind::Read))
                .collect();
            return (HirExprKind::ArrayLiteral { elements }, vec_ty);
        }

        if elements
            .iter()
            .all(|element| matches!(element, ArrayElement::Value(_)))
        {
            let values = elements
                .iter()
                .map(|element| self.lower_expr(element.expr(), IntentKind::Read))
                .collect();
            return (self.make_sequence_literal(values, &vec_ty, span), vec_ty);
        }

        let block_scope = self.ids.scope();
        self.push_scope();
        let temp_name = format!("__hew_array_{}", self.ids.binding().0);
        let temp_binding = self.bind(temp_name.clone(), vec_ty.clone(), true, span.clone());
        let temp_binding_id = temp_binding.id;
        let init_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(
                temp_binding,
                Some(self.make_sequence_new_expr(vec_ty.clone(), span.clone())),
            ),
            span: span.clone(),
        };
        let mut statements = Vec::with_capacity(elements.len() + 1);
        statements.push(init_stmt);
        for element in elements {
            match element {
                ArrayElement::Value(value) => {
                    let lowered = self.lower_expr(value, IntentKind::Read);
                    let vec_ref = self.make_binding_ref(
                        temp_name.clone(),
                        temp_binding_id,
                        vec_ty.clone(),
                        IntentKind::Read,
                        lowered.span.clone(),
                    );
                    let push_expr = self.make_sequence_push_expr(vec_ref, lowered, span.clone());
                    statements.push(HirStmt {
                        node: self.ids.node(),
                        kind: HirStmtKind::Expr(push_expr),
                        span: span.clone(),
                    });
                }
                ArrayElement::Spread(operand) => {
                    let spread_stmt = self.lower_array_spread(
                        operand,
                        (&temp_name, temp_binding_id, &vec_ty),
                        &elem_ty,
                        &mut statements,
                    );
                    statements.push(spread_stmt);
                }
            }
        }
        let tail = self.make_binding_ref(
            temp_name,
            temp_binding_id,
            vec_ty.clone(),
            IntentKind::Read,
            span.clone(),
        );
        self.pop_scope();

        (
            HirExprKind::CollectionLiteralBlock(HirBlock {
                node: self.ids.node(),
                scope: block_scope,
                statements,
                tail: Some(Box::new(tail)),
                ty: vec_ty.clone(),
                span: span.clone(),
                exit: None,
                continues: false,
            }),
            vec_ty,
        )
    }

    /// `..operand` inside a bracket literal: walk the operand by index and push
    /// each element onto the literal's vector, in order.
    ///
    /// Each `Index` read is the same element read `for x in v` performs, so an
    /// owned element is copied into the new vector and the operand keeps its
    /// own. The operand is therefore a retain, not a transfer — the value stays
    /// usable after the literal, exactly as passing it to a call would leave it.
    ///
    /// A place operand is re-read on each iteration rather than bound to a
    /// temp: a `Read`-load of an owned place would give the temp a second
    /// owner of the same heap. A value-producing operand keeps an eval-once
    /// temp so a side-effecting source runs once. The place question is the
    /// one [`Self::for_in_iterable_is_place`] already answers for the same
    /// reason on the `for`-in path. A place's index operands still run once:
    /// [`Self::hoist_place_operands`] evaluates them ahead of the reads.
    #[expect(
        clippy::too_many_lines,
        reason = "the spread desugar is a single ownership-sensitive expansion; splitting it would obscure the temp binding's lifetime"
    )]
    pub(super) fn lower_array_spread(
        &mut self,
        operand: &Spanned<Expr>,
        target: (&str, BindingId, &ResolvedTy),
        elem_ty: &ResolvedTy,
        statements: &mut Vec<HirStmt>,
    ) -> HirStmt {
        let (vec_name, vec_id, vec_ty) = target;
        let operand_span = operand.1.clone();
        let source_is_place = self.for_in_iterable_is_place(operand);

        let source_ty = self
            .checked_expr_type(&self.mk_key(&operand_span))
            .and_then(|ty| ResolvedTy::from_ty(&ty).ok())
            .unwrap_or_else(|| vec_ty.clone());

        let mut hoisted = Vec::new();
        let source_ref: Option<(String, BindingId)> = if source_is_place {
            hoisted = self.hoist_place_operands(operand, statements);
            None
        } else {
            let lowered = self.lower_expr(operand, IntentKind::Read);
            let source_name = format!("__hew_spread_{}", self.ids.binding().0);
            let source_binding = self.bind(
                source_name.clone(),
                source_ty.clone(),
                false,
                operand_span.clone(),
            );
            let source_id = source_binding.id;
            statements.push(HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Let(source_binding, Some(lowered)),
                span: operand_span.clone(),
            });
            Some((source_name, source_id))
        };

        let source_expr = |this: &mut Self| match &source_ref {
            Some((name, id)) => this.make_binding_ref(
                name.clone(),
                *id,
                source_ty.clone(),
                IntentKind::Read,
                operand_span.clone(),
            ),
            None => this.lower_expr(operand, IntentKind::Read),
        };

        let length_receiver = source_expr(self);
        let length_kind = self.collection_call_kind(
            hew_types::RuntimeCallFamily::Vector(hew_types::VecValueOp::Len),
            vec![length_receiver],
            &ResolvedTy::I64,
            &operand_span,
        );
        let length = self.make_expr(
            length_kind,
            ResolvedTy::I64,
            IntentKind::Read,
            operand_span.clone(),
        );

        let index_name = format!("__hew_spread_i_{}", self.ids.binding().0);
        let index_binding = self.bind(
            index_name.clone(),
            ResolvedTy::I64,
            false,
            operand_span.clone(),
        );
        let index_id = index_binding.id;
        let start = self.make_i64_literal(0, operand_span.clone());

        let container = source_expr(self);
        let index = self.make_binding_ref(
            index_name,
            index_id,
            ResolvedTy::I64,
            IntentKind::Read,
            operand_span.clone(),
        );
        let element = self.make_expr(
            HirExprKind::Index {
                container: Box::new(container),
                index: Box::new(index),
            },
            elem_ty.clone(),
            IntentKind::Read,
            operand_span.clone(),
        );
        self.release_place_operands(hoisted);
        let vec_ref = self.make_binding_ref(
            vec_name.to_string(),
            vec_id,
            vec_ty.clone(),
            IntentKind::Read,
            operand_span.clone(),
        );
        let push_expr = self.make_vec_push_expr(vec_ref, element, operand_span.clone());
        let push_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(push_expr),
            span: operand_span.clone(),
        };
        let body = self.make_unit_block(
            vec![push_stmt],
            None,
            ResolvedTy::Unit,
            operand_span.clone(),
        );
        let range = self.make_range_value(start, length, false, operand_span.clone());
        let for_expr = self.make_expr(
            HirExprKind::ForRange {
                label: None,
                binding: index_binding,
                range: Box::new(range),
                body,
                walks: None,
            },
            ResolvedTy::Unit,
            IntentKind::Read,
            operand_span.clone(),
        );
        HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(for_expr),
            span: operand_span,
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "array-repeat desugaring is a single ownership-sensitive expansion; splitting would obscure temp binding lifetimes"
    )]
    pub(super) fn lower_array_repeat(
        &mut self,
        value: &Spanned<Expr>,
        count: &Spanned<Expr>,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let Some((vec_ty, elem_ty)) = self.array_literal_ty(span) else {
            return (
                HirExprKind::Unsupported("array-repeat missing checker element type".into()),
                ResolvedTy::Unit,
            );
        };

        if matches!(vec_ty, ResolvedTy::Array(_, _)) {
            let value = Box::new(self.lower_expr(value, IntentKind::Read));
            return (HirExprKind::ArrayRepeat { value }, vec_ty);
        }

        // Owned (non-BitCopy) elements are copied per slot by the push path.
        // The checker's synthesize_array_repeat already rejected unclonable
        // owned types, so any non-BitCopy element that reaches here is
        // guaranteed Clone-admissible. The last slot takes the source when
        // that is its last read; otherwise the source binding is dropped once
        // at scope exit.

        let block_scope = self.ids.scope();
        self.push_scope();
        let mut statements = Vec::new();

        let vec_name = format!("__hew_repeat_{}", self.ids.binding().0);
        let vec_binding = self.bind(vec_name.clone(), vec_ty.clone(), true, span.clone());
        let vec_id = vec_binding.id;
        statements.push(HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(
                vec_binding,
                Some(self.make_vec_new_expr(vec_ty.clone(), span.clone())),
            ),
            span: span.clone(),
        });

        // A place source (identifier, field, index) is not bound to a temp: a
        // `Read` load of a place is a shallow copy of an owned record, so the
        // temp would alias the source's heap fields and both would drop them.
        // Instead each iteration re-reads the place and the per-slot push
        // deep-copies it, leaving the source the sole owner.
        //
        // A VALUE-PRODUCING source (call, constructor, literal, array/map
        // literal, ...) keeps the eval-once temp: the produced value moves in and
        // nothing else aliases it, so it is already the SOLE owner. Evaluating it
        // once is required so a side-effecting source runs exactly once (e.g.
        // `[f(); 0]` must still call `f` once and drop it once).
        //
        // A place source's index operands (`xs[idx()]`) are not re-readable:
        // they are evaluated once here, before the count, so they run exactly
        // once even when the count is zero.
        let source_is_place = self.for_in_iterable_is_place(value);

        let mut hoisted = Vec::new();
        let value_binding_ref: Option<(String, BindingId)> = if source_is_place {
            hoisted = self.hoist_place_operands(value, &mut statements);
            None
        } else {
            let lowered_value = self.lower_expr(value, IntentKind::Read);
            let value_name = format!("__hew_repeat_value_{}", self.ids.binding().0);
            let value_binding =
                self.bind(value_name.clone(), elem_ty.clone(), false, value.1.clone());
            let value_id = value_binding.id;
            statements.push(HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Let(value_binding, Some(lowered_value)),
                span: value.1.clone(),
            });
            Some((value_name, value_id))
        };

        let lowered_count = self.lower_expr(count, IntentKind::Read);
        let count_name = format!("__hew_repeat_count_{}", self.ids.binding().0);
        let count_binding = self.bind(count_name.clone(), ResolvedTy::I64, false, count.1.clone());
        let count_id = count_binding.id;
        statements.push(HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(count_binding, Some(lowered_count)),
            span: count.1.clone(),
        });

        let i_name = format!("__hew_repeat_i_{}", self.ids.binding().0);
        let i_binding = self.bind(i_name, ResolvedTy::I64, false, span.clone());
        // Every slot but the last is filled in the loop and the last one after
        // it, so the source's last read is the final push: a temporary, or a
        // variable read for the last time, moves into the last slot instead of
        // being copied (§3.4.3).
        let start = self.make_i64_literal(1, span.clone());
        let count_ref = |this: &mut Self| {
            this.make_binding_ref(
                count_name.clone(),
                count_id,
                ResolvedTy::I64,
                IntentKind::Read,
                count.1.clone(),
            )
        };
        let end = count_ref(self);
        // Element pushed into a slot: for a value-producing source, the
        // eval-once temp's binding-ref (the temp is the sole owner, cloned per
        // slot); for a place source, a FRESH `Read`-load of the place, re-read
        // for every slot so each slot is an independent clone and no aliasing
        // temp is ever created.
        let push_elem = |this: &mut Self| match &value_binding_ref {
            Some((value_name, value_id)) => this.make_binding_ref(
                value_name.clone(),
                *value_id,
                elem_ty.clone(),
                IntentKind::Read,
                value.1.clone(),
            ),
            None => this.lower_expr(value, IntentKind::Read),
        };
        let repeated = push_elem(self);
        let last = push_elem(self);
        self.release_place_operands(hoisted);
        let vec_ref = self.make_binding_ref(
            vec_name.clone(),
            vec_id,
            vec_ty.clone(),
            IntentKind::Read,
            span.clone(),
        );
        let push_expr = self.make_vec_push_expr(vec_ref, repeated, span.clone());
        let push_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(push_expr),
            span: span.clone(),
        };
        let body = self.make_unit_block(vec![push_stmt], None, ResolvedTy::Unit, span.clone());
        let range = self.make_range_value(start, end, false, span.clone());
        let for_expr = self.make_expr(
            HirExprKind::ForRange {
                label: None,
                binding: i_binding,
                range: Box::new(range),
                body,
                walks: None,
            },
            ResolvedTy::Unit,
            IntentKind::Read,
            span.clone(),
        );
        statements.push(HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(for_expr),
            span: span.clone(),
        });
        let vec_ref = self.make_binding_ref(
            vec_name.clone(),
            vec_id,
            vec_ty.clone(),
            IntentKind::Read,
            span.clone(),
        );
        let last_push = self.make_vec_push_expr(vec_ref, last, span.clone());
        let last_push = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(last_push),
            span: span.clone(),
        };
        let then_block =
            self.make_unit_block(vec![last_push], None, ResolvedTy::Unit, span.clone());
        let then_expr = self.make_expr(
            HirExprKind::Block(then_block),
            ResolvedTy::Unit,
            IntentKind::Read,
            span.clone(),
        );
        let first = count_ref(self);
        let zero = self.make_i64_literal(0, span.clone());
        let nonempty = self.make_expr(
            HirExprKind::Binary {
                first: Box::new(first),
                steps: vec![crate::HirBinaryStep {
                    dispatch: None,
                    op: BinaryOp::Greater,
                    right: zero,
                    result: None,
                }],
            },
            ResolvedTy::Bool,
            IntentKind::Read,
            span.clone(),
        );
        let fill_last = self.make_expr(
            HirExprKind::If {
                condition: Box::new(nonempty),
                then_expr: Box::new(then_expr),
                else_expr: None,
            },
            ResolvedTy::Unit,
            IntentKind::Read,
            span.clone(),
        );
        statements.push(HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(fill_last),
            span: span.clone(),
        });

        let tail = self.make_binding_ref(
            vec_name,
            vec_id,
            vec_ty.clone(),
            IntentKind::Read,
            span.clone(),
        );
        self.pop_scope();

        (
            HirExprKind::CollectionLiteralBlock(HirBlock {
                node: self.ids.node(),
                scope: block_scope,
                statements,
                tail: Some(Box::new(tail)),
                ty: vec_ty.clone(),
                span: span.clone(),
                exit: None,
                continues: false,
            }),
            vec_ty,
        )
    }

    pub(super) fn lower_map_literal(
        &mut self,
        entries: &[(Spanned<Expr>, Spanned<Expr>)],
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let Some((map_ty, _, _)) = self.map_literal_hashmap_ty(span) else {
            return (
                HirExprKind::Unsupported("map literal missing checker HashMap type".into()),
                ResolvedTy::Unit,
            );
        };

        let lowered_entries: Vec<(HirExpr, HirExpr)> = entries
            .iter()
            .map(|(key, value)| {
                (
                    self.lower_expr(key, IntentKind::Read),
                    self.lower_expr(value, IntentKind::Read),
                )
            })
            .collect();
        (
            self.make_map_literal(lowered_entries, &map_ty, span),
            map_ty,
        )
    }

    /// Expand a `Vec` pipeline call (`map` / `filter` / `reduce`, spec
    /// §3.8.6) into a counted loop over the receiver.
    ///
    /// Shape (map):
    /// ```text
    /// {
    ///     let __hew_pipe_src = <receiver>;
    ///     let __hew_pipe_fn = <closure arg>;
    ///     let __hew_pipe_out = Vec::new();
    ///     for __hew_pipe_i in 0..__hew_pipe_src.len() {
    ///         __hew_pipe_out.push(__hew_pipe_fn(__hew_pipe_src[__hew_pipe_i]));
    ///     }
    ///     __hew_pipe_out
    /// }
    /// ```
    /// `filter` wraps the push in an `if`; `reduce` and `fold` accumulate
    /// from a seed supplied second and first, respectively.
    ///
    /// Receiver and closure are bound exactly once (chained receivers
    /// evaluate once; the closure value is reused across iterations as a
    /// borrow — calls never consume the pair). Element access reuses the
    /// established `Index` lowering and the push reuses the array-literal
    /// push substrate, so every element-type ABI rule and drop discipline
    /// is inherited rather than re-derived. The checker rejects
    /// function-valued element receivers before recording this rewrite
    /// (single-owner environment contract).
    #[expect(
        clippy::too_many_lines,
        reason = "the pipeline expansions share the src/fn/loop scaffolding; \
                  splitting per-op helpers would triple the binding plumbing"
    )]
    pub(super) fn lower_builtin_vec_higher_order(
        &mut self,
        receiver: &Spanned<Expr>,
        args: &[hew_parser::ast::CallArg],
        op: hew_types::VecHigherOrderOp,
        (elem_ty, out_ty): (&ResolvedTy, &ResolvedTy),
        source_clone: hew_types::ResolvedCall,
        span: Span,
    ) -> (HirExprKind, ResolvedTy) {
        use hew_types::VecHigherOrderOp as HofOp;
        let (label, expected_args) = match op {
            HofOp::Map => ("Vec.map", 1),
            HofOp::Filter => ("Vec.filter", 1),
            HofOp::Reduce => ("Vec.reduce", 2),
            HofOp::Fold => ("Vec.fold", 2),
        };
        if args.len() != expected_args {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: label.to_string(),
                    reason: format!(
                        "checker side-table expected {expected_args} argument(s), found {}",
                        args.len()
                    ),
                },
                span.clone(),
                "Vec pipeline lowering arity disagrees with the checker-recorded rewrite",
            ));
            return (
                HirExprKind::Unsupported(format!("{label} has invalid arity")),
                ResolvedTy::Unit,
            );
        }

        let src_vec_ty = Self::resolved_vec_ty(elem_ty.clone());
        // `filter` records `out_ty == elem_ty`, so the collected vec is
        // `Vec<out_ty>` for both collecting ops.
        let result_ty = match op {
            HofOp::Map | HofOp::Filter => Self::resolved_vec_ty(out_ty.clone()),
            HofOp::Reduce | HofOp::Fold => out_ty.clone(),
        };

        let block_scope = self.ids.scope();
        self.push_scope();
        let mut statements: Vec<HirStmt> = Vec::new();

        // Bind the receiver once. A place receiver must remain usable after
        // this eager pipeline, but `Vec` is a single-owner handle with no
        // refcount. Give the synthetic source binding an independent snapshot
        // through the checker-preauthored element-aware clone. A non-place
        // producer has no surviving source and moves directly into the binding.
        let lowered_receiver = if self.for_in_iterable_is_place(receiver) {
            let value = self.lower_expr(receiver, IntentKind::Read);
            let kind = Self::resolved_impl_call(source_clone, value, Vec::new(), &src_vec_ty);
            self.make_expr(
                kind,
                src_vec_ty.clone(),
                IntentKind::Consume,
                receiver.1.clone(),
            )
        } else {
            self.lower_expr(receiver, IntentKind::Consume)
        };
        let src_name = format!("__hew_pipe_src_{}", self.ids.binding().0);
        let src_binding = self.bind(src_name.clone(), src_vec_ty.clone(), false, span.clone());
        let src_id = src_binding.id;
        statements.push(HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(src_binding, Some(lowered_receiver)),
            span: span.clone(),
        });

        // Lower arguments in source order. `fold` supplies the seed before
        // the closure; `reduce` supplies the closure before the seed.
        let (lowered_fn, acc_init) = match op {
            HofOp::Map | HofOp::Filter => {
                let function = self.lower_expr(args[0].expr(), IntentKind::Read);
                let initial = self.make_vec_new_expr(result_ty.clone(), span.clone());
                (function, initial)
            }
            HofOp::Reduce => {
                let function = self.lower_expr(args[0].expr(), IntentKind::Read);
                let initial = self.lower_expr(args[1].expr(), IntentKind::Read);
                (function, initial)
            }
            HofOp::Fold => {
                let initial = self.lower_expr(args[0].expr(), IntentKind::Read);
                let function = self.lower_expr(args[1].expr(), IntentKind::Read);
                (function, initial)
            }
        };
        // Each synthetic binding carries the lowered argument's own type.
        let fn_ty = lowered_fn.ty.clone();
        let fn_name = format!("__hew_pipe_fn_{}", self.ids.binding().0);
        let fn_binding = self.bind(fn_name.clone(), fn_ty.clone(), false, span.clone());
        let fn_id = fn_binding.id;
        let fn_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(fn_binding, Some(lowered_fn)),
            span: span.clone(),
        };

        // The collected vec (map/filter) or the folded accumulator (reduce/fold).
        // Every op mutates this binding in the loop body - map and filter push
        // into it, reduce and fold reassign it - so it is declared mutable and the
        // place root the push resolves is a mutable one.
        let acc_name = format!("__hew_pipe_out_{}", self.ids.binding().0);
        let acc_binding = self.bind(acc_name.clone(), result_ty.clone(), true, span.clone());
        let acc_id = acc_binding.id;
        let acc_stmt = HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Let(acc_binding, Some(acc_init)),
            span: span.clone(),
        };
        if op == HofOp::Fold {
            statements.push(acc_stmt);
            statements.push(fn_stmt);
        } else {
            statements.push(fn_stmt);
            statements.push(acc_stmt);
        }

        // for __hew_pipe_i in 0..src.len() { <per-op body> }
        let i_name = format!("__hew_pipe_i_{}", self.ids.binding().0);
        let i_binding = self.bind(i_name.clone(), ResolvedTy::I64, false, span.clone());
        let i_id = i_binding.id;
        let start = self.make_i64_literal(0, span.clone());
        let src_ref_for_len = self.make_binding_ref(
            src_name.clone(),
            src_id,
            src_vec_ty.clone(),
            IntentKind::Read,
            span.clone(),
        );
        let end = self.make_vec_len_call(src_ref_for_len, elem_ty, span.clone());

        let make_elem_read = |this: &mut Self| {
            let src_ref = this.make_binding_ref(
                src_name.clone(),
                src_id,
                src_vec_ty.clone(),
                IntentKind::Read,
                span.clone(),
            );
            let i_ref = this.make_binding_ref(
                i_name.clone(),
                i_id,
                ResolvedTy::I64,
                IntentKind::Read,
                span.clone(),
            );
            this.make_expr(
                HirExprKind::Index {
                    container: Box::new(src_ref),
                    index: Box::new(i_ref),
                },
                elem_ty.clone(),
                IntentKind::Read,
                span.clone(),
            )
        };

        let body = match op {
            HofOp::Map => {
                let elem_read = make_elem_read(self);
                let fn_ref = self.make_binding_ref(
                    fn_name.clone(),
                    fn_id,
                    fn_ty.clone(),
                    IntentKind::Read,
                    span.clone(),
                );
                let mapped = self.make_expr(
                    HirExprKind::Call {
                        target: CallTarget::IndirectFunctionValue,
                        callee: Box::new(fn_ref),
                        args: vec![elem_read],
                        evaluation_order: Vec::new(),
                    },
                    out_ty.clone(),
                    IntentKind::Read,
                    span.clone(),
                );
                let out_ref = self.make_binding_ref(
                    acc_name.clone(),
                    acc_id,
                    result_ty.clone(),
                    IntentKind::Read,
                    span.clone(),
                );
                let push = self.make_vec_push_expr(out_ref, mapped, span.clone());
                let push_stmt = HirStmt {
                    node: self.ids.node(),
                    kind: HirStmtKind::Expr(push),
                    span: span.clone(),
                };
                self.make_unit_block(vec![push_stmt], None, ResolvedTy::Unit, span.clone())
            }
            HofOp::Filter => {
                let elem_read = make_elem_read(self);
                let fn_ref = self.make_binding_ref(
                    fn_name.clone(),
                    fn_id,
                    fn_ty.clone(),
                    IntentKind::Read,
                    span.clone(),
                );
                let cond = self.make_expr(
                    HirExprKind::Call {
                        target: CallTarget::IndirectFunctionValue,
                        callee: Box::new(fn_ref),
                        args: vec![elem_read],
                        evaluation_order: Vec::new(),
                    },
                    ResolvedTy::Bool,
                    IntentKind::Read,
                    span.clone(),
                );
                let kept_read = make_elem_read(self);
                let out_ref = self.make_binding_ref(
                    acc_name.clone(),
                    acc_id,
                    result_ty.clone(),
                    IntentKind::Read,
                    span.clone(),
                );
                let push = self.make_vec_push_expr(out_ref, kept_read, span.clone());
                let push_stmt = HirStmt {
                    node: self.ids.node(),
                    kind: HirStmtKind::Expr(push),
                    span: span.clone(),
                };
                let then_block =
                    self.make_unit_block(vec![push_stmt], None, ResolvedTy::Unit, span.clone());
                let then_expr = self.make_expr(
                    HirExprKind::Block(then_block),
                    ResolvedTy::Unit,
                    IntentKind::Read,
                    span.clone(),
                );
                let if_expr = self.make_expr(
                    HirExprKind::If {
                        condition: Box::new(cond),
                        then_expr: Box::new(then_expr),
                        else_expr: None,
                    },
                    ResolvedTy::Unit,
                    IntentKind::Read,
                    span.clone(),
                );
                let if_stmt = HirStmt {
                    node: self.ids.node(),
                    kind: HirStmtKind::Expr(if_expr),
                    span: span.clone(),
                };
                self.make_unit_block(vec![if_stmt], None, ResolvedTy::Unit, span.clone())
            }
            HofOp::Reduce | HofOp::Fold => {
                let acc_read = self.make_binding_ref(
                    acc_name.clone(),
                    acc_id,
                    result_ty.clone(),
                    IntentKind::Read,
                    span.clone(),
                );
                let elem_read = make_elem_read(self);
                let fn_ref = self.make_binding_ref(
                    fn_name.clone(),
                    fn_id,
                    fn_ty.clone(),
                    IntentKind::Read,
                    span.clone(),
                );
                let folded = self.make_expr(
                    HirExprKind::Call {
                        target: CallTarget::IndirectFunctionValue,
                        callee: Box::new(fn_ref),
                        args: vec![acc_read, elem_read],
                        evaluation_order: Vec::new(),
                    },
                    result_ty.clone(),
                    IntentKind::Read,
                    span.clone(),
                );
                let acc_target = self.make_binding_ref(
                    acc_name.clone(),
                    acc_id,
                    result_ty.clone(),
                    IntentKind::Modify,
                    span.clone(),
                );
                let assign_stmt = HirStmt {
                    node: self.ids.node(),
                    kind: HirStmtKind::Assign {
                        compound: None,
                        target: acc_target,
                        value: Box::new(folded),
                        first_store: false,
                    },
                    span: span.clone(),
                };
                self.make_unit_block(vec![assign_stmt], None, ResolvedTy::Unit, span.clone())
            }
        };

        let range = self.make_range_value(start, end, false, span.clone());
        let for_expr = self.make_expr(
            HirExprKind::ForRange {
                label: None,
                binding: i_binding,
                range: Box::new(range),
                body,
                walks: None,
            },
            ResolvedTy::Unit,
            IntentKind::Read,
            span.clone(),
        );
        statements.push(HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(for_expr),
            span: span.clone(),
        });

        let tail = self.make_binding_ref(
            acc_name,
            acc_id,
            result_ty.clone(),
            IntentKind::Read,
            span.clone(),
        );
        self.pop_scope();
        (
            HirExprKind::Block(HirBlock {
                node: self.ids.node(),
                scope: block_scope,
                statements,
                tail: Some(Box::new(tail)),
                ty: result_ty.clone(),
                span,
                exit: None,
                continues: false,
            }),
            result_ty,
        )
    }
}
