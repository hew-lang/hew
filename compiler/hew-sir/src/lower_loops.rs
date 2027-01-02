//! Statement loops, labelled exits and integer ranges share lexical cleanup.
//! Source loops produce Unit or Never; the parser rejects break operands.

use crate::SirLoweringError;

use super::{
    BindingId, BindingTarget, BlockArg, BlockId, Builder, ControlState, Edge, HirBinding, HirBlock,
    HirExpr, HirExprKind, HirLiteral, LoopScope, Operand, OwnedBindingUse, Provenance, ResolvedTy,
    SemOpKind, SemTerminator, ValueId,
};

impl Builder<'_, '_> {
    fn loop_edge(&mut self, scope: &LoopScope, target: BlockId) -> Result<Edge, SirLoweringError> {
        self.loop_edge_at(scope, target, None)
    }

    fn loop_edge_at(
        &mut self,
        scope: &LoopScope,
        target: BlockId,
        exit_site: Option<hew_hir::SiteId>,
    ) -> Result<Edge, SirLoweringError> {
        self.check_loop_loans(scope)?;
        let saved = self.control_state();
        let recovery = self.recovery_bodies.clone();
        let preserved = self
            .owned_live
            .iter()
            .filter(|(value, _)| scope.preserved.contains(value))
            .map(|(value, ty)| (*value, ty.clone()))
            .collect();
        self.finish_recovery_scopes_at(scope.scope_floor, &preserved, exit_site)?;
        self.finish_task_scopes_at(scope.scope_floor, exit_site)?;
        self.end_loans_before_drain(scope.loan_depth)?;
        let args = scope
            .carried
            .iter()
            .map(|&binding| self.scalar_binding(binding).map(|value| Operand { value }))
            .collect::<Result<Vec<_>, SirLoweringError>>()?;
        self.drain_exit_at(scope.scope_floor, &preserved, exit_site)?;
        self.loop_edge_seats.push((target, self.seat_state()));
        let terminal = self.current;
        self.restore_control_state(&saved);
        self.recovery_bodies = recovery;
        self.current = terminal;
        Ok(Edge { target, args })
    }

    /// A binding borrowed as the loop starts is still borrowed on every edge
    /// back to its header or out of it.
    fn check_loop_loans(&self, scope: &LoopScope) -> Result<(), SirLoweringError> {
        for binding in &scope.borrowed {
            if matches!(self.bindings.get(binding), Some(BindingTarget::Value(_))) {
                continue;
            }
            let declaration = &self.source_bindings[self.binding_declarations[binding]];
            return Err(SirLoweringError::Ownership {
                kind: crate::SirOwnershipError::ConsumeBorrowed,
                message: format!(
                    "`{}` is borrowed when a loop starts and replaced inside it; add `consume` to the parameter, or assign its owning replacement before the loop",
                    declaration.name,
                ),
                span: Some(declaration.span.clone()),
                detail: None,
            });
        }
        Ok(())
    }

    pub(super) fn lower_loop_exit_at(
        &mut self,
        continuing: bool,
        label: Option<&str>,
        exit_site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        let index = self
            .loops
            .iter()
            .enumerate()
            .rev()
            .take_while(|(_, scope)| scope.is_some())
            .find(|(_, scope)| label.is_none() || scope.as_ref().unwrap().label.as_deref() == label)
            .map(|(index, _)| index)
            .ok_or_else(|| {
                SirLoweringError::from("break/continue has no enclosing loop target".to_string())
            })?;
        self.check_deferred_loop_exit(index)?;
        let scope = self.loops[index].clone().unwrap();
        let target = if continuing { scope.header } else { scope.exit };
        let edge = self.loop_edge_at(&scope, target, exit_site)?;
        self.set_terminator(SemTerminator::Goto(edge))
    }

    /// The seat state a loop's header starts from: the state its entry edge
    /// carries, widened by what its back edges brought on an earlier
    /// lowering of this body.
    fn loop_header_seats(
        &self,
        node: hew_hir::HirNodeId,
        entry: &super::deferred::SeatState,
    ) -> super::deferred::SeatState {
        self.service
            .loop_headers
            .get(&(self.callable.id, node, entry.clone()))
            .cloned()
            .unwrap_or_else(|| entry.clone())
    }

    /// The seat state where the edges recorded into `target` meet, if any
    /// reached it.
    fn loop_target_seats(
        &self,
        target: BlockId,
    ) -> Result<Option<super::deferred::SeatState>, SirLoweringError> {
        let reaching = self
            .loop_edge_seats
            .iter()
            .filter(|(block, _)| *block == target)
            .map(|(_, seats)| seats.clone())
            .collect::<Vec<_>>();
        if reaching.is_empty() {
            return Ok(None);
        }
        super::deferred::SeatState::meet(&reaching).map(Some)
    }

    /// Check that the body lowered from `assumed` brings no wider state back
    /// to the header. Otherwise record the joined state for the next lowering
    /// of this body and stop this one.
    fn settle_loop_header(
        &mut self,
        node: hew_hir::HirNodeId,
        entry: super::deferred::SeatState,
        assumed: &super::deferred::SeatState,
        header: BlockId,
    ) -> Result<(), SirLoweringError> {
        let Some(joined) = self.loop_target_seats(header)? else {
            return Ok(());
        };
        if &joined == assumed {
            return Ok(());
        }
        self.service
            .loop_headers
            .insert((self.callable.id, node, entry), joined);
        self.service.loop_header_widened = true;
        Err("a loop header's seat state widened; the body is lowered again".into())
    }

    /// Resume after a loop from what every edge into its exit carries.
    fn enter_loop_exit(&mut self, exit: &ControlState) -> Result<(), SirLoweringError> {
        self.restore_control_state(exit);
        if let Some(seats) = self.loop_target_seats(exit.block)? {
            self.set_seat_state(seats);
        }
        Ok(())
    }

    /// Give each loop-carried binding a fresh SSA argument at a CFG join.
    fn loop_join(&mut self, carried: &[BindingId]) -> Result<ControlState, SirLoweringError> {
        let mut state = self.control_state();
        let mut args = Vec::new();
        for &binding in carried {
            let source = self.scalar_binding(binding)?;
            let ty = self.value_ty(source).ok_or_else(|| {
                SirLoweringError::from("scalar loop binding has no type".to_string())
            })?;
            let own = self.value_own_kind(source).ok_or_else(|| {
                SirLoweringError::from("scalar loop binding has no ownership facts".to_string())
            })?;
            let value = self.fresh_value();
            args.push(BlockArg { value, ty, own });
            state.bindings.insert(binding, BindingTarget::Value(value));
            self.record_binding_version(binding, value)?;
        }
        state.block = self.new_block(args);
        Ok(state)
    }

    pub(super) fn lower_while(
        &mut self,
        node: hew_hir::HirNodeId,
        label: Option<&str>,
        condition: Option<&HirExpr>,
        body: &HirBlock,
    ) -> Result<(), SirLoweringError> {
        let carried = self.mutable_bindings();
        let entry_seats = self.seat_state();
        let assumed = self.loop_header_seats(node, &entry_seats);
        let mut header = self.loop_join(&carried)?;
        header.seats = assumed.clone();
        let exit = self.loop_join(&carried)?;
        let scope = LoopScope {
            walk: None,
            label: label.map(str::to_owned),
            header: header.block,
            exit: exit.block,
            carried,
            borrowed: self.borrowed_mutable_bindings(),
            preserved: self.owned_live.keys().copied().collect(),
            scope_floor: self.scopes.len(),
            loan_depth: self.argument_receiver_loans.len(),
        };
        let entry = self.loop_edge(&scope, header.block)?;
        self.set_terminator(SemTerminator::Goto(entry))?;
        self.restore_control_state(&header);
        self.lower_safepoint(false)?;
        let body_block = self.new_block(Vec::new());
        if let Some(condition) = condition {
            let live_before = self.owned_live.clone();
            let condition = self.lower_read_operand(condition, "while condition")?;
            // Each evaluation's temporaries end before the branch (D634(5)),
            // so the body, the exit and the back edge agree on what is live.
            self.end_evaluation_temporaries(live_before)?;
            let exit_edge = self.loop_edge(&scope, exit.block)?;
            self.set_terminator(SemTerminator::Branch {
                condition,
                then_target: Edge {
                    target: body_block,
                    args: Vec::new(),
                },
                else_target: exit_edge,
            })?;
        } else {
            self.set_terminator(SemTerminator::Goto(Edge {
                target: body_block,
                args: Vec::new(),
            }))?;
        }
        self.current = body_block;
        self.loops.push(Some(scope.clone()));
        let tail = self.lower_scoped_block(body, OwnedBindingUse::Copy)?;
        if let Some(tail) = tail {
            if self.owned_live.contains_key(&tail.value) {
                self.emit_destroy(tail.value)?;
            }
        }
        if self.is_open() {
            let edge = self.loop_edge(&scope, header.block)?;
            self.set_terminator(SemTerminator::Goto(edge))?;
        }
        self.loops.pop();
        self.settle_loop_header(node, entry_seats, &assumed, header.block)?;
        let mut has_exit = false;
        for block in &self.blocks {
            if let Some(term) = &block.terminator {
                term.visit_successors(|edge| has_exit |= edge.target == exit.block);
            }
        }
        self.enter_loop_exit(&exit)?;
        if !has_exit {
            self.set_terminator(SemTerminator::Unreachable)?;
        }
        Ok(())
    }

    /// The private counter identifies the walk's synthetic index read. A
    /// source index, even on the same collection, takes its own loan.
    pub(super) fn walk_collection(&self, index: &HirExpr) -> Option<ValueId> {
        let (counter, collection) = self.loops.last()?.as_ref()?.walk?;
        let HirExprKind::BindingRef {
            resolved: super::ResolvedRef::Binding(id),
            ..
        } = &index.kind
        else {
            return None;
        };
        (*id == counter).then_some(collection)
    }

    pub(super) fn lower_for_range(
        &mut self,
        node: hew_hir::HirNodeId,
        label: Option<&str>,
        loop_binding: &HirBinding,
        range: &HirExpr,
        body: &HirBlock,
        walk: Option<ValueId>,
    ) -> Result<(), SirLoweringError> {
        use hew_parser::ast::BinaryOp;
        let ty = self.ty(&loop_binding.ty);
        let range_value = self.lower_read_operand(range, "range iterable")?;
        let [_, _, first, last, stride, descending, nonempty] =
            self.range_fields(range, &range_value)?;
        if !ty.is_integer() {
            return Err("range binding requires an integer type".into());
        }
        let outer_floor = self.scopes.len();
        self.open_scope();
        self.bind_source_value(loop_binding, first.value)?;
        let mut carried = self.mutable_bindings();
        carried.push(loop_binding.id);
        let entry_seats = self.seat_state();
        let assumed = self.loop_header_seats(node, &entry_seats);
        let mut header = self.loop_join(&carried)?;
        header.seats = assumed.clone();
        let increment = self.loop_join(&carried)?;
        let exit = self.loop_join(&carried)?;
        let scope = LoopScope {
            walk: walk.map(|collection| (loop_binding.id, collection)),
            label: label.map(str::to_owned),
            header: increment.block,
            exit: exit.block,
            carried,
            borrowed: self.borrowed_mutable_bindings(),
            preserved: self.owned_live.keys().copied().collect(),
            scope_floor: self.scopes.len(),
            loan_depth: self.argument_receiver_loans.len(),
        };
        let setup = self.new_block(Vec::new());
        let empty = self.loop_edge(&scope, exit.block)?;
        self.set_terminator(SemTerminator::Branch {
            condition: nonempty,
            then_target: Edge {
                target: setup,
                args: Vec::new(),
            },
            else_target: empty,
        })?;
        self.current = setup;
        let stride = self.range_cast(stride, &ty)?;
        self.bindings
            .insert(loop_binding.id, BindingTarget::Value(first.value));
        let entry = self.loop_edge(&scope, header.block)?;
        self.set_terminator(SemTerminator::Goto(entry))?;
        self.restore_control_state(&header);
        self.lower_safepoint(false)?;
        let counter = Operand {
            value: self.scalar_binding(loop_binding.id)?,
        };
        let ascending_condition =
            self.range_compare(BinaryOp::LessEqual, counter.clone(), last.clone())?;
        let descending_condition = self.range_compare(BinaryOp::GreaterEqual, counter, last)?;
        let condition = self.range_select(
            descending.clone(),
            &ResolvedTy::Bool,
            descending_condition,
            ascending_condition,
        )?;
        let exit_edge = self.loop_edge(&scope, exit.block)?;
        let body_block = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::Branch {
            condition,
            then_target: Edge {
                target: body_block,
                args: Vec::new(),
            },
            else_target: exit_edge,
        })?;
        self.current = body_block;
        self.loops.push(Some(scope.clone()));
        let tail = self.lower_scoped_block(body, OwnedBindingUse::Copy)?;
        if let Some(tail) = tail {
            if self.owned_live.contains_key(&tail.value) {
                self.emit_destroy(tail.value)?;
            }
        }
        if self.is_open() {
            let edge = self.loop_edge(&scope, increment.block)?;
            self.set_terminator(SemTerminator::Goto(edge))?;
        }
        self.loops.pop();
        // The step runs from what the body's back edges carry.
        self.restore_control_state(&increment);
        if let Some(seats) = self.loop_target_seats(increment.block)? {
            self.set_seat_state(seats);
        }
        let counter = Operand {
            value: self.scalar_binding(loop_binding.id)?,
        };
        let next = self.range_advance(&ty, descending, counter, &stride, &scope)?;
        self.bindings
            .insert(loop_binding.id, BindingTarget::Value(next));
        let edge = self.loop_edge(&scope, header.block)?;
        self.set_terminator(SemTerminator::Goto(edge))?;
        self.settle_loop_header(node, entry_seats, &assumed, header.block)?;
        self.enter_loop_exit(&exit)?;
        self.end_scopes(outer_floor)?;
        self.leave_scope();
        Ok(())
    }

    pub(super) fn require_positive_range_step(
        &mut self,
        step: &HirExpr,
        ty: &ResolvedTy,
        stride: Operand,
    ) -> Result<(), SirLoweringError> {
        let zero = Operand {
            value: self.emit_typed(Provenance::Synthesized, ty, SemOpKind::ConstInteger(0))?,
        };
        let positive = self.range_compare(hew_parser::ast::BinaryOp::Greater, stride, zero)?;
        let valid = self.new_block(Vec::new());
        let invalid = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::Branch {
            condition: positive,
            then_target: Edge {
                target: valid,
                args: Vec::new(),
            },
            else_target: Edge {
                target: invalid,
                args: Vec::new(),
            },
        })?;
        let before = self.control_state();
        self.current = invalid;
        let mut message = step.clone();
        message.ty = ResolvedTy::String;
        message.kind = HirExprKind::Literal(HirLiteral::String(
            "step_by requires a positive step".into(),
        ));
        let mut panic = step.clone();
        panic.ty = ResolvedTy::Never;
        self.lower_panic(&panic, &[message])?;
        self.restore_control_state(&before);
        self.current = valid;
        Ok(())
    }

    pub(super) fn range_cast(
        &mut self,
        value: Operand,
        ty: &ResolvedTy,
    ) -> Result<Operand, SirLoweringError> {
        Ok(Operand {
            value: self.emit_typed(
                Provenance::Synthesized,
                ty,
                SemOpKind::Cast {
                    value,
                    to: ty.clone(),
                },
            )?,
        })
    }

    pub(super) fn range_integer_op(
        &mut self,
        source: &HirExpr,
        op: hew_parser::ast::BinaryOp,
        lhs: Operand,
        rhs: Operand,
    ) -> Result<Operand, SirLoweringError> {
        if op == hew_parser::ast::BinaryOp::Divide {
            let mut expression = source.clone();
            expression.ty = ResolvedTy::U64;
            return self
                .lower_checked_binary(&expression, op, lhs, rhs)
                .map(|value| Operand { value });
        }
        Ok(Operand {
            value: self.emit_typed(
                Provenance::Synthesized,
                &ResolvedTy::U64,
                SemOpKind::Binary { op, lhs, rhs },
            )?,
        })
    }

    pub(super) fn nonzero_range_stride(
        &mut self,
        stride: Operand,
    ) -> Result<Operand, SirLoweringError> {
        let zero = Operand {
            value: self.emit_typed(
                Provenance::Synthesized,
                &ResolvedTy::U64,
                SemOpKind::ConstInteger(0),
            )?,
        };
        let condition =
            self.range_compare(hew_parser::ast::BinaryOp::NotEqual, stride.clone(), zero)?;
        let value = self.fresh_value();
        let join = self.new_block(vec![BlockArg {
            value,
            ty: ResolvedTy::U64,
            own: crate::OwnKind::None,
        }]);
        let singleton = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::Branch {
            condition,
            then_target: Edge {
                target: join,
                args: vec![stride],
            },
            else_target: Edge {
                target: singleton,
                args: Vec::new(),
            },
        })?;
        self.current = singleton;
        let one = Operand {
            value: self.emit_typed(
                Provenance::Synthesized,
                &ResolvedTy::U64,
                SemOpKind::ConstInteger(1),
            )?,
        };
        self.set_terminator(SemTerminator::Goto(Edge {
            target: join,
            args: vec![one],
        }))?;
        self.current = join;
        Ok(Operand { value })
    }

    pub(super) fn lower_range_operand(
        &mut self,
        expr: &HirExpr,
        ty: &ResolvedTy,
    ) -> Result<Operand, SirLoweringError> {
        let value = self.lower_read_operand(expr, "range operand")?;
        Ok(Operand {
            value: self.coerce_value(value.value, ty, Provenance::Site(expr.site))?,
        })
    }

    pub(super) fn range_compare(
        &mut self,
        op: hew_parser::ast::BinaryOp,
        lhs: Operand,
        rhs: Operand,
    ) -> Result<Operand, SirLoweringError> {
        Ok(Operand {
            value: self.emit_typed(
                Provenance::Synthesized,
                &ResolvedTy::Bool,
                SemOpKind::Binary { op, lhs, rhs },
            )?,
        })
    }

    /// Overflow advances beyond the integer domain and therefore exhausts the
    /// range. It never wraps, repeats an endpoint or raises an arithmetic fault.
    fn range_advance(
        &mut self,
        ty: &ResolvedTy,
        descending: Operand,
        lhs: Operand,
        rhs: &Operand,
        scope: &LoopScope,
    ) -> Result<ValueId, SirLoweringError> {
        use hew_parser::ast::BinaryOp;
        let mut advance = |op| -> Result<Operand, SirLoweringError> {
            Ok(Operand {
                value: self.emit_typed(
                    Provenance::Synthesized,
                    ty,
                    SemOpKind::Binary {
                        op,
                        lhs: lhs.clone(),
                        rhs: rhs.clone(),
                    },
                )?,
            })
        };
        let add = advance(BinaryOp::WrappingAdd)?;
        let sub = advance(BinaryOp::WrappingSub)?;
        let next = self.range_select(descending.clone(), ty, sub, add)?;
        let ascending_progress =
            self.range_compare(BinaryOp::Greater, next.clone(), lhs.clone())?;
        let descending_progress = self.range_compare(BinaryOp::Less, next.clone(), lhs)?;
        let progressed = self.range_select(
            descending,
            &ResolvedTy::Bool,
            descending_progress,
            ascending_progress,
        )?;
        let normal = self.new_block(Vec::new());
        let exhausted = self.loop_edge(scope, scope.exit)?;
        self.set_terminator(SemTerminator::Branch {
            condition: progressed,
            then_target: Edge {
                target: normal,
                args: Vec::new(),
            },
            else_target: exhausted,
        })?;
        self.current = normal;
        Ok(next.value)
    }
}
