//! Control flow, short-circuit operators and low-level block helpers.

use crate::SirLoweringError;

use super::{
    require_type_facts, BlockArg, BlockId, Builder, CheckedFailure, ControlState, Edge, HirExpr,
    MatchExit, OpId, Operand, OwnKind, PendingBlock, Provenance, ResolvedTy, SemOp, SemOpKind,
    SemTerminator, ValueDef, ValueId,
};

impl Builder<'_, '_> {
    pub(super) fn lower_unit_if(
        &mut self,
        condition: &HirExpr,
        then_expr: &HirExpr,
        else_expr: Option<&HirExpr>,
    ) -> Result<(), SirLoweringError> {
        let live_before = self.owned_live.clone();
        let condition = self.lower_read_operand(condition, "if condition")?;
        // The condition's temporaries end before the branch it chooses.
        self.end_evaluation_temporaries(live_before)?;
        let then_block = self.new_block(Vec::new());
        let else_block = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::Branch {
            condition,
            then_target: Edge {
                target: then_block,
                args: Vec::new(),
            },
            else_target: Edge {
                target: else_block,
                args: Vec::new(),
            },
        })?;

        let before = self.control_state();
        // Both bodies are conditional paths: a loan may not end inside one.
        self.branch_depth += 1;
        self.current = then_block;
        self.lower_discarded_expr(then_expr)?;
        let then_state = self.end_arm_temporaries(&before)?;

        self.restore_control_state(&before);
        self.current = else_block;
        if let Some(else_expr) = else_expr {
            self.lower_discarded_expr(else_expr)?;
        }
        let else_state = self.end_arm_temporaries(&before)?;
        self.branch_depth -= 1;

        match (then_state, else_state) {
            (Some(then_state), Some(else_state)) => {
                self.merge_control_states(vec![then_state, else_state])
            }
            (Some(state), None) | (None, Some(state)) => {
                self.restore_control_state(&state);
                Ok(())
            }
            (None, None) => {
                self.current = then_block;
                Ok(())
            }
        }
    }

    /// A conditional path's temporaries end where it rejoins, so every
    /// predecessor of the join holds the same owners.
    fn end_arm_temporaries(
        &mut self,
        before: &ControlState,
    ) -> Result<Option<ControlState>, SirLoweringError> {
        if !self.is_open() {
            return Ok(None);
        }
        self.destroy_live_since(&before.owned_live)?;
        Ok(Some(self.control_state()))
    }

    // A move-only vector cannot have a second owner. Specialize the
    // private cursor branch before constructing any copy operations for
    // its item. The condition itself still evaluates the receiver once.
    fn unique_cursor(&mut self, condition: &HirExpr) -> Result<bool, SirLoweringError> {
        use super::{CallTarget, HirExprKind, TypeInstanceKey};
        use hew_types::{CloneKind, RuntimeCallFamily, VecValueOp};
        let HirExprKind::Call {
            target:
                CallTarget::Runtime(RuntimeCallFamily::Vector(VecValueOp::IsUnique))
                | CallTarget::DeclaredRuntime {
                    family: RuntimeCallFamily::Vector(VecValueOp::IsUnique),
                    ..
                },
            args,
            ..
        } = &condition.kind
        else {
            return Ok(false);
        };
        let [receiver] = args.as_slice() else {
            return Ok(false);
        };
        let ty = self.ty(&receiver.ty);
        self.service.require_type_facts(&ty)?;
        Ok(self.service.checked_facts.rows()[&TypeInstanceKey(ty)].clone == CloneKind::None)
    }

    pub(super) fn lower_if(
        &mut self,
        whole: &HirExpr,
        condition: &HirExpr,
        then_expr: &HirExpr,
        else_expr: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let unique = self.unique_cursor(condition)?;
        let live_before = self.owned_live.clone();
        let condition = self.lower_read_operand(condition, "if condition")?;
        // The condition's temporaries end before the branch it chooses.
        self.end_evaluation_temporaries(live_before)?;
        if unique {
            let ty = self.ty(&whole.ty);
            return self
                .lower_selected_body(then_expr, &ty)?
                .map(|result| result.value)
                .ok_or_else(|| SirLoweringError::from("empty unique cursor branch"));
        }
        let then_block = self.new_block(Vec::new());
        let else_block = self.new_block(Vec::new());
        let join_ty = self.ty(&whole.ty);
        self.set_terminator(SemTerminator::Branch {
            condition,
            then_target: Edge {
                target: then_block,
                args: Vec::new(),
            },
            else_target: Edge {
                target: else_block,
                args: Vec::new(),
            },
        })?;
        let before = self.control_state();
        let mut exits = Vec::new();
        self.branch_depth += 1;
        for (block, expression) in [(then_block, then_expr), (else_block, else_expr)] {
            self.restore_control_state(&before);
            self.current = block;
            let result = self.lower_selected_body(expression, &join_ty)?;
            if !self.is_open() {
                continue;
            }
            let value = result
                .ok_or(SirLoweringError::from(
                    "non-divergent if branch does not produce its result",
                ))?
                .value;
            // The result stays owned while the arm's temporaries end: a
            // failing release must also release it.
            let mut keep = before.owned_live.clone();
            if let Some(ty) = self.owned_live.get(&value) {
                keep.insert(value, ty.clone());
            }
            self.destroy_live_since(&keep)?;
            if !self.is_open() {
                continue;
            }
            self.owned_live.remove(&value);
            exits.push(MatchExit {
                state: self.control_state(),
                result: Some(Operand { value }),
            });
        }
        self.branch_depth -= 1;
        self.merge_match_exits(exits, &join_ty)?.ok_or_else(|| {
            SirLoweringError::from(
                "divergent if expression cannot produce an SSA value".to_string(),
            )
        })
    }

    pub(super) fn emit(
        &mut self,
        expr: &HirExpr,
        kind: SemOpKind,
    ) -> Result<ValueId, SirLoweringError> {
        self.emit_typed(Provenance::Site(expr.site), &self.ty(&expr.ty), kind)
            .map_err(|error| error.at_transfer(&expr.span))
    }

    pub(super) fn emit_typed(
        &mut self,
        provenance: Provenance,
        result_ty: &ResolvedTy,
        kind: SemOpKind,
    ) -> Result<ValueId, SirLoweringError> {
        if let SemOpKind::LoadTake { place } = &kind {
            self.refuse_repeated_take(*place, result_ty)?;
            self.end_binding_loans_on(*place)?;
        }
        let value = self.fresh_value();
        if *result_ty == crate::static_address_type()
            && matches!(
                kind,
                SemOpKind::ActorIngressAdapter(_) | SemOpKind::ConstStr(_)
            )
        {
            require_type_facts(&mut self.service.checked_facts, result_ty)?;
        } else {
            self.service.require_type_facts(result_ty)?;
        }
        let own = OwnKind::of_ty(result_ty, self.service.checked_facts.rows())?;
        let own = if let Some(parent) = kind.borrow_parent() {
            self.borrow_parents.insert(value, parent);
            self.live_loans.insert(value);
            OwnKind::Guaranteed
        } else {
            own
        };
        let op = SemOp {
            id: OpId(self.ops),
            results: vec![ValueDef {
                id: value,
                own,
                ty: result_ty.clone(),
            }],
            kind,
            provenance,
        };
        // Empty text and byte literals own no backing and cannot refuse a
        // heap acquisition, including inside a bounded actor.
        let empty_literal = match &op.kind {
            SemOpKind::ConstStr(id) => self
                .service
                .string_literals
                .get(id)
                .is_some_and(String::is_empty),
            SemOpKind::ConstBytes(id) => self
                .service
                .bytes_literals
                .get(id)
                .is_some_and(Vec::is_empty),
            _ => false,
        };
        if own == OwnKind::Owned
            && !empty_literal
            && op
                .kind
                .is_managed_materialization(&self.service.variant_shapes)
        {
            return self.emit_materialization(op);
        }
        if op.results[0].own == OwnKind::Owned {
            self.owned_live.insert(value, result_ty.clone());
        }
        self.append_op(op)?;
        self.ops += 1;
        Ok(value)
    }

    fn emit_materialization(&mut self, operation: SemOp) -> Result<ValueId, SirLoweringError> {
        self.require_owned_operands(&operation.kind)?;
        let result = operation.results[0].clone();
        let continuation = self.fresh_value();
        let normal = self.new_block(vec![BlockArg {
            value: continuation,
            ty: result.ty.clone(),
            own: result.own,
        }]);
        let failure = self.new_block(Vec::new());
        let live_after_inputs = self.owned_live.clone();
        let mut live_on_refusal = live_after_inputs.clone();
        // Consuming constructors have already staged their inputs for the
        // operation. A refused acquisition has not consumed those owners.
        if operation.kind.transfers_obligation() {
            operation.visit_operands(|_, operand| {
                if self.value_own_kind(operand.value) == Some(OwnKind::Owned) {
                    if let Some(ty) = self.value_ty(operand.value) {
                        live_on_refusal.insert(operand.value, ty);
                    }
                }
            });
        }
        self.ops += 1;
        self.set_terminator(SemTerminator::Materialize {
            operation: Box::new(operation),
            normal: Edge {
                target: normal,
                args: vec![Operand { value: result.id }],
            },
            failure: Edge {
                target: failure,
                args: Vec::new(),
            },
        })?;
        self.current = failure;
        self.owned_live = live_on_refusal;
        self.finish_checked_fault(crate::TrapKind::HeapExceeded)?;
        self.current = normal;
        self.owned_live = live_after_inputs;
        self.owned_live.insert(continuation, result.ty);
        Ok(continuation)
    }

    pub(super) fn lower_checked_binary(
        &mut self,
        expr: &HirExpr,
        op: hew_parser::ast::BinaryOp,
        lhs: Operand,
        rhs: Operand,
    ) -> Result<ValueId, SirLoweringError> {
        let result_ty = self.ty(&expr.ty);
        let required = crate::checked_binary_failure_kinds(op, &result_ty).ok_or_else(|| {
            SirLoweringError::from(format!(
                "`{op}` over `{}` is not a checked integer operation",
                result_ty.user_facing()
            ))
        })?;
        self.service.require_type_facts(&result_ty)?;
        let own = OwnKind::of_ty(&result_ty, self.service.checked_facts.rows())?;
        let raw_result = self.fresh_value();
        let continuation = self.fresh_value();
        let normal = self.new_block(vec![BlockArg {
            value: continuation,
            ty: result_ty.clone(),
            own,
        }]);
        let failure_blocks: Vec<_> = required
            .iter()
            .map(|kind| (*kind, self.new_block(Vec::new())))
            .collect();
        let failures = failure_blocks
            .iter()
            .map(|(kind, block)| CheckedFailure {
                kind: *kind,
                edge: Edge {
                    target: *block,
                    args: Vec::new(),
                },
            })
            .collect();
        let live_at_operation = self.owned_live.clone();
        let id = OpId(self.ops);
        self.ops += 1;
        self.set_terminator(SemTerminator::CheckedBinary {
            id,
            op,
            lhs,
            rhs,
            result: ValueDef {
                id: raw_result,
                ty: result_ty,
                own,
            },
            normal: Edge {
                target: normal,
                args: vec![Operand { value: raw_result }],
            },
            failures,
        })?;
        for (kind, block) in failure_blocks {
            self.current = block;
            self.owned_live = live_at_operation.clone();
            self.finish_checked_fault(kind)?;
        }
        self.current = normal;
        self.owned_live = live_at_operation;
        if own == OwnKind::Owned {
            self.owned_live.insert(continuation, self.ty(&expr.ty));
        }
        Ok(continuation)
    }

    pub(super) fn fresh_value(&mut self) -> ValueId {
        let value = ValueId(self.values);
        self.values += 1;
        value
    }

    pub(super) fn ty(&self, ty: &ResolvedTy) -> ResolvedTy {
        self.substitution.apply(ty)
    }

    pub(super) fn new_block(&mut self, args: Vec<BlockArg>) -> BlockId {
        let id = BlockId(u32::try_from(self.blocks.len()).expect("SIR block count exceeds u32"));
        for (index, arg) in args.iter().enumerate() {
            self.value_sites
                .insert(arg.value, super::ValueSite::Argument(id, index));
        }
        self.blocks.push(PendingBlock::new(id, args));
        id
    }

    pub(super) fn append_op(&mut self, op: crate::SemOp) -> Result<(), SirLoweringError> {
        self.require_owned_operands(&op.kind)?;
        self.track_place_operation(&op.kind)?;
        let block = self.current;
        let index = self.current_block().ops.len();
        for (result, value) in op.results.iter().enumerate() {
            self.value_sites
                .insert(value.id, super::ValueSite::Result(block, index, result));
        }
        self.current_block_mut().append_op(op)
    }

    fn require_owned_operands(&self, kind: &SemOpKind) -> Result<(), SirLoweringError> {
        if crate::lifetime::operation_consumes_operands(kind) {
            let mut borrowed = false;
            kind.visit_operands(|_, operand| {
                borrowed |= self.value_own_kind(operand.value) == Some(OwnKind::Guaranteed);
            });
            if borrowed {
                return Err(borrowed_transfer());
            }
        }
        Ok(())
    }
    pub(super) fn current_block(&self) -> &PendingBlock {
        &self.blocks[self.current.0 as usize]
    }
    pub(super) fn current_block_mut(&mut self) -> &mut PendingBlock {
        &mut self.blocks[self.current.0 as usize]
    }
    pub(super) fn is_open(&self) -> bool {
        self.current_block().is_open()
    }
    pub(super) fn set_terminator(&mut self, term: SemTerminator) -> Result<(), SirLoweringError> {
        // The last expression visited is the source point this terminator
        // belongs to: a `Return` is sealed after its operand is lowered, and a
        // call terminator after its arguments, so the most recent leaf is the
        // statement a debugger should stop on.
        let provenance = self
            .current_site
            .map_or(Provenance::Synthesized, Provenance::Site);
        self.set_terminator_with_provenance(term, provenance)
    }

    pub(super) fn set_terminator_with_provenance(
        &mut self,
        term: SemTerminator,
        provenance: Provenance,
    ) -> Result<(), SirLoweringError> {
        let mut borrowed = false;
        term.visit_boundary_operands(|_, operand| {
            if matches!(
                operand.decision,
                crate::BoundaryDecision::Move
                    | crate::BoundaryDecision::Snapshot(crate::SnapshotDecision::Transfer)
            ) {
                borrowed |= self.value_own_kind(operand.operand.value) == Some(OwnKind::Guaranteed);
            }
        });
        if borrowed {
            return Err(borrowed_transfer());
        }
        let current = self.current;
        let sites = &mut self.value_sites;
        term.visit_results(|result| {
            sites.insert(result.id, super::ValueSite::Terminator(current));
        });
        let fallback_site = match &provenance {
            Provenance::Site(site) | Provenance::Pattern(site) => Some(*site),
            Provenance::Derived(sites) => sites.first().copied(),
            Provenance::Synthesized => None,
        };
        let block = self.current_block_mut();
        block.terminator_provenance = provenance;
        if block.terminator.is_some() {
            return Err(format!(
                "SIR builder attempted to overwrite completed block bb{}",
                block.id.0
            )
            .into());
        }
        let mut propagated_args = Vec::new();
        term.visit_successors(|edge| {
            for (index, operand) in edge.args.iter().enumerate() {
                if let Some(arg) = self
                    .blocks
                    .get(edge.target.0 as usize)
                    .and_then(|target| target.args.get(index))
                {
                    if !self.value_authored_sites.contains_key(&arg.value) {
                        if let Some(site) =
                            self.value_provenance_site(operand.value).or(fallback_site)
                        {
                            propagated_args.push((arg.value, site));
                        }
                    }
                }
            }
        });
        for (value, site) in propagated_args {
            self.value_authored_sites.entry(value).or_insert(site);
        }
        self.current_block_mut().terminator = Some(term);
        Ok(())
    }
}

fn borrowed_transfer() -> SirLoweringError {
    SirLoweringError::Ownership {
        kind: crate::SirOwnershipError::ConsumeBorrowed,
        message: "a borrowed value cannot cross an owning boundary without an independent copy"
            .into(),
        span: None,
        detail: None,
    }
}
