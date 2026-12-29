//! Checked numeric conversions expand into scalar checks and ordinary joins.
//! Integer limits come from the checker for the requested compilation target.

use hew_parser::ast::BinaryOp;
use hew_types::{runtime_call::MathIntrinsic, MathGenericOp, TryConversionKind};

use crate::SirLoweringError;

use super::{
    Builder, ControlState, HirExpr, HirExprKind, MatchExit, Operand, Provenance, ResolvedTy,
    SemOpKind, ValueId,
};

impl Builder<'_, '_> {
    fn numeric_cast(
        &mut self,
        value: ValueId,
        target: &ResolvedTy,
    ) -> Result<ValueId, SirLoweringError> {
        self.emit_typed(
            Provenance::Synthesized,
            target,
            SemOpKind::Cast {
                value: Operand { value },
                to: target.clone(),
            },
        )
    }

    fn numeric_compare(
        &mut self,
        op: BinaryOp,
        lhs: ValueId,
        rhs: ValueId,
    ) -> Result<ValueId, SirLoweringError> {
        self.emit_typed(
            Provenance::Synthesized,
            &ResolvedTy::Bool,
            SemOpKind::Binary {
                op,
                lhs: Operand { value: lhs },
                rhs: Operand { value: rhs },
            },
        )
    }

    fn numeric_integer(
        &mut self,
        ty: &ResolvedTy,
        value: i128,
    ) -> Result<ValueId, SirLoweringError> {
        self.emit_typed(Provenance::Synthesized, ty, SemOpKind::ConstInteger(value))
    }

    fn numeric_exit(&mut self, value: ValueId) -> MatchExit {
        self.owned_live.remove(&value);
        MatchExit {
            state: self.control_state(),
            result: Some(Operand { value }),
        }
    }

    /// Compare in the source domain: a bound is materialized only when it lies
    /// inside that domain. This also handles equal-width sign changes.
    fn integer_conversion_guards(
        &mut self,
        value: ValueId,
        ty: &ResolvedTy,
        from: (i128, i128),
        to: (i128, i128),
    ) -> Result<Vec<ControlState>, SirLoweringError> {
        let mut failures = Vec::new();
        for (needed, bound, op) in [
            (from.0 < to.0, to.0, BinaryOp::GreaterEqual),
            (from.1 > to.1, to.1, BinaryOp::LessEqual),
        ] {
            if needed {
                let bound = self.numeric_integer(ty, bound)?;
                let condition = self.numeric_compare(op, value, bound)?;
                failures.push(self.branch_candidate_test(condition)?);
            }
        }
        Ok(failures)
    }

    /// Integer maxima often round upwards in floating point. Use the exactly
    /// representable exclusive power-of-two upper bound, not a rounded MAX.
    #[allow(
        clippy::cast_precision_loss,
        reason = "integer limits are zero or signed powers of two; MAX + 1 is exact"
    )]
    fn float_integer_guards(
        &mut self,
        value: ValueId,
        ty: &ResolvedTy,
        range: (i128, i128),
    ) -> Result<Vec<ControlState>, SirLoweringError> {
        let mut failures = Vec::new();
        for (bound, op) in [
            (range.0 as f64, BinaryOp::GreaterEqual),
            ((range.1 + 1) as f64, BinaryOp::Less),
        ] {
            let bound =
                self.emit_typed(Provenance::Synthesized, ty, SemOpKind::ConstFloat(bound))?;
            let condition = self.numeric_compare(op, value, bound)?;
            failures.push(self.branch_candidate_test(condition)?);
        }
        Ok(failures)
    }

    pub(super) fn lower_saturating_cast(
        &mut self,
        expr: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let HirExprKind::SaturatingWidthCast {
            value,
            from_ty,
            to_ty,
            from_range,
            to_range,
        } = &expr.kind
        else {
            unreachable!()
        };
        let from = from_range.ok_or(SirLoweringError::from(
            "saturating cast has no checked source bounds",
        ))?;
        let to = to_range.ok_or(SirLoweringError::from(
            "saturating cast has no checked target bounds",
        ))?;
        let source_ty = self.ty(from_ty);
        let target_ty = self.ty(to_ty);
        let value = self
            .lower_read_operand(value, "saturating conversion operand")?
            .value;
        let mut exits = Vec::new();
        for (needed, bound, op) in [
            (from.0 < to.0, to.0, BinaryOp::GreaterEqual),
            (from.1 > to.1, to.1, BinaryOp::LessEqual),
        ] {
            if needed {
                let limit = self.numeric_integer(&source_ty, bound)?;
                let condition = self.numeric_compare(op, value, limit)?;
                let failure = self.branch_candidate_test(condition)?;
                let success = self.control_state();
                self.restore_control_state(&failure);
                let clamped = self.numeric_integer(&target_ty, bound)?;
                exits.push(self.numeric_exit(clamped));
                self.restore_control_state(&success);
            }
        }
        let converted = self.numeric_cast(value, &target_ty)?;
        exits.push(self.numeric_exit(converted));
        self.merge_match_exits(exits, &target_ty)?
            .ok_or_else(|| SirLoweringError::from("saturating cast has no result"))
    }

    pub(super) fn lower_try_cast(&mut self, expr: &HirExpr) -> Result<ValueId, SirLoweringError> {
        let HirExprKind::TryWidthCast {
            value,
            from_ty,
            to_ty,
            kind,
            from_range,
            to_range,
        } = &expr.kind
        else {
            unreachable!()
        };
        let source_ty = self.ty(from_ty);
        let target_ty = self.ty(to_ty);
        let value = self
            .lower_read_operand(value, "checked conversion operand")?
            .value;
        let mut failures = match kind {
            TryConversionKind::IntToInt => self.integer_conversion_guards(
                value,
                &source_ty,
                from_range.ok_or(SirLoweringError::from(
                    "checked integer conversion has no source bounds",
                ))?,
                to_range.ok_or(SirLoweringError::from(
                    "checked integer conversion has no target bounds",
                ))?,
            )?,
            TryConversionKind::FloatToInt => self.float_integer_guards(
                value,
                &source_ty,
                to_range.ok_or(SirLoweringError::from(
                    "checked float conversion has no target bounds",
                ))?,
            )?,
            TryConversionKind::IntToFloat | TryConversionKind::FloatToFloat => Vec::new(),
        };
        // A float-to-integer cast only runs after ordered range checks. The
        // existing cast primitive also saturates rather than producing poison.
        let converted = self.numeric_cast(value, &target_ty)?;
        match kind {
            TryConversionKind::IntToFloat => failures.extend(self.float_integer_guards(
                converted,
                &target_ty,
                from_range.ok_or(SirLoweringError::from(
                    "checked float conversion has no source bounds",
                ))?,
            )?),
            TryConversionKind::FloatToFloat => {
                // Infinity round-trips but is deliberately not an exact
                // conversion. x - x is zero precisely for finite x.
                let difference = self.emit_typed(
                    Provenance::Synthesized,
                    &target_ty,
                    SemOpKind::Binary {
                        op: BinaryOp::Subtract,
                        lhs: Operand { value: converted },
                        rhs: Operand { value: converted },
                    },
                )?;
                let zero = self.emit_typed(
                    Provenance::Synthesized,
                    &target_ty,
                    SemOpKind::ConstFloat(0.0),
                )?;
                let finite = self.numeric_compare(BinaryOp::Equal, difference, zero)?;
                failures.push(self.branch_candidate_test(finite)?);
            }
            TryConversionKind::IntToInt | TryConversionKind::FloatToInt => {}
        }
        if *kind != TryConversionKind::IntToInt {
            let roundtrip = self.numeric_cast(converted, &source_ty)?;
            let exact = self.numeric_compare(BinaryOp::Equal, value, roundtrip)?;
            failures.push(self.branch_candidate_test(exact)?);
        }
        self.finish_try_cast(expr, converted, failures)
    }

    fn finish_try_cast(
        &mut self,
        expr: &HirExpr,
        converted: ValueId,
        failures: Vec<ControlState>,
    ) -> Result<ValueId, SirLoweringError> {
        let result_ty = self.ty(&expr.ty);
        let shape = self.service.require_variant_shape(&result_ty)?;
        let descriptor = &self.service.variant_shapes[shape.0 as usize];
        let variant = |name| {
            descriptor
                .variants
                .iter()
                .position(|v| v.name == name)
                .and_then(|index| u32::try_from(index).ok())
                .ok_or_else(|| {
                    SirLoweringError::from(format!(
                        "checked conversion Option shape has no {name} variant"
                    ))
                })
        };
        let some = variant("Some")?;
        let none = variant("None")?;
        let present = self.emit(
            expr,
            SemOpKind::VariantMake {
                shape,
                variant: some,
                fields: vec![Operand { value: converted }],
            },
        )?;
        if failures.is_empty() {
            return Ok(present);
        }
        let success = self.numeric_exit(present);
        self.merge_control_states(failures)?;
        let absent = self.emit(
            expr,
            SemOpKind::VariantMake {
                shape,
                variant: none,
                fields: Vec::new(),
            },
        )?;
        let failure = self.numeric_exit(absent);
        self.merge_match_exits(vec![success, failure], &result_ty)?
            .ok_or_else(|| SirLoweringError::from("checked conversion has no result"))
    }
}

impl Builder<'_, '_> {
    /// `math.abs`, `math.min` and `math.max` at the operand type this instance
    /// substitutes. Integers compare in their own signedness and width, and a
    /// signed `abs` negates through the checked subtraction that traps on the
    /// minimum. Floats use the `f64` runtime rows, which follow IEEE 754-2019
    /// `minimumNumber`/`maximumNumber`; an `f32` widens and narrows around
    /// them, which is exact for all three operations.
    pub(super) fn lower_numeric_math(
        &mut self,
        expr: &HirExpr,
        op: MathGenericOp,
        (args, evaluation_order): (&[HirExpr], &[usize]),
    ) -> Result<ValueId, SirLoweringError> {
        if matches!(op, MathGenericOp::ReplacesMin | MathGenericOp::ReplacesMax) {
            return self.lower_replaces_extreme(op, (args, evaluation_order));
        }
        let ty = self.ty(&expr.ty);
        let arity = if op == MathGenericOp::Abs { 1 } else { 2 };
        if args.len() != arity {
            return Err(format!("math {op:?} takes {arity} operands").into());
        }
        let mut operands = vec![None; arity];
        for index in crate::lower::evaluation_sequence(evaluation_order, arity) {
            if self.ty(&args[index].ty) != ty {
                return Err(format!("math {op:?} operand does not have the result type").into());
            }
            operands[index] = Some(self.lower_read_operand(&args[index], "math operand")?.value);
        }
        let operands: Vec<ValueId> = operands.into_iter().flatten().collect();
        // The operation, and an overflow it reports, belong to the call
        // rather than to its last operand.
        self.current_site = Some(expr.site);
        if ty.is_float() {
            return self.float_math(expr, op, &ty, &operands);
        }
        if !ty.is_integer() {
            return Err(format!("math {op:?} has no operation for `{ty}`").into());
        }
        let (candidate, condition) = match (op, operands.as_slice()) {
            (MathGenericOp::Abs, [value]) => {
                if ty.is_unsigned_integer() {
                    return Ok(*value);
                }
                let zero = self.numeric_integer(&ty, 0)?;
                let negative = self.numeric_compare(BinaryOp::Less, *value, zero)?;
                let otherwise = self.branch_candidate_test(negative)?;
                let negated = self.lower_checked_binary(
                    expr,
                    BinaryOp::Subtract,
                    Operand { value: zero },
                    Operand { value: *value },
                )?;
                let exits = vec![self.numeric_exit(negated), {
                    self.restore_control_state(&otherwise);
                    self.numeric_exit(*value)
                }];
                return self
                    .merge_match_exits(exits, &ty)?
                    .ok_or_else(|| SirLoweringError::from("math abs has no result"));
            }
            (MathGenericOp::Min, [left, right]) => (
                (*right, *left),
                self.numeric_compare(BinaryOp::Less, *right, *left)?,
            ),
            (MathGenericOp::Max, [left, right]) => (
                (*right, *left),
                self.numeric_compare(BinaryOp::Greater, *right, *left)?,
            ),
            _ => unreachable!("operand count and operation were checked above"),
        };
        let otherwise = self.branch_candidate_test(condition)?;
        let exits = vec![self.numeric_exit(candidate.0), {
            self.restore_control_state(&otherwise);
            self.numeric_exit(candidate.1)
        }];
        self.merge_match_exits(exits, &ty)?
            .ok_or_else(|| SirLoweringError::from("math min or max has no result"))
    }

    /// `math.replaces_min(candidate, best, ordered)`: whether a running
    /// minimum (or maximum) takes `candidate`. A float instance answers with
    /// `minimumNumber`/`maximumNumber`: the candidate replaces `best` when the
    /// operation's result differs from `best` bit for bit, so a NaN `best`
    /// loses, a NaN candidate never wins and `-0.0` replaces `+0.0`. Any other
    /// `PartialOrd` instance answers with `ordered`, the caller's own `<` or
    /// `>`, after reading each operand in evaluation order.
    fn lower_replaces_extreme(
        &mut self,
        op: MathGenericOp,
        (args, evaluation_order): (&[HirExpr], &[usize]),
    ) -> Result<ValueId, SirLoweringError> {
        let [candidate, best, ordered] = args else {
            return Err(format!("math {op:?} takes a candidate, a best and an order").into());
        };
        let ty = self.ty(&candidate.ty);
        if self.ty(&best.ty) != ty || self.ty(&ordered.ty) != ResolvedTy::Bool {
            return Err(format!("math {op:?} operands have mismatched types").into());
        }
        if !ty.is_float() {
            // Every operand is evaluated in order for its effects; the answer
            // is the caller's own comparison.
            let mut answer = None;
            let mut loans = Vec::new();
            for index in crate::lower::evaluation_sequence(evaluation_order, args.len()) {
                if index == 2 {
                    answer = Some(self.lower_read_operand(ordered, "math operand")?.value);
                } else {
                    self.lower_borrowed_read(&args[index], &mut loans)?;
                }
            }
            self.end_call_loans(&loans)?;
            return answer.ok_or_else(|| SirLoweringError::from("math order was not evaluated"));
        }
        let mut operands = [None, None];
        for index in crate::lower::evaluation_sequence(evaluation_order, args.len()) {
            // The caller's order is evaluated for its effects; the float
            // answer does not use it.
            let value = self.lower_read_operand(&args[index], "math operand")?.value;
            if index < 2 {
                operands[index] = Some(if ty == ResolvedTy::F64 {
                    value
                } else {
                    self.numeric_cast(value, &ResolvedTy::F64)?
                });
            }
        }
        let [Some(candidate_value), Some(best_value)] = operands else {
            return Err(format!("math {op:?} evaluated no operands").into());
        };
        let extreme = if op == MathGenericOp::ReplacesMin {
            MathGenericOp::Min
        } else {
            MathGenericOp::Max
        };
        let chosen = self.float_math(
            best,
            extreme,
            &ResolvedTy::F64,
            &[best_value, candidate_value],
        )?;
        let chosen_bits = self.float_bits(best, chosen)?;
        let best_bits = self.float_bits(best, best_value)?;
        self.numeric_compare(BinaryOp::NotEqual, chosen_bits, best_bits)
    }

    fn float_bits(&mut self, at: &HirExpr, value: ValueId) -> Result<ValueId, SirLoweringError> {
        let call = HirExpr {
            node: at.node,
            site: at.site,
            ty: ResolvedTy::U64,
            intent: at.intent,
            kind: HirExprKind::Literal(hew_hir::HirLiteral::Unit),
            span: at.span.clone(),
        };
        self.lower_runtime_operation_with(
            &call,
            hew_types::RuntimeCallFamily::FloatMethod(
                hew_types::runtime_call::FloatMethodOp::ToBits,
            ),
            (&[], &[]),
            true,
            &[(0, value)],
        )?
        .ok_or_else(|| SirLoweringError::from("float bits have no result"))
    }

    fn float_math(
        &mut self,
        expr: &HirExpr,
        op: MathGenericOp,
        ty: &ResolvedTy,
        operands: &[ValueId],
    ) -> Result<ValueId, SirLoweringError> {
        let widened = operands
            .iter()
            .enumerate()
            .map(|(index, value)| {
                let value = if *ty == ResolvedTy::F64 {
                    *value
                } else {
                    self.numeric_cast(*value, &ResolvedTy::F64)?
                };
                Ok((index, value))
            })
            .collect::<Result<Vec<_>, SirLoweringError>>()?;
        let family = hew_types::RuntimeCallFamily::MathIntrinsic(match op {
            MathGenericOp::Abs => MathIntrinsic::AbsF64,
            MathGenericOp::Min => MathIntrinsic::MinF64,
            MathGenericOp::Max => MathIntrinsic::MaxF64,
            MathGenericOp::ReplacesMin | MathGenericOp::ReplacesMax => {
                return Err("a replacement test is not a float operation".into())
            }
        });
        // The runtime row is typed `f64`; its call takes the widened operands
        // and returns `f64` whatever the source operand type.
        let call = HirExpr {
            node: expr.node,
            site: expr.site,
            ty: ResolvedTy::F64,
            intent: expr.intent,
            kind: HirExprKind::Literal(hew_hir::HirLiteral::Unit),
            span: expr.span.clone(),
        };
        let result = self
            .lower_runtime_operation_with(&call, family, (&[], &[]), true, &widened)?
            .ok_or_else(|| SirLoweringError::from("float math has no result"))?;
        if *ty == ResolvedTy::F64 {
            Ok(result)
        } else {
            self.numeric_cast(result, ty)
        }
    }
}
