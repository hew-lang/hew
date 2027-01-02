//! Borrowed native requests keep their inputs live through checked resumption.

use crate::SirLoweringError;

use super::{
    Builder, CallResult, CallUnwind, Edge, HirExpr, MatchExit, OpId, Operand, OwnKind, Provenance,
    ResolvedTy, SemTerminator, ValueId,
};
use crate::{BlockArg, BoundaryDecision, BoundaryOperand, SemOpKind, SuspendKind, ValueDef};
use hew_types::runtime_call::AsyncIoOp;

impl Builder<'_, '_> {
    pub(super) fn lower_native_io(
        &mut self,
        expression: &HirExpr,
        operation: AsyncIoOp,
        args: &[&HirExpr],
    ) -> Result<Option<crate::ValueId>, SirLoweringError> {
        self.lower_borrowed_native_suspend(
            expression,
            SuspendKind::NativeIo { operation },
            operation.contract(),
            args,
        )
    }

    pub(super) fn lower_borrowed_native_suspend(
        &mut self,
        expression: &HirExpr,
        kind: SuspendKind,
        contract: hew_types::runtime_call::RuntimeSemanticContract,
        args: &[&HirExpr],
    ) -> Result<Option<crate::ValueId>, SirLoweringError> {
        let declared_result = self.ty(&expression.ty);
        let semantic_result = match &kind {
            SuspendKind::SemaphoreAcquire { operation } => operation
                .source_extern_result(&declared_result)
                .ok_or("semaphore wait has an invalid extern result carrier")?,
            _ => &declared_result,
        };
        let argument_types = args.iter().map(|arg| self.ty(&arg.ty)).collect::<Vec<_>>();
        let result_ty = contract
            .instantiate(&self.service.module.defs, &argument_types, semantic_result)?
            .result_ty;
        if result_ty != *semantic_result {
            return Err("runtime suspension result differs from its declaration".into());
        }
        self.service.require_type_facts(&result_ty)?;
        let mut loans = Vec::new();
        let mut inputs = Vec::with_capacity(args.len());
        let argument_loan_depth = self.argument_receiver_loans.len();
        for (index, argument) in args.iter().enumerate() {
            let loan_floor = loans.len();
            let stable_tail = self.later_arguments_leave(
                argument,
                args[index + 1..].iter().map(|arg| (*arg, false)),
            )?;
            inputs.push(BoundaryOperand {
                operand: self.lower_call_read(argument, &mut loans, stable_tail, true)?,
                decision: BoundaryDecision::Borrow,
            });
            self.argument_receiver_loans
                .extend_from_slice(&loans[loan_floor..]);
        }
        self.argument_receiver_loans.truncate(argument_loan_depth);
        let live = self.owned_live.clone();
        let own = OwnKind::of_ty(&result_ty, self.service.checked_facts.rows())?;
        let raw = self.fresh_value();
        let value = self.fresh_value();
        let normal = self.new_block(vec![BlockArg {
            value,
            ty: result_ty.clone(),
            own,
        }]);
        let cancel = self.new_block(Vec::new());
        let unwind = self.new_block(Vec::new());
        self.set_terminator_with_provenance(
            SemTerminator::Suspend {
                kind,
                inputs,
                result: CallResult::Value(ValueDef {
                    id: raw,
                    ty: result_ty.clone(),
                    own,
                }),
                resumes: vec![Edge {
                    target: normal,
                    args: vec![Operand { value: raw }],
                }],
                cancel: Edge {
                    target: cancel,
                    args: vec![],
                },
                unwind: Edge {
                    target: unwind,
                    args: vec![],
                },
            },
            crate::Provenance::Site(expression.site),
        )?;
        // The physical operation guarantees producer quiescence before either
        // fault continuation can release a resource lent to the request.
        for cleanup in [cancel, unwind] {
            self.current = cleanup;
            self.owned_live = live.clone();
            self.end_call_loans(&loans)?;
            self.finish_fault_exit()?;
        }
        self.current = normal;
        self.owned_live = live;
        self.end_call_loans(&loans)?;
        let restore_carrier = result_ty != declared_result;
        if own == OwnKind::Owned {
            self.owned_live.insert(value, result_ty);
        }
        if restore_carrier {
            return self
                .emit(
                    expression,
                    SemOpKind::Cast {
                        value: Operand { value },
                        to: declared_result,
                    },
                )
                .map(Some);
        }
        Ok(Some(value))
    }
}

impl Builder<'_, '_> {
    /// These scalar operations share the runtime's monotonic clock and the
    /// installed invocation. No hidden argument crosses the source ABI.
    pub(super) fn deadline_call(
        &mut self,
        symbol: &str,
        input: Option<(ValueId, ResolvedTy)>,
        ty: ResolvedTy,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let declaration = self
            .service
            .module
            .defs
            .lookup_builtin_callable(hew_types::Symbol::intern(symbol))
            .ok_or("deadline operation has no compiler identity")?;
        let params = input
            .iter()
            .map(|(_, ty)| hew_types::CallableParameter::borrowed(ty.clone()))
            .collect();
        let args = input
            .into_iter()
            .map(|(value, _)| BoundaryOperand {
                operand: Operand { value },
                decision: BoundaryDecision::Copy,
            })
            .collect();
        let (result, normal, value) = if ty == ResolvedTy::Unit {
            (
                CallResult::Unit,
                Edge {
                    target: self.new_block(vec![]),
                    args: vec![],
                },
                None,
            )
        } else {
            self.service.require_type_facts(&ty)?;
            let raw = self.fresh_value();
            let value = self.fresh_value();
            let target = self.new_block(vec![BlockArg {
                value,
                ty: ty.clone(),
                own: OwnKind::None,
            }]);
            (
                CallResult::Value(ValueDef {
                    id: raw,
                    ty: ty.clone(),
                    own: OwnKind::None,
                }),
                Edge {
                    target,
                    args: vec![Operand { value: raw }],
                },
                Some(value),
            )
        };
        let id = OpId(self.ops);
        self.ops += 1;
        let target = normal.target;
        self.set_terminator(SemTerminator::ExternCall {
            id,
            signature: Box::new(crate::ExternSignature {
                failure_domain: hew_types::CallableFailureDomain::Abort,
                declaration,
                symbol: symbol.into(),
                params,
                result: ty,
                runtime_capability: Some(hew_types::ExternRuntimeCapability::Value),
                offload: None,
                c_variadic: None,
            }),
            args,
            result,
            normal,
            unwind: CallUnwind::NotApplicable,
        })?;
        self.current = target;
        Ok(value)
    }

    pub(super) fn enter_io_deadline(
        &mut self,
        timeout: Option<ValueId>,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let Some(timeout) = timeout else {
            return Ok(None);
        };
        self.deadline_call(
            "hew_io_deadline_enter",
            Some((timeout, ResolvedTy::Duration)),
            ResolvedTy::I64,
        )
    }

    /// A foreign call cannot run with a pending fault. Use the compiler
    /// cleanup park to preserve it across the infallible cap restoration.
    pub(super) fn unwind_io_deadline(
        &mut self,
        previous: Option<ValueId>,
    ) -> Result<(), SirLoweringError> {
        if previous.is_none() {
            return Ok(());
        }
        let park = self.scope_park(None);
        let body = self.new_block(vec![]);
        self.set_terminator(SemTerminator::EnterDefer {
            defer: None,
            park,
            body: Edge {
                target: body,
                args: vec![],
            },
        })?;
        self.current = body;
        self.leave_io_deadline(previous)?;
        let next = self.new_block(vec![]);
        self.set_terminator(SemTerminator::FinishDefer {
            defer: None,
            park,
            next: Edge {
                target: next,
                args: vec![],
            },
        })?;
        self.current = next;
        // As with a deferred action on the fault path, both continuations
        // rejoin the same bounded cleanup ladder.
        let resume = self.new_block(vec![]);
        let edge = Edge {
            target: resume,
            args: vec![],
        };
        self.set_terminator(SemTerminator::CleanupDispatch {
            normal: edge.clone(),
            fault: edge,
        })?;
        self.current = resume;
        Ok(())
    }

    pub(super) fn leave_io_deadline(
        &mut self,
        previous: Option<ValueId>,
    ) -> Result<(), SirLoweringError> {
        if let Some(previous) = previous {
            self.deadline_call(
                "hew_io_deadline_leave",
                Some((previous, ResolvedTy::I64)),
                ResolvedTy::Unit,
            )?;
        }
        Ok(())
    }

    pub(super) fn lower_deadline_remaining(
        &mut self,
        expr: &HirExpr,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let ty = self.ty(&expr.ty);
        let shape = self.service.require_variant_shape(&ty)?;
        let descriptor = &self.service.variant_shapes[shape.0 as usize];
        let some = descriptor
            .runtime_tag(crate::RuntimeVariantRole::OptionSome)
            .ok_or("missing Option.Some")?;
        let none = descriptor
            .runtime_tag(crate::RuntimeVariantRole::OptionNone)
            .ok_or("missing Option.None")?;
        let remaining = self
            .deadline_call("hew_deadline_remaining", None, ResolvedTy::Duration)?
            .ok_or("missing remaining duration")?;
        let zero = self.emit_typed(
            Provenance::Site(expr.site),
            &ResolvedTy::Duration,
            SemOpKind::ConstDuration(0),
        )?;
        let present = self.emit_typed(
            Provenance::Site(expr.site),
            &ResolvedTy::Bool,
            SemOpKind::Binary {
                op: hew_parser::ast::BinaryOp::GreaterEqual,
                lhs: Operand { value: remaining },
                rhs: Operand { value: zero },
            },
        )?;
        let absent = self.branch_candidate_test(present)?;
        let value = self.emit_variant_make(
            shape,
            some,
            &ty,
            &[BlockArg {
                value: remaining,
                ty: ResolvedTy::Duration,
                own: OwnKind::None,
            }],
        )?;
        let found = MatchExit {
            state: self.control_state(),
            result: Some(Operand { value }),
        };
        self.restore_control_state(&absent);
        let value = self.emit_variant_make(shape, none, &ty, &[])?;
        let missing = MatchExit {
            state: self.control_state(),
            result: Some(Operand { value }),
        };
        self.merge_match_exits(vec![found, missing], &ty)
    }
}
