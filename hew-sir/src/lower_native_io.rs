//! Borrowed native requests keep their inputs live through checked resumption.

use crate::SirLoweringError;

use super::{
    Builder, CallResult, Edge, HirExpr, Operand, OwnKind, ResolvedTy, SemOpKind, SemTerminator,
};
use crate::{BlockArg, BoundaryDecision, BoundaryOperand, SuspendKind, ValueDef};
use hew_types::runtime_call::{AsyncIoOp, SemaphoreOp};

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
        let argument_types = args.iter().map(|arg| self.ty(&arg.ty)).collect::<Vec<_>>();
        let result_ty = contract
            .instantiate(&self.service.module.defs, &argument_types, &declared_result)?
            .result_ty;
        // The suspension resumes with a Boolean. The canonical extern call
        // exposes the same outcome through its i32 C carrier.
        let to_c_truth = matches!(
            (&kind, &result_ty, &declared_result),
            (
                SuspendKind::SemaphoreAcquire {
                    operation: SemaphoreOp::AcquireTimeout
                },
                ResolvedTy::Bool,
                ResolvedTy::I32,
            )
        );
        if result_ty != declared_result && !to_c_truth {
            return Err("runtime suspension result differs from its declaration".into());
        }
        self.service.require_type_facts(&result_ty)?;
        let mut loans = Vec::new();
        let mut inputs = Vec::with_capacity(args.len());
        let argument_loan_depth = self.argument_receiver_loans.len();
        for (index, argument) in args.iter().enumerate() {
            let loan_floor = loans.len();
            let stable_tail = args[index + 1..]
                .iter()
                .all(|arg| Self::stable_argument_read(arg));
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
        self.set_terminator(SemTerminator::Suspend {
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
        })?;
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
        if own == OwnKind::Owned {
            self.owned_live.insert(value, result_ty);
        }
        if to_c_truth {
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
