//! Mutable method calls use ordinary callable boundaries and canonical places.

use crate::SirLoweringError;

use super::projection::OpenOwner;
use super::writable::{WritablePath, Writeback};
use super::{BindingPlace, Builder, PreparedCallee, ScalarAggregateParent};
use crate::{
    BoundaryDecision, BoundaryOperand, Operand, OwnKind, PlaceId, Provenance, SemOpKind,
    SemParamPassing, ValueId,
};
use hew_hir::BindingId;
use hew_hir::{HirExpr, HirExprKind, IntentKind};
use hew_types::{CallTarget, ResolvedTy};

/// Where a `var self` call's receiver comes from and returns to, on the
/// normal edge and, handed back, on the fault edge.
pub(super) enum ReceiverSeat {
    /// A place of this body the call took: re-initialized on both edges.
    Taken(PlaceId),
    /// A place a staged call copied: its value stays until the call returns.
    Copied(PlaceId),
    /// A plain SSA binding, rebuilt around the returned receiver.
    Scalar {
        binding: BindingId,
        parents: Vec<ScalarAggregateParent>,
    },
    /// A field beneath an owner the call opened: the owner is closed around
    /// the returned receiver.
    Opened(OpenOwner),
    /// A staged copy of a field beneath a whole owner, assigned back through
    /// the owner.
    StagedBeneath { root: PlaceId, base: BindingPlace },
    /// A collection element read out through an indexed path: the updated
    /// element is published back through the path, leaf outwards.
    Element(Writeback),
}

impl ReceiverSeat {
    /// Where a failing call hands its receiver back: where the normal edge
    /// publishes it, so the caller sees the receiver as last written.
    fn on_fault(&self) -> Self {
        match self {
            Self::Taken(place) => Self::Taken(*place),
            Self::Copied(place) => Self::Copied(*place),
            Self::Scalar { binding, parents } => Self::Scalar {
                binding: *binding,
                parents: parents.clone(),
            },
            Self::Opened(owner) => Self::Opened(owner.clone()),
            Self::StagedBeneath { root, base } => Self::StagedBeneath {
                root: *root,
                base: base.clone(),
            },
            Self::Element(writeback) => Self::Element(writeback.clone()),
        }
    }
}

impl Builder<'_, '_> {
    pub(super) fn lower_prepared_var_self_call(
        &mut self,
        expr: &HirExpr,
        scope: crate::TaskScopeId,
        loans: &mut Vec<ValueId>,
    ) -> Result<ValueId, SirLoweringError> {
        let HirExprKind::VarSelfMethodCall {
            receiver,
            receiver_update,
            call_target,
            target,
            args,
            evaluation_order,
            ..
        } = &expr.kind
        else {
            return Err("prepared mutable call requires its checked method".into());
        };
        if let Some(target) = self.instantiated_dyn_target(&receiver.ty, call_target)? {
            return self
                .lower_dyn_call_in_scope(
                    expr,
                    receiver,
                    &target,
                    args,
                    evaluation_order,
                    true,
                    Some(scope),
                    loans,
                )?
                .ok_or_else(|| "prepared mutable dispatch has no task".into());
        }
        let ty = self.ty(&receiver.ty);
        let callee = self.resolve_mutable_callee(expr, call_target, target, &ty)?;
        let mut signature = callee.signature;
        if !signature.hands_back_receiver() || signature.params[0].ty != ty {
            return Err("prepared mutable method lacks its receiver handback contract".into());
        }
        let output = signature
            .erased_return_ty(
                SemParamPassing::BorrowMut,
                self.service.checked_facts.rows(),
            )?
            .clone();
        signature.params.remove(0);
        signature.return_ty = output;
        let provenance = Provenance::Site(receiver.site);
        let value = if matches!(
            self.projection_chain(receiver)?.0.kind,
            HirExprKind::Index { .. } | HirExprKind::BorrowedIndex { .. }
        ) {
            // As for a mutable `dyn` call: evaluate each index once, acquire
            // the element after the arguments, and keep its exclusive loan
            // until the invocation hands it back, finishes or loses.
            let path = self.resolve_writable_path(receiver)?;
            let mut arguments =
                self.lower_user_arguments(args, evaluation_order, &signature.params, loans)?;
            let (owner, writeback) =
                self.acquire_indexed_receiver(path, &mut arguments, loans, &provenance)?;
            let loan = self.emit_typed(
                provenance,
                &ty,
                SemOpKind::BeginBorrow {
                    owner: Operand { value: owner },
                },
            )?;
            self.indexed_receiver_loans.insert(loan, (owner, writeback));
            loans.push(loan);
            (loan, arguments)
        } else {
            let mut arguments =
                self.lower_user_arguments(args, evaluation_order, &signature.params, loans)?;
            let place = self.resolve_mutable_place(receiver)?;
            // An argument that borrows the receiver is copied first, as in
            // an ordinary call: `b.append(b)` passes the old `b`.
            if let Some(selected) = self.owned_projection(&place)? {
                let root = self.place_borrow_root(selected)?;
                self.snapshot_arguments_rooted_at(root, &mut arguments, loans, &provenance)?;
            }
            (
                self.lower_place_read(receiver, loans, true)?.value,
                arguments,
            )
        };
        let (value, arguments) = value;
        self.service
            .record_checked_call(self.callable.id, expr.site, callee.id);
        self.emit_prepared_call(
            expr,
            scope,
            crate::InvocationCallee::Mutable {
                target: callee.id,
                receiver: BoundaryOperand {
                    operand: Operand { value },
                    decision: BoundaryDecision::BorrowMut,
                },
                update: *receiver_update,
            },
            signature,
            arguments,
            loans,
        )
    }

    #[allow(
        clippy::too_many_lines,
        reason = "receiver acquisition and normal writeback share one exact source place"
    )]
    pub(super) fn lower_var_self_call(
        &mut self,
        expr: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        let HirExprKind::VarSelfMethodCall {
            receiver,
            receiver_update,
            call_target,
            target,
            args,
            evaluation_order,
            ret_ty,
            receiver_ty,
            ..
        } = &expr.kind
        else {
            return Err("mutable method lowering requires a var-self call".into());
        };
        if let Some(target) = self.instantiated_dyn_target(&receiver.ty, call_target)? {
            let required = self.ty(&expr.ty) != ResolvedTy::Unit;
            return match self.lower_dyn_call(
                expr,
                receiver,
                &target,
                args,
                evaluation_order,
                required,
            )? {
                Some(value) => Ok(value),
                None if !required => self.emit(expr, SemOpKind::ConstUnit),
                None => Err("mutable dispatch produced no value".into()),
            };
        }
        let receiver_ty = self.ty(receiver_ty);
        if receiver_ty.generator_parts().is_some()
            && self.service.callable_facts.is_iterator_next(call_target)
        {
            if !args.is_empty() {
                return Err("generator Iterator.next has unexpected arguments".into());
            }
            return self.lower_generator_next(expr, receiver);
        }
        let callee = self.resolve_mutable_callee(expr, call_target, target, &receiver_ty)?;
        let callee = self.service.direct_body(callee);
        let source = self
            .service
            .table
            .functions_by_item
            .get(&callee.function)
            .ok_or_else(|| {
                SirLoweringError::from("mutable method has no HIR source declaration".to_string())
            })?;
        if source
            .params
            .first()
            .is_none_or(|param| source.var_self_receiver != Some(param.id))
        {
            return Err("mutable method target has no exact var-self receiver contract".into());
        }
        let return_ty = self.ty(ret_ty);
        let signature = callee.signature;
        let dual_return_ty = ResolvedTy::Tuple(vec![return_ty.clone(), receiver_ty.clone()]);
        if receiver.intent != IntentKind::Consume
            || self.ty(&receiver.ty) != receiver_ty
            || self.ty(&expr.ty) != return_ty
            || signature.return_ty != dual_return_ty
            || signature.params.len() != args.len() + 1
            || signature.params[0].ty != receiver_ty
        {
            return Err(format!(
                "mutable method `{}` differs from its checked receiver and dual-return signature: receiver {receiver_ty:?}, result {return_ty:?}, signature {signature:?}",
                self.service.module.defs.path(callee.declaration)
            ).into());
        }
        self.service.require_type_facts(&receiver_ty)?;
        if *receiver_update == hew_types::ReceiverUpdate::Staged
            && self
                .service
                .checked_facts
                .rows()
                .get(&hew_types::TypeInstanceKey(receiver_ty.clone()))
                .is_none_or(|facts| facts.clone == hew_types::CloneKind::None)
        {
            return Err("staged mutable receiver requires an independent value copy".into());
        }
        let owns_receiver =
            OwnKind::of_ty(&receiver_ty, self.service.checked_facts.rows())? == OwnKind::Owned;
        let passing = if owns_receiver {
            SemParamPassing::Consume
        } else {
            SemParamPassing::ReadOnly
        };
        if signature.params[0].passing != passing {
            return Err(
                "mutable method receiver passing differs from its exact ownership contract".into(),
            );
        }
        let path = self.resolve_writable_path(receiver)?;
        let provenance = Provenance::Site(expr.site);
        let mut loans = Vec::new();
        let mut arguments =
            self.lower_user_arguments(args, evaluation_order, &signature.params[1..], &mut loans)?;
        // Argument temporaries end with their evaluation (D634(2)), after
        // the receiver is back in its place. Only what acquiring the receiver
        // makes belongs to this call.
        let mut outside: std::collections::HashSet<ValueId> =
            self.owned_live.keys().copied().collect();

        // Later arguments may replace this binding or one of its sibling fields.
        // Acquire its current value only after those effects have completed.
        let staged = *receiver_update == hew_types::ReceiverUpdate::Staged;
        let (value, seat) = self.acquire_receiver(
            path,
            &receiver_ty,
            owns_receiver,
            staged,
            &mut arguments,
            &mut loans,
            &provenance,
        )?;
        // An opened owner's other fields, and the collections an indexed
        // path holds, outlive the call; they are not call temporaries.
        match &seat {
            ReceiverSeat::Opened(owner) => outside.extend(owner.siblings()),
            ReceiverSeat::Element(writeback) => {
                outside.extend(writeback.held());
                if staged {
                    outside.insert(self.slot_recovery.last().expect("staged element").0);
                }
            }
            _ => {}
        }
        let value = if owns_receiver {
            self.owned_live.remove(&value);
            self.emit_typed(
                provenance.clone(),
                &receiver_ty,
                SemOpKind::Move {
                    source: Operand { value },
                },
            )?
        } else {
            value
        };
        arguments.insert(
            0,
            BoundaryOperand {
                operand: Operand { value },
                decision: if owns_receiver {
                    BoundaryDecision::Move
                } else {
                    BoundaryDecision::Copy
                },
            },
        );
        // A failing callee hands the receiver back as last written; it goes
        // where the normal edge would publish it. A staged receiver's place
        // kept its value, so the handed-back copy is released instead.
        let handback = signature
            .hands_back_receiver()
            .then(|| super::FaultHandback {
                ty: receiver_ty.clone(),
                own: if owns_receiver {
                    OwnKind::Owned
                } else {
                    OwnKind::None
                },
                seat: (!staged).then(|| seat.on_fault()),
                provenance: provenance.clone(),
            });
        // The call's own intermediates (snapshot copies) are released once
        // the receiver is back in its place: cleanup on a failing release
        // must find the receiver's owner whole.
        let intermediates: Vec<ValueId> = self
            .owned_live
            .keys()
            .filter(|value| {
                !outside.contains(value)
                    && !arguments.iter().any(|argument| {
                        argument.decision == BoundaryDecision::Move
                            && argument.operand.value == **value
                    })
            })
            .copied()
            .collect();
        let result = self
            .finish_user_call(
                PreparedCallee::Direct {
                    target: callee.id,
                    site: Some(expr.site),
                },
                signature,
                arguments,
                &loans,
                &[],
                true,
                handback,
            )?
            .ok_or_else(|| {
                SirLoweringError::from(
                    "mutable method did not return its result and receiver".to_string(),
                )
            })?;
        let shape = self.service.require_aggregate_shape(&dual_return_ty)?;
        let fields =
            self.emit_destructure_value(result, &dual_return_ty, shape, provenance.clone())?;
        let staged_original = if staged && matches!(seat, ReceiverSeat::Element(_)) {
            self.slot_recovery.pop()
        } else {
            None
        };
        self.publish_receiver(seat, fields[1].id, provenance)?;
        if let Some((original, _)) = staged_original {
            if self.owned_live.contains_key(&original) {
                self.emit_destroy(original)?;
            }
        }
        for value in intermediates.into_iter().rev() {
            self.emit_destroy(value)?;
        }
        Ok(fields[0].id)
    }

    fn resolve_mutable_callee(
        &mut self,
        expr: &HirExpr,
        call_target: &CallTarget,
        target: &hew_hir::HirVarSelfMethodTarget,
        receiver_ty: &ResolvedTy,
    ) -> Result<crate::SemCallable, SirLoweringError> {
        Ok(match call_target {
            CallTarget::User(declaration) | CallTarget::ImplMethod(declaration) => self
                .service
                .resolve_direct_call(*declaration, expr.site, &self.substitution)?,
            // A generic body reaches `it.next()` through its bound; the
            // implementation is selected here, from the receiver type this
            // instance substituted.
            CallTarget::StaticTraitMethod {
                declaring_trait,
                method,
            } => {
                let hew_hir::HirVarSelfMethodTarget::StaticTrait { trait_args, .. } = target else {
                    return Err("mutable trait call has no checked trait arguments".into());
                };
                let trait_args: Vec<_> = trait_args.iter().map(|ty| self.ty(ty)).collect();
                self.service.resolve_static_trait_call(
                    *declaring_trait,
                    *method,
                    receiver_ty,
                    &trait_args,
                    expr.site,
                    &self.substitution,
                )?
            }
            _ => {
                return Err(
                    "mutable method requires a resolved direct or static-trait declaration".into(),
                )
            }
        })
    }

    /// Indexed receivers leave their collection only after argument evaluation.
    /// All aliases of the enclosing owner must have been snapshotted first.
    pub(super) fn acquire_indexed_receiver(
        &mut self,
        path: WritablePath,
        arguments: &mut [BoundaryOperand],
        loans: &mut Vec<ValueId>,
        provenance: &Provenance,
    ) -> Result<(ValueId, Writeback), SirLoweringError> {
        let owner = match self.whole_owner_root(&path.base)? {
            Some(root) => root,
            None => self
                .owned_projection(&path.base)?
                .ok_or(SirLoweringError::from(
                    "indexed receiver has no owning seat",
                ))?,
        };
        let root = self.place_borrow_root(owner)?;
        self.snapshot_arguments_rooted_at(root, arguments, loans, provenance)?;
        self.acquire_indexed_path(path, provenance)
    }

    /// Take, copy or open the receiver's place for the call, and name where
    /// the receiver returns to.
    #[allow(
        clippy::too_many_arguments,
        reason = "the receiver place, its ownership and the call's argument loans are one acquisition"
    )]
    fn acquire_receiver(
        &mut self,
        path: WritablePath,
        receiver_ty: &ResolvedTy,
        owns_receiver: bool,
        staged: bool,
        arguments: &mut [BoundaryOperand],
        loans: &mut Vec<ValueId>,
        provenance: &Provenance,
    ) -> Result<(ValueId, ReceiverSeat), SirLoweringError> {
        let place = &path.base;
        if Self::path_is_indexed(&path) {
            let (value, writeback) =
                self.acquire_indexed_receiver(path, arguments, loans, provenance)?;
            if staged {
                // Machine transitions alone keep their old value on failure.
                self.slot_recovery.push((value, writeback.clone()));
                // A bit-copy receiver is already a value of its own.
                if !owns_receiver {
                    return Ok((value, ReceiverSeat::Element(writeback)));
                }
                let copy = self.emit_typed(
                    provenance.clone(),
                    receiver_ty,
                    SemOpKind::CopyValue {
                        source: Operand { value },
                    },
                )?;
                return Ok((copy, ReceiverSeat::Element(writeback)));
            }
            return Ok((value, ReceiverSeat::Element(writeback)));
        }
        if let Some(selected) = self.owned_projection(place)? {
            let root = self.place_borrow_root(selected)?;
            self.snapshot_arguments_rooted_at(root, arguments, loans, provenance)?;
            // The call takes its receiver's place, which is re-initialized on
            // both edges. A staged receiver works on a copy instead.
            let take = !staged;
            let value = self.emit_typed(
                provenance.clone(),
                receiver_ty,
                if take {
                    SemOpKind::LoadTake { place: selected }
                } else {
                    SemOpKind::LoadCopy { place: selected }
                },
            )?;
            let seat = if take {
                ReceiverSeat::Taken(selected)
            } else {
                ReceiverSeat::Copied(selected)
            };
            return Ok((value, seat));
        }
        if let Some(root) = self.whole_owner_root(place)? {
            let borrow_root = self.place_borrow_root(root)?;
            self.snapshot_arguments_rooted_at(borrow_root, arguments, loans, provenance)?;
            if staged {
                let value = self.copy_through_whole_owner(
                    root,
                    place,
                    provenance,
                    "a staged machine step",
                )?;
                let seat = ReceiverSeat::StagedBeneath {
                    root,
                    base: place.clone(),
                };
                return Ok((value, seat));
            }
            let (value, owner) = self.open_owner(root, place, provenance)?;
            return Ok((value, ReceiverSeat::Opened(owner)));
        }
        if owns_receiver {
            return Err("mutable method receiver has no owning place".into());
        }
        let (value, parents) = self.take_scalar_place(place, provenance)?;
        Ok((
            value,
            ReceiverSeat::Scalar {
                binding: path.base.binding,
                parents,
            },
        ))
    }

    /// Return a `var self` receiver to the place it came from.
    pub(super) fn publish_receiver(
        &mut self,
        seat: ReceiverSeat,
        value: ValueId,
        provenance: Provenance,
    ) -> Result<(), SirLoweringError> {
        match seat {
            ReceiverSeat::Taken(place) => self.restore_taken_place(place, value, provenance),
            ReceiverSeat::Copied(place) => self.store_projected(place, value, provenance),
            ReceiverSeat::Scalar { binding, parents } => {
                self.replace_scalar_aggregate_leaf(binding, value, parents, &provenance)
            }
            ReceiverSeat::Opened(owner) => self.close_owner(owner, value, provenance),
            ReceiverSeat::StagedBeneath { root, base } => {
                self.assign_through_whole_owner(root, &base, value, provenance)
            }
            ReceiverSeat::Element(writeback) => {
                self.publish_indexed_path(writeback, value, &provenance)
            }
        }
    }
}
