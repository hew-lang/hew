//! Task selection borrows readiness and transfers only the winning task.

use crate::SirLoweringError;

use super::{BindingTarget, Builder, MatchExit, OwnedBindingUse};
use crate::{
    BlockArg, BoundaryDecision, BoundaryOperand, CallResult, Edge, Operand, OwnKind, Provenance,
    SemOpKind, SemTerminator, SuspendKind, ValueDef, ValueId,
};
use hew_hir::{HirBinding, HirExpr, HirSelect, HirSelectArmKind};
use hew_types::ResolvedTy;

/// One evaluated `select` source, in arm order.
enum SelectSource {
    /// An ephemeral invocation owns its request until selected or abandoned.
    ActorCall(super::actor::StartedActorCall),
    /// A select-local prepared invocation with parent-retained argument loans.
    Call { task: ValueId, output: ResolvedTy },
    /// A prepared task handle the winning arm awaits.
    Task {
        target: BindingTarget,
        ty: ResolvedTy,
        output: ResolvedTy,
    },
    /// The receiver is evaluated once and held through the winning call.
    Connection {
        receiver: ValueId,
        deadline: Option<ValueId>,
        loans: Vec<ValueId>,
    },
    /// A borrowed pipe stream the winning arm receives from. `output` is
    /// the `Option<T>` the arm binds.
    Stream {
        stream: Operand,
        loans: Vec<ValueId>,
        output: ResolvedTy,
    },
}

impl Builder<'_, '_> {
    #[expect(
        clippy::too_many_lines,
        reason = "selection evaluation, observation and branch ownership form one boundary"
    )]
    pub(super) fn lower_task_select(
        &mut self,
        expression: &HirExpr,
        select: &HirSelect,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        self.require_task_boundary_outside_defer(&expression.span, "select")?;
        let outer_live = self.owned_live.clone();
        let has_calls = select.arms.iter().any(|arm| matches!(&arm.kind, HirSelectArmKind::Call { call } if matches!(call.kind, hew_hir::HirExprKind::Call { .. } | hew_hir::HirExprKind::CallTraitMethodStatic { .. } | hew_hir::HirExprKind::VarSelfMethodCall { .. } | hew_hir::HirExprKind::CallDynMethod { .. })));
        let call_scope = if has_calls {
            self.open_scope();
            let scope = self.enter_task_scope()?;
            self.task_scopes
                .last_mut()
                .expect("entered select scope")
                .calls_only = true;
            Some(scope)
        } else {
            None
        };
        let outer_bindings = self.bindings.keys().copied().collect();
        let probe_depth = self.argument_receiver_loans.len();
        let result_ty = self.ty(&expression.ty);
        let provenance = Provenance::Site(expression.site);
        let mut sources: Vec<(usize, SelectSource)> = Vec::new();
        let mut timer = None;
        let mut inputs = Vec::new();
        let mut loans = Vec::new();
        let loan_depth = self.argument_receiver_loans.len();
        // Borrow each source as it is evaluated. Later operands cannot replace
        // a prepared task; their failure edges share call-argument loan cleanup.
        for (arm_index, arm) in select.arms.iter().enumerate() {
            match &arm.kind {
                HirSelectArmKind::TaskAwait { task } => {
                    self.require_consuming_capture(task)?;
                    let ty = self.ty(&task.ty);
                    let ResolvedTy::Task(output) = &ty else {
                        return Err("task selection operand lacks its checked output".into());
                    };
                    let target = if let Some(place) = self.expression_projection(task)? {
                        BindingTarget::Place(place)
                    } else {
                        let value =
                            self.lower_expr_with_binding_use(task, OwnedBindingUse::Move)?;
                        if self.value_own_kind(value) != Some(OwnKind::Owned) {
                            return Err("task selection requires an owning task handle".into());
                        }
                        BindingTarget::Value(value)
                    };
                    let value = match target {
                        BindingTarget::Place(place) => {
                            let value = self.emit_typed(
                                provenance.clone(),
                                &ty,
                                SemOpKind::LoadBorrow { place },
                            )?;
                            loans.push(value);
                            self.argument_receiver_loans.push(value);
                            value
                        }
                        BindingTarget::Value(value) => value,
                    };
                    inputs.push(BoundaryOperand {
                        operand: Operand { value },
                        decision: BoundaryDecision::Borrow,
                    });
                    sources.push((
                        arm_index,
                        SelectSource::Task {
                            target,
                            ty: ty.clone(),
                            output: *output.clone(),
                        },
                    ));
                }
                HirSelectArmKind::ConnectionReceive { call } => {
                    let hew_hir::HirExprKind::Call { args, .. } = &call.kind else {
                        return Err("connection receive lacks its checked direct call".into());
                    };
                    let (receiver, timeout) = match args.as_slice() {
                        [receiver] => (receiver, None),
                        [receiver, duration]
                            if self.service.module.io_timeouts.contains(&call.site) =>
                        {
                            (receiver, Some(duration))
                        }
                        _ => {
                            return Err(
                                "connection receive requires a receiver and optional timeout"
                                    .into(),
                            )
                        }
                    };
                    let floor = loans.len();
                    let operand = self.lower_borrowed_read(receiver, &mut loans)?;
                    self.argument_receiver_loans
                        .extend_from_slice(&loans[floor..]);
                    // Evaluate the timeout once, before later arms. A copied absolute
                    // deadline immediately follows its borrowed connection.
                    let deadline = if let Some(duration) = timeout {
                        let duration =
                            self.lower_read_operand(duration, "socket receive timeout")?;
                        self.deadline_call(
                            "hew_io_deadline_capture",
                            Some((duration.value, ResolvedTy::Duration)),
                            ResolvedTy::I64,
                        )?
                    } else {
                        None
                    };
                    sources.push((
                        arm_index,
                        SelectSource::Connection {
                            deadline,
                            receiver: operand.value,
                            loans: loans[floor..].to_vec(),
                        },
                    ));
                    inputs.push(BoundaryOperand {
                        operand,
                        decision: BoundaryDecision::Borrow,
                    });
                    if let Some(value) = deadline {
                        inputs.push(BoundaryOperand {
                            operand: Operand { value },
                            decision: BoundaryDecision::Copy,
                        });
                    }
                }
                HirSelectArmKind::StreamNext { stream } => {
                    // The selection observes readiness only: the winning arm
                    // performs the ordinary receive on its own borrow.
                    let ty = self.ty(&stream.ty);
                    let element = crate::stream_element(&ty)
                        .ok_or(SirLoweringError::from(
                            "stream selection operand lacks its element type",
                        ))?
                        .clone();
                    let source_loan_depth = loans.len();
                    let operand = self.lower_borrowed_read(stream, &mut loans)?;
                    let source_loans = loans[source_loan_depth..].to_vec();
                    self.argument_receiver_loans
                        .extend(source_loans.iter().copied());
                    inputs.push(BoundaryOperand {
                        operand: operand.clone(),
                        decision: BoundaryDecision::Borrow,
                    });
                    sources.push((
                        arm_index,
                        SelectSource::Stream {
                            stream: operand,
                            loans: source_loans,
                            output: ResolvedTy::named_builtin(
                                hew_types::BuiltinType::Option,
                                vec![element],
                            ),
                        },
                    ));
                }
                HirSelectArmKind::Call { call } => {
                    if matches!(
                        call.kind,
                        hew_hir::HirExprKind::Call { .. }
                            | hew_hir::HirExprKind::CallTraitMethodStatic { .. }
                            | hew_hir::HirExprKind::VarSelfMethodCall { .. }
                            | hew_hir::HirExprKind::CallDynMethod { .. }
                    ) {
                        let scope = call_scope.ok_or(SirLoweringError::from(
                            "prepared call has no private select scope",
                        ))?;
                        let floor = loans.len();
                        let task = self.lower_select_call(call, scope, &mut loans)?;
                        self.argument_receiver_loans
                            .extend_from_slice(&loans[floor..]);
                        inputs.push(BoundaryOperand {
                            operand: Operand { value: task },
                            decision: BoundaryDecision::Borrow,
                        });
                        sources.push((
                            arm_index,
                            SelectSource::Call {
                                task,
                                output: self.ty(&call.ty),
                            },
                        ));
                        continue;
                    }
                    let Some(started) = self.lower_actor_select_start(call)? else {
                        return Ok(None);
                    };
                    inputs.push(BoundaryOperand {
                        operand: Operand {
                            value: started.operation,
                        },
                        decision: BoundaryDecision::Borrow,
                    });
                    sources.push((arm_index, SelectSource::ActorCall(started)));
                }
                HirSelectArmKind::AfterTimer { duration } => {
                    if timer.is_some() || self.ty(&duration.ty) != ResolvedTy::Duration {
                        return Err("task selection requires at most one duration timer".into());
                    }
                    timer = Some(self.lower_read_operand(duration, "selection timer")?);
                }
            }
        }
        if sources.is_empty() && timer.is_none() {
            return Err("task selection has no arms".into());
        }
        if let Some(duration) = &timer {
            inputs.push(BoundaryOperand {
                operand: duration.clone(),
                decision: BoundaryDecision::Copy,
            });
        }
        let raw = self.fresh_value();
        let selected = self.fresh_value();
        let resumed = self.new_block(vec![BlockArg {
            value: selected,
            ty: ResolvedTy::I64,
            own: OwnKind::None,
        }]);
        let cancel = self.new_block(Vec::new());
        let unwind = self.new_block(Vec::new());
        let inherited = self.control_state();
        self.set_terminator_with_provenance(
            SemTerminator::Suspend {
                kind: SuspendKind::Select {
                    has_timeout: timer.is_some(),
                    order: select.order,
                },
                inputs,
                result: CallResult::Value(ValueDef {
                    id: raw,
                    ty: ResolvedTy::I64,
                    own: OwnKind::None,
                }),
                resumes: vec![Edge {
                    target: resumed,
                    args: vec![Operand { value: raw }],
                }],
                cancel: Edge {
                    target: cancel,
                    args: Vec::new(),
                },
                unwind: Edge {
                    target: unwind,
                    args: Vec::new(),
                },
            },
            provenance.clone(),
        )?;
        for cleanup in [cancel, unwind] {
            self.restore_control_state(&inherited);
            self.current = cleanup;
            if let Some(scope) = call_scope {
                self.finish_task_scope(scope, crate::TaskScopeJoinMode::PropagateFault)?;
            }
            self.end_call_loans(&loans)?;
            self.argument_receiver_loans.truncate(loan_depth);
            self.finish_fault_exit()?;
        }
        self.restore_control_state(&inherited);
        self.current = resumed;
        let mut exits = Vec::new();
        for (arm_index, arm) in select.arms.iter().enumerate() {
            let source = sources
                .iter()
                .enumerate()
                .find(|(_, (index, _))| *index == arm_index);
            // The suspension contract validates the index before resuming.
            // Its final alternative is exhaustive, with no synthetic exit.
            let failure = if arm_index + 1 == select.arms.len() {
                None
            } else {
                let selected_index = source.map_or(sources.len(), |(index, _)| index);
                let index = self.emit_typed(
                    provenance.clone(),
                    &ResolvedTy::I64,
                    SemOpKind::ConstInteger(
                        i64::try_from(selected_index)
                            .map_err(|_| SirLoweringError::from("selection index exceeds i64"))?
                            .into(),
                    ),
                )?;
                let condition = self.emit_typed(
                    provenance.clone(),
                    &ResolvedTy::Bool,
                    SemOpKind::Binary {
                        op: hew_parser::ast::BinaryOp::Equal,
                        lhs: Operand { value: selected },
                        rhs: Operand { value: index },
                    },
                )?;
                Some(self.branch_candidate_test(condition)?)
            };
            let prepared_result =
                if let Some((_, (_, SelectSource::Call { task, output }))) = source {
                    self.lower_task_await_value(*task, output)?
                } else {
                    None
                };
            if let Some(scope) = call_scope {
                self.finish_task_scope(scope, crate::TaskScopeJoinMode::CancelLosers)?;
            }
            // The selected receiver keeps exactly its prepared borrow through
            // take. End every other observation loan before the branch runs.
            let selected_loans = match source {
                Some((
                    _,
                    (
                        _,
                        SelectSource::Stream { loans, .. } | SelectSource::Connection { loans, .. },
                    ),
                )) => loans.as_slice(),
                _ => &[],
            };
            let ending: Vec<_> = loans
                .iter()
                .filter(|loan| !selected_loans.contains(loan))
                .copied()
                .collect();
            self.end_call_loans(&ending)?;
            self.argument_receiver_loans.truncate(loan_depth);
            // A losing invocation's close can fail before the chosen receive.
            // Its cleanup edge must end the chosen receiver's loan as well.
            self.argument_receiver_loans
                .extend_from_slice(selected_loans);
            // Release every losing invocation before entering the selected arm.
            // Task and stream inputs remain borrowed; only these ephemeral
            // operations own work that the selection is abandoning.
            for (other_index, other) in &sources {
                if *other_index != arm_index {
                    if let SelectSource::ActorCall(started) = other {
                        self.emit_destroy_at(started.operation, Some(started.site))?;
                    }
                }
            }
            self.argument_receiver_loans.truncate(loan_depth);
            if let Some((_, (_, source))) = source {
                let (value, output) = match source {
                    SelectSource::Call { output, .. } => (prepared_result, output.clone()),
                    SelectSource::ActorCall(started) => {
                        let operation = crate::ActorOperation::CallTake(started.protocol.clone());
                        let signature = self.actor_signature(&operation)?;
                        let prev_site = self.current_site.replace(started.site);
                        let emitted = self.emit_actor_call(
                            operation,
                            signature,
                            vec![started.operation, started.target],
                        );
                        self.current_site = prev_site;
                        let value = emitted?;
                        (value, started.protocol.result.clone())
                    }
                    SelectSource::Task { target, ty, output } => {
                        let value = match target {
                            BindingTarget::Place(place) => self.emit_typed(
                                provenance.clone(),
                                ty,
                                SemOpKind::LoadTake { place: *place },
                            )?,
                            BindingTarget::Value(value) => *value,
                        };
                        (self.lower_task_await_value(value, output)?, output.clone())
                    }
                    SelectSource::Connection {
                        receiver,
                        loans,
                        deadline,
                    } => {
                        let HirSelectArmKind::ConnectionReceive { call } = &arm.kind else {
                            return Err("connection receive lost its checked call".into());
                        };
                        let result = self.lower_direct_call_in_scope(
                            call,
                            true,
                            None,
                            &mut Vec::new(),
                            Some((*receiver, loans, *deadline)),
                        )?;
                        (result, self.ty(&call.ty))
                    }
                    SelectSource::Stream {
                        stream,
                        output,
                        loans,
                    } => {
                        // Readiness was observed, nothing taken: the winner
                        // receives, and a finished pipe resolves to `None`.
                        let value = self.lower_stream_next_prepared(
                            stream.clone(),
                            output.clone(),
                            true,
                            loans,
                        )?;
                        (Some(value), output.clone())
                    }
                };
                if !self.is_open() {
                    if let Some(failure) = failure {
                        self.restore_control_state(&failure);
                    }
                    continue;
                }
                if let (Some(binding), Some(name)) = (arm.binding_id, &arm.binding_name) {
                    let value = match value {
                        Some(value) => value,
                        None => self.emit_typed(
                            provenance.clone(),
                            &ResolvedTy::Unit,
                            SemOpKind::ConstUnit,
                        )?,
                    };
                    self.bind_source_value(
                        &HirBinding {
                            id: binding,
                            name: name.clone(),
                            ty: output.clone(),
                            mutable: false,
                            span: arm.body.span.clone(),
                            is_consume: false,
                            origin: hew_hir::BindingOrigin::Authored,
                        },
                        value,
                    )?;
                    if let Some(BindingTarget::Place(place)) = self.bindings.get(&binding).copied()
                    {
                        let arm_exit_site = match &arm.body.kind {
                            hew_hir::HirExprKind::Block(block) => {
                                block.exit.as_ref().map(|(site, _)| *site)
                            }
                            _ => None,
                        }
                        .unwrap_or(arm.body.site);
                        self.place_scope_sites.insert(place, Some(arm_exit_site));
                    }
                }
            }
            let result = self.lower_selected_body(&arm.body, &result_ty)?;
            if self.is_open() {
                let mut protected_live = outer_live.clone();
                if let Some(result) = &result {
                    if let Some(ty) = self.owned_live.get(&result.value) {
                        protected_live.insert(result.value, ty.clone());
                    }
                }
                // The selected result survives normal candidate cleanup, but
                // must still be released if closing another owner fails.
                self.cleanup_match_candidate(&protected_live, probe_depth, &outer_bindings)?;
                if let Some(result) = &result {
                    self.owned_live.remove(&result.value);
                }
                exits.push(MatchExit {
                    state: self.control_state(),
                    result,
                });
            }
            if let Some(failure) = failure {
                self.restore_control_state(&failure);
            }
        }
        let result = self.merge_match_exits(exits, &result_ty);
        if call_scope.is_some() {
            self.leave_scope();
        }
        result
    }
}
