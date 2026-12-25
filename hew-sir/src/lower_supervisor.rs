//! Demanded supervisor declarations and their boundaries.
//!
//! Each declared child gets a spawn callable `fn(supervisor, config...) -> handle` whose
//! body is the child's `spawn` with the declared init arguments. The
//! supervisor runs it for the initial spawn and for every restart, so a
//! restarted child re-runs init and start against the same config.

use crate::SirLoweringError;

use super::{
    function_source_origin, lower_initial_value_transfer, Builder, CallableId, CallableInstance,
    CallableState, HirBlock, HirExpr, HirExprKind, HirFn, HirItem, HirModule, InstanceService,
    IntentKind, OwnKind, OwnedBindingUse, Provenance, ResolvedTy, SemAbiParam, SemCallConv,
    SemCallable, SemCallableKind, SemOpKind, SemParamPassing, SemSignature, TypeSubstitution,
    ValueId,
};
use crate::{
    ActorOperation, SemRestartPolicy, SemRestartStrategy, SemStopDeadline, SemSupervisedRole,
    SemSupervisor, SemSupervisorChild, SupervisorId,
};

pub(super) fn declaration<'a>(
    module: &'a HirModule,
    ty: &ResolvedTy,
) -> Option<&'a hew_hir::HirSupervisorDecl> {
    let declaration = crate::supervisor::declared_handle(&module.defs, ty)?;
    module.items.iter().find_map(|item| match item {
        HirItem::Supervisor(supervisor) if supervisor.declaration == declaration => {
            Some(supervisor)
        }
        _ => None,
    })
}

impl InstanceService<'_> {
    pub(super) fn require_supervisor(
        &mut self,
        ty: &ResolvedTy,
    ) -> Result<SupervisorId, SirLoweringError> {
        self.require_supervisor_intercepted(ty, &[])
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one supervisor instance owns its config, restart budget and child spawn contracts"
    )]
    pub(super) fn require_supervisor_intercepted(
        &mut self,
        ty: &ResolvedTy,
        chain: &[ResolvedTy],
    ) -> Result<SupervisorId, SirLoweringError> {
        if let Some(supervisor) = self
            .supervisors
            .iter()
            .find(|supervisor| supervisor.handle_ty == *ty && supervisor.interceptor_chain == chain)
        {
            return Ok(supervisor.id);
        }
        let source = declaration(self.module, ty)
            .ok_or(SirLoweringError::from(
                "supervisor handle lacks its exact declaration",
            ))?
            .clone();
        let instance = crate::actor::local_actor_instance(ty).ok_or(SirLoweringError::from(
            "supervisor instance lacks its nominal identity",
        ))?;
        if instance.args.len() != source.type_params.len() {
            return Err("supervisor instance type arguments differ from its declaration".into());
        }
        let substitution = TypeSubstitution::for_declaration(
            &self.checked_facts,
            &source.type_params,
            &instance.args,
        )?;
        let strategy = match source.strategy {
            None | Some(hew_hir::HirSupervisorStrategy::OneForOne) => SemRestartStrategy::OneForOne,
            Some(hew_hir::HirSupervisorStrategy::OneForAll) => SemRestartStrategy::OneForAll,
            Some(hew_hir::HirSupervisorStrategy::RestForOne) => SemRestartStrategy::RestForOne,
        };
        let config: Vec<ResolvedTy> = source
            .params
            .iter()
            .map(|param| substitution.apply(&param.ty))
            .collect();
        self.require_type_facts(ty)?;
        for ty in &config {
            self.require_type_facts(ty)?;
        }
        for ty in &substitution.args {
            self.require_type_facts(ty)?;
        }
        let id = SupervisorId(
            u32::try_from(self.supervisors.len())
                .map_err(|_| SirLoweringError::from("supervisor count exceeds u32"))?,
        );
        let mut bound = |expr: &hew_hir::node::SupervisorBound<Box<HirExpr>>, window| {
            use hew_hir::node::SupervisorBound;
            match expr {
                SupervisorBound::Fixed(value) => Ok(SupervisorBound::Fixed(*value)),
                SupervisorBound::Evaluated(expr) => self
                    .register_supervisor_expression(
                        id,
                        &source,
                        expr.as_ref().clone(),
                        CallableInstance::SupervisorIntensity {
                            supervisor: id,
                            window,
                        },
                        if window { "window" } else { "restarts" },
                        &substitution,
                    )
                    .map(SupervisorBound::Evaluated),
            }
        };
        let max_restarts = bound(&source.max_restarts, false)?;
        let window_ns = bound(&source.window_ns, true)?;
        // Publish the header first so a nested child resolves this identity.
        self.supervisors.push(SemSupervisor {
            id,
            declaration: source.declaration,
            handle_ty: ty.clone(),
            interceptor_chain: chain.to_vec(),
            config: config.clone(),
            strategy,
            max_restarts,
            window_ns,
            backoff: None,
            children: Vec::new(),
            startup_order: source.startup_order.clone(),
        });
        if let Some(expression) = &source.backoff {
            let callable = self.register_supervisor_expression(
                id,
                &source,
                expression.as_ref().clone(),
                CallableInstance::SupervisorBackoff {
                    supervisor: id,
                    child: None,
                },
                "backoff",
                &substitution,
            )?;
            self.supervisors[id.0 as usize].backoff = Some(callable);
        }
        let mut child_chain = chain.to_vec();
        if source.interceptor.is_some() {
            child_chain.push(ty.clone());
        }
        let mut children = Vec::new();
        for (index, child) in source.children.iter().enumerate() {
            let handle = substitution.apply(&child.ty);
            let role = if super::actor::declaration(self.module, &handle).is_some() {
                SemSupervisedRole::Actor(self.require_actor_intercepted(
                    &handle,
                    None,
                    &child_chain,
                )?)
            } else if declaration(self.module, &handle).is_some() {
                SemSupervisedRole::Supervisor(
                    self.require_supervisor_intercepted(&handle, &child_chain)?,
                )
            } else {
                return Err(format!(
                    "supervisor child `{}` names no actor or supervisor declaration",
                    child.name
                )
                .into());
            };
            let restart = match child.restart_policy {
                None if child.is_set => SemRestartPolicy::Temporary,
                None | Some(hew_hir::HirRestartPolicy::Permanent) => SemRestartPolicy::Permanent,
                Some(hew_hir::HirRestartPolicy::Transient) => SemRestartPolicy::Transient,
                Some(hew_hir::HirRestartPolicy::Temporary) => SemRestartPolicy::Temporary,
            };
            let spawn = if !child.is_set || child.count.is_some() {
                Some(self.register_child_spawn(id, index, &source, child, handle, &substitution)?)
            } else {
                None
            };
            let mut size = |expr: &Option<HirExpr>, maximum| {
                expr.as_ref()
                    .map(|expr| {
                        self.register_supervisor_expression(
                            id,
                            &source,
                            expr.clone(),
                            CallableInstance::SupervisorSize {
                                supervisor: id,
                                child: u32::try_from(index)
                                    .map_err(|_| SirLoweringError::from("set index exceeds u32"))?,
                                maximum,
                            },
                            &format!("child_{index}_{}", if maximum { "max" } else { "count" }),
                            &substitution,
                        )
                    })
                    .transpose()
            };
            let count = size(&child.count, false)?;
            let max = size(&child.max, true)?;
            let stop_deadline = match &child.stop {
                None => SemStopDeadline::Unbounded,
                Some(HirExpr {
                    kind: HirExprKind::Literal(hew_hir::HirLiteral::Duration(ns)),
                    ..
                }) if *ns >= 0 => SemStopDeadline::Literal(*ns),
                Some(bound) => SemStopDeadline::Evaluated(self.register_supervisor_expression(
                    id,
                    &source,
                    bound.clone(),
                    CallableInstance::SupervisorStopBound {
                        supervisor: id,
                        child: u32::try_from(index).map_err(|_| {
                            SirLoweringError::from("supervisor child count exceeds u32")
                        })?,
                    },
                    &format!("child_{index}_stop"),
                    &substitution,
                )?),
            };
            children.push(SemSupervisorChild {
                name: child.name.clone(),
                dependencies: child
                    .wiring
                    .iter()
                    .map(|(_, sibling)| *sibling)
                    .collect::<std::collections::BTreeSet<_>>()
                    .into_iter()
                    .collect(),
                role,
                restart,
                stop_deadline,
                is_set: child.is_set,
                count,
                max,
                backoff: child
                    .backoff
                    .as_ref()
                    .map(|policy| {
                        self.register_supervisor_expression(
                            id,
                            &source,
                            policy.clone(),
                            CallableInstance::SupervisorBackoff {
                                supervisor: id,
                                child: Some(u32::try_from(index).map_err(|_| {
                                    SirLoweringError::from("supervisor child count exceeds u32")
                                })?),
                            },
                            &format!("child_{index}_backoff"),
                            &substitution,
                        )
                    })
                    .transpose()?,
                spawn,
            });
        }
        self.supervisors[id.0 as usize].children = children;
        Ok(id)
    }

    /// `fn(supervisor, config...) -> handle { spawn Child { init args } }`, lowered and
    /// verified like any function. The config parameters are lent, so an owned
    /// init argument is copied into each incarnation.
    fn register_child_spawn(
        &mut self,
        supervisor: SupervisorId,
        index: usize,
        source: &hew_hir::HirSupervisorDecl,
        child: &hew_hir::HirSupervisorChild,
        handle: ResolvedTy,
        substitution: &TypeSubstitution,
    ) -> Result<CallableId, SirLoweringError> {
        let actor_name = self
            .module
            .defs
            .path(
                crate::supervisor::declared_handle(&self.module.defs, &handle).ok_or(
                    SirLoweringError::from("supervised child lacks its declared handle type"),
                )?,
            )
            .to_string();
        let spawn = HirExpr {
            node: source.node,
            site: child.site,
            ty: handle,
            intent: IntentKind::Consume,
            kind: HirExprKind::Spawn {
                actor_name,
                args: child.init_args.clone(),
                slots: child.init_slots.clone(),
            },
            span: child.span.clone(),
        };
        self.register_supervisor_expression(
            supervisor,
            source,
            spawn,
            CallableInstance::SupervisorChild {
                supervisor,
                child: u32::try_from(index)
                    .map_err(|_| SirLoweringError::from("supervisor child count exceeds u32"))?,
            },
            &format!("child_{index}"),
            substitution,
        )
    }

    pub(super) fn register_supervisor_expression(
        &mut self,
        supervisor: SupervisorId,
        source: &hew_hir::HirSupervisorDecl,
        expression: HirExpr,
        instance: CallableInstance,
        suffix: &str,
        substitution: &TypeSubstitution,
    ) -> Result<CallableId, SirLoweringError> {
        let result_ty = substitution.apply(&expression.ty);
        let span = expression.span.clone();
        let function = HirFn {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            id: source.id,
            node: source.node,
            declaration: source.bootstrap_declaration,
            name: format!("{}::{suffix}", source.name),
            type_params: Vec::new(),
            params: if matches!(
                instance,
                CallableInstance::SupervisorChild { .. }
                    | CallableInstance::SupervisorMember { .. }
            ) {
                std::iter::once(source.owner.clone())
                    .chain(source.params.iter().cloned())
                    .collect()
            } else {
                source.params.clone()
            },
            var_self_receiver: None,
            terminal_receiver: None,
            return_ty: result_ty.clone(),
            body: HirBlock {
                node: source.node,
                scope: hew_hir::ScopeId(0),
                statements: Vec::new(),
                tail: Some(Box::new(expression)),
                ty: result_ty.clone(),
                span: span.clone(),
                exit: None,
                continues: false,
            },
            span,
            is_generator: false,
            intrinsic_id: None,
        };
        let mut params = Vec::new();
        if matches!(
            instance,
            CallableInstance::SupervisorChild { .. } | CallableInstance::SupervisorMember { .. }
        ) {
            params.push(SemAbiParam {
                ty: substitution.apply(&source.owner.ty),
                passing: SemParamPassing::Consume,
                caller_visible_projection: false,
            });
        }
        let temporary = matches!(&instance, CallableInstance::SupervisorMember {child,..} if self.supervisors[supervisor.0 as usize].children[*child as usize].restart == SemRestartPolicy::Temporary);
        for param in &source.params {
            let ty = &substitution.apply(&param.ty);
            self.require_type_facts(ty)?;
            let owned = OwnKind::of_ty(ty, self.checked_facts.rows())? == OwnKind::Owned;
            params.push(SemAbiParam {
                ty: ty.clone(),
                passing: if owned && temporary {
                    SemParamPassing::Consume
                } else if owned {
                    SemParamPassing::Borrow
                } else {
                    SemParamPassing::ReadOnly
                },
                caller_visible_projection: false,
            });
        }
        let signature = SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params,
            return_ty: result_ty,
        };
        self.require_signature_shapes(&signature)?;
        // Admitting a parameter's facts can admit its authored Clone first.
        let id = CallableId(
            u32::try_from(self.table.callables.len())
                .map_err(|_| SirLoweringError::from("callable count exceeds u32"))?,
        );
        self.table.callables.push(SemCallable {
            id,
            function: source.id,
            declaration: source.bootstrap_declaration,
            instance,
            symbol: format!("__hew_supervisor_{}_{suffix}", supervisor.0),
            source_origin: function_source_origin(self.module, &function),
            signature,
            call_conv: SemCallConv::Default,
            kind: SemCallableKind::HewDirect,
        });
        self.synthetic_sources
            .insert(id, (function, substitution.clone()));
        self.states.push(CallableState::Unreached);
        self.statuses.push(None);
        self.request_body(id);
        Ok(id)
    }
}

impl Builder<'_, '_> {
    pub(super) fn lower_supervisor_child(
        &mut self,
        expression: &HirExpr,
        object: &HirExpr,
        slot: &hew_types::ChildSlot,
    ) -> Result<ValueId, SirLoweringError> {
        let supervisor = self.service.require_supervisor(&self.ty(&object.ty))?;
        let child = slot.index;
        let operation = match slot.kind {
            hew_types::ChildKind::Static => ActorOperation::SupervisorChild { supervisor, child },
            hew_types::ChildKind::Set => ActorOperation::SupervisorChildren { supervisor, child },
        };
        let signature = self.actor_signature(&operation)?;
        if signature.return_ty != self.ty(&expression.ty) {
            return Err("supervisor child lookup differs from its checked handle".into());
        }
        let handle =
            lower_initial_value_transfer(self, object, "supervisor handle", OwnedBindingUse::Copy)?;
        if !self.is_open() {
            return Err("supervisor handle evaluation diverged".into());
        }
        self.emit_actor_call(operation, signature, vec![handle])?
            .ok_or_else(|| SirLoweringError::from("supervisor child lookup has no result"))
    }

    pub(super) fn lower_supervisor_configuration(
        &mut self,
        expression: &HirExpr,
        configure: CallableId,
        config: &[ValueId],
    ) -> Result<ValueId, SirLoweringError> {
        let signature = self
            .service
            .callable(configure)
            .ok_or(SirLoweringError::from(
                "supervisor configuration lost its callable",
            ))?
            .signature
            .clone();
        if signature.params.len() != config.len() {
            return Err("supervisor configuration expression differs from its config".into());
        }
        let mut loans = Vec::new();
        let mut args = Vec::new();
        for (value, parameter) in config.iter().zip(&signature.params) {
            let (value, decision) = match parameter.passing {
                SemParamPassing::Borrow => {
                    let borrowed = self.emit_typed(
                        Provenance::Site(expression.site),
                        &parameter.ty,
                        SemOpKind::BeginBorrow {
                            owner: crate::Operand { value: *value },
                        },
                    )?;
                    loans.push(borrowed);
                    (borrowed, crate::BoundaryDecision::Borrow)
                }
                SemParamPassing::ReadOnly => (*value, crate::BoundaryDecision::Copy),
                _ => {
                    return Err(
                        "supervisor configuration must borrow its construction config".into(),
                    )
                }
            };
            args.push(crate::BoundaryOperand {
                operand: crate::Operand { value },
                decision,
            });
        }
        self.finish_user_call(
            super::PreparedCallee::Direct {
                target: configure,
                site: None,
            },
            signature,
            args,
            &loans,
            &[],
            true,
            None,
        )?
        .ok_or_else(|| SirLoweringError::from("supervisor configuration returned no value"))
    }

    pub(super) fn lower_children_operation(
        &mut self,
        expression: &HirExpr,
        operation: hew_types::ChildrenOp,
        receiver: &HirExpr,
    ) -> Result<ValueId, SirLoweringError> {
        match operation {
            hew_types::ChildrenOp::Len => self.lower_runtime_operation_with(
                expression,
                hew_types::RuntimeCallFamily::ChildrenLen,
                (&[receiver], &[]),
                true,
                &[],
            )?,
            hew_types::ChildrenOp::Retry => {
                let result = self.ty(&expression.ty);
                self.service.require_type_facts(&result)?;
                let operation = ActorOperation::RetryStart {
                    keys: self.ty(&receiver.ty),
                    result,
                };
                let signature = self.actor_signature(&operation)?;
                let keys = lower_initial_value_transfer(
                    self,
                    receiver,
                    "retry start",
                    OwnedBindingUse::Move,
                )?;
                self.emit_actor_call(operation, signature, vec![keys])?
            }
        }
        .ok_or_else(|| SirLoweringError::from("children operation has no result"))
    }

    /// Evaluate explicit keys once in source order. Only the adapter evaluates
    /// defaults and projects wired siblings, after the runtime admits the start.
    pub(super) fn lower_member_start(
        &mut self,
        expression: &HirExpr,
        owner: &HirExpr,
        child: u32,
        args: &[(String, HirExpr)],
        slots: &[hew_hir::node::HirSpawnSlot],
    ) -> Result<ValueId, SirLoweringError> {
        use hew_hir::node::HirSpawnSlot;
        let owner_ty = self.ty(&owner.ty);
        let supervisor = self.service.require_supervisor(&owner_ty)?;
        let mut source = declaration(self.service.module, &owner_ty)
            .ok_or(SirLoweringError::from("start lost its supervisor"))?
            .clone();
        let decl = &source.children[child as usize];
        let result = self.ty(&expression.ty);
        self.service.require_type_facts(&result)?;
        let descriptor = &self.service.supervisors[supervisor.0 as usize];
        let member = descriptor
            .child_handle_ty(
                child as usize,
                &self.service.actors,
                &self.service.supervisors,
            )
            .map_err(SirLoweringError::from)?;
        let temporary = descriptor.children[child as usize].restart == SemRestartPolicy::Temporary;
        let defaults = slots
            .iter()
            .filter(|s| matches!(s, HirSpawnSlot::ArgumentDefault(_)))
            .count();
        let (written, providers) = args.split_at(args.len() - defaults);
        let mut operands = vec![lower_initial_value_transfer(
            self,
            owner,
            "supervisor handle",
            OwnedBindingUse::Copy,
        )?];
        let mut arguments = written.to_vec();
        source.params.clear();
        for (index, (_, arg)) in written.iter().enumerate() {
            let value =
                lower_initial_value_transfer(self, arg, "member start key", OwnedBindingUse::Copy)?;
            if !self.is_open() {
                return Ok(value);
            }
            operands.push(value);
            source
                .params
                .push(self.constructor_parameter(index, arg, temporary)?);
        }
        arguments.extend(
            decl.wiring
                .iter()
                .map(|(index, _)| decl.init_args[*index].clone()),
        );
        arguments.extend_from_slice(providers);
        let mut slots = slots.to_vec();
        for slot in &mut slots {
            if let HirSpawnSlot::ArgumentDefault(index) = slot {
                *index += decl.wiring.len();
            }
        }
        let spawn = HirExpr {
            node: source.node,
            site: decl.site,
            ty: member.clone(),
            span: expression.span.clone(),
            intent: IntentKind::Consume,
            kind: HirExprKind::Spawn {
                actor_name: member.to_string(),
                args: arguments,
                slots,
            },
        };
        let spawn = self.bound_actor_spawn(&spawn, &source.params);
        let keys = source.params.iter().map(|p| p.ty.clone()).collect();
        let instance = CallableInstance::SupervisorMember {
            supervisor,
            child,
            enclosing: self.callable.id,
            site: expression.node,
        };
        let substitution = TypeSubstitution::for_declaration(
            &self.service.checked_facts,
            &source.type_params,
            &crate::actor::local_actor_instance(&owner_ty)
                .ok_or(SirLoweringError::from("missing supervisor instance"))?
                .args,
        )?;
        let spawn = self.service.register_supervisor_expression(
            supervisor,
            &source,
            spawn,
            instance,
            &format!("member_{}_{}", self.callable.id.0, expression.node.0),
            &substitution,
        )?;
        let operation = ActorOperation::SupervisorStart {
            supervisor,
            child,
            spawn,
            keys,
            result,
        };
        let signature = self.actor_signature(&operation)?;
        self.emit_actor_call(operation, signature, operands)?
            .ok_or_else(|| SirLoweringError::from("member start has no result"))
    }
}
