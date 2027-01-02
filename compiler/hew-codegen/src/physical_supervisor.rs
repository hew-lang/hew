//! Native realization of the declared supervisor boundaries.
//!
//! A supervisor's construction arguments become one config allocation the
//! supervisor owns for its lifetime. Each declared child gets an adapter of the
//! fixed native spawn ABI: it reads the config, calls the child's verified
//! spawn callable — which re-runs the declared init arguments, `init()` and
//! `#[on(start)]` — and hands the runtime the resulting handle. The runtime
//! calls that same adapter for the initial spawn and for every restart, so an
//! incarnation is always reconstructed from the declaration and the config and
//! never from a captured state template.
//!
//! A supervised reference is a canonical runtime role token: every
//! use re-resolves the current incarnation through the supervisor.

use super::suspend::call_value;
use super::*;
use hew_mir::physical::{ParamCarrier, StorageId};
use hew_mir::physical::{
    SemRestartPolicy, SemRestartStrategy, SemSupervisedRole, SemSupervisor, SupervisorId,
};

fn symbol(supervisor: &SemSupervisor, suffix: &str) -> String {
    format!("__hew_supervisor_{}_{suffix}", supervisor.id.0)
}

fn key_index(index: usize) -> CodegenResult<u32> {
    u32::try_from(index)
        .map_err(|_| CodegenError::FailClosed("member key index exceeds u32".into()))
}

fn strategy_code(strategy: SemRestartStrategy) -> u64 {
    use hew_runtime::supervisor as rt;
    let code = match strategy {
        SemRestartStrategy::OneForOne => rt::STRATEGY_ONE_FOR_ONE,
        SemRestartStrategy::OneForAll => rt::STRATEGY_ONE_FOR_ALL,
        SemRestartStrategy::RestForOne => rt::STRATEGY_REST_FOR_ONE,
    };
    code as u64
}

fn restart_code(policy: SemRestartPolicy) -> u64 {
    use hew_runtime::supervisor as rt;
    let code = match policy {
        SemRestartPolicy::Permanent => rt::RESTART_PERMANENT,
        SemRestartPolicy::Transient => rt::RESTART_TRANSIENT,
        SemRestartPolicy::Temporary => rt::RESTART_TEMPORARY,
    };
    code as u64
}

fn role_kind(role: &SemSupervisedRole) -> u64 {
    let kind = match role {
        SemSupervisedRole::Actor(_) => hew_runtime::supervisor::ROLE_KIND_ACTOR,
        SemSupervisedRole::Supervisor(_) => hew_runtime::supervisor::ROLE_KIND_SUPERVISOR,
    };
    kind as u64
}

/// `HewNativeChildSpec`: restart policy, role kind, spawn adapter, name, deadline, startup rank and actor dispatch.
fn native_child_spec_type<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
) -> inkwell::types::StructType<'ctx> {
    runtime_abi::native_child_spec::RECORD.llvm_type(ctx, target_data)
}

/// The config allocation's LLVM shape, in declaration order.
fn config_type<'ctx>(
    module: &PhysicalModule,
    ctx: &'ctx Context,
    types: &[ResolvedTy],
    one_shot: bool,
) -> CodegenResult<inkwell::types::StructType<'ctx>> {
    let mut fields = types
        .iter()
        .map(|ty| {
            llvm_type(
                ctx,
                &module
                    .target
                    .layout(ty)
                    .ok_or_else(|| {
                        CodegenError::FailClosed(
                            "supervisor config field lacks its target layout".into(),
                        )
                    })?
                    .repr,
            )
        })
        .collect::<CodegenResult<Vec<_>>>()?;
    if one_shot {
        fields.push(ctx.bool_type().into());
    }
    Ok(ctx.struct_type(&fields, false))
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    pub(super) fn emit_supervisor_descriptors(&self) -> CodegenResult<()> {
        for supervisor in &self.module.supervisors {
            self.emit_supervisor_config_drop(
                &supervisor.config,
                &symbol(supervisor, "config_drop"),
                false,
            )?;
            for (index, child) in supervisor.children.iter().enumerate() {
                if let Some(spawn) = child.spawn {
                    self.emit_supervisor_child_spawn(
                        spawn,
                        &symbol(supervisor, &format!("child_{index}_spawn")),
                        &supervisor.config,
                        false,
                    )?;
                }
            }
            self.emit_supervisor_children(supervisor)?;
        }
        for body in &self.module.callables {
            if let hew_mir::physical::CallableInstance::SupervisorMember {
                supervisor, child, ..
            } = body.instance
            {
                let one_shot =
                    self.module.supervisors[supervisor.0 as usize].children[child as usize].restart
                        == SemRestartPolicy::Temporary;
                let keys: Vec<_> = body.params.iter().skip(1).map(|p| p.ty.clone()).collect();
                self.emit_supervisor_config_drop(
                    &keys,
                    &format!("{}_release", body.symbol),
                    one_shot,
                )?;
                self.emit_supervisor_child_spawn(
                    body.id,
                    &format!("{}_start", body.symbol),
                    &keys,
                    one_shot,
                )?;
            }
        }
        Ok(())
    }

    /// The declared children in construction order: restart policy, the
    /// adapter that produces each incarnation and the declared name.
    fn emit_supervisor_children(&self, supervisor: &SemSupervisor) -> CodegenResult<()> {
        let entry_ty = native_child_spec_type(self.ctx, self.target_data);
        let mut entries = Vec::new();
        for (index, child) in supervisor.children.iter().enumerate() {
            let spawn = if child.spawn.is_some() {
                self.llvm
                    .get_function(&symbol(supervisor, &format!("child_{index}_spawn")))
                    .ok_or_else(|| CodegenError::FailClosed("missing child constructor".into()))?
                    .as_global_value()
                    .as_pointer_value()
            } else {
                self.ctx.ptr_type(AddressSpace::default()).const_null()
            };
            let name = c_string_literal(
                self.ctx,
                &self.llvm,
                &child.name,
                &symbol(supervisor, &format!("child_{index}_name")),
            );
            let dispatch = match &child.role {
                SemSupervisedRole::Actor(actor) => self
                    .llvm
                    .get_function(&super::actor::symbol(*actor, "dispatch"))
                    .ok_or_else(|| {
                        CodegenError::FailClosed(
                            "declared actor child lacks its dispatch function".into(),
                        )
                    })?
                    .as_global_value()
                    .as_pointer_value(),
                SemSupervisedRole::Supervisor(_) => {
                    self.ctx.ptr_type(AddressSpace::default()).const_null()
                }
            };
            entries.push(
                runtime_abi::native_child_spec::RECORD.constant(
                    entry_ty,
                    &[
                        (
                            runtime_abi::native_child_spec::RESTART_POLICY,
                            self.ctx
                                .i32_type()
                                .const_int(restart_code(child.restart), false)
                                .into(),
                        ),
                        (
                            runtime_abi::native_child_spec::ROLE_KIND,
                            self.ctx
                                .i32_type()
                                .const_int(
                                    if child.is_set {
                                        hew_runtime::supervisor::ROLE_KIND_SET as u64
                                    } else {
                                        role_kind(&child.role)
                                    },
                                    false,
                                )
                                .into(),
                        ),
                        (runtime_abi::native_child_spec::SPAWN, spawn.into()),
                        (runtime_abi::native_child_spec::NAME, name.into()),
                        (
                            runtime_abi::native_child_spec::INITIAL_COUNT,
                            self.ctx.i64_type().const_zero().into(),
                        ),
                        (
                            runtime_abi::native_child_spec::MEMBER_MAX,
                            self.ctx.i64_type().const_zero().into(),
                        ),
                        (
                            runtime_abi::native_child_spec::STOP_NS,
                            self.ctx
                                .i64_type()
                                .const_int(
                                    match child.stop_deadline {
                                        // The runtime reads -1 as no bound.
                                        hew_mir::physical::SemStopDeadline::Unbounded => u64::MAX,
                                        hew_mir::physical::SemStopDeadline::Literal(ns) => {
                                            ns as u64
                                        }
                                        // Construction stores the evaluated bound.
                                        hew_mir::physical::SemStopDeadline::Evaluated(_) => 0,
                                    },
                                    true,
                                )
                                .into(),
                        ),
                        (
                            runtime_abi::native_child_spec::STARTUP_RANK,
                            self.ctx
                                .i32_type()
                                .const_int(
                                    supervisor
                                        .startup_order
                                        .iter()
                                        .position(|child| *child == index)
                                        .ok_or_else(|| {
                                            CodegenError::FailClosed(
                                                "child missing from startup order".into(),
                                            )
                                        })? as u64,
                                    false,
                                )
                                .into(),
                        ),
                        (
                            runtime_abi::native_child_spec::UNBOUNDED,
                            self.ctx
                                .i32_type()
                                .const_int(u64::from(child.is_set && child.max.is_none()), false)
                                .into(),
                        ),
                        (runtime_abi::native_child_spec::DISPATCH, dispatch.into()),
                        (
                            runtime_abi::native_child_spec::BACKOFF_INITIAL_NS,
                            self.ctx.i64_type().const_zero().into(),
                        ),
                        (
                            runtime_abi::native_child_spec::BACKOFF_MAXIMUM_NS,
                            self.ctx.i64_type().const_zero().into(),
                        ),
                    ],
                ),
            );
        }
        let table = self.llvm.add_global(
            entry_ty.array_type(u32::try_from(entries.len()).map_err(|_| {
                CodegenError::FailClosed("supervisor child count exceeds u32".into())
            })?),
            None,
            &symbol(supervisor, "children"),
        );
        table.set_linkage(Linkage::Internal);
        table.set_constant(true);
        table.set_initializer(&entry_ty.const_array(&entries));
        Ok(())
    }

    /// Release what the config's fields own, once, at supervisor teardown.
    /// Emitted only when a config field actually owns something.
    fn emit_supervisor_config_drop(
        &self,
        types: &[ResolvedTy],
        name: &str,
        one_shot: bool,
    ) -> CodegenResult<()> {
        let owned: Vec<_> = types
            .iter()
            .enumerate()
            .filter_map(|(index, ty)| {
                self.module
                    .actor_recipes
                    .get(ty)
                    .and_then(|recipe| recipe.destroy)
                    .map(|action| (index, ty.clone(), action))
            })
            .collect();
        if owned.is_empty() {
            return Ok(());
        }
        let config_ty = config_type(self.module, self.ctx, types, one_shot)?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let function = self.llvm.add_function(
            name,
            self.ctx.void_type().fn_type(&[ptr.into()], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let config = function.get_first_param().unwrap().into_pointer_value();
        let emitter = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: &self.llvm,
            builder: &builder,
            value: function,
            fault_sink: None,
            node_walk: None,
        };
        // The adapter takes the entire temporary pack before entering init.
        // On refusal the sealed pack still owns every key.
        if one_shot {
            let flag = builder
                .build_struct_gep(config_ty, config, key_index(types.len())?, "pack.moved")
                .llvm_ctx("address pack transfer flag")?;
            let moved = builder
                .build_load(self.ctx.bool_type(), flag, "moved")
                .llvm_ctx("read pack transfer flag")?
                .into_int_value();
            let skip = self.ctx.append_basic_block(function, "moved");
            let release = self.ctx.append_basic_block(function, "release");
            builder
                .build_conditional_branch(moved, skip, release)
                .llvm_ctx("test pack ownership")?;
            builder.position_at_end(skip);
            builder.build_return(None).llvm_ctx("skip moved keys")?;
            builder.position_at_end(release);
        }
        for (index, ty, action) in owned {
            let layout = self.module.target.layout(&ty).ok_or_else(|| {
                CodegenError::FailClosed("supervisor config field lacks its target layout".into())
            })?;
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("config field exceeds u32".into()))?;
            let field = builder
                .build_struct_gep(config_ty, config, index, "config.field")
                .llvm_ctx("address owned config field")?;
            let value = builder
                .build_load(llvm_type(self.ctx, &layout.repr)?, field, "config.owner")
                .llvm_ctx("load owned config field")?;
            emitter.destroy_loaded_value(value, layout, action)?;
        }
        // The supervisor frees the buffer itself once teardown has run this
        // callback; releasing it here would free it twice.
        builder
            .build_return(None)
            .llvm_ctx("finish supervisor config release")?;
        Ok(())
    }

    /// Start one declared incarnation using its checked callable ABI. The runtime
    /// owns the output, fault and completion state until the returned frame ends.
    fn emit_supervisor_child_spawn(
        &self,
        id: CallableId,
        name: &str,
        types: &[ResolvedTy],
        one_shot: bool,
    ) -> CodegenResult<()> {
        let spawn = callable(self.module, id)?;
        let config_ty = config_type(self.module, self.ctx, types, one_shot)?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let function = self.llvm.add_function(
            name,
            ptr.fn_type(
                &[word.into(), ptr.into(), ptr.into(), ptr.into(), ptr.into()],
                false,
            ),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let owner = function.get_first_param().unwrap().into_int_value();
        let config = function.get_nth_param(1).unwrap().into_pointer_value();
        let handle = function.get_nth_param(2).unwrap().into_pointer_value();
        let fault = function.get_nth_param(3).unwrap().into_pointer_value();
        let state = function.get_nth_param(4).unwrap().into_pointer_value();
        if !spawn.has_return_slot() {
            return Err(CodegenError::FailClosed(
                "child spawn callable produces no handle".into(),
            ));
        }
        if spawn.params.len() != types.len() + 1 {
            return Err(CodegenError::FailClosed(
                "child spawn callable does not take the supervisor config".into(),
            ));
        }
        let mut arguments: Vec<BasicMetadataValueEnum<'ctx>> = vec![owner.into()];
        for (index, parameter) in spawn.params.iter().skip(1).enumerate() {
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("config field exceeds u32".into()))?;
            let field = builder
                .build_struct_gep(config_ty, config, index, "spawn.config.field")
                .llvm_ctx("address config argument")?;
            arguments.push(match parameter.carrier {
                ParamCarrier::Indirect => field.into(),
                ParamCarrier::Direct => builder
                    .build_load(
                        llvm_type(self.ctx, &self.layout(&parameter.ty)?.repr)?,
                        field,
                        "spawn.config.value",
                    )
                    .llvm_ctx("read config argument")?
                    .into(),
            });
        }
        if one_shot {
            let flag = builder
                .build_struct_gep(config_ty, config, key_index(types.len())?, "pack.moved")
                .llvm_ctx("address key transfer flag")?;
            builder
                .build_store(flag, self.ctx.bool_type().const_int(1, false))
                .llvm_ctx("transfer all temporary keys")?;
        }
        arguments.push(handle.into());
        arguments.push(fault.into());
        if spawn.is_resumable {
            arguments.push(state.into());
            let frame = call_value(&builder, self.ramps[&spawn.id], &arguments, "spawn.frame")?;
            builder
                .build_return(Some(&frame))
                .llvm_ctx("return declared child continuation")?;
        } else {
            let status = call_value(
                &builder,
                self.functions[&spawn.id],
                &arguments,
                "spawn.status",
            )?;
            let finish = get_or_declare_external(
                &self.llvm,
                "hew_coro_state_finish",
                self.ctx
                    .i32_type()
                    .fn_type(&[ptr.into(), self.ctx.i32_type().into()], false),
            )?;
            builder
                .build_call(finish, &[state.into(), status.into()], "")
                .llvm_ctx("publish synchronous child outcome")?;
            builder
                .build_return(Some(&ptr.const_null()))
                .llvm_ctx("finish synchronous child construction")?;
        }
        Ok(())
    }
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    /// Emit a supervisor boundary, or report that this operation addresses an
    /// actor instead.
    pub(super) fn emit_supervisor_boundary(
        &self,
        operation: &hew_mir::physical::ActorOperation,
        sources: &[StorageId],
        result: Option<StorageId>,
    ) -> CodegenResult<Option<IntValue<'ctx>>> {
        use hew_mir::physical::ActorOperation;
        match operation {
            ActorOperation::SupervisorReplay {
                child, spawn, keys, ..
            } => {
                let [adapter, data, drop, code] = self.member_pack(*spawn, keys, false, sources)?;
                let ptr = self.ctx.ptr_type(AddressSpace::default());
                let owner = self.load(sources[0], "replay.owner")?;
                let install = get_or_declare_external(
                    self.llvm,
                    "hew_supervisor_member_replay",
                    self.ctx.void_type().fn_type(
                        &[
                            owner.get_type().into(),
                            self.ctx.i32_type().into(),
                            ptr.into(),
                            ptr.into(),
                            ptr.into(),
                            ptr.into(),
                        ],
                        false,
                    ),
                )?;
                self.builder
                    .build_call(
                        install,
                        &[
                            owner.into(),
                            self.ctx
                                .i32_type()
                                .const_int(u64::from(*child), false)
                                .into(),
                            adapter.into(),
                            data.into(),
                            drop.into(),
                            code.into(),
                        ],
                        "",
                    )
                    .llvm_ctx("retain initial member keys")?;
                for source in sources {
                    self.clear_owned(*source)?;
                }
                Ok(Some(self.ctx.i32_type().const_zero()))
            }
            ActorOperation::SupervisorStart {
                supervisor,
                child,
                spawn,
                keys,
                result: ty,
            } => {
                let one_shot = self.supervisor(*supervisor)?.children[*child as usize].restart
                    == SemRestartPolicy::Temporary;
                self.emit_member_start(Some((*child, *spawn, keys, one_shot)), sources, ty, result)
                    .map(Some)
            }
            ActorOperation::RetryStart { result: ty, .. } => {
                self.emit_member_start(None, sources, ty, result).map(Some)
            }
            ActorOperation::SupervisorSpawn { supervisor, nested } => self
                .emit_supervisor_spawn(*supervisor, *nested, sources, result)
                .map(Some),
            ActorOperation::SupervisorChild {
                supervisor, child, ..
            } => self
                .emit_supervisor_child(*supervisor, *child, false, sources, result)
                .map(Some),
            ActorOperation::SupervisorChildren {
                supervisor, child, ..
            } => self
                .emit_supervisor_child(*supervisor, *child, true, sources, result)
                .map(Some),
            _ => Ok(None),
        }
    }

    /// Construction cancellation is a drain: retain the operation and config
    /// until the runtime has joined callbacks and rolled back adopted children.
    fn poll_construction(
        &self,
        operation: PointerValue<'ctx>,
        poll_symbol: &str,
    ) -> CodegenResult<()> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("supervisor construction requires a resumable body".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let poll_fn = get_or_declare_external(
            self.llvm,
            poll_symbol,
            self.ctx
                .i32_type()
                .fn_type(&[ptr.into(), self.ctx.i32_type().into()], false),
        )?;
        let poll = self.ctx.append_basic_block(self.value, "supervisor.poll");
        let pending = self
            .ctx
            .append_basic_block(self.value, "supervisor.pending");
        let complete = self
            .ctx
            .append_basic_block(self.value, "supervisor.complete");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll supervisor construction")?;
        self.builder.position_at_end(poll);
        let cancelled = self.state_value("hew_coro_state_is_cancelled", frame.state)?;
        let cancelled = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancelled,
                self.ctx.i32_type().const_zero(),
                "supervisor.cancelled",
            )
            .llvm_ctx("inspect construction cancellation")?;
        let cancelling = self
            .ctx
            .append_basic_block(self.value, "supervisor.cancelling");
        let inspect = self
            .ctx
            .append_basic_block(self.value, "supervisor.inspect");
        self.builder
            .build_conditional_branch(cancelled, cancelling, inspect)
            .llvm_ctx("retain the originating cancellation reason")?;
        self.builder.position_at_end(cancelling);
        let reason = self.state_value("hew_coro_state_cancel_code", frame.state)?;
        self.builder
            .build_unconditional_branch(inspect)
            .llvm_ctx("drain cancelled construction")?;
        self.builder.position_at_end(inspect);
        let cancelled = self
            .builder
            .build_phi(self.ctx.i32_type(), "supervisor.cancel.reason")
            .llvm_ctx("select construction cancellation reason")?;
        cancelled.add_incoming(&[
            (&self.ctx.i32_type().const_zero(), poll),
            (&reason, cancelling),
        ]);
        let cancelled = cancelled.as_basic_value();
        let ready = call_value(
            &self.builder,
            poll_fn,
            &[operation.into(), cancelled.into()],
            "supervisor.ready",
        )?
        .into_int_value();
        let ready = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                ready,
                self.ctx.i32_type().const_zero(),
                "supervisor.final",
            )
            .llvm_ctx("check supervisor quiescence")?;
        self.builder
            .build_conditional_branch(ready, complete, pending)
            .llvm_ctx("wait for construction and rollback")?;
        self.builder.position_at_end(pending);
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
        )?;
        self.builder.position_at_end(complete);
        Ok(())
    }

    fn poll_supervisor_construction(
        &self,
        operation: PointerValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        self.poll_construction(operation, "hew_supervisor_native_spawn_poll")?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let take = get_or_declare_external(
            self.llvm,
            "hew_supervisor_native_spawn_take",
            word.fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        let token = call_value(
            &self.builder,
            take,
            &[operation.into(), self.active_fault.into()],
            "supervisor.token",
        )?
        .into_int_value();
        self.free_handle("hew_supervisor_native_spawn_free", operation)?;
        Ok(token)
    }

    fn supervisor(&self, id: SupervisorId) -> CodegenResult<&SemSupervisor> {
        self.module
            .supervisors
            .get(id.0 as usize)
            .filter(|supervisor| supervisor.id == id)
            .ok_or_else(|| CodegenError::FailClosed("missing native supervisor descriptor".into()))
    }

    /// Take the arguments that a supervisor will keep out of the account of the
    /// code that starts it, before they move into the config. A busy value
    /// suspends this body, also while it is cancelled, until it can move.
    fn hand_off_arguments(&self, sources: &[StorageId]) -> CodegenResult<()> {
        let owned = self.owned_arguments(sources)?;
        if owned.is_empty() {
            return Ok(());
        }
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("supervisor construction requires a resumable body".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let table = self.argument_table(frame, &owned, "supervisor.handoff")?;
        let operation = frame.storage(self.ctx, ptr.into(), "supervisor.handoff.pending")?;
        self.builder
            .build_store(operation, ptr.const_null())
            .llvm_ctx("start the argument handoff")?;
        let function = runtime_abi::declare(self.ctx, self.llvm, "hew_supervisor_handoff_poll")?;
        let poll = self
            .ctx
            .append_basic_block(self.value, "supervisor.handoff.poll");
        let busy = self
            .ctx
            .append_basic_block(self.value, "supervisor.handoff.busy");
        let left = self
            .ctx
            .append_basic_block(self.value, "supervisor.handoff.left");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll the argument handoff")?;
        self.builder.position_at_end(poll);
        let status = call_value(
            &self.builder,
            function,
            &[
                frame.state.into(),
                table.into(),
                word.const_int(owned.len() as u64, false).into(),
                operation.into(),
            ],
            "supervisor.handoff.status",
        )?
        .into_int_value();
        let done = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                status,
                self.ctx.i32_type().const_zero(),
                "supervisor.handoff.done",
            )
            .llvm_ctx("inspect the argument handoff")?;
        self.builder
            .build_conditional_branch(done, left, busy)
            .llvm_ctx("route the argument handoff")?;
        self.builder.position_at_end(busy);
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
        )?;
        self.builder.position_at_end(left);
        Ok(())
    }

    /// Build the config from the construction arguments and hand the runtime
    /// the declared children in order. A child that cannot be spawned fails
    /// the construction, so a supervisor handle always names a complete tree.
    pub(super) fn emit_supervisor_spawn(
        &self,
        id: SupervisorId,
        nested: bool,
        sources: &[StorageId],
        result: Option<StorageId>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let supervisor = self.supervisor(id)?;
        let result = result.ok_or_else(|| {
            CodegenError::FailClosed("supervisor spawn lacks its handle output".into())
        })?;
        let sets: Vec<_> = supervisor
            .children
            .iter()
            .enumerate()
            .filter_map(|(i, c)| c.is_set.then_some(i))
            .collect();
        let backoff_children: Vec<usize> = supervisor.backoff_children().collect();
        let stop_children: Vec<usize> = supervisor
            .stop_bound_children()
            .map(|(child, _)| child)
            .collect();
        if sources.len()
            != supervisor.config.len()
                + 2 * backoff_children.len()
                + stop_children.len()
                + sets.len() * 2
                + 2
        {
            return Err(CodegenError::FailClosed(
                "supervisor spawn does not transfer its exact config".into(),
            ));
        }
        let (sources, intensity) = sources.split_at(sources.len() - 2);
        let max_restarts = self.load(intensity[0], "supervisor.max_restarts")?;
        let window_ns = self.load(intensity[1], "supervisor.window_ns")?;
        let sizes = &sources[sources.len() - sets.len() * 2..];
        let backoffs = &sources[supervisor.config.len()..][..2 * backoff_children.len()];
        let stop_bounds =
            &sources[supervisor.config.len() + backoffs.len()..][..stop_children.len()];
        let sources = &sources[..supervisor.config.len()];
        self.hand_off_arguments(sources)?;
        let child_count = u32::try_from(supervisor.children.len())
            .map_err(|_| CodegenError::FailClosed("supervisor child count exceeds u32".into()))?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let config_ty = config_type(self.module, self.ctx, &supervisor.config, false)?;
        let config = if supervisor.config.is_empty() {
            ptr.const_null()
        } else {
            let size = target.get_abi_size(&config_ty.as_basic_type_enum());
            let config =
                super::actor::allocate(self.ctx, self.target_data, self.llvm, &self.builder, size)?;
            for (index, source) in sources.iter().enumerate() {
                let index = u32::try_from(index)
                    .map_err(|_| CodegenError::FailClosed("config field exceeds u32".into()))?;
                let field = self
                    .builder
                    .build_struct_gep(config_ty, config, index, "supervisor.config.field")
                    .llvm_ctx("address config field")?;
                self.builder
                    .build_store(field, self.load(*source, "supervisor.config.value")?)
                    .llvm_ctx("transfer config field")?;
            }
            config
        };
        let drop = self
            .llvm
            .get_function(&symbol(supervisor, "config_drop"))
            .map_or(ptr.const_null(), |function| {
                function.as_global_value().as_pointer_value()
            });
        let children_table = self
            .llvm
            .get_global(&symbol(supervisor, "children"))
            .ok_or_else(|| {
                CodegenError::FailClosed("supervisor lacks its declared child table".into())
            })?
            .as_pointer_value();
        let children = if !backoff_children.is_empty()
            || !stop_children.is_empty()
            || !sets.is_empty()
        {
            let entry_ty = native_child_spec_type(self.ctx, self.target_data);
            let array_ty = entry_ty.array_type(child_count);
            let local = self
                .builder
                .build_alloca(array_ty, "supervisor.children")
                .llvm_ctx("allocate configured child deadlines")?;
            let defaults = self
                .builder
                .build_load(array_ty, children_table, "supervisor.children.defaults")
                .llvm_ctx("read child descriptor defaults")?;
            self.builder
                .build_store(local, defaults)
                .llvm_ctx("copy child descriptor defaults")?;
            let entry = |slot: usize| {
                // SAFETY: the slot is derived from the verified child table.
                unsafe {
                    self.builder.build_in_bounds_gep(
                        array_ty,
                        local,
                        &[
                            self.ctx.i32_type().const_zero(),
                            self.ctx.i32_type().const_int(slot as u64, false),
                        ],
                        "supervisor.child.descriptor",
                    )
                }
                .llvm_ctx("address the configured child")
            };
            for (slot, pair) in backoff_children.iter().zip(backoffs.chunks_exact(2)) {
                let entry = entry(*slot)?;
                for (field, source) in [
                    runtime_abi::native_child_spec::BACKOFF_INITIAL_NS,
                    runtime_abi::native_child_spec::BACKOFF_MAXIMUM_NS,
                ]
                .into_iter()
                .zip(pair)
                {
                    let field = self
                        .builder
                        .build_struct_gep(entry_ty, entry, field, "supervisor.child.backoff")
                        .llvm_ctx("address the child restart delay")?;
                    self.builder
                        .build_store(field, self.load(*source, "supervisor.child.backoff.value")?)
                        .llvm_ctx("set the child restart delay")?;
                }
            }
            for (slot, pair) in sets.iter().zip(sizes.chunks_exact(2)) {
                let descriptor = entry(*slot)?;
                for (field, source) in [
                    runtime_abi::native_child_spec::INITIAL_COUNT,
                    runtime_abi::native_child_spec::MEMBER_MAX,
                ]
                .into_iter()
                .zip(pair)
                {
                    let dest = self
                        .builder
                        .build_struct_gep(entry_ty, descriptor, field, "set.size")
                        .llvm_ctx("address set size")?;
                    self.builder
                        .build_store(dest, self.load(*source, "size")?)
                        .llvm_ctx("set initial count or maximum")?;
                }
            }
            for (slot, source) in stop_children.iter().zip(stop_bounds) {
                let bound = self
                    .load(*source, "supervisor.stop.bound")?
                    .into_int_value();
                // A bound already passed acts as `0s`; the runtime reserves
                // -1 for no bound and refuses any other negative one.
                let zero = bound.get_type().const_zero();
                let passed = self
                    .builder
                    .build_int_compare(IntPredicate::SLT, bound, zero, "supervisor.stop.passed")
                    .llvm_ctx("compare the child stop bound")?;
                let bound = self
                    .builder
                    .build_select(passed, zero, bound, "supervisor.stop.bound.clamped")
                    .llvm_ctx("clamp the child stop bound")?;
                let entry = entry(*slot)?;
                let field = self
                    .builder
                    .build_struct_gep(
                        entry_ty,
                        entry,
                        runtime_abi::native_child_spec::STOP_NS,
                        "supervisor.child.stop_ns",
                    )
                    .llvm_ctx("address the child stop bound")?;
                self.builder
                    .build_store(field, bound)
                    .llvm_ctx("set the child stop bound")?;
            }
            local
        } else {
            children_table
        };
        let hew_types::ResolvedTy::Named { head, .. } = &supervisor.handle_ty else {
            return Err(CodegenError::FailClosed(format!(
                "supervisor {} has a handle type without a name: {}",
                supervisor.id.0, supervisor.handle_ty
            )));
        };
        let type_name = c_string_literal(
            self.ctx,
            self.llvm,
            head.registry_key(),
            &symbol(supervisor, "type_name"),
        );
        let spawn = get_or_declare_external(
            self.llvm,
            "hew_supervisor_native_spawn_new",
            ptr.fn_type(
                &[
                    self.ctx.i32_type().into(),
                    self.ctx.i64_type().into(),
                    self.ctx.i64_type().into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                    word.into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                    self.ctx.i32_type().into(),
                ],
                false,
            ),
        )?;
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("supervisor construction requires a resumable body".into())
        })?;
        let wake = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let waker = call_value(
            &self.builder,
            wake,
            &[frame.state.into()],
            "supervisor.waker",
        )?;
        let operation = self
            .builder
            .build_call(
                spawn,
                &[
                    self.ctx
                        .i32_type()
                        .const_int(strategy_code(supervisor.strategy), false)
                        .into(),
                    max_restarts.into(),
                    window_ns.into(),
                    config.into(),
                    drop.into(),
                    children.into(),
                    word.const_int(u64::from(child_count), false).into(),
                    waker.into(),
                    self.llvm
                        .get_global(hew_cabi::live::SYMBOL_CODE_OWNER)
                        .map_or_else(|| ptr.const_null(), |owner| owner.as_pointer_value())
                        .into(),
                    type_name.into(),
                    self.ctx
                        .i32_type()
                        .const_int(u64::from(nested), false)
                        .into(),
                ],
                "supervisor.operation",
            )
            .llvm_ctx("construct the declared supervisor")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| {
                CodegenError::FailClosed("supervisor construction returned void".into())
            })?
            .into_pointer_value();
        // `new` adopts the config on every path. No cancellation or suspension
        // may leave its transferred source owners available for caller cleanup.
        for source in sources {
            self.clear_owned(*source)?;
        }
        let token = self.poll_supervisor_construction(operation)?;
        self.store(result, token.into())?;
        // The transferred fault owns its category, including deadline and
        // cancellation. Reconstructing a status from the invalid token would
        // erase that category before scope recovery consumes it.
        let fault = self
            .builder
            .build_load(ptr, self.active_fault, "supervisor.fault")
            .llvm_ctx("read the final construction diagnostic")?
            .into_pointer_value();
        self.state_value("hew_fault_code", fault)
    }

    /// `sup.child`: the stable role, minted from the supervisor handle and the
    /// declared slot. Resolution happens at every use, never here.
    pub(super) fn emit_supervisor_child(
        &self,
        id: SupervisorId,
        child: u32,
        is_set: bool,
        sources: &[StorageId],
        result: Option<StorageId>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let supervisor = self.supervisor(id)?;
        let [source] = sources else {
            return Err(CodegenError::FailClosed(
                "child lookup requires one supervisor handle".into(),
            ));
        };
        let result = result
            .ok_or_else(|| CodegenError::FailClosed("child lookup lacks its role output".into()))?;
        let slot = child;
        let token = self.load_supervisor_owner(*source)?;
        if !is_set {
            let nested = matches!(
                supervisor.children[child as usize].role,
                hew_mir::physical::SemSupervisedRole::Supervisor(_)
            );
            let role = self.mint_actor_role(
                token,
                self.ctx.i32_type().const_int(u64::from(slot), false).into(),
                nested,
            )?;
            self.store(result, role)?;
            return Ok(self.ctx.i32_type().const_zero());
        }
        let role = self.slots[result.0 as usize];
        let fields = [token.get_type(), self.ctx.i32_type().into()];
        let role_ty = self.ctx.struct_type(&fields, false);
        let handle = self
            .builder
            .build_struct_gep(role_ty, role, 0, "role.handle")
            .llvm_ctx("address the role's supervisor")?;
        self.builder
            .build_store(handle, token)
            .llvm_ctx("record the role's supervisor")?;
        let key = self
            .builder
            .build_struct_gep(role_ty, role, 1, "role.slot")
            .llvm_ctx("address the role's slot")?;
        self.builder
            .build_store(key, self.ctx.i32_type().const_int(u64::from(slot), false))
            .llvm_ctx("record the role's slot")?;
        Ok(self.ctx.i32_type().const_zero())
    }

    pub(super) fn emit_children_len(
        &self,
        sources: &[StorageId],
        result: StorageId,
        normal: &hew_mir::physical::PhysicalEdge,
    ) -> CodegenResult<()> {
        let [view] = sources else {
            return Err(CodegenError::FailClosed(
                "children length requires its handle".into(),
            ));
        };
        let view = self.load(*view, "children")?.into_struct_value();
        let owner = self
            .builder
            .build_extract_value(view, 0, "owner")
            .llvm_ctx("read supervisor")?;
        let child = self
            .builder
            .build_extract_value(view, 1, "child")
            .llvm_ctx("read declaration index")?;
        let len = get_or_declare_external(
            self.llvm,
            "hew_supervisor_children_len",
            self.ctx
                .i64_type()
                .fn_type(&[owner.get_type().into(), child.get_type().into()], false),
        )?;
        let count = call_value(
            &self.builder,
            len,
            &[owner.into(), child.into()],
            "children.len",
        )?;
        self.store(result, count)?;
        self.emit_result_edge(Some(result), normal)
    }

    fn member_pack(
        &self,
        spawn: CallableId,
        keys: &[ResolvedTy],
        temporary: bool,
        sources: &[StorageId],
    ) -> CodegenResult<[PointerValue<'ctx>; 4]> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let body = callable(self.module, spawn)?;
        let pack = config_type(self.module, self.ctx, keys, temporary)?;
        let size = self.target_data.get_abi_size(&pack.as_basic_type_enum());
        let data = super::actor::allocate(
            self.ctx,
            self.target_data,
            self.llvm,
            &self.builder,
            size.max(1),
        )?;
        for (index, source) in sources.iter().skip(1).enumerate() {
            let dest = self
                .builder
                .build_struct_gep(pack, data, key_index(index)?, "start.field")
                .llvm_ctx("address start key")?;
            self.builder
                .build_store(dest, self.load(*source, "start.key")?)
                .llvm_ctx("store start key")?;
        }
        if temporary {
            let flag = self
                .builder
                .build_struct_gep(pack, data, key_index(keys.len())?, "start.moved")
                .llvm_ctx("address transfer flag")?;
            self.builder
                .build_store(flag, self.ctx.bool_type().const_zero())
                .llvm_ctx("retain temporary keys until admission")?;
        }
        let adapter = self
            .llvm
            .get_function(&format!("{}_start", body.symbol))
            .ok_or_else(|| CodegenError::FailClosed("member start has no adapter".into()))?
            .as_global_value()
            .as_pointer_value();
        let drop = self
            .llvm
            .get_function(&format!("{}_release", body.symbol))
            .map_or(ptr.const_null(), |f| f.as_global_value().as_pointer_value());
        let code = self
            .llvm
            .get_global(hew_cabi::live::SYMBOL_CODE_OWNER)
            .map_or(ptr.const_null(), |owner| owner.as_pointer_value());
        Ok([adapter, data, drop, code])
    }

    fn emit_member_start(
        &self,
        start: Option<(u32, CallableId, &[ResolvedTy], bool)>,
        sources: &[StorageId],
        ty: &ResolvedTy,
        result: Option<StorageId>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let output = result
            .ok_or_else(|| CodegenError::FailClosed("member start requires a result".into()))?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("member start requires a resumable body".into())
        })?;
        let wake = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let waker = call_value(&self.builder, wake, &[frame.state.into()], "start.waker")?;
        let first = self.load(sources[0], "start.owner")?;
        let op = if let Some((child, spawn, keys, temporary)) = start {
            self.hand_off_arguments(&sources[1..])?;
            let [adapter, data, drop, code] = self.member_pack(spawn, keys, temporary, sources)?;
            let new = get_or_declare_external(
                self.llvm,
                "hew_supervisor_member_new",
                ptr.fn_type(
                    &[
                        word.into(),
                        self.ctx.i32_type().into(),
                        ptr.into(),
                        ptr.into(),
                        ptr.into(),
                        ptr.into(),
                        ptr.into(),
                    ],
                    false,
                ),
            )?;
            call_value(
                &self.builder,
                new,
                &[
                    first.into(),
                    self.ctx
                        .i32_type()
                        .const_int(u64::from(child), false)
                        .into(),
                    adapter.into(),
                    data.into(),
                    drop.into(),
                    waker.into(),
                    code.into(),
                ],
                "start",
            )?
        } else {
            let retry = get_or_declare_external(
                self.llvm,
                "hew_supervisor_member_retry",
                ptr.fn_type(&[ptr.into(), ptr.into()], false),
            )?;
            call_value(&self.builder, retry, &[first.into(), waker.into()], "retry")?
        }
        .into_pointer_value();
        for source in sources {
            self.clear_owned(*source)?;
        }
        self.poll_construction(op, "hew_supervisor_member_poll")?;
        self.take_member_start(op, ty, output)
    }

    fn take_member_start(
        &self,
        op: PointerValue<'ctx>,
        ty: &ResolvedTy,
        output: StorageId,
    ) -> CodegenResult<IntValue<'ctx>> {
        use hew_mir::RuntimeVariantRole as Role;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let int = self.ctx.i32_type();
        let values = self.value_emitter();
        let pid = values.entry_scratch(word.into(), "start.pid")?;
        let failure = values.entry_scratch(ptr.into(), "start.failure")?;
        let take = get_or_declare_external(
            self.llvm,
            "hew_supervisor_member_take",
            int.fn_type(&[ptr.into(), ptr.into(), ptr.into()], false),
        )?;
        let outcome = call_value(
            &self.builder,
            take,
            &[op.into(), pid.into(), failure.into()],
            "start.outcome",
        )?
        .into_int_value();
        let variant = |ty: &ResolvedTy| {
            self.module
                .variant_glue
                .iter()
                .find(|g| g.ty == *ty)
                .ok_or_else(|| {
                    CodegenError::FailClosed("start lacks verified variant layout".into())
                })
        };
        let tag = |glue: &PhysicalVariantGlue, role| {
            glue.runtime_tag(role)
                .ok_or_else(|| CodegenError::FailClosed(format!("start lacks {role:?}")))
        };
        let result = variant(ty)?;
        let ok = tag(result, Role::ResultOk)?;
        let err = tag(result, Role::ResultErr)?;
        let error = variant(&result.variants[err as usize].fields[0].ty)?;
        let err_layout = self.layout(&error.ty)?;
        let err_slot =
            values.entry_scratch(llvm_type(self.ctx, &err_layout.repr)?, "start.error")?;
        let out = self.slots[output.0 as usize];
        let block = |name| self.ctx.append_basic_block(self.value, name);
        let started = block("started");
        let full = block("full");
        let stopping = block("stopping");
        let consumed = block("stopping.consumed");
        let faulted = block("faulted");
        let cancelled = block("cancelled");
        let complete = block("start.complete");
        let done = block("start.done");
        self.builder
            .build_switch(
                outcome,
                cancelled,
                &[
                    (int.const_zero(), started),
                    (int.const_int(1, false), full),
                    (int.const_int(2, false), stopping),
                    (int.const_int(3, false), faulted),
                    (int.const_int(5, false), consumed),
                ],
            )
            .llvm_ctx("classify member start")?;
        self.builder.position_at_end(started);
        let handle = self
            .builder
            .build_load(word, pid, "member")
            .llvm_ctx("take new member")?;
        self.write_variant_value(out, ok, &[handle], result.id)?;
        self.free_handle("hew_supervisor_member_free", op)?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish start")?;
        for (branch, role) in [
            (full, Role::StartErrorFull),
            (stopping, Role::StartErrorStopping),
            (consumed, Role::StartErrorStopping),
            (faulted, Role::StartErrorFaulted),
        ] {
            self.builder.position_at_end(branch);
            let case = tag(error, role)?;
            let payload = if role == Role::StartErrorFaulted {
                let snapshot = self
                    .builder
                    .build_load(ptr, failure, "init.failure")
                    .llvm_ctx("borrow init failure")?
                    .into_pointer_value();
                let kind_fn = get_or_declare_external(
                    self.llvm,
                    "hew_failure_snapshot_kind",
                    int.fn_type(&[ptr.into()], false),
                )?;
                let kind = call_value(&self.builder, kind_fn, &[snapshot.into()], "init.kind")?
                    .into_int_value();
                let info_ty = &error.variants[case as usize].fields[0].ty;
                let layout = self.layout(info_ty)?;
                let info = values.entry_scratch(llvm_type(self.ctx, &layout.repr)?, "init.info")?;
                values.emit_failure_info(info_ty, info, snapshot, kind)?;
                self.free_handle("hew_supervisor_member_free", op)?;
                values.load_value(info, layout, "init.fault")?
            } else if role == Role::StartErrorStopping {
                let keys = variant(&error.variants[case as usize].fields[0].ty)?;
                let layout = self.layout(&keys.ty)?;
                let slot =
                    values.entry_scratch(llvm_type(self.ctx, &layout.repr)?, "start.keys")?;
                if branch == consumed {
                    self.write_variant_value(slot, tag(keys, Role::OptionNone)?, &[], keys.id)?;
                    self.free_handle("hew_supervisor_member_free", op)?;
                } else {
                    self.write_variant_value(
                        slot,
                        tag(keys, Role::OptionSome)?,
                        &[op.into()],
                        keys.id,
                    )?;
                }
                values.load_value(slot, layout, "start.retry")?
            } else {
                // The refused operation owns its supervisor and unconsumed key pack.
                op.into()
            };
            self.write_variant_value(err_slot, case, &[payload], error.id)?;
            let value = values.load_value(err_slot, err_layout, "start.error.value")?;
            self.write_variant_value(out, err, &[value], result.id)?;
            self.builder
                .build_unconditional_branch(complete)
                .llvm_ctx("return start error")?;
        }
        self.builder.position_at_end(complete);
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("return start result")?;
        self.builder.position_at_end(cancelled);
        self.initialize_cancellation_fault()?;
        let cancellation = self
            .builder
            .build_load(ptr, self.active_fault, "cancel.fault")
            .llvm_ctx("read start cancellation")?;
        let with_member = get_or_declare_external(
            self.llvm,
            "hew_supervisor_member_cancelled",
            ptr.fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        let fault = call_value(
            &self.builder,
            with_member,
            &[op.into(), cancellation.into()],
            "start.cancelled",
        )?;
        let code = self.state_value("hew_fault_code", fault.into_pointer_value())?;
        self.store_active_fault_value(fault, code)?;
        self.free_handle("hew_supervisor_member_free", op)?;
        let status = self
            .builder
            .build_load(int, self.active_status, "cancel.status")
            .llvm_ctx("read start cancellation")?;
        let cancel_end = self.builder.get_insert_block().expect("cancellation block");
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("propagate start cancellation")?;
        self.builder.position_at_end(done);
        let result = self
            .builder
            .build_phi(int, "start.status")
            .llvm_ctx("select start status")?;
        result.add_incoming(&[(&int.const_zero(), complete), (&status, cancel_end)]);
        Ok(result.as_basic_value().into_int_value())
    }

    fn mint_actor_role(
        &self,
        owner: BasicValueEnum<'ctx>,
        slot: BasicValueEnum<'ctx>,
        nested: bool,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let mint = get_or_declare_external(
            self.llvm,
            "hew_supervisor_native_role_owner",
            owner.into_int_value().get_type().fn_type(
                &[
                    owner.get_type().into(),
                    self.ctx.i32_type().into(),
                    self.ctx.bool_type().into(),
                ],
                false,
            ),
        )?;
        self.builder
            .build_call(
                mint,
                &[
                    owner.into(),
                    slot.into(),
                    self.ctx
                        .bool_type()
                        .const_int(u64::from(nested), false)
                        .into(),
                ],
                "role.token",
            )
            .llvm_ctx("mint the stable role token")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("role token returned void".into()))
    }

    fn load_supervisor_owner(&self, source: StorageId) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.load(source, "role.supervisor")
    }

    pub(super) fn load_actor_target(
        &self,
        id: StorageId,
        name: &str,
    ) -> CodegenResult<IntValue<'ctx>> {
        Ok(self.load(id, name)?.into_int_value())
    }
}

#[cfg(test)]
mod abi_tests {
    use super::super::actor::{c_mirror_mismatch, field_size};
    use super::*;
    use hew_runtime::supervisor::HewNativeChildSpec;
    use std::mem::{align_of, offset_of, size_of};

    fn fields() -> [(usize, usize); 12] {
        [
            (
                offset_of!(HewNativeChildSpec, restart_policy),
                field_size(|spec: &HewNativeChildSpec| &spec.restart_policy),
            ),
            (
                offset_of!(HewNativeChildSpec, role_kind),
                field_size(|spec: &HewNativeChildSpec| &spec.role_kind),
            ),
            (
                offset_of!(HewNativeChildSpec, spawn),
                field_size(|spec: &HewNativeChildSpec| &spec.spawn),
            ),
            (
                offset_of!(HewNativeChildSpec, name),
                field_size(|spec: &HewNativeChildSpec| &spec.name),
            ),
            (
                offset_of!(HewNativeChildSpec, stop_ns),
                field_size(|spec: &HewNativeChildSpec| &spec.stop_ns),
            ),
            (
                offset_of!(HewNativeChildSpec, startup_rank),
                field_size(|spec: &HewNativeChildSpec| &spec.startup_rank),
            ),
            (
                offset_of!(HewNativeChildSpec, unbounded),
                field_size(|spec: &HewNativeChildSpec| &spec.unbounded),
            ),
            (
                offset_of!(HewNativeChildSpec, dispatch),
                field_size(|spec: &HewNativeChildSpec| &spec.dispatch),
            ),
            (
                offset_of!(HewNativeChildSpec, backoff_initial_ns),
                field_size(|spec: &HewNativeChildSpec| &spec.backoff_initial_ns),
            ),
            (
                offset_of!(HewNativeChildSpec, backoff_maximum_ns),
                field_size(|spec: &HewNativeChildSpec| &spec.backoff_maximum_ns),
            ),
            (
                offset_of!(HewNativeChildSpec, initial_count),
                field_size(|spec: &HewNativeChildSpec| &spec.initial_count),
            ),
            (
                offset_of!(HewNativeChildSpec, member_max),
                field_size(|spec: &HewNativeChildSpec| &spec.member_max),
            ),
        ]
    }

    #[test]
    fn native_child_spec_matches_the_runtime_c_abi() {
        let ctx = Context::create();
        assert_eq!(
            c_mirror_mismatch(
                native_child_spec_type(&ctx, &host_target_data()),
                &fields(),
                size_of::<HewNativeChildSpec>(),
                align_of::<HewNativeChildSpec>(),
            ),
            None
        );
    }

    /// The guard sees a reordered mirror: the spawn adapter ahead of the role.
    #[test]
    fn a_reordered_child_spec_mirror_is_caught() {
        let ctx = Context::create();
        let ptr = ctx.ptr_type(AddressSpace::default());
        let reordered = ctx.struct_type(
            &[
                ctx.i32_type().into(),
                ptr.into(),
                ctx.i64_type().into(),
                ctx.i32_type().into(),
                ptr.into(),
                ctx.i32_type().into(),
                ptr.into(),
            ],
            false,
        );
        assert!(c_mirror_mismatch(
            reordered,
            &fields(),
            size_of::<HewNativeChildSpec>(),
            align_of::<HewNativeChildSpec>(),
        )
        .is_some());
    }
}
