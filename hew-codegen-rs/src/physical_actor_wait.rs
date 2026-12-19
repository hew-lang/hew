//! Checked mailbox capacity waits retain the source message until admission.

use super::*;
use hew_runtime::actor_native::HewSubmitStatus;

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn emit_actor_observation_wait(
        &self,
        target: BasicValueEnum<'ctx>,
        kind: u64,
        id: PointerValue<'ctx>,
        unwind: Option<&PhysicalEdge>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("actor observation requires a resumable invocation".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let wake = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let waker = call_value(
            &self.builder,
            wake,
            &[frame.state.into()],
            "observation.waker",
        )?;
        let new = get_or_declare_external_widened(
            self.llvm,
            "hew_native_actor_observe_new",
            ptr.fn_type(
                &[
                    target.get_type().into(),
                    self.ctx.i8_type().into(),
                    ptr.into(),
                ],
                false,
            ),
            &[(1, Widen::Zero)],
        )?;
        let operation = call_value(
            &self.builder,
            new,
            &[
                target.into(),
                self.ctx.i8_type().const_int(kind, false).into(),
                waker.into(),
            ],
            "observation.operation",
        )?
        .into_pointer_value();
        let poll = self.ctx.append_basic_block(self.value, "observation.poll");
        let inspect = self
            .ctx
            .append_basic_block(self.value, "observation.inspect");
        let pending = self
            .ctx
            .append_basic_block(self.value, "observation.pending");
        let complete = self
            .ctx
            .append_basic_block(self.value, "observation.complete");
        let cancelled = self
            .ctx
            .append_basic_block(self.value, "observation.cancelled");
        let destroyed = self
            .ctx
            .append_basic_block(self.value, "observation.invalid");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll actor observation")?;
        self.builder.position_at_end(poll);
        let cancellation = self.state_value("hew_coro_state_is_cancelled", frame.state)?;
        let cancelled_now = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancellation,
                self.ctx.i32_type().const_zero(),
                "observation.cancel.requested",
            )
            .llvm_ctx("inspect observation cancellation")?;
        self.builder
            .build_conditional_branch(cancelled_now, cancelled, inspect)
            .llvm_ctx("route observation cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_native_actor_observe_poll", operation)?;
        let waiting = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_all_ones(),
                "observation.waiting",
            )
            .llvm_ctx("inspect observation readiness")?;
        self.builder
            .build_conditional_branch(waiting, pending, complete)
            .llvm_ctx("route observation readiness")?;
        self.builder.position_at_end(pending);
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
            destroyed,
        )?;
        self.builder.position_at_end(destroyed);
        self.reject_invalid_task_state()?;
        self.builder.position_at_end(cancelled);
        self.free_handle("hew_native_actor_observe_free", operation)?;
        self.initialize_cancellation_fault()?;
        if let Some(unwind) = unwind {
            self.emit_edge(unwind)?;
        } else {
            self.emit_propagate_fault()?;
        }
        self.builder.position_at_end(complete);
        let take = get_or_declare_external(
            self.llvm,
            "hew_native_actor_observe_take",
            self.ctx
                .i32_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        let result = call_value(
            &self.builder,
            take,
            &[operation.into(), id.into()],
            "observation.result",
        )?
        .into_int_value();
        self.free_handle("hew_native_actor_observe_free", operation)?;
        Ok(result)
    }

    pub(super) fn emit_actor_await_restarted(
        &self,
        source: StorageId,
        unwind: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("restart wait requires a resumable invocation".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let wake = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let waker = call_value(
            &self.builder,
            wake,
            &[frame.state.into()],
            "restart.wait.waker",
        )?;
        let token = self.load(source, "restart.role")?;
        let new = get_or_declare_external(
            self.llvm,
            "hew_actor_restart_wait_new",
            ptr.fn_type(&[token.get_type().into(), ptr.into()], false),
        )?;
        let wait = call_value(
            &self.builder,
            new,
            &[token.into(), waker.into()],
            "restart.wait",
        )?
        .into_pointer_value();
        let poll = self.ctx.append_basic_block(self.value, "restart.wait.poll");
        let pending = self
            .ctx
            .append_basic_block(self.value, "restart.wait.pending");
        let complete = self
            .ctx
            .append_basic_block(self.value, "restart.wait.complete");
        let cancelled = self
            .ctx
            .append_basic_block(self.value, "restart.wait.cancelled");
        let destroyed = self
            .ctx
            .append_basic_block(self.value, "restart.wait.invalid.destroy");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll role restart")?;
        self.builder.position_at_end(poll);
        let cancellation = self.state_value("hew_coro_state_is_cancelled", frame.state)?;
        let cancelled_now = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancellation,
                self.ctx.i32_type().const_zero(),
                "restart.wait.cancel.requested",
            )
            .llvm_ctx("inspect restart waiter cancellation")?;
        let inspect = self
            .ctx
            .append_basic_block(self.value, "restart.wait.inspect");
        self.builder
            .build_conditional_branch(cancelled_now, cancelled, inspect)
            .llvm_ctx("select restart waiter cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_supervisor_native_restart_wait_poll", wait)?;
        let ready = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                status,
                self.ctx.i32_type().const_zero(),
                "restart.wait.ready",
            )
            .llvm_ctx("inspect role restart")?;
        self.builder
            .build_conditional_branch(ready, complete, pending)
            .llvm_ctx("select restart wait readiness")?;
        self.builder.position_at_end(pending);
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
            destroyed,
        )?;
        self.builder.position_at_end(destroyed);
        self.reject_invalid_task_state()?;
        self.builder.position_at_end(cancelled);
        self.free_handle("hew_supervisor_native_restart_wait_free", wait)?;
        self.initialize_cancellation_fault()?;
        if let Some(unwind) = unwind {
            self.emit_edge(unwind)?;
        } else {
            self.emit_propagate_fault()?;
        }
        self.builder.position_at_end(complete);
        self.free_handle("hew_supervisor_native_restart_wait_free", wait)
    }

    pub(super) fn new_actor_wait_edge(
        &self,
        target: BasicMetadataValueEnum<'ctx>,
        operation: u64,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let state = self.waiting_state()?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target_data = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target_data, None);
        let new = get_or_declare_external(
            self.llvm,
            "hew_actor_wait_edge_new",
            ptr.fn_type(
                &[ptr.into(), size_ty.into(), self.ctx.i32_type().into()],
                false,
            ),
        )?;
        Ok(call_value(
            &self.builder,
            new,
            &[
                state.into(),
                target,
                self.ctx.i32_type().const_int(operation, false).into(),
            ],
            "actor.wait.edge",
        )?
        .into_pointer_value())
    }

    pub(super) fn new_actor_wait_edge_for_call(
        &self,
        call: PointerValue<'ctx>,
        operation: u64,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let state = self.waiting_state()?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let new = get_or_declare_external(
            self.llvm,
            "hew_actor_wait_edge_new_for_call",
            ptr.fn_type(&[ptr.into(), ptr.into(), self.ctx.i32_type().into()], false),
        )?;
        Ok(call_value(
            &self.builder,
            new,
            &[
                state.into(),
                call.into(),
                self.ctx.i32_type().const_int(operation, false).into(),
            ],
            "actor.wait.edge",
        )?
        .into_pointer_value())
    }

    /// Arm a wait edge with the invocation that polls its operation.
    pub(super) fn prepare_actor_wait_edge(&self, edge: PointerValue<'ctx>) -> CodegenResult<()> {
        let state = self.waiting_state()?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let prepare = get_or_declare_external(
            self.llvm,
            "hew_actor_wait_edge_prepare",
            self.ctx
                .void_type()
                .fn_type(&[pointer.into(), pointer.into()], false),
        )?;
        self.builder
            .build_call(prepare, &[edge.into(), state.into()], "")
            .llvm_ctx("arm an actor wait edge")?;
        Ok(())
    }

    pub(super) fn check_actor_wait_cycle(
        &self,
        edge: PointerValue<'ctx>,
        cycle: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let status = self.state_value("hew_actor_wait_edge_pending", edge)?;
        let detected = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                status,
                self.ctx.i32_type().const_zero(),
                "actor.wait.cycle",
            )
            .llvm_ctx("inspect local wait cycle")?;
        let pending = self
            .ctx
            .append_basic_block(self.value, "actor.wait.acyclic");
        self.builder
            .build_conditional_branch(detected, cycle, pending)
            .llvm_ctx("route a proven local cycle through cleanup")?;
        self.builder.position_at_end(pending);
        Ok(())
    }

    pub(super) fn initialize_actor_cycle_fault(
        &self,
        edge: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let fault = get_or_declare_external(
            self.llvm,
            "hew_actor_wait_edge_fault",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let fault = call_value(&self.builder, fault, &[edge.into()], "actor.wait.fault")?;
        self.store_active_fault(fault, HEW_TRAP_ACTOR_WAIT_CYCLE)
    }

    pub(super) fn discard_pending_message(&self, source: StorageId) -> CodegenResult<()> {
        let recipe = self
            .module
            .actor_recipes
            .get(&self.storage(source)?.ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("pending message lacks its value recipe".into())
            })?;
        if let Some(action) = recipe.destroy {
            self.destroy_owned_operand(source, action)
        } else {
            self.clear_owned(source)
        }
    }

    pub(super) fn emit_actor_await_stopped(
        &self,
        source: StorageId,
        result: Option<StorageId>,
        unwind: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        self.emit_actor_wait(source, result, unwind, false)
    }

    /// Write how the waited-for incarnation ended into `result`, a
    /// `DownReason`: one constant construction per runtime reason, and for a
    /// crash one per kind. A value the runtime never writes reads as the first
    /// case of its mapping.
    fn emit_actor_wait_end(
        &self,
        wait: PointerValue<'ctx>,
        result: StorageId,
    ) -> CodegenResult<()> {
        use hew_mir::RuntimeVariantRole as Role;
        let glue_for = |ty: &ResolvedTy| {
            self.module
                .variant_glue
                .iter()
                .find(|glue| glue.ty == *ty)
                .ok_or_else(|| {
                    CodegenError::FailClosed(format!(
                        "`stopped` lacks the {} recipe",
                        ty.user_facing()
                    ))
                })
        };
        let reason_glue = glue_for(&self.storage(result)?.ty)?;
        let kind_glue = glue_for(&ResolvedTy::named_builtin(
            hew_types::BuiltinType::CrashKind,
            Vec::new(),
        ))?;
        let i32_ty = self.ctx.i32_type();
        let kind_slot = self
            .builder
            .build_alloca(i32_ty, "stopped.crash.kind")
            .llvm_ctx("allocate the crash kind of an end")?;
        let read = get_or_declare_external(
            self.llvm,
            "hew_actor_wait_end",
            i32_ty.fn_type(
                &[wait.get_type().into(), kind_slot.get_type().into()],
                false,
            ),
        )?;
        let reason = call_value(
            &self.builder,
            read,
            &[wait.into(), kind_slot.into()],
            "stopped.reason",
        )?
        .into_int_value();
        let entry = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::FailClosed("`stopped` lacks a block".into()))?;
        let destination = self.slots[result.0 as usize];
        let done = self.ctx.append_basic_block(self.value, "stopped.end.done");
        // One block per mapped case writes that case and joins `done`.
        let switch_over = |value: IntValue<'ctx>,
                           mapping: &[(i32, Role)],
                           name: &str,
                           write: &dyn Fn(Role) -> CodegenResult<()>|
         -> CodegenResult<()> {
            let from = self
                .builder
                .get_insert_block()
                .ok_or_else(|| CodegenError::FailClosed("`stopped` lacks a block".into()))?;
            let mut cases = Vec::new();
            for &(raw, role) in mapping {
                let block = self.ctx.append_basic_block(self.value, name);
                self.builder.position_at_end(block);
                write(role)?;
                if self
                    .builder
                    .get_insert_block()
                    .and_then(|block| block.get_terminator())
                    .is_none()
                {
                    self.builder
                        .build_unconditional_branch(done)
                        .llvm_ctx("finish the end of `stopped`")?;
                }
                cases.push((
                    i32_ty.const_int(u64::from(raw.cast_unsigned()), false),
                    block,
                ));
            }
            self.builder.position_at_end(from);
            let value = self
                .builder
                .build_int_cast(value, i32_ty, "stopped.discriminant")
                .llvm_ctx("read the end of `stopped`")?;
            self.builder
                .build_switch(value, cases[0].1, &cases)
                .llvm_ctx("select the end of `stopped`")?;
            Ok(())
        };
        let tag = |glue: &hew_mir::physical::PhysicalVariantGlue, role: Role| {
            glue.runtime_tag(role).ok_or_else(|| {
                CodegenError::FailClosed(format!("`stopped` end lacks role {role:?}"))
            })
        };
        let kind_ty = llvm_type(
            self.ctx,
            &self
                .value_emitter()
                .variant_layout(&kind_glue.ty)?
                .object
                .repr,
        )?;
        let kind_value = self
            .builder
            .build_alloca(kind_ty, "stopped.crash.value")
            .llvm_ctx("allocate the crash kind value")?;
        let write_reason = |role: Role| -> CodegenResult<()> {
            if role != Role::DownReasonCrashed {
                return self.write_variant_value(
                    destination,
                    tag(reason_glue, role)?,
                    &[],
                    reason_glue.id,
                );
            }
            let kind = self
                .builder
                .build_load(i32_ty, kind_slot, "stopped.crash.raw")
                .llvm_ctx("read the crash kind of an end")?
                .into_int_value();
            let write_kind = |kind_role: Role| -> CodegenResult<()> {
                self.write_variant_value(
                    kind_value,
                    tag(kind_glue, kind_role)?,
                    &[],
                    kind_glue.id,
                )?;
                let kind = self
                    .builder
                    .build_load(kind_ty, kind_value, "stopped.crash")
                    .llvm_ctx("take the crash kind value")?;
                self.write_variant_value(
                    destination,
                    tag(reason_glue, role)?,
                    &[kind],
                    reason_glue.id,
                )
            };
            switch_over(
                kind,
                super::lifecycle::CRASH_KIND_ROLE_MAPPING,
                "stopped.crash.case",
                &write_kind,
            )
        };
        self.builder.position_at_end(entry);
        switch_over(
            reason,
            super::lifecycle::DOWN_REASON_ROLE_MAPPING,
            "stopped.end.case",
            &write_reason,
        )?;
        self.builder.position_at_end(done);
        Ok(())
    }

    pub(super) fn emit_actor_wait(
        &self,
        source: StorageId,
        result: Option<StorageId>,
        unwind: Option<&PhysicalEdge>,
        mandatory_cleanup: bool,
    ) -> CodegenResult<()> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("actor wait requires a resumable invocation".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let wake = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let waker = call_value(
            &self.builder,
            wake,
            &[frame.state.into()],
            "actor.wait.waker",
        )?;
        let target = self.load(source, "actor.wait.target")?;
        let cycle = self
            .ctx
            .append_basic_block(self.value, "actor.wait.cycle.fault");
        let new = get_or_declare_external(
            self.llvm,
            "hew_actor_wait_new",
            ptr.fn_type(&[target.get_type().into(), ptr.into()], false),
        )?;
        let arguments = [target.into(), waker.into()];
        let wait = call_value(&self.builder, new, &arguments, "actor.wait")?.into_pointer_value();
        let edge_new = get_or_declare_external(
            self.llvm,
            "hew_actor_wait_edge_new_for_wait",
            ptr.fn_type(&[ptr.into(), ptr.into(), self.ctx.i32_type().into()], false),
        )?;
        let operation = if mandatory_cleanup { 4 } else { 2 };
        let edge = call_value(
            &self.builder,
            edge_new,
            &[
                frame.state.into(),
                wait.into(),
                self.ctx.i32_type().const_int(operation, false).into(),
            ],
            "actor.wait.edge",
        )?
        .into_pointer_value();
        let poll = self.ctx.append_basic_block(self.value, "actor.wait.poll");
        let inspect = self
            .ctx
            .append_basic_block(self.value, "actor.wait.inspect");
        let pending = self
            .ctx
            .append_basic_block(self.value, "actor.wait.pending");
        let complete = self
            .ctx
            .append_basic_block(self.value, "actor.wait.complete");
        let cancelled = self
            .ctx
            .append_basic_block(self.value, "actor.wait.cancelled");
        let failed = self.ctx.append_basic_block(self.value, "actor.wait.failed");
        let destroyed = self
            .ctx
            .append_basic_block(self.value, "actor.wait.invalid.destroy");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll actor termination")?;
        self.builder.position_at_end(poll);
        self.prepare_actor_wait_edge(edge)?;
        let cancellation = if mandatory_cleanup {
            self.ctx.i32_type().const_zero()
        } else {
            self.state_value("hew_coro_state_is_cancelled", frame.state)?
        };
        let cancelled_now = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancellation,
                self.ctx.i32_type().const_zero(),
                "actor.wait.cancel.requested",
            )
            .llvm_ctx("inspect waiter cancellation")?;
        self.builder
            .build_conditional_branch(cancelled_now, cancelled, inspect)
            .llvm_ctx("select waiter cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_actor_wait_poll", wait)?;
        self.builder
            .build_switch(
                status,
                failed,
                &[
                    (self.ctx.i32_type().const_zero(), pending),
                    (self.ctx.i32_type().const_int(1, false), complete),
                ],
            )
            .llvm_ctx("inspect terminal cleanup")?;
        self.builder.position_at_end(pending);
        if mandatory_cleanup {
            self.state_value("hew_actor_wait_edge_pending", edge)?;
        } else {
            self.check_actor_wait_cycle(edge, cycle)?;
        }
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
            destroyed,
        )?;
        self.builder.position_at_end(destroyed);
        self.reject_invalid_task_state()?;
        // The three failing exits record their fault and share one release.
        let mut join = self.exit_join("actor.wait.release");
        self.builder.position_at_end(failed);
        let take_fault = get_or_declare_external(
            self.llvm,
            "hew_actor_wait_take_fault",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let fault = call_value(
            &self.builder,
            take_fault,
            &[wait.into()],
            "actor.close.fault",
        )?;
        if mandatory_cleanup {
            let primary = self
                .builder
                .build_load(ptr, self.active_fault, "spawn.original.fault")
                .llvm_ctx("retain the construction fault")?;
            let combine = get_or_declare_external(
                self.llvm,
                "hew_fault_combine",
                ptr.fn_type(&[ptr.into(), ptr.into()], false),
            )?;
            let combined = call_value(
                &self.builder,
                combine,
                &[primary.into(), fault.into()],
                "spawn.combined.fault",
            )?;
            self.builder
                .build_store(self.active_fault, combined)
                .llvm_ctx("append construction cleanup diagnostics")?;
            self.builder
                .build_unconditional_branch(complete)
                .llvm_ctx("finish construction cleanup")?;
        } else {
            let code = self.state_value("hew_fault_code", fault.into_pointer_value())?;
            self.store_active_fault_value(fault, code)?;
            self.leave(&mut join, suspend::EXIT_UNWIND)?;
        }
        self.builder.position_at_end(cancelled);
        self.initialize_cancellation_fault()?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        self.builder.position_at_end(cycle);
        self.initialize_actor_cycle_fault(edge)?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        self.enter_join(&join)?;
        self.free_handle("hew_actor_wait_edge_free", edge)?;
        self.free_handle("hew_actor_wait_free", wait)?;
        if let Some(unwind) = unwind {
            self.emit_edge(unwind)?;
        } else {
            self.emit_propagate_fault()?;
        }
        self.builder.position_at_end(complete);
        self.free_handle("hew_actor_wait_edge_free", edge)?;
        if let Some(result) = result {
            self.emit_actor_wait_end(wait, result)?;
        }
        self.free_handle("hew_actor_wait_free", wait)
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "one owned submission and its exact protocol"
    )]
    pub(super) fn emit_owned_actor_submission(
        &self,
        request: &CallArgs<'ctx>,
        inline_wrapper: Option<PointerValue<'ctx>>,
        payload_release: PointerValue<'ctx>,
        payload_layout: PointerValue<'ctx>,
        source: StorageId,
        snapshot: inkwell::values::StructValue<'ctx>,
        unwind: Option<&PhysicalEdge>,
        policy: hew_types::actor_delivery::SendPolicy,
        admission: hew_types::actor_delivery::Admission,
        dispatch: PointerValue<'ctx>,
        owns_target: bool,
    ) -> CodegenResult<(IntValue<'ctx>, IntValue<'ctx>, IntValue<'ctx>)> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("submission requires a resumable invocation".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let call_slot = frame.shared_actor_call_storage(self.ctx)?;
        let wake = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let waker = call_value(
            &self.builder,
            wake,
            &[frame.state.into()],
            "submission.waker",
        )?;
        let quota_status = frame.storage(
            self.ctx,
            self.ctx.i32_type().into(),
            "submission.seal.status",
        )?;
        coro::emit_lifetime_start(self.ctx, self.llvm, &self.builder, quota_status)?;
        self.builder
            .build_store(quota_status, self.ctx.i32_type().const_zero())
            .llvm_ctx("initialize checked submission sealing")?;
        let new = get_or_declare_external_widened(
            self.llvm,
            if inline_wrapper.is_some() {
                "hew_actor_submit_init_inline"
            } else {
                "hew_actor_submit_init_in_place"
            },
            ptr.fn_type(
                &[
                    ptr.into(),
                    word.into(),
                    self.ctx.i32_type().into(),
                    ptr.into(),
                    word.into(),
                    ptr.into(),
                    ptr.into(),
                    self.ctx.i64_type().into(),
                    self.ctx.i8_type().into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                    self.ctx.bool_type().into(),
                    ptr.into(),
                    ptr.into(),
                ],
                false,
            ),
            &[(8, Widen::Zero)],
        )?;
        use hew_runtime::envelope::RequestKind;
        use hew_types::actor_delivery::SendPolicy;
        let kind = match policy {
            SendPolicy::Wait => RequestKind::SendWait,
            SendPolicy::Reject => RequestKind::SendReject,
            SendPolicy::DropNewest => RequestKind::SendDropNewest,
        };
        // The returned message owns its encoded context. Borrow it only while
        // sealing the next attempt, before admission can park the caller.
        let slot = self
            .value_emitter()
            .entry_scratch(snapshot.get_type().into(), "submission.snapshot")?;
        self.builder
            .build_store(slot, snapshot)
            .llvm_ctx("lend metadata to admission")?;
        let recover = get_or_declare_external(
            self.llvm,
            "hew_meta_recover",
            self.ctx.i32_type().fn_type(&[ptr.into(); 2], false),
        )?;
        let recovered = self
            .runtime_call_value(
                recover,
                &[frame.state.into(), slot.into()],
                "metadata.recovered",
            )?
            .into_int_value();
        let stamp = self.sender_stamp()?;
        let mut args = CallArgs::new();
        args.push(call_slot);
        args.append(request);
        args.push(waker);
        args.push(self.request_deadline()?);
        let immediate = admission == hew_types::actor_delivery::Admission::Immediate;
        args.push(
            self.ctx
                .i8_type()
                .const_int(u64::from(kind.submission_tag(immediate)), false),
        );
        args.push(payload_release);
        args.lend(stamp);
        args.push(dispatch);
        args.push(
            self.ctx
                .bool_type()
                .const_int(u64::from(owns_target), false),
        );
        args.push(payload_layout);
        args.lend(quota_status);
        let operation = args
            .value(&self.builder, new, "submission.operation")?
            .into_pointer_value();
        let leave = self.ctx.append_basic_block(self.value, "metadata.restore");
        let ready = self.ctx.append_basic_block(self.value, "metadata.restored");
        let active = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                recovered,
                self.ctx.i32_type().const_zero(),
                "metadata.recovery",
            )
            .llvm_ctx("test recovered context")?;
        self.builder
            .build_conditional_branch(active, leave, ready)
            .llvm_ctx("restore surrounding context")?;
        self.builder.position_at_end(leave);
        self.emit_op(&PhysicalOp::MetadataScope { enter: false })?;
        self.builder
            .build_unconditional_branch(ready)
            .llvm_ctx("finish metadata recovery")?;
        self.builder.position_at_end(ready);
        coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, stamp)?;
        if let Some(wrapper) = inline_wrapper {
            coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, wrapper)?;
        }
        let status = self
            .builder
            .build_load(self.ctx.i32_type(), quota_status, "submission.seal.status")
            .llvm_ctx("read checked submission ownership")?
            .into_int_value();
        coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, quota_status)?;
        let accepted = self
            .ctx
            .append_basic_block(self.value, "submission.quota.accepted");
        let quota_refused = self
            .ctx
            .append_basic_block(self.value, "submission.quota.refused");
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "submission.quota.ok",
            )
            .llvm_ctx("check submission payload reservation")?;
        self.builder
            .build_conditional_branch(ok, accepted, quota_refused)
            .llvm_ctx("preserve message fields before quota acquisition")?;
        self.builder.position_at_end(quota_refused);
        if inline_wrapper.is_none() {
            let free = external_drop(self.ctx, self.llvm, "hew_actor_payload_free")?;
            self.builder
                .build_call(free, &[request.values()[2]], "")
                .llvm_ctx("free unadopted shallow submission wrapper")?;
        }
        self.initialize_active_fault(hew_runtime::internal::types::HEW_TRAP_HEAP_EXCEEDED)?;
        self.discard_pending_message(source)?;
        if let Some(unwind) = unwind {
            self.emit_edge(unwind)?;
        } else {
            self.emit_propagate_fault()?;
        }
        self.builder.position_at_end(accepted);
        let missing = self
            .builder
            .build_is_null(operation, "submission.not_sealed")
            .llvm_ctx("check message sealing")?;
        let unavailable = self
            .ctx
            .append_basic_block(self.value, "submission.unavailable");
        let owned = self.ctx.append_basic_block(self.value, "submission.owned");
        let done = self.ctx.append_basic_block(self.value, "submission.ready");
        self.builder
            .build_conditional_branch(missing, unavailable, owned)
            .llvm_ctx("transfer only sealed message fields")?;
        self.builder.position_at_end(unavailable);
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("return the unsealed message")?;
        self.builder.position_at_end(owned);
        self.clear_owned(source)?;
        // Immediate admission has already transferred the message or retained
        // an unpublished request. No wait edge or parking continuation exists.
        if !immediate {
            self.wait_for_submission(frame, operation, snapshot, unwind)?;
        }
        let refused = self
            .value_emitter()
            .entry_scratch(self.ctx.bool_type().into(), "submission.refused")?;
        let discarded = self
            .value_emitter()
            .entry_scratch(self.ctx.bool_type().into(), "submission.discarded")?;
        let take = get_or_declare_external(
            self.llvm,
            "hew_actor_submit_take",
            self.ctx.i32_type().fn_type(&[ptr.into(); 3], false),
        )?;
        let mut arguments = CallArgs::new();
        arguments.push(operation);
        arguments.lend(refused);
        arguments.lend(discarded);
        let status = arguments
            .value(&self.builder, take, "submission.status")?
            .into_int_value();
        let refused = self
            .builder
            .build_load(self.ctx.bool_type(), refused, "submission.was_refused")
            .llvm_ctx("read refusal evidence")?
            .into_int_value();
        let discarded = self
            .builder
            .build_load(self.ctx.bool_type(), discarded, "submission.was_discarded")
            .llvm_ctx("read discard outcome")?
            .into_int_value();
        if immediate && policy == SendPolicy::Reject {
            // Taking a rejection returned its fields. An accepted or discarded
            // message belongs to the receiver, leaving no caller cleanup to poll.
            self.free_handle("hew_actor_call_free", operation)?;
        } else {
            self.release_handle(release::Handle::ActorCall, operation)?;
        }
        let taken = self.builder.get_insert_block().unwrap();
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish owned admission")?;
        self.builder.position_at_end(done);
        let result = self
            .builder
            .build_phi(self.ctx.i32_type(), "submission.result")
            .llvm_ctx("join submission status")?;
        result.add_incoming(&[
            (
                &self.ctx.i32_type().const_int(
                    hew_runtime::internal::types::AskError::SendFailed as u64,
                    false,
                ),
                unavailable,
            ),
            (&status, taken),
        ]);
        let refusal = self
            .builder
            .build_phi(self.ctx.bool_type(), "submission.refusal")
            .llvm_ctx("join submission refusal")?;
        refusal.add_incoming(&[
            (&self.ctx.bool_type().const_int(1, false), unavailable),
            (&refused, taken),
        ]);
        let dropped = self
            .builder
            .build_phi(self.ctx.bool_type(), "submission.discarded")
            .llvm_ctx("join submission discard")?;
        dropped.add_incoming(&[
            (&self.ctx.bool_type().const_zero(), unavailable),
            (&discarded, taken),
        ]);
        Ok((
            result.as_basic_value().into_int_value(),
            refusal.as_basic_value().into_int_value(),
            dropped.as_basic_value().into_int_value(),
        ))
    }

    fn wait_for_submission(
        &self,
        frame: &coro::Frame<'ctx>,
        operation: PointerValue<'ctx>,
        snapshot: inkwell::values::StructValue<'ctx>,
        unwind: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let edge = self.new_actor_wait_edge_for_call(operation, 1)?;
        let cycle = self.ctx.append_basic_block(self.value, "submission.cycle");
        let poll = self.ctx.append_basic_block(self.value, "submission.poll");
        let inspect = self
            .ctx
            .append_basic_block(self.value, "submission.inspect");
        let pending = self
            .ctx
            .append_basic_block(self.value, "submission.pending");
        let complete = self
            .ctx
            .append_basic_block(self.value, "submission.complete");
        let cancelled = self
            .ctx
            .append_basic_block(self.value, "submission.cancelled");
        let destroyed = self
            .ctx
            .append_basic_block(self.value, "submission.invalid");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll owned admission")?;
        self.builder.position_at_end(poll);
        self.prepare_actor_wait_edge(edge)?;
        let cancellation = self.state_value("hew_coro_state_is_cancelled", frame.state)?;
        let cancelled_now = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancellation,
                self.ctx.i32_type().const_zero(),
                "submission.cancel.requested",
            )
            .llvm_ctx("inspect cancellation")?;
        self.builder
            .build_conditional_branch(cancelled_now, cancelled, inspect)
            .llvm_ctx("route cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_actor_call_poll", operation)?;
        let waiting = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_int(
                    (hew_cabi::poll::HewActorCallPollStatus::Pending as i32) as u64,
                    true,
                ),
                "submission.waiting",
            )
            .llvm_ctx("inspect admission readiness")?;
        let ready = self
            .ctx
            .append_basic_block(self.value, "submission.ready_status");
        self.builder
            .build_conditional_branch(waiting, pending, ready)
            .llvm_ctx("route admission readiness")?;
        self.builder.position_at_end(ready);
        self.route_call_expiry(status, frame.state, cancelled, complete)?;
        self.builder.position_at_end(pending);
        self.check_actor_wait_cycle(edge, cycle)?;
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
            destroyed,
        )?;
        self.builder.position_at_end(destroyed);
        self.reject_invalid_task_state()?;
        let mut join = self.exit_join("submission.release");
        self.builder.position_at_end(cancelled);
        self.initialize_cancellation_fault()?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        self.builder.position_at_end(cycle);
        self.initialize_actor_cycle_fault(edge)?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        self.enter_join(&join)?;
        self.free_handle("hew_actor_wait_edge_free", edge)?;
        self.drop_submission_snapshot(snapshot)?;
        self.release_handle(release::Handle::ActorCall, operation)?;
        if let Some(unwind) = unwind {
            self.emit_edge(unwind)?;
        } else {
            self.emit_propagate_fault()?;
        }
        self.builder.position_at_end(complete);
        self.free_handle("hew_actor_wait_edge_free", edge)
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "waiting send carries optional inline wrapper plus protocol metadata"
    )]
    pub(super) fn emit_actor_send_wait(
        &self,
        request: &CallArgs<'ctx>,
        inline_wrapper: Option<PointerValue<'ctx>>,
        release: PointerValue<'ctx>,
        payload_layout: PointerValue<'ctx>,
        source: StorageId,
        unwind: Option<&PhysicalEdge>,
        obligated: bool,
    ) -> CodegenResult<IntValue<'ctx>> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("waiting submission needs a resumable invocation".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let wake = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let waker = call_value(&self.builder, wake, &[frame.state.into()], "send.waker")?;
        let new = get_or_declare_external(
            self.llvm,
            if inline_wrapper.is_some() {
                "hew_actor_send_wait_new_inline"
            } else {
                "hew_actor_send_wait_new"
            },
            ptr.fn_type(
                &[
                    size_ty.into(),
                    self.ctx.i32_type().into(),
                    ptr.into(),
                    size_ty.into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                    self.ctx.i32_type().into(),
                    ptr.into(),
                    ptr.into(),
                ],
                false,
            ),
        )?;
        let edge = self.new_actor_wait_edge(request.values()[0], 1)?;
        let cycle = self.ctx.append_basic_block(self.value, "send.cycle.fault");
        let stamp = self.sender_stamp()?;
        let mut args = request.clone();
        args.push(waker);
        args.push(release);
        args.push(self.ctx.i32_type().const_int(u64::from(obligated), false));
        args.lend(stamp);
        args.push(payload_layout);
        let wait = args
            .value(&self.builder, new, "send.wait")?
            .into_pointer_value();
        coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, stamp)?;
        if let Some(wrapper) = inline_wrapper {
            coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, wrapper)?;
        }
        let poll = self.ctx.append_basic_block(self.value, "send.poll");
        let inspect = self.ctx.append_basic_block(self.value, "send.inspect");
        let pending = self.ctx.append_basic_block(self.value, "send.pending");
        let complete = self.ctx.append_basic_block(self.value, "send.complete");
        let cancelled = self.ctx.append_basic_block(self.value, "send.cancelled");
        let destroyed = self
            .ctx
            .append_basic_block(self.value, "send.invalid.destroy");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll waiting send")?;
        self.builder.position_at_end(poll);
        self.prepare_actor_wait_edge(edge)?;
        let cancellation = self.state_value("hew_coro_state_is_cancelled", frame.state)?;
        let cancelled_now = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancellation,
                self.ctx.i32_type().const_zero(),
                "send.cancel.requested",
            )
            .llvm_ctx("inspect sender cancellation")?;
        self.builder
            .build_conditional_branch(cancelled_now, cancelled, inspect)
            .llvm_ctx("select sender cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_actor_send_wait_poll", wait)?;
        let waiting = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                super::actor::submit_status(self.ctx, HewSubmitStatus::Pending),
                "send.waiting",
            )
            .llvm_ctx("inspect capacity readiness")?;
        self.builder
            .build_conditional_branch(waiting, pending, complete)
            .llvm_ctx("select capacity readiness")?;
        self.builder.position_at_end(pending);
        self.check_actor_wait_cycle(edge, cycle)?;
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
            destroyed,
        )?;
        self.builder.position_at_end(destroyed);
        self.reject_invalid_task_state()?;
        // Both failing exits record their fault and share one release.
        let mut join = self.exit_join("send.release");
        self.builder.position_at_end(cancelled);
        self.initialize_cancellation_fault()?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        self.builder.position_at_end(cycle);
        self.initialize_actor_cycle_fault(edge)?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        self.enter_join(&join)?;
        self.free_handle("hew_actor_wait_edge_free", edge)?;
        self.free_handle("hew_actor_send_wait_free", wait)?;
        self.discard_pending_message(source)?;
        if let Some(unwind) = unwind {
            self.emit_edge(unwind)?;
        } else {
            self.emit_propagate_fault()?;
        }
        self.builder.position_at_end(complete);
        self.free_handle("hew_actor_send_wait_free", wait)?;
        self.free_handle("hew_actor_wait_edge_free", edge)?;
        Ok(status)
    }
}
