//! Execute explicit physical suspension and invoke resumable private callables.

use super::*;

pub(super) fn call_value<'ctx>(
    builder: &Builder<'ctx>,
    function: FunctionValue<'ctx>,
    args: &[BasicMetadataValueEnum<'ctx>],
    name: &str,
) -> CodegenResult<BasicValueEnum<'ctx>> {
    c_abi::emit_call(builder, function, args, name)?
        .try_as_basic_value()
        .basic()
        .ok_or_else(|| CodegenError::FailClosed("coroutine runtime returned no value".into()))
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    /// One root/task-thread driver also serves a synchronous hosting boundary.
    /// Parameters are packed only by this adapter, while the body keeps its
    /// exact physical parameter carriers.
    pub(super) fn emit_sync_wrapper(&self, callable: &PhysicalCallable) -> CodegenResult<()> {
        let wrapper = self.functions[&callable.id];
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(wrapper, "invoke"));
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let params: Vec<_> = wrapper
            .get_params()
            .into_iter()
            .take(callable.params.len())
            .collect();
        let environment = if params.is_empty() {
            pointer.const_null()
        } else {
            let types: Vec<_> = params.iter().map(|param| param.get_type()).collect();
            let ty = self.ctx.struct_type(&types, false);
            let env = builder
                .build_alloca(ty, "invoke.arguments")
                .llvm_ctx("allocate invocation arguments")?;
            for (index, param) in params.iter().enumerate() {
                let slot = builder
                    .build_struct_gep(ty, env, index as u32, "invoke.argument")
                    .llvm_ctx("address invocation argument")?;
                builder
                    .build_store(slot, *param)
                    .llvm_ctx("pack invocation argument")?;
            }
            env
        };
        let index = callable.params.len() as u32;
        let result = if callable.has_return_slot() {
            wrapper.get_nth_param(index).unwrap().into_pointer_value()
        } else {
            pointer.const_null()
        };
        let fault = wrapper
            .get_nth_param(index + u32::from(callable.has_return_slot()))
            .unwrap()
            .into_pointer_value();
        let status = self.emit_root_invocation(&builder, callable, environment, result, fault)?;
        builder
            .build_return(Some(&status))
            .llvm_ctx("return hosted invocation status")?;
        Ok(())
    }

    /// Shared entry hook: the process adapter owns scheduler lifecycle around
    /// this call. A parameterless process root passes a null environment.
    pub(super) fn emit_root_invocation(
        &self,
        builder: &Builder<'ctx>,
        callable: &PhysicalCallable,
        environment: PointerValue<'ctx>,
        result: PointerValue<'ctx>,
        fault: PointerValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let start = self.emit_root_start(callable)?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let run = get_or_declare_external(
            &self.llvm,
            "hew_coro_run_root",
            self.ctx.i32_type().fn_type(&[pointer.into(); 4], false),
        )?;
        Ok(call_value(
            builder,
            run,
            &[
                start.as_global_value().as_pointer_value().into(),
                environment.into(),
                result.into(),
                fault.into(),
            ],
            "root.status",
        )?
        .into_int_value())
    }

    pub(super) fn emit_root_start(
        &self,
        callable: &PhysicalCallable,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        let symbol = format!("{}$root_start", emitted_symbol(self.module, callable));
        if let Some(function) = self.llvm.get_function(&symbol) {
            return Ok(function);
        }
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let start = self.llvm.add_function(
            &symbol,
            pointer.fn_type(&[pointer.into(); 4], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(start, "start"));
        let environment = start.get_nth_param(0).unwrap().into_pointer_value();
        let result = start.get_nth_param(1).unwrap();
        let fault = start.get_nth_param(2).unwrap();
        let state = start.get_nth_param(3).unwrap();
        let fields = callable
            .params
            .iter()
            .map(|param| match param.carrier {
                ParamCarrier::Direct => llvm_type(self.ctx, &self.layout(&param.ty)?.repr),
                ParamCarrier::Indirect => Ok(pointer.into()),
            })
            .collect::<CodegenResult<Vec<_>>>()?;
        let environment_ty = self.ctx.struct_type(&fields, false);
        let mut args = Vec::new();
        for (index, ty) in fields.iter().enumerate() {
            let slot = builder
                .build_struct_gep(environment_ty, environment, index as u32, "argument")
                .llvm_ctx("address root argument")?;
            args.push(
                builder
                    .build_load(*ty, slot, "argument.value")
                    .llvm_ctx("load root argument")?
                    .into(),
            );
        }
        if callable.has_return_slot() {
            args.push(result.into());
        }
        args.push(fault.into());
        if callable.is_resumable {
            args.push(state.into());
            let frame = call_value(&builder, self.ramps[&callable.id], &args, "root.frame")?;
            builder
                .build_return(Some(&frame))
                .llvm_ctx("return root continuation")?;
        } else {
            let status = call_value(&builder, self.functions[&callable.id], &args, "root.status")?;
            let finish = get_or_declare_external(
                &self.llvm,
                "hew_coro_state_finish",
                self.ctx
                    .i32_type()
                    .fn_type(&[pointer.into(), self.ctx.i32_type().into()], false),
            )?;
            builder
                .build_call(finish, &[state.into(), status.into()], "")
                .llvm_ctx("publish synchronous root outcome")?;
            builder
                .build_return(Some(&pointer.const_null()))
                .llvm_ctx("finish synchronous root")?;
        }
        Ok(start)
    }
}

/// How a suspending operation leaves its shared release block.
pub(super) const EXIT_NORMAL: u64 = 0;
pub(super) const EXIT_CANCEL: u64 = 1;
pub(super) const EXIT_UNWIND: u64 = 2;

/// Where a suspension waits: in its resumable frame, or on the turn's
/// stack with a wait state of its own.
#[derive(Clone, Copy)]
pub(super) enum Wait<'a, 'ctx> {
    Frame(&'a coro::Frame<'ctx>),
    Stack(PointerValue<'ctx>),
}

impl<'ctx> Wait<'_, 'ctx> {
    /// The state the suspension polls its operation and cancellation with.
    pub(super) fn state(self) -> PointerValue<'ctx> {
        match self {
            Self::Frame(frame) => frame.state,
            Self::Stack(state) => state,
        }
    }

    /// Free a stack wait's state once its operation is freed.
    pub(super) fn end(self, emitter: &FunctionEmitter<'_, 'ctx>) -> CodegenResult<()> {
        if let Self::Stack(state) = self {
            emitter.free_handle("hew_stackful_wait_end", state)?;
        }
        Ok(())
    }
}

/// The exits of one suspending operation converging on a single release: each
/// exit records its fault, leaves with a code, and the release block frees the
/// operation once before the code selects the outgoing MIR edge.
pub(super) struct ExitJoin<'ctx> {
    block: BasicBlock<'ctx>,
    exits: Vec<(IntValue<'ctx>, BasicBlock<'ctx>)>,
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn exit_join(&self, name: &str) -> ExitJoin<'ctx> {
        ExitJoin {
            block: self.ctx.append_basic_block(self.value, name),
            exits: Vec::new(),
        }
    }

    /// Branch from the current block into the join, tagged with `code`.
    pub(super) fn leave(&self, join: &mut ExitJoin<'ctx>, code: u64) -> CodegenResult<()> {
        let from = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::FailClosed("operation exit lacks its block".into()))?;
        self.builder
            .build_unconditional_branch(join.block)
            .llvm_ctx("converge operation exits")?;
        join.exits
            .push((self.ctx.i32_type().const_int(code, false), from));
        Ok(())
    }

    /// Position in the join and return the code of the exit that reached it.
    pub(super) fn enter_join(&self, join: &ExitJoin<'ctx>) -> CodegenResult<IntValue<'ctx>> {
        self.builder.position_at_end(join.block);
        if let Some((code, _)) = join.exits.first() {
            if join.exits.iter().all(|(other, _)| other == code) {
                return Ok(*code);
            }
        }
        let selected = self
            .builder
            .build_phi(self.ctx.i32_type(), "operation.exit")
            .llvm_ctx("select operation exit")?;
        for (code, from) in &join.exits {
            selected.add_incoming(&[(code, *from)]);
        }
        let selected = selected.as_basic_value().into_int_value();
        Ok(selected)
    }

    /// Dispatch on `selected` into one block per `(code, name)` arm; every
    /// other code reaches `fallback`. Each block is left empty and positioned
    /// by the caller.
    pub(super) fn dispatch_exits<const N: usize>(
        &self,
        selected: IntValue<'ctx>,
        arms: [(u64, &str); N],
        fallback: &str,
    ) -> CodegenResult<([BasicBlock<'ctx>; N], BasicBlock<'ctx>)> {
        let blocks = arms.map(|(_, name)| self.ctx.append_basic_block(self.value, name));
        let fallback = self.ctx.append_basic_block(self.value, fallback);
        let cases: Vec<_> = arms
            .iter()
            .zip(&blocks)
            .map(|((code, _), block)| (self.ctx.i32_type().const_int(*code, false), *block))
            .collect();
        self.builder
            .build_switch(selected, fallback, &cases)
            .llvm_ctx("dispatch operation exit")?;
        Ok((blocks, fallback))
    }
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn is_actor_construction(&self) -> bool {
        matches!(
            self.module.callables[self.function.callable.0 as usize].instance,
            hew_mir::physical::CallableInstance::ActorConstruction { .. }
        )
    }

    /// Drain any `Rc` survivors left in an `ActorConstruction` frame before the
    /// caller snapshots `active_fault` / `active_status` for publication.
    pub(super) fn drain_construction_rc_survivors(&self) -> CodegenResult<()> {
        let Some(frame) = &self.frame else {
            return Ok(());
        };
        if !self.is_actor_construction() {
            return Ok(());
        }
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let sweep = get_or_declare_external(
            self.llvm,
            "hew_coro_state_rc_sweep",
            pointer.fn_type(&[pointer.into()], false),
        )?;
        let again = self
            .ctx
            .append_basic_block(self.value, "construction.rc.sweep");
        let release = self
            .ctx
            .append_basic_block(self.value, "construction.rc.release");
        let done = self
            .ctx
            .append_basic_block(self.value, "construction.rc.done");
        self.builder
            .build_unconditional_branch(again)
            .llvm_ctx("finish constructor ownership")?;
        self.builder.position_at_end(again);
        let cursor = call_value(
            &self.builder,
            sweep,
            &[frame.state.into()],
            "construction.rc.cursor",
        )?
        .into_pointer_value();
        let present = self
            .builder
            .build_is_not_null(cursor, "construction.rc.present")
            .llvm_ctx("test constructor survivors")?;
        self.builder
            .build_conditional_branch(present, release, done)
            .llvm_ctx("drain constructor survivors")?;
        self.builder.position_at_end(release);
        super::release::drain(&self.value_emitter(), Some(frame), cursor)?;
        self.builder
            .build_unconditional_branch(again)
            .llvm_ctx("drain next constructor wave")?;
        self.builder.position_at_end(done);
        Ok(())
    }

    pub(super) fn emit_finish(&self, status: IntValue<'ctx>) -> CodegenResult<()> {
        if let Some(frame) = &self.frame {
            coro::publish_outcome(
                self.ctx,
                self.llvm,
                &self.builder,
                frame.completion_state,
                status,
            )?;
            self.builder
                .build_unconditional_branch(frame.finish)
                .llvm_ctx("finish checked coroutine")?;
        } else {
            self.builder
                .build_return(Some(&status))
                .llvm_ctx("return checked status")?;
        }
        Ok(())
    }

    pub(super) fn state_value(
        &self,
        name: &str,
        state: PointerValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let function = get_or_declare_external(
            self.llvm,
            name,
            self.ctx.i32_type().fn_type(&[pointer.into()], false),
        )?;
        Ok(call_value(&self.builder, function, &[state.into()], "state.status")?.into_int_value())
    }

    pub(super) fn free_handle(&self, name: &str, handle: PointerValue<'ctx>) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let free = get_or_declare_external(
            self.llvm,
            name,
            self.ctx.void_type().fn_type(&[pointer.into()], false),
        )?;
        self.builder
            .build_call(free, &[handle.into()], "")
            .llvm_ctx("release coroutine operation")?;
        Ok(())
    }

    pub(super) fn emit_safepoint(
        &self,
        normal: &PhysicalEdge,
        cancel: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let Some(frame) = self.frame.as_ref() else {
            return self.emit_stackful_poll(normal, cancel);
        };
        let continuing = self
            .ctx
            .append_basic_block(self.value, "safepoint.continue");
        let countdown = self
            .ctx
            .append_basic_block(self.value, "safepoint.countdown");
        let slow = self.ctx.append_basic_block(self.value, "safepoint.poll");
        let enabled = self
            .builder
            .build_is_not_null(frame.budget, "safepoint.enabled")
            .llvm_ctx("test safepoint suppression")?;
        self.builder
            .build_conditional_branch(enabled, countdown, continuing)
            .llvm_ctx("enter safepoint countdown")?;
        self.builder.position_at_end(countdown);
        let remaining = self
            .builder
            .build_load(self.ctx.i32_type(), frame.budget, "safepoint.remaining")
            .llvm_ctx("read invocation countdown")?
            .into_int_value();
        let remaining = self
            .builder
            .build_int_sub(
                remaining,
                self.ctx.i32_type().const_int(1, false),
                "safepoint.next",
            )
            .llvm_ctx("decrement invocation countdown")?;
        self.builder
            .build_store(frame.budget, remaining)
            .llvm_ctx("save invocation countdown")?;
        let exhausted = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                remaining,
                self.ctx.i32_type().const_zero(),
                "safepoint.exhausted",
            )
            .llvm_ctx("test invocation countdown")?;
        let cold = self.ctx.metadata_node(&[
            self.ctx.metadata_string("branch_weights").into(),
            self.ctx.i32_type().const_int(1, false).into(),
            self.ctx
                .i32_type()
                .const_int(
                    u64::from(hew_mir::SAFEPOINT_BUDGET.saturating_sub(1)),
                    false,
                )
                .into(),
        ]);
        let branch = self
            .builder
            .build_conditional_branch(exhausted, slow, continuing)
            .llvm_ctx("select safepoint slow path")?;
        branch
            .set_metadata(cold, self.ctx.get_kind_id("prof"))
            .map_err(|error| CodegenError::FailClosed(error.to_string()))?;
        self.builder.position_at_end(slow);
        self.emit_safepoint_poll(continuing, cancel)?;
        self.builder.position_at_end(continuing);
        self.emit_edge(normal)
    }

    /// A poll in an ordinary function. It spends the thread's countdown, and
    /// when that runs out asks the runtime, which may park the turn's stack
    /// while other work runs and answers with a cancellation fault code, or
    /// zero to continue.
    fn emit_stackful_poll(
        &self,
        normal: &PhysicalEdge,
        cancel: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let slots =
            coro::PollSlots::of(self.ctx, self.target_data, self.llvm)?.ok_or_else(|| {
                CodegenError::FailClosed(
                    "a poll outside a resumable body needs a target that parks turns".into(),
                )
            })?;
        let i32t = self.ctx.i32_type();
        let continuing = self.ctx.append_basic_block(self.value, "poll.continue");
        let slow = self.ctx.append_basic_block(self.value, "poll.slow");
        let slot = slots.field(&self.builder, coro::POLL_BUDGET)?;
        let remaining = self
            .builder
            .build_load(i32t, slot, "poll.remaining")
            .llvm_ctx("read poll countdown")?
            .into_int_value();
        let remaining = self
            .builder
            .build_int_sub(remaining, i32t.const_int(1, false), "poll.next")
            .llvm_ctx("decrement poll countdown")?;
        self.builder
            .build_store(slot, remaining)
            .llvm_ctx("save poll countdown")?;
        let exhausted = self
            .builder
            .build_int_compare(
                IntPredicate::SLE,
                remaining,
                i32t.const_zero(),
                "poll.exhausted",
            )
            .llvm_ctx("test poll countdown")?;
        let cold = self.ctx.metadata_node(&[
            self.ctx.metadata_string("branch_weights").into(),
            i32t.const_int(1, false).into(),
            i32t.const_int(
                u64::from(hew_mir::SAFEPOINT_BUDGET.saturating_sub(1)),
                false,
            )
            .into(),
        ]);
        self.builder
            .build_conditional_branch(exhausted, slow, continuing)
            .llvm_ctx("select poll slow path")?
            .set_metadata(cold, self.ctx.get_kind_id("prof"))
            .map_err(|error| CodegenError::FailClosed(error.to_string()))?;
        self.builder.position_at_end(slow);
        let poll = get_or_declare_external(
            self.llvm,
            "hew_stackful_poll",
            i32t.fn_type(&[i32t.into()], false),
        )?;
        let code = call_value(
            &self.builder,
            poll,
            &[i32t
                .const_int(u64::from(hew_mir::SAFEPOINT_BUDGET), false)
                .into()],
            "poll.code",
        )?
        .into_int_value();
        // The runtime refills the thread's countdown; a JIT oracle's slots
        // are its own, so the poll refills the slot it spent as well.
        let refilled = slots.field(&self.builder, coro::POLL_BUDGET)?;
        self.builder
            .build_store(
                refilled,
                i32t.const_int(u64::from(hew_mir::SAFEPOINT_BUDGET), false),
            )
            .llvm_ctx("refill poll countdown")?;
        match cancel {
            Some(cancel) => {
                let cancelled_block = self.ctx.append_basic_block(self.value, "poll.cancel");
                let cancelled = self
                    .builder
                    .build_int_compare(IntPredicate::NE, code, i32t.const_zero(), "poll.cancelled")
                    .llvm_ctx("test poll cancellation")?;
                self.builder
                    .build_conditional_branch(cancelled, cancelled_block, continuing)
                    .llvm_ctx("select poll outcome")?;
                self.builder.position_at_end(cancelled_block);
                let enclosing = self.ctx.ptr_type(AddressSpace::default()).const_null();
                self.initialize_cancellation_value(enclosing, code)?;
                self.emit_edge(cancel)?;
            }
            // An authored close runs to completion.
            None => {
                self.builder
                    .build_unconditional_branch(continuing)
                    .llvm_ctx("continue after poll")?;
            }
        }
        self.builder.position_at_end(continuing);
        self.emit_edge(normal)
    }

    /// Poll after a physical chunk has already consumed the final budget tick.
    pub(super) fn emit_safepoint_poll(
        &self,
        continuing: inkwell::basic_block::BasicBlock<'ctx>,
        cancel: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("safepoint requires a resumable body".into())
        })?;
        let poll = get_or_declare_external(
            self.llvm,
            "hew_coro_safepoint",
            self.ctx.i32_type().fn_type(
                &[
                    self.ctx.ptr_type(AddressSpace::default()).into(),
                    self.ctx.i32_type().into(),
                ],
                false,
            ),
        )?;
        let status = call_value(
            &self.builder,
            poll,
            &[
                frame.state.into(),
                self.ctx
                    .i32_type()
                    .const_int(u64::from(hew_mir::SAFEPOINT_BUDGET), false)
                    .into(),
            ],
            "safepoint.status",
        )?
        .into_int_value();
        let yielding = self.ctx.append_basic_block(self.value, "safepoint.yield");
        let resumed = self.ctx.append_basic_block(self.value, "safepoint.resume");
        let cancelled = cancel.map_or(frame.invalid_destroy, |_| {
            self.ctx.append_basic_block(self.value, "safepoint.cancel")
        });
        self.builder
            .build_switch(
                status,
                continuing,
                &[
                    (
                        self.ctx
                            .i32_type()
                            .const_int(hew_cabi::poll::HewCoroSafepointStatus::Yield as u64, false),
                        yielding,
                    ),
                    (
                        self.ctx.i32_type().const_int(
                            hew_cabi::poll::HewCoroSafepointStatus::Cancelled as u64,
                            false,
                        ),
                        cancelled,
                    ),
                ],
            )
            .llvm_ctx("select safepoint outcome")?;
        self.builder.position_at_end(yielding);
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Unchanged,
            resumed,
            cancelled,
        )?;
        self.builder.position_at_end(resumed);
        if let Some(cancel) = cancel {
            let cancellation = self.state_value("hew_coro_state_is_cancelled", frame.state)?;
            let cancellation = self
                .builder
                .build_int_compare(
                    IntPredicate::NE,
                    cancellation,
                    self.ctx.i32_type().const_zero(),
                    "safepoint.cancelled",
                )
                .llvm_ctx("test resumed safepoint cancellation")?;
            self.builder
                .build_conditional_branch(cancellation, cancelled, continuing)
                .llvm_ctx("select resumed safepoint outcome")?;
            self.builder.position_at_end(cancelled);
            self.initialize_cancellation_fault()?;
            self.emit_edge(cancel)?;
        } else {
            self.builder
                .build_unconditional_branch(continuing)
                .llvm_ctx("continue mandatory close after yielding")?;
        }
        Ok(())
    }

    pub(super) fn emit_sleep(
        &self,
        duration: StorageId,
        normal: &PhysicalEdge,
        cancel: &PhysicalEdge,
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        self.emit_timer_suspend("hew_coro_sleep_new", duration, normal, cancel, unwind)
    }

    /// A deadline suspension. The operand is a monotonic `instant`; the runtime
    /// constructor measures the remaining wait when it arms the timer, so this
    /// shares every block, poll and cleanup edge with an ordinary sleep.
    pub(super) fn emit_sleep_until(
        &self,
        deadline: StorageId,
        normal: &PhysicalEdge,
        cancel: &PhysicalEdge,
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        self.emit_timer_suspend("hew_coro_sleep_until_new", deadline, normal, cancel, unwind)
    }

    fn emit_timer_suspend(
        &self,
        start_symbol: &str,
        operand: StorageId,
        normal: &PhysicalEdge,
        cancel: &PhysicalEdge,
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        // A resumable body suspends its frame; an ordinary function parks
        // the turn's stack on a wait state of its own.
        let wait = self.begin_wait()?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let waker_fn = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            pointer.fn_type(&[pointer.into()], false),
        )?;
        let waker = call_value(
            &self.builder,
            waker_fn,
            &[wait.state().into()],
            "sleep.waker",
        )?;
        let start = get_or_declare_external(
            self.llvm,
            start_symbol,
            pointer.fn_type(&[self.ctx.i64_type().into(), pointer.into()], false),
        )?;
        let duration = self.load(operand, "sleep.operand")?;
        let operation = call_value(
            &self.builder,
            start,
            &[duration.into(), waker.into()],
            "sleep.operation",
        )?
        .into_pointer_value();
        let poll = self.ctx.append_basic_block(self.value, "sleep.poll");
        let poll_status = self.ctx.append_basic_block(self.value, "sleep.poll.status");
        let waiting = self.ctx.append_basic_block(self.value, "sleep.pending");
        let cancelled = self.ctx.append_basic_block(self.value, "sleep.cancelled");
        let completed = self.ctx.append_basic_block(self.value, "sleep.completed");
        let failed = self.ctx.append_basic_block(self.value, "sleep.failed");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll sleep")?;
        self.builder.position_at_end(poll);
        let cancellation = self.state_value("hew_coro_state_is_cancelled", wait.state())?;
        let cancellation = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancellation,
                self.ctx.i32_type().const_zero(),
                "sleep.cancel.requested",
            )
            .llvm_ctx("test sleep cancellation")?;
        self.builder
            .build_conditional_branch(cancellation, cancelled, poll_status)
            .llvm_ctx("select sleep cancellation")?;
        self.builder.position_at_end(poll_status);
        let status = self.state_value("hew_coro_sleep_status", operation)?;
        self.builder
            .build_switch(
                status,
                failed,
                &[
                    (self.ctx.i32_type().const_zero(), waiting),
                    (self.ctx.i32_type().const_int(1, false), completed),
                ],
            )
            .llvm_ctx("select sleep outcome")?;
        self.builder.position_at_end(waiting);
        match wait {
            Wait::Frame(frame) => {
                let destroyed = self.ctx.append_basic_block(self.value, "sleep.destroyed");
                frame.suspend(
                    self.ctx,
                    &self.builder,
                    TurnWait::Sleep(operation),
                    poll,
                    destroyed,
                )?;
                self.builder.position_at_end(destroyed);
                self.builder
                    .build_unconditional_branch(cancelled)
                    .llvm_ctx("run sleep cancellation cleanup")?;
            }
            Wait::Stack(state) => {
                self.stack_wait(state, TurnWait::Sleep(operation), poll)?;
            }
        }
        let mut join = self.exit_join("sleep.release");
        self.builder.position_at_end(completed);
        self.leave(&mut join, EXIT_NORMAL)?;
        self.builder.position_at_end(cancelled);
        self.leave(&mut join, EXIT_CANCEL)?;
        self.builder.position_at_end(failed);
        self.leave(&mut join, EXIT_UNWIND)?;
        let selected = self.enter_join(&join)?;
        self.free_handle("hew_coro_sleep_free", operation)?;
        let ([normal_block, cancel_block], unwind_block) = self.dispatch_exits(
            selected,
            [(EXIT_NORMAL, "sleep.normal"), (EXIT_CANCEL, "sleep.cancel")],
            "sleep.unwind",
        )?;
        self.builder.position_at_end(normal_block);
        wait.end(self)?;
        self.emit_edge(normal)?;
        self.builder.position_at_end(cancel_block);
        match wait {
            Wait::Frame(_) => self.initialize_cancellation_fault()?,
            Wait::Stack(state) => {
                let code = self.state_value("hew_coro_state_cancel_code", state)?;
                self.initialize_cancellation_value(state, code)?;
                wait.end(self)?;
            }
        }
        self.emit_edge(cancel)?;
        self.builder.position_at_end(unwind_block);
        wait.end(self)?;
        self.initialize_active_fault(HEW_TRAP_USER_PANIC)?;
        self.emit_edge(unwind)?;
        self.stack_wait.set(None);
        Ok(())
    }

    /// Where the operation about to be emitted waits: in the resumable
    /// body's frame, or on the turn's stack with a new wait state, which
    /// operations emitted until [`Wait::end`] poll with.
    pub(super) fn begin_wait(&self) -> CodegenResult<Wait<'_, 'ctx>> {
        Ok(match &self.frame {
            Some(frame) => Wait::Frame(frame),
            None => {
                let state = self.begin_stack_wait()?;
                self.stack_wait.set(Some(state));
                Wait::Stack(state)
            }
        })
    }

    /// The invocation the operation being emitted polls and observes
    /// cancellation with: the resumable body's own, or in an ordinary
    /// function the state of the wait being emitted.
    pub(super) fn waiting_state(&self) -> CodegenResult<PointerValue<'ctx>> {
        match &self.frame {
            Some(frame) => Ok(frame.state),
            None => self.stack_wait.get().ok_or_else(|| {
                CodegenError::FailClosed("operation requires an invocation state".into())
            }),
        }
    }

    /// Storage that lives as long as the body: in a resumable body's frame,
    /// or in an ordinary function's entry block.
    pub(super) fn body_storage_aligned(
        &self,
        ty: inkwell::types::BasicTypeEnum<'ctx>,
        align: u32,
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        match &self.frame {
            Some(frame) => frame.storage_aligned(self.ctx, ty, align, name),
            None => coro::entry_storage_aligned(self.ctx, self.entry_block()?, ty, align, name),
        }
    }

    /// As [`Self::body_storage_aligned`], at the type's own alignment.
    pub(super) fn body_storage(
        &self,
        ty: inkwell::types::BasicTypeEnum<'ctx>,
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        match &self.frame {
            Some(frame) => frame.storage(self.ctx, ty, name),
            None => coro::entry_storage(self.ctx, self.entry_block()?, ty, name),
        }
    }

    fn entry_block(&self) -> CodegenResult<BasicBlock<'ctx>> {
        self.value
            .get_first_basic_block()
            .ok_or_else(|| CodegenError::FailClosed("body lacks its entry block".into()))
    }

    /// The actor call slot an ask runs its operation in. A resumable body's
    /// asks share one in its frame; an ordinary function's share one in its
    /// entry block, since one ask waits at a time.
    pub(super) fn ask_call_slot(&self) -> CodegenResult<PointerValue<'ctx>> {
        if let Some(frame) = &self.frame {
            return frame.shared_actor_call_storage(self.ctx);
        }
        if let Some(slot) = self.stack_call_slot.get() {
            return Ok(slot);
        }
        let words = u32::try_from(
            hew_runtime::actor_call_native::HEW_ACTOR_CALL_SLOT_BYTES / std::mem::size_of::<u64>(),
        )
        .expect("actor call slot words fit u32");
        let slot = coro::entry_storage_aligned(
            self.ctx,
            self.entry_block()?,
            self.ctx.i64_type().array_type(words).into(),
            hew_runtime::actor_call_native::HEW_ACTOR_CALL_SLOT_ALIGN,
            "actor.call.shared",
        )?;
        self.stack_call_slot.set(Some(slot));
        Ok(slot)
    }

    /// Wait for `wait`'s operation to make progress, then poll again at
    /// `resumed`: a resumable body suspends its frame, continuing at
    /// `destroyed` when the frame is destroyed instead; an ordinary function
    /// parks the turn's stack, and `destroyed` stays unreachable.
    pub(super) fn wait_here(
        &self,
        wait: Wait<'_, 'ctx>,
        recorded: TurnWait<'ctx>,
        resumed: BasicBlock<'ctx>,
        destroyed: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        match wait {
            Wait::Frame(frame) => {
                frame.suspend(self.ctx, &self.builder, recorded, resumed, destroyed)
            }
            Wait::Stack(state) => self.stack_wait(state, recorded, resumed),
        }
    }

    /// Make the state an ordinary function polls one operation with while
    /// its turn's stack waits on it.
    fn begin_stack_wait(&self) -> CodegenResult<PointerValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let begin = get_or_declare_external(
            self.llvm,
            "hew_stackful_wait_begin",
            pointer.fn_type(&[], false),
        )?;
        Ok(call_value(&self.builder, begin, &[], "wait.state")?.into_pointer_value())
    }

    /// Park the turn's stack until `state` is woken, recording what an actor
    /// turn parked here waits on for the program-end reports, then poll
    /// again at `resumed`.
    pub(super) fn stack_wait(
        &self,
        state: PointerValue<'ctx>,
        recorded: TurnWait<'ctx>,
        resumed: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        match recorded {
            TurnWait::Unchanged => {}
            TurnWait::Sleep(sleep) => {
                let sleeps = get_or_declare_external(
                    self.llvm,
                    "hew_turn_sleeps",
                    self.ctx.void_type().fn_type(&[pointer.into()], false),
                )?;
                self.builder
                    .build_call(sleeps, &[sleep.into()], "")
                    .llvm_ctx("record the sleep a turn waits on")?;
            }
            TurnWait::Named(named) => {
                let waits = get_or_declare_external(
                    self.llvm,
                    "hew_turn_waits",
                    self.ctx
                        .void_type()
                        .fn_type(&[self.ctx.i32_type().into()], false),
                )?;
                let named = self.ctx.i32_type().const_int(named as u64, false);
                self.builder
                    .build_call(waits, &[named.into()], "")
                    .llvm_ctx("record what a turn waits on")?;
            }
        }
        let park = get_or_declare_external(
            self.llvm,
            "hew_stackful_wait",
            self.ctx.void_type().fn_type(&[pointer.into()], false),
        )?;
        self.builder
            .build_call(park, &[state.into()], "")
            .llvm_ctx("park the turn until its wait is woken")?;
        self.builder
            .build_unconditional_branch(resumed)
            .llvm_ctx("poll again after the wait")?;
        Ok(())
    }

    pub(super) fn emit_resumable_call(
        &self,
        callee: CallableId,
        args: &[BasicMetadataValueEnum<'ctx>],
        moved: &[StorageId],
        place_frame: bool,
    ) -> CodegenResult<IntValue<'ctx>> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("resumable call requires a resumable caller".into())
        })?;
        let construction = matches!(
            self.module.callables[callee.0 as usize].instance,
            hew_mir::physical::CallableInstance::ActorConstruction { .. }
        );
        let child = if construction {
            frame.init_child_with(
                self.ctx,
                self.llvm,
                &self.builder,
                "hew_coro_state_init_construction",
            )?
        } else {
            frame.init_child(self.ctx, &self.builder)?
        };
        let mut args = args.to_vec();
        args.push(child.into());
        let ramp = c_abi::emit_call(
            &self.builder,
            self.ramps[&callee],
            &args,
            "call.child.frame",
        )?;
        // This direct call parks only together with its parent. Both completion
        // and cancellation destroy the child before the parent frame retires.
        if place_frame {
            ramp.add_attribute(
                inkwell::attributes::AttributeLoc::Function,
                self.ctx.create_enum_attribute(
                    inkwell::attributes::Attribute::get_named_enum_kind_id("coro_elide_safe"),
                    0,
                ),
            );
        }
        let child_frame = ramp
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("child ramp returned no frame".into()))?
            .into_pointer_value();
        for source in moved {
            self.clear_owned(*source)?;
        }
        let status = await_child(
            self.ctx,
            self.llvm,
            &self.builder,
            self.value,
            frame,
            child,
            child_frame,
        )?;
        if construction {
            // Releasing the child invocation restored the spawning delivery.
            let pointer = self.ctx.ptr_type(AddressSpace::default());
            let fault = self
                .builder
                .build_load(pointer, self.active_fault, "construction.fault")
                .llvm_ctx("load the construction result")?;
            let rethrow = get_or_declare_external(
                self.llvm,
                "hew_fault_rethrow_construction",
                self.ctx.void_type().fn_type(&[pointer.into()], false),
            )?;
            self.builder
                .build_call(rethrow, &[fault.into()], "")
                .llvm_ctx("re-raise a failed construction in its caller")?;
        }
        self.builder
            .build_store(self.active_status, status)
            .llvm_ctx("retain child status")?;
        Ok(status)
    }
}

/// Await a child frame while preserving the caller's own continuation.
/// Both private calls and erased callable adapters use this one frame protocol.
pub(super) fn await_child<'ctx>(
    ctx: &'ctx Context,
    llvm: &Module<'ctx>,
    builder: &Builder<'ctx>,
    function: FunctionValue<'ctx>,
    frame: &coro::Frame<'ctx>,
    child: PointerValue<'ctx>,
    child_frame: PointerValue<'ctx>,
) -> CodegenResult<IntValue<'ctx>> {
    let (state_slot, frame_slot) = frame.child_storage(ctx)?;
    builder
        .build_store(state_slot, child)
        .llvm_ctx("publish current child state")?;
    builder
        .build_store(frame_slot, child_frame)
        .llvm_ctx("publish current child frame")?;
    let pointer = ctx.ptr_type(AddressSpace::default());
    let state_value = |private: bool| -> CodegenResult<IntValue<'ctx>> {
        let state = builder
            .build_load(pointer, state_slot, "call.child.state")
            .llvm_ctx("restore current child state")?;
        coro::invocation_outcome(ctx, llvm, builder, state.into_pointer_value(), private)
    };
    let frame_operation = |intrinsic: &str| -> CodegenResult<()> {
        let handle = builder
            .build_load(pointer, frame_slot, "call.child.handle")
            .llvm_ctx("restore current child handle")?;
        coro::handle_operation(ctx, llvm, builder, handle.into_pointer_value(), intrinsic)
    };
    let poll = ctx.append_basic_block(function, "call.child.poll");
    let wait = ctx.append_basic_block(function, "call.child.wait");
    let resume = ctx.append_basic_block(function, "call.child.resume");
    let destroy = ctx.append_basic_block(function, "call.child.destroy");
    let done = ctx.append_basic_block(function, "call.child.done");
    let outcome = ctx.append_basic_block(function, "call.child.outcome");
    builder
        .build_unconditional_branch(poll)
        .llvm_ctx("poll child call")?;
    builder.position_at_end(poll);
    let status = state_value(false)?;
    let pending = builder
        .build_int_compare(
            IntPredicate::EQ,
            status,
            ctx.i32_type().const_zero(),
            "call.child.pending",
        )
        .llvm_ctx("test child call completion")?;
    builder
        .build_conditional_branch(pending, wait, done)
        .llvm_ctx("select child call completion")?;
    builder.position_at_end(wait);
    frame.suspend(ctx, builder, TurnWait::Unchanged, resume, destroy)?;
    builder.position_at_end(resume);
    frame_operation("llvm.coro.resume")?;
    builder
        .build_unconditional_branch(poll)
        .llvm_ctx("poll resumed child")?;
    builder.position_at_end(destroy);
    frame_operation("llvm.coro.destroy")?;
    builder
        .build_unconditional_branch(outcome)
        .llvm_ctx("finish cancelled child")?;
    builder.position_at_end(done);
    frame_operation("llvm.coro.destroy")?;
    builder
        .build_unconditional_branch(outcome)
        .llvm_ctx("finish completed child")?;
    builder.position_at_end(outcome);
    let status = state_value(true)?;
    let state = builder
        .build_load(pointer, state_slot, "call.child.handle")
        .llvm_ctx("restore current child handle")?;
    coro::release_invocation(ctx, llvm, builder, state.into_pointer_value())?;
    builder
        .build_store(state_slot, pointer.const_null())
        .llvm_ctx("clear completed child root")?;
    Ok(status)
}

pub(super) fn invoke_child<'ctx>(
    ctx: &'ctx Context,
    llvm: &Module<'ctx>,
    builder: &Builder<'ctx>,
    function: FunctionValue<'ctx>,
    frame: &coro::Frame<'ctx>,
    callee: FunctionValue<'ctx>,
    args: &[BasicMetadataValueEnum<'ctx>],
) -> CodegenResult<IntValue<'ctx>> {
    let child = frame.init_child(ctx, builder)?;
    let mut args = args.to_vec();
    args.push(child.into());
    let child_frame =
        call_value(builder, callee, &args, "structural.child.frame")?.into_pointer_value();
    await_child(ctx, llvm, builder, function, frame, child, child_frame)
}
