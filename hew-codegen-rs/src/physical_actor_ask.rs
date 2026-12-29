//! Exact request transfer and typed reply materialization around native readiness.

use super::*;

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn request_deadline(&self) -> CodegenResult<IntValue<'ctx>> {
        let state = self.waiting_state()?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        Ok(call_value(
            &self.builder,
            get_or_declare_external(
                self.llvm,
                "hew_coro_state_request_deadline",
                self.ctx.i64_type().fn_type(&[ptr.into()], false),
            )?,
            &[state.into()],
            "request.deadline",
        )?
        .into_int_value())
    }

    /// Branch from a ready call to `cancelled` when it expired because its
    /// caller's own scope deadline passed, and to `ready` otherwise.
    ///
    /// A call inherits the deadline of its enclosing `scope within`, and the
    /// call's timer and the scope's are separate. When that deadline passes
    /// between the cancellation check and the poll, the call reports its own
    /// expiry; the scope's cancellation is the outcome the deadline means.
    pub(super) fn route_call_expiry(
        &self,
        status: IntValue<'ctx>,
        state: PointerValue<'ctx>,
        cancelled: inkwell::basic_block::BasicBlock<'ctx>,
        ready: inkwell::basic_block::BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let i32_ty = self.ctx.i32_type();
        let expired = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                i32_ty.const_int(
                    hew_runtime::internal::types::AskError::Timeout as u64,
                    false,
                ),
                "call.expired",
            )
            .llvm_ctx("inspect call expiry")?;
        let recheck = self
            .ctx
            .append_basic_block(self.value, "call.expired.scope");
        self.builder
            .build_conditional_branch(expired, recheck, ready)
            .llvm_ctx("select call expiry")?;
        self.builder.position_at_end(recheck);
        let cancelling = self.state_value("hew_coro_state_is_cancelled", state)?;
        let cancelling = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancelling,
                i32_ty.const_zero(),
                "call.expired.cancelled",
            )
            .llvm_ctx("inspect expiry cancellation")?;
        self.builder
            .build_conditional_branch(cancelling, cancelled, ready)
            .llvm_ctx("let the scope deadline cancel its call")?;
        Ok(())
    }

    #[allow(clippy::too_many_arguments, reason = "exact actor suspension contract")]
    pub(in crate::physical) fn emit_actor_ask(
        &self,
        actor: ActorId,
        message: u32,
        policy: hew_types::actor_delivery::SendPolicy,
        sealed: bool,
        args: &[ArgumentTransfer],
        result: StorageId,
        normal: &PhysicalEdge,
        cancel: &PhysicalEdge,
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        // A resumable body suspends its frame; an ordinary function parks
        // the turn's stack on a wait state of its own.
        let wait = self.begin_wait()?;
        let operation =
            self.emit_actor_call_start(actor, message, policy, sealed, args, Some(unwind), true)?;
        if let suspend::Wait::Frame(frame) = wait {
            frame.bind_operation(
                self.ctx,
                &self.builder,
                managed::operation_layout(
                    self.ctx,
                    self.target_data,
                    self.llvm,
                    "hew_managed_visit_actor_call",
                )?,
                operation,
            )?;
        }
        let ArgumentTransfer::Borrow(target) = args[0] else {
            return Err(CodegenError::FailClosed(
                "ask must borrow its target".into(),
            ));
        };
        let wait_edge = self.new_actor_wait_edge_for_call(operation, 0)?;
        let poll = self.ctx.append_basic_block(self.value, "ask.poll");
        let inspect = self.ctx.append_basic_block(self.value, "ask.inspect");
        let pending = self.ctx.append_basic_block(self.value, "ask.pending");
        let completed = self.ctx.append_basic_block(self.value, "ask.completed");
        let cancelled = self.ctx.append_basic_block(self.value, "ask.cancelled");
        let failed = self.ctx.append_basic_block(self.value, "ask.failed");
        let cycle = self.ctx.append_basic_block(self.value, "ask.cycle");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll completion")?;
        self.builder.position_at_end(poll);
        self.prepare_actor_wait_edge(wait_edge)?;
        let cancelling = self.state_value("hew_coro_state_is_cancelled", wait.state())?;
        let cancelling = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancelling,
                self.ctx.i32_type().const_zero(),
                "ask.cancel.requested",
            )
            .llvm_ctx("inspect completion cancellation")?;
        self.builder
            .build_conditional_branch(cancelling, cancelled, inspect)
            .llvm_ctx("select completion cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_actor_call_poll", operation)?;
        let ready = self.ctx.append_basic_block(self.value, "ask.ready");
        self.builder
            .build_switch(
                status,
                ready,
                &[
                    (
                        self.ctx.i32_type().const_int(
                            (hew_cabi::poll::HewActorCallPollStatus::Pending as i32) as u64,
                            true,
                        ),
                        pending,
                    ),
                    (
                        self.ctx.i32_type().const_int(
                            (hew_cabi::poll::HewActorCallPollStatus::Invalid as i32) as u64,
                            true,
                        ),
                        failed,
                    ),
                ],
            )
            .llvm_ctx("inspect completion readiness")?;
        self.builder.position_at_end(ready);
        self.route_call_expiry(status, wait.state(), cancelled, completed)?;
        self.builder.position_at_end(pending);
        self.check_actor_wait_cycle(wait_edge, cycle)?;
        match wait {
            suspend::Wait::Frame(frame) => {
                frame.suspend(
                    self.ctx,
                    &self.builder,
                    TurnWait::Named(HewTurnWait::Reply),
                    poll,
                )?;
            }
            suspend::Wait::Stack(state) => {
                self.stack_wait(state, TurnWait::Named(HewTurnWait::Reply), poll)?;
            }
        }
        // Every exit records its fault, then converges on one release: the
        // wait edge and the call are freed once, and the exit code selects the
        // MIR edge.
        let mut join = self.exit_join("ask.release");
        self.builder.position_at_end(completed);
        self.emit_actor_call_take(operation, actor, message, policy, target, result)?;
        self.leave(&mut join, suspend::EXIT_NORMAL)?;
        self.builder.position_at_end(cancelled);
        self.initialize_cancellation_fault()?;
        self.leave(&mut join, suspend::EXIT_CANCEL)?;
        self.builder.position_at_end(cycle);
        self.initialize_actor_cycle_fault(wait_edge)?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        self.builder.position_at_end(failed);
        self.initialize_active_fault(HEW_TRAP_USER_PANIC)?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        let selected = self.enter_join(&join)?;
        self.free_handle("hew_actor_wait_edge_free", wait_edge)?;
        if let suspend::Wait::Frame(frame) = wait {
            frame.clear_operation(self.ctx, &self.builder)?;
        }
        self.release_handle(release::Handle::ActorCall, operation)?;
        let ([normal_block, cancel_block], unwind_block) = self.dispatch_exits(
            selected,
            [
                (suspend::EXIT_NORMAL, "ask.normal"),
                (suspend::EXIT_CANCEL, "ask.cancel"),
            ],
            "ask.unwind",
        )?;
        self.builder.position_at_end(normal_block);
        wait.end(self)?;
        self.emit_result_edge(Some(result), normal)?;
        self.builder.position_at_end(cancel_block);
        wait.end(self)?;
        self.emit_edge(cancel)?;
        self.builder.position_at_end(unwind_block);
        wait.end(self)?;
        self.emit_edge(unwind)?;
        self.stack_wait.set(None);
        Ok(())
    }

    /// Transfer the checked request into the shared runtime operation. Starting
    /// never parks: later select operands may still be evaluated or fail.
    #[allow(
        clippy::too_many_arguments,
        clippy::too_many_lines,
        reason = "one exact request allocation and transfer boundary"
    )]
    pub(super) fn emit_actor_call_start(
        &self,
        actor: ActorId,
        message: u32,
        policy: hew_types::actor_delivery::SendPolicy,
        sealed: bool,
        args: &[ArgumentTransfer],
        unwind: Option<&PhysicalEdge>,
        in_shared_slot: bool,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let actor = self.module.actors.get(actor.0 as usize).ok_or_else(|| {
            CodegenError::FailClosed("completion lacks its actor descriptor".into())
        })?;
        let handler = actor
            .handlers
            .iter()
            .find(|handler| handler.message_id == message)
            .ok_or_else(|| {
                CodegenError::FailClosed("completion lacks its receive member".into())
            })?;
        // Retried requests already own a sealed envelope and its metadata.
        let (args, metadata) = if sealed || !matches!(args, [_, .., ArgumentTransfer::Borrow(_)]) {
            (
                args,
                self.ctx.ptr_type(AddressSpace::default()).const_null(),
            )
        } else {
            self.split_actor_metadata(args)?
        };
        let sources = args
            .iter()
            .enumerate()
            .map(|(index, argument)| match (index, argument) {
                (0, ArgumentTransfer::Borrow(source)) | (_, ArgumentTransfer::Move(source)) => {
                    Ok(*source)
                }
                _ => Err(CodegenError::FailClosed(
                    "completion changes request ownership".into(),
                )),
            })
            .collect::<CodegenResult<Vec<_>>>()?;
        let target = self.target_data;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let wrapper_ty = message_type(self.module, self.ctx, handler)?;
        let size = target.get_abi_size(&wrapper_ty);
        let use_inline = !sealed && size <= hew_runtime::cow_envelope::INLINE_PAYLOAD_CAP as u64;
        let call_slot = match &self.frame {
            _ if in_shared_slot => self.ask_call_slot()?,
            Some(frame) => frame.select_actor_call_storage(self.ctx)?,
            None => {
                return Err(CodegenError::FailClosed(
                    "a selected call requires a resumable invocation".into(),
                ))
            }
        };
        let wrapper = if sealed {
            self.load(sources[1], "ask.sealed.request")?
                .into_pointer_value()
        } else if use_inline {
            let slot = self.body_storage_aligned(wrapper_ty.into(), 16, "ask.request.inline")?;
            coro::emit_lifetime_start(self.ctx, self.llvm, &self.builder, slot)?;
            super::actor::initialize_message_occupancy(
                self.module,
                self.ctx,
                &self.builder,
                handler,
                slot,
            )?;
            for (index, source) in sources.iter().skip(1).enumerate() {
                let field = self
                    .builder
                    .build_struct_gep(wrapper_ty, slot, (index + 1) as u32, "ask.request.field")
                    .llvm_ctx("address request field")?;
                self.value_emitter().store_value(
                    field,
                    self.slot_layout(*source)?,
                    self.load(*source, "ask.argument")?,
                )?;
            }
            slot
        } else {
            let allocate = get_or_declare_external(
                self.llvm,
                "hew_actor_payload_try_alloc",
                ptr.fn_type(&[size_ty.into()], false),
            )?;
            let wrapper = call_value(
                &self.builder,
                allocate,
                &[size_ty.const_int(size, false).into()],
                "ask.request",
            )?
            .into_pointer_value();
            let failed = self
                .ctx
                .append_basic_block(self.value, "ask.allocation.failed");
            let populate = self.ctx.append_basic_block(self.value, "ask.populate");
            let start = self.ctx.append_basic_block(self.value, "ask.start");
            let missing = self
                .builder
                .build_is_null(wrapper, "ask.missing.request")
                .llvm_ctx("check request allocation")?;
            self.builder
                .build_conditional_branch(missing, failed, populate)
                .llvm_ctx("retain fields until request allocation")?;
            self.builder.position_at_end(failed);
            for source in sources.iter().skip(1) {
                if let Some(action) = self
                    .module
                    .actor_recipes
                    .get(&self.storage(*source)?.ty)
                    .and_then(|recipe| recipe.destroy)
                {
                    self.destroy_owned_operand(*source, action)?;
                } else {
                    self.clear_owned(*source)?;
                }
            }
            self.builder
                .build_unconditional_branch(start)
                .llvm_ctx("start failed allocation outcome")?;
            self.builder.position_at_end(populate);
            super::actor::initialize_message_occupancy(
                self.module,
                self.ctx,
                &self.builder,
                handler,
                wrapper,
            )?;
            for (index, source) in sources.iter().skip(1).enumerate() {
                let field = self
                    .builder
                    .build_struct_gep(wrapper_ty, wrapper, (index + 1) as u32, "ask.request.field")
                    .llvm_ctx("address request field")?;
                self.value_emitter().store_value(
                    field,
                    self.slot_layout(*source)?,
                    self.load(*source, "ask.argument")?,
                )?;
            }
            self.builder
                .build_unconditional_branch(start)
                .llvm_ctx("start populated request")?;
            self.builder.position_at_end(start);
            wrapper
        };
        let wake = get_or_declare_external(
            self.llvm,
            "hew_coro_state_waker",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let waker = call_value(
            &self.builder,
            wake,
            &[self.waiting_state()?.into()],
            "ask.waker",
        )?;
        let drop_reply = self
            .llvm
            .get_function(&reply_symbol(actor.id, message))
            .map_or(ptr.const_null(), |function| {
                function.as_global_value().as_pointer_value()
            });
        let reply_size = callable_return_layout(
            &self.module.target,
            callable(self.module, handler.callable)?,
        )?
        .map_or(0, |layout| layout.size);
        let mut types: Vec<inkwell::types::BasicMetadataTypeEnum<'ctx>> = vec![
            ptr.into(),
            size_ty.into(),
            self.ctx.i32_type().into(),
            ptr.into(),
        ];
        let mut arguments = CallArgs::new();
        arguments.push(call_slot);
        arguments.push(self.load_actor_target(sources[0], "ask.target")?);
        arguments.push(self.ctx.i32_type().const_int(u64::from(message), false));
        arguments.pass_wrapper(wrapper, use_inline);
        if !sealed {
            let drop_request = self
                .llvm
                .get_function(&message_symbol(actor.id, message))
                .ok_or_else(|| CodegenError::FailClosed("request lacks its destructor".into()))?;
            types.extend::<[inkwell::types::BasicMetadataTypeEnum<'ctx>; 2]>([
                size_ty.into(),
                ptr.into(),
            ]);
            arguments.push(size_ty.const_int(size, false));
            arguments.push(drop_request.as_global_value().as_pointer_value());
        }
        types.extend::<[inkwell::types::BasicMetadataTypeEnum<'ctx>; 5]>([
            size_ty.into(),
            ptr.into(),
            ptr.into(),
            self.ctx.i64_type().into(),
            self.ctx.i32_type().into(),
        ]);
        arguments.push(size_ty.const_int(reply_size, false));
        arguments.push(drop_reply);
        arguments.push(waker);
        arguments.push(self.request_deadline()?);
        arguments.push(self.ctx.i32_type().const_int(
            u64::from(policy == hew_types::actor_delivery::SendPolicy::Reject),
            false,
        ));
        if !sealed {
            types.push(ptr.into());
            arguments.push(message_release(self.llvm, self.ctx, actor.id, message));
        }
        types.push(ptr.into());
        arguments.push(actor_value_release(
            self.ctx,
            self.target_data,
            self.llvm,
            self.module,
            &handler.return_ty,
        )?);
        types.push(ptr.into());
        let stamp = self.sender_stamp(metadata)?;
        arguments.lend(stamp);
        types.push(ptr.into());
        let dispatch = self
            .llvm
            .get_function(&symbol(actor.id, "dispatch"))
            .ok_or_else(|| CodegenError::FailClosed("actor call lacks its dispatch key".into()))?;
        arguments.push(dispatch.as_global_value().as_pointer_value());
        if !sealed {
            types.push(ptr.into());
            arguments.push(message_layout(self.llvm, actor.id, message)?);
        }
        types.push(ptr.into());
        arguments.push(
            self.llvm
                .get_global(&reply_layout_symbol(actor.id, message))
                .ok_or_else(|| {
                    CodegenError::FailClosed("actor reply lacks its value descriptor".into())
                })?
                .as_pointer_value(),
        );
        let quota_status = if sealed {
            None
        } else {
            let status = self.body_storage(self.ctx.i32_type().into(), "ask.seal.status")?;
            coro::emit_lifetime_start(self.ctx, self.llvm, &self.builder, status)?;
            self.builder
                .build_store(status, self.ctx.i32_type().const_zero())
                .llvm_ctx("initialize checked request sealing")?;
            types.push(ptr.into());
            arguments.lend(status);
            Some(status)
        };
        let start = get_or_declare_external(
            self.llvm,
            if sealed {
                "hew_actor_call_resume_in_place"
            } else if use_inline {
                "hew_actor_call_init_inline"
            } else {
                "hew_actor_call_init_in_place"
            },
            ptr.fn_type(&types, false),
        )?;
        let operation = arguments
            .value(&self.builder, start, "ask.operation")?
            .into_pointer_value();
        coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, stamp)?;
        if use_inline {
            coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, wrapper)?;
        }
        if let Some(status_slot) = quota_status {
            let status = self
                .builder
                .build_load(self.ctx.i32_type(), status_slot, "ask.seal.status")
                .llvm_ctx("read request quota admission")?
                .into_int_value();
            coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, status_slot)?;
            let accepted = self.ctx.append_basic_block(self.value, "ask.sealed");
            let refused = self.ctx.append_basic_block(self.value, "ask.quota.refused");
            let ok = self
                .builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    self.ctx.i32_type().const_zero(),
                    "ask.quota.ok",
                )
                .llvm_ctx("inspect checked request ownership")?;
            self.builder
                .build_conditional_branch(ok, accepted, refused)
                .llvm_ctx("preserve request inputs until reservation")?;
            self.builder.position_at_end(refused);
            // The SIR actor boundary consumes these operands on either exit.
            // A refused acquisition leaves them initialized for this cleanup.
            if !use_inline {
                let free = external_drop(self.ctx, self.llvm, "hew_actor_payload_free")?;
                self.builder
                    .build_call(free, &[wrapper.into()], "")
                    .llvm_ctx("free refused shallow request wrapper")?;
            }
            self.initialize_active_fault(hew_runtime::internal::types::HEW_TRAP_HEAP_EXCEEDED)?;
            for source in sources.iter().skip(1) {
                if let Some(action) = self
                    .module
                    .actor_recipes
                    .get(&self.storage(*source)?.ty)
                    .and_then(|recipe| recipe.destroy)
                {
                    self.destroy_owned_operand(*source, action)?;
                } else {
                    self.clear_owned(*source)?;
                }
            }
            // An ordinary function's ask began a stack wait for this call.
            if let (None, Some(state)) = (&self.frame, self.stack_wait.get()) {
                self.free_handle("hew_stackful_wait_end", state)?;
            }
            if let Some(unwind) = unwind {
                self.emit_edge(unwind)?;
            } else {
                self.emit_propagate_fault()?;
            }
            self.builder.position_at_end(accepted);
        }
        for source in sources.iter().skip(1) {
            self.clear_owned(*source)?;
        }
        Ok(operation)
    }

    /// Materialize the selected value using the same reply and rejection recipes
    /// as an ordinary call. The operation releases only what was not taken; the
    /// caller releases the drained handle.
    pub(super) fn emit_actor_call_take(
        &self,
        operation: PointerValue<'ctx>,
        actor: ActorId,
        message: u32,
        policy: hew_types::actor_delivery::SendPolicy,
        target: StorageId,
        result: StorageId,
    ) -> CodegenResult<()> {
        let handler = self
            .module
            .actors
            .get(actor.0 as usize)
            .and_then(|actor| {
                actor
                    .handlers
                    .iter()
                    .find(|handler| handler.message_id == message)
            })
            .ok_or_else(|| CodegenError::FailClosed("selected call lacks its protocol".into()))?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let entry = self.ctx.create_builder();
        let block = self.value.get_first_basic_block().unwrap();
        if let Some(first) = block.get_first_instruction() {
            entry.position_before(&first);
        } else {
            entry.position_at_end(block);
        }
        let reply = callable_return_layout(
            &self.module.target,
            callable(self.module, handler.callable)?,
        )?
        .map(|layout| {
            entry
                .build_alloca(llvm_type(self.ctx, &layout.repr)?, "ask.reply")
                .llvm_ctx("allocate selected reply slot")
        })
        .transpose()?;
        let request = entry
            .build_alloca(ptr, "ask.rejected.request")
            .llvm_ctx("allocate rejected request slot")?;
        let take = get_or_declare_external(
            self.llvm,
            "hew_actor_call_take",
            self.ctx.i32_type().fn_type(&[ptr.into(); 3], false),
        )?;
        let mut arguments = CallArgs::new();
        arguments.push(operation);
        arguments.lend(reply.unwrap_or(ptr.const_null()));
        arguments.lend(request);
        let status = arguments
            .value(&self.builder, take, "ask.outcome")?
            .into_int_value();
        let done = self.ctx.append_basic_block(self.value, "ask.taken");
        if policy == hew_types::actor_delivery::SendPolicy::Reject {
            let rejected = self.ctx.append_basic_block(self.value, "ask.rejected");
            let replied = self.ctx.append_basic_block(self.value, "ask.replied");
            let rejected_request = self
                .builder
                .build_load(ptr, request, "ask.rejected.envelope")
                .llvm_ctx("take returned request evidence")?
                .into_pointer_value();
            let refused = self
                .builder
                .build_is_not_null(rejected_request, "ask.refused")
                .llvm_ctx("classify owned request rejection")?;
            self.builder
                .build_conditional_branch(refused, rejected, replied)
                .llvm_ctx("select owned rejection")?;
            self.builder.position_at_end(rejected);
            self.emit_ask_refused(result, target, message, rejected_request, status)?;
            self.builder
                .build_unconditional_branch(done)
                .llvm_ctx("finish rejected request")?;
            self.builder.position_at_end(replied);
        }
        let is_ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "ask.take.ok",
            )
            .llvm_ctx("skip failure lookup on successful ask")?;
        let ok_block = self.builder.get_insert_block().unwrap();
        let fetch_failure = self.ctx.append_basic_block(self.value, "ask.fetch.failure");
        let materialize = self.ctx.append_basic_block(self.value, "ask.materialize");
        self.builder
            .build_conditional_branch(is_ok, materialize, fetch_failure)
            .llvm_ctx("branch around failure lookup on success")?;
        self.builder.position_at_end(fetch_failure);
        let failure_fn = get_or_declare_external(
            self.llvm,
            "hew_actor_call_failure",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let fetched_failure = call_value(
            &self.builder,
            failure_fn,
            &[operation.into()],
            "ask.failure",
        )?
        .into_pointer_value();
        self.builder
            .build_unconditional_branch(materialize)
            .llvm_ctx("join fetched ask failure")?;
        self.builder.position_at_end(materialize);
        let failure = self
            .builder
            .build_phi(ptr, "ask.failure.phi")
            .llvm_ctx("select ask failure pointer")?;
        let null_ptr = ptr.const_null();
        failure.add_incoming(&[(&null_ptr, ok_block), (&fetched_failure, fetch_failure)]);
        let failure = failure.as_basic_value().into_pointer_value();
        self.emit_ask_result(result, status, reply, &handler.return_ty, Some(failure))?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish selected completion")?;
        self.builder.position_at_end(done);
        Ok(())
    }

    /// The call returned its original request as nonadmission evidence.
    /// The status explains the refusal; a status alone must never manufacture
    /// ownership, since the same size failure can follow handler execution.
    fn emit_ask_refused(
        &self,
        result: StorageId,
        target: StorageId,
        message: u32,
        request: PointerValue<'ctx>,
        status: IntValue<'ctx>,
    ) -> CodegenResult<()> {
        let glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == self.storage(result).unwrap().ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("refused call lacks its exact variant recipe".into())
            })?;
        let err_tag = glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultErr)
            .ok_or_else(|| CodegenError::FailClosed("refused call lacks Result.Err role".into()))?;
        let error_ty = &glue.variants[err_tag as usize].fields[0].ty;
        let error_glue = self
            .module
            .variant_glue
            .iter()
            .find(|candidate| candidate.ty == *error_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("the call envelope lacks its variant recipe".into())
            })?;
        let rejected_tag = error_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ActorErrorRejected)
            .ok_or_else(|| {
                CodegenError::FailClosed("ActorError lacks its Rejected runtime role".into())
            })?;
        let failure_ty = error_glue
            .variants
            .get(rejected_tag as usize)
            .and_then(|rejected| rejected.fields.first())
            .map(|field| field.ty.clone())
            .ok_or_else(|| {
                CodegenError::FailClosed("`Rejected` lacks its refusal reason seat".into())
            })?;
        let ResolvedTy::Named { args, .. } = &failure_ty else {
            return Err(CodegenError::FailClosed(
                "rejection lacks its SendFailure type".into(),
            ));
        };
        let message_ty = &args[0];
        let ResolvedTy::Named { args, .. } = message_ty else {
            return Err(CodegenError::FailClosed(
                "rejection lacks its Message type".into(),
            ));
        };
        let payload_ty = &args[1];
        let payload = self.ask_record(payload_ty, &[request.into()])?;
        let action = self
            .module
            .actor_recipes
            .get(&self.storage(target)?.ty)
            .and_then(|recipe| recipe.clone)
            .ok_or_else(|| {
                CodegenError::FailClosed("returned request lacks its retained target recipe".into())
            })?;
        let target = self.clone_value(target, action)?;
        let message = self.ask_record(
            message_ty,
            &[
                target,
                self.ctx
                    .i32_type()
                    .const_int(u64::from(message), false)
                    .into(),
                payload,
                llvm_type(
                    self.ctx,
                    &self
                        .module
                        .target
                        .layout(&ResolvedTy::Bytes)
                        .ok_or_else(|| {
                            CodegenError::FailClosed("message metadata lacks bytes layout".into())
                        })?
                        .repr,
                )?
                .const_zero(),
            ],
        )?;
        let reason_ty = ResolvedTy::from_ty(&hew_types::Ty::send_error())
            .map_err(|error| CodegenError::FailClosed(error.to_string()))?;
        let reason = self.actor_send_error_reason(status, &reason_ty)?;
        let failure = self.ask_record(&failure_ty, &[reason, message])?;
        self.value_emitter().write_ask_error_payload(
            self.slots[result.0 as usize],
            glue.id,
            err_tag,
            error_glue,
            rejected_tag,
            failure,
        )
    }

    pub(super) fn ask_record(
        &self,
        ty: &ResolvedTy,
        fields: &[BasicValueEnum<'ctx>],
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let layout = self.module.target.layout(ty).ok_or_else(|| {
            CodegenError::FailClosed("sealed request record lacks its checked layout".into())
        })?;
        let mut value = llvm_type(self.ctx, &layout.repr)?
            .into_struct_type()
            .const_zero();
        for (index, field) in fields.iter().enumerate() {
            value = self
                .builder
                .build_insert_value(
                    value,
                    *field,
                    u32::try_from(index).map_err(|_| {
                        CodegenError::FailClosed("request field index exceeds u32".into())
                    })?,
                    "ask.request.record",
                )
                .llvm_ctx("assemble sealed request owner")?
                .into_struct_value();
        }
        Ok(value.into())
    }

    /// The typed pipe commits a declared error at the point of admission.
    /// A later cleanup fault still crashes the actor but cannot add a second
    /// terminal item. Keep discriminant layout in the generated image.
    pub(super) fn stream_error_test(
        &self,
        glue: &PhysicalVariantGlue,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        let name = format!("__hew_stream_is_error_{}", glue.id.0);
        if let Some(function) = self.llvm.get_function(&name) {
            return Ok(function);
        }
        let err = glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultErr)
            .ok_or_else(|| CodegenError::FailClosed("actor stream lacks Result.Err".into()))?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let i32_ty = self.ctx.i32_type();
        let function = self.llvm.add_function(
            &name,
            i32_ty.fn_type(&[ptr.into()], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let values = ValueEmitter {
            builder: &builder,
            value: function,
            fault_sink: None,
            node_walk: None,
            ..self.value_emitter()
        };
        let layout = values.variant_layout(&glue.ty)?;
        let slot = function.get_nth_param(0).unwrap().into_pointer_value();
        let tag = values.load_variant_tag(values.variant_object_ptr(slot, layout)?, layout)?;
        let failed = builder
            .build_int_compare(
                IntPredicate::EQ,
                tag,
                tag.get_type().const_int(u64::from(err), false),
                "stream.failed",
            )
            .llvm_ctx("classify actor stream item")?;
        let status = builder
            .build_int_z_extend(failed, i32_ty, "stream.is_error")
            .llvm_ctx("widen actor stream error flag")?;
        builder
            .build_return(Some(&status))
            .llvm_ctx("return actor stream error flag")?;
        Ok(function)
    }

    /// Store `status` and call the shared `__hew_ask_result_*` thunk, which
    /// writes `Ok(reply)` or `Err(ActorError.<role>)` into the result slot.
    pub(super) fn emit_ask_result(
        &self,
        result: StorageId,
        status: IntValue<'ctx>,
        reply: Option<PointerValue<'ctx>>,
        reply_ty: &ResolvedTy,
        failure: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == self.storage(result).unwrap().ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("ask result lacks its exact variant recipe".into())
            })?;
        let thunk = ask_result_thunk(
            self.ctx,
            self.target_data,
            self.llvm,
            self.module,
            glue,
            reply_ty,
            reply.is_some(),
        )?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        self.builder
            .build_call(
                thunk,
                &[
                    self.slots[result.0 as usize].into(),
                    status.into(),
                    reply.unwrap_or_else(|| pointer.const_null()).into(),
                    failure.unwrap_or_else(|| pointer.const_null()).into(),
                ],
                "",
            )
            .llvm_ctx("materialize the ask result")?;
        Ok(())
    }
}

/// The module-level function that writes one ask outcome: `Ok(reply)` for
/// status zero, otherwise `Err(ActorError.<role>)` selected through a tag
/// table indexed by the runtime status. One exists per result type and handler.
pub(super) fn ask_result_thunk<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    glue: &PhysicalVariantGlue,
    reply_ty: &ResolvedTy,
    has_reply: bool,
) -> CodegenResult<FunctionValue<'ctx>> {
    let name = format!(
        "__hew_ask_result_{}_{}_{}",
        glue.id.0,
        hew_types::mangle_resolved_ty(reply_ty),
        u8::from(has_reply)
    );
    if let Some(function) = llvm.get_function(&name) {
        return Ok(function);
    }
    let pointer = ctx.ptr_type(AddressSpace::default());
    let function = llvm.add_function(
        &name,
        ctx.void_type().fn_type(
            &[
                pointer.into(),
                ctx.i32_type().into(),
                pointer.into(),
                pointer.into(),
            ],
            false,
        ),
        Some(Linkage::Internal),
    );
    function.add_attribute(
        inkwell::attributes::AttributeLoc::Function,
        ctx.create_enum_attribute(
            inkwell::attributes::Attribute::get_named_enum_kind_id("noinline"),
            0,
        ),
    );
    let builder = ctx.create_builder();
    builder.position_at_end(ctx.append_basic_block(function, "entry"));
    let values = ValueEmitter {
        module,
        target_data,
        ctx,
        llvm,
        builder: &builder,
        value: function,
        fault_sink: None,
        node_walk: None,
    };
    let out = function.get_nth_param(0).unwrap().into_pointer_value();
    let status = function.get_nth_param(1).unwrap().into_int_value();
    let reply = has_reply.then(|| function.get_nth_param(2).unwrap().into_pointer_value());
    let failure = function.get_nth_param(3).unwrap().into_pointer_value();
    values.write_ask_result(glue, reply_ty, out, status, reply, failure)?;
    Ok(function)
}

impl<'ctx> ValueEmitter<'_, 'ctx> {
    /// Build the error in the caller's result slot. A second `ActorError`
    /// aggregate here would live on the Wasm resume stack for every refusal.
    fn write_ask_error_payload(
        &self,
        out: PointerValue<'ctx>,
        result: hew_mir::physical::PhysicalVariantId,
        err_tag: u32,
        error: &PhysicalVariantGlue,
        tag: u32,
        field: BasicValueEnum<'ctx>,
    ) -> CodegenResult<()> {
        let layout = self.variant_layout(&self.variant_glue(result)?.ty)?;
        let error_layout = self
            .module
            .target
            .layout(&error.ty)
            .ok_or_else(|| CodegenError::FailClosed("ActorError lacks its layout".into()))?;
        let empty = llvm_type(self.ctx, &error_layout.repr)?.const_zero();
        self.write_variant_value(out, err_tag, &[empty], result)?;
        // Result.Err has a single field at the start of its payload.
        let object = self.variant_object_ptr(out, layout)?;
        let slot = self.variant_payload_ptr(object, layout)?;
        self.write_variant_value(slot, tag, &[field], error.id)
    }

    fn write_ask_result(
        &self,
        glue: &PhysicalVariantGlue,
        reply_ty: &ResolvedTy,
        out: PointerValue<'ctx>,
        status: IntValue<'ctx>,
        reply: Option<PointerValue<'ctx>>,
        failure: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let ok_tag = glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultOk)
            .ok_or_else(|| CodegenError::FailClosed("ask result lacks Result.Ok role".into()))?;
        let err_tag = glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultErr)
            .ok_or_else(|| CodegenError::FailClosed("ask result lacks Result.Err role".into()))?;
        let error_ty = &glue.variants[err_tag as usize].fields[0].ty;
        let error = self.ctx.append_basic_block(self.value, "ask.error");
        let done = self.ctx.append_basic_block(self.value, "ask.result");
        // A completion call on a void handler carries no reply payload: the
        // handler's return is the unit reply, so success writes `Ok(())`.
        let completion = reply.is_none() && *reply_ty == ResolvedTy::Unit;
        if reply.is_some() || completion {
            let success = self.ctx.append_basic_block(self.value, "ask.success");
            let ok = self
                .builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    self.ctx.i32_type().const_zero(),
                    "ask.ok",
                )
                .llvm_ctx("classify the ask outcome")?;
            self.builder
                .build_conditional_branch(ok, success, error)
                .llvm_ctx("materialize the ask outcome")?;
            self.builder.position_at_end(success);
        } else {
            self.builder
                .build_unconditional_branch(error)
                .llvm_ctx("materialize admission error")?;
            self.builder.position_at_end(error);
            self.emit_ask_status_error(status, out, error_ty, glue.id, done, failure)?;
            self.builder.position_at_end(done);
            self.builder
                .build_return(None)
                .llvm_ctx("finish the ask result")?;
            return Ok(());
        }
        if let Some(reply) = reply {
            // A `fails` handler replies with its complete `Result<R, E>`: the
            // call's success arm is `R`, and the handler's own `Err(e)` becomes
            // `ActorError.Failed(e)` here, at the only site that owns both.
            let call_reply_ty = glue.variants[ok_tag as usize]
                .fields
                .first()
                .map(|field| field.ty.clone())
                .unwrap_or(ResolvedTy::Unit);
            if *reply_ty == call_reply_ty {
                let layout = self.module.target.layout(reply_ty).ok_or_else(|| {
                    CodegenError::FailClosed("reply lacks its target layout".into())
                })?;
                let value = self.load_value(reply, layout, "ask.reply.value")?;
                self.write_variant_value(out, ok_tag, &[value], glue.id)?;
                self.builder
                    .build_unconditional_branch(done)
                    .llvm_ctx("finish successful reply")?;
            } else {
                self.emit_declared_failure_reply(out, reply, reply_ty, error_ty, glue.id, done)?;
            }
        } else {
            // `Ok(())` still carries the unit payload seat the recipe declares.
            let unit = glue
                .variants
                .get(ok_tag as usize)
                .is_some_and(|case| !case.fields.is_empty())
                .then(|| {
                    let layout = self
                        .module
                        .target
                        .layout(&ResolvedTy::Unit)
                        .ok_or_else(|| {
                            CodegenError::FailClosed("unit reply lacks its target layout".into())
                        })?;
                    Ok::<_, CodegenError>(llvm_type(self.ctx, &layout.repr)?.const_zero())
                })
                .transpose()?;
            self.write_variant_value(out, ok_tag, unit.as_slice(), glue.id)?;
            self.builder
                .build_unconditional_branch(done)
                .llvm_ctx("finish completed call")?;
        }
        self.builder.position_at_end(error);
        self.emit_ask_status_error(status, out, error_ty, glue.id, done, failure)?;
        self.builder.position_at_end(done);
        self.builder
            .build_return(None)
            .llvm_ctx("finish the ask result")?;
        Ok(())
    }

    /// Materialize `Err(ActorError.<role>)` from a runtime ask status. Each
    /// status selects its variant by the runtime's role and the std
    /// declaration's tag for that role, never by position; a status the
    /// runtime does not define aborts.
    fn emit_ask_status_error(
        &self,
        status: IntValue<'ctx>,
        out: PointerValue<'ctx>,
        error_ty: &ResolvedTy,
        glue_id: hew_mir::physical::PhysicalVariantId,
        done: inkwell::basic_block::BasicBlock<'ctx>,
        failure: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let error_glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *error_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("ActorError lacks its variant recipe".into())
            })?;
        let (table, len) = self.ask_error_tags(error_glue)?;
        let i32_ty = self.ctx.i32_type();
        let lookup = self.ctx.append_basic_block(self.value, "ask.error.lookup");
        let known = self.ctx.append_basic_block(self.value, "ask.error.known");
        let unknown = self.ctx.append_basic_block(self.value, "ask.error.unknown");
        let in_range = self
            .builder
            .build_int_compare(
                IntPredicate::ULT,
                status,
                i32_ty.const_int(u64::from(len), false),
                "ask.error.defined",
            )
            .llvm_ctx("bound the ask status")?;
        self.builder
            .build_conditional_branch(in_range, lookup, unknown)
            .llvm_ctx("refuse an undefined ask status")?;
        self.builder.position_at_end(lookup);
        let i8_ty = self.ctx.i8_type();
        let entry = unsafe {
            self.builder
                .build_in_bounds_gep(
                    i8_ty.array_type(len),
                    table,
                    &[i32_ty.const_zero(), status],
                    "ask.error.entry",
                )
                .llvm_ctx("address the ActorError tag")?
        };
        let tag = self
            .builder
            .build_load(i8_ty, entry, "ask.error.role")
            .llvm_ctx("read the ActorError tag")?
            .into_int_value();
        let assigned = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                tag,
                i8_ty.const_int(ASK_TAG_NONE, false),
                "ask.error.assigned",
            )
            .llvm_ctx("test the ActorError role")?;
        self.builder
            .build_conditional_branch(assigned, known, unknown)
            .llvm_ctx("select the ActorError role")?;
        self.builder.position_at_end(known);
        let trapped = self.ctx.append_basic_block(self.value, "ask.error.trapped");
        let refused = self.ctx.append_basic_block(self.value, "ask.error.refused");
        let unit = self.ctx.append_basic_block(self.value, "ask.error.unit");
        let ask_status =
            |status: hew_runtime::internal::types::AskError| i32_ty.const_int(status as u64, false);
        self.builder
            .build_switch(
                status,
                unit,
                &[
                    (
                        ask_status(hew_runtime::internal::types::AskError::HandlerTrapped),
                        trapped,
                    ),
                    (
                        ask_status(hew_runtime::internal::types::AskError::Refused),
                        refused,
                    ),
                ],
            )
            .llvm_ctx("select the ask error payload")?;
        self.builder.position_at_end(trapped);
        let trapped_tag = error_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ActorErrorTrapped)
            .ok_or_else(|| CodegenError::FailClosed("ActorError lacks its trapped role".into()))?;
        let info_ty = &error_glue.variants[trapped_tag as usize]
            .fields
            .first()
            .ok_or_else(|| CodegenError::FailClosed("ActorError.Trapped lacks CrashInfo".into()))?
            .ty;
        let info_layout =
            self.module.target.layout(info_ty).ok_or_else(|| {
                CodegenError::FailClosed("trapped CrashInfo lacks its layout".into())
            })?;
        let info = self.entry_scratch(llvm_type(self.ctx, &info_layout.repr)?, "ask.crash.info")?;
        let kind_fn = get_or_declare_external(
            self.llvm,
            "hew_failure_snapshot_kind",
            i32_ty.fn_type(&[self.ctx.ptr_type(AddressSpace::default()).into()], false),
        )?;
        let kind = call_value(self.builder, kind_fn, &[failure.into()], "ask.crash.kind")?
            .into_int_value();
        self.emit_failure_info(info_ty, info, failure, kind)?;
        let info = self.load_value(info, info_layout, "ask.crash.value")?;
        let err_tag = self.module.variant_glue[glue_id.0 as usize]
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultErr)
            .ok_or_else(|| {
                CodegenError::FailClosed("ask error result lacks Result.Err role".into())
            })?;
        self.write_ask_error_payload(out, glue_id, err_tag, error_glue, trapped_tag, info)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish trapped ask error")?;
        self.builder.position_at_end(refused);
        let refused_tag = error_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ActorErrorRefused)
            .ok_or_else(|| CodegenError::FailClosed("ActorError lacks its refused role".into()))?;
        let reason = self.emit_refusal_reason(failure)?;
        self.write_ask_error_payload(out, glue_id, err_tag, error_glue, refused_tag, reason)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish refused ask error")?;
        self.builder.position_at_end(unit);
        let tag = self
            .builder
            .build_int_z_extend(tag, i32_ty, "ask.error.tag")
            .llvm_ctx("widen the ActorError tag")?;
        let error_value = self.actor_unit_variant(error_ty, tag)?;
        self.write_variant_value(out, err_tag, &[error_value], glue_id)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish ask error")?;
        self.builder.position_at_end(unknown);
        let abort =
            get_or_declare_external(self.llvm, "abort", self.ctx.void_type().fn_type(&[], false))?;
        self.builder
            .build_call(abort, &[], "")
            .llvm_ctx("refuse an undefined ask status")?;
        self.builder
            .build_unreachable()
            .llvm_ctx("end an undefined ask status")?;
        Ok(())
    }

    /// The `ActorError` tag for each runtime ask status, indexed by status
    /// code; statuses without a public role hold `ASK_TAG_NONE`. One constant
    /// table per `ActorError` shape.
    fn ask_error_tags(
        &self,
        error_glue: &PhysicalVariantGlue,
    ) -> CodegenResult<(PointerValue<'ctx>, u32)> {
        use hew_runtime::internal::types::AskError;
        let len = AskError::ALL
            .iter()
            .map(|status| *status as u32)
            .max()
            .map_or(0, |max| max + 1);
        let name = format!("__hew_ask_error_tags_{}", error_glue.id.0);
        if let Some(table) = self.llvm.get_global(&name) {
            return Ok((table.as_pointer_value(), len));
        }
        let i8_ty = self.ctx.i8_type();
        let mut tags = vec![i8_ty.const_int(ASK_TAG_NONE, false); len as usize];
        for status in AskError::ALL {
            let Some(role) = status.public_role() else {
                continue;
            };
            let tag = error_glue
                .runtime_tag(actor_error_variant_role(role))
                .ok_or_else(|| {
                    CodegenError::FailClosed(format!("ActorError lacks the {role:?} role"))
                })?;
            if u64::from(tag) >= ASK_TAG_NONE {
                return Err(CodegenError::FailClosed(
                    "ActorError tag exceeds the ask tag table".into(),
                ));
            }
            tags[status as usize] = i8_ty.const_int(u64::from(tag), false);
        }
        let table = self.llvm.add_global(i8_ty.array_type(len), None, &name);
        table.set_initializer(&i8_ty.const_array(&tags));
        table.set_constant(true);
        table.set_linkage(Linkage::Private);
        table.set_unnamed_addr(true);
        Ok((table.as_pointer_value(), len))
    }

    /// Unwrap a `fails` handler's `Result<R, E>` reply into the call envelope:
    /// `Ok(r)` is the call's own `Ok`, and `Err(e)` is `ActorError.Failed(e)`.
    fn emit_declared_failure_reply(
        &self,
        out: PointerValue<'ctx>,
        reply: PointerValue<'ctx>,
        reply_ty: &ResolvedTy,
        error_ty: &ResolvedTy,
        glue_id: hew_mir::physical::PhysicalVariantId,
        done: inkwell::basic_block::BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let error_glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *error_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("the call envelope lacks its variant recipe".into())
            })?;
        let wire_glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *reply_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("declared reply lacks its Result variant recipe".into())
            })?;
        let wire_ok = wire_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultOk)
            .ok_or_else(|| {
                CodegenError::FailClosed("declared reply lacks Result.Ok role".into())
            })?;
        let wire_err = wire_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultErr)
            .ok_or_else(|| {
                CodegenError::FailClosed("declared reply lacks Result.Err role".into())
            })?;
        let call_glue = &self.module.variant_glue[glue_id.0 as usize];
        let call_ok = call_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultOk)
            .ok_or_else(|| CodegenError::FailClosed("call envelope lacks Result.Ok role".into()))?;
        let call_err = call_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultErr)
            .ok_or_else(|| {
                CodegenError::FailClosed("call envelope lacks Result.Err role".into())
            })?;
        let failed_tag = error_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ActorErrorFailed)
            .ok_or_else(|| {
                CodegenError::FailClosed("ActorError lacks its Failed runtime role".into())
            })?;
        let wire_layout = self.variant_layout(reply_ty)?;
        let object = self.variant_object_ptr(reply, wire_layout)?;
        let tag = self.load_variant_tag(object, wire_layout)?;
        let replied = self.ctx.append_basic_block(self.value, "ask.reply.ok");
        let failed = self.ctx.append_basic_block(self.value, "ask.reply.failed");
        let is_ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                tag,
                tag.get_type().const_int(u64::from(wire_ok), false),
                "ask.reply.declared",
            )
            .llvm_ctx("classify a declared handler failure")?;
        self.builder
            .build_conditional_branch(is_ok, replied, failed)
            .llvm_ctx("select the declared reply arm")?;
        for (block, wire_variant, call_variant, is_ok_arm) in [
            (replied, wire_ok as usize, call_ok, true),
            (failed, wire_err as usize, call_err, false),
        ] {
            self.builder.position_at_end(block);
            let payload_ty =
                llvm_type(self.ctx, &wire_layout.variants[wire_variant].repr)?.into_struct_type();
            let payload = self
                .builder
                .build_load(
                    payload_ty,
                    self.variant_payload_ptr(object, wire_layout)?,
                    "ask.reply.payload",
                )
                .llvm_ctx("read the declared reply payload")?
                .into_struct_value();
            let field = self
                .builder
                .build_extract_value(payload, 0, "ask.reply.field")
                .llvm_ctx("take the declared reply field")?;
            if is_ok_arm {
                self.write_variant_value(out, call_variant, &[field], glue_id)?;
            } else {
                self.write_ask_error_payload(
                    out,
                    glue_id,
                    call_variant,
                    error_glue,
                    failed_tag,
                    field,
                )?;
            }
            self.builder
                .build_unconditional_branch(done)
                .llvm_ctx("finish the declared reply arm")?;
        }
        Ok(())
    }
}

/// An `ActorError` tag table entry for a status that names no variant.
const ASK_TAG_NONE: u64 = 0xFF;

/// The SIR role naming the std `ActorError` variant a runtime role reports.
pub(super) const fn actor_error_variant_role(
    role: hew_runtime::internal::types::ActorErrorRole,
) -> hew_mir::RuntimeVariantRole {
    use hew_mir::RuntimeVariantRole as Variant;
    use hew_runtime::internal::types::ActorErrorRole as Role;
    match role {
        Role::Trapped => Variant::ActorErrorTrapped,
        Role::Refused => Variant::ActorErrorRefused,
        Role::Dead => Variant::ActorErrorDead,
        Role::Restarting => Variant::ActorErrorRestarting,
        Role::Full => Variant::ActorErrorFull,
        Role::TimedOut => Variant::ActorErrorTimedOut,
        Role::NodeNotRunning => Variant::ActorErrorNodeNotRunning,
        Role::RoutingFailed => Variant::ActorErrorRoutingFailed,
        Role::EncodeFailed => Variant::ActorErrorEncodeFailed,
        Role::MessageTooLarge => Variant::ActorErrorMessageTooLarge,
        Role::ConnectionDropped => Variant::ActorErrorConnectionDropped,
        Role::Partition => Variant::ActorErrorPartition,
    }
}

#[cfg(test)]
mod actor_error_role_tests {
    use hew_runtime::internal::types::AskError;

    /// Every runtime ask failure reaches the `ActorError` role of the same
    /// name; SIR then joins that role to the std variant by name, so the tag
    /// follows the declaration rather than a position.
    #[test]
    fn every_ask_failure_selects_its_named_actor_error_role() {
        for status in AskError::ALL {
            let Some(role) = status.public_role() else {
                assert_eq!(status, AskError::None, "only success has no role");
                continue;
            };
            assert_eq!(
                format!("{:?}", super::actor_error_variant_role(role)),
                format!("ActorError{role:?}"),
                "{status:?} drifted from its ActorError role"
            );
        }
    }
}
