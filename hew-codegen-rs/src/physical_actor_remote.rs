//! Authenticated service acquisition and completion of owned peer operations.

use super::*;

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    fn emit_remote_operation(
        &self,
        operation: PointerValue<'ctx>,
        reply_ty: &ResolvedTy,
        result: StorageId,
        normal: &PhysicalEdge,
        cancel: &PhysicalEdge,
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("remote operation requires a resumable invocation".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let i32_ty = self.ctx.i32_type();
        let reply_layout = (*reply_ty != ResolvedTy::Unit)
            .then(|| {
                self.module.target.layout(reply_ty).ok_or_else(|| {
                    CodegenError::FailClosed("remote reply lacks target layout".into())
                })
            })
            .transpose()?;
        let poll = self.ctx.append_basic_block(self.value, "remote.poll");
        let inspect = self.ctx.append_basic_block(self.value, "remote.inspect");
        let pending = self.ctx.append_basic_block(self.value, "remote.pending");
        let completed = self.ctx.append_basic_block(self.value, "remote.completed");
        let cancelled = self.ctx.append_basic_block(self.value, "remote.cancelled");
        let destroyed = self.ctx.append_basic_block(self.value, "remote.destroyed");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll remote reply")?;
        self.builder.position_at_end(poll);
        let cancelling = self.state_value("hew_coro_state_is_cancelled", frame.state)?;
        let cancelling = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                cancelling,
                i32_ty.const_zero(),
                "remote.cancel.requested",
            )
            .llvm_ctx("inspect remote cancellation")?;
        self.builder
            .build_conditional_branch(cancelling, cancelled, inspect)
            .llvm_ctx("select remote cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_remote_call_poll", operation)?;
        let waiting = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                i32_ty.const_all_ones(),
                "remote.waiting",
            )
            .llvm_ctx("inspect remote readiness")?;
        self.builder
            .build_conditional_branch(waiting, pending, completed)
            .llvm_ctx("select remote readiness")?;
        self.builder.position_at_end(pending);
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Reply),
            poll,
            destroyed,
        )?;
        self.builder.position_at_end(destroyed);
        self.builder
            .build_unconditional_branch(cancelled)
            .llvm_ctx("abandon destroyed remote call")?;

        self.builder.position_at_end(completed);
        let reply = reply_layout
            .map(|layout| {
                let entry = self.ctx.create_builder();
                let block = self.value.get_first_basic_block().unwrap();
                if let Some(first) = block.get_first_instruction() {
                    entry.position_before(&first);
                } else {
                    entry.position_at_end(block);
                }
                entry
                    .build_alloca(llvm_type(self.ctx, &layout.repr)?, "remote.reply")
                    .llvm_ctx("allocate remote reply")
            })
            .transpose()?;
        let take = get_or_declare_external(
            self.llvm,
            "hew_remote_call_take",
            i32_ty.fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        let status = call_value(
            &self.builder,
            take,
            &[operation.into(), reply.unwrap_or(ptr.const_null()).into()],
            "remote.outcome",
        )?
        .into_int_value();
        let failure_fn = get_or_declare_external(
            self.llvm,
            "hew_remote_call_failure",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let failure = call_value(
            &self.builder,
            failure_fn,
            &[operation.into()],
            "remote.failure",
        )?
        .into_pointer_value();
        if matches!(&self.storage(result)?.ty, ResolvedTy::Named {args, ..} if args.get(1).is_some_and(|error| error.is_builtin(hew_types::BuiltinType::LookupError)))
        {
            self.emit_lookup_result(result, status, reply.expect("lookup returns a handle"))?;
        } else {
            self.emit_ask_result(result, status, reply, reply_ty, Some(failure))?;
        }
        // Both exits converge on one release of the call.
        let mut join = self.exit_join("remote.release");
        self.leave(&mut join, suspend::EXIT_NORMAL)?;
        self.builder.position_at_end(cancelled);
        self.initialize_cancellation_fault()?;
        self.leave(&mut join, suspend::EXIT_CANCEL)?;
        let selected = self.enter_join(&join)?;
        let free = get_or_declare_external(
            self.llvm,
            "hew_remote_call_free",
            self.ctx.void_type().fn_type(&[ptr.into()], false),
        )?;
        self.builder
            .build_call(free, &[operation.into()], "")
            .llvm_ctx("release remote operation")?;
        // Every remote failure is a typed `Err`; no fault reaches `unwind`.
        let _ = unwind;
        let ([normal_block], cancel_block) = self.dispatch_exits(
            selected,
            [(suspend::EXIT_NORMAL, "remote.normal")],
            "remote.cancel",
        )?;
        self.builder.position_at_end(normal_block);
        self.emit_result_edge(Some(result), normal)?;
        self.builder.position_at_end(cancel_block);
        self.emit_edge(cancel)
    }

    /// Acquire an authenticated export or import for the checked actor interface.
    #[expect(
        clippy::too_many_arguments,
        reason = "one typed service acquisition and its continuations"
    )]
    pub(in crate::physical) fn emit_service_acquire(
        &self,
        actor: ActorId,
        acquisition: hew_types::runtime_call::ServiceOp,
        args: &[ArgumentTransfer],
        result: StorageId,
        normal: &PhysicalEdge,
        cancel: &PhysicalEdge,
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("service acquisition requires an invocation".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let descriptor =
            self.module.actors.get(actor.0 as usize).ok_or_else(|| {
                CodegenError::FailClosed("service acquisition lacks actor".into())
            })?;

        let source = |index: usize| {
            args.get(index)
                .and_then(|argument| match argument {
                    ArgumentTransfer::Borrow(id) => Some(*id),
                    _ => None,
                })
                .ok_or_else(|| {
                    CodegenError::FailClosed("service acquisition lacks borrowed input".into())
                })
        };
        let waker = call_value(
            &self.builder,
            get_or_declare_external(
                self.llvm,
                "hew_coro_state_waker",
                ptr.fn_type(&[ptr.into()], false),
            )?,
            &[frame.state.into()],
            "service.waker",
        )?;
        let operation = if acquisition == hew_types::runtime_call::ServiceOp::Lookup {
            let actor = self.publication_actor(&descriptor.handle_ty)?;
            let (interface, len) = if actor.admits_service(false) {
                actor_codec::service_descriptor(self.ctx, self.llvm, actor)?
            } else {
                (ptr.const_null(), 0)
            };
            let start = get_or_declare_external(
                self.llvm,
                "hew_node_lookup_new",
                ptr.fn_type(
                    &[
                        ptr.into(),
                        self.ctx.i32_type().into(),
                        ptr.into(),
                        size_ty.into(),
                        self.ctx.i64_type().into(),
                        ptr.into(),
                    ],
                    false,
                ),
            )?;
            call_value(
                &self.builder,
                start,
                &[
                    self.load(source(0)?, "lookup.name")?.into(),
                    self.ctx
                        .i32_type()
                        .const_int(u64::from(actor.id.0), false)
                        .into(),
                    interface.into(),
                    size_ty.const_int(len, false).into(),
                    self.request_deadline()?.into(),
                    waker.into(),
                ],
                "lookup.operation",
            )?
            .into_pointer_value()
        } else {
            let export = acquisition == hew_types::runtime_call::ServiceOp::Export;
            let (interface, len) =
                actor_codec::service_descriptor(self.ctx, self.llvm, descriptor)?;
            let start = get_or_declare_external(
                self.llvm,
                "hew_service_acquire_new",
                ptr.fn_type(
                    &[
                        ptr.into(),
                        self.ctx.i64_type().into(),
                        ptr.into(),
                        size_ty.into(),
                        self.ctx.bool_type().into(),
                        self.ctx.i64_type().into(),
                        ptr.into(),
                    ],
                    false,
                ),
            )?;
            call_value(
                &self.builder,
                start,
                &[
                    self.load(source(0)?, "service.peer")?.into(),
                    if export {
                        self.load(source(1)?, "service.target")?.into()
                    } else {
                        self.ctx.i64_type().const_zero().into()
                    },
                    interface.into(),
                    size_ty.const_int(len, false).into(),
                    self.ctx
                        .bool_type()
                        .const_int(u64::from(export), false)
                        .into(),
                    self.request_deadline()?.into(),
                    waker.into(),
                ],
                "service.operation",
            )?
            .into_pointer_value()
        };
        let ResolvedTy::Named { args, .. } = &self.storage(result)?.ty else {
            return Err(CodegenError::FailClosed(
                "service acquisition lacks Result".into(),
            ));
        };
        let reply_ty = args.first().ok_or_else(|| {
            CodegenError::FailClosed("service acquisition lacks success type".into())
        })?;
        self.emit_remote_operation(operation, reply_ty, result, normal, cancel, unwind)
    }
}
