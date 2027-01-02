//! Bounded element pipes between a stream producer turn and its consumer.

use super::*;

fn pipe_descriptor_symbol(callable: CallableId, stream: StorageId) -> String {
    format!("__hew_stream_pipe_{}_{}_elem", callable.0, stream.0)
}

fn stream_descriptor_symbol(callable: CallableId, block: BlockId) -> String {
    format!("__hew_stream_{}_{}_elem", callable.0, block.0)
}

fn codec_descriptor_symbol(callable: CallableId, storage: StorageId) -> String {
    format!("__hew_stream_codec_{}_{}_owner", callable.0, storage.0)
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    /// Producers, consumers and queued-value cleanup use the same typed witness.
    pub(super) fn emit_stream_descriptors(&self) -> CodegenResult<()> {
        for function in &self.module.functions {
            for block in &function.blocks {
                for operation in block.operations() {
                    if let PhysicalOp::StreamPipe {
                        stream, element, ..
                    } = operation
                    {
                        self.emit_value_descriptor(
                            &pipe_descriptor_symbol(function.callable, *stream),
                            element,
                        )?;
                    }
                }
                if let PhysicalTerminator::StreamNext {
                    element, transport, ..
                } = &block.terminator
                {
                    if let Some(bytes) = transport {
                        self.emit_value_descriptor(
                            &format!(
                                "{}_bytes",
                                stream_descriptor_symbol(function.callable, block.id)
                            ),
                            bytes,
                        )?;
                    }
                    self.emit_value_descriptor(
                        &stream_descriptor_symbol(function.callable, block.id),
                        element,
                    )?;
                }
                if let PhysicalTerminator::StreamSend { element, .. } = &block.terminator {
                    self.emit_value_descriptor(
                        &stream_descriptor_symbol(function.callable, block.id),
                        element,
                    )?;
                }
                if let PhysicalTerminator::StreamSend { sink, receiver, .. } = &block.terminator {
                    self.emit_value_descriptor(
                        &codec_descriptor_symbol(function.callable, argument_source(sink)),
                        receiver,
                    )?;
                }
                if let PhysicalTerminator::RuntimeCall { action, args, .. } = &block.terminator {
                    if matches!(
                        action.family,
                        RuntimeCallFamily::StreamFromGenerator
                            | RuntimeCallFamily::SinkFromEncoder
                            | RuntimeCallFamily::SinkClone
                    ) {
                        for (argument, recipe) in args.iter().zip(args.value_witnesses()) {
                            self.emit_value_descriptor(
                                &codec_descriptor_symbol(
                                    function.callable,
                                    argument_source(argument),
                                ),
                                recipe,
                            )?;
                        }
                    }
                }
            }
        }
        Ok(())
    }
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn emit_stream_codec_make(
        &self,
        family: RuntimeCallFamily,
        arguments: &[ArgumentTransfer],
        result: StorageId,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let index = usize::from(family == RuntimeCallFamily::SinkFromEncoder);
        let source = argument_source(&arguments[index]);
        let witness = self
            .llvm
            .get_global(&codec_descriptor_symbol(self.function.callable, source))
            .ok_or_else(|| {
                CodegenError::FailClosed("stream codec owner lacks its value descriptor".into())
            })?
            .as_pointer_value();
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let mut inputs = Vec::new();
        if index == 1 {
            inputs.push(
                self.load(argument_source(&arguments[0]), "codec.sink")?
                    .into(),
            );
            inputs.push(self.slots[source.0 as usize].into());
        } else {
            inputs.push(self.load(source, "codec.generator")?.into());
        }
        if index == 1 {
            let sink_witness = self
                .llvm
                .get_global(&codec_descriptor_symbol(
                    self.function.callable,
                    argument_source(&arguments[0]),
                ))
                .ok_or_else(|| {
                    CodegenError::FailClosed(
                        "framed sink lacks its underlying value descriptor".into(),
                    )
                })?;
            inputs.push(sink_witness.as_pointer_value().into());
        }
        inputs.push(witness.into());
        let checked = matches!(
            family,
            RuntimeCallFamily::StreamFromGenerator
                | RuntimeCallFamily::SinkClone
                | RuntimeCallFamily::SinkFromEncoder
        );
        let status = if checked {
            let status = self
                .value_emitter()
                .entry_scratch(self.ctx.i32_type().into(), "sink.status")?;
            inputs.push(status.into());
            Some(status)
        } else {
            None
        };
        let function = get_or_declare_external(
            self.llvm,
            if family == RuntimeCallFamily::SinkClone {
                "hew_sink_clone_checked"
            } else {
                family.c_symbol()
            },
            pointer.fn_type(&vec![pointer.into(); inputs.len()], false),
        )?;
        let value = suspend::call_value(&self.builder, function, &inputs, "stream.codec")?;
        if let Some(status) = status {
            let status = self
                .builder
                .build_load(self.ctx.i32_type(), status, "sink.status")
                .llvm_ctx("read checked Sink construction")?
                .into_int_value();
            self.check_budget_status(
                status,
                failure.ok_or_else(|| {
                    CodegenError::FailClosed("checked Sink construction lacks cleanup".into())
                })?,
            )?;
        }
        for transfer in arguments {
            if let ArgumentTransfer::Move(source) = transfer {
                self.clear_owned(*source)?;
            }
        }
        self.store(result, value)
    }

    pub(super) fn emit_stream_pipe_pair(
        &self,
        capacity: StorageId,
        result: StorageId,
    ) -> CodegenResult<()> {
        let ResolvedTy::Tuple(halves) = &self.storage(result)?.ty else {
            return Err(CodegenError::FailClosed(
                "pipe result lacks typed endpoints".into(),
            ));
        };
        let [sink, stream, ResolvedTy::Bool] = halves.as_slice() else {
            return Err(CodegenError::FailClosed(
                "pipe result lacks two endpoints".into(),
            ));
        };
        let element = hew_mir::physical::pipe_parts(stream, sink).ok_or_else(|| {
            CodegenError::FailClosed("pipe endpoint element types disagree".into())
        })?;
        let witness = self.managed_value_layout(element)?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let sink_out = self
            .value_emitter()
            .entry_scratch(pointer.into(), "pipe.sink")?;
        let make = get_or_declare_external(
            self.llvm,
            "hew_stream_pipe_native",
            pointer.fn_type(
                &[self.ctx.i64_type().into(), pointer.into(), pointer.into()],
                false,
            ),
        )?;
        let input = suspend::call_value(
            &self.builder,
            make,
            &[
                self.load(capacity, "pipe.capacity")?.into(),
                witness.into(),
                sink_out.into(),
            ],
            "pipe.stream",
        )?;
        let output = self
            .builder
            .build_load(pointer, sink_out, "pipe.sink")
            .llvm_ctx("load typed pipe sink")?;
        let pair = llvm_type(self.ctx, &self.slot_layout(result)?.repr)?
            .into_struct_type()
            .const_zero();
        let pair = self
            .builder
            .build_insert_value(pair, output, 0, "pipe.sink.field")
            .llvm_ctx("initialize pipe sink")?
            .into_struct_value();
        let pair = self
            .builder
            .build_insert_value(pair, input, 1, "pipe.stream.field")
            .llvm_ctx("initialize pipe stream")?;
        let valid = self
            .builder
            .build_is_not_null(input.into_pointer_value(), "pipe.valid")
            .llvm_ctx("inspect typed pipe allocation")?;
        let valid = self
            .builder
            .build_int_z_extend(valid, self.ctx.i8_type(), "pipe.valid.byte")
            .llvm_ctx("materialize source bool representation")?;
        let pair = self
            .builder
            .build_insert_value(pair.into_struct_value(), valid, 2, "pipe.valid.field")
            .llvm_ctx("initialize pipe allocation status")?;
        self.store(result, pair.into_struct_value().into())
    }

    pub(super) fn emit_stream_pipe(
        &self,
        capacity: u32,
        stream: StorageId,
        sink: StorageId,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let witness = self
            .llvm
            .get_global(&pipe_descriptor_symbol(self.function.callable, stream))
            .ok_or_else(|| CodegenError::FailClosed("stream pipe witness was not emitted".into()))?
            .as_pointer_value();
        let sink_out = self
            .value_emitter()
            .entry_scratch(pointer.into(), "stream.sink.out")?;
        let make = get_or_declare_external(
            self.llvm,
            "hew_stream_pipe_native",
            pointer.fn_type(
                &[self.ctx.i64_type().into(), pointer.into(), pointer.into()],
                false,
            ),
        )?;
        let handle = suspend::call_value(
            &self.builder,
            make,
            &[
                self.ctx
                    .i64_type()
                    .const_int(u64::from(capacity), false)
                    .into(),
                witness.into(),
                sink_out.into(),
            ],
            "stream.pipe",
        )?;
        self.store(stream, handle)?;
        let sink_handle = self
            .builder
            .build_load(pointer, sink_out, "stream.sink")
            .llvm_ctx("load pipe sink half")?;
        self.store(sink, sink_handle)
    }

    /// The wait a stream operation being emitted polls with: the resumable
    /// body's frame, or the stack wait it began.
    fn stream_wait(&self) -> CodegenResult<suspend::Wait<'_, 'ctx>> {
        match (&self.frame, self.stack_wait.get()) {
            (Some(frame), _) => Ok(suspend::Wait::Frame(frame)),
            (None, Some(state)) => Ok(suspend::Wait::Stack(state)),
            (None, None) => Err(CodegenError::FailClosed(
                "stream operation requires an invocation state".into(),
            )),
        }
    }

    /// Whether the stream operation's invocation is cancelled. An ordinary
    /// function that has not begun a wait asks the runtime for the
    /// invocation it runs for.
    fn stream_cancelled(&self, name: &str) -> CodegenResult<IntValue<'ctx>> {
        let status = match (&self.frame, self.stack_wait.get()) {
            (Some(frame), _) => self.state_value("hew_coro_state_is_cancelled", frame.state)?,
            (None, Some(state)) => self.state_value("hew_coro_state_is_cancelled", state)?,
            (None, None) => {
                let cancelled = get_or_declare_external(
                    self.llvm,
                    "hew_stackful_cancelled",
                    self.ctx.i32_type().fn_type(&[], false),
                )?;
                suspend::call_value(&self.builder, cancelled, &[], "stream.cancelled")?
                    .into_int_value()
            }
        };
        self.builder
            .build_int_compare(
                IntPredicate::NE,
                status,
                self.ctx.i32_type().const_zero(),
                name,
            )
            .llvm_ctx("observe stream peer cancellation")
    }

    fn stream_witness(&self, block: BlockId) -> CodegenResult<PointerValue<'ctx>> {
        self.llvm
            .get_global(&stream_descriptor_symbol(self.function.callable, block))
            .map(|global| global.as_pointer_value())
            .ok_or_else(|| {
                CodegenError::FailClosed("stream element witness was not emitted".into())
            })
    }

    fn drain_stream(
        &self,
        request: PointerValue<'ctx>,
        waker: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let wait = self.stream_wait()?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let poll = self.ctx.append_basic_block(self.value, "stream.drain.poll");
        let pending = self
            .ctx
            .append_basic_block(self.value, "stream.drain.pending");
        let drained = self.ctx.append_basic_block(self.value, "stream.drained");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll stream quiescence")?;
        self.builder.position_at_end(poll);
        let status = get_or_declare_external(
            self.llvm,
            "hew_stream_cleanup_status_native",
            self.ctx.i32_type().fn_type(&[pointer.into(); 2], false),
        )?;
        let ready = suspend::call_value(
            &self.builder,
            status,
            &[request.into(), waker.into()],
            "stream.quiescent",
        )?
        .into_int_value();
        let ready = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                ready,
                self.ctx.i32_type().const_zero(),
                "stream.drain.ready",
            )
            .llvm_ctx("check stream quiescence")?;
        self.builder
            .build_conditional_branch(ready, drained, pending)
            .llvm_ctx("wait for stream producer release")?;
        self.builder.position_at_end(pending);
        self.wait_here(wait, TurnWait::Named(HewTurnWait::Stream), poll)?;
        self.builder.position_at_end(drained);
        Ok(())
    }

    /// A failed receive or send traps with the runtime's diagnostic - the
    /// faulted pipe or the I/O error - rather than a bare code.
    fn initialize_stream_fault(&self, request: PointerValue<'ctx>) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let fault = get_or_declare_external(
            self.llvm,
            "hew_stream_operation_fault_native",
            pointer.fn_type(&[pointer.into()], false),
        )?;
        let fault = suspend::call_value(&self.builder, fault, &[request.into()], "stream.fault")?;
        let code = self.state_value("hew_fault_code", fault.into_pointer_value())?;
        self.store_active_fault_value(fault, code)
    }

    fn finish_stream(
        &self,
        request: PointerValue<'ctx>,
        waker: PointerValue<'ctx>,
        cancelled: inkwell::basic_block::BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        self.drain_stream(request, waker)?;
        let ready = self
            .ctx
            .append_basic_block(self.value, "stream.result.ready");
        let stopping = self.stream_cancelled("stream.cancel.after.drain")?;
        self.builder
            .build_conditional_branch(stopping, cancelled, ready)
            .llvm_ctx("admit stream result after drain")?;
        self.builder.position_at_end(ready);
        Ok(())
    }

    /// `try_recv()` over a stream: one take that doesn't wait. It resumes with
    /// `Some` when an element was written and `None` when the stream is empty
    /// or finished. While a generator computes its next item, the reader gives
    /// way with it and asks again.
    #[allow(
        clippy::too_many_arguments,
        reason = "the take names its handle, slot, element layout, witness and both result halves"
    )]
    fn emit_stream_try_next(
        &self,
        handle: BasicValueEnum<'ctx>,
        slot: PointerValue<'ctx>,
        element: &PhysicalLayout,
        witness: PointerValue<'ctx>,
        result: StorageId,
        option: PhysicalVariantId,
        content: PointerValue<'ctx>,
        normal: &PhysicalEdge,
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let fault_out = self
            .value_emitter()
            .entry_scratch(pointer.into(), "stream.try_next.fault")?;
        let mut args = vec![handle.into(), slot.into(), witness.into(), fault_out.into()];
        let symbol = if content.is_null() {
            "hew_stream_try_next_layout"
        } else {
            args.push(content.into());
            "hew_stream_try_read_native"
        };
        let take = get_or_declare_external(
            self.llvm,
            symbol,
            self.ctx
                .i32_type()
                .fn_type(&vec![pointer.into(); args.len()], false),
        )?;
        let ask = self
            .ctx
            .append_basic_block(self.value, "stream.try_next.ask");
        self.builder
            .build_unconditional_branch(ask)
            .llvm_ctx("ask for a stream element")?;
        self.builder.position_at_end(ask);
        let status = suspend::call_value(&self.builder, take, &args, "stream.try_next.status")?
            .into_int_value();
        let fault = self
            .builder
            .build_load(pointer, fault_out, "stream.try_next.failure")
            .llvm_ctx("read generator poll fault")?
            .into_pointer_value();
        let faulted = self
            .builder
            .build_is_not_null(fault, "stream.try_next.faulted")
            .llvm_ctx("observe generator poll fault")?;
        let failed = self
            .ctx
            .append_basic_block(self.value, "stream.try_next.failed");
        let ready = self
            .ctx
            .append_basic_block(self.value, "stream.try_next.ready");
        self.builder
            .build_conditional_branch(faulted, failed, ready)
            .llvm_ctx("dispatch generator poll fault")?;
        self.builder.position_at_end(failed);
        let code = self.state_value("hew_fault_code", fault)?;
        self.store_active_fault_value(fault.into(), code)?;
        self.emit_edge(unwind)?;
        self.builder.position_at_end(ready);
        let some = self
            .ctx
            .append_basic_block(self.value, "stream.try_next.some");
        let none = self
            .ctx
            .append_basic_block(self.value, "stream.try_next.none");
        let computing = self
            .ctx
            .append_basic_block(self.value, "stream.try_next.computing");
        self.builder
            .build_switch(
                status,
                some,
                &[
                    (self.ctx.i32_type().const_zero(), none),
                    (self.ctx.i32_type().const_all_ones(), computing),
                ],
            )
            .llvm_ctx("dispatch non-parking stream receive outcome")?;
        self.builder.position_at_end(computing);
        let wait = self.begin_wait()?;
        self.free_handle("hew_coro_state_give_way", wait.state())?;
        let resumed = self
            .ctx
            .append_basic_block(self.value, "stream.try_next.resumed");
        self.wait_here(wait, TurnWait::Unchanged, resumed)?;
        self.builder.position_at_end(resumed);
        self.free_handle("hew_coro_state_go_on", wait.state())?;
        // The body observes a cancellation of its reader, so the next ask
        // reports one.
        wait.end(self)?;
        self.stack_wait.set(None);
        self.builder
            .build_unconditional_branch(ask)
            .llvm_ctx("ask for the element again")?;
        self.builder.position_at_end(some);
        if !content.is_null() {
            self.wrap_transport_item(slot, option, status)?;
        }
        let value = self
            .value_emitter()
            .load_value(slot, element, "stream.element")?;
        self.write_variant_value(self.slots[result.0 as usize], 0, &[value], option)?;
        self.set_place_initialized(result, true)?;
        self.emit_edge(normal)?;
        self.builder.position_at_end(none);
        self.write_variant_value(self.slots[result.0 as usize], 1, &[], option)?;
        self.set_place_initialized(result, true)?;
        self.emit_edge(normal)
    }

    /// Complete ready pipe receives before allocating parked-operation state.
    /// Pending pipes and other backings continue through the native lifecycle.
    fn emit_stream_ready(
        &self,
        block: &PhysicalBlock,
        handle: BasicValueEnum<'ctx>,
        slot: PointerValue<'ctx>,
        element: &PhysicalLayout,
        witness: PointerValue<'ctx>,
        option: PhysicalVariantId,
    ) -> CodegenResult<()> {
        let PhysicalTerminator::StreamNext {
            element: recipe,
            result,
            normal,
            cancel,
            unwind,
            ..
        } = &block.terminator
        else {
            unreachable!("ready receive belongs to StreamNext")
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let start = self.ctx.append_basic_block(self.value, "stream.next.start");
        let probe = self
            .ctx
            .append_basic_block(self.value, "stream.next.ready.probe");
        let completed = self
            .ctx
            .append_basic_block(self.value, "stream.next.ready.completed");
        let stopping = self
            .ctx
            .append_basic_block(self.value, "stream.next.ready.cancel");
        let admitted = self
            .ctx
            .append_basic_block(self.value, "stream.next.ready.admitted");
        let some = self
            .ctx
            .append_basic_block(self.value, "stream.next.ready.some");
        let none = self
            .ctx
            .append_basic_block(self.value, "stream.next.ready.none");
        let failed = self
            .ctx
            .append_basic_block(self.value, "stream.next.ready.failed");
        let cancelled = self.stream_cancelled("stream.ready.cancelled.before")?;
        self.builder
            .build_conditional_branch(cancelled, start, probe)
            .llvm_ctx("preserve cancellation before receive")?;
        self.builder.position_at_end(probe);
        let fault_out = self
            .value_emitter()
            .entry_scratch(pointer.into(), "stream.ready.fault")?;
        let parent = self
            .frame
            .as_ref()
            .map_or_else(|| pointer.const_null(), |frame| frame.state);
        let read = get_or_declare_external(
            self.llvm,
            "hew_stream_read_ready_native",
            self.ctx.i32_type().fn_type(&[pointer.into(); 5], false),
        )?;
        let status = suspend::call_value(
            &self.builder,
            read,
            &[
                handle.into(),
                witness.into(),
                slot.into(),
                fault_out.into(),
                parent.into(),
            ],
            "stream.ready.status",
        )?
        .into_int_value();
        let pending = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "stream.ready.pending",
            )
            .llvm_ctx("test immediate receive completion")?;
        self.builder
            .build_conditional_branch(pending, start, completed)
            .llvm_ctx("select parked receive lifecycle")?;
        self.builder.position_at_end(completed);
        let fault = self
            .builder
            .build_load(pointer, fault_out, "stream.ready.fault.value")
            .llvm_ctx("load ready receive fault")?;
        let cancelled = self.stream_cancelled("stream.ready.cancelled.after")?;
        self.builder
            .build_conditional_branch(cancelled, stopping, admitted)
            .llvm_ctx("admit ready receive after cancellation check")?;
        self.builder.position_at_end(stopping);
        // An ordinary function classifies the cancellation with a wait state
        // made only on this cold path.
        let classify = self.begin_wait()?;
        self.initialize_cancellation_fault()?;
        classify.end(self)?;
        self.stack_wait.set(None);
        let drop_fault = get_or_declare_external(
            self.llvm,
            "hew_fault_drop",
            self.ctx.void_type().fn_type(&[pointer.into()], false),
        )?;
        self.builder
            .build_call(drop_fault, &[fault.into()], "")
            .llvm_ctx("release unobserved ready receive fault")?;
        if let Some(action) = recipe.destroy {
            let release = self
                .ctx
                .append_basic_block(self.value, "stream.next.ready.release");
            let done = self
                .ctx
                .append_basic_block(self.value, "stream.next.ready.released");
            let received = self
                .builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    self.ctx.i32_type().const_int(1, false),
                    "stream.ready.received",
                )
                .llvm_ctx("test cancelled receive ownership")?;
            self.builder
                .build_conditional_branch(received, release, done)
                .llvm_ctx("release only received element ownership")?;
            self.builder.position_at_end(release);
            if let Some(frame) = &self.frame {
                release::slot(&self.value_emitter(), frame, slot, element, action)?;
            } else {
                let value = self
                    .builder
                    .build_load(
                        llvm_type(self.ctx, &element.repr)?,
                        slot,
                        "stream.ready.owner",
                    )
                    .llvm_ctx("load cancelled receive element")?;
                self.release_loaded(value, element, action)?;
            }
            self.builder
                .build_unconditional_branch(done)
                .llvm_ctx("finish cancelled receive release")?;
            self.builder.position_at_end(done);
        }
        self.emit_edge(cancel)?;
        self.builder.position_at_end(admitted);
        self.builder
            .build_switch(
                status,
                failed,
                &[
                    (self.ctx.i32_type().const_int(1, false), some),
                    (self.ctx.i32_type().const_int(2, false), none),
                ],
            )
            .llvm_ctx("dispatch ready pipe receive")?;
        self.builder.position_at_end(some);
        let value = self
            .value_emitter()
            .load_value(slot, element, "stream.element")?;
        self.write_variant_value(self.slots[result.0 as usize], 0, &[value], option)?;
        self.set_place_initialized(*result, true)?;
        self.emit_edge(normal)?;
        self.builder.position_at_end(none);
        self.write_variant_value(self.slots[result.0 as usize], 1, &[], option)?;
        self.set_place_initialized(*result, true)?;
        self.emit_edge(normal)?;
        self.builder.position_at_end(failed);
        let code = self.state_value("hew_fault_code", fault.into_pointer_value())?;
        self.store_active_fault_value(fault, code)?;
        self.emit_edge(unwind)?;
        self.builder.position_at_end(start);
        Ok(())
    }

    pub(super) fn emit_stream_next(&self, block: &PhysicalBlock) -> CodegenResult<()> {
        let PhysicalTerminator::StreamNext {
            park,
            stream,
            transport,
            element,
            result,
            normal,
            cancel,
            unwind,
        } = &block.terminator
        else {
            return Err(CodegenError::FailClosed(
                "stream receive requires its own terminator".into(),
            ));
        };
        let result = *result;
        let park = *park;
        let witness = self.stream_witness(block.id)?;
        let ArgumentTransfer::BorrowMut(stream) = stream else {
            return Err(CodegenError::FailClosed(
                "stream receive requires an exclusive stream".into(),
            ));
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let handle = self.load(*stream, "stream.receiver")?;
        let option = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == self.storage(result).unwrap().ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("stream receive lacks its Option recipe".into())
            })?;
        let element =
            self.module.target.layout(&element.ty).ok_or_else(|| {
                CodegenError::FailClosed("stream element lacks its layout".into())
            })?;
        let element_ty = llvm_type(self.ctx, &element.repr)?;
        let slot = self
            .value_emitter()
            .entry_scratch(element_ty, "stream.element.slot")?;
        let content = if transport.is_some() {
            self.llvm
                .get_global(&format!(
                    "{}_bytes",
                    stream_descriptor_symbol(self.function.callable, block.id)
                ))
                .ok_or_else(|| {
                    CodegenError::FailClosed("stream content witness was not emitted".into())
                })?
                .as_pointer_value()
        } else {
            pointer.const_null()
        };
        if !park {
            return self.emit_stream_try_next(
                handle, slot, element, witness, result, option.id, content, normal, unwind,
            );
        }
        self.emit_stream_ready(block, handle, slot, element, witness, option.id)?;
        // A resumable body suspends its frame; an ordinary function parks
        // the turn's stack on a wait state of its own.
        let wait = self.begin_wait()?;
        let waker = self.task_pointer_call("hew_coro_state_waker", &[wait.state().into()])?;
        let start = get_or_declare_external(
            self.llvm,
            "hew_stream_read_start_native",
            pointer.fn_type(&[pointer.into(); 5], false),
        )?;
        let request = suspend::call_value(
            &self.builder,
            start,
            &[
                handle.into(),
                waker.into(),
                witness.into(),
                wait.state().into(),
                content.into(),
            ],
            "stream.read.operation",
        )?
        .into_pointer_value();
        if let suspend::Wait::Frame(frame) = wait {
            frame.bind_operation(
                self.ctx,
                &self.builder,
                managed::operation_layout(
                    self.ctx,
                    self.target_data,
                    self.llvm,
                    "hew_managed_visit_stream_operation",
                )?,
                request,
            )?;
        }
        let poll = self.ctx.append_basic_block(self.value, "stream.next.poll");
        let inspect = self
            .ctx
            .append_basic_block(self.value, "stream.next.inspect");
        let pending = self.ctx.append_basic_block(self.value, "stream.next.wait");
        let invalid = self
            .ctx
            .append_basic_block(self.value, "stream.next.invalid");
        let some = self.ctx.append_basic_block(self.value, "stream.next.some");
        let none = self.ctx.append_basic_block(self.value, "stream.next.none");
        let failed = self
            .ctx
            .append_basic_block(self.value, "stream.next.failed");
        let cancelled = self
            .ctx
            .append_basic_block(self.value, "stream.next.cancelled");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll stream")?;
        self.builder.position_at_end(poll);
        let closing = self.stream_cancelled("stream.consumer.cancelled")?;
        self.builder
            .build_conditional_branch(closing, cancelled, inspect)
            .llvm_ctx("select stream consumer cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_stream_read_poll_native", request)?;
        self.builder
            .build_switch(
                status,
                failed,
                &[
                    (self.ctx.i32_type().const_zero(), pending),
                    (self.ctx.i32_type().const_int(1, false), some),
                    (self.ctx.i32_type().const_int(2, false), none),
                    (
                        self.ctx.i32_type().const_int(4, false),
                        if transport.is_some() { some } else { failed },
                    ),
                ],
            )
            .llvm_ctx("dispatch stream receive outcome")?;
        self.builder.position_at_end(pending);
        self.wait_here(wait, TurnWait::Named(HewTurnWait::Stream), poll)?;
        self.builder.position_at_end(invalid);
        self.reject_invalid_task_state()?;
        // Every exit converges on one release of the operation; its code
        // then selects the element, the end, the cancel or the unwind edge.
        const SOME: u64 = suspend::EXIT_NORMAL;
        const NONE: u64 = suspend::EXIT_UNWIND + 1;
        let mut join = self.exit_join("stream.next.release");
        self.builder.position_at_end(some);
        self.finish_stream(request, waker, cancelled)?;
        let take = get_or_declare_external(
            self.llvm,
            "hew_stream_read_take_native",
            self.ctx.i32_type().fn_type(&[pointer.into(); 2], false),
        )?;
        let taken = suspend::call_value(
            &self.builder,
            take,
            &[request.into(), slot.into()],
            "stream.read.taken",
        )?
        .into_int_value();
        let accepted = self
            .ctx
            .append_basic_block(self.value, "stream.read.accepted");
        let refused = self
            .ctx
            .append_basic_block(self.value, "stream.read.refused");
        let absent = self
            .ctx
            .append_basic_block(self.value, "stream.read.absent");
        self.builder
            .build_switch(
                taken,
                if transport.is_some() {
                    accepted
                } else {
                    invalid
                },
                &[
                    (self.ctx.i32_type().const_int(1, false), accepted),
                    (self.ctx.i32_type().const_int(3, false), refused),
                    (self.ctx.i32_type().const_zero(), absent),
                ],
            )
            .llvm_ctx("publish only an acquired stream read result")?;
        self.builder.position_at_end(refused);
        self.initialize_stream_fault(request)?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        self.builder.position_at_end(absent);
        self.leave(&mut join, NONE)?;
        self.builder.position_at_end(accepted);
        if transport.is_some() {
            self.wrap_transport_item(slot, option.id, taken)?;
        }
        self.leave(&mut join, SOME)?;
        self.builder.position_at_end(none);
        self.finish_stream(request, waker, cancelled)?;
        self.leave(&mut join, NONE)?;
        self.builder.position_at_end(cancelled);
        self.free_handle("hew_stream_cancel_native", request)?;
        self.drain_stream(request, waker)?;
        self.initialize_cancellation_fault()?;
        self.leave(&mut join, suspend::EXIT_CANCEL)?;
        self.builder.position_at_end(failed);
        self.finish_stream(request, waker, cancelled)?;
        self.initialize_stream_fault(request)?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        let selected = self.enter_join(&join)?;
        self.release_stream_operation(request)?;
        let ([some_block, none_block, cancel_block], unwind_block) = self.dispatch_exits(
            selected,
            [
                (SOME, "stream.next.element"),
                (NONE, "stream.next.end"),
                (suspend::EXIT_CANCEL, "stream.next.cancel"),
            ],
            "stream.next.unwind",
        )?;
        self.builder.position_at_end(some_block);
        let value = self
            .value_emitter()
            .load_value(slot, element, "stream.element")?;
        self.write_variant_value(self.slots[result.0 as usize], 0, &[value], option.id)?;
        self.set_place_initialized(result, true)?;
        wait.end(self)?;
        self.emit_edge(normal)?;
        self.builder.position_at_end(none_block);
        self.write_variant_value(self.slots[result.0 as usize], 1, &[], option.id)?;
        self.set_place_initialized(result, true)?;
        wait.end(self)?;
        self.emit_edge(normal)?;
        self.builder.position_at_end(cancel_block);
        wait.end(self)?;
        self.emit_edge(cancel)?;
        self.builder.position_at_end(unwind_block);
        wait.end(self)?;
        self.emit_edge(unwind)?;
        self.stack_wait.set(None);
        Ok(())
    }

    pub(super) fn emit_stream_send(&self, block: &PhysicalBlock) -> CodegenResult<()> {
        let PhysicalTerminator::StreamSend {
            park,
            sink,
            value,
            normal,
            closed,
            refused,
            committed,
            cancel,
            unwind,
            ..
        } = &block.terminator
        else {
            return Err(CodegenError::FailClosed(
                "stream send requires its own terminator".into(),
            ));
        };
        let witness = self.stream_witness(block.id)?;
        let (ArgumentTransfer::Borrow(sink), ArgumentTransfer::Move(value)) = (sink, value) else {
            return Err(CodegenError::FailClosed(
                "stream send borrows its sink and consumes its element".into(),
            ));
        };
        let handle = self.load(*sink, "stream.sink")?;
        if *park != committed.is_some() {
            return Err(CodegenError::FailClosed(
                "stream send committed slot disagrees with admission".into(),
            ));
        }
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        if *park {
            let probe = self
                .ctx
                .append_basic_block(self.value, "stream.send.ready.probe");
            let accepted = self
                .ctx
                .append_basic_block(self.value, "stream.send.ready.accepted");
            let stopping = self
                .ctx
                .append_basic_block(self.value, "stream.send.ready.cancel");
            let done = self
                .ctx
                .append_basic_block(self.value, "stream.send.ready.done");
            let start = self.ctx.append_basic_block(self.value, "stream.send.start");
            let cancelled = self.stream_cancelled("stream.send.ready.cancelled.before")?;
            self.builder
                .build_conditional_branch(cancelled, start, probe)
                .llvm_ctx("preserve cancellation before send")?;
            self.builder.position_at_end(probe);
            let parent = self
                .frame
                .as_ref()
                .map_or_else(|| pointer.const_null(), |frame| frame.state);
            let write_ready = get_or_declare_external(
                self.llvm,
                "hew_stream_write_ready_native",
                self.ctx.i32_type().fn_type(&[pointer.into(); 4], false),
            )?;
            let status = suspend::call_value(
                &self.builder,
                write_ready,
                &[
                    handle.into(),
                    self.slots[value.0 as usize].into(),
                    witness.into(),
                    parent.into(),
                ],
                "stream.send.ready.status",
            )?
            .into_int_value();
            let ok = self
                .builder
                .build_int_compare(
                    IntPredicate::NE,
                    status,
                    self.ctx.i32_type().const_zero(),
                    "stream.send.ready.ok",
                )
                .llvm_ctx("test immediate send completion")?;
            self.builder
                .build_conditional_branch(ok, accepted, start)
                .llvm_ctx("select parked send lifecycle")?;
            self.builder.position_at_end(accepted);
            self.clear_owned(*value)?;
            let cancelled_after = self.stream_cancelled("stream.send.ready.cancelled.after")?;
            self.builder
                .build_conditional_branch(cancelled_after, stopping, done)
                .llvm_ctx("admit ready send after cancellation check")?;
            self.builder.position_at_end(stopping);
            // An ordinary function classifies the cancellation with a wait state
            // made only on this cold path.
            let classify = self.begin_wait()?;
            self.initialize_cancellation_fault()?;
            classify.end(self)?;
            self.stack_wait.set(None);
            self.emit_edge(cancel)?;
            self.builder.position_at_end(done);
            self.emit_edge(normal)?;
            self.builder.position_at_end(start);
        }
        // A resumable body suspends its frame; an ordinary function parks
        // the turn's stack on a wait state of its own.
        let wait = self.begin_wait()?;
        let waker = self.task_pointer_call("hew_coro_state_waker", &[wait.state().into()])?;
        let quota_status =
            self.body_storage(self.ctx.i32_type().into(), "stream.write.quota.status")?;
        self.builder
            .build_store(quota_status, self.ctx.i32_type().const_zero())
            .llvm_ctx("initialize checked stream envelope")?;
        let start = get_or_declare_external(
            self.llvm,
            "hew_stream_write_start_native",
            pointer.fn_type(
                &[
                    pointer.into(),
                    pointer.into(),
                    pointer.into(),
                    pointer.into(),
                    pointer.into(),
                    self.ctx.bool_type().into(),
                    pointer.into(),
                    pointer.into(),
                ],
                false,
            ),
        )?;
        let request = suspend::call_value(
            &self.builder,
            start,
            &[
                handle.into(),
                waker.into(),
                self.slots[value.0 as usize].into(),
                witness.into(),
                wait.state().into(),
                self.ctx
                    .bool_type()
                    .const_int(u64::from(*park), false)
                    .into(),
                self.llvm
                    .get_global(&codec_descriptor_symbol(self.function.callable, *sink))
                    .ok_or_else(|| {
                        CodegenError::FailClosed("stream sender lacks its owner descriptor".into())
                    })?
                    .as_pointer_value()
                    .into(),
                quota_status.into(),
            ],
            "stream.write.operation",
        )?
        .into_pointer_value();
        let quota = self
            .builder
            .build_load(
                self.ctx.i32_type(),
                quota_status,
                "stream.write.quota.status",
            )
            .llvm_ctx("read stream envelope reservation")?
            .into_int_value();
        let sealed = self
            .ctx
            .append_basic_block(self.value, "stream.write.sealed");
        let quota_refused = self
            .ctx
            .append_basic_block(self.value, "stream.write.quota.refused");
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                quota,
                self.ctx.i32_type().const_zero(),
                "stream.write.quota.ok",
            )
            .llvm_ctx("check stream envelope acquisition")?;
        self.builder
            .build_conditional_branch(ok, sealed, quota_refused)
            .llvm_ctx("retain stream input until checked acquisition")?;
        self.builder.position_at_end(quota_refused);
        self.initialize_active_fault(hew_runtime::internal::types::HEW_TRAP_HEAP_EXCEEDED)?;
        let recipe = &self
            .module
            .managed_types
            .get(&self.storage(*value)?.ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("stream input lacks canonical value recipe".into())
            })?
            .recipe;
        if let Some(action) = recipe.destroy {
            self.destroy_owned_operand(*value, action)?;
        } else {
            self.clear_owned(*value)?;
        }
        wait.end(self)?;
        self.emit_edge(unwind)?;
        self.builder.position_at_end(sealed);
        if let suspend::Wait::Frame(frame) = wait {
            frame.bind_operation(
                self.ctx,
                &self.builder,
                managed::operation_layout(
                    self.ctx,
                    self.target_data,
                    self.llvm,
                    "hew_managed_visit_stream_operation",
                )?,
                request,
            )?;
        }
        self.clear_owned(*value)?;
        let poll = self.ctx.append_basic_block(self.value, "stream.send.poll");
        let inspect = self
            .ctx
            .append_basic_block(self.value, "stream.send.inspect");
        let pending = self.ctx.append_basic_block(self.value, "stream.send.wait");
        let sent = self.ctx.append_basic_block(self.value, "stream.send.sent");
        let peer_closed = self
            .ctx
            .append_basic_block(self.value, "stream.send.peer.closed");
        let failed = self
            .ctx
            .append_basic_block(self.value, "stream.send.failed");
        let timed_out = self
            .ctx
            .append_basic_block(self.value, "stream.send.timed.out");
        let cancelled = self
            .ctx
            .append_basic_block(self.value, "stream.send.cancelled");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll sink capacity")?;
        self.builder.position_at_end(poll);
        let stopping = self.stream_cancelled("stream.producer.cancelled")?;
        self.builder
            .build_conditional_branch(stopping, cancelled, inspect)
            .llvm_ctx("select stream producer cancellation")?;
        self.builder.position_at_end(inspect);
        let status = self.state_value("hew_stream_write_poll_native", request)?;
        self.builder
            .build_switch(
                status,
                failed,
                &[
                    (self.ctx.i32_type().const_zero(), pending),
                    (self.ctx.i32_type().const_int(1, false), sent),
                    (self.ctx.i32_type().const_int(2, false), peer_closed),
                    (self.ctx.i32_type().const_int(4, false), timed_out),
                ],
            )
            .llvm_ctx("dispatch stream send outcome")?;
        self.builder.position_at_end(pending);
        self.wait_here(wait, TurnWait::Named(HewTurnWait::Stream), poll)?;
        // Every exit converges on one release; peer closure reads the release
        // outcome only after it.
        const SENT: u64 = suspend::EXIT_NORMAL;
        const CLOSED: u64 = suspend::EXIT_UNWIND + 1;
        const TIMED_OUT: u64 = suspend::EXIT_UNWIND + 2;
        let mut join = self.exit_join("stream.send.release");
        self.builder.position_at_end(sent);
        self.finish_stream(request, waker, cancelled)?;
        self.leave(&mut join, SENT)?;
        self.builder.position_at_end(peer_closed);
        self.finish_stream(request, waker, cancelled)?;
        self.leave(&mut join, CLOSED)?;
        // The deadline's committed count lives in the operation; read it
        // before the operation is released.
        self.builder.position_at_end(timed_out);
        if let Some(committed) = committed {
            let count = suspend::call_value(
                &self.builder,
                get_or_declare_external(
                    self.llvm,
                    "hew_stream_write_committed_native",
                    self.ctx.i64_type().fn_type(&[pointer.into()], false),
                )?,
                &[request.into()],
                "stream.send.committed",
            )?;
            self.store(*committed, count)?;
        }
        self.finish_stream(request, waker, cancelled)?;
        self.leave(&mut join, TIMED_OUT)?;
        self.builder.position_at_end(cancelled);
        self.free_handle("hew_stream_cancel_native", request)?;
        self.drain_stream(request, waker)?;
        self.initialize_cancellation_fault()?;
        self.leave(&mut join, suspend::EXIT_CANCEL)?;
        self.builder.position_at_end(failed);
        self.finish_stream(request, waker, cancelled)?;
        self.initialize_stream_fault(request)?;
        self.leave(&mut join, suspend::EXIT_UNWIND)?;
        let selected = self.enter_join(&join)?;
        self.release_stream_operation(request)?;
        wait.end(self)?;
        let ([sent_block, closed_block, timed_out_block, cancel_block], unwind_block) = self
            .dispatch_exits(
                selected,
                [
                    (SENT, "stream.send.accepted"),
                    (CLOSED, "stream.send.rejected"),
                    (TIMED_OUT, "stream.send.deadline"),
                    (suspend::EXIT_CANCEL, "stream.send.cancel"),
                ],
                "stream.send.unwind",
            )?;
        self.builder.position_at_end(sent_block);
        self.emit_edge(normal)?;
        self.builder.position_at_end(closed_block);
        let status = self
            .builder
            .build_load(
                self.ctx.i32_type(),
                self.active_status,
                "stream.close.status",
            )
            .llvm_ctx("read rejected element release outcome")?
            .into_int_value();
        self.emit_call_outcome(status, None, Some(closed), Some(unwind))?;
        self.builder.position_at_end(timed_out_block);
        let status = self
            .builder
            .build_load(
                self.ctx.i32_type(),
                self.active_status,
                "stream.deadline.status",
            )
            .llvm_ctx("read timed-out element release outcome")?
            .into_int_value();
        self.emit_call_outcome(status, None, Some(refused), Some(unwind))?;
        self.builder.position_at_end(cancel_block);
        self.emit_edge(cancel)?;
        self.builder.position_at_end(unwind_block);
        self.emit_edge(unwind)?;
        self.stack_wait.set(None);
        Ok(())
    }
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    /// A pipe or generator has already initialized the whole Result. A
    /// transport moved only its active payload into the same scratch space.
    fn wrap_transport_item(
        &self,
        slot: PointerValue<'ctx>,
        option: PhysicalVariantId,
        status: IntValue<'ctx>,
    ) -> CodegenResult<()> {
        use hew_mir::RuntimeVariantRole as Role;
        use hew_runtime::stream::TransportPayload as Payload;
        let emitter = self.value_emitter();
        let variant = |ty: &ResolvedTy| {
            self.module
                .variant_glue
                .iter()
                .find(|glue| glue.ty == *ty)
                .ok_or_else(|| CodegenError::FailClosed("missing transport variant recipe".into()))
        };
        let tag = |glue: &PhysicalVariantGlue, role| {
            glue.runtime_tag(role)
                .ok_or_else(|| CodegenError::FailClosed("missing transport variant role".into()))
        };
        let result = variant(&emitter.variant_glue(option)?.variants[0].fields[0].ty)?;
        let ok = tag(result, Role::ResultOk)?;
        let err = tag(result, Role::ResultErr)?;
        let error = variant(&result.variants[err as usize].fields[0].ty)?;
        let layout = |ty: &ResolvedTy| {
            self.module
                .target
                .layout(ty)
                .ok_or_else(|| CodegenError::FailClosed("missing transport payload layout".into()))
        };
        let cases = [
            (Payload::Bytes, None),
            (Payload::Message, Some(Role::IoErrorMessage)),
            (Payload::TimedOut, Some(Role::IoErrorTimedOut)),
            (Payload::Cancelled, Some(Role::IoErrorCancelled)),
            (Payload::NotFound, Some(Role::IoErrorNotFound)),
            (
                Payload::PermissionDenied,
                Some(Role::IoErrorPermissionDenied),
            ),
            (Payload::AlreadyExists, Some(Role::IoErrorAlreadyExists)),
            (Payload::Unsupported, Some(Role::IoErrorUnsupported)),
        ];
        let done = self
            .ctx
            .append_basic_block(self.value, "stream.result.complete");
        let invalid = self
            .ctx
            .append_basic_block(self.value, "stream.result.invalid");
        let mut branches = vec![(self.ctx.i32_type().const_int(1, false), done)];
        for (kind, _) in cases {
            branches.push((
                self.ctx.i32_type().const_int(kind as u64, false),
                self.ctx
                    .append_basic_block(self.value, "stream.result.payload"),
            ));
        }
        self.builder
            .build_switch(status, invalid, &branches)
            .llvm_ctx("dispatch stream payload")?;
        self.builder.position_at_end(invalid);
        self.reject_invalid_task_state()?;
        for ((_, role), (_, block)) in cases.into_iter().zip(&branches[1..]) {
            self.builder.position_at_end(*block);
            if let Some(role) = role {
                let index = tag(error, role)?;
                let ty = &error.variants[index as usize].fields[0].ty;
                let payload = emitter.load_value(slot, layout(ty)?, "stream.error.payload")?;
                self.write_variant_value(slot, index, &[payload], error.id)?;
                let value = emitter.load_value(slot, layout(&error.ty)?, "stream.error")?;
                self.write_variant_value(slot, err, &[value], result.id)?;
            } else {
                let bytes =
                    emitter.load_value(slot, layout(&ResolvedTy::Bytes)?, "stream.bytes")?;
                self.write_variant_value(slot, ok, &[bytes], result.id)?;
            }
            self.builder
                .build_unconditional_branch(done)
                .llvm_ctx("finish stream item")?;
        }
        self.builder.position_at_end(done);
        Ok(())
    }
}
