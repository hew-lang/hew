//! Function-body emission: frames, storage, operations and value recipes.

use super::*;

impl<'a, 'ctx> FunctionEmitter<'a, 'ctx> {
    pub(super) fn value_emitter(&self) -> ValueEmitter<'_, 'ctx> {
        ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: self.llvm,
            builder: &self.builder,
            value: self.value,
            fault_sink: Some((self.active_fault, self.active_status)),
            node_walk: None,
        }
    }

    pub(super) fn new(
        module: &'a ModuleEmitter<'ctx, '_>,
        function: &'a PhysicalFunction,
        callable: &PhysicalCallable,
        value: FunctionValue<'ctx>,
        start_in_resume: bool,
    ) -> CodegenResult<Self> {
        let ctx = module.ctx;
        let target_data = module.target_data;
        let builder = ctx.create_builder();
        let prologue = ctx.append_basic_block(value, "physical.prologue");
        builder.position_at_end(prologue);
        // A body with debug info keeps a current location for every
        // instruction it builds: LLVM requires one on each inlinable call.
        #[cfg(feature = "llvm")]
        let debug = match (
            &module.debug,
            module.module.debug.functions.get(&callable.id),
        ) {
            (Some(emitter), Some(attribution)) => {
                let function_debug =
                    emitter.function(value, callable, attribution, &module.module.target);
                // A ramp starts on its declaration, the way a compiled C
                // function does, so a debugger that skips to the next line
                // after the frame setup lands past the argument homes.
                let start = if callable.is_resumable {
                    emitter.location(
                        ctx,
                        &function_debug,
                        hew_mir::physical::PhysicalDebugSite {
                            offset: attribution.decl,
                            scope: None,
                        },
                    )
                } else {
                    emitter.unattributed_location(ctx, &function_debug)
                };
                builder.set_current_debug_location(start);
                Some((emitter, function_debug, attribution))
            }
            _ => None,
        };
        let frame = if callable.is_resumable {
            let state = value
                .get_last_param()
                .ok_or_else(|| {
                    CodegenError::FailClosed("resumable body has no invocation state".into())
                })?
                .into_pointer_value();
            let execution = if callable.is_authored_close {
                let pointer = ctx.ptr_type(AddressSpace::default());
                let create = get_or_declare_external(
                    &module.llvm,
                    "hew_coro_state_cleanup_child",
                    pointer.fn_type(&[pointer.into()], false),
                )?;
                suspend::call_value(&builder, create, &[state.into()], "close.context")?
                    .into_pointer_value()
            } else {
                state
            };
            // The frame allocation is the first call of a ramp, and LLVM ends
            // the prologue at the first instruction under a source line that
            // precedes no call. Put it under the first statement's line so a
            // breakpoint on the function stops there, with the parameters
            // already homed, instead of at the first instruction.
            #[cfg(feature = "llvm")]
            if let Some((emitter, function_debug, attribution)) = &debug {
                if let Some(site) = debug::first_site_from(function, attribution, function.entry) {
                    builder.set_current_debug_location(emitter.location(ctx, function_debug, site));
                }
            }
            let mut frame =
                coro::begin(ctx, target_data, &module.llvm, &builder, value, execution)?;
            #[cfg(feature = "llvm")]
            if let Some((emitter, function_debug, _)) = &debug {
                let unattributed = emitter.unattributed_location(ctx, function_debug);
                builder.set_current_debug_location(unattributed);
                // Every suspension leaves through these blocks. Under the first
                // statement's line, stepping past a `yield` would go back there.
                for block in value
                    .get_basic_block_iter()
                    .skip_while(|block| *block != frame.finish)
                {
                    debug::relocate(block, unattributed);
                }
            }
            frame.completion_state = state;
            if callable.is_authored_close {
                frame.bind_cleanup_execution(ctx, &module.llvm, &builder)?;
            }
            Some(frame)
        } else {
            None
        };
        let slots = partial::allocate_storage(module, function, callable, value, &builder)?;
        #[cfg(feature = "llvm")]
        if let Some((emitter, function_debug, attribution)) = &debug {
            debug::declare_locals(
                ctx,
                emitter,
                function_debug,
                &debug::BodyLocals {
                    attribution,
                    function,
                    target: &module.module.target,
                    slots: &slots,
                    resumable: callable.is_resumable,
                },
                &builder,
            )?;
        }
        let place_flags = partial::allocate_flags(module, function, &builder, &slots)?;
        let active_fault = coro::entry_storage(
            ctx,
            prologue,
            ctx.ptr_type(AddressSpace::default()).into(),
            "active.fault",
        )?;
        let active_status =
            coro::entry_storage(ctx, prologue, ctx.i32_type().into(), "active.status")?;
        builder
            .build_store(
                active_fault,
                ctx.ptr_type(AddressSpace::default()).const_null(),
            )
            .llvm_ctx("initialize active fault")?;
        builder
            .build_store(active_status, ctx.i32_type().const_zero())
            .llvm_ctx("initialize active status")?;

        let mut fault_parks = BTreeMap::new();
        for block in &function.blocks {
            if let PhysicalTerminator::EnterDefer { park, .. } = block.terminator {
                if let std::collections::btree_map::Entry::Vacant(entry) = fault_parks.entry(park) {
                    let pointer = coro::entry_storage(
                        ctx,
                        prologue,
                        ctx.ptr_type(AddressSpace::default()).into(),
                        &format!("park.{}.fault", park.0),
                    )?;
                    let status = coro::entry_storage(
                        ctx,
                        prologue,
                        ctx.i32_type().into(),
                        &format!("park.{}.status", park.0),
                    )?;
                    builder
                        .build_store(pointer, ctx.ptr_type(AddressSpace::default()).const_null())
                        .llvm_ctx("initialize defer fault park")?;
                    builder
                        .build_store(status, ctx.i32_type().const_zero())
                        .llvm_ctx("initialize defer status park")?;
                    entry.insert((pointer, status));
                }
            }
        }
        let mut task_scopes = BTreeMap::new();
        for op in function.blocks.iter().flat_map(|block| block.operations()) {
            if let PhysicalOp::TaskScopeEnter { scope, .. } = op {
                let slot = coro::entry_storage(
                    ctx,
                    prologue,
                    ctx.ptr_type(AddressSpace::default()).into(),
                    &format!("task.scope.{}", scope.0),
                )?;
                builder
                    .build_store(slot, ctx.ptr_type(AddressSpace::default()).const_null())
                    .llvm_ctx("initialize inactive lexical scope root")?;
                task_scopes.insert(*scope, slot);
            }
        }
        let values = ValueEmitter {
            module: module.module,
            target_data: module.target_data,
            ctx,
            llvm: &module.llvm,
            builder: &builder,
            value,
            fault_sink: Some((active_fault, active_status)),
            node_walk: None,
        };
        let mut param_index = 0u32;
        for ((parameter, storage_id), physical_param) in value
            .get_params()
            .into_iter()
            .zip(&function.parameters)
            .zip(&callable.params)
        {
            if physical_param.passing == hew_mir::physical::SemParamPassing::BorrowMut {
                param_index += 1;
                continue;
            }
            let param_layout = module.layout(&physical_param.ty)?;
            let loaded = match physical_param.carrier {
                ParamCarrier::Direct => parameter,
                ParamCarrier::Indirect => values.load_value(
                    parameter.into_pointer_value(),
                    param_layout,
                    "param.indirect",
                )?,
            };
            values.store_value(slots[storage_id.0 as usize], param_layout, loaded)?;
            #[cfg(feature = "llvm")]
            if !parameter.is_struct_value() && !parameter.is_array_value() {
                if let Some((emitter, function_debug, _)) = &debug {
                    emitter.bind_argument(
                        function_debug,
                        param_index + 1,
                        parameter,
                        physical_param.carrier == ParamCarrier::Indirect,
                        prologue,
                    );
                }
            }
            param_index += 1;
        }
        let result_out = if callable.has_return_slot() {
            let result = value
                .get_nth_param(param_index)
                .ok_or_else(|| CodegenError::FailClosed("missing result-out parameter".into()))?
                .into_pointer_value();
            param_index += 1;
            Some(result)
        } else {
            None
        };
        let fault_out = value
            .get_nth_param(param_index)
            .ok_or_else(|| CodegenError::FailClosed("missing fault-out parameter".into()))?
            .into_pointer_value();
        let blocks = function
            .blocks
            .iter()
            .map(|block| {
                (
                    block.id,
                    ctx.append_basic_block(value, &format!("bb{}", block.id.0)),
                )
            })
            .collect::<BTreeMap<_, _>>();
        if let Some(frame) = &frame {
            super::managed::bind_frame_roots(
                module,
                function,
                &builder,
                frame,
                &slots,
                &place_flags,
                &task_scopes,
            )?;
        }
        // The branch into the body is the first instruction of the first
        // statement, so `prologue_end` lands on it, after every parameter
        // store, and a function breakpoint sees the arguments.
        #[cfg(feature = "llvm")]
        if let Some((emitter, function_debug, attribution)) = &debug {
            if let Some(site) = debug::first_site_from(function, attribution, function.entry) {
                builder.set_current_debug_location(emitter.location(ctx, function_debug, site));
            }
        }
        if let Some(frame) = frame.as_ref().filter(|_| start_in_resume) {
            frame.start_in_resume_body(ctx, &module.llvm, &builder)?;
        }
        builder
            .build_unconditional_branch(blocks[&function.entry])
            .llvm_ctx("branch to physical entry")?;
        Ok(Self {
            module: module.module,
            target_data: module.target_data,
            function,
            ctx,
            llvm: &module.llvm,
            builder,
            value,
            blocks,
            slots,
            place_flags,
            result_out,
            fault_out,
            active_fault,
            active_status,
            fault_site: std::cell::Cell::new(None),
            body_sites: std::cell::OnceCell::new(),
            fault_parks,
            functions: &module.functions,
            value_callbacks: &module.value_callbacks,
            ramps: &module.ramps,
            frame,
            stack_wait: std::cell::Cell::new(None),
            stack_call_slot: std::cell::Cell::new(None),
            probe_slot: std::cell::Cell::new(None),
            stack_scopes: std::cell::RefCell::new(BTreeMap::new()),
            fault_drains: std::cell::RefCell::new(BTreeMap::new()),
            chunk_invocation: None,
            last_releases: release::last_releases(module.module, function),
            releasing_last: std::cell::Cell::new(false),
            authored_clone: module.authored_clone,
            direct_refills: hew_mir::physical::direct_refills(function),
            task_scopes,
            #[cfg(feature = "llvm")]
            debug,
        })
    }

    fn emit_op_at(
        &self,
        block: BlockId,
        index: usize,
        operation: &PhysicalOp,
    ) -> CodegenResult<()> {
        self.releasing_last.set(
            self.last_releases
                .get(&block)
                .is_some_and(|first| index >= *first),
        );
        self.emit_op(operation)
    }

    fn emit_coverage(&self, block: &PhysicalBlock) -> CodegenResult<()> {
        if let Some(counter) = self
            .module
            .coverage
            .get(&(self.function.callable, block.id))
        {
            let hit = get_or_declare_external(
                self.llvm,
                "hew_coverage_hit",
                self.ctx
                    .void_type()
                    .fn_type(&[self.ctx.i32_type().into()], false),
            )?;
            self.builder
                .build_call(
                    hit,
                    &[self
                        .ctx
                        .i32_type()
                        .const_int(u64::from(counter.id), false)
                        .into()],
                    "",
                )
                .llvm_ctx("record source coverage")?;
        }
        Ok(())
    }

    fn emit_block(
        &self,
        block: &PhysicalBlock,
        plan: &hew_mir::physical::PhysicalLoopPlan,
    ) -> CodegenResult<()> {
        {
            self.builder.position_at_end(self.blocks[&block.id]);
            if let Some(chunk) = plan
                .chunks
                .iter()
                .find(|chunk| chunk.blocks.contains(&block.id))
            {
                if block.id == chunk.header {
                    self.emit_loop_chunk(chunk)?;
                } else {
                    self.builder
                        .build_unreachable()
                        .llvm_ctx("omit outlined loop block")?;
                }
                return Ok(());
            }
            self.emit_operations(block)?;
            self.emit_terminator(block, plan.calls.contains_key(&block.id))?;
        }
        Ok(())
    }

    pub(super) fn load(&self, id: StorageId, name: &str) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.value_emitter()
            .load_value(self.slots[id.0 as usize], self.slot_layout(id)?, name)
    }

    pub(super) fn storage(&self, id: StorageId) -> CodegenResult<&PhysicalStorage> {
        self.function
            .storage
            .get(id.0 as usize)
            .filter(|storage| storage.id == id)
            .ok_or_else(|| CodegenError::FailClosed(format!("unknown physical storage {}", id.0)))
    }

    pub(super) fn layout(&self, ty: &ResolvedTy) -> CodegenResult<&PhysicalLayout> {
        target_layout(&self.module.target, ty)
    }

    pub(super) fn slot_layout(&self, id: StorageId) -> CodegenResult<&PhysicalLayout> {
        self.layout(&self.storage(id)?.ty)
    }

    pub(super) fn store(&self, id: StorageId, value: BasicValueEnum<'ctx>) -> CodegenResult<()> {
        self.value_emitter().store_value(
            self.slots[id.0 as usize],
            self.slot_layout(id)?,
            value,
        )?;
        self.set_capture_initialized(id, true)?;
        self.set_place_initialized(id, true)
    }

    /// Loop snapshots restore scalar values and invariant borrowed vector
    /// handles. Their owners and occupancy remain in the calling coroutine;
    /// restoring a snapshot does not initialize or transfer an owning seat.
    pub(super) fn restore_loop_carrier(
        &self,
        id: StorageId,
        value: BasicValueEnum<'ctx>,
    ) -> CodegenResult<()> {
        self.value_emitter()
            .store_value(self.slots[id.0 as usize], self.slot_layout(id)?, value)
    }

    pub(super) fn clear_owned(&self, id: StorageId) -> CodegenResult<()> {
        self.set_capture_initialized(id, false)?;
        self.set_place_initialized(id, false)?;
        // A local aggregate leaf records its transfer in this frame's
        // initialization flag, which the same frame reads back before any
        // release. An actor state seat outlives the handler: its release
        // callback reads the field itself, so a take leaves an empty carrier
        // behind and a handler that faults before publishing releases nothing
        // twice.
        if self.function.place_storage.contains_key(&id)
            && !matches!(
                self.storage(id)?.origin,
                hew_mir::physical::StorageOrigin::ActorState { .. }
            )
        {
            return Ok(());
        }
        if self.storage(id)?.own == OwnKind::Owned {
            let layout = self.slot_layout(id)?;
            let zero = llvm_type(self.ctx, &layout.repr)?.const_zero();
            self.value_emitter()
                .store_value(self.slots[id.0 as usize], layout, zero)?;
        }
        Ok(())
    }

    #[allow(
        clippy::too_many_lines,
        reason = "the physical operation match is deliberately exhaustive and contains no ownership selection"
    )]
    pub(super) fn emit_op(&self, operation: &PhysicalOp) -> CodegenResult<()> {
        match operation {
            PhysicalOp::GeneratorMake {
                callable,
                dest,
                callable_slot_bytes,
                ..
            } => self.emit_generator_make(*callable, *dest, *callable_slot_bytes),
            PhysicalOp::StreamPipe {
                capacity,
                stream,
                sink,
                ..
            } => self.emit_stream_pipe(*capacity, *stream, *sink),
            PhysicalOp::RegisterDefer { .. } => Ok(()),
            PhysicalOp::FunctionMake { dest, callee } => self.emit_function_make(*dest, *callee),
            PhysicalOp::TaskScopeEnter {
                scope,
                parent,
                duration,
            } => self.emit_task_scope_enter(*scope, *parent, *duration),
            PhysicalOp::TaskScopeClose { scope } => self.emit_task_scope_close(*scope),
            PhysicalOp::TaskSpawn {
                scope,
                callable,
                dest,
                callable_slot_bytes,
                ..
            } => self.emit_task_spawn(*scope, *callable, *dest, *callable_slot_bytes),
            PhysicalOp::TaskInvoke {
                scope,
                callee,
                args,
                dest,
                callable_slot_bytes,
                ..
            } => self.emit_task_invoke(*scope, callee, args, *dest, *callable_slot_bytes),
            PhysicalOp::ClosureMake {
                dest,
                closure,
                fields,
            } => self.emit_closure_make(*dest, *closure, fields),
            PhysicalOp::DynMake {
                dest,
                vtable,
                source,
            } => self.emit_dyn_make(*dest, *vtable, *source),
            PhysicalOp::CallableCoerce {
                dest,
                source,
                specialization,
            } => self.emit_callable_coerce(*dest, *source, *specialization),
            PhysicalOp::GeneratorCoerce { dest, source } => {
                let value = self.load(*source, "callable.coerce")?;
                self.store(*dest, value)?;
                self.clear_owned(*source)
            }

            PhysicalOp::Const { dest, value } => self.emit_const(*dest, value),
            PhysicalOp::Unary { dest, op, source } => {
                let source_value = self.load(*source, "unary.source")?;
                let value = match op {
                    UnaryOp::Not => {
                        let source = source_value.into_int_value();
                        let logical = self
                            .builder
                            .build_int_compare(
                                IntPredicate::EQ,
                                source,
                                source.get_type().const_zero(),
                                "logical.not",
                            )
                            .llvm_ctx("emit physical logical not")?;
                        let target =
                            llvm_type(self.ctx, &self.slot_layout(*dest)?.repr)?.into_int_type();
                        self.builder
                            .build_int_z_extend(logical, target, "logical.not.widen")
                            .llvm_ctx("widen physical logical not")?
                            .into()
                    }
                    UnaryOp::BitNot => self
                        .builder
                        .build_not(source_value.into_int_value(), "bitnot")
                        .llvm_ctx("emit physical bit not")?
                        .into(),
                    UnaryOp::Negate if source_value.is_float_value() => self
                        .builder
                        .build_float_neg(source_value.into_float_value(), "float.negate")
                        .llvm_ctx("emit IEEE floating negation")?
                        .into(),
                    UnaryOp::Negate | UnaryOp::RawDeref => {
                        return Err(CodegenError::FailClosed(
                            "fallible or raw unary operation reached physical emitter".into(),
                        ));
                    }
                };
                self.store(*dest, value)
            }
            PhysicalOp::Binary { dest, op, lhs, rhs } => self.emit_binary(*dest, *op, *lhs, *rhs),
            PhysicalOp::Cast { dest, source, to } => self.emit_cast(*dest, *source, to),
            PhysicalOp::TupleMake { dest, elements } => {
                let BasicTypeEnum::StructType(tuple_ty) =
                    llvm_type(self.ctx, &self.slot_layout(*dest)?.repr)?
                else {
                    return Err(CodegenError::FailClosed(
                        "physical tuple destination is not an LLVM struct".into(),
                    ));
                };
                let mut aggregate = tuple_ty.get_undef();
                for (index, element) in elements.iter().enumerate() {
                    let field = self.load(*element, "tuple.field")?;
                    let index = u32::try_from(index).map_err(|_| {
                        CodegenError::FailClosed("physical tuple field index exceeds u32".into())
                    })?;
                    aggregate = match self
                        .builder
                        .build_insert_value(aggregate, field, index, "tuple.make")
                        .llvm_ctx("insert physical tuple field")?
                    {
                        inkwell::values::AggregateValueEnum::StructValue(value) => value,
                        inkwell::values::AggregateValueEnum::ArrayValue(_) => {
                            return Err(CodegenError::FailClosed(
                                "physical tuple insertion produced an LLVM array".into(),
                            ));
                        }
                    };
                }
                self.store(*dest, aggregate.into())
            }
            PhysicalOp::TupleGet { dest, tuple, index } => {
                let tuple = self.load(*tuple, "tuple.source")?.into_struct_value();
                let field = self
                    .builder
                    .build_extract_value(tuple, *index, "tuple.get")
                    .llvm_ctx("extract physical tuple field")?;
                self.store(*dest, field)
            }
            PhysicalOp::ArrayMake { dest, fields, glue } => {
                self.emit_array_make(*dest, fields, *glue)
            }
            PhysicalOp::ArrayRepeat { dest, seed, glue } => {
                self.emit_array_repeat(*dest, *seed, *glue)
            }
            PhysicalOp::AggregateMake { dest, fields, .. } => {
                let BasicTypeEnum::StructType(aggregate_ty) =
                    llvm_type(self.ctx, &self.slot_layout(*dest)?.repr)?
                else {
                    return Err(CodegenError::FailClosed(
                        "physical aggregate destination is not an LLVM struct".into(),
                    ));
                };
                let mut aggregate = aggregate_ty.get_undef();
                for (index, field) in fields.iter().enumerate() {
                    let value = self.load(*field, "aggregate.field")?;
                    let index = u32::try_from(index).map_err(|_| {
                        CodegenError::FailClosed(
                            "physical aggregate field index exceeds u32".into(),
                        )
                    })?;
                    aggregate = match self
                        .builder
                        .build_insert_value(aggregate, value, index, "aggregate.make")
                        .llvm_ctx("insert physical aggregate field")?
                    {
                        inkwell::values::AggregateValueEnum::StructValue(value) => value,
                        inkwell::values::AggregateValueEnum::ArrayValue(_) => {
                            return Err(CodegenError::FailClosed(
                                "physical aggregate insertion produced an LLVM array".into(),
                            ));
                        }
                    };
                }
                self.store(*dest, aggregate.into())?;
                for field in fields {
                    self.clear_owned(*field)?;
                }
                Ok(())
            }
            PhysicalOp::AggregateProjectCopy {
                dest,
                aggregate,
                field,
                action,
                ..
            } => {
                let aggregate = self
                    .load(*aggregate, "aggregate.project.source")?
                    .into_struct_value();
                let field_value = self
                    .builder
                    .build_extract_value(aggregate, *field, "aggregate.project.field")
                    .llvm_ctx("extract physical aggregate field for copy")?;
                let value = self.value_emitter().clone_loaded_value(
                    field_value,
                    self.slot_layout(*dest)?,
                    *action,
                )?;
                self.store(*dest, value)
            }
            PhysicalOp::AggregateProjectBorrow {
                dest,
                aggregate,
                field,
                ..
            } => {
                let aggregate = self
                    .load(*aggregate, "aggregate.borrow.source")?
                    .into_struct_value();
                let value = self
                    .builder
                    .build_extract_value(aggregate, *field, "aggregate.borrow.field")
                    .llvm_ctx("extract verified borrowed aggregate field")?;
                self.store(*dest, value)
            }
            PhysicalOp::AggregateDestructure {
                aggregate, fields, ..
            } => {
                let value = self
                    .load(*aggregate, "aggregate.destructure.source")?
                    .into_struct_value();
                for (index, field) in fields.iter().enumerate() {
                    let index = u32::try_from(index).map_err(|_| {
                        CodegenError::FailClosed(
                            "physical aggregate field index exceeds u32".into(),
                        )
                    })?;
                    let field_value = self
                        .builder
                        .build_extract_value(value, index, "aggregate.destructure.field")
                        .llvm_ctx("extract physical aggregate field")?;
                    self.store(*field, field_value)?;
                }
                self.clear_owned(*aggregate)
            }
            PhysicalOp::VariantMake {
                dest,
                variant,
                fields,
                glue,
            } => self.emit_variant_make(*dest, *variant, fields, *glue),
            PhysicalOp::VariantIs {
                dest,
                source,
                variant,
                glue,
            } => {
                let (tag, _, _) = self.load_variant_tag(*source, *glue)?;
                let matches = self
                    .builder
                    .build_int_compare(
                        IntPredicate::EQ,
                        tag,
                        tag.get_type().const_int(u64::from(*variant), false),
                        "variant.is",
                    )
                    .llvm_ctx("compare physical variant tag")?;
                let bool_ty = llvm_type(self.ctx, &self.slot_layout(*dest)?.repr)?.into_int_type();
                let value = if matches.get_type() == bool_ty {
                    matches
                } else {
                    self.builder
                        .build_int_z_extend(matches, bool_ty, "bool.widen")
                        .llvm_ctx("widen physical variant test")?
                };
                self.store(*dest, value.into())
            }
            PhysicalOp::VariantProjectCopy {
                dest,
                source,
                variant,
                field,
                glue,
                action,
            } => {
                let payload = self.variant_field_payload(*source, *variant, *glue)?;
                let field_value = self
                    .builder
                    .build_extract_value(payload, *field, "variant.project.field")
                    .llvm_ctx("extract physical variant field for copy")?;
                let value = self.value_emitter().clone_loaded_value(
                    field_value,
                    self.slot_layout(*dest)?,
                    *action,
                )?;
                self.store(*dest, value)
            }
            PhysicalOp::VariantProjectBorrow {
                dest,
                source,
                variant,
                field,
                glue,
            } => {
                let payload = self.variant_field_payload(*source, *variant, *glue)?;
                let value = self
                    .builder
                    .build_extract_value(payload, *field, "variant.borrow.field")
                    .llvm_ctx("extract verified borrowed variant field")?;
                self.store(*dest, value)
            }
            PhysicalOp::VariantDestructure {
                source,
                variant,
                fields,
                glue,
            } => {
                let values = self.value_emitter();
                let recipe = values.variant_glue(*glue)?;
                let layout = values.variant_layout(&recipe.ty)?;
                let node = values.variant_object_ptr(self.slots[source.0 as usize], layout)?;
                let (object, take) = values.begin_take(node, recipe)?;
                if let Some(payload) = self.load_object_payload(object, layout, *variant)? {
                    for (index, field) in fields.iter().enumerate() {
                        let index = u32::try_from(index).map_err(|_| {
                            CodegenError::FailClosed("variant field index exceeds u32".into())
                        })?;
                        let value = self
                            .builder
                            .build_extract_value(payload, index, "variant.destructure.field")
                            .llvm_ctx("extract physical variant payload field")?;
                        self.store(*field, value)?;
                    }
                }
                values.end_take(take, recipe)?;
                self.clear_owned(*source)
            }
            PhysicalOp::Transfer { dest, source } => {
                let value = self.load(*source, "transfer")?;
                self.store(*dest, value)?;
                if dest != source {
                    self.clear_owned(*source)?;
                }
                Ok(())
            }
            PhysicalOp::Clone {
                dest,
                source,
                action,
            } => {
                let value = self.clone_value(*source, *action)?;
                self.store(*dest, value)
            }
            PhysicalOp::Destroy {
                source,
                action,
                cleanup,
            } => self.destroy_value(*source, *action, cleanup),
            PhysicalOp::Borrow { dest, source } => {
                let value = self.load(*source, "borrow")?;
                self.store(*dest, value)
            }
            PhysicalOp::EndBorrow { .. } => Ok(()),
            PhysicalOp::StorageLive { storage } => self.set_place_initialized(*storage, false),
            PhysicalOp::Assign {
                dest,
                source,
                destroy_old,
                cleanup,
            } => {
                if let Some(action) = destroy_old {
                    self.destroy_value(*dest, *action, cleanup)?;
                }
                let value = self.load(*source, "assign")?;
                self.store(*dest, value)?;
                self.clear_owned(*source)
            }
            PhysicalOp::StorageDead {
                storage,
                destroy,
                cleanup,
            } => {
                if self.destroy_certified_contents(*storage, cleanup)? {
                    return Ok(());
                }
                // A deferred actor seat (D447) has no local partition: the
                // verifier proved it initialized here, so release directly.
                if matches!(
                    self.storage(*storage)?.origin,
                    hew_mir::physical::StorageOrigin::ActorState {
                        initialized: false,
                        ..
                    }
                ) {
                    if let Some(action) = destroy {
                        self.destroy_value(*storage, *action, cleanup)?;
                    } else {
                        self.clear_owned(*storage)?;
                    }
                    return Ok(());
                }
                Err(CodegenError::FailClosed(
                    "local lifetime lacks a verified content partition".into(),
                ))
            }
        }
    }

    fn emit_variant_make(
        &self,
        dest: StorageId,
        variant: u32,
        fields: &[StorageId],
        glue_id: PhysicalVariantId,
    ) -> CodegenResult<()> {
        let values = fields
            .iter()
            .map(|field| self.load(*field, "variant.make.field"))
            .collect::<CodegenResult<Vec<_>>>()?;
        self.write_variant_value(self.slots[dest.0 as usize], variant, &values, glue_id)?;
        for field in fields {
            self.clear_owned(*field)?;
        }
        Ok(())
    }

    pub(super) fn write_variant_value(
        &self,
        destination: PointerValue<'ctx>,
        variant: u32,
        fields: &[BasicValueEnum<'ctx>],
        glue_id: PhysicalVariantId,
    ) -> CodegenResult<()> {
        self.value_emitter()
            .write_variant_value(destination, variant, fields, glue_id)
    }

    /// Read the tag of one enum value with its layout and tag-and-payload object.
    pub(super) fn load_variant_tag(
        &self,
        source: StorageId,
        glue_id: PhysicalVariantId,
    ) -> CodegenResult<(IntValue<'ctx>, &PhysicalVariantLayout, PointerValue<'ctx>)> {
        let values = self.value_emitter();
        let glue = values.variant_glue(glue_id)?;
        let layout = values.variant_layout(&glue.ty)?;
        let object = values.variant_object_ptr(self.slots[source.0 as usize], layout)?;
        let tag = values.load_variant_tag(object, layout)?;
        Ok((tag, layout, object))
    }

    /// Load one tested case's payload from its object, absent for a
    /// payload-free case. A different runtime tag is corrupt representation
    /// and traps, exactly like an unmatched switch arm.
    fn load_object_payload(
        &self,
        object: PointerValue<'ctx>,
        layout: &PhysicalVariantLayout,
        variant: u32,
    ) -> CodegenResult<Option<StructValue<'ctx>>> {
        let tag = self.value_emitter().load_variant_tag(object, layout)?;
        let matches = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                tag,
                tag.get_type().const_int(u64::from(variant), false),
                "variant.project.tested",
            )
            .llvm_ctx("compare physical variant tag")?;
        let valid = self.ctx.append_basic_block(self.value, "variant.project");
        let invalid = self.ctx.append_basic_block(self.value, "variant.invalid");
        self.builder
            .build_conditional_branch(matches, valid, invalid)
            .llvm_ctx("branch on physical variant tag")?;
        self.builder.position_at_end(invalid);
        self.value_emitter().emit_invalid_variant_tag()?;
        self.builder.position_at_end(valid);
        let payload_ty =
            llvm_type(self.ctx, &layout.variants[variant as usize].repr)?.into_struct_type();
        if payload_ty.count_fields() == 0 {
            return Ok(None);
        }
        let payload_ptr = self.value_emitter().variant_payload_ptr(object, layout)?;
        let payload = self
            .value_emitter()
            .load_value(
                payload_ptr,
                &layout.variants[variant as usize],
                "variant.project.payload",
            )?
            .into_struct_value();
        Ok(Some(payload))
    }

    /// The payload a field projection reads; a projected case always has one.
    pub(super) fn variant_field_payload(
        &self,
        source: StorageId,
        variant: u32,
        glue_id: PhysicalVariantId,
    ) -> CodegenResult<StructValue<'ctx>> {
        let values = self.value_emitter();
        let layout = values.variant_layout(&values.variant_glue(glue_id)?.ty)?;
        let object = values.variant_object_ptr(self.slots[source.0 as usize], layout)?;
        self.load_object_payload(object, layout, variant)?
            .ok_or_else(|| {
                CodegenError::FailClosed("variant projection reads a payload-free case".into())
            })
    }

    pub(super) fn emit_variant_switch(
        &self,
        scrutinee: StorageId,
        glue_id: PhysicalVariantId,
        arms: &[PhysicalVariantArm],
    ) -> CodegenResult<()> {
        let values = self.value_emitter();
        let glue = values.variant_glue(glue_id)?;
        let layout = values.variant_layout(&glue.ty)?;
        let node = values.variant_object_ptr(self.slots[scrutinee.0 as usize], layout)?;
        // A switch through a loan projects borrowed fields. Its caller
        // retains the backing node and may read or release it afterwards.
        let owned = self.storage(scrutinee)?.own == OwnKind::Owned;
        let (object, take) = if owned {
            values.begin_take(node, glue)?
        } else {
            (node, NodeTake::Nothing)
        };
        let tag = values.load_variant_tag(object, layout)?;
        let invalid = self.ctx.append_basic_block(self.value, "variant.invalid");
        let arm_blocks = arms
            .iter()
            .map(|arm| {
                (
                    tag.get_type().const_int(u64::from(arm.variant), false),
                    self.ctx
                        .append_basic_block(self.value, &format!("variant.case.{}", arm.variant)),
                )
            })
            .collect::<Vec<_>>();
        self.builder
            .build_switch(tag, invalid, &arm_blocks)
            .llvm_ctx("emit physical variant switch")?;
        for (arm, (_, arm_block)) in arms.iter().zip(&arm_blocks) {
            self.builder.position_at_end(*arm_block);
            let payload_layout = &layout.variants[arm.variant as usize];
            if !arm.fields.is_empty() {
                let payload_ptr = self.value_emitter().variant_payload_ptr(object, layout)?;
                let payload = self
                    .value_emitter()
                    .load_value(payload_ptr, payload_layout, "variant.switch.payload")?
                    .into_struct_value();
                for (index, field) in arm.fields.iter().enumerate() {
                    let index = u32::try_from(index).map_err(|_| {
                        CodegenError::FailClosed("variant field index exceeds u32".into())
                    })?;
                    let value = self
                        .builder
                        .build_extract_value(payload, index, "variant.switch.field")
                        .llvm_ctx("extract physical variant payload field")?;
                    self.store(*field, value)?;
                }
            }
            if owned {
                values.end_take(take, glue)?;
                self.clear_owned(scrutinee)?;
            }
            self.emit_edge(&arm.target)?;
        }
        self.builder.position_at_end(invalid);
        self.value_emitter().emit_invalid_variant_tag()
    }

    fn emit_const(&self, dest: StorageId, value: &PhysicalConst) -> CodegenResult<()> {
        let llvm_ty = llvm_type(self.ctx, &self.slot_layout(dest)?.repr)?;
        match value {
            PhysicalConst::ActorIngressAdapter(adapter) => {
                let function = self
                    .llvm
                    .get_function(&actor::ingress_symbol(*adapter))
                    .ok_or_else(|| {
                        CodegenError::FailClosed("missing actor ingress adapter".into())
                    })?;
                self.store(dest, function.as_global_value().as_pointer_value().into())
            }
            // Physical MIR already derived the exact destination-width bit
            // pattern, so the backend emits it verbatim: no sign inference, no
            // widening decision.
            PhysicalConst::IntegerBits(bits) => {
                self.store(dest, llvm_ty.into_int_type().const_int(*bits, false).into())
            }
            // Duration keeps its own signed `i64` semantic type.
            PhysicalConst::Duration(value) => self.store(
                dest,
                llvm_ty
                    .into_int_type()
                    .const_int(*value as u64, true)
                    .into(),
            ),
            PhysicalConst::Bool(value) => self.store(
                dest,
                llvm_ty
                    .into_int_type()
                    .const_int(u64::from(*value), false)
                    .into(),
            ),
            PhysicalConst::Float(value) => {
                self.store(dest, llvm_ty.into_float_type().const_float(*value).into())
            }
            PhysicalConst::Char(value) => self.store(
                dest,
                llvm_ty
                    .into_int_type()
                    .const_int(u64::from(u32::from(*value)), false)
                    .into(),
            ),
            PhysicalConst::Unit => self.store(dest, llvm_ty.const_zero()),
            PhysicalConst::String(id) => {
                let bytes = self.module.string_literals.get(id).ok_or_else(|| {
                    CodegenError::FailClosed(format!("missing physical string literal {}", id.0))
                })?;
                if let Some(literal) = self.static_string(bytes) {
                    return self.store(dest, literal.into());
                }
                self.emit_literal(dest, bytes.as_bytes(), "hew_string_literal_new")
            }
            PhysicalConst::LiteralBytes(id) => {
                let text = self.module.string_literals.get(id).ok_or_else(|| {
                    CodegenError::FailClosed(format!("missing physical string literal {}", id.0))
                })?;
                let (address, _) = self.literal_data(text.as_bytes())?;
                self.store(dest, address.into())
            }
            PhysicalConst::Bytes(id) => {
                let bytes = self.module.bytes_literals.get(id).ok_or_else(|| {
                    CodegenError::FailClosed(format!("missing physical bytes literal {}", id.0))
                })?;
                self.emit_literal(dest, bytes, "hew_bytes_literal_new")
            }
        }
    }

    /// A private constant holding literal bytes, with its runtime ABI length.
    pub(super) fn literal_data(
        &self,
        bytes: &[u8],
    ) -> CodegenResult<(PointerValue<'ctx>, IntValue<'ctx>)> {
        let len = u32::try_from(bytes.len())
            .map_err(|_| CodegenError::FailClosed("literal exceeds the u32 runtime ABI".into()))?;
        let data = self.ctx.const_string(bytes, false);
        let name = content_name("physical.literal", bytes);
        let global = super::control::shared_constant(self.llvm, &name, data.into());
        global.set_linkage(Linkage::Private);
        Ok((
            global.as_pointer_value(),
            self.ctx.i32_type().const_int(u64::from(len), false),
        ))
    }

    /// An immortal managed string holding `text`, laid out exactly as the
    /// runtime allocates one, in read-only image memory. Its owner count is
    /// `STRING_IMMORTAL_REFCOUNT`, so retain and release never write it,
    /// append copies it, and budget accounting charges nothing for it.
    ///
    /// The empty string is the canonical null. None for an image that can be
    /// unloaded while its values live on (a hew-live generation), where a
    /// pointer into the image would dangle.
    pub(super) fn static_string(&self, text: &str) -> Option<PointerValue<'ctx>> {
        if !text.is_empty()
            && self
                .llvm
                .get_global(hew_cabi::live::SYMBOL_CODE_OWNER)
                .is_some()
        {
            return None;
        }
        Some(self.borrowed_string_literal(text))
    }

    /// A caller that copies the text during this invocation can also borrow
    /// it from a live generation. The pointer must not escape that generation.
    pub(super) fn borrowed_string_literal(&self, text: &str) -> PointerValue<'ctx> {
        if text.is_empty() {
            return self.ctx.ptr_type(AddressSpace::default()).const_null();
        }
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let word_bytes = self.target_data.get_abi_size(&word);
        let header_ty = runtime_abi::string_header::RECORD.llvm_type(self.ctx, self.target_data);
        let byte_len = text.len() as u64;
        let scalar_len = text.chars().count() as u64;
        let header = runtime_abi::string_header::RECORD.constant(
            header_ty,
            &[
                (
                    runtime_abi::string_header::BYTE_LEN,
                    word.const_int(byte_len, false).into(),
                ),
                (
                    runtime_abi::string_header::CAPACITY,
                    word.const_int(byte_len, false).into(),
                ),
                (
                    runtime_abi::string_header::SCALAR_LEN,
                    word.const_int(scalar_len, false).into(),
                ),
                (
                    runtime_abi::string_header::RC,
                    self.ctx
                        .i32_type()
                        .const_int(u64::from(hew_cabi::string::STRING_IMMORTAL_REFCOUNT), false)
                        .into(),
                ),
            ],
        );
        let bytes = self.ctx.const_string(text.as_bytes(), false);
        let mut fields = vec![header.into(), bytes.into()];
        if scalar_len != byte_len {
            // A non-ASCII string keeps the byte offset of every `INDEX_STRIDE`-th
            // scalar in a word table at the word-aligned end of its byte capacity.
            let stride = hew_cabi::string::INDEX_STRIDE;
            let mut table = vec![word.const_zero(); text.len().div_ceil(stride)];
            for (scalar, (offset, _)) in text.char_indices().enumerate() {
                if scalar % stride == 0 {
                    table[scalar / stride] = word.const_int(offset as u64, false);
                }
            }
            fields.push(word.const_array(&table).into());
        }
        let value = self.ctx.const_struct(&fields, false);
        let name = content_name("physical.string", text.as_bytes());
        let global = super::control::shared_constant(self.llvm, &name, value.into());
        global.set_linkage(Linkage::Private);
        global.set_unnamed_addr(true);
        global.set_alignment(u32::try_from(word_bytes).unwrap_or(8));
        global.as_pointer_value()
    }

    fn emit_literal(&self, dest: StorageId, bytes: &[u8], symbol: &str) -> CodegenResult<()> {
        if bytes.is_empty() {
            // Both native empty carriers have no allocation: a null string
            // pointer or a byte triple with a null backing and zero range.
            let ty = llvm_type(self.ctx, &self.slot_layout(dest)?.repr)?;
            return self.store(dest, ty.const_zero());
        }
        let (global, len) = self.literal_data(bytes)?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let function = get_or_declare_external(
            self.llvm,
            symbol,
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), self.ctx.i32_type().into(), ptr.into()], false),
        )?;
        self.builder
            .build_call(
                function,
                &[
                    global.into(),
                    len.into(),
                    self.slots[dest.0 as usize].into(),
                ],
                "literal.new",
            )
            .llvm_ctx("create owned physical literal")?;
        Ok(())
    }

    fn emit_binary(
        &self,
        dest: StorageId,
        op: BinaryOp,
        lhs: StorageId,
        rhs: StorageId,
    ) -> CodegenResult<()> {
        let left = self.load(lhs, "binary.left")?;
        let right = self.load(rhs, "binary.right")?;
        let ty = &self.storage(lhs)?.ty;
        let mut value: BasicValueEnum<'ctx> = match (left, right) {
            (BasicValueEnum::IntValue(left), BasicValueEnum::IntValue(right)) => {
                emit_integer_binary(&self.builder, op, left, right, is_signed(ty))?.into()
            }
            (BasicValueEnum::FloatValue(left), BasicValueEnum::FloatValue(right)) => {
                emit_float_binary(&self.builder, op, left, right)?
            }
            _ => {
                return Err(CodegenError::FailClosed(
                    "physical binary operands have unsupported carriers".into(),
                ));
            }
        };
        if self.storage(dest)?.ty == ResolvedTy::Bool {
            let int = value.into_int_value();
            let bool_ty = llvm_type(self.ctx, &self.slot_layout(dest)?.repr)?.into_int_type();
            if int.get_type() != bool_ty {
                value = self
                    .builder
                    .build_int_z_extend(int, bool_ty, "bool.widen")
                    .llvm_ctx("widen physical boolean result")?
                    .into();
            }
        }
        self.store(dest, value)
    }

    fn emit_cast(&self, dest: StorageId, source: StorageId, to: &ResolvedTy) -> CodegenResult<()> {
        let value = self.load(source, "cast.source")?;
        let target = llvm_type(self.ctx, &self.slot_layout(dest)?.repr)?;
        let source_ty = &self.storage(source)?.ty;
        let cast = match (value, target) {
            // An integer is `true` when it is non-zero; a truncating cast
            // would keep only the low bits.
            (BasicValueEnum::IntValue(value), BasicTypeEnum::IntType(target))
                if *to == ResolvedTy::Bool && *source_ty != ResolvedTy::Bool =>
            {
                let nonzero = self
                    .builder
                    .build_int_compare(
                        IntPredicate::NE,
                        value,
                        value.get_type().const_zero(),
                        "int.to.bool",
                    )
                    .llvm_ctx("emit integer-to-bool test")?;
                self.builder
                    .build_int_z_extend(nonzero, target, "bool.widen")
                    .llvm_ctx("widen integer-to-bool result")?
                    .into()
            }
            (BasicValueEnum::IntValue(value), BasicTypeEnum::IntType(target)) => self
                .builder
                .build_int_cast_sign_flag(value, target, is_signed(source_ty), "int.cast")
                .llvm_ctx("emit physical integer cast")?
                .into(),
            (BasicValueEnum::FloatValue(value), BasicTypeEnum::FloatType(target)) => self
                .builder
                .build_float_cast(value, target, "float.cast")
                .llvm_ctx("emit physical float cast")?
                .into(),
            (BasicValueEnum::IntValue(value), BasicTypeEnum::FloatType(target)) => {
                if is_signed(source_ty) {
                    self.builder
                        .build_signed_int_to_float(value, target, "signed.to.float")
                        .llvm_ctx("emit signed integer-to-float cast")?
                        .into()
                } else {
                    self.builder
                        .build_unsigned_int_to_float(value, target, "unsigned.to.float")
                        .llvm_ctx("emit unsigned integer-to-float cast")?
                        .into()
                }
            }
            (BasicValueEnum::FloatValue(value), BasicTypeEnum::IntType(target)) => {
                // Plain `fptosi`/`fptoui` are LLVM poison for out-of-range and
                // non-finite inputs. The spec guarantees saturating semantics
                // (MAX/MIN on overflow, 0 on NaN) for every `as` float-to-int
                // cast, so the saturating intrinsics are the only correct
                // lowering here (see HEW-SPEC-2026.md's float-to-integer
                // cast table).
                let name = if is_signed(to) {
                    "llvm.fptosi.sat"
                } else {
                    "llvm.fptoui.sat"
                };
                let declaration = Intrinsic::find(name)
                    .and_then(|intrinsic| {
                        intrinsic
                            .get_declaration(self.llvm, &[target.into(), value.get_type().into()])
                    })
                    .ok_or_else(|| {
                        CodegenError::FailClosed(format!(
                            "LLVM cast intrinsic `{name}` is unavailable"
                        ))
                    })?;
                self.runtime_call_value(declaration, &[value.into()], "float.to.int.sat")?
            }
            _ => {
                return Err(CodegenError::FailClosed(
                    "physical cast has unsupported carriers".into(),
                ));
            }
        };
        self.store(dest, cast)
    }

    pub(super) fn clone_value(
        &self,
        source: StorageId,
        action: CloneAction,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let value = self.load(source, "clone.source")?;
        self.value_emitter()
            .clone_loaded_value(value, self.slot_layout(source)?, action)
    }

    fn destroy_value(
        &self,
        source: StorageId,
        action: DestroyAction,
        cleanup: &PhysicalCleanup,
    ) -> CodegenResult<()> {
        if self.destroy_certified_contents(source, cleanup)? {
            return Ok(());
        }
        // An actor state seat is its own single leaf. A take earlier in the
        // turn may have left it empty on some paths, and its occupancy flag
        // records which.
        let next = match cleanup.leaf(source) {
            Some(hew_mir::physical::LeafContents::Absent) => return Ok(()),
            Some(hew_mir::physical::LeafContents::Conditional) => {
                let initialized = self.place_initialized(source)?;
                let drop = self.ctx.append_basic_block(self.value, "seat.drop");
                let next = self.ctx.append_basic_block(self.value, "seat.next");
                self.builder
                    .build_conditional_branch(initialized, drop, next)
                    .llvm_ctx("test actor state seat occupancy before release")?;
                self.builder.position_at_end(drop);
                Some(next)
            }
            Some(hew_mir::physical::LeafContents::Present) | None => None,
        };
        let value = self.load(source, "destroy.source")?;
        self.clear_owned(source)?;
        self.release_stored(value, source, action)?;
        if let Some(next) = next {
            self.builder
                .build_unconditional_branch(next)
                .llvm_ctx("finish actor state seat release")?;
            self.builder.position_at_end(next);
        }
        Ok(())
    }

    /// Release an operand this emitter still owns on an operation's own
    /// failure path. There is no SIR cleanup site here, so every leaf that
    /// holds contents at run time is released.
    pub(super) fn destroy_owned_operand(
        &self,
        source: StorageId,
        action: DestroyAction,
    ) -> CodegenResult<()> {
        if self.destroy_initialized_contents(source)? {
            return Ok(());
        }
        let value = self.load(source, "destroy.source")?;
        self.clear_owned(source)?;
        self.release_loaded(value, self.slot_layout(source)?, action)
    }
}

// Without native source locations, walk blocks in their physical order.
#[cfg(not(feature = "llvm"))]
impl FunctionEmitter<'_, '_> {
    pub(super) fn emit(self, plan: &hew_mir::physical::PhysicalLoopPlan) -> CodegenResult<()> {
        for block in &self.function.blocks {
            self.emit_block(block, plan)?;
            self.ctx.site.set(None);
        }
        Ok(())
    }

    fn emit_operations(&self, block: &PhysicalBlock) -> CodegenResult<()> {
        self.emit_coverage(block)?;
        // The final site in a block belongs to its terminator. Keep the site
        // on generated instructions so a later import refusal points to the call.
        let attribution = self.module.debug.functions.get(&self.function.callable);
        let locate = |index: usize| {
            self.ctx.site.set(attribution.and_then(|body| {
                let site = body.sites.get(&(block.id, index as u32))?;
                Some(inkwell::SourceSite {
                    file: body.file,
                    offset: site.offset,
                })
            }));
        };
        for (index, operation) in block.ops.iter().enumerate() {
            locate(index);
            self.emit_op_at(block.id, index, operation)?;
        }
        self.releasing_last.set(false);
        locate(block.ops.len());
        Ok(())
    }
}

#[cfg(feature = "llvm")]
impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn emit(self, plan: &hew_mir::physical::PhysicalLoopPlan) -> CodegenResult<()> {
        for block in &self.function.blocks {
            let tail = self.value.get_last_basic_block();
            self.emit_block(block, plan)?;
            self.keep_with_block(block, tail);
        }
        self.group_by_line();
        Ok(())
    }

    fn emit_operations(&self, block: &PhysicalBlock) -> CodegenResult<()> {
        // Blocks are emitted in id order, not execution order, so a block
        // opens on its own first source point rather than inheriting the
        // line of whichever block was emitted before it.
        let leading_binding = self.enter_block(block);
        self.emit_coverage(block)?;
        for (index, operation) in block.ops.iter().enumerate() {
            self.locate(block.id, index);
            self.emit_op_at(block.id, index, operation)?;
            self.debug_changes(block.id, index);
            if leading_binding == Some(index) {
                self.open_first_line(block);
            }
        }
        self.releasing_last.set(false);
        self.locate_terminator(block);
        Ok(())
    }

    /// Lay the blocks of an unoptimized debug build out line by line.
    ///
    /// Physical blocks follow block ids, and a source line's code (checked
    /// arithmetic's fault landings, join and exit blocks) lands in several of
    /// them, so a line would resume after later lines and start a second
    /// statement. Grouping blocks by the line they open with, in order of
    /// first appearance, keeps each line's code contiguous. A block with no
    /// line of its own stays with the block before it. The optimizer lays out
    /// optimized builds itself, so those are left alone.
    fn group_by_line(&self) {
        let Some((emitter, ..)) = &self.debug else {
            return;
        };
        if emitter.optimized() {
            return;
        }
        let mut groups: Vec<(u32, Vec<BasicBlock<'ctx>>)> = Vec::new();
        let mut current = 0;
        let mut blocks = self.value.get_basic_blocks().into_iter();
        let Some(entry) = blocks.next() else {
            return;
        };
        for block in blocks {
            let line = block
                .get_instructions()
                .filter_map(|instruction| instruction.get_debug_location())
                .map(|location| location.get_line())
                .find(|line| *line != 0);
            if let Some(line) = line {
                current = line;
            }
            match groups.iter_mut().find(|(key, _)| *key == current) {
                Some((_, members)) => members.push(block),
                None => groups.push((current, vec![block])),
            }
        }
        let mut anchor = entry;
        for block in groups.into_iter().flat_map(|(_, members)| members) {
            if block.move_after(anchor).is_ok() {
                anchor = block;
            }
        }
    }

    /// Lay the LLVM blocks a physical block's emission created (checked
    /// arithmetic's fault and continuation arms, call status dispatch)
    /// directly after it, in creation order, with the fault landings it
    /// branches to. A source line's code then stays
    /// contiguous, so it starts one statement, instead of resuming after
    /// whichever physical blocks the function's tail happened to hold.
    fn keep_with_block(&self, block: &PhysicalBlock, tail: Option<BasicBlock<'ctx>>) {
        let mut created = Vec::new();
        let mut next = tail.and_then(|tail| tail.get_next_basic_block());
        while let Some(current) = next {
            created.push(current);
            next = current.get_next_basic_block();
        }
        let mut anchor = self.blocks[&block.id];
        while let Some(last) = anchor
            .get_next_basic_block()
            .filter(|candidate| created.first() == Some(candidate))
        {
            anchor = last;
            created.remove(0);
        }
        for moved in created {
            moved.move_after(anchor).ok();
            anchor = moved;
        }
        // A checked operation's fault landing runs on the operation's own
        // line, so it follows the operation instead of reopening that line
        // after later code.
        if let PhysicalTerminator::CheckedBinary { failures, .. } = &block.terminator {
            for failure in failures {
                if let Some(landing) = self.blocks.get(&failure.edge.target) {
                    if *landing != anchor && landing.move_after(anchor).is_ok() {
                        anchor = *landing;
                    }
                }
            }
        }
    }

    /// Open a block at the earliest source point anything in it names, or at
    /// line 0 when it names none: such a block is cleanup or fault plumbing.
    ///
    /// A block that follows a call or a suspension can begin by storing the
    /// result in its local. The store names no source point, and under the next
    /// statement's line a breakpoint there would stop before the local holds its
    /// value. It runs on line 0; the returned operation is the last such store,
    /// after which [`Self::open_first_line`] begins the statement.
    fn enter_block(&self, block: &PhysicalBlock) -> Option<usize> {
        let (emitter, function_debug, attribution) = self.debug.as_ref()?;
        let leading_binding = if block.id == self.function.entry {
            None
        } else {
            attribution
                .changes
                .range((block.id, 0)..=(block.id, u32::MAX))
                .take_while(|((_, index), _)| {
                    attribution
                        .sites
                        .range((block.id, 0)..=(block.id, *index))
                        .next()
                        .is_none()
                })
                .filter(|(_, change)| !change.bound.is_empty())
                .last()
                .map(|((_, index), _)| *index as usize)
        };
        if leading_binding.is_some() {
            self.builder.set_current_debug_location(
                emitter.unattributed_location(self.ctx, function_debug),
            );
        } else {
            self.open_first_line(block);
        }
        // Unoptimized value ranges follow the order blocks are laid out, not
        // the order they run, so each block states which locals hold a value
        // on entry. A debugger then never carries one block's reading into
        // another.
        if let Some(insertion) = self.builder.get_insert_block() {
            let held = attribution.available.get(&block.id);
            emitter.restate_locals(
                self.ctx,
                function_debug,
                held.map(Vec::as_slice).unwrap_or_default(),
                insertion,
            );
        }
        leading_binding
    }

    /// Point the builder at the earliest source point a block names.
    fn open_first_line(&self, block: &PhysicalBlock) {
        let Some((emitter, function_debug, attribution)) = &self.debug else {
            return;
        };
        let first = attribution
            .sites
            .range((block.id, 0)..=(block.id, u32::MAX))
            .next()
            .map(|(_, site)| *site)
            // The entry's own jump to the first statement is that statement's
            // first instruction, where `prologue_end` lands. An entry that
            // first moves its parameters into place does so before it.
            .or_else(|| {
                (block.id == self.function.entry && block.ops.is_empty())
                    .then(|| debug::first_site_from(self.function, attribution, block.id))
                    .flatten()
            });
        let location = first.map_or_else(
            || emitter.unattributed_location(self.ctx, function_debug),
            |site| emitter.location(self.ctx, function_debug, site),
        );
        self.builder.set_current_debug_location(location);
    }

    /// Point the builder at the source this operation lowered from. An
    /// operation with no source point keeps the location of the last one in
    /// this block that had one.
    fn locate(&self, block: BlockId, index: usize) {
        let Some((emitter, function_debug, attribution)) = &self.debug else {
            return;
        };
        let Ok(index) = u32::try_from(index) else {
            return;
        };
        let Some(site) = attribution.sites.get(&(block, index)) else {
            return;
        };
        self.builder
            .set_current_debug_location(emitter.location(self.ctx, function_debug, *site));
    }

    /// Point the builder at the source a terminator lowered from.
    ///
    /// A safepoint or stack check has no source of its own: it runs on the way
    /// into the code it continues with. It takes that code's first source point,
    /// so the entry poll belongs to the first statement (where `prologue_end`
    /// lands, after every parameter is stored) and a loop's back-edge poll to
    /// the loop header, instead of opening a line of its own.
    fn locate_terminator(&self, block: &PhysicalBlock) {
        let Some((emitter, function_debug, attribution)) = &self.debug else {
            return;
        };
        let index = u32::try_from(block.ops.len())
            .expect("verified physical operation count fits a u32 index");
        if attribution.sites.contains_key(&(block.id, index)) {
            self.locate(block.id, block.ops.len());
            return;
        }
        let normal = match &block.terminator {
            PhysicalTerminator::Safepoint { normal, .. }
            | PhysicalTerminator::StackCheck { normal, .. } => normal,
            PhysicalTerminator::Goto(edge) if block.id == self.function.entry => edge,
            _ => return,
        };
        if let Some(site) = debug::first_site_from(self.function, attribution, normal.target) {
            self.builder.set_current_debug_location(emitter.location(
                self.ctx,
                function_debug,
                site,
            ));
        }
    }

    /// Apply what the verifier proved about which locals hold a value after
    /// operation `index` of `block`.
    fn debug_changes(&self, block: BlockId, index: usize) {
        let (Some((emitter, function_debug, attribution)), Some(insertion)) =
            (&self.debug, self.builder.get_insert_block())
        else {
            return;
        };
        let Some(change) = u32::try_from(index)
            .ok()
            .and_then(|index| attribution.changes.get(&(block, index)))
        else {
            return;
        };
        emitter.change_locals(self.ctx, function_debug, change, insertion);
    }
}

/// A name that follows from what the constant holds. A number would follow
/// from every constant before it, and change with any of them.
fn content_name(kind: &str, contents: &[u8]) -> String {
    use sha2::Digest as _;
    let hash = sha2::Sha256::digest(contents);
    let hash = u64::from_le_bytes(hash[..8].try_into().expect("a hash has 32 bytes"));
    format!("{kind}.{hash:016x}")
}
