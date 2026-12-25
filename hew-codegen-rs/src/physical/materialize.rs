//! Execute the verified acquisition plan before publishing a managed value.

use super::*;
use hew_mir::physical::{PhysicalManagedSource, PhysicalMaterialization};

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn publish_managed_result(
        &self,
        result: StorageId,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let ty = &self.storage(result)?.ty;
        let layout = self.managed_value_layout(ty)?;
        let cleanup = self
            .value_emitter()
            .entry_scratch(pointer.into(), "publication.cleanup")?;
        self.set_capture_initialized(result, false)?;
        self.set_place_initialized(result, false)?;
        let publish = get_or_declare_external(
            self.llvm,
            "hew_budget_publish_value",
            self.ctx.i32_type().fn_type(&[pointer.into(); 3], false),
        )?;
        let status = self
            .runtime_call_value(
                publish,
                &[
                    layout.into(),
                    self.slots[result.0 as usize].into(),
                    cleanup.into(),
                ],
                "publication.status",
            )?
            .into_int_value();
        let accepted = self
            .ctx
            .append_basic_block(self.value, "publication.accepted");
        let refused = self
            .ctx
            .append_basic_block(self.value, "publication.refused");
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "publication.ok",
            )
            .llvm_ctx("inspect private result acquisition")?;
        self.builder
            .build_conditional_branch(ok, accepted, refused)
            .llvm_ctx("publish only an acquired managed result")?;
        self.builder.position_at_end(refused);
        self.clear_owned(result)?;
        self.initialize_active_fault(hew_runtime::internal::types::HEW_TRAP_HEAP_EXCEEDED)?;
        let cursor = self
            .builder
            .build_load(pointer, cleanup, "publication.cleanup")
            .llvm_ctx("take unpublished result cleanup")?
            .into_pointer_value();
        // Refusal transfers only this result into the cursor. A non-observable
        // drop can drain synchronously even inside a resumable caller.
        let effects = &self.module.releases;
        let frame = self.frame.as_ref().filter(|_| {
            self.module.managed_types[ty]
                .recipe
                .destroy
                .is_some_and(|action| {
                    effects.suspends(action)
                        || effects.raises_fault(action)
                        || effects.runs_user_code(action)
                })
        });
        release::drain(&self.value_emitter(), frame, cursor)?;
        self.emit_edge(failure)?;
        self.builder.position_at_end(accepted);
        Ok(())
    }

    fn managed_input_slot(
        &self,
        input: &hew_mir::physical::PhysicalManagedInput,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let value = match input.source {
            PhysicalManagedSource::Value(source) => return Ok(self.slots[source.0 as usize]),
            PhysicalManagedSource::AggregateField { source, field } => {
                let aggregate = self.load(source, "budget.aggregate")?.into_struct_value();
                self.builder
                    .build_extract_value(aggregate, field, "budget.field")
                    .llvm_ctx("read the selected managed field")?
            }
            PhysicalManagedSource::VariantField {
                source,
                variant,
                field,
                glue,
            } => {
                let payload = self.variant_field_payload(source, variant, glue)?;
                self.builder
                    .build_extract_value(payload, field, "budget.variant.field")
                    .llvm_ctx("read the selected managed variant field")?
            }
        };
        let slot = self
            .value_emitter()
            .entry_scratch(value.get_type(), "budget.input")?;
        self.builder
            .build_store(slot, value)
            .llvm_ctx("snapshot the managed field carrier")?;
        Ok(slot)
    }

    pub(super) fn emit_materialization(
        &self,
        operations: &[PhysicalOp],
        plan: &PhysicalMaterialization,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let i64_ty = self.ctx.i64_type();
        let size_ty = self.ctx.ptr_sized_int_type(self.target_data, None);
        let state = self
            .frame
            .as_ref()
            .map_or(pointer.const_null(), |frame| frame.state);
        // Prepared receivers are loans or pending moves. Establish uniqueness
        // before the task snapshots its inputs so a refused clone leaves every
        // owner on the managed operation's ordinary failure edge.
        if let [PhysicalOp::TaskInvoke {
            callee:
                hew_mir::physical::PhysicalInvocationCallee::Dyn {
                    receiver,
                    access: hew_mir::physical::DynAccess::Detach,
                    ..
                },
            ..
        }] = operations
        {
            let status = self.detach_dyn_receiver(*receiver)?;
            self.enter_acquired(status, failure)?;
        }
        if let [PhysicalOp::Clone { action, .. }
        | PhysicalOp::AggregateProjectCopy { action, .. }
        | PhysicalOp::VariantProjectCopy { action, .. }] = operations
        {
            if self.value_emitter().calls_clone(*action) {
                let [input] = plan.inputs.as_slice() else {
                    return Err(CodegenError::FailClosed(
                        "a copy materializes exactly one input".into(),
                    ));
                };
                let source = self.managed_input_slot(input)?;
                self.copy_authored(&input.ty, source, plan.result, failure)?;
                return self.emit_edge(normal);
            }
        }
        if let [PhysicalOp::ArrayRepeat { dest, seed, glue }] = operations {
            if self.array_repeat_calls_clone(*glue)? {
                self.emit_checked_array_repeat(*dest, *seed, *glue, failure)?;
                return self.emit_edge(normal);
            }
        }
        // The source's `.clone()` of a shared trait object builds a box of
        // its own from the borrowed source. A refused copy published nothing.
        if let [PhysicalOp::Clone {
            dest,
            source,
            action: CloneAction::TraitObjectDetach,
        }] = operations
        {
            let status = self.clone_dyn_payload(*source, *dest)?;
            self.enter_acquired(status, failure)?;
            return self.emit_edge(normal);
        }
        if let [operation @ PhysicalOp::Clone {
            dest,
            source,
            action,
        }] = operations
        {
            let ty = &self.storage(*dest)?.ty;
            if matches!(
                action,
                CloneAction::StringRetain
                    | CloneAction::TraitObjectRetain
                    | CloneAction::BytesRetain
                    | CloneAction::Vector(_)
                    | CloneAction::Array(_)
                    | CloneAction::Map(_)
                    | CloneAction::Set(_)
            ) {
                // The result aliases the exact input backing. Acquire that edge
                // once before an infallible physical retain.
                let acquire = get_or_declare_external(
                    self.llvm,
                    "hew_budget_acquire_alias",
                    self.ctx.i32_type().fn_type(&[pointer.into(); 3], false),
                )?;
                let layout = self.managed_value_layout(ty)?;
                let slot = self.slots[source.0 as usize];
                let status = self
                    .runtime_call_value(
                        acquire,
                        &[state.into(), layout.into(), slot.into()],
                        "budget.alias",
                    )?
                    .into_int_value();
                self.enter_acquired(status, failure)?;
                self.emit_op(operation)?;
                return self.emit_edge(normal);
            }
            // A weak or actor handle still needs its physical retain, but
            // owns no budgeted backing.
            if !self.module.managed_types[ty].shape.has_managed_children() {
                self.emit_op(operation)?;
                return self.emit_edge(normal);
            }
        }
        // A string literal is its own whole payload: one runtime step reserves,
        // builds and adopts it, keeping every literal site small enough to inline.
        if let [PhysicalOp::Const {
            dest,
            value: PhysicalConst::String(literal),
        }] = operations
        {
            if *dest == plan.result && plan.inputs.is_empty() && !plan.start_task {
                let bytes = self.module.string_literals.get(literal).ok_or_else(|| {
                    CodegenError::FailClosed("checked string literal is absent".into())
                })?;
                // An immortal literal lives in the image and owns no heap
                // storage, so it has nothing to reserve and cannot be refused.
                if let Some(value) = self.static_string(bytes) {
                    self.builder
                        .build_store(self.slots[dest.0 as usize], value)
                        .llvm_ctx("store immortal string literal")?;
                    return self.emit_edge(normal);
                }
                let (data, len) = self.literal_data(bytes.as_bytes())?;
                let layout = self.managed_value_layout(&self.storage(*dest)?.ty)?;
                let literal = get_or_declare_external(
                    self.llvm,
                    "hew_budget_string_literal",
                    self.ctx.i32_type().fn_type(
                        &[
                            pointer.into(),
                            pointer.into(),
                            self.ctx.i32_type().into(),
                            pointer.into(),
                            pointer.into(),
                        ],
                        false,
                    ),
                )?;
                let status = self
                    .runtime_call_value(
                        literal,
                        &[
                            state.into(),
                            data.into(),
                            len.into(),
                            layout.into(),
                            self.slots[dest.0 as usize].into(),
                        ],
                        "budget.literal",
                    )?
                    .into_int_value();
                self.enter_acquired(status, failure)?;
                return self.emit_edge(normal);
            }
        }
        let permit = self
            .value_emitter()
            .entry_scratch(pointer.into(), "budget.permit")?;
        self.builder
            .build_store(permit, pointer.const_null())
            .llvm_ctx("clear managed permit")?;
        let input_ty = runtime_abi::managed_input::RECORD.llvm_type(self.ctx, self.target_data);
        let count = u32::try_from(plan.inputs.len())
            .map_err(|_| CodegenError::FailClosed("too many managed inputs".into()))?;
        let array_ty = input_ty.array_type(count);
        let table = self
            .value_emitter()
            .entry_scratch(array_ty.into(), "budget.inputs")?;
        for (index, input) in plan.inputs.iter().enumerate() {
            let index = u32::try_from(index).expect("checked input count");
            // SAFETY: this index selects a declared element in the input table.
            let row = unsafe {
                self.builder.build_in_bounds_gep(
                    array_ty,
                    table,
                    &[
                        self.ctx.i32_type().const_zero(),
                        self.ctx.i32_type().const_int(u64::from(index), false),
                    ],
                    "budget.input.row",
                )
            }
            .llvm_ctx("address the checked input table")?;
            let layout = self.managed_value_layout(&input.ty)?;
            let slot = self.managed_input_slot(input)?;
            let fields: [(u32, BasicValueEnum<'ctx>); 4] = [
                (runtime_abi::managed_input::LAYOUT, layout.into()),
                (runtime_abi::managed_input::SLOT, slot.into()),
                (
                    runtime_abi::managed_input::COPIES,
                    i64_ty.const_int(input.copies, false).into(),
                ),
                (
                    runtime_abi::managed_input::CONSUME,
                    self.ctx
                        .i8_type()
                        .const_int(u64::from(input.consume), false)
                        .into(),
                ),
            ];
            for (field_index, value) in fields {
                let field = self
                    .builder
                    .build_struct_gep(input_ty, row, field_index, "budget.input.field")
                    .llvm_ctx("address managed input metadata")?;
                self.builder
                    .build_store(field, value)
                    .llvm_ctx("write managed input metadata")?;
            }
        }
        let status = if let Some(bytes) = plan.fresh_bytes {
            let fresh = if let Some(length) = plan.bytes_literal_length {
                let capacity = get_or_declare_external(
                    self.llvm,
                    "hew_bytes_literal_capacity",
                    i64_ty.fn_type(&[self.ctx.i32_type().into()], false),
                )?;
                self.runtime_call_value(
                    capacity,
                    &[self
                        .ctx
                        .i32_type()
                        .const_int(u64::from(length), false)
                        .into()],
                    "budget.bytes.capacity",
                )?
                .into_int_value()
            } else {
                i64_ty.const_int(bytes, false)
            };
            let begin = get_or_declare_external(
                self.llvm,
                "hew_budget_materialize_begin",
                self.ctx.i32_type().fn_type(
                    &[
                        pointer.into(),
                        i64_ty.into(),
                        pointer.into(),
                        size_ty.into(),
                        pointer.into(),
                    ],
                    false,
                ),
            )?;
            self.runtime_call_value(
                begin,
                &[
                    state.into(),
                    fresh.into(),
                    table.into(),
                    size_ty.const_int(u64::from(count), false).into(),
                    permit.into(),
                ],
                "budget.acquire",
            )?
            .into_int_value()
        } else {
            let overflow = get_or_declare_external(
                self.llvm,
                "hew_budget_materialize_overflow",
                self.ctx.i32_type().fn_type(&[pointer.into()], false),
            )?;
            self.runtime_call_value(overflow, &[state.into()], "budget.overflow")?
                .into_int_value()
        };
        self.enter_acquired(status, failure)?;
        for operation in operations {
            self.emit_op(operation)?;
        }
        let permit = self
            .builder
            .build_load(pointer, permit, "budget.prepared")
            .llvm_ctx("take managed permit")?
            .into_pointer_value();
        let commit = get_or_declare_external(
            self.llvm,
            "hew_budget_materialize_commit",
            self.ctx.i32_type().fn_type(&[pointer.into(); 3], false),
        )?;
        let layout = self.managed_value_layout(&self.storage(plan.result)?.ty)?;
        self.runtime_call_value(
            commit,
            &[
                permit.into(),
                layout.into(),
                self.slots[plan.result.0 as usize].into(),
            ],
            "budget.commit",
        )?;
        if plan.start_task {
            let start = get_or_declare_external(
                self.llvm,
                "hew_checked_task_start",
                self.ctx.void_type().fn_type(&[pointer.into()], false),
            )?;
            let task = self.load(plan.result, "budget.task")?;
            self.runtime_call_void(start, &[task.into()], "")?;
        }
        self.emit_edge(normal)
    }

    /// Copy a value whose recipe runs an authored `clone` into `result`'s
    /// storage. A refusal leaves through `failure` with the fault recorded and
    /// `result` empty.
    pub(super) fn copy_authored(
        &self,
        ty: &ResolvedTy,
        source: PointerValue<'ctx>,
        result: StorageId,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let layout = self.slot_layout(result)?;
        let values = self.value_emitter();
        let output = values.entry_scratch(llvm_type(self.ctx, &layout.repr)?, "copy.output")?;
        let status = values.copy_checked(self.invocation_state(), ty, source, output)?;
        self.enter_acquired(status, failure)?;
        let copy = values.load_value(output, layout, "copy.value")?;
        self.store(result, copy)
    }

    /// Continue on an accepted acquisition; a refusal leaves through `failure`
    /// with nothing published or consumed.
    pub(super) fn enter_acquired(
        &self,
        status: IntValue<'ctx>,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let accepted = self.ctx.append_basic_block(self.value, "budget.accepted");
        let refused = self.ctx.append_basic_block(self.value, "budget.refused");
        let success = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "budget.ok",
            )
            .llvm_ctx("classify managed acquisition")?;
        self.builder
            .build_conditional_branch(success, accepted, refused)
            .llvm_ctx("route checked acquisition")?;
        self.builder.position_at_end(refused);
        self.emit_edge(failure)?;
        self.builder.position_at_end(accepted);
        Ok(())
    }
}
