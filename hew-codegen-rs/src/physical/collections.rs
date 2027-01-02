//! Array, vector, map and set operations.

use super::*;
#[cfg(feature = "llvm")]
use inkwell::values::BasicValue as _;
use runtime_abi::vector_header;

/// The C-ABI `HewVec` prefix used by checked element access.
pub(super) fn vector_header_type<'ctx>(
    ctx: &'ctx Context,
    target: &TargetData,
) -> inkwell::types::StructType<'ctx> {
    runtime_abi::vector_header::RECORD.llvm_type(ctx, target)
}

impl<'a, 'ctx> FunctionEmitter<'a, 'ctx> {
    /// The invocation that owns managed storage charged by this body: its
    /// coroutine frame's, a loop chunk's caller's, or none in a plain body.
    pub(super) fn invocation_state(&self) -> PointerValue<'ctx> {
        self.frame.as_ref().map_or_else(
            || {
                self.chunk_invocation
                    .unwrap_or_else(|| self.ctx.ptr_type(AddressSpace::default()).const_null())
            },
            |frame| frame.state,
        )
    }

    /// Call a runtime operation that may copy an element, key or value. When
    /// `copies` says such a copy runs an authored `clone`, a fault it raises
    /// becomes this frame's.
    pub(super) fn copying_call(
        &self,
        copies: bool,
        function: FunctionValue<'ctx>,
        arguments: &[BasicMetadataValueEnum<'ctx>],
        name: &str,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let call = || self.runtime_call_value(function, arguments, name);
        if copies {
            self.value_emitter().emit_release_in_sink(call)
        } else {
            call()
        }
    }

    fn recipes_call_clone(&self, recipes: &[&PhysicalValueRecipe]) -> bool {
        let values = self.value_emitter();
        recipes
            .iter()
            .filter_map(|recipe| recipe.clone)
            .any(|action| values.calls_clone(action))
    }

    /// Caller suspension frame for draining a bounded number of displaced
    /// owners. Non-suspending, non-faulting drops with no user code drain
    /// synchronously even inside a resumable caller, matching
    /// `publish_managed_result`. Bulk clears keep `self.frame` so the release
    /// walker can still split large counts across turns.
    pub(super) fn displaced_drain_frame(
        &self,
        recipes: &[&PhysicalValueRecipe],
    ) -> Option<&coro::Frame<'ctx>> {
        let effects = &self.module.releases;
        self.frame.as_ref().filter(|_| {
            recipes.iter().any(|recipe| {
                recipe
                    .destroy
                    .is_some_and(|action| !effects.completes_in_place(action))
            })
        })
    }

    fn make_vector_unique(
        &self,
        copies: bool,
        vector: PointerValue<'ctx>,
        failure: &PhysicalEdge,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let unique = self.vector_buffer_unique_inline(vector)?;
        let shared = self
            .ctx
            .append_basic_block(self.value, "vector.detach.shared");
        let done = self
            .ctx
            .append_basic_block(self.value, "vector.detach.done");
        let fast_bb = self.builder.get_insert_block().ok_or_else(|| {
            CodegenError::FailClosed("vector detach lacks an active basic block".into())
        })?;
        let branch = self
            .builder
            .build_conditional_branch(unique, done, shared)
            .llvm_ctx("select unshared vector fast path")?;
        attach_branch_weights(self.ctx, branch, 1 << 12, 1)?;
        self.builder.position_at_end(shared);
        let scratch = self
            .value_emitter()
            .entry_scratch(pointer.into(), "vector.detach.slot")?;
        self.builder
            .build_store(scratch, vector)
            .llvm_ctx("stage shared vector handle for detach")?;
        let function = runtime_abi::declare(self.ctx, self.llvm, "hew_vec_make_unique_managed")?;
        let status = self
            .copying_call(
                copies,
                function,
                &[scratch.into(), self.invocation_state().into()],
                "vector.detach.status",
            )?
            .into_int_value();
        self.check_budget_status(status, failure)?;
        let detached = self
            .builder
            .build_load(pointer, scratch, "vector.detached")
            .llvm_ctx("load detached vector pointer")?
            .into_pointer_value();
        let slow_bb = self.builder.get_insert_block().ok_or_else(|| {
            CodegenError::FailClosed("vector detach slow path lacks an active basic block".into())
        })?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish shared vector detach")?;
        self.builder.position_at_end(done);
        let phi = self
            .builder
            .build_phi(pointer, "vector.unique")
            .llvm_ctx("merge unique vector handle")?;
        phi.add_incoming(&[(&vector, fast_bb), (&detached, slow_bb)]);
        Ok(phi.as_basic_value().into_pointer_value())
    }

    fn clear_table(
        &self,
        slot: PointerValue<'ctx>,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let function = runtime_abi::declare(self.ctx, self.llvm, "hew_hashmap_clear_checked")?;
        let status = self
            .value_emitter()
            .entry_scratch(self.ctx.i32_type().into(), "table.clear.status")?;
        let cursor = self
            .runtime_call_value(function, &[slot.into(), status.into()], "table.clear")?
            .into_pointer_value();
        let status = self
            .builder
            .build_load(self.ctx.i32_type(), status, "table.clear.outcome")
            .llvm_ctx("check empty table admission")?
            .into_int_value();
        self.check_budget_status(
            status,
            failure
                .ok_or_else(|| CodegenError::FailClosed("table clear lacks a quota edge".into()))?,
        )?;
        Ok(cursor)
    }

    fn vector_buffer_unique(&self, vector: PointerValue<'ctx>) -> CodegenResult<IntValue<'ctx>> {
        let function = runtime_abi::declare(self.ctx, self.llvm, "hew_vec_is_unique")?;
        Ok(self
            .runtime_call_value(function, &[vector.into()], "vector.buffer.unique")?
            .into_int_value())
    }

    /// Inline uniqueness check for a known-non-null `HewVec` handle:
    /// `(*vector).owners.load(Acquire) == 1`.
    fn vector_buffer_unique_inline(
        &self,
        vector: PointerValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let header = vector_header_type(self.ctx, target);
        let owners_slot = self
            .builder
            .build_struct_gep(header, vector, vector_header::OWNERS, "vector.owners.slot")
            .llvm_ctx("address vector owner count")?;
        let owners = self.load_owner_count(word, owners_slot, "vector.owners")?;
        self.builder
            .build_int_compare(
                IntPredicate::EQ,
                owners,
                word.const_int(1, false),
                "vector.buffer.unique",
            )
            .llvm_ctx("test unique vector owner count")
    }

    /// Read a shared buffer's owner count. A count of one acquires what the
    /// other owners did before they let go.
    pub(super) fn load_owner_count(
        &self,
        word: inkwell::types::IntType<'ctx>,
        slot: PointerValue<'ctx>,
        name: &str,
    ) -> CodegenResult<IntValue<'ctx>> {
        let owners = self
            .builder
            .build_load(word, slot, name)
            .llvm_ctx("load owner count")?;
        let load = owners
            .as_instruction_value()
            .ok_or_else(|| CodegenError::FailClosed("owner count is not read by a load".into()))?;
        load.set_atomic_ordering(inkwell::AtomicOrdering::Acquire)
            .map_err(|_| {
                CodegenError::FailClosed("failed to set acquire ordering on owner count".into())
            })?;
        load.set_alignment(self.target_data.get_abi_alignment(&word))
            .map_err(|_| {
                CodegenError::FailClosed("failed to set alignment on owner count".into())
            })?;
        Ok(owners.into_int_value())
    }

    /// A plain element's value when it fits a register. Storing the value, not
    /// copying its slot, lets LLVM keep the slot out of memory in a loop.
    fn scalar_element(
        &self,
        source: StorageId,
        layout: &PhysicalLayout,
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        matches!(
            layout.repr,
            PhysicalRepr::Integer { .. } | PhysicalRepr::Float { .. }
        )
        .then(|| self.load(source, "vector.element.value"))
        .transpose()
    }

    /// Write a plain element: its `scalar` value, or a copy of its slot.
    fn store_plain_element(
        &self,
        dst: PointerValue<'ctx>,
        source: StorageId,
        scalar: Option<BasicValueEnum<'ctx>>,
        layout: &PhysicalLayout,
    ) -> CodegenResult<()> {
        let Some(value) = scalar else {
            return self.copy_slot(dst, self.slots[source.0 as usize], layout);
        };
        self.builder
            .build_store(dst, value)
            .llvm_ctx("store plain scalar vector element")?;
        Ok(())
    }

    /// Append a plain bit-copyable element in place when the unique buffer has
    /// spare capacity. Branches to `slow` otherwise, leaving the vector and
    /// element untouched. A plain element has no clone, release or
    /// managed-storage effect, so only buffer growth and detachment need the
    /// runtime.
    fn emit_vector_plain_push(
        &self,
        vector: PointerValue<'ctx>,
        element: StorageId,
        element_ty: BasicTypeEnum<'ctx>,
        element_layout: &PhysicalLayout,
        done: inkwell::basic_block::BasicBlock<'ctx>,
        slow: inkwell::basic_block::BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let header = vector_header_type(self.ctx, target);
        let field = |index: u32, name: &str| -> CodegenResult<IntValue<'ctx>> {
            let slot = self
                .builder
                .build_struct_gep(header, vector, index, "vector.header.slot")
                .llvm_ctx("address vector header field")?;
            Ok(self
                .builder
                .build_load(word, slot, name)
                .llvm_ctx("load vector header field")?
                .into_int_value())
        };
        let len = field(vector_header::LEN, "vector.push.len")?;
        let front = field(vector_header::FRONT, "vector.push.front")?;
        let cap = field(vector_header::CAP, "vector.push.cap")?;
        // A null buffer has zero capacity, so the uniqueness read below only
        // runs for an allocated buffer.
        let used = self
            .builder
            .build_int_nuw_add(len, front, "vector.push.used")
            .llvm_ctx("count occupied vector slots")?;
        let room = self
            .builder
            .build_int_compare(IntPredicate::ULT, used, cap, "vector.push.room")
            .llvm_ctx("test spare vector capacity")?;
        let owned = self
            .ctx
            .append_basic_block(self.value, "vector.push.check.unique");
        let inline = self
            .ctx
            .append_basic_block(self.value, "vector.push.inline");
        let room_branch = self
            .builder
            .build_conditional_branch(room, owned, slow)
            .llvm_ctx("select inline vector append")?;
        attach_branch_weights(self.ctx, room_branch, 1 << 12, 1)?;
        self.builder.position_at_end(owned);
        let unique = self.vector_buffer_unique_inline(vector)?;
        let unique_branch = self
            .builder
            .build_conditional_branch(unique, inline, slow)
            .llvm_ctx("select unshared vector append")?;
        attach_branch_weights(self.ctx, unique_branch, 1 << 12, 1)?;
        self.builder.position_at_end(inline);
        let slot = self.vector_element_slot(vector, len, element_ty)?;
        let scalar = self.scalar_element(element, element_layout)?;
        self.store_plain_element(slot, element, scalar, element_layout)?;
        let next = self
            .builder
            .build_int_nuw_add(len, word.const_int(1, false), "vector.push.next")
            .llvm_ctx("extend vector length")?;
        let len_slot = self
            .builder
            .build_struct_gep(header, vector, vector_header::LEN, "vector.push.len.out")
            .llvm_ctx("address vector length")?;
        self.builder
            .build_store(len_slot, next)
            .llvm_ctx("publish vector length")?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish inline vector append")?;
        Ok(())
    }

    fn vector_length(&self, vector: PointerValue<'ctx>) -> CodegenResult<IntValue<'ctx>> {
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let slot = self
            .builder
            .build_struct_gep(
                vector_header_type(self.ctx, target),
                vector,
                vector_header::LEN,
                "vector.len.slot",
            )
            .llvm_ctx("address vector length")?;
        let length = self
            .builder
            .build_load(word, slot, "vector.len")
            .llvm_ctx("load vector length")?
            .into_int_value();
        self.builder
            .build_int_z_extend_or_bit_cast(length, self.ctx.i64_type(), "vector.length")
            .llvm_ctx("widen vector length")
    }

    fn vector_element_slot(
        &self,
        vector: PointerValue<'ctx>,
        index: IntValue<'ctx>,
        element: BasicTypeEnum<'ctx>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        // `data` is the first C-ABI field, and the element type is the stride.
        let data = self
            .builder
            .build_load(
                self.ctx.ptr_type(AddressSpace::default()),
                vector,
                "vector.data",
            )
            .llvm_ctx("load vector buffer")?
            .into_pointer_value();
        // SAFETY: the caller has checked index against the live vector length.
        unsafe {
            self.builder
                .build_in_bounds_gep(element, data, &[index], "vector.element")
                .llvm_ctx("address checked vector element")
        }
    }

    /// Copy a whole element slot, so an enum keeps the bytes of whichever
    /// variant it holds. Used both for plain bit-copyable elements and for
    /// borrowed element reads (whose loan aliases the vector's slot without
    /// cloning or dropping). The vector's buffer and a local both have the
    /// element's own alignment.
    fn copy_slot(
        &self,
        dst: PointerValue<'ctx>,
        src: PointerValue<'ctx>,
        layout: &PhysicalLayout,
    ) -> CodegenResult<()> {
        let size = self
            .ctx
            .ptr_sized_int_type(self.target_data, None)
            .const_int(layout.size, false);
        self.builder
            .build_memcpy(dst, layout.align, src, layout.align, size)
            .llvm_ctx("copy vector element slot")?;
        Ok(())
    }

    fn new_array_storage(
        &self,
        glue: PhysicalVectorId,
    ) -> CodegenResult<inkwell::values::PointerValue<'ctx>> {
        let values = self.value_emitter();
        let descriptor = values.vector_glue(glue)?;
        let ResolvedTy::Array(_, length) = &descriptor.ty else {
            return Err(CodegenError::FailClosed(
                "array construction has a non-array descriptor".into(),
            ));
        };
        let layout = self
            .llvm
            .get_global(&vector_descriptor_symbol(glue))
            .ok_or_else(|| {
                CodegenError::FailClosed("array element descriptor was not emitted".into())
            })?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let constructor = get_or_declare_external(
            self.llvm,
            "hew_vec_new_with_elem_layout_capacity",
            pointer.fn_type(&[pointer.into(), self.ctx.i64_type().into()], false),
        )?;
        Ok(self
            .runtime_call_value(
                constructor,
                &[
                    layout.as_pointer_value().into(),
                    self.ctx.i64_type().const_int(*length, false).into(),
                ],
                "array.storage",
            )?
            .into_pointer_value())
    }

    pub(super) fn emit_array_make(
        &self,
        dest: StorageId,
        fields: &[StorageId],
        glue: PhysicalVectorId,
    ) -> CodegenResult<()> {
        let array = self.new_array_storage(glue)?;
        self.store(dest, array.into())?;
        let array_slot = self.slots[dest.0 as usize];
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let push = get_or_declare_external(
            self.llvm,
            "hew_vec_push_owned_move",
            self.ctx
                .void_type()
                .fn_type(&[pointer.into(), pointer.into()], false),
        )?;
        for field in fields {
            self.runtime_call_void(
                push,
                &[array_slot.into(), self.slots[field.0 as usize].into()],
                "array.element",
            )?;
            self.clear_owned(*field)?;
        }
        Ok(())
    }

    pub(super) fn emit_array_repeat(
        &self,
        dest: StorageId,
        seed: StorageId,
        glue: PhysicalVectorId,
    ) -> CodegenResult<()> {
        let values = self.value_emitter();
        let descriptor = values.vector_glue(glue)?;
        let ResolvedTy::Array(_, length) = &descriptor.ty else {
            return Err(CodegenError::FailClosed(
                "array repeat has a non-array descriptor".into(),
            ));
        };
        let array = self.new_array_storage(glue)?;
        self.store(dest, array.into())?;
        let array_slot = self.slots[dest.0 as usize];
        if *length == 0 {
            if let Some(action) = descriptor.element.destroy {
                self.destroy_owned_operand(seed, action)?;
            }
            self.clear_owned(seed)?;
            return Ok(());
        }
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let push_ty = self
            .ctx
            .void_type()
            .fn_type(&[pointer.into(), pointer.into()], false);
        if *length > 1 {
            let push = get_or_declare_external(self.llvm, "hew_vec_push_owned", push_ty)?;
            let before = self.builder.get_insert_block().ok_or_else(|| {
                CodegenError::FailClosed("array repeat has no insertion block".into())
            })?;
            let body = self.ctx.append_basic_block(self.value, "array.repeat.copy");
            let done = self.ctx.append_basic_block(self.value, "array.repeat.done");
            self.builder
                .build_unconditional_branch(body)
                .llvm_ctx("enter array repeat")?;
            self.builder.position_at_end(body);
            let i64_ty = self.ctx.i64_type();
            let index = self
                .builder
                .build_phi(i64_ty, "array.repeat.index")
                .llvm_ctx("array repeat counter")?;
            index.add_incoming(&[(&i64_ty.const_zero(), before)]);
            self.runtime_call_void(
                push,
                &[array_slot.into(), self.slots[seed.0 as usize].into()],
                "array.repeat.element",
            )?;
            let next = self
                .builder
                .build_int_add(
                    index.as_basic_value().into_int_value(),
                    i64_ty.const_int(1, false),
                    "array.repeat.next",
                )
                .llvm_ctx("advance array repeat")?;
            let more = self
                .builder
                .build_int_compare(
                    IntPredicate::ULT,
                    next,
                    i64_ty.const_int(*length - 1, false),
                    "array.repeat.more",
                )
                .llvm_ctx("check array repeat limit")?;
            self.builder
                .build_conditional_branch(more, body, done)
                .llvm_ctx("continue array repeat")?;
            index.add_incoming(&[(&next, body)]);
            self.builder.position_at_end(done);
        }
        let push = get_or_declare_external(self.llvm, "hew_vec_push_owned_move", push_ty)?;
        self.runtime_call_void(
            push,
            &[array_slot.into(), self.slots[seed.0 as usize].into()],
            "array.repeat.last",
        )?;
        self.clear_owned(seed)?;
        Ok(())
    }

    pub(super) fn array_repeat_calls_clone(&self, glue: PhysicalVectorId) -> CodegenResult<bool> {
        let values = self.value_emitter();
        let glue = values.vector_glue(glue)?;
        Ok(!matches!(glue.ty, ResolvedTy::Array(_, 0 | 1))
            && self.recipes_call_clone(&[&glue.element]))
    }

    /// Fill an array whose element copy can fail. The runtime takes the seed
    /// only once every copy exists.
    pub(super) fn emit_checked_array_repeat(
        &self,
        dest: StorageId,
        seed: StorageId,
        glue: PhysicalVectorId,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let values = self.value_emitter();
        let descriptor = values.vector_glue(glue)?;
        let ResolvedTy::Array(_, length) = &descriptor.ty else {
            return Err(CodegenError::FailClosed(
                "array repeat has a non-array descriptor".into(),
            ));
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let output = values.entry_scratch(pointer.into(), "array.repeat.output")?;
        let repeat = runtime_abi::declare(self.ctx, self.llvm, "hew_array_repeat_checked")?;
        let status = self
            .copying_call(
                true,
                repeat,
                &[
                    self.invocation_state().into(),
                    self.managed_value_layout(&descriptor.ty)?.into(),
                    self.descriptor_pointer(&vector_descriptor_symbol(glue))?
                        .into(),
                    self.slots[seed.0 as usize].into(),
                    self.ctx.i64_type().const_int(*length, false).into(),
                    output.into(),
                ],
                "array.repeat.status",
            )?
            .into_int_value();
        self.enter_acquired(status, failure)?;
        let array = self
            .builder
            .build_load(pointer, output, "array.repeat.value")
            .llvm_ctx("take the filled array")?;
        self.store(dest, array)?;
        self.clear_owned(seed)
    }

    /// Load the compiled `*HewRegex` for the literal slot named by `index`.
    /// Every regex action addresses the module's handle array this way; the
    /// patterns are compiled once when the native module loads.
    pub(super) fn load_regex_handle(
        &self,
        index: StorageId,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let count = regex_slot_count(self.module)?.ok_or_else(|| {
            CodegenError::FailClosed("a regex operation needs a compiled pattern slot".into())
        })?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let handles = regex_handles(self.llvm)?;
        let index = self.load(index, "regex.index")?.into_int_value();
        let slot = unsafe {
            self.builder
                .build_gep(
                    ptr.array_type(count),
                    handles.as_pointer_value(),
                    &[self.ctx.i64_type().const_zero(), index],
                    "regex.slot",
                )
                .llvm_ctx("address the compiled regex slot")?
        };
        self.builder
            .build_load(ptr, slot, "regex.handle")
            .llvm_ctx("load the compiled regex handle")
    }

    pub(super) fn initialize_bounds_fault(
        &self,
        kind: u32,
        start: IntValue<'ctx>,
        end: IntValue<'ctx>,
        length: IntValue<'ctx>,
    ) -> CodegenResult<()> {
        let function = get_or_declare_external(
            self.llvm,
            "hew_fault_new_bounds",
            self.ctx.ptr_type(AddressSpace::default()).fn_type(
                &[
                    self.ctx.i32_type().into(),
                    self.ctx.i64_type().into(),
                    self.ctx.i64_type().into(),
                    self.ctx.i64_type().into(),
                ],
                false,
            ),
        )?;
        let fault = self.runtime_call_value(
            function,
            &[
                self.ctx.i32_type().const_int(u64::from(kind), false).into(),
                start.into(),
                end.into(),
                length.into(),
            ],
            "bounds.fault",
        )?;
        self.store_active_fault(fault, HEW_TRAP_INDEX_OUT_OF_BOUNDS)?;
        self.attach_active_fault_site(self.fault_site.get())
    }

    fn emit_vector_index_guard(
        &self,
        vector: PointerValue<'ctx>,
        index: IntValue<'ctx>,
        failure: &PhysicalEdge,
        swap: bool,
    ) -> CodegenResult<()> {
        let length = self.vector_length(vector)?;
        // Unsigned comparison also rejects every negative signed index.
        let in_bounds = self
            .builder
            .build_int_compare(IntPredicate::ULT, index, length, "vector.index.in.bounds")
            .llvm_ctx("check vector mutation bounds")?;
        let safe = self.ctx.append_basic_block(self.value, "vector.index.safe");
        let failed = self
            .ctx
            .append_basic_block(self.value, "vector.index.failed");
        let branch = self
            .builder
            .build_conditional_branch(in_bounds, safe, failed)
            .llvm_ctx("select vector mutation outcome")?;
        mark_likely_branch(self.ctx, branch)?;
        self.builder.position_at_end(failed);
        self.initialize_bounds_fault(
            if swap {
                hew_runtime::fault::BOUNDS_VECTOR_SWAP
            } else {
                hew_runtime::fault::BOUNDS_VECTOR_INDEX
            },
            index,
            self.ctx.i64_type().const_zero(),
            length,
        )?;
        self.emit_edge(failure)?;
        self.builder.position_at_end(safe);
        Ok(())
    }

    #[expect(
        clippy::too_many_lines,
        reason = "each vector action executes its checked storage and failure contract"
    )]
    pub(super) fn emit_vector_call(
        &self,
        block: BlockId,
        action: (PhysicalVectorOp, PhysicalVectorId),
        transfers: &[ArgumentTransfer],
        result: StorageId,
        normal: &PhysicalEdge,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let (operation, glue_id) = action;
        let values = self.value_emitter();
        let glue = values.vector_glue(glue_id)?;
        let source = |index: usize| {
            transfers.get(index).map(argument_source).ok_or_else(|| {
                CodegenError::FailClosed(format!("vector action lacks argument {index}"))
            })
        };
        let failure = || {
            failure.ok_or_else(|| {
                CodegenError::FailClosed("fallible vector action lacks its cleanup edge".into())
            })
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let i64_ty = self.ctx.i64_type();
        let element_layout = self.module.target.layout(&glue.element.ty).ok_or_else(|| {
            CodegenError::FailClosed("vector element lacks its target layout".into())
        })?;
        let inline_plain = glue.has_inline_plain_access(element_layout);
        // An element stays in its slot while it is open when nothing can release
        // the vector before the refill, or when a release would skip it.
        let in_place = glue.element.destroy.is_none() || self.direct_refills.contains(&block);
        let copies = self.recipes_call_clone(&[&glue.element]);
        if operation == PhysicalVectorOp::New {
            let descriptor = self
                .llvm
                .get_global(&vector_descriptor_symbol(glue_id))
                .ok_or_else(|| {
                    CodegenError::FailClosed("vector descriptor was not emitted".into())
                })?;
            let function = external_unary_ptr(self.ctx, self.llvm, "hew_vec_new_with_elem_layout")?;
            let value = self.runtime_call_value(
                function,
                &[descriptor.as_pointer_value().into()],
                "vector.new",
            )?;
            self.store(result, value)?;
            return self.emit_result_edge(Some(result), normal);
        }
        let receiver = source(0)?;
        let slot = self.slots[receiver.0 as usize];
        let vector = self.load(receiver, "vector.receiver")?.into_pointer_value();
        match operation {
            PhysicalVectorOp::New => unreachable!("new handled before receiver loading"),
            PhysicalVectorOp::IsUnique => {
                let unique = self.vector_buffer_unique(vector)?;
                let value = self
                    .builder
                    .build_int_z_extend(unique, self.ctx.i8_type(), "vector.unique")
                    .llvm_ctx("store the C Boolean in a Hew value")?;
                self.store(result, value.into())?;
            }
            PhysicalVectorOp::Len => {
                self.store(result, self.vector_length(vector)?.into())?;
            }
            PhysicalVectorOp::Contains => {
                return self.emit_vector_contains(
                    &glue.element.ty,
                    vector,
                    self.slots[source(1)?.0 as usize],
                    result,
                    normal,
                    failure()?,
                );
            }
            PhysicalVectorOp::Push | PhysicalVectorOp::Clear => {
                if operation == PhysicalVectorOp::Push {
                    let moved = matches!(transfers.get(1), Some(ArgumentTransfer::Move(_)));
                    let accepted = self
                        .ctx
                        .append_basic_block(self.value, "vector.push.accepted");
                    if inline_plain {
                        let runtime = self
                            .ctx
                            .append_basic_block(self.value, "vector.push.runtime");
                        self.emit_vector_plain_push(
                            vector,
                            source(1)?,
                            llvm_type(self.ctx, &element_layout.repr)?,
                            element_layout,
                            accepted,
                            runtime,
                        )?;
                        self.builder.position_at_end(runtime);
                    }
                    let function = get_or_declare_external(
                        self.llvm,
                        "hew_vec_push_managed",
                        self.ctx.i32_type().fn_type(
                            &[
                                pointer.into(),
                                pointer.into(),
                                self.ctx.i32_type().into(),
                                pointer.into(),
                            ],
                            false,
                        ),
                    )?;
                    let state = self.invocation_state();
                    let status = self
                        .copying_call(
                            copies,
                            function,
                            &[
                                slot.into(),
                                self.slots[source(1)?.0 as usize].into(),
                                self.ctx
                                    .i32_type()
                                    .const_int(u64::from(moved), false)
                                    .into(),
                                state.into(),
                            ],
                            "vector.push.status",
                        )?
                        .into_int_value();
                    self.check_budget_status(status, failure()?)?;
                    self.builder
                        .build_unconditional_branch(accepted)
                        .llvm_ctx("finish checked vector growth")?;
                    self.builder.position_at_end(accepted);
                    if moved {
                        self.clear_owned(source(1)?)?;
                    }
                } else {
                    let function =
                        external_unary_ptr(self.ctx, self.llvm, "hew_vec_clear_release")?;
                    let cursor = self
                        .runtime_call_value(function, &[slot.into()], "vector.clear")?
                        .into_pointer_value();
                    self.publish_collection(receiver, result)?;
                    release::drain(&self.value_emitter(), self.frame.as_ref(), cursor)?;
                    return self.emit_result_edge(Some(result), normal);
                }
                self.publish_collection(receiver, result)?;
            }
            PhysicalVectorOp::Swap => {
                let left = self.load(source(1)?, "vector.swap.left")?.into_int_value();
                let right = self.load(source(2)?, "vector.swap.right")?.into_int_value();
                self.emit_vector_index_guard(vector, left, failure()?, true)?;
                self.emit_vector_index_guard(vector, right, failure()?, true)?;
                let unique_vec = self.make_vector_unique(copies, vector, failure()?)?;
                if element_layout.size > 0 {
                    let element_ty = llvm_type(self.ctx, &element_layout.repr)?;
                    let left_slot = self.vector_element_slot(unique_vec, left, element_ty)?;
                    let right_slot = self.vector_element_slot(unique_vec, right, element_ty)?;
                    // The slots are one or disjoint, as a memcpy requires.
                    let scratch = values.entry_scratch(element_ty, "vector.swap.tmp")?;
                    self.copy_slot(scratch, left_slot, element_layout)?;
                    self.copy_slot(left_slot, right_slot, element_layout)?;
                    self.copy_slot(right_slot, scratch, element_layout)?;
                }
                self.store(result, unique_vec.into())?;
                self.clear_owned(receiver)?;
            }
            PhysicalVectorOp::OpenSlot { result: pair } => {
                let index = self.load(source(1)?, "vector.open.index")?.into_int_value();
                self.emit_vector_index_guard(vector, index, failure()?, false)?;
                let unique_vec = self.make_vector_unique(copies, vector, failure()?)?;
                let element_ty = llvm_type(self.ctx, &element_layout.repr)?;
                let output = if in_place {
                    self.vector_element_slot(unique_vec, index, element_ty)?
                } else {
                    let output = values.entry_scratch(element_ty, "vector.open.element")?;
                    let open = runtime_abi::declare(self.ctx, self.llvm, "hew_vec_open_slot")?;
                    self.runtime_call_void(
                        open,
                        &[unique_vec.into(), index.into(), output.into()],
                        "vector.open",
                    )?;
                    output
                };
                let element = values.load_value(output, element_layout, "vector.open.value")?;
                let payload = &values.aggregate_glue(pair)?.fields[1].ty;
                let tuple = llvm_type(self.ctx, &self.layout(payload)?.repr)?.into_struct_type();
                let record = self
                    .builder
                    .build_insert_value(tuple.const_zero(), index, 0, "vector.open.position")
                    .llvm_ctx("save vector slot index")?
                    .into_struct_value();
                let record = self
                    .builder
                    .build_insert_value(record, element, 1, "vector.open.record")
                    .llvm_ctx("save vector element owner")?
                    .into_struct_value();
                self.store_receiver_pair_value(result, receiver, unique_vec.into(), record.into())?;
            }
            PhysicalVectorOp::RefillSlot => {
                let index = self.load(source(1)?, "vector.position")?.into_int_value();
                let element = self.slots[source(2)?.0 as usize];
                if in_place {
                    let element_ty = llvm_type(self.ctx, &element_layout.repr)?;
                    let slot = self.vector_element_slot(vector, index, element_ty)?;
                    self.copy_slot(slot, element, element_layout)?;
                } else {
                    let refill = runtime_abi::declare(self.ctx, self.llvm, "hew_vec_refill_slot")?;
                    self.runtime_call_void(
                        refill,
                        &[vector.into(), index.into(), element.into()],
                        "vector.refill",
                    )?;
                }
                if matches!(transfers.get(2), Some(ArgumentTransfer::Move(_))) {
                    self.clear_owned(source(2)?)?;
                }
                self.publish_collection(receiver, result)?;
            }
            PhysicalVectorOp::Set => {
                let index = self.load(source(1)?, "vector.set.index")?.into_int_value();
                self.emit_vector_index_guard(vector, index, failure()?, false)?;
                let moved = matches!(transfers.get(2), Some(ArgumentTransfer::Move(_)));
                let scalar_value = if inline_plain {
                    self.scalar_element(source(2)?, element_layout)?
                } else {
                    None
                };
                let done = if inline_plain {
                    let element_ty = llvm_type(self.ctx, &element_layout.repr)?;
                    let inline = self.ctx.append_basic_block(self.value, "vector.set.inline");
                    let slow = self.ctx.append_basic_block(self.value, "vector.set.slow");
                    let done = self.ctx.append_basic_block(self.value, "vector.set.done");
                    let unique = self.vector_buffer_unique_inline(vector)?;
                    let branch = self
                        .builder
                        .build_conditional_branch(unique, inline, slow)
                        .llvm_ctx("select unshared vector store")?;
                    attach_branch_weights(self.ctx, branch, 1 << 12, 1)?;
                    self.builder.position_at_end(inline);
                    let elem_slot = self.vector_element_slot(vector, index, element_ty)?;
                    self.store_plain_element(elem_slot, source(2)?, scalar_value, element_layout)?;
                    if moved {
                        self.clear_owned(source(2)?)?;
                    }
                    self.store(result, vector.into())?;
                    self.clear_owned(receiver)?;
                    self.builder
                        .build_unconditional_branch(done)
                        .llvm_ctx("finish inline plain vector store")?;
                    self.builder.position_at_end(slow);
                    Some(done)
                } else {
                    None
                };
                // On the cold slow path of an inline-plain store, pass scratch
                // allocas instead of taking the address of the live receiver
                // and scalar value slots so mem2reg keeps them in registers on
                // the hot inline path.
                let slow_slot = if inline_plain {
                    let scratch = values.entry_scratch(pointer.into(), "vector.set.slow.slot")?;
                    self.builder
                        .build_store(scratch, vector)
                        .llvm_ctx("stage receiver for slow vector store")?;
                    scratch
                } else {
                    slot
                };
                let slow_elem = if let Some(value) = scalar_value {
                    let scratch = values.entry_scratch(value.get_type(), "vector.set.slow.val")?;
                    self.builder
                        .build_store(scratch, value)
                        .llvm_ctx("stage scalar element for slow vector store")?;
                    scratch
                } else {
                    self.slots[source(2)?.0 as usize]
                };
                let cleanup = values.entry_scratch(pointer.into(), "vector.set.cleanup")?;
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_vec_set_managed",
                    self.ctx.i32_type().fn_type(
                        &[
                            pointer.into(),
                            i64_ty.into(),
                            pointer.into(),
                            self.ctx.i32_type().into(),
                            pointer.into(),
                            pointer.into(),
                        ],
                        false,
                    ),
                )?;
                let state = self.invocation_state();
                let status = self
                    .copying_call(
                        copies,
                        function,
                        &[
                            slow_slot.into(),
                            index.into(),
                            slow_elem.into(),
                            self.ctx
                                .i32_type()
                                .const_int(u64::from(moved), false)
                                .into(),
                            state.into(),
                            cleanup.into(),
                        ],
                        "vector.set.status",
                    )?
                    .into_int_value();
                if inline_plain {
                    let updated = self
                        .builder
                        .build_load(pointer, slow_slot, "vector.set.slow.updated")
                        .llvm_ctx("reload receiver after slow vector store")?;
                    self.store(receiver, updated)?;
                }
                self.check_budget_status(status, failure()?)?;
                let cursor = self
                    .builder
                    .build_load(pointer, cleanup, "vector.set.cleanup")
                    .llvm_ctx("take displaced vector element")?
                    .into_pointer_value();
                if moved {
                    self.clear_owned(source(2)?)?;
                }
                self.publish_collection(receiver, result)?;
                release::drain(
                    &self.value_emitter(),
                    self.displaced_drain_frame(&[&glue.element]),
                    cursor,
                )?;
                if let Some(done) = done {
                    self.builder
                        .build_unconditional_branch(done)
                        .llvm_ctx("converge inline vector store")?;
                    self.builder.position_at_end(done);
                }
            }
            PhysicalVectorOp::Index
            | PhysicalVectorOp::IndexBorrow
            | PhysicalVectorOp::Get { .. }
            | PhysicalVectorOp::GetBorrow { .. } => {
                let element_ty = llvm_type(self.ctx, &element_layout.repr)?;
                let output = if matches!(
                    operation,
                    PhysicalVectorOp::Index | PhysicalVectorOp::IndexBorrow
                ) {
                    self.slots[result.0 as usize]
                } else {
                    values.entry_scratch(element_ty, "vector.get.element")?
                };
                // A borrowed read aliases the slot the vector still owns; the
                // owning read hands back a fresh owner. Any non-empty borrowed
                // element is a bounds check and raw slot copy, just like a
                // plain read.
                let borrowed = matches!(
                    operation,
                    PhysicalVectorOp::GetBorrow { .. } | PhysicalVectorOp::IndexBorrow
                );
                let inline_read = inline_plain || (borrowed && element_layout.size > 0);
                let index = self.load(source(1)?, "vector.index")?.into_int_value();
                let found = if inline_read {
                    self.builder
                        .build_int_compare(
                            IntPredicate::ULT,
                            index,
                            self.vector_length(vector)?,
                            "vector.found",
                        )
                        .llvm_ctx("check vector read bounds")?
                } else {
                    let state = self.invocation_state();
                    let mut arguments = vec![vector.into(), index.into(), output.into()];
                    let status = if borrowed {
                        None
                    } else {
                        let status = values
                            .entry_scratch(self.ctx.i32_type().into(), "vector.get.status")?;
                        arguments.push(state.into());
                        arguments.push(status.into());
                        Some(status)
                    };
                    let mut types = vec![pointer.into(), i64_ty.into(), pointer.into()];
                    if !borrowed {
                        types.push(pointer.into());
                        types.push(pointer.into());
                    }
                    let function = get_or_declare_external(
                        self.llvm,
                        if borrowed {
                            "hew_vec_borrow_owned"
                        } else {
                            "hew_vec_get_clone_managed"
                        },
                        self.ctx.bool_type().fn_type(&types, false),
                    )?;
                    let found = self
                        .copying_call(copies && !borrowed, function, &arguments, "vector.found")?
                        .into_int_value();
                    if let Some(status) = status {
                        let status = self
                            .builder
                            .build_load(self.ctx.i32_type(), status, "vector.get.status")
                            .llvm_ctx("read copied vector element status")?
                            .into_int_value();
                        self.check_budget_status(status, failure()?)?;
                    }
                    found
                };
                let present = self
                    .ctx
                    .append_basic_block(self.value, "vector.element.present");
                let absent = self
                    .ctx
                    .append_basic_block(self.value, "vector.element.absent");
                let optional = match operation {
                    PhysicalVectorOp::Get { result: option }
                    | PhysicalVectorOp::GetBorrow { result: option } => Some(option),
                    _ => None,
                };
                let branch = self
                    .builder
                    .build_conditional_branch(found, present, absent)
                    .llvm_ctx("select vector read outcome")?;
                if optional.is_none() {
                    mark_likely_branch(self.ctx, branch)?;
                }
                self.builder.position_at_end(absent);
                if let Some(option) = optional {
                    self.write_variant_value(self.slots[result.0 as usize], 1, &[], option)?;
                    self.emit_result_edge(Some(result), normal)?;
                } else {
                    self.initialize_bounds_fault(
                        hew_runtime::fault::BOUNDS_VECTOR_INDEX,
                        index,
                        i64_ty.const_zero(),
                        self.vector_length(vector)?,
                    )?;
                    self.emit_edge(failure()?)?;
                }
                self.builder.position_at_end(present);
                if inline_read {
                    let slot = self.vector_element_slot(vector, index, element_ty)?;
                    self.copy_slot(output, slot, element_layout)?;
                }
                if let Some(option) = optional {
                    let element = self
                        .builder
                        .build_load(element_ty, output, "vector.get.value")
                        .llvm_ctx("load vector element")?;
                    self.write_variant_value(self.slots[result.0 as usize], 0, &[element], option)?;
                }
            }
            PhysicalVectorOp::Append => {
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_vec_append_managed",
                    self.ctx.i32_type().fn_type(&[pointer.into(); 3], false),
                )?;
                let source_vector = self
                    .load(source(1)?, "vector.append.source")?
                    .into_pointer_value();
                let state = self.invocation_state();
                let status = self
                    .copying_call(
                        copies,
                        function,
                        &[slot.into(), source_vector.into(), state.into()],
                        "vector.append.status",
                    )?
                    .into_int_value();
                self.check_budget_status(status, failure()?)?;
                self.publish_collection(receiver, result)?;
            }
            PhysicalVectorOp::Join => {
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_vec_join_str",
                    pointer.fn_type(&[pointer.into(), pointer.into()], false),
                )?;
                let separator = self
                    .load(source(1)?, "vector.join.separator")?
                    .into_pointer_value();
                let joined = self.runtime_call_value(
                    function,
                    &[vector.into(), separator.into()],
                    "vector.join",
                )?;
                self.store(result, joined)?;
                self.publish_managed_result(result, failure()?)?;
            }
            PhysicalVectorOp::Slice | PhysicalVectorOp::SliceFrom => {
                let length_fn = get_or_declare_external(
                    self.llvm,
                    "hew_vec_len",
                    i64_ty.fn_type(&[pointer.into()], false),
                )?;
                let length = self
                    .runtime_call_value(length_fn, &[vector.into()], "vector.slice.length")?
                    .into_int_value();
                let start = self
                    .load(source(1)?, "vector.slice.start")?
                    .into_int_value();
                let end = if operation == PhysicalVectorOp::Slice {
                    self.load(source(2)?, "vector.slice.end")?.into_int_value()
                } else {
                    length
                };
                let start_negative = self
                    .builder
                    .build_int_compare(
                        IntPredicate::SLT,
                        start,
                        i64_ty.const_zero(),
                        "vector.slice.start.negative",
                    )
                    .llvm_ctx("guard negative vector slice start")?;
                let end_negative = self
                    .builder
                    .build_int_compare(
                        IntPredicate::SLT,
                        end,
                        i64_ty.const_zero(),
                        "vector.slice.end.negative",
                    )
                    .llvm_ctx("guard negative vector slice end")?;
                let inverted = self
                    .builder
                    .build_int_compare(IntPredicate::SGT, start, end, "vector.slice.inverted")
                    .llvm_ctx("guard inverted vector slice range")?;
                let past_end = self
                    .builder
                    .build_int_compare(IntPredicate::SGT, end, length, "vector.slice.past.end")
                    .llvm_ctx("guard vector slice upper bound")?;
                let out_of_bounds = self
                    .builder
                    .build_or(start_negative, end_negative, "vector.slice.bounds.a")
                    .and_then(|a| self.builder.build_or(a, inverted, "vector.slice.bounds.b"))
                    .and_then(|b| {
                        self.builder
                            .build_or(b, past_end, "vector.slice.bounds.condition")
                    })
                    .llvm_ctx("combine vector slice guards")?;
                let safe = self.ctx.append_basic_block(self.value, "vector.slice.safe");
                let failed = self
                    .ctx
                    .append_basic_block(self.value, "vector.slice.failure");
                self.builder
                    .build_conditional_branch(out_of_bounds, failed, safe)
                    .llvm_ctx("branch around fallible vector slice call")?;
                self.builder.position_at_end(failed);
                self.initialize_bounds_fault(hew_runtime::fault::BOUNDS_SLICE, start, end, length)?;
                self.emit_edge(failure()?)?;
                self.builder.position_at_end(safe);
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_vec_slice_range_owned",
                    pointer.fn_type(&[pointer.into(), i64_ty.into(), i64_ty.into()], false),
                )?;
                let sliced = self.copying_call(
                    copies,
                    function,
                    &[vector.into(), start.into(), end.into()],
                    "vector.slice",
                )?;
                let refused = self
                    .builder
                    .build_is_null(sliced.into_pointer_value(), "vector.slice.refused")
                    .llvm_ctx("test the finished slice")?;
                let status = self
                    .builder
                    .build_int_z_extend(refused, self.ctx.i32_type(), "vector.slice.status")
                    .llvm_ctx("classify the finished slice")?;
                self.check_budget_status(status, failure()?)?;
                self.store(result, sliced)?;
                self.publish_managed_result(result, failure()?)?;
            }
            PhysicalVectorOp::Pop { result: tuple }
            | PhysicalVectorOp::Remove { result: tuple }
            | PhysicalVectorOp::TakeFirst { result: tuple } => {
                values.aggregate_glue(tuple)?;
                let layout = self.module.target.layout(&glue.element.ty).ok_or_else(|| {
                    CodegenError::FailClosed("vector element lacks its target layout".into())
                })?;
                let element_ty = llvm_type(self.ctx, &layout.repr)?;
                let output = values.entry_scratch(element_ty, "vector.pop.element")?;
                // Indexed removal and iteration share the same owning take;
                // pop selects the final element through its existing entry.
                let index = match operation {
                    PhysicalVectorOp::TakeFirst { .. } => Some(i64_ty.const_zero()),
                    PhysicalVectorOp::Remove { .. } => Some(
                        self.load(source(1)?, "vector.remove.index")?
                            .into_int_value(),
                    ),
                    _ => None,
                };
                // Pop only requires a nonempty vector. Check before reserving
                // a replacement so an invalid take always raises a bounds fault.
                self.emit_vector_index_guard(
                    vector,
                    index.unwrap_or_else(|| i64_ty.const_zero()),
                    failure()?,
                    false,
                )?;
                let unique_vec = self.make_vector_unique(copies, vector, failure()?)?;
                self.builder
                    .build_store(slot, unique_vec)
                    .llvm_ctx("sync detached vector handle for pop/remove")?;
                let status = if let Some(index) = index {
                    let function = get_or_declare_external(
                        self.llvm,
                        "hew_vec_remove_at_owned",
                        self.ctx
                            .i32_type()
                            .fn_type(&[pointer.into(), i64_ty.into(), pointer.into()], false),
                    )?;
                    self.runtime_call_value(
                        function,
                        &[slot.into(), index.into(), output.into()],
                        "vector.take.status",
                    )?
                    .into_int_value()
                } else {
                    let function = get_or_declare_external(
                        self.llvm,
                        "hew_vec_pop_owned",
                        self.ctx
                            .i32_type()
                            .fn_type(&[pointer.into(), pointer.into()], false),
                    )?;
                    self.runtime_call_value(
                        function,
                        &[slot.into(), output.into()],
                        "vector.pop.status",
                    )?
                    .into_int_value()
                };
                let found = self
                    .builder
                    .build_int_compare(
                        IntPredicate::NE,
                        status,
                        self.ctx.i32_type().const_zero(),
                        "vector.pop.found",
                    )
                    .llvm_ctx("test vector pop outcome")?;
                let present = self
                    .ctx
                    .append_basic_block(self.value, "vector.pop.present");
                let absent = self.ctx.append_basic_block(self.value, "vector.pop.empty");
                self.builder
                    .build_conditional_branch(found, present, absent)
                    .llvm_ctx("select vector pop outcome")?;
                self.builder.position_at_end(absent);
                let zero = i64_ty.const_zero();
                self.initialize_bounds_fault(
                    hew_runtime::fault::BOUNDS_VECTOR_INDEX,
                    zero,
                    zero,
                    zero,
                )?;
                self.emit_edge(failure()?)?;
                self.builder.position_at_end(present);
                let element = self
                    .builder
                    .build_load(element_ty, output, "vector.pop.value")
                    .llvm_ctx("load transferred vector element")?;
                let tuple_ty =
                    llvm_type(self.ctx, &self.slot_layout(result)?.repr)?.into_struct_type();
                let pair = self
                    .builder
                    .build_insert_value(
                        tuple_ty.const_zero(),
                        self.load(receiver, "vector.updated")?,
                        0,
                        "vector.pop.receiver",
                    )
                    .llvm_ctx("construct updated vector result")?
                    .into_struct_value();
                let pair = self
                    .builder
                    .build_insert_value(pair, element, 1, "vector.pop.result")
                    .llvm_ctx("construct removed element result")?
                    .into_struct_value();
                self.clear_owned(receiver)?;
                self.store(result, pair.into())?;
            }
        }
        self.emit_result_edge(Some(result), normal)
    }

    pub(super) fn descriptor_pointer(&self, symbol: &str) -> CodegenResult<PointerValue<'ctx>> {
        self.llvm
            .get_global(symbol)
            .map(|global| global.as_pointer_value())
            .ok_or_else(|| {
                CodegenError::FailClosed(format!(
                    "collection descriptor `{symbol}` was not emitted"
                ))
            })
    }

    fn emit_cursor_next(
        &self,
        collection: BasicValueEnum<'ctx>,
        index: StorageId,
        result: StorageId,
        option: PhysicalVariantId,
        copies: bool,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let values = self.value_emitter();
        let item = &values.variant_glue(option)?.variants[0].fields[0].ty;
        let tuple = llvm_type(self.ctx, &self.layout(item)?.repr)?.into_struct_type();
        let output = values.entry_scratch(tuple.into(), "cursor.item")?;
        let field = |index| {
            self.builder
                .build_struct_gep(tuple, output, index, "cursor.field")
                .llvm_ctx("address cursor output")
        };
        let value = if tuple.count_fields() == 3 {
            field(2)?
        } else {
            self.ctx.ptr_type(AddressSpace::default()).const_null()
        };
        let status = values.entry_scratch(self.ctx.i32_type().into(), "cursor.status")?;
        let function = runtime_abi::declare(self.ctx, self.llvm, "hew_hashmap_cursor_next_layout")?;
        let found = self
            .copying_call(
                copies,
                function,
                &[
                    collection.into(),
                    self.load(index, "cursor.position")?.into(),
                    field(0)?.into(),
                    field(1)?.into(),
                    value.into(),
                    status.into(),
                ],
                "cursor.found",
            )?
            .into_int_value();
        let status = self
            .builder
            .build_load(self.ctx.i32_type(), status, "cursor.outcome")
            .llvm_ctx("check cursor admission")?
            .into_int_value();
        self.check_budget_status(
            status,
            failure.ok_or_else(|| CodegenError::FailClosed("cursor lacks a quota edge".into()))?,
        )?;
        let present = self.ctx.append_basic_block(self.value, "cursor.present");
        let absent = self.ctx.append_basic_block(self.value, "cursor.absent");
        let done = self.ctx.append_basic_block(self.value, "cursor.done");
        self.builder
            .build_conditional_branch(found, present, absent)
            .llvm_ctx("test cursor exhaustion")?;
        self.builder.position_at_end(absent);
        self.write_variant_value(self.slots[result.0 as usize], 1, &[], option)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish exhausted cursor")?;
        self.builder.position_at_end(present);
        let item = self
            .builder
            .build_load(tuple, output, "cursor.value")
            .llvm_ctx("take cursor output")?;
        self.write_variant_value(self.slots[result.0 as usize], 0, &[item], option)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish yielded cursor")?;
        self.builder.position_at_end(done);
        Ok(())
    }

    fn publish_collection(&self, receiver: StorageId, result: StorageId) -> CodegenResult<()> {
        let updated = self.load(receiver, "collection.updated")?;
        self.clear_owned(receiver)?;
        self.store(result, updated)
    }

    fn store_receiver_pair(
        &self,
        result: StorageId,
        receiver: StorageId,
        value: BasicValueEnum<'ctx>,
    ) -> CodegenResult<()> {
        let updated = self.load(receiver, "collection.updated")?;
        self.store_receiver_pair_value(result, receiver, updated, value)
    }

    fn store_receiver_pair_value(
        &self,
        result: StorageId,
        receiver: StorageId,
        updated: BasicValueEnum<'ctx>,
        value: BasicValueEnum<'ctx>,
    ) -> CodegenResult<()> {
        let pair_ty = llvm_type(self.ctx, &self.slot_layout(result)?.repr)?.into_struct_type();
        let pair = self
            .builder
            .build_insert_value(pair_ty.const_zero(), updated, 0, "collection.pair.receiver")
            .llvm_ctx("construct updated collection result")?
            .into_struct_value();
        let pair = self
            .builder
            .build_insert_value(pair, value, 1, "collection.pair.value")
            .llvm_ctx("construct collection value result")?
            .into_struct_value();
        self.clear_owned(receiver)?;
        self.store(result, pair.into())
    }

    #[expect(
        clippy::too_many_lines,
        reason = "map actions execute their exact runtime and storage contracts"
    )]
    pub(super) fn emit_map_call(
        &self,
        action: (PhysicalMapOp, PhysicalMapId),
        transfers: &[ArgumentTransfer],
        result: StorageId,
        normal: &PhysicalEdge,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let (operation, glue) = action;
        let recipes = &self.module.map_glue[glue.0 as usize];
        let copies = self.recipes_call_clone(&[&recipes.key, &recipes.value]);
        let source = |index: usize| {
            transfers.get(index).map(argument_source).ok_or_else(|| {
                CodegenError::FailClosed(format!("map action lacks argument {index}"))
            })
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        if operation == PhysicalMapOp::New {
            let key = self.descriptor_pointer(&map_key_descriptor_symbol(glue))?;
            let value = self.descriptor_pointer(&map_value_descriptor_symbol(glue))?;
            let map = self.checked_managed_pointer_call(
                false,
                "hew_hashmap_new_with_layout_checked",
                vec![key.into(), value.into()],
                result,
                failure,
            )?;
            self.store(result, map)?;
            return self.emit_result_edge(Some(result), normal);
        }
        let receiver = source(0)?;
        let map = self.load(receiver, "map.receiver")?;
        match operation {
            PhysicalMapOp::New => unreachable!("constructor already emitted"),
            PhysicalMapOp::Get { .. }
            | PhysicalMapOp::GetBorrow { .. }
            | PhysicalMapOp::Index
            | PhysicalMapOp::IndexBorrow
            | PhysicalMapOp::OpenSlot { .. }
            | PhysicalMapOp::TryOpenSlot { .. }
            | PhysicalMapOp::Remove { .. } => {
                return self.emit_map_lookup(
                    action,
                    (receiver, source(1)?),
                    result,
                    normal,
                    failure,
                );
            }
            PhysicalMapOp::RefillSlot => {
                let refill =
                    runtime_abi::declare(self.ctx, self.llvm, "hew_hashmap_refill_slot_layout")?;
                self.runtime_call_void(
                    refill,
                    &[
                        map.into(),
                        self.load(source(1)?, "map.position")?.into(),
                        self.slots[source(2)?.0 as usize].into(),
                        self.slots[source(3)?.0 as usize].into(),
                    ],
                    "map.refill",
                )?;
                for index in [2, 3] {
                    if matches!(transfers.get(index), Some(ArgumentTransfer::Move(_))) {
                        self.clear_owned(source(index)?)?;
                    }
                }
                self.publish_collection(receiver, result)?;
            }
            PhysicalMapOp::CursorNext { result: option } => {
                self.emit_cursor_next(map, source(1)?, result, option, copies, failure)?;
            }
            PhysicalMapOp::Len => {
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_hashmap_len_layout",
                    self.ctx.i64_type().fn_type(&[pointer.into()], false),
                )?;
                let len = self.runtime_call_value(function, &[map.into()], "map.length")?;
                self.store(result, len)?;
            }
            PhysicalMapOp::ContainsKey => {
                let contains = self.emit_contains(
                    &self.module.map_glue[glue.0 as usize].key.ty,
                    "hew_hashmap_probe_begin",
                    map,
                    self.slots[source(1)?.0 as usize],
                    failure,
                )?;
                self.store(result, contains.into())?;
            }
            PhysicalMapOp::Insert | PhysicalMapOp::Clear => {
                let (cursor, frame) = if operation == PhysicalMapOp::Insert {
                    // An operand that does not move owns nothing, so the entry
                    // that takes the other one may copy its bits.
                    let moved = [1, 2].map(|index| {
                        matches!(transfers.get(index), Some(ArgumentTransfer::Move(_)))
                    });
                    let (_, cursor) = self.emit_collection_probe(
                        CollectionProbe {
                            key: &self.module.map_glue[glue.0 as usize].key.ty,
                            begin: "hew_hashmap_probe_begin",
                            receiver: map,
                            input: self.slots[source(1)?.0 as usize],
                            inserting: true,
                            commit: if moved.contains(&true) {
                                "hew_hashmap_probe_insert_take_checked"
                            } else {
                                "hew_hashmap_probe_insert_clone_checked"
                            },
                            commit_args: &[
                                self.slots[receiver.0 as usize].into(),
                                self.slots[source(2)?.0 as usize].into(),
                            ],
                            releases: true,
                            budget_checked: true,
                            copies,
                        },
                        failure,
                    )?;
                    for (index, moved) in [1, 2].into_iter().zip(moved) {
                        if moved {
                            self.clear_owned(source(index)?)?;
                        }
                    }
                    (
                        cursor.expect("map insertion detaches displaced owners"),
                        self.displaced_drain_frame(&[&recipes.key, &recipes.value]),
                    )
                } else {
                    let slot = self.slots[receiver.0 as usize];
                    (self.clear_table(slot, failure)?, self.frame.as_ref())
                };
                self.publish_collection(receiver, result)?;
                release::drain(&self.value_emitter(), frame, cursor)?;
            }
            PhysicalMapOp::Keys | PhysicalMapOp::Values => {
                let symbol = if operation == PhysicalMapOp::Keys {
                    "hew_hashmap_keys_layout_checked"
                } else {
                    "hew_hashmap_values_layout_checked"
                };
                let vector =
                    self.checked_managed_pointer_call(copies, symbol, vec![map], result, failure)?;
                self.store(result, vector)?;
            }
            PhysicalMapOp::Entries { result: vector } => {
                let values = self.value_emitter();
                let recipe = &values.vector_glue(vector)?.element;
                let layout = self.module.target.layout(&recipe.ty).ok_or_else(|| {
                    CodegenError::FailClosed("map entry has no target layout".into())
                })?;
                let pair_ty = llvm_type(self.ctx, &layout.repr)?.into_struct_type();
                let target = self.target_data;
                let offset = target.offset_of_element(&pair_ty, 1).ok_or_else(|| {
                    CodegenError::FailClosed("map entry has no value offset".into())
                })?;
                let descriptor = self.descriptor_pointer(&vector_descriptor_symbol(vector))?;
                let entries = self.checked_managed_pointer_call(
                    copies,
                    "hew_hashmap_entries_layout_checked",
                    vec![
                        map,
                        descriptor.into(),
                        self.ctx.i64_type().const_int(offset, false).into(),
                    ],
                    result,
                    failure,
                )?;
                self.store(result, entries)?;
            }
        }
        self.emit_result_edge(Some(result), normal)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "lookup and removal share presence-sensitive output initialization"
    )]
    fn emit_map_lookup(
        &self,
        action: (PhysicalMapOp, PhysicalMapId),
        inputs: (StorageId, StorageId),
        result: StorageId,
        normal: &PhysicalEdge,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let (operation, id) = action;
        let (receiver, key) = inputs;
        let glue = self
            .module
            .map_glue
            .get(id.0 as usize)
            .filter(|glue| glue.id == id)
            .ok_or_else(|| CodegenError::FailClosed("unknown map descriptor".into()))?;
        let values = self.value_emitter();
        // Opening transfers the position and original key alongside the value.
        // A later refill needs neither a probe nor an interior pointer.
        let payload = match operation {
            PhysicalMapOp::OpenSlot { result: pair } => &values.aggregate_glue(pair)?.fields[1].ty,
            PhysicalMapOp::TryOpenSlot { value, .. } => {
                &values.variant_glue(value)?.variants[0].fields[0].ty
            }
            _ => &glue.value.ty,
        };
        let value_ty = llvm_type(self.ctx, &self.layout(payload)?.repr)?;
        let output = if matches!(operation, PhysicalMapOp::Index | PhysicalMapOp::IndexBorrow) {
            self.slots[result.0 as usize]
        } else {
            values.entry_scratch(value_ty, "map.lookup.value")?
        };
        let option = match operation {
            PhysicalMapOp::Get { result: option }
            | PhysicalMapOp::GetBorrow { result: option }
            | PhysicalMapOp::Remove { value: option, .. }
            | PhysicalMapOp::TryOpenSlot { value: option, .. } => Some(option),
            PhysicalMapOp::Index | PhysicalMapOp::IndexBorrow | PhysicalMapOp::OpenSlot { .. } => {
                None
            }
            _ => return Err(CodegenError::FailClosed("non-lookup map action".into())),
        };
        let option_slot = if let Some(option) = option {
            let layout = &values
                .variant_layout(&values.variant_glue(option)?.ty)?
                .object;
            Some(values.entry_scratch(llvm_type(self.ctx, &layout.repr)?, "map.optional.value")?)
        } else {
            None
        };
        let removing = matches!(operation, PhysicalMapOp::Remove { .. });
        let opening = matches!(
            operation,
            PhysicalMapOp::OpenSlot { .. } | PhysicalMapOp::TryOpenSlot { .. }
        );
        // A borrowed read and a read of a plain value take the value's bits
        // from the entry. Nothing is copied or charged, so nothing can fail.
        let reads_bits = match operation {
            PhysicalMapOp::GetBorrow { .. } | PhysicalMapOp::IndexBorrow => true,
            PhysicalMapOp::Get { .. } | PhysicalMapOp::Index => {
                glue.value.clone == Some(CloneAction::Bitwise) && glue.value.destroy.is_none()
            }
            _ => false,
        };
        let map = self.load(receiver, "map.lookup.receiver")?;
        let input = self.slots[key.0 as usize];
        let entry = if reads_bits {
            values.find_entry(&glue.key.ty, map, input)?
        } else {
            None
        };
        // A borrowed read aliases the value the map still owns; the owning
        // read hands back a fresh owner and the removal moves one out.
        let symbol = match operation {
            PhysicalMapOp::OpenSlot { .. } | PhysicalMapOp::TryOpenSlot { .. } => {
                "hew_hashmap_probe_open_slot_checked_layout"
            }
            PhysicalMapOp::Remove { .. } => "hew_hashmap_probe_remove_take_checked",
            PhysicalMapOp::GetBorrow { .. } | PhysicalMapOp::IndexBorrow => {
                "hew_hashmap_probe_get_borrow"
            }
            _ => "hew_hashmap_probe_get_clone_checked",
        };
        let mut outputs = Vec::new();
        if removing || opening {
            outputs.push(self.slots[receiver.0 as usize].into());
        }
        if opening {
            for index in 0..3 {
                let field = self
                    .builder
                    .build_struct_gep(value_ty.into_struct_type(), output, index, "map.open.field")
                    .llvm_ctx("address opened map slot output")?;
                outputs.push(field.into());
            }
        } else {
            outputs.push(output.into());
        }
        let (found, cursor) = if let Some(entry) = entry {
            let found = self
                .builder
                .build_is_not_null(entry, "map.lookup.found")
                .llvm_ctx("test map lookup presence")?;
            (found, None)
        } else {
            let (found, cursor) = self.emit_collection_probe(
                CollectionProbe {
                    key: &glue.key.ty,
                    begin: "hew_hashmap_probe_begin",
                    receiver: map,
                    input,
                    inserting: false,
                    commit: symbol,
                    commit_args: &outputs,
                    releases: removing,
                    budget_checked: opening
                        || removing
                        || matches!(operation, PhysicalMapOp::Get { .. } | PhysicalMapOp::Index),
                    copies: self.recipes_call_clone(&[&glue.key, &glue.value]),
                },
                failure,
            )?;
            let found = self
                .builder
                .build_int_compare(
                    IntPredicate::NE,
                    found,
                    self.ctx.i8_type().const_zero(),
                    "map.lookup.found",
                )
                .llvm_ctx("normalize map lookup presence")?;
            (found, cursor)
        };
        let present = self
            .ctx
            .append_basic_block(self.value, "map.lookup.present");
        let absent = self.ctx.append_basic_block(self.value, "map.lookup.absent");
        let complete = self
            .ctx
            .append_basic_block(self.value, "map.lookup.complete");
        self.builder
            .build_conditional_branch(found, present, absent)
            .llvm_ctx("select map lookup outcome")?;
        self.builder.position_at_end(absent);
        if let (Some(option), Some(slot)) = (option, option_slot) {
            self.write_variant_value(slot, 1, &[], option)?;
            self.builder
                .build_unconditional_branch(complete)
                .llvm_ctx("finish absent map value")?;
        } else {
            let zero = self.ctx.i64_type().const_zero();
            self.initialize_bounds_fault(hew_runtime::fault::BOUNDS_MAP_INDEX, zero, zero, zero)?;
            self.emit_edge(failure.ok_or_else(|| {
                CodegenError::FailClosed("map index lacks its failure cleanup".into())
            })?)?;
        }
        self.builder.position_at_end(present);
        if let Some(entry) = entry {
            self.copy_slot(output, entry, self.layout(payload)?)?;
        }
        if let (Some(option), Some(slot)) = (option, option_slot) {
            let value = self
                .builder
                .build_load(value_ty, output, "map.lookup.owner")
                .llvm_ctx("load map value")?;
            self.write_variant_value(slot, 0, &[value], option)?;
        }
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish present map value")?;
        self.builder.position_at_end(complete);
        if let (Some(option), Some(slot)) = (option, option_slot) {
            let layout = &values
                .variant_layout(&values.variant_glue(option)?.ty)?
                .object;
            let value = self
                .builder
                .build_load(
                    llvm_type(self.ctx, &layout.repr)?,
                    slot,
                    "map.optional.owner",
                )
                .llvm_ctx("load initialized optional map value")?;
            if removing || opening {
                self.store_receiver_pair(result, receiver, value)?;
            } else {
                self.store(result, value)?;
            }
        } else if opening {
            let record = self
                .builder
                .build_load(value_ty, output, "map.open.record")
                .llvm_ctx("take open map slot and original key")?;
            self.store_receiver_pair(result, receiver, record)?;
        }
        if let Some(cursor) = cursor {
            // `hew_hashmap_probe_remove_take_checked` moves the value out into
            // the caller's option and detaches only the removed key.
            release::drain(
                &self.value_emitter(),
                self.displaced_drain_frame(&[&glue.key]),
                cursor,
            )?;
        }
        self.emit_result_edge(Some(result), normal)
    }

    pub(super) fn emit_set_call(
        &self,
        action: (PhysicalSetOp, PhysicalSetId),
        transfers: &[ArgumentTransfer],
        result: StorageId,
        normal: &PhysicalEdge,
        failure: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let (operation, glue) = action;
        let copies = self.recipes_call_clone(&[&self.module.set_glue[glue.0 as usize].element]);
        let source = |index: usize| {
            transfers.get(index).map(argument_source).ok_or_else(|| {
                CodegenError::FailClosed(format!("set action lacks argument {index}"))
            })
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        if operation == PhysicalSetOp::New {
            let descriptor = self.descriptor_pointer(&set_key_descriptor_symbol(glue))?;
            let set = self.checked_managed_pointer_call(
                false,
                "hew_hashset_new_with_layout_checked",
                vec![descriptor.into()],
                result,
                failure,
            )?;
            self.store(result, set)?;
            return self.emit_result_edge(Some(result), normal);
        }
        let receiver = source(0)?;
        let set = self.load(receiver, "set.receiver")?;
        match operation {
            PhysicalSetOp::New => unreachable!("constructor already emitted"),
            PhysicalSetOp::CursorNext { result: option } => {
                self.emit_cursor_next(set, source(1)?, result, option, copies, failure)?;
            }
            PhysicalSetOp::Len => {
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_hashset_len_layout",
                    self.ctx.i64_type().fn_type(&[pointer.into()], false),
                )?;
                let len = self.runtime_call_value(function, &[set.into()], "set.length")?;
                self.store(result, len)?;
            }
            PhysicalSetOp::Contains => {
                let contains = self.emit_contains(
                    &self.module.set_glue[glue.0 as usize].element.ty,
                    "hew_hashset_probe_begin",
                    set,
                    self.slots[source(1)?.0 as usize],
                    failure,
                )?;
                self.store(result, contains.into())?;
            }
            PhysicalSetOp::Insert { .. } | PhysicalSetOp::Remove { .. } => {
                // An adopted element transfers into the set; a borrowed one is
                // cloned. The take entry consumes the caller's element on the
                // duplicate path too, so nothing is left for the caller to
                // release either way.
                let moved = matches!(transfers.get(1), Some(ArgumentTransfer::Move(_)));
                let symbol = match operation {
                    PhysicalSetOp::Insert { .. } if moved => {
                        "hew_hashset_probe_insert_take_checked"
                    }
                    PhysicalSetOp::Insert { .. } => "hew_hashset_probe_insert_clone_checked",
                    PhysicalSetOp::Remove { .. } => "hew_hashset_probe_remove_checked",
                    _ => unreachable!("matched membership operation"),
                };
                let slot = [self.slots[receiver.0 as usize].into()];
                let (present, cursor) = self.emit_collection_probe(
                    CollectionProbe {
                        key: &self.module.set_glue[glue.0 as usize].element.ty,
                        begin: "hew_hashset_probe_begin",
                        receiver: set,
                        input: self.slots[source(1)?.0 as usize],
                        inserting: matches!(operation, PhysicalSetOp::Insert { .. }),
                        commit: symbol,
                        commit_args: &slot,
                        releases: true,
                        budget_checked: true,
                        copies,
                    },
                    failure,
                )?;
                if matches!(operation, PhysicalSetOp::Insert { .. }) && moved {
                    self.clear_owned(source(1)?)?;
                }
                self.store_receiver_pair(result, receiver, present.into())?;
                if let Some(cursor) = cursor {
                    release::drain(
                        &self.value_emitter(),
                        self.displaced_drain_frame(&[
                            &self.module.set_glue[glue.0 as usize].element
                        ]),
                        cursor,
                    )?;
                }
            }
            PhysicalSetOp::Clear => {
                let slot = self.slots[receiver.0 as usize];
                let cursor = self.clear_table(slot, failure)?;
                self.publish_collection(receiver, result)?;
                release::drain(&self.value_emitter(), self.frame.as_ref(), cursor)?;
            }
            PhysicalSetOp::Elements => {
                let vector = self.checked_managed_pointer_call(
                    copies,
                    "hew_hashset_to_vec_layout_checked",
                    vec![set],
                    result,
                    failure,
                )?;
                self.store(result, vector)?;
            }
        }
        self.emit_result_edge(Some(result), normal)
    }
}
