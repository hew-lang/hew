//! UTF-8, bytes and string operations.

use super::*;

impl<'a, 'ctx> FunctionEmitter<'a, 'ctx> {
    pub(super) fn emit_utf8_decode(
        &self,
        bytes: StorageId,
        result: StorageId,
        result_glue: PhysicalVariantId,
        error_glue: PhysicalAggregateId,
        option_glue: PhysicalVariantId,
    ) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let value_out = self
            .value_emitter()
            .entry_scratch(ptr.into(), "utf8.value")?;
        let valid_out = self
            .value_emitter()
            .entry_scratch(size_ty.into(), "utf8.valid.up.to")?;
        let length_out = self
            .value_emitter()
            .entry_scratch(size_ty.into(), "utf8.error.length")?;
        let function = get_or_declare_external(
            self.llvm,
            "hew_bytes_decode_utf8",
            self.ctx
                .i8_type()
                .fn_type(&[ptr.into(), ptr.into(), ptr.into(), ptr.into()], false),
        )?;
        let status = self
            .runtime_call_value(
                function,
                &[
                    self.slots[bytes.0 as usize].into(),
                    value_out.into(),
                    valid_out.into(),
                    length_out.into(),
                ],
                "utf8.status",
            )?
            .into_int_value();
        let success = self.ctx.append_basic_block(self.value, "utf8.success");
        let failure = self.ctx.append_basic_block(self.value, "utf8.error");
        let invalid = self
            .ctx
            .append_basic_block(self.value, "utf8.invalid.status");
        let complete = self.ctx.append_basic_block(self.value, "utf8.complete");
        self.builder
            .build_switch(
                status,
                invalid,
                &[
                    (self.ctx.i8_type().const_zero(), success),
                    (self.ctx.i8_type().const_int(1, false), failure),
                ],
            )
            .llvm_ctx("select UTF-8 value outcome")?;

        self.builder.position_at_end(success);
        let value = self
            .builder
            .build_load(ptr, value_out, "utf8.string")
            .llvm_ctx("load successful UTF-8 string")?;
        self.write_variant_value(self.slots[result.0 as usize], 0, &[value], result_glue)?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish UTF-8 success")?;

        self.builder.position_at_end(failure);
        let valid = self
            .builder
            .build_load(size_ty, valid_out, "utf8.valid")
            .llvm_ctx("load UTF-8 valid prefix")?
            .into_int_value();
        let length = self
            .builder
            .build_load(size_ty, length_out, "utf8.length")
            .llvm_ctx("load UTF-8 invalid sequence length")?
            .into_int_value();
        let valid = self
            .builder
            .build_int_z_extend_or_bit_cast(valid, self.ctx.i64_type(), "utf8.valid.i64")
            .llvm_ctx("widen UTF-8 byte position")?;
        let length = self
            .builder
            .build_int_z_extend_or_bit_cast(length, self.ctx.i64_type(), "utf8.length.i64")
            .llvm_ctx("widen UTF-8 error length")?;
        let option_ty = llvm_type(
            self.ctx,
            &self
                .value_emitter()
                .variant_layout(&self.value_emitter().variant_glue(option_glue)?.ty)?
                .object
                .repr,
        )?;
        let option = self
            .value_emitter()
            .entry_scratch(option_ty, "utf8.optional.length")?;
        let some = self.ctx.append_basic_block(self.value, "utf8.length.some");
        let none = self.ctx.append_basic_block(self.value, "utf8.length.none");
        let error_ready = self.ctx.append_basic_block(self.value, "utf8.error.ready");
        let incomplete = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                length,
                self.ctx.i64_type().const_zero(),
                "utf8.incomplete",
            )
            .llvm_ctx("classify incomplete UTF-8")?;
        self.builder
            .build_conditional_branch(incomplete, none, some)
            .llvm_ctx("select UTF-8 error length")?;
        self.builder.position_at_end(some);
        self.write_variant_value(option, 0, &[length.into()], option_glue)?;
        self.builder
            .build_unconditional_branch(error_ready)
            .llvm_ctx("finish known error length")?;
        self.builder.position_at_end(none);
        self.write_variant_value(option, 1, &[], option_glue)?;
        self.builder
            .build_unconditional_branch(error_ready)
            .llvm_ctx("finish incomplete error length")?;
        self.builder.position_at_end(error_ready);
        let option = self
            .builder
            .build_load(option_ty, option, "utf8.error.option")
            .llvm_ctx("load initialized UTF-8 error length")?;
        let error_ty = &self.value_emitter().aggregate_glue(error_glue)?.ty;
        let error_layout =
            self.module.target.layout(error_ty).ok_or_else(|| {
                CodegenError::FailClosed("UTF-8 error has no physical layout".into())
            })?;
        let record_ty = llvm_type(self.ctx, &error_layout.repr)?.into_struct_type();
        let record = self
            .builder
            .build_insert_value(record_ty.get_undef(), valid, 0, "utf8.error.position")
            .llvm_ctx("construct UTF-8 error position")?
            .into_struct_value();
        let record = self
            .builder
            .build_insert_value(record, option, 1, "utf8.error.record")
            .llvm_ctx("construct UTF-8 error length")?
            .into_struct_value();
        self.write_variant_value(
            self.slots[result.0 as usize],
            1,
            &[record.into()],
            result_glue,
        )?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish UTF-8 error")?;
        self.builder.position_at_end(invalid);
        self.value_emitter().emit_invalid_variant_tag()?;
        self.builder.position_at_end(complete);
        Ok(())
    }

    pub(super) fn emit_bytes_index(
        &self,
        bytes: StorageId,
        index: StorageId,
        result: StorageId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let value = self.load(bytes, "bytes.index.value")?.into_struct_value();
        let pointer = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::PTR, "bytes.index.pointer")
            .llvm_ctx("extract bytes index pointer")?
            .into_pointer_value();
        let offset = self
            .builder
            .build_extract_value(
                value,
                runtime_abi::bytes_triple::OFFSET,
                "bytes.index.offset",
            )
            .llvm_ctx("extract bytes index offset")?
            .into_int_value();
        let len = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::LEN, "bytes.index.length")
            .llvm_ctx("extract bytes index length")?
            .into_int_value();
        let index = self.load(index, "bytes.index.index")?.into_int_value();
        let len64 = self
            .builder
            .build_int_z_extend(len, self.ctx.i64_type(), "bytes.index.length.i64")
            .llvm_ctx("widen bytes length")?;
        let offset64 = self
            .builder
            .build_int_z_extend(offset, self.ctx.i64_type(), "bytes.index.offset.i64")
            .llvm_ctx("widen bytes offset")?;
        let byte_offset = self
            .builder
            .build_int_add(offset64, index, "bytes.index.byte.offset")
            .llvm_ctx("calculate bytes index offset")?;
        let negative = self
            .builder
            .build_int_compare(
                IntPredicate::SLT,
                index,
                self.ctx.i64_type().const_zero(),
                "bytes.index.negative",
            )
            .llvm_ctx("guard negative bytes index")?;
        let past_end = self
            .builder
            .build_int_compare(IntPredicate::SGE, index, len64, "bytes.index.past.end")
            .llvm_ctx("guard bytes index upper bound")?;
        let null = self
            .builder
            .build_is_null(pointer, "bytes.index.null")
            .llvm_ctx("guard null bytes index pointer")?;
        let offset_overflow = self
            .builder
            .build_int_compare(
                IntPredicate::UGT,
                byte_offset,
                self.ctx.i64_type().const_int(u64::from(u32::MAX), false),
                "bytes.index.offset.overflow",
            )
            .llvm_ctx("guard bytes index offset overflow")?;
        let out_of_bounds = self
            .builder
            .build_or(negative, past_end, "bytes.index.bounds")
            .and_then(|bounds| self.builder.build_or(bounds, null, "bytes.index.invalid"))
            .and_then(|invalid| {
                self.builder
                    .build_or(invalid, offset_overflow, "bytes.index.failure.condition")
            })
            .llvm_ctx("combine bytes index guards")?;
        let safe = self.ctx.append_basic_block(self.value, "bytes.index.safe");
        let failed = self
            .ctx
            .append_basic_block(self.value, "bytes.index.failure");
        self.builder
            .build_conditional_branch(out_of_bounds, failed, safe)
            .llvm_ctx("branch around fallible bytes index load")?;

        self.builder.position_at_end(failed);
        self.initialize_bounds_fault(
            hew_runtime::fault::BOUNDS_BYTES_INDEX,
            index,
            self.ctx.i64_type().const_zero(),
            len64,
        )?;
        self.emit_edge(failure)?;

        self.builder.position_at_end(safe);
        // SAFETY: the physical normal path proves a non-null pointer, an index
        // within the active region, and an offset that is representable by the
        // runtime Bytes layout. Verified owned Bytes storage supplies the
        // allocation-validity invariant for that active region.
        let read_at = unsafe {
            self.builder.build_gep(
                self.ctx.i8_type(),
                pointer,
                &[byte_offset],
                "bytes.index.pointer",
            )
        }
        .llvm_ctx("calculate bytes index pointer")?;
        let indexed = self
            .builder
            .build_load(self.ctx.i8_type(), read_at, "bytes.index.load")
            .llvm_ctx("load indexed byte")?;
        self.store(result, indexed)?;
        self.emit_result_edge(Some(result), normal)
    }

    /// Shrink the receiver in place and build the `(bytes, Option<u8>)` pair.
    ///
    /// `hew_bytes_pop` answers `-1` on an empty buffer; every real byte is in
    /// `0..=255`, so the sentinel is the only `None`.
    pub(super) fn emit_bytes_pop(
        &self,
        receiver: StorageId,
        result: StorageId,
        option: PhysicalVariantId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let status = self
            .value_emitter()
            .entry_scratch(self.ctx.i32_type().into(), "bytes.pop.status")?;
        let function = get_or_declare_external(
            self.llvm,
            "hew_bytes_pop_checked",
            self.ctx
                .i64_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        let byte = self
            .runtime_call_value(
                function,
                &[self.slots[receiver.0 as usize].into(), status.into()],
                "bytes.pop.byte",
            )?
            .into_int_value();
        let status = self
            .builder
            .build_load(self.ctx.i32_type(), status, "bytes.pop.status")
            .llvm_ctx("read bytes pop acquisition")?
            .into_int_value();
        self.check_budget_status(status, failure)?;
        let destination = self.slots[result.0 as usize];
        let pair_ty = llvm_type(self.ctx, &self.slot_layout(result)?.repr)?.into_struct_type();
        let updated = self.load(receiver, "bytes.pop.receiver")?;
        self.clear_owned(receiver)?;
        let owner = self
            .builder
            .build_struct_gep(pair_ty, destination, 0, "bytes.pop.owner")
            .llvm_ctx("address the shrunk bytes receiver")?;
        self.builder
            .build_store(owner, updated)
            .llvm_ctx("write the shrunk bytes receiver")?;
        let optional = self
            .builder
            .build_struct_gep(pair_ty, destination, 1, "bytes.pop.optional")
            .llvm_ctx("address the popped byte")?;
        let found = self
            .builder
            .build_int_compare(
                IntPredicate::SGE,
                byte,
                byte.get_type().const_zero(),
                "bytes.pop.found",
            )
            .llvm_ctx("check bytes pop sentinel")?;
        let some = self.ctx.append_basic_block(self.value, "bytes.pop.some");
        let none = self.ctx.append_basic_block(self.value, "bytes.pop.none");
        self.builder
            .build_conditional_branch(found, some, none)
            .llvm_ctx("select bytes pop outcome")?;
        self.builder.position_at_end(none);
        self.write_variant_value(optional, 1, &[], option)?;
        self.emit_result_edge(Some(result), normal)?;
        self.builder.position_at_end(some);
        let popped = self
            .builder
            .build_int_truncate(byte, self.ctx.i8_type(), "bytes.pop.value")
            .llvm_ctx("narrow the popped byte")?;
        self.write_variant_value(optional, 0, &[popped.into()], option)?;
        self.emit_result_edge(Some(result), normal)
    }

    pub(super) fn emit_bytes_get(
        &self,
        bytes: StorageId,
        index: StorageId,
        result: StorageId,
        option: PhysicalVariantId,
        normal: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let value = self.load(bytes, "bytes.get.value")?.into_struct_value();
        let pointer = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::PTR, "bytes.get.pointer")
            .llvm_ctx("extract bytes get pointer")?
            .into_pointer_value();
        let offset = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::OFFSET, "bytes.get.offset")
            .llvm_ctx("extract bytes get offset")?
            .into_int_value();
        let len = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::LEN, "bytes.get.length")
            .llvm_ctx("extract bytes get length")?
            .into_int_value();
        let index = self.load(index, "bytes.get.index")?.into_int_value();
        let len64 = self
            .builder
            .build_int_z_extend(len, self.ctx.i64_type(), "bytes.get.length.i64")
            .llvm_ctx("widen bytes get length")?;
        let offset64 = self
            .builder
            .build_int_z_extend(offset, self.ctx.i64_type(), "bytes.get.offset.i64")
            .llvm_ctx("widen bytes get offset")?;
        let byte_offset = self
            .builder
            .build_int_add(offset64, index, "bytes.get.byte.offset")
            .llvm_ctx("calculate bytes get offset")?;
        let negative = self
            .builder
            .build_int_compare(
                IntPredicate::SLT,
                index,
                self.ctx.i64_type().const_zero(),
                "bytes.get.negative",
            )
            .llvm_ctx("guard negative bytes get index")?;
        let past_end = self
            .builder
            .build_int_compare(IntPredicate::SGE, index, len64, "bytes.get.past.end")
            .llvm_ctx("guard bytes get upper bound")?;
        let null = self
            .builder
            .build_is_null(pointer, "bytes.get.null")
            .llvm_ctx("guard null bytes get pointer")?;
        let overflow = self
            .builder
            .build_int_compare(
                IntPredicate::UGT,
                byte_offset,
                self.ctx.i64_type().const_int(u64::from(u32::MAX), false),
                "bytes.get.offset.overflow",
            )
            .llvm_ctx("guard bytes get offset overflow")?;
        let invalid = self
            .builder
            .build_or(negative, past_end, "bytes.get.bounds")
            .and_then(|v| self.builder.build_or(v, null, "bytes.get.invalid"))
            .and_then(|v| self.builder.build_or(v, overflow, "bytes.get.failure"))
            .llvm_ctx("combine bytes get guards")?;
        let some = self.ctx.append_basic_block(self.value, "bytes.get.some");
        let none = self.ctx.append_basic_block(self.value, "bytes.get.none");
        self.builder
            .build_conditional_branch(invalid, none, some)
            .llvm_ctx("select bytes get result")?;
        self.builder.position_at_end(none);
        self.write_variant_value(self.slots[result.0 as usize], 1, &[], option)?;
        self.emit_result_edge(Some(result), normal)?;
        self.builder.position_at_end(some);
        let read_at = unsafe {
            self.builder.build_gep(
                self.ctx.i8_type(),
                pointer,
                &[byte_offset],
                "bytes.get.address",
            )
        }
        .llvm_ctx("calculate bytes get address")?;
        let byte = self
            .builder
            .build_load(self.ctx.i8_type(), read_at, "bytes.get.byte")
            .llvm_ctx("load bytes get byte")?;
        self.write_variant_value(self.slots[result.0 as usize], 0, &[byte], option)?;
        self.emit_result_edge(Some(result), normal)
    }

    pub(super) fn emit_bytes_set(
        &self,
        bytes: StorageId,
        index: StorageId,
        byte: StorageId,
        result: StorageId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let value = self.load(bytes, "bytes.set.value")?.into_struct_value();
        let pointer = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::PTR, "bytes.set.pointer")
            .llvm_ctx("extract bytes set pointer")?
            .into_pointer_value();
        let offset = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::OFFSET, "bytes.set.offset")
            .llvm_ctx("extract bytes set offset")?
            .into_int_value();
        let len = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::LEN, "bytes.set.length")
            .llvm_ctx("extract bytes set length")?
            .into_int_value();
        let index = self.load(index, "bytes.set.index")?.into_int_value();
        let len64 = self
            .builder
            .build_int_z_extend(len, self.ctx.i64_type(), "bytes.set.length.i64")
            .llvm_ctx("widen bytes set length")?;
        let offset64 = self
            .builder
            .build_int_z_extend(offset, self.ctx.i64_type(), "bytes.set.offset.i64")
            .llvm_ctx("widen bytes set offset")?;
        let byte_offset = self
            .builder
            .build_int_add(offset64, index, "bytes.set.byte.offset")
            .llvm_ctx("calculate bytes set offset")?;
        let negative = self
            .builder
            .build_int_compare(
                IntPredicate::SLT,
                index,
                self.ctx.i64_type().const_zero(),
                "bytes.set.negative",
            )
            .llvm_ctx("guard negative bytes set index")?;
        let past_end = self
            .builder
            .build_int_compare(IntPredicate::SGE, index, len64, "bytes.set.past.end")
            .llvm_ctx("guard bytes set upper bound")?;
        let null = self
            .builder
            .build_is_null(pointer, "bytes.set.null")
            .llvm_ctx("guard null bytes set pointer")?;
        let overflow = self
            .builder
            .build_int_compare(
                IntPredicate::UGT,
                byte_offset,
                self.ctx.i64_type().const_int(u64::from(u32::MAX), false),
                "bytes.set.offset.overflow",
            )
            .llvm_ctx("guard bytes set offset overflow")?;
        let invalid = self
            .builder
            .build_or(negative, past_end, "bytes.set.bounds")
            .and_then(|v| self.builder.build_or(v, null, "bytes.set.invalid"))
            .and_then(|v| self.builder.build_or(v, overflow, "bytes.set.failure"))
            .llvm_ctx("combine bytes set guards")?;
        let safe = self.ctx.append_basic_block(self.value, "bytes.set.safe");
        let failed = self.ctx.append_basic_block(self.value, "bytes.set.failure");
        self.builder
            .build_conditional_branch(invalid, failed, safe)
            .llvm_ctx("select bytes set outcome")?;
        self.builder.position_at_end(failed);
        self.initialize_bounds_fault(
            hew_runtime::fault::BOUNDS_BYTES_INDEX,
            index,
            self.ctx.i64_type().const_zero(),
            len64,
        )?;
        self.emit_edge(failure)?;
        self.builder.position_at_end(safe);
        let byte_val = self.load(byte, "bytes.set.byte")?.into_int_value();
        let rc = self.bytes_header_word(pointer, -8, true, "bytes.set.rc")?;
        let unique = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                rc,
                self.ctx.i32_type().const_int(1, false),
                "bytes.set.unique",
            )
            .llvm_ctx("test unique bytes owner count")?;
        let inline = self.ctx.append_basic_block(self.value, "bytes.set.inline");
        let slow = self.ctx.append_basic_block(self.value, "bytes.set.slow");
        let done = self.ctx.append_basic_block(self.value, "bytes.set.done");
        let branch = self
            .builder
            .build_conditional_branch(unique, inline, slow)
            .llvm_ctx("select unshared bytes store")?;
        attach_branch_weights(self.ctx, branch, 1 << 12, 1)?;
        self.builder.position_at_end(inline);
        // SAFETY: `safe` verified non-null `pointer` and in-bounds `byte_offset`.
        let write_at = unsafe {
            self.builder.build_in_bounds_gep(
                self.ctx.i8_type(),
                pointer,
                &[byte_offset],
                "bytes.set.at",
            )
        }
        .llvm_ctx("address checked bytes element")?;
        self.builder
            .build_store(write_at, byte_val)
            .llvm_ctx("store unique bytes element")?;
        self.clear_owned(bytes)?;
        self.store(result, value.into())?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish inline bytes store")?;
        self.builder.position_at_end(slow);
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let slow_slot = self
            .value_emitter()
            .entry_scratch(value.get_type().into(), "bytes.set.slow.slot")?;
        self.builder
            .build_store(slow_slot, value)
            .llvm_ctx("stage shared bytes triple for set")?;
        let function = get_or_declare_external_widened(
            self.llvm,
            "hew_bytes_set_checked",
            self.ctx.i32_type().fn_type(
                &[
                    ptr.into(),
                    self.ctx.i64_type().into(),
                    self.ctx.i8_type().into(),
                ],
                false,
            ),
            &[(2, Widen::Zero)],
        )?;
        let status = self.runtime_call_value(
            function,
            &[slow_slot.into(), index.into(), byte_val.into()],
            "bytes.set",
        )?;
        self.check_budget_status(status.into_int_value(), failure)?;
        let updated = self
            .builder
            .build_load(value.get_type(), slow_slot, "bytes.set.result")
            .llvm_ctx("load detached bytes triple")?;
        self.clear_owned(bytes)?;
        self.store(result, updated)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish slow bytes store")?;
        self.builder.position_at_end(done);
        self.emit_result_edge(Some(result), normal)
    }

    pub(super) fn emit_bytes_push(
        &self,
        bytes: StorageId,
        byte: StorageId,
        result: StorageId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let value = self.load(bytes, "bytes.push.value")?.into_struct_value();
        let byte_val = self.load(byte, "bytes.push.byte")?.into_int_value();
        let pointer = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::PTR, "bytes.push.pointer")
            .llvm_ctx("extract bytes push pointer")?
            .into_pointer_value();
        let non_null = self
            .builder
            .build_is_not_null(pointer, "bytes.push.nonnull")
            .llvm_ctx("check non-null bytes buffer")?;
        let check_room = self.ctx.append_basic_block(self.value, "bytes.push.room");
        let check_rc = self.ctx.append_basic_block(self.value, "bytes.push.rc");
        let inline = self.ctx.append_basic_block(self.value, "bytes.push.inline");
        let slow = self.ctx.append_basic_block(self.value, "bytes.push.slow");
        let done = self.ctx.append_basic_block(self.value, "bytes.push.done");
        let non_null_br = self
            .builder
            .build_conditional_branch(non_null, check_room, slow)
            .llvm_ctx("select non-null bytes push")?;
        attach_branch_weights(self.ctx, non_null_br, 1 << 12, 1)?;

        self.builder.position_at_end(check_room);
        let offset = self
            .builder
            .build_extract_value(
                value,
                runtime_abi::bytes_triple::OFFSET,
                "bytes.push.offset",
            )
            .llvm_ctx("extract bytes push offset")?
            .into_int_value();
        let len = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::LEN, "bytes.push.length")
            .llvm_ctx("extract bytes push length")?
            .into_int_value();
        let cap = self.bytes_header_word(pointer, -4, false, "bytes.push.cap")?;
        let i64_ty = self.ctx.i64_type();
        let offset64 = self
            .builder
            .build_int_z_extend(offset, i64_ty, "bytes.push.offset64")
            .llvm_ctx("widen bytes push offset")?;
        let len64 = self
            .builder
            .build_int_z_extend(len, i64_ty, "bytes.push.len64")
            .llvm_ctx("widen bytes push length")?;
        let cap64 = self
            .builder
            .build_int_z_extend(cap, i64_ty, "bytes.push.cap64")
            .llvm_ctx("widen bytes push capacity")?;
        let end64 = self
            .builder
            .build_int_nuw_add(offset64, len64, "bytes.push.end64")
            .llvm_ctx("compute bytes active end")?;
        let has_room = self
            .builder
            .build_int_compare(IntPredicate::ULT, end64, cap64, "bytes.push.has.room")
            .llvm_ctx("test spare bytes capacity")?;
        let room_br = self
            .builder
            .build_conditional_branch(has_room, check_rc, slow)
            .llvm_ctx("select inline bytes push capacity")?;
        attach_branch_weights(self.ctx, room_br, 1 << 12, 1)?;

        self.builder.position_at_end(check_rc);
        let rc = self.bytes_header_word(pointer, -8, true, "bytes.push.rc")?;
        let unique = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                rc,
                self.ctx.i32_type().const_int(1, false),
                "bytes.push.unique",
            )
            .llvm_ctx("test unique bytes owner count")?;
        let rc_br = self
            .builder
            .build_conditional_branch(unique, inline, slow)
            .llvm_ctx("select unshared bytes push")?;
        attach_branch_weights(self.ctx, rc_br, 1 << 12, 1)?;

        self.builder.position_at_end(inline);
        // SAFETY: `end64 < cap64` and `pointer` is uniquely owned and non-null.
        let write_at = unsafe {
            self.builder
                .build_in_bounds_gep(self.ctx.i8_type(), pointer, &[end64], "bytes.push.at")
        }
        .llvm_ctx("address bytes append slot")?;
        self.builder
            .build_store(write_at, byte_val)
            .llvm_ctx("store appended byte")?;
        let next_len = self
            .builder
            .build_int_nuw_add(
                len,
                self.ctx.i32_type().const_int(1, false),
                "bytes.push.next",
            )
            .llvm_ctx("increment bytes length")?;
        let updated = self
            .builder
            .build_insert_value(
                value,
                next_len,
                runtime_abi::bytes_triple::LEN,
                "bytes.push.updated",
            )
            .llvm_ctx("update bytes triple length")?;
        self.store(result, updated.into_struct_value().into())?;
        self.clear_owned(bytes)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish inline bytes push")?;

        self.builder.position_at_end(slow);
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let slow_slot = self
            .value_emitter()
            .entry_scratch(value.get_type().into(), "bytes.push.slow.slot")?;
        self.builder
            .build_store(slow_slot, value)
            .llvm_ctx("stage bytes triple for slow push")?;
        let function = get_or_declare_external_widened(
            self.llvm,
            "hew_bytes_push_checked",
            self.ctx
                .i32_type()
                .fn_type(&[ptr.into(), self.ctx.i8_type().into(), ptr.into()], false),
            &[(1, Widen::Zero)],
        )?;
        let status = self.runtime_call_value(
            function,
            &[
                slow_slot.into(),
                byte_val.into(),
                self.slots[result.0 as usize].into(),
            ],
            "bytes.push.owned",
        )?;
        self.check_budget_status(status.into_int_value(), failure)?;
        self.clear_owned(bytes)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish slow bytes push")?;

        self.builder.position_at_end(done);
        self.emit_result_edge(Some(result), normal)
    }

    /// Load a `u32` header word (`refcount` at `-8` or `capacity` at `-4`)
    /// from a non-null `BytesTriple` data pointer.
    fn bytes_header_word(
        &self,
        pointer: PointerValue<'ctx>,
        byte_offset: i64,
        atomic_acquire: bool,
        name: &str,
    ) -> CodegenResult<IntValue<'ctx>> {
        let i32_ty = self.ctx.i32_type();
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let offset = word.const_int(byte_offset.cast_unsigned(), true);
        // SAFETY: `bytes.rs::alloc_buf` places `[refcount: u32, capacity: u32]`
        // in the 8 bytes immediately preceding every non-null data pointer.
        let slot = unsafe {
            self.builder.build_in_bounds_gep(
                self.ctx.i8_type(),
                pointer,
                &[offset],
                "bytes.header.slot",
            )
        }
        .llvm_ctx("address bytes header word")?;
        if atomic_acquire {
            return self.load_owner_count(i32_ty, slot, name);
        }
        Ok(self
            .builder
            .build_load(i32_ty, slot, name)
            .llvm_ctx("load bytes header word")?
            .into_int_value())
    }

    /// Call `hew_string_length` on `text` and return its `i64` result.
    fn string_length(
        &self,
        text: StorageId,
        name: &str,
    ) -> CodegenResult<inkwell::values::IntValue<'ctx>> {
        let function = get_or_declare_external(
            self.llvm,
            "hew_string_length",
            self.ctx
                .i64_type()
                .fn_type(&[self.ctx.ptr_type(AddressSpace::default()).into()], false),
        )?;
        let value = self.runtime_call_value(function, &[self.load(text, name)?.into()], name)?;
        Ok(value.into_int_value())
    }

    /// Load `(byte_len, scalar_len)` from a non-null `HewStringHeader`.
    fn string_header_lengths(
        &self,
        text_ptr: PointerValue<'ctx>,
    ) -> CodegenResult<(
        inkwell::values::IntValue<'ctx>,
        inkwell::values::IntValue<'ctx>,
    )> {
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let header_ty = runtime_abi::string_header::RECORD.llvm_type(self.ctx, self.target_data);
        let byte_slot = self
            .builder
            .build_struct_gep(
                header_ty,
                text_ptr,
                runtime_abi::string_header::BYTE_LEN,
                "string.byte_len.slot",
            )
            .llvm_ctx("address string byte length")?;
        let byte_len = self
            .builder
            .build_load(word, byte_slot, "string.byte_len")
            .llvm_ctx("load string byte length")?
            .into_int_value();
        let scalar_slot = self
            .builder
            .build_struct_gep(
                header_ty,
                text_ptr,
                runtime_abi::string_header::SCALAR_LEN,
                "string.scalar_len.slot",
            )
            .llvm_ctx("address string scalar length")?;
        let scalar_len = self
            .builder
            .build_load(word, scalar_slot, "string.scalar_len")
            .llvm_ctx("load string scalar length")?
            .into_int_value();
        Ok((byte_len, scalar_len))
    }

    /// Read one checked Unicode scalar from a non-null `HewString` whose
    /// `index_value` has already been verified in `0..scalar_len`.
    /// When `byte_len == scalar_len`, every scalar is a single ASCII byte
    /// directly after `HewStringHeader`; otherwise call `runtime_read`.
    fn emit_string_char_checked(
        &self,
        text_ptr: PointerValue<'ctx>,
        byte_len: inkwell::values::IntValue<'ctx>,
        scalar_len: inkwell::values::IntValue<'ctx>,
        index_value: inkwell::values::IntValue<'ctx>,
        runtime_read: &str,
    ) -> CodegenResult<inkwell::values::IntValue<'ctx>> {
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let i8_ty = self.ctx.i8_type();
        let i32_ty = self.ctx.i32_type();
        let header_ty = runtime_abi::string_header::RECORD.llvm_type(self.ctx, self.target_data);
        let is_ascii = self
            .builder
            .build_int_compare(IntPredicate::EQ, byte_len, scalar_len, "string.is_ascii")
            .llvm_ctx("test ASCII string fast path")?;
        let ascii_bb = self.ctx.append_basic_block(self.value, "string.char.ascii");
        let utf8_bb = self.ctx.append_basic_block(self.value, "string.char.utf8");
        let done_bb = self.ctx.append_basic_block(self.value, "string.char.done");
        let branch = self
            .builder
            .build_conditional_branch(is_ascii, ascii_bb, utf8_bb)
            .llvm_ctx("select ASCII or UTF-8 string index")?;
        attach_branch_weights(self.ctx, branch, 1 << 12, 1)?;

        self.builder.position_at_end(ascii_bb);
        // SAFETY: `text_ptr` is a live non-null `HewString` allocation whose
        // UTF-8 payload starts immediately after `HewStringHeader`, and
        // `index_value < scalar_len == byte_len`.
        let byte_ptr = unsafe {
            let data = self
                .builder
                .build_in_bounds_gep(
                    header_ty,
                    text_ptr,
                    &[word.const_int(1, false)],
                    "string.data",
                )
                .llvm_ctx("address string payload bytes")?;
            let word_index = self
                .builder
                .build_int_truncate_or_bit_cast(index_value, word, "string.byte.index")
                .llvm_ctx("narrow checked string index to target word")?;
            self.builder
                .build_in_bounds_gep(i8_ty, data, &[word_index], "string.byte.slot")
                .llvm_ctx("address checked ASCII byte")?
        };
        let byte = self
            .builder
            .build_load(i8_ty, byte_ptr, "string.byte")
            .llvm_ctx("load checked ASCII byte")?
            .into_int_value();
        let ascii_scalar = self
            .builder
            .build_int_z_extend(byte, i32_ty, "string.ascii.char")
            .llvm_ctx("widen ASCII byte to char")?;
        let ascii_end = self.builder.get_insert_block().ok_or_else(|| {
            CodegenError::FailClosed("ASCII string read has no insertion block".into())
        })?;
        self.builder
            .build_unconditional_branch(done_bb)
            .llvm_ctx("finish ASCII string read")?;

        self.builder.position_at_end(utf8_bb);
        let function = get_or_declare_external(
            self.llvm,
            runtime_read,
            i32_ty.fn_type(
                &[
                    self.ctx.ptr_type(AddressSpace::default()).into(),
                    self.ctx.i64_type().into(),
                ],
                false,
            ),
        )?;
        let utf8_scalar = self
            .runtime_call_value(
                function,
                &[text_ptr.into(), index_value.into()],
                "string.utf8.char",
            )?
            .into_int_value();
        let utf8_end = self.builder.get_insert_block().ok_or_else(|| {
            CodegenError::FailClosed("UTF-8 string read has no insertion block".into())
        })?;
        self.builder
            .build_unconditional_branch(done_bb)
            .llvm_ctx("finish UTF-8 string read")?;

        self.builder.position_at_end(done_bb);
        let scalar = self
            .builder
            .build_phi(i32_ty, "string.char")
            .llvm_ctx("merge string character result")?;
        scalar.add_incoming(&[(&ascii_scalar, ascii_end), (&utf8_scalar, utf8_end)]);
        Ok(scalar.as_basic_value().into_int_value())
    }

    /// Read the character at a byte offset, or the one before it, with the
    /// offset past it. A one-byte character is read here; the runtime reads
    /// the others and answers an offset outside the text.
    pub(super) fn emit_string_cursor_step(
        &self,
        family: RuntimeCallFamily,
        arguments: &PhysicalArguments,
        (text, offset): (StorageId, StorageId),
        result: StorageId,
    ) -> CodegenResult<()> {
        let i8_ty = self.ctx.i8_type();
        let i64_ty = self.ctx.i64_type();
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let header_ty = runtime_abi::string_header::RECORD.llvm_type(self.ctx, self.target_data);
        let text = self.load(text, "string.step.text")?.into_pointer_value();
        let offset = self.load(offset, "string.step.offset")?.into_int_value();
        let one = i64_ty.const_int(1, false);
        let back = family == RuntimeCallFamily::StringCursorStepBack;
        let previous = self
            .builder
            .build_int_sub(offset, one, "string.step.previous")
            .llvm_ctx("step back one byte")?;
        let following = self
            .builder
            .build_int_add(offset, one, "string.step.following")
            .llvm_ctx("step over one byte")?;
        let (at, next) = if back {
            (previous, previous)
        } else {
            (offset, following)
        };
        let [nonnull, inside, ascii, other, done] = ["nonnull", "inside", "ascii", "other", "done"]
            .map(|name| {
                self.ctx
                    .append_basic_block(self.value, &format!("string.step.{name}"))
            });
        let is_null = self
            .builder
            .build_is_null(text, "string.step.is_null")
            .llvm_ctx("check empty string")?;
        self.builder
            .build_conditional_branch(is_null, other, nonnull)
            .llvm_ctx("branch on empty string")?;

        self.builder.position_at_end(nonnull);
        let (byte_len, _) = self.string_header_lengths(text)?;
        let length = self
            .builder
            .build_int_z_extend_or_bit_cast(byte_len, i64_ty, "string.step.length")
            .llvm_ctx("widen string byte length")?;
        // Unsigned comparison also refuses a negative offset.
        let in_text = self
            .builder
            .build_int_compare(IntPredicate::ULT, at, length, "string.step.in_text")
            .llvm_ctx("check string offset")?;
        self.builder
            .build_conditional_branch(in_text, inside, other)
            .llvm_ctx("branch on string offset")?;

        self.builder.position_at_end(inside);
        let word_offset = self
            .builder
            .build_int_truncate_or_bit_cast(at, word, "string.step.word")
            .llvm_ctx("narrow string offset to target word")?;
        // SAFETY: the payload starts right after the header, and the offset is
        // below its length.
        let slot = unsafe {
            let data = self
                .builder
                .build_in_bounds_gep(header_ty, text, &[word.const_int(1, false)], "string.data")
                .llvm_ctx("address string payload bytes")?;
            self.builder
                .build_in_bounds_gep(i8_ty, data, &[word_offset], "string.step.slot")
                .llvm_ctx("address string byte")?
        };
        let byte = self
            .builder
            .build_load(i8_ty, slot, "string.step.byte")
            .llvm_ctx("load string byte")?
            .into_int_value();
        let is_ascii = self
            .builder
            .build_int_compare(
                IntPredicate::ULT,
                byte,
                i8_ty.const_int(0x80, false),
                "string.step.is_ascii",
            )
            .llvm_ctx("test one-byte character")?;
        self.builder
            .build_conditional_branch(is_ascii, ascii, other)
            .llvm_ctx("branch on one-byte character")?;

        self.builder.position_at_end(ascii);
        let scalar = self
            .builder
            .build_int_z_extend(byte, self.ctx.i32_type(), "string.step.char")
            .llvm_ctx("widen one-byte character")?;
        let step = llvm_type(self.ctx, &self.slot_layout(result)?.repr)?.into_struct_type();
        let step = self
            .builder
            .build_insert_value(step.get_undef(), scalar, 0, "string.step.scalar")
            .llvm_ctx("store the character read")?;
        let step = self
            .builder
            .build_insert_value(step, next, 1, "string.step.next")
            .llvm_ctx("store the next offset")?;
        self.store(result, step.into_struct_value().into())?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish one-byte character")?;

        self.builder.position_at_end(other);
        self.emit_direct_runtime_call(family, arguments, Some(result))?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish character read")?;

        self.builder.position_at_end(done);
        Ok(())
    }

    /// `s.get(i)` — optional codepoint read on `string`. Inlines the null,
    /// bounds and single-byte ASCII load; multi-byte strings call
    /// `hew_string_get`.
    pub(super) fn emit_string_get(
        &self,
        text: StorageId,
        index: StorageId,
        destination: PointerValue<'ctx>,
        option: PhysicalVariantId,
    ) -> CodegenResult<()> {
        let i64_ty = self.ctx.i64_type();
        let text_ptr = self.load(text, "string.get.text")?.into_pointer_value();
        let index_value = self.load(index, "string.get.index")?.into_int_value();
        let is_null = self
            .builder
            .build_is_null(text_ptr, "string.get.is_null")
            .llvm_ctx("check empty string")?;
        let nonnull = self
            .ctx
            .append_basic_block(self.value, "string.get.nonnull");
        let in_bounds_bb = self
            .ctx
            .append_basic_block(self.value, "string.get.in_bounds");
        let absent = self.ctx.append_basic_block(self.value, "string.get.absent");
        let complete = self
            .ctx
            .append_basic_block(self.value, "string.get.complete");
        let null_branch = self
            .builder
            .build_conditional_branch(is_null, absent, nonnull)
            .llvm_ctx("branch on empty string")?;
        attach_branch_weights(self.ctx, null_branch, 1, 1 << 12)?;

        self.builder.position_at_end(nonnull);
        let (byte_len, scalar_len) = self.string_header_lengths(text_ptr)?;
        let len64 = self
            .builder
            .build_int_z_extend_or_bit_cast(scalar_len, i64_ty, "string.get.len")
            .llvm_ctx("widen string scalar length")?;
        // Unsigned comparison also rejects every negative signed index.
        let in_bounds = self
            .builder
            .build_int_compare(
                IntPredicate::ULT,
                index_value,
                len64,
                "string.get.in_bounds",
            )
            .llvm_ctx("check string get bounds")?;
        let bounds_branch = self
            .builder
            .build_conditional_branch(in_bounds, in_bounds_bb, absent)
            .llvm_ctx("branch on string get bounds")?;
        attach_branch_weights(self.ctx, bounds_branch, 1 << 12, 1)?;

        self.builder.position_at_end(in_bounds_bb);
        let scalar = self.emit_string_char_checked(
            text_ptr,
            byte_len,
            scalar_len,
            index_value,
            "hew_string_get",
        )?;
        self.write_variant_value(destination, 0, &[scalar.into()], option)?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish string get hit")?;

        self.builder.position_at_end(absent);
        self.write_variant_value(destination, 1, &[], option)?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish string get miss")?;

        self.builder.position_at_end(complete);
        Ok(())
    }

    /// `s[i]` — codepoint index on `string`. MIR proves the bounds check
    /// here (mirrors [`Self::emit_bytes_index`]) so a violation reports
    /// through the canonical `Trap { IndexOutOfBounds }` edge rather than
    /// the runtime's own internal abort path. ASCII strings load the byte
    /// directly after `HewStringHeader`; multi-byte strings call
    /// `hew_string_index`.
    pub(super) fn emit_string_index(
        &self,
        text: StorageId,
        index: StorageId,
        result: StorageId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let i64_ty = self.ctx.i64_type();
        let text_ptr = self.load(text, "string.index.text")?.into_pointer_value();
        let index_value = self.load(index, "string.index.index")?.into_int_value();
        let is_null = self
            .builder
            .build_is_null(text_ptr, "string.index.is_null")
            .llvm_ctx("check empty string")?;
        let entry_end = self.builder.get_insert_block().ok_or_else(|| {
            CodegenError::FailClosed("string index has no insertion block".into())
        })?;
        let nonnull = self
            .ctx
            .append_basic_block(self.value, "string.index.nonnull");
        let safe = self.ctx.append_basic_block(self.value, "string.index.safe");
        let failed = self
            .ctx
            .append_basic_block(self.value, "string.index.failure");
        let null_branch = self
            .builder
            .build_conditional_branch(is_null, failed, nonnull)
            .llvm_ctx("branch on empty string index")?;
        attach_branch_weights(self.ctx, null_branch, 1, 1 << 12)?;

        self.builder.position_at_end(nonnull);
        let (byte_len, scalar_len) = self.string_header_lengths(text_ptr)?;
        let len64 = self
            .builder
            .build_int_z_extend_or_bit_cast(scalar_len, i64_ty, "string.index.length")
            .llvm_ctx("widen string scalar length")?;
        // Unsigned comparison also rejects every negative signed index.
        let in_bounds = self
            .builder
            .build_int_compare(
                IntPredicate::ULT,
                index_value,
                len64,
                "string.index.in_bounds",
            )
            .llvm_ctx("guard string index bounds")?;
        let nonnull_end = self.builder.get_insert_block().ok_or_else(|| {
            CodegenError::FailClosed("string index bounds check has no insertion block".into())
        })?;
        let bounds_branch = self
            .builder
            .build_conditional_branch(in_bounds, safe, failed)
            .llvm_ctx("branch around fallible string index call")?;
        attach_branch_weights(self.ctx, bounds_branch, 1 << 12, 1)?;

        self.builder.position_at_end(failed);
        let failed_len = self
            .builder
            .build_phi(i64_ty, "string.index.failed.len")
            .llvm_ctx("merge failed string length")?;
        let zero = i64_ty.const_zero();
        failed_len.add_incoming(&[(&zero, entry_end), (&len64, nonnull_end)]);
        self.initialize_bounds_fault(
            hew_runtime::fault::BOUNDS_STRING_INDEX,
            index_value,
            zero,
            failed_len.as_basic_value().into_int_value(),
        )?;
        self.emit_edge(failure)?;

        self.builder.position_at_end(safe);
        let value = self.emit_string_char_checked(
            text_ptr,
            byte_len,
            scalar_len,
            index_value,
            "hew_string_index",
        )?;
        self.store(result, value.into())?;
        self.emit_result_edge(Some(result), normal)
    }

    /// `s[a..b]` — codepoint range-slice on `string` (`0 <= start <= end <=
    /// len`, matching [`Self::emit_string_index`]'s MIR-level bounds proof).
    /// `b[a..b]` and its open-ended forms. The bounds guard lives here, like
    /// [`Self::emit_bytes_index`], so a violation reports through the canonical
    /// `Trap { IndexOutOfBounds }` edge instead of the runtime's abort path.
    /// An absent end bound is the receiver's own length.
    pub(super) fn emit_bytes_slice(
        &self,
        bytes: StorageId,
        start: StorageId,
        end: Option<StorageId>,
        result: StorageId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let i64_ty = self.ctx.i64_type();
        let value = self.load(bytes, "bytes.slice.value")?.into_struct_value();
        let len = self
            .builder
            .build_extract_value(value, runtime_abi::bytes_triple::LEN, "bytes.slice.length")
            .llvm_ctx("extract bytes slice length")?
            .into_int_value();
        let len64 = self
            .builder
            .build_int_z_extend(len, i64_ty, "bytes.slice.length.i64")
            .llvm_ctx("widen bytes slice length")?;
        let start_value = self.load(start, "bytes.slice.start")?.into_int_value();
        let end_value = match end {
            Some(end) => self.load(end, "bytes.slice.end")?.into_int_value(),
            None => len64,
        };
        let start_negative = self
            .builder
            .build_int_compare(
                IntPredicate::SLT,
                start_value,
                i64_ty.const_zero(),
                "bytes.slice.start.negative",
            )
            .llvm_ctx("guard negative bytes slice start")?;
        let end_negative = self
            .builder
            .build_int_compare(
                IntPredicate::SLT,
                end_value,
                i64_ty.const_zero(),
                "bytes.slice.end.negative",
            )
            .llvm_ctx("guard negative bytes slice end")?;
        let inverted = self
            .builder
            .build_int_compare(
                IntPredicate::SGT,
                start_value,
                end_value,
                "bytes.slice.inverted",
            )
            .llvm_ctx("guard inverted bytes slice range")?;
        let past_end = self
            .builder
            .build_int_compare(IntPredicate::SGT, end_value, len64, "bytes.slice.past.end")
            .llvm_ctx("guard bytes slice upper bound")?;
        let out_of_bounds = self
            .builder
            .build_or(start_negative, end_negative, "bytes.slice.bounds.a")
            .and_then(|a| self.builder.build_or(a, inverted, "bytes.slice.bounds.b"))
            .and_then(|b| {
                self.builder
                    .build_or(b, past_end, "bytes.slice.bounds.condition")
            })
            .llvm_ctx("combine bytes slice guards")?;
        let safe = self.ctx.append_basic_block(self.value, "bytes.slice.safe");
        let failed = self
            .ctx
            .append_basic_block(self.value, "bytes.slice.failure");
        self.builder
            .build_conditional_branch(out_of_bounds, failed, safe)
            .llvm_ctx("branch around fallible bytes slice call")?;

        self.builder.position_at_end(failed);
        self.initialize_bounds_fault(
            hew_runtime::fault::BOUNDS_SLICE,
            start_value,
            end_value,
            len64,
        )?;
        self.emit_edge(failure)?;

        self.builder.position_at_end(safe);
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let function = get_or_declare_external(
            self.llvm,
            "hew_bytes_slice_owned",
            self.ctx.void_type().fn_type(
                &[ptr.into(), i64_ty.into(), i64_ty.into(), ptr.into()],
                false,
            ),
        )?;
        self.runtime_call_void(
            function,
            &[
                self.slots[bytes.0 as usize].into(),
                start_value.into(),
                end_value.into(),
                self.slots[result.0 as usize].into(),
            ],
            "bytes.slice",
        )?;
        self.publish_managed_result(result, failure)?;
        self.emit_result_edge(Some(result), normal)
    }

    pub(super) fn emit_string_slice_codepoints(
        &self,
        text: StorageId,
        start: StorageId,
        end: StorageId,
        result: StorageId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let len = self.string_length(text, "string.slice.length")?;
        let start_value = self.load(start, "string.slice.start")?.into_int_value();
        let end_value = self.load(end, "string.slice.end")?.into_int_value();
        let start_negative = self
            .builder
            .build_int_compare(
                IntPredicate::SLT,
                start_value,
                self.ctx.i64_type().const_zero(),
                "string.slice.start.negative",
            )
            .llvm_ctx("guard negative string slice start")?;
        let end_negative = self
            .builder
            .build_int_compare(
                IntPredicate::SLT,
                end_value,
                self.ctx.i64_type().const_zero(),
                "string.slice.end.negative",
            )
            .llvm_ctx("guard negative string slice end")?;
        let inverted = self
            .builder
            .build_int_compare(
                IntPredicate::SGT,
                start_value,
                end_value,
                "string.slice.inverted",
            )
            .llvm_ctx("guard inverted string slice range")?;
        let past_end = self
            .builder
            .build_int_compare(IntPredicate::SGT, end_value, len, "string.slice.past.end")
            .llvm_ctx("guard string slice upper bound")?;
        let out_of_bounds = self
            .builder
            .build_or(start_negative, end_negative, "string.slice.bounds.a")
            .and_then(|a| self.builder.build_or(a, inverted, "string.slice.bounds.b"))
            .and_then(|b| {
                self.builder
                    .build_or(b, past_end, "string.slice.bounds.condition")
            })
            .llvm_ctx("combine string slice guards")?;
        let safe = self.ctx.append_basic_block(self.value, "string.slice.safe");
        let failed = self
            .ctx
            .append_basic_block(self.value, "string.slice.failure");
        self.builder
            .build_conditional_branch(out_of_bounds, failed, safe)
            .llvm_ctx("branch around fallible string slice call")?;

        self.builder.position_at_end(failed);
        self.initialize_bounds_fault(
            hew_runtime::fault::BOUNDS_STRING_SLICE,
            start_value,
            end_value,
            len,
        )?;
        self.emit_edge(failure)?;

        self.builder.position_at_end(safe);
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let function = get_or_declare_external(
            self.llvm,
            "hew_string_slice_codepoints",
            ptr.fn_type(
                &[
                    ptr.into(),
                    self.ctx.i64_type().into(),
                    self.ctx.i64_type().into(),
                ],
                false,
            ),
        )?;
        let value = self.runtime_call_value(
            function,
            &[
                self.load(text, "string.slice.text")?.into(),
                start_value.into(),
                end_value.into(),
            ],
            "string.slice.codepoints",
        )?;
        self.store(result, value)?;
        self.publish_managed_result(result, failure)?;
        self.emit_result_edge(Some(result), normal)
    }

    /// `s[a..]` — open-ended codepoint range-slice on `string` (`0 <= start
    /// <= len`, matching [`Self::emit_string_slice_codepoints`]).
    pub(super) fn emit_string_slice_codepoints_from(
        &self,
        text: StorageId,
        start: StorageId,
        result: StorageId,
        normal: &PhysicalEdge,
        failure: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let len = self.string_length(text, "string.slice.from.length")?;
        let start_value = self
            .load(start, "string.slice.from.start")?
            .into_int_value();
        let negative = self
            .builder
            .build_int_compare(
                IntPredicate::SLT,
                start_value,
                self.ctx.i64_type().const_zero(),
                "string.slice.from.negative",
            )
            .llvm_ctx("guard negative string slice-from start")?;
        let past_end = self
            .builder
            .build_int_compare(
                IntPredicate::SGT,
                start_value,
                len,
                "string.slice.from.past.end",
            )
            .llvm_ctx("guard string slice-from upper bound")?;
        let out_of_bounds = self
            .builder
            .build_or(negative, past_end, "string.slice.from.bounds")
            .llvm_ctx("combine string slice-from guards")?;
        let safe = self
            .ctx
            .append_basic_block(self.value, "string.slice.from.safe");
        let failed = self
            .ctx
            .append_basic_block(self.value, "string.slice.from.failure");
        self.builder
            .build_conditional_branch(out_of_bounds, failed, safe)
            .llvm_ctx("branch around fallible string slice-from call")?;

        self.builder.position_at_end(failed);
        self.initialize_bounds_fault(
            hew_runtime::fault::BOUNDS_STRING_SLICE_FROM,
            start_value,
            self.ctx.i64_type().const_zero(),
            len,
        )?;
        self.emit_edge(failure)?;

        self.builder.position_at_end(safe);
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let function = get_or_declare_external(
            self.llvm,
            "hew_string_slice_codepoints_from",
            ptr.fn_type(&[ptr.into(), self.ctx.i64_type().into()], false),
        )?;
        let value = self.runtime_call_value(
            function,
            &[
                self.load(text, "string.slice.from.text")?.into(),
                start_value.into(),
            ],
            "string.slice.codepoints.from",
        )?;
        self.store(result, value)?;
        self.publish_managed_result(result, failure)?;
        self.emit_result_edge(Some(result), normal)
    }
}
