//! Trait-object tables, erasure and vtable dispatch.
//!
//! The runtime owns the layout: a `dyn Trait` value is the two-word
//! `HewTraitObject { data, vtable }`, and every table is the four-word prefix
//! (`drop_in_place`, `size_of`, `align_of`, `value_layout`) followed by one function pointer
//! per method slot. See `hew-runtime/src/trait_object.rs`.
//!
//! Each slot holds a thunk rather than the implementation itself, so the
//! dispatch site's function type depends only on the trait method, never on
//! the concrete receiver's carrier.

use super::*;
use hew_mir::physical::{DynAccess, PhysicalVtable, PhysicalVtableId, PhysicalVtableSlot};
use runtime_abi::{trait_object, vtable};

pub(super) fn vtable_symbol(id: PhysicalVtableId) -> String {
    format!("__hew_vtable_{}", id.0)
}

fn vtable_slot_symbol(id: PhysicalVtableId, slot: u32) -> String {
    format!("__hew_vtable_{}_slot_{slot}", id.0)
}

pub(super) fn prepared_dyn_symbol(callable: CallableId, result: StorageId) -> String {
    format!("__hew_prepared_dyn_{}_{}", callable.0, result.0)
}

/// The dispatch function type for one slot: the erased receiver rides a
/// pointer, the rest of the ABI is the private call convention.
fn dispatch_type<'ctx>(
    ctx: &'ctx Context,
    target: &hew_mir::physical::PhysicalTarget,
    signature: &hew_mir::physical::PhysicalCallSignature,
    is_resumable: bool,
) -> CodegenResult<inkwell::types::FunctionType<'ctx>> {
    let pointer = ctx.ptr_type(AddressSpace::default());
    let mut params: Vec<BasicMetadataTypeEnum<'ctx>> = vec![pointer.into()];
    for param in &signature.params {
        params.push(match param.carrier {
            ParamCarrier::Direct => llvm_type(ctx, &target_layout(target, &param.ty)?.repr)?.into(),
            ParamCarrier::Indirect => pointer.into(),
        });
    }
    if signature.has_return_slot() {
        params.push(pointer.into());
    }
    params.push(pointer.into());
    if is_resumable {
        params.push(pointer.into());
        Ok(pointer.fn_type(&params, false))
    } else {
        Ok(ctx.i32_type().fn_type(&params, false))
    }
}

fn dyn_parts<'ctx>(
    builder: &Builder<'ctx>,
    object: inkwell::values::StructValue<'ctx>,
) -> CodegenResult<(PointerValue<'ctx>, PointerValue<'ctx>)> {
    let data = builder
        .build_extract_value(object, trait_object::DATA, "dyn.data")
        .llvm_ctx("read the erased data pointer")?
        .into_pointer_value();
    let table = builder
        .build_extract_value(object, trait_object::VTABLE, "dyn.vtable")
        .llvm_ctx("read the dispatch table pointer")?
        .into_pointer_value();
    Ok((data, table))
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    #[allow(
        clippy::too_many_lines,
        reason = "uniform prepared entry adapts the existing checked vtable ABI"
    )]
    pub(super) fn emit_prepared_dyn_descriptor(
        &self,
        name: &str,
        environment: PointerValue<'ctx>,
        callee: &hew_mir::physical::PhysicalInvocationCallee,
    ) -> CodegenResult<()> {
        let hew_mir::physical::PhysicalInvocationCallee::Dyn {
            access,
            receiver,
            slot,
            is_resumable,
            signature,
            ..
        } = callee
        else {
            unreachable!("prepared dynamic descriptor requires a checked dynamic callee")
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let function = self.llvm.add_function(
            &format!("{name}_invoke"),
            pointer.fn_type(&[pointer.into(); 5], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let object_slot = function.get_nth_param(0).unwrap().into_pointer_value();
        let slots = function.get_nth_param(1).unwrap().into_pointer_value();
        let result = function.get_nth_param(2).unwrap().into_pointer_value();
        let fault = function.get_nth_param(3).unwrap().into_pointer_value();
        let state = function.get_nth_param(4).unwrap().into_pointer_value();
        let frame = is_resumable
            .then(|| {
                coro::begin(
                    self.ctx,
                    self.target_data,
                    &self.llvm,
                    &builder,
                    function,
                    state,
                )
            })
            .transpose()?;
        let object = builder
            .build_load(
                trait_object::RECORD.llvm_type(self.ctx, self.target_data),
                object_slot,
                "dyn.object",
            )
            .llvm_ctx("read prepared trait object")?
            .into_struct_value();
        if matches!(receiver, ArgumentTransfer::Move(_)) {
            // The pending call was in the account under the address of its
            // slot, which the next round uses again.
            let release = get_or_declare_external(
                &self.llvm,
                "hew_budget_release_backing",
                self.ctx
                    .void_type()
                    .fn_type(&[pointer.into(), self.ctx.i64_type().into()], false),
            )?;
            builder
                .build_call(
                    release,
                    &[
                        object_slot.into(),
                        self.ctx.i64_type().const_zero().into(),
                    ],
                    "",
                )
                .llvm_ctx("take the prepared trait object")?;
        }
        let (data, table) = dyn_parts(&builder, object)?;
        let word = hew_mir::physical::VTABLE_PREFIX_WORDS + *slot;
        // SAFETY: the checked physical slot belongs to this trait object.
        let entry = unsafe {
            builder.build_in_bounds_gep(
                pointer,
                table,
                &[self.ctx.i32_type().const_int(u64::from(word), false)],
                "dyn.entry",
            )
        }
        .llvm_ctx("address prepared vtable slot")?;
        let target = builder
            .build_load(pointer, entry, "dyn.target")
            .llvm_ctx("read prepared vtable entry")?
            .into_pointer_value();
        let mut args: Vec<BasicMetadataValueEnum<'ctx>> = vec![data.into()];
        for (index, parameter) in signature.params.iter().enumerate() {
            // SAFETY: verified TaskInvoke supplies one typed address per argument.
            let address = unsafe {
                builder.build_in_bounds_gep(
                    pointer,
                    slots,
                    &[self.ctx.i64_type().const_int(index as u64, false)],
                    "dyn.argument.address",
                )
            }
            .llvm_ctx("address prepared argument")?;
            let address = builder
                .build_load(pointer, address, "dyn.argument.slot")
                .llvm_ctx("read prepared argument address")?
                .into_pointer_value();
            args.push(match parameter.carrier {
                ParamCarrier::Indirect => address.into(),
                ParamCarrier::Direct => builder
                    .build_load(
                        llvm_type(self.ctx, &self.layout(&parameter.ty)?.repr)?,
                        address,
                        "dyn.argument",
                    )
                    .llvm_ctx("read typed prepared argument")?
                    .into(),
            });
        }
        if signature.has_return_slot() {
            args.push(result.into());
        }
        args.push(fault.into());
        let child = frame
            .as_ref()
            .map(|frame| frame.init_child(self.ctx, &builder))
            .transpose()?;
        if let Some(child) = child {
            args.push(child.into());
        }
        let outcome = builder
            .build_indirect_call(
                dispatch_type(self.ctx, &self.module.target, signature, *is_resumable)?,
                target,
                &args,
                "dyn.outcome",
            )
            .llvm_ctx("invoke prepared vtable slot")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| {
                CodegenError::FailClosed("prepared vtable entry has no outcome".into())
            })?;
        let status = if let Some(child) = child {
            suspend::await_child(
                self.ctx,
                &self.llvm,
                &builder,
                function,
                frame.as_ref().unwrap(),
                child,
                outcome.into_pointer_value(),
            )?
        } else {
            outcome.into_int_value()
        };
        if matches!(receiver, ArgumentTransfer::Move(_)) {
            let values = ValueEmitter {
                module: self.module,
                target_data: self.target_data,
                ctx: self.ctx,
                llvm: &self.llvm,
                builder: &builder,
                value: function,
                fault_sink: None,
                node_walk: None,
            };
            values.free_dyn_box(data, table, *access)?;
        }
        let finish = get_or_declare_external(
            &self.llvm,
            "hew_coro_state_finish",
            self.ctx
                .i32_type()
                .fn_type(&[pointer.into(), self.ctx.i32_type().into()], false),
        )?;
        builder
            .build_call(finish, &[state.into(), status.into()], "")
            .llvm_ctx("publish prepared dispatch outcome")?;
        if let Some(frame) = frame {
            builder
                .build_unconditional_branch(frame.finish)
                .llvm_ctx("finish prepared dispatch frame")?;
        } else {
            builder
                .build_return(Some(&pointer.const_null()))
                .llvm_ctx("finish prepared synchronous dispatch")?;
        }
        let descriptor_ty = super::callable::callable_descriptor_type(self.ctx, self.target_data);
        let descriptor = self.llvm.add_global(descriptor_ty, None, name);
        descriptor.set_linkage(Linkage::Internal);
        descriptor.set_constant(true);
        let invoke = function.as_global_value().as_pointer_value();
        descriptor.set_initializer(&runtime_abi::callable_descriptor::RECORD.constant(
            descriptor_ty,
            &[
                (
                    runtime_abi::callable_descriptor::ENVIRONMENT,
                    environment.into(),
                ),
                (
                    runtime_abi::callable_descriptor::INVOKE_BORROW,
                    invoke.into(),
                ),
                (runtime_abi::callable_descriptor::INVOKE_ONCE, invoke.into()),
                (
                    runtime_abi::callable_descriptor::INVOKE_BORROW_SYNC,
                    pointer.const_null().into(),
                ),
                (
                    runtime_abi::callable_descriptor::INVOKE_ONCE_SYNC,
                    pointer.const_null().into(),
                ),
                (
                    runtime_abi::callable_descriptor::SPECIALIZATIONS,
                    pointer.const_null().into(),
                ),
            ],
        ));
        Ok(())
    }

    pub(super) fn emit_vtables(&self) -> CodegenResult<()> {
        for table in &self.module.vtables {
            self.emit_vtable(table)?;
        }
        Ok(())
    }

    fn emit_vtable(&self, table: &PhysicalVtable) -> CodegenResult<()> {
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let drop = self.emit_vtable_drop(table)?;
        let descriptor_name = format!("__hew_vtable_{}_layout", table.id.0);
        self.emit_value_descriptor(&descriptor_name, &table.concrete)?;
        let concrete_layout = self.layout(&table.concrete_ty)?;
        let prefix_ty = vtable::RECORD.llvm_type(self.ctx, target);
        let prefix = vtable::RECORD.constant(
            prefix_ty,
            &[
                (vtable::DROP_IN_PLACE, drop.into()),
                (
                    vtable::SIZE_OF,
                    word.const_int(concrete_layout.size, false).into(),
                ),
                (
                    vtable::ALIGN_OF,
                    word.const_int(u64::from(concrete_layout.align), false)
                        .into(),
                ),
                (
                    vtable::VALUE_LAYOUT,
                    self.llvm
                        .get_global(&descriptor_name)
                        .unwrap()
                        .as_pointer_value()
                        .into(),
                ),
            ],
        );
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let mut methods = Vec::with_capacity(table.slots.len());
        for slot in &table.slots {
            // A slot no dispatch can name keeps its place in the table.
            methods.resize(slot.slot as usize, pointer.const_null());
            methods.push(self.emit_vtable_slot(table, slot)?);
        }
        let methods = pointer.const_array(&methods);
        let struct_ty = self
            .ctx
            .struct_type(&[prefix_ty.into(), methods.get_type().into()], false);
        let global = self
            .llvm
            .add_global(struct_ty, None, &vtable_symbol(table.id));
        global.set_linkage(Linkage::Internal);
        global.set_constant(true);
        global.set_initializer(&struct_ty.const_named_struct(&[prefix.into(), methods.into()]));
        Ok(())
    }

    /// Slot 0: run the boxed value's destructor without freeing its storage.
    fn emit_vtable_drop(&self, table: &PhysicalVtable) -> CodegenResult<PointerValue<'ctx>> {
        let Some(action) = table.concrete.destroy else {
            // A concrete type with no obligation still needs a callable slot:
            // an empty body keeps every table's shape identical.
            let name = "hew.val.drop.noop";
            if let Some(function) = self.llvm.get_function(name) {
                if function.get_linkage() != Linkage::Internal || function.count_basic_blocks() == 0
                {
                    return Err(CodegenError::FailClosed(format!(
                        "internal value callback `{name}` collides with a non-internal declaration"
                    )));
                }
                return Ok(function.as_global_value().as_pointer_value());
            }
            let function = self.llvm.add_function(
                name,
                self.ctx
                    .void_type()
                    .fn_type(&[self.ctx.ptr_type(AddressSpace::default()).into()], false),
                Some(Linkage::Internal),
            );
            let builder = self.ctx.create_builder();
            let entry = self.ctx.append_basic_block(function, "entry");
            builder.position_at_end(entry);
            builder
                .build_return(None)
                .llvm_ctx("finish empty trait-object drop")?;
            return Ok(function.as_global_value().as_pointer_value());
        };
        Ok(ensure_value_drop_callback(
            self.ctx,
            self.target_data,
            &self.llvm,
            self.module,
            self.layout(&table.concrete_ty)?,
            action,
        )?
        .as_global_value()
        .as_pointer_value())
    }

    #[allow(
        clippy::too_many_lines,
        reason = "one thunk adapts the receiver carrier and its success/fault handback ABI"
    )]
    fn emit_vtable_slot(
        &self,
        table: &PhysicalVtable,
        slot: &PhysicalVtableSlot,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let callee = callable(self.module, slot.callee)?;
        let entries = if callee.is_resumable {
            &self.ramps
        } else {
            &self.functions
        };
        let target = *entries.get(&slot.callee).ok_or_else(|| {
            CodegenError::FailClosed("trait-object slot has no emitted implementation".into())
        })?;
        let receiver = callee.params.first().ok_or_else(|| {
            CodegenError::FailClosed("trait-object slot implementation takes no receiver".into())
        })?;
        let function = self.llvm.add_function(
            &vtable_slot_symbol(table.id, slot.slot),
            dispatch_type(
                self.ctx,
                &self.module.target,
                &slot.signature,
                slot.is_resumable,
            )?,
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        let entry = self.ctx.append_basic_block(function, "entry");
        builder.position_at_end(entry);
        let state = slot
            .is_resumable
            .then(|| function.get_last_param().unwrap().into_pointer_value());
        let frame = if callee.is_resumable {
            Some(coro::begin(
                self.ctx,
                self.target_data,
                &self.llvm,
                &builder,
                function,
                state.ok_or_else(|| {
                    CodegenError::FailClosed(
                        "resumable vtable implementation lacks its completion ABI".into(),
                    )
                })?,
            )?)
        } else {
            None
        };
        let data = function
            .get_nth_param(0)
            .ok_or_else(|| CodegenError::FailClosed("trait-object slot lacks its receiver".into()))?
            .into_pointer_value();
        let receiver_layout = self.layout(&receiver.ty)?;
        let mut arguments: Vec<BasicMetadataValueEnum<'ctx>> = vec![match receiver.carrier {
            ParamCarrier::Indirect => data.into(),
            ParamCarrier::Direct => builder
                .build_load(
                    llvm_type(self.ctx, &receiver_layout.repr)?,
                    data,
                    "dyn.receiver",
                )
                .llvm_ctx("load erased receiver")?
                .into(),
        }];
        let handback = if callee.receiver_handback {
            let layout = self.callable_return_layout(callee)?.ok_or_else(|| {
                CodegenError::FailClosed("receiver handback lacks a dual result layout".into())
            })?;
            let PhysicalRepr::Struct(fields) = &layout.repr else {
                return Err(CodegenError::FailClosed(
                    "receiver handback result is not an aggregate".into(),
                ));
            };
            if fields.len() != 2 || fields[1] != *receiver_layout {
                return Err(CodegenError::FailClosed(
                    "receiver handback result differs from its receiver layout".into(),
                ));
            }
            let dual_ty = llvm_type(self.ctx, &layout.repr)?.into_struct_type();
            let dual = builder
                .build_alloca(dual_ty, "dyn.dual.result")
                .llvm_ctx("allocate erased receiver handback")?;
            Some((dual_ty, dual))
        } else {
            None
        };
        let fault_index = function.count_params() - 1 - u32::from(slot.is_resumable);
        let result_out = slot.signature.has_return_slot().then(|| {
            function
                .get_nth_param(fault_index - 1)
                .unwrap()
                .into_pointer_value()
        });
        let arguments_end = fault_index - u32::from(result_out.is_some());
        for index in 1..arguments_end {
            arguments.push(
                function
                    .get_nth_param(index)
                    .ok_or_else(|| {
                        CodegenError::FailClosed("trait-object slot lost a parameter".into())
                    })?
                    .into(),
            );
        }
        if let Some((_, dual)) = handback {
            arguments.push(dual.into());
        } else if let Some(result_out) = result_out {
            arguments.push(result_out.into());
        }
        arguments.push(function.get_nth_param(fault_index).unwrap().into());
        let status = if let Some(frame) = &frame {
            let child = frame.init_child(self.ctx, &builder)?;
            arguments.push(child.into());
            let child_frame = suspend::call_value(&builder, target, &arguments, "dyn.slot.frame")?
                .into_pointer_value();
            suspend::await_child(
                self.ctx,
                &self.llvm,
                &builder,
                function,
                frame,
                child,
                child_frame,
            )?
        } else {
            suspend::call_value(&builder, target, &arguments, "dyn.slot.status")?.into_int_value()
        };
        if let Some((dual_ty, dual)) = handback {
            let returned_receiver = builder
                .build_struct_gep(dual_ty, dual, 1, "dyn.returned.receiver")
                .llvm_ctx("address erased receiver handback")?;
            let value = builder
                .build_load(
                    llvm_type(self.ctx, &receiver_layout.repr)?,
                    returned_receiver,
                    "dyn.handback",
                )
                .llvm_ctx("load erased receiver handback")?;
            builder
                .build_store(data, value)
                .llvm_ctx("restore erased receiver on success or fault")?;
            if let (Some(layout), Some(result_out)) =
                (self.signature_return_layout(&slot.signature)?, result_out)
            {
                let success = self.ctx.append_basic_block(function, "success");
                let finish = self.ctx.append_basic_block(function, "finish");
                let ok = builder
                    .build_int_compare(
                        inkwell::IntPredicate::EQ,
                        status,
                        self.ctx.i32_type().const_zero(),
                        "dyn.slot.ok",
                    )
                    .llvm_ctx("test erased call status")?;
                builder
                    .build_conditional_branch(ok, success, finish)
                    .llvm_ctx("publish erased result only on success")?;
                builder.position_at_end(success);
                let result = builder
                    .build_struct_gep(dual_ty, dual, 0, "dyn.user.result")
                    .llvm_ctx("address erased user result")?;
                let value = builder
                    .build_load(llvm_type(self.ctx, &layout.repr)?, result, "dyn.result")
                    .llvm_ctx("load erased user result")?;
                builder
                    .build_store(result_out, value)
                    .llvm_ctx("publish erased user result")?;
                builder
                    .build_unconditional_branch(finish)
                    .llvm_ctx("finish erased receiver handback")?;
                builder.position_at_end(finish);
            }
        }
        if let Some(state) = state {
            let pointer = self.ctx.ptr_type(AddressSpace::default());
            let finish = get_or_declare_external(
                &self.llvm,
                "hew_coro_state_finish",
                self.ctx
                    .i32_type()
                    .fn_type(&[pointer.into(), self.ctx.i32_type().into()], false),
            )?;
            builder
                .build_call(finish, &[state.into(), status.into()], "")
                .llvm_ctx("publish vtable slot outcome")?;
            if let Some(frame) = frame {
                builder
                    .build_unconditional_branch(frame.finish)
                    .llvm_ctx("finish vtable slot frame")?;
            } else {
                builder
                    .build_return(Some(&pointer.const_null()))
                    .llvm_ctx("finish synchronous vtable slot")?;
            }
        } else {
            builder
                .build_return(Some(&status))
                .llvm_ctx("return vtable slot status")?;
        }
        Ok(function.as_global_value().as_pointer_value())
    }
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    /// Box the concrete value and pair it with its table's constant.
    pub(super) fn emit_dyn_make(
        &self,
        dest: StorageId,
        vtable: PhysicalVtableId,
        source: StorageId,
    ) -> CodegenResult<()> {
        let table = self
            .module
            .vtables
            .get(vtable.0 as usize)
            .filter(|table| table.id == vtable)
            .ok_or_else(|| {
                CodegenError::FailClosed("erasure names no realized dispatch table".into())
            })?;
        let target = self.target_data;
        let word = self.ctx.ptr_sized_int_type(target, None);
        let alloc = get_or_declare_external(
            self.llvm,
            if table.shared {
                "hew_dyn_shared_alloc"
            } else {
                hew_types::RuntimeCallFamily::DynBoxAlloc.c_symbol()
            },
            self.ctx
                .ptr_type(AddressSpace::default())
                .fn_type(&[word.into(), word.into()], false),
        )?;
        let concrete_layout = self.layout(&table.concrete_ty)?;
        let data = self
            .builder
            .build_call(
                alloc,
                &[
                    word.const_int(concrete_layout.size, false).into(),
                    word.const_int(u64::from(concrete_layout.align), false)
                        .into(),
                ],
                "dyn.box",
            )
            .llvm_ctx("allocate erased value storage")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| {
                CodegenError::FailClosed("dyn box allocation returned no pointer".into())
            })?
            .into_pointer_value();
        let value = self.load(source, "dyn.concrete")?;
        self.builder
            .build_store(data, value)
            .llvm_ctx("move the concrete value into its box")?;
        self.clear_owned(source)?;
        let vtable_global = self
            .llvm
            .get_global(&vtable_symbol(vtable))
            .ok_or_else(|| CodegenError::FailClosed("dispatch table was never emitted".into()))?
            .as_pointer_value();
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let prefix = vtable::RECORD.llvm_type(self.ctx, target);
        let layout_slot = self
            .builder
            .build_struct_gep(
                prefix,
                vtable_global,
                vtable::VALUE_LAYOUT,
                "dyn.layout.slot",
            )
            .llvm_ctx("address concrete descriptor")?;
        let layout = self
            .builder
            .build_load(pointer, layout_slot, "dyn.layout")
            .llvm_ctx("load concrete descriptor")?
            .into_pointer_value();
        super::callable::acquire_value_code(
            self.ctx,
            self.target_data,
            self.llvm,
            &self.builder,
            layout,
        )?;
        let fat = trait_object::RECORD.llvm_type(self.ctx, target);
        let object = self
            .builder
            .build_insert_value(fat.get_undef(), data, trait_object::DATA, "dyn.data")
            .llvm_ctx("place the erased data pointer")?;
        let object = self
            .builder
            .build_insert_value(object, vtable_global, trait_object::VTABLE, "dyn.vtable")
            .llvm_ctx("place the dispatch table pointer")?;
        self.builder
            .build_store(self.slots[dest.0 as usize], object)
            .llvm_ctx("store the trait object")?;
        Ok(())
    }

    /// Mutate the owning carrier, even when a loan names a local copy of
    /// its two words. The callee will hand the concrete value back to this box.
    pub(super) fn detach_dyn_receiver(
        &self,
        receiver: ArgumentTransfer,
    ) -> CodegenResult<IntValue<'ctx>> {
        let slot = self.borrowed_slot(argument_source(&receiver))?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let detach = get_or_declare_external(
            self.llvm,
            "hew_dyn_shared_detach",
            self.ctx.i32_type().fn_type(&[pointer.into()], false),
        )?;
        let emit = || {
            Ok(self
                .runtime_call_value(detach, &[slot.into()], "dyn.detach")?
                .into_int_value())
        };
        if self.authored_shared_clone() {
            self.value_emitter().emit_release_in_sink(emit)
        } else {
            emit()
        }
    }

    /// Initialize `dest` with a box of its own holding the payload's Clone,
    /// copied from the borrowed `source`. Returns the runtime status.
    pub(super) fn clone_dyn_payload(
        &self,
        source: StorageId,
        dest: StorageId,
    ) -> CodegenResult<IntValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let clone = get_or_declare_external(
            self.llvm,
            "hew_dyn_shared_clone",
            self.ctx
                .i32_type()
                .fn_type(&[pointer.into(), pointer.into()], false),
        )?;
        let args = [
            self.slots[source.0 as usize].into(),
            self.slots[dest.0 as usize].into(),
        ];
        let emit = || {
            Ok(self
                .runtime_call_value(clone, &args, "dyn.clone")?
                .into_int_value())
        };
        if self.authored_shared_clone() {
            self.value_emitter().emit_release_in_sink(emit)
        } else {
            emit()
        }
    }

    /// Whether copying some shared payload runs an authored Clone, whose
    /// rollback can release values and raise a fault.
    fn authored_shared_clone(&self) -> bool {
        let emitter = self.value_emitter();
        self.module.vtables.iter().any(|table| {
            table.shared
                && table
                    .concrete
                    .clone
                    .is_some_and(|action| emitter.calls_clone(action))
        })
    }

    fn prepare_dyn_receiver(
        &self,
        receiver: ArgumentTransfer,
        args: &[ArgumentTransfer],
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let status = self.detach_dyn_receiver(receiver)?;
        let ready = self.ctx.append_basic_block(self.value, "dyn.ready");
        let refused = self.ctx.append_basic_block(self.value, "dyn.refused");
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "dyn.unique",
            )
            .llvm_ctx("check erased receiver detachment")?;
        self.builder
            .build_conditional_branch(ok, ready, refused)
            .llvm_ctx("expose only a unique erased receiver")?;
        self.builder.position_at_end(refused);
        self.initialize_acquisition_fault()?;
        // The unwind edge expects consumed operands to have left the caller.
        // A refused detach never enters the implementation, so release here.
        for transfer in std::iter::once(&receiver).chain(args).rev() {
            if let ArgumentTransfer::Move(source) = transfer {
                let ty = &self.storage(*source)?.ty;
                if let Some(action) = self.module.managed_types[ty].recipe.destroy {
                    self.destroy_owned_operand(*source, action)?;
                }
            }
        }
        self.emit_edge(unwind)?;
        self.builder.position_at_end(ready);
        Ok(())
    }

    /// Load one slot from the receiver's table and call through it.
    #[expect(
        clippy::too_many_arguments,
        reason = "one dispatch boundary: receiver, slot, ABI and both continuations"
    )]
    pub(super) fn emit_dyn_call(
        &self,
        access: DynAccess,
        is_resumable: bool,
        receiver: ArgumentTransfer,
        word: u32,
        signature: &hew_mir::physical::PhysicalCallSignature,
        transfers: &[ArgumentTransfer],
        result: Option<StorageId>,
        normal: Option<&PhysicalEdge>,
        unwind: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        self.builder
            .build_store(
                self.active_fault,
                self.ctx.ptr_type(AddressSpace::default()).const_null(),
            )
            .llvm_ctx("clear active fault before dispatch")?;
        let source = argument_source(&receiver);
        let consumed = matches!(receiver, ArgumentTransfer::Move(_));
        let object = if access == DynAccess::Detach {
            let unwind = unwind.ok_or_else(|| {
                CodegenError::FailClosed("shared dispatch requires a fault edge".into())
            })?;
            self.prepare_dyn_receiver(receiver, transfers, unwind)?;
            self.value_emitter().load_value(
                self.borrowed_slot(source)?,
                self.slot_layout(source)?,
                "dyn.unique.receiver",
            )?
        } else {
            self.load(source, "dyn.receiver")?
        }
        .into_struct_value();
        let (data, table) = dyn_parts(&self.builder, object)?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let slots = pointer.array_type(word + 1);
        let entry = unsafe {
            self.builder
                .build_in_bounds_gep(
                    slots,
                    table,
                    &[
                        self.ctx.i32_type().const_zero(),
                        self.ctx.i32_type().const_int(u64::from(word), false),
                    ],
                    "dyn.slot",
                )
                .llvm_ctx("address the dispatch slot")?
        };
        let callee = self
            .builder
            .build_load(pointer, entry, "dyn.callee")
            .llvm_ctx("load the dispatch slot")?
            .into_pointer_value();
        let mut arguments: Vec<BasicMetadataValueEnum<'ctx>> = vec![data.into()];
        let mut moved = Vec::new();
        for (transfer, parameter) in transfers.iter().zip(&signature.params) {
            let (argument, value) = match transfer {
                ArgumentTransfer::Borrow(argument) | ArgumentTransfer::BorrowMut(argument) => {
                    (*argument, None)
                }
                ArgumentTransfer::Move(argument) => {
                    moved.push(*argument);
                    (*argument, None)
                }
                ArgumentTransfer::Clone { source, action } => {
                    (*source, Some(self.clone_value(*source, *action)?))
                }
            };
            match parameter.carrier {
                ParamCarrier::Direct => arguments.push(
                    value
                        .map_or_else(|| self.load(argument, "dyn.argument"), Ok)?
                        .into(),
                ),
                ParamCarrier::Indirect => {
                    if let Some(value) = value {
                        let temp = self.value_emitter().entry_scratch(
                            llvm_type(self.ctx, &self.layout(&parameter.ty)?.repr)?,
                            "dyn.clone.argument",
                        )?;
                        self.builder
                            .build_store(temp, value)
                            .llvm_ctx("store cloned indirect argument")?;
                        arguments.push(temp.into());
                    } else {
                        arguments.push(self.slots[argument.0 as usize].into());
                    }
                }
            }
        }
        if let Some(result) = result {
            arguments.push(self.slots[result.0 as usize].into());
        }
        arguments.push(self.active_fault.into());
        let child = if is_resumable {
            let frame = self.frame.as_ref().ok_or_else(|| {
                CodegenError::FailClosed(
                    "resumable dynamic dispatch requires a resumable caller".into(),
                )
            })?;
            let child = frame.init_child(self.ctx, &self.builder)?;
            arguments.push(child.into());
            Some((frame, child))
        } else {
            None
        };
        let outcome = self
            .builder
            .build_indirect_call(
                dispatch_type(self.ctx, &self.module.target, signature, is_resumable)?,
                callee,
                &arguments,
                "dyn.outcome",
            )
            .llvm_ctx("dispatch through the vtable slot")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| {
                CodegenError::FailClosed("dynamic dispatch returned no outcome".into())
            })?;
        let status = if let Some((frame, child)) = child {
            suspend::await_child(
                self.ctx,
                self.llvm,
                &self.builder,
                self.value,
                frame,
                child,
                outcome.into_pointer_value(),
            )?
        } else {
            outcome.into_int_value()
        };
        self.builder
            .build_store(self.active_status, status)
            .llvm_ctx("store active dispatch status")?;
        for argument in moved {
            self.clear_owned(argument)?;
        }
        if consumed {
            // The concrete value moved into the callee, so only the box is
            // left; releasing it here keeps both continuations clean.
            self.value_emitter().free_dyn_box(data, table, access)?;
            self.clear_owned(source)?;
        }
        self.emit_call_outcome(status, result, normal, unwind)
    }
}

impl<'ctx> ValueEmitter<'_, 'ctx> {
    pub(super) fn shared_dyn_op(
        &self,
        value: BasicValueEnum<'ctx>,
        symbol: &str,
    ) -> CodegenResult<()> {
        let (data, table) = dyn_parts(self.builder, value.into_struct_value())?;
        self.dyn_box_op(symbol, data, table)
    }

    /// Release an erased value: run its own destructor through slot 0, then
    /// free the box with the size and alignment the same table carries.
    pub(super) fn destroy_trait_object(&self, value: BasicValueEnum<'ctx>) -> CodegenResult<()> {
        let (data, table) = dyn_parts(self.builder, value.into_struct_value())?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let drop = self
            .builder
            .build_load(pointer, table, "dyn.drop.slot")
            .llvm_ctx("load the drop slot")?
            .into_pointer_value();
        self.builder
            .build_indirect_call(
                self.ctx.void_type().fn_type(&[pointer.into()], false),
                drop,
                &[data.into()],
                "",
            )
            .llvm_ctx("run the erased value's destructor")?;
        self.free_dyn_box(data, table, DynAccess::Direct)
    }

    /// Free one erased box using its table's `size_of`/`align_of` prefix.
    fn free_dyn_box(
        &self,
        data: PointerValue<'ctx>,
        table: PointerValue<'ctx>,
        access: DynAccess,
    ) -> CodegenResult<()> {
        let symbol = match access {
            DynAccess::Direct => "hew_dyn_box_release",
            DynAccess::Detach => "hew_dyn_shared_release",
        };
        self.dyn_box_op(symbol, data, table)
    }

    fn dyn_box_op(
        &self,
        symbol: &str,
        data: PointerValue<'ctx>,
        table: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let function = get_or_declare_external(
            self.llvm,
            symbol,
            self.ctx
                .void_type()
                .fn_type(&[pointer.into(), pointer.into()], false),
        )?;
        self.builder
            .build_call(function, &[data.into(), table.into()], "")
            .llvm_ctx("update erased box and defining code ownership")?;
        Ok(())
    }
}
