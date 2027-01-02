//! Type-recipe execution shared by function bodies and container callbacks.

use super::*;
#[cfg(feature = "llvm")]
use inkwell::values::BasicValue as _;

/// Where a copy goes when an authored `clone` refuses it. By then the fault is
/// in the release sink the caller armed, and every owner the copy had made is
/// released. `status` is always set.
#[derive(Clone, Copy)]
pub(super) struct CloneFailure<'ctx> {
    pub(super) status: PointerValue<'ctx>,
    pub(super) block: BasicBlock<'ctx>,
}

/// Whether copying some value of the program runs a `clone` its author wrote.
pub(super) fn has_authored_clone(module: &PhysicalModule) -> bool {
    module
        .managed_types
        .values()
        .any(|ty| matches!(ty.recipe.clone, Some(CloneAction::User(_))))
}

/// The bytes an indirect enum node has in front of it, for its owner count.
fn node_front(glue: &PhysicalVariantGlue, align: u32) -> u64 {
    if glue.shares_node {
        u64::from(align).max(hew_cabi::value::VARIANT_NODE_OWNERS as u64)
    } else {
        0
    }
}

/// What is left to free once the payload of an owned enum is taken.
#[derive(Clone, Copy)]
pub(super) enum NodeTake<'ctx> {
    Nothing,
    Node(PointerValue<'ctx>),
    /// The node, where the flag says that no other value shares it.
    Sole(IntValue<'ctx>, PointerValue<'ctx>),
}

impl<'a, 'ctx> ValueEmitter<'a, 'ctx> {
    /// A zero-sized value has no memory to read, including in an enum payload.
    /// Materialize it directly so sanitizers never probe an empty slot.
    pub(super) fn load_value(
        &self,
        slot: PointerValue<'ctx>,
        layout: &PhysicalLayout,
        name: &str,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let ty = llvm_type(self.ctx, &layout.repr)?;
        if layout.size == 0 {
            return Ok(ty.const_zero());
        }
        self.builder
            .build_load(ty, slot, name)
            .llvm_ctx("load physical value")
    }

    /// Store the physical bytes only; callers still publish initialization.
    pub(super) fn store_value(
        &self,
        slot: PointerValue<'ctx>,
        layout: &PhysicalLayout,
        value: BasicValueEnum<'ctx>,
    ) -> CodegenResult<()> {
        let expected = llvm_type(self.ctx, &layout.repr)?;
        if value.get_type() != expected {
            return Err(CodegenError::FailClosed(format!(
                "physical value expects {}, received {}",
                expected.print_to_string(),
                value.get_type().print_to_string()
            )));
        }
        if layout.size != 0 {
            self.builder
                .build_store(slot, value)
                .llvm_ctx("store physical value")?;
        }
        Ok(())
    }

    pub(super) fn invoke_value_callback(
        &self,
        frame: Option<&coro::Frame<'ctx>>,
        ty: &ResolvedTy,
        capability: ValueCapability,
        callback: FunctionValue<'ctx>,
        arguments: &[BasicMetadataValueEnum<'ctx>],
    ) -> CodegenResult<IntValue<'ctx>> {
        if self.module.value_capabilities[&(ty.clone(), capability)].is_resumable {
            let frame = frame.ok_or_else(|| {
                CodegenError::FailClosed("suspending value operation lacks a caller frame".into())
            })?;
            suspend::invoke_child(
                self.ctx,
                self.llvm,
                self.builder,
                self.value,
                frame,
                callback,
                arguments,
            )
        } else {
            Ok(self
                .builder
                .build_call(callback, arguments, "value.call.status")
                .llvm_ctx("invoke selected value callback")?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| {
                    CodegenError::FailClosed("selected value callback returned no status".into())
                })?
                .into_int_value())
        }
    }

    pub(super) fn entry_scratch(
        &self,
        ty: BasicTypeEnum<'ctx>,
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let prologue = self.value.get_first_basic_block().ok_or_else(|| {
            CodegenError::FailClosed("physical function has no allocation prologue".into())
        })?;
        let builder = self.ctx.create_builder();
        if let Some(terminator) = prologue.get_terminator() {
            builder.position_before(&terminator);
        } else {
            builder.position_at_end(prologue);
        }
        builder
            .build_alloca(ty, name)
            .llvm_ctx("allocate reusable physical scratch storage")
    }

    pub(super) fn write_variant_value(
        &self,
        destination: PointerValue<'ctx>,
        variant: u32,
        fields: &[BasicValueEnum<'ctx>],
        glue_id: PhysicalVariantId,
    ) -> CodegenResult<()> {
        let glue = self.variant_glue(glue_id)?;
        let layout = self.variant_layout(&glue.ty)?;
        let object = if layout.is_indirect {
            self.alloc_variant_node(glue)?
        } else {
            destination
        };
        let object_ty = llvm_type(self.ctx, &layout.object.repr)?.into_struct_type();
        let tag_ty = object_ty
            .get_field_type_at_index(0)
            .ok_or_else(|| CodegenError::FailClosed("variant object has no tag field".into()))?
            .into_int_type();
        let tag = tag_ty.const_int(u64::from(variant), false);
        let header = self
            .builder
            .build_insert_value(object_ty.const_zero(), tag, 0, "variant.make.tag")
            .llvm_ctx("write physical variant tag")?
            .into_struct_value();
        self.builder
            .build_store(object, header)
            .llvm_ctx("initialize physical variant storage")?;
        let case = glue.variants.get(variant as usize).ok_or_else(|| {
            CodegenError::FailClosed("variant construction tag is invalid".into())
        })?;
        let payload_layout = layout
            .variants
            .get(variant as usize)
            .ok_or_else(|| CodegenError::FailClosed("variant payload layout is absent".into()))?;
        if case.fields.len() != fields.len() {
            return Err(CodegenError::FailClosed(
                "variant construction field count changed after verification".into(),
            ));
        }
        if !fields.is_empty() {
            let payload_ty = llvm_type(self.ctx, &payload_layout.repr)?.into_struct_type();
            let mut payload = payload_ty.get_undef();
            for (index, field) in fields.iter().enumerate() {
                let value = *field;
                let index = u32::try_from(index).map_err(|_| {
                    CodegenError::FailClosed("variant field index exceeds u32".into())
                })?;
                payload = self
                    .builder
                    .build_insert_value(payload, value, index, "variant.make.payload")
                    .llvm_ctx("write physical variant payload field")?
                    .into_struct_value();
            }
            let payload_ptr = self.variant_payload_ptr(object, layout)?;
            self.store_value(payload_ptr, payload_layout, payload.into())?;
        }
        if layout.is_indirect {
            self.builder
                .build_store(destination, object)
                .llvm_ctx("store indirect variant node")?;
        }
        Ok(())
    }

    pub(super) fn variant_payload_ptr(
        &self,
        object: PointerValue<'ctx>,
        layout: &PhysicalVariantLayout,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let object_ty = llvm_type(self.ctx, &layout.object.repr)?.into_struct_type();
        self.builder
            .build_struct_gep(object_ty, object, 1, "variant.payload.ptr")
            .llvm_ctx("address physical variant payload")
    }

    /// The tag-and-payload object behind one enum value slot: the slot itself
    /// for a direct enum, the heap node an indirect enum slot points at.
    pub(super) fn variant_object_ptr(
        &self,
        slot: PointerValue<'ctx>,
        layout: &PhysicalVariantLayout,
    ) -> CodegenResult<PointerValue<'ctx>> {
        if !layout.is_indirect {
            return Ok(slot);
        }
        Ok(self
            .builder
            .build_load(
                self.ctx.ptr_type(AddressSpace::default()),
                slot,
                "variant.node",
            )
            .llvm_ctx("load indirect variant node")?
            .into_pointer_value())
    }

    pub(super) fn load_variant_tag(
        &self,
        object: PointerValue<'ctx>,
        layout: &PhysicalVariantLayout,
    ) -> CodegenResult<IntValue<'ctx>> {
        let object_ty = llvm_type(self.ctx, &layout.object.repr)?.into_struct_type();
        let tag_ty = object_ty
            .get_field_type_at_index(0)
            .ok_or_else(|| CodegenError::FailClosed("variant object has no tag field".into()))?;
        let tag_ptr = self
            .builder
            .build_struct_gep(object_ty, object, 0, "variant.tag.ptr")
            .llvm_ctx("address physical variant tag")?;
        Ok(self
            .builder
            .build_load(tag_ty, tag_ptr, "variant.tag")
            .llvm_ctx("read physical variant tag")?
            .into_int_value())
    }

    fn variant_node_size(
        &self,
        glue: &PhysicalVariantGlue,
    ) -> CodegenResult<[BasicMetadataValueEnum<'ctx>; 2]> {
        let object = &self.variant_layout(&glue.ty)?.object;
        let size_ty = self.ctx.i64_type();
        let front = node_front(glue, object.align);
        // A shared node aligns to its owner count, or to more.
        let align = u64::from(object.align).max(front);
        Ok([
            size_ty.const_int(front + object.size, false).into(),
            size_ty.const_int(align, false).into(),
        ])
    }

    /// The address `bytes` after `start`, or before it when negative.
    fn byte_offset(
        &self,
        start: PointerValue<'ctx>,
        bytes: i64,
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        // SAFETY: the callers move between a node and the start of its own
        // allocation.
        unsafe {
            self.builder.build_in_bounds_gep(
                self.ctx.i8_type(),
                start,
                &[self.ctx.i64_type().const_int(bytes as u64, true)],
                name,
            )
        }
        .llvm_ctx("address an indirect variant node")
    }

    /// The owner count in front of a shared node.
    fn node_owners(&self, node: PointerValue<'ctx>) -> CodegenResult<PointerValue<'ctx>> {
        self.byte_offset(
            node,
            -(hew_cabi::value::VARIANT_NODE_OWNERS as i64),
            "variant.node.owners",
        )
    }

    /// Allocate one indirect enum node. The enum value owns it until its
    /// destructure, switch or drop glue releases it.
    fn alloc_variant_node(&self, glue: &PhysicalVariantGlue) -> CodegenResult<PointerValue<'ctx>> {
        let size_ty = self.ctx.i64_type();
        let alloc = get_or_declare_external(
            self.llvm,
            "hew_alloc",
            self.ctx
                .ptr_type(AddressSpace::default())
                .fn_type(&[size_ty.into(), size_ty.into()], false),
        )?;
        let allocation = self
            .builder
            .build_call(alloc, &self.variant_node_size(glue)?, "variant.node.alloc")
            .llvm_ctx("allocate indirect variant node")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("node allocation returned void".into()))?
            .into_pointer_value();
        if !glue.shares_node {
            return Ok(allocation);
        }
        let front = node_front(glue, self.variant_layout(&glue.ty)?.object.align);
        let node = self.byte_offset(allocation, front as i64, "variant.node")?;
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        self.builder
            .build_store(self.node_owners(node)?, word.const_int(1, false))
            .llvm_ctx("count the first owner of a variant node")?;
        Ok(node)
    }

    /// Mark a node that is not filled yet. A walk stops at the first authored
    /// `clone` that fails, with any other node still in its queue. The tag names
    /// no case, so releasing the node frees its storage alone.
    fn mark_unfilled_node(
        &self,
        node: PointerValue<'ctx>,
        layout: &PhysicalVariantLayout,
    ) -> CodegenResult<()> {
        let object_ty = llvm_type(self.ctx, &layout.object.repr)?.into_struct_type();
        let slot = self
            .builder
            .build_struct_gep(object_ty, node, 0, "variant.unfilled.tag")
            .llvm_ctx("address the tag of an unfilled node")?;
        let tag = object_ty
            .get_field_type_at_index(0)
            .ok_or_else(|| CodegenError::FailClosed("variant object has no tag field".into()))?
            .into_int_type()
            .const_int(layout.variants.len() as u64, false);
        self.builder
            .build_store(slot, tag)
            .llvm_ctx("mark an unfilled node")?;
        Ok(())
    }

    /// The switch case of a node [`Self::mark_unfilled_node`] marked. Only an
    /// abandoned copy leaves one, so a module without an authored `clone` has
    /// no such case.
    pub(super) fn unfilled_case(
        &self,
        layout: &PhysicalVariantLayout,
        tag: IntValue<'ctx>,
        block: &str,
    ) -> Option<(IntValue<'ctx>, BasicBlock<'ctx>)> {
        (layout.is_indirect && self.has_authored_clone()).then(|| {
            (
                tag.get_type()
                    .const_int(layout.variants.len() as u64, false),
                self.ctx.append_basic_block(self.value, block),
            )
        })
    }

    /// Run `step` on one indirect enum node, or queue it on `walk` when that is
    /// not null. A null walk returns the status of the whole subtree.
    pub(super) fn walk_node(
        &self,
        step: FunctionValue<'ctx>,
        node: PointerValue<'ctx>,
        other: PointerValue<'ctx>,
        walk: PointerValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let run = get_or_declare_external(
            self.llvm,
            "hew_variant_walk",
            self.ctx.i32_type().fn_type(&[pointer.into(); 4], false),
        )?;
        Ok(self
            .builder
            .build_call(
                run,
                &[
                    walk.into(),
                    step.as_global_value().as_pointer_value().into(),
                    node.into(),
                    other.into(),
                ],
                "variant.walk.status",
            )
            .llvm_ctx("walk indirect variant node")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("variant walk returned no status".into()))?
            .into_int_value())
    }

    /// Free the storage of a node whose payload is gone. The caller is its
    /// only owner.
    pub(super) fn free_variant_node(
        &self,
        node: PointerValue<'ctx>,
        glue: &PhysicalVariantGlue,
    ) -> CodegenResult<()> {
        let size_ty = self.ctx.i64_type();
        let hew_mir::physical::ManagedStorageShape::Variant { payload_bytes, .. } =
            self.module.managed_types[&glue.ty].shape
        else {
            return Err(CodegenError::FailClosed(
                "indirect variant lacks canonical backing width".into(),
            ));
        };
        let refund = get_or_declare_external(
            self.llvm,
            "hew_budget_release_backing",
            self.ctx.void_type().fn_type(
                &[
                    self.ctx.ptr_type(AddressSpace::default()).into(),
                    size_ty.into(),
                ],
                false,
            ),
        )?;
        self.builder
            .build_call(
                refund,
                &[node.into(), size_ty.const_int(payload_bytes, false).into()],
                "",
            )
            .llvm_ctx("refund variant backing after its children finish")?;
        let dealloc = get_or_declare_external(
            self.llvm,
            "hew_dealloc",
            self.ctx.void_type().fn_type(
                &[
                    self.ctx.ptr_type(AddressSpace::default()).into(),
                    size_ty.into(),
                    size_ty.into(),
                ],
                false,
            ),
        )?;
        let [size, align] = self.variant_node_size(glue)?;
        let allocation = if glue.shares_node {
            let front = node_front(glue, self.variant_layout(&glue.ty)?.object.align);
            self.byte_offset(node, -(front as i64), "variant.node.allocation")?
        } else {
            node
        };
        self.builder
            .build_call(dealloc, &[allocation.into(), size, align], "")
            .llvm_ctx("release indirect variant node")?;
        Ok(())
    }

    /// Emit or reuse one internal glue function. A recursive indirect enum's
    /// recipe reaches its own glue through a call instead of unrolling.
    pub(super) fn glue_function(
        &self,
        name: &str,
        signature: FunctionType<'ctx>,
        body: impl FnOnce(&ValueEmitter<'_, 'ctx>, FunctionValue<'ctx>) -> CodegenResult<()>,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        if let Some(existing) = self.llvm.get_function(name) {
            return Ok(existing);
        }
        let function = self
            .llvm
            .add_function(name, signature, Some(Linkage::Internal));
        let builder = self.ctx.create_builder();
        let entry = self.ctx.append_basic_block(function, "entry");
        let body_block = self.ctx.append_basic_block(function, "body");
        builder.position_at_end(entry);
        builder
            .build_unconditional_branch(body_block)
            .llvm_ctx("enter variant glue")?;
        builder.position_at_end(body_block);
        let emitter = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: self.llvm,
            builder: &builder,
            value: function,
            fault_sink: None,
            node_walk: None,
        };
        body(&emitter, function)?;
        Ok(function)
    }

    pub(super) fn emit_invalid_variant_tag(&self) -> CodegenResult<()> {
        let trap = Intrinsic::find("llvm.trap")
            .ok_or_else(|| CodegenError::FailClosed("LLVM trap intrinsic is unavailable".into()))?
            .get_declaration(self.llvm, &[])
            .ok_or_else(|| CodegenError::FailClosed("LLVM trap declaration failed".into()))?;
        self.builder
            .build_call(trap, &[], "variant.invalid.trap")
            .llvm_ctx("emit invalid variant tag trap")?;
        self.builder
            .build_unreachable()
            .llvm_ctx("terminate invalid variant tag")?;
        Ok(())
    }

    /// Release a `#[resource]` record by calling the program's own `close`.
    ///
    /// `close` is an ordinary private callable, so it uses the private ABI:
    /// its arguments, then the caller's fault slot, returning a status.
    ///
    /// A release emitted into a frame is that frame's fault edge (D516): a
    /// failing `close` fills the frame's fault record - keeping the first
    /// fault as the primary and appending any later one as a secondary - and
    /// the release continues, so every remaining owner is still released
    /// before the frame's cleanup dispatch carries the outcome out.
    ///
    /// Release glue has no frame to report into, so it hands the fault to
    /// `hew_fault_trap`: the runtime reports the fault's own line and crashes
    /// the actor, or ends the run. A release already in progress finishes
    /// releasing what it owns first, so the raise returns here and the glue
    /// completes; `close` consumed the value either way.
    fn emit_authored_close(
        &self,
        value: BasicValueEnum<'ctx>,
        close: CallableId,
    ) -> CodegenResult<()> {
        let callee = callable(self.module, close)?;
        let function = self
            .llvm
            .get_function(&emitted_symbol(self.module, callee))
            .ok_or_else(|| {
                CodegenError::FailClosed("authored release has no emitted close body".into())
            })?;
        let parameter = callee.params.first().ok_or_else(|| {
            CodegenError::FailClosed("authored release close takes no receiver".into())
        })?;
        let receiver: BasicMetadataValueEnum<'ctx> = match parameter.carrier {
            ParamCarrier::Direct => value.into(),
            ParamCarrier::Indirect => {
                let slot = self.entry_scratch(
                    llvm_type(
                        self.ctx,
                        &target_layout(&self.module.target, &parameter.ty)?.repr,
                    )?,
                    "resource.close.receiver",
                )?;
                self.builder
                    .build_store(slot, value)
                    .llvm_ctx("stage record release receiver")?;
                slot.into()
            }
        };
        let fault = self.entry_scratch(
            self.ctx.ptr_type(AddressSpace::default()).into(),
            "resource.close.fault",
        )?;
        self.builder
            .build_store(
                fault,
                self.ctx.ptr_type(AddressSpace::default()).const_null(),
            )
            .llvm_ctx("clear record release fault slot")?;
        let status = self
            .builder
            .build_call(function, &[receiver, fault.into()], "resource.close.status")
            .llvm_ctx("call record release")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("record release returned no status".into()))?
            .into_int_value();
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "resource.close.ok",
            )
            .llvm_ctx("compare record release status")?;
        let released = self
            .ctx
            .append_basic_block(self.value, "resource.close.done");
        let failed = self
            .ctx
            .append_basic_block(self.value, "resource.close.failed");
        self.builder
            .build_conditional_branch(ok, released, failed)
            .llvm_ctx("branch on record release status")?;
        self.builder.position_at_end(failed);
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let raised = self
            .builder
            .build_load(pointer, fault, "resource.close.raised")
            .llvm_ctx("load failing record release fault")?;
        match self.fault_sink {
            Some((active_fault, active_status)) => {
                self.record_release_fault(active_fault, active_status, raised, status)?;
            }
            None => {
                let raise = get_or_declare_external(
                    self.llvm,
                    "hew_fault_trap",
                    self.ctx
                        .void_type()
                        .fn_type(&[self.ctx.i32_type().into(), pointer.into()], false),
                )?;
                self.builder
                    .build_call(
                        raise,
                        &[status.into(), raised.into()],
                        "resource.close.trap",
                    )
                    .llvm_ctx("raise failing record release fault")?;
            }
        }
        self.builder
            .build_unconditional_branch(released)
            .llvm_ctx("continue the frame's release after a failing close")?;
        self.builder.position_at_end(released);
        // D442: `close` consumes the record (`fn close(consume self)` is the
        // checker-enforced contract), so `close`'s own body already destroys
        // every member it does not move out. Also releasing the members here
        // double-frees them — this call site owns nothing further once the
        // callee returns successfully.
        Ok(())
    }

    /// Fold a failing release's fault into the frame's own fault record.
    ///
    /// The frame keeps the first fault it owns: a `close` that fails while the
    /// frame is already faulting joins that record as a secondary diagnostic,
    /// and a `close` that fails on an otherwise-normal exit installs its own
    /// fault as the frame's. `hew_fault_combine` is the one rule for both, so
    /// only the status has to choose, and it chooses the primary's.
    ///
    /// The rule is emitted once as `__hew_record_release_fault`; each release
    /// site calls it from its failure edge.
    pub(super) fn record_release_fault(
        &self,
        active_fault: PointerValue<'ctx>,
        active_status: PointerValue<'ctx>,
        raised: BasicValueEnum<'ctx>,
        status: IntValue<'ctx>,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let thunk = self.cold_helper(
            "__hew_record_release_fault",
            &[
                pointer.into(),
                pointer.into(),
                pointer.into(),
                self.ctx.i32_type().into(),
            ],
            |values| {
                values.fold_release_fault(
                    values.value.get_nth_param(0).unwrap().into_pointer_value(),
                    values.value.get_nth_param(1).unwrap().into_pointer_value(),
                    values.value.get_nth_param(2).unwrap(),
                    values.value.get_nth_param(3).unwrap().into_int_value(),
                )
            },
        )?;
        self.builder
            .build_call(
                thunk,
                &[
                    active_fault.into(),
                    active_status.into(),
                    raised.into(),
                    status.into(),
                ],
                "",
            )
            .llvm_ctx("record the release fault")?;
        Ok(())
    }

    /// A module-wide function for a sequence many cold paths repeat, defined
    /// by `body` at its first use.
    pub(super) fn cold_helper(
        &self,
        name: &str,
        parameters: &[inkwell::types::BasicMetadataTypeEnum<'ctx>],
        body: impl FnOnce(&ValueEmitter<'_, 'ctx>) -> CodegenResult<()>,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        if let Some(helper) = self.llvm.get_function(name) {
            return Ok(helper);
        }
        let helper = self.llvm.add_function(
            name,
            self.ctx.void_type().fn_type(parameters, false),
            Some(Linkage::Internal),
        );
        for attribute in ["noinline", "cold"] {
            helper.add_attribute(
                inkwell::attributes::AttributeLoc::Function,
                self.ctx.create_enum_attribute(
                    inkwell::attributes::Attribute::get_named_enum_kind_id(attribute),
                    0,
                ),
            );
        }
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(helper, "entry"));
        body(&ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: self.llvm,
            builder: &builder,
            value: helper,
            fault_sink: None,
            node_walk: None,
        })?;
        builder
            .build_return(None)
            .llvm_ctx("finish a cold helper")?;
        Ok(helper)
    }

    pub(super) fn fold_release_fault(
        &self,
        active_fault: PointerValue<'ctx>,
        active_status: PointerValue<'ctx>,
        raised: BasicValueEnum<'ctx>,
        status: IntValue<'ctx>,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let primary = self
            .builder
            .build_load(pointer, active_fault, "resource.close.primary")
            .llvm_ctx("load the frame's active fault")?
            .into_pointer_value();
        let primary_status = self
            .builder
            .build_load(
                self.ctx.i32_type(),
                active_status,
                "resource.close.primary.status",
            )
            .llvm_ctx("load the frame's active status")?;
        let present = self
            .builder
            .build_is_not_null(primary, "resource.close.primary.present")
            .llvm_ctx("test the frame's active fault")?;
        let no_new_fault = self
            .builder
            .build_is_null(raised.into_pointer_value(), "resource.close.raised.absent")
            .llvm_ctx("test whether release raised a fault")?;
        let keep_status = self
            .builder
            .build_or(present, no_new_fault, "resource.close.keep.status")
            .llvm_ctx("preserve an existing outcome when cleanup succeeds")?;
        let combined_status = self
            .builder
            .build_select(
                keep_status,
                primary_status,
                BasicValueEnum::from(status),
                "resource.close.combined.status",
            )
            .llvm_ctx("preserve the first fault's status")?;
        let combine = get_or_declare_external(
            self.llvm,
            "hew_fault_combine",
            pointer.fn_type(&[pointer.into(), pointer.into()], false),
        )?;
        let combined = self
            .builder
            .build_call(
                combine,
                &[primary.into(), raised.into()],
                "resource.close.combined",
            )
            .llvm_ctx("combine a failing release into the frame's fault")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("fault combine returned void".into()))?;
        self.builder
            .build_store(active_fault, combined)
            .llvm_ctx("install the frame's combined fault")?;
        self.builder
            .build_store(active_status, combined_status)
            .llvm_ctx("install the frame's combined status")?;
        Ok(())
    }

    /// Arm a release-fault sink around a release the runtime performs.
    ///
    /// A collection, shared handle, callable environment or erased vtable drop
    /// releases inside the runtime, which has no fault slot of its own to hand
    /// back. The sink is that slot: a failing `close` records against it, the
    /// release still finishes, and the fault comes back here to join the
    /// frame's own record.
    ///
    /// This adds no basic block. A release sits inside sequences whose later
    /// phi nodes name the block it was emitted into, so the bracket folds the
    /// no-fault case into the same combine rather than branching around it:
    /// `hew_fault_combine` already returns the primary for a null secondary,
    /// and the status slot starts at zero for a release that raised nothing.
    pub(super) fn emit_release_in_sink<T>(
        &self,
        emit: impl FnOnce() -> CodegenResult<T>,
    ) -> CodegenResult<T> {
        let Some((active_fault, active_status)) = self.fault_sink else {
            return emit();
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let slot = self.entry_scratch(self.ctx.i32_type().into(), "release.sink.status")?;
        self.builder
            .build_store(slot, self.ctx.i32_type().const_zero())
            .llvm_ctx("clear the release sink status")?;
        let begin = get_or_declare_external(
            self.llvm,
            "hew_release_fault_begin",
            self.ctx.void_type().fn_type(&[], false),
        )?;
        self.builder
            .build_call(begin, &[], "")
            .llvm_ctx("arm a release fault sink")?;
        let output = emit()?;
        let end = get_or_declare_external(
            self.llvm,
            "hew_release_fault_end",
            pointer.fn_type(&[pointer.into()], false),
        )?;
        let raised = self
            .builder
            .build_call(end, &[slot.into()], "release.sink.fault")
            .llvm_ctx("end a release fault sink")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("release sink returned void".into()))?;
        let status = self
            .builder
            .build_load(self.ctx.i32_type(), slot, "release.sink.status.value")
            .llvm_ctx("load the released fault's status")?
            .into_int_value();
        self.record_release_fault(active_fault, active_status, raised, status)?;
        Ok(output)
    }

    /// Release a callable through the runtime, which arms a fault sink only for
    /// captures that can raise. `raised` runs after a fault joined this frame's.
    pub(super) fn emit_callable_release(
        &self,
        slot: PointerValue<'ctx>,
        raised: impl FnOnce() -> CodegenResult<()>,
    ) -> CodegenResult<()> {
        let Some((active_fault, active_status)) = self.fault_sink else {
            let drop = external_drop(self.ctx, self.llvm, "hew_callable_drop")?;
            self.builder
                .build_call(drop, &[slot.into()], "")
                .llvm_ctx("release a callable")?;
            return Ok(());
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let status = self.entry_scratch(self.ctx.i32_type().into(), "callable.release.status")?;
        let release = get_or_declare_external(
            self.llvm,
            "hew_callable_release",
            pointer.fn_type(&[pointer.into(), pointer.into()], false),
        )?;
        let fault = self
            .builder
            .build_call(release, &[slot.into(), status.into()], "callable.fault")
            .llvm_ctx("release a callable")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("callable release returned void".into()))?;
        let failed = self
            .ctx
            .append_basic_block(self.value, "callable.release.failed");
        let done = self
            .ctx
            .append_basic_block(self.value, "callable.release.done");
        let clean = self
            .builder
            .build_is_null(fault.into_pointer_value(), "callable.release.clean")
            .llvm_ctx("test callable release")?;
        self.builder
            .build_conditional_branch(clean, done, failed)
            .llvm_ctx("select callable release outcome")?;
        self.builder.position_at_end(failed);
        let code = self
            .builder
            .build_load(self.ctx.i32_type(), status, "callable.release.code")
            .llvm_ctx("load callable release status")?
            .into_int_value();
        self.record_release_fault(active_fault, active_status, fault, code)?;
        raised()?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish failed callable release")?;
        self.builder.position_at_end(done);
        Ok(())
    }

    /// Both an explicit copy and a container or vtable callback use the
    /// ordinary private ABI. Only the result acquires an ownership obligation.
    fn emit_authored_clone(
        &self,
        value: BasicValueEnum<'ctx>,
        layout: &PhysicalLayout,
        id: CallableId,
        failure: CloneFailure<'ctx>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let callee = callable(self.module, id)?;
        let function = self
            .llvm
            .get_function(&emitted_symbol(self.module, callee))
            .ok_or_else(|| CodegenError::FailClosed("missing authored clone body".into()))?;
        let ty = llvm_type(self.ctx, &layout.repr)?;
        let receiver: BasicMetadataValueEnum<'ctx> = match callee.params[0].carrier {
            ParamCarrier::Direct => value.into(),
            ParamCarrier::Indirect => {
                let slot = self.entry_scratch(ty, "clone.receiver")?;
                self.store_value(slot, layout, value)?;
                slot.into()
            }
        };
        let result = self.entry_scratch(ty, "clone.result")?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let fault = self.entry_scratch(pointer.into(), "clone.fault")?;
        self.builder
            .build_store(fault, pointer.const_null())
            .llvm_ctx("clear clone fault")?;
        let descriptor = self.managed_layout(&callee.params[0].ty)?;
        self.store_value(result, layout, value)?;
        let begin = runtime_abi::declare(self.ctx, self.llvm, "hew_budget_clone_begin")?;
        self.builder
            .build_call(begin, &[descriptor.into(), result.into()], "")
            .llvm_ctx("open the account to an authored clone")?;
        let status = self
            .builder
            .build_call(
                function,
                &[receiver, result.into(), fault.into()],
                "clone.status",
            )
            .llvm_ctx("invoke authored clone")?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed("authored clone returned no status".into()))?;
        let success = self.ctx.append_basic_block(self.value, "clone.success");
        let refused = self.ctx.append_basic_block(self.value, "clone.refused");
        let status = status.into_int_value();
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "clone.ok",
            )
            .llvm_ctx("check clone status")?;
        self.builder
            .build_conditional_branch(ok, success, refused)
            .llvm_ctx("branch on clone status")?;
        let end = runtime_abi::declare(self.ctx, self.llvm, "hew_budget_clone_end")?;
        self.builder.position_at_end(refused);
        self.builder
            .build_call(end, &[descriptor.into(), pointer.const_null().into()], "")
            .llvm_ctx("return to the copy a clone refused")?;
        self.builder
            .build_store(failure.status, status)
            .llvm_ctx("transfer clone status")?;
        raise_glue_fault_record(
            self.ctx,
            self.llvm,
            self.builder,
            self.value,
            (fault, failure.status),
        )?;
        self.builder
            .build_unconditional_branch(failure.block)
            .llvm_ctx("abandon failed clone")?;
        self.builder.position_at_end(success);
        self.builder
            .build_call(end, &[descriptor.into(), result.into()], "")
            .llvm_ctx("make the cloned value part of this copy")?;
        self.load_value(result, layout, "clone.value")
    }

    fn managed_layout(&self, ty: &ResolvedTy) -> CodegenResult<PointerValue<'ctx>> {
        managed::ensure_value_layout(self.ctx, self.target_data, self.llvm, self.module, ty)
    }

    /// Release the copy of one part in `slot`, whose whole will not be finished.
    pub(super) fn abandon_copy(
        &self,
        slot: PointerValue<'ctx>,
        ty: &ResolvedTy,
    ) -> CodegenResult<()> {
        let abandon = runtime_abi::declare(self.ctx, self.llvm, "hew_budget_abandon_copy")?;
        self.builder
            .build_call(abandon, &[self.managed_layout(ty)?.into(), slot.into()], "")
            .llvm_ctx("release an abandoned copy")?;
        Ok(())
    }

    /// Continue on zero. Any other status leaves through `failure`, after
    /// `abandon` released what the caller still holds.
    pub(super) fn check_clone_status(
        &self,
        status: IntValue<'ctx>,
        failure: CloneFailure<'ctx>,
        abandon: impl FnOnce() -> CodegenResult<()>,
    ) -> CodegenResult<()> {
        let accepted = self.ctx.append_basic_block(self.value, "clone.accepted");
        let refused = self.ctx.append_basic_block(self.value, "clone.refused");
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "clone.ok",
            )
            .llvm_ctx("check clone status")?;
        self.builder
            .build_conditional_branch(ok, accepted, refused)
            .llvm_ctx("branch on clone status")?;
        self.builder.position_at_end(refused);
        abandon()?;
        self.builder
            .build_store(failure.status, status)
            .llvm_ctx("transfer clone status")?;
        self.builder
            .build_unconditional_branch(failure.block)
            .llvm_ctx("abandon failed clone")?;
        self.builder.position_at_end(accepted);
        Ok(())
    }

    /// Give glue that returns a status its failure exit.
    pub(super) fn glue_clone_failure(&self) -> CodegenResult<CloneFailure<'ctx>> {
        let resume = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::FailClosed("clone glue has no insertion block".into()))?;
        let status = self
            .builder
            .build_alloca(self.ctx.i32_type(), "clone.failure.status")
            .llvm_ctx("allocate clone status")?;
        let block = self.ctx.append_basic_block(self.value, "clone.failed");
        self.builder.position_at_end(block);
        let code = self
            .builder
            .build_load(self.ctx.i32_type(), status, "clone.code")
            .llvm_ctx("load clone status")?;
        self.builder
            .build_return(Some(&code))
            .llvm_ctx("return failed clone status")?;
        self.builder.position_at_end(resume);
        Ok(CloneFailure { status, block })
    }

    /// Copy a value whose recipe can fail. A nonzero status leaves `output`
    /// without an owner and the fault, if any, in this emitter's sink.
    pub(super) fn copy_checked(
        &self,
        state: PointerValue<'ctx>,
        ty: &ResolvedTy,
        source: PointerValue<'ctx>,
        output: PointerValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let descriptor = self.managed_layout(ty)?;
        let copy = runtime_abi::declare(self.ctx, self.llvm, "hew_value_copy")?;
        self.emit_release_in_sink(|| {
            Ok(suspend::call_value(
                self.builder,
                copy,
                &[
                    state.into(),
                    descriptor.into(),
                    source.into(),
                    output.into(),
                ],
                "value.copy.status",
            )?
            .into_int_value())
        })
    }

    /// Copy a value whose recipe only shares or duplicates runtime owners.
    pub(super) fn clone_loaded_value(
        &self,
        value: BasicValueEnum<'ctx>,
        layout: &PhysicalLayout,
        action: CloneAction,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.clone_with_failure(value, layout, action, None)
    }

    /// Whether copying a value runs an authored `clone`, which can fail. A
    /// collection, shared handle or erased box shares its backing instead.
    pub(super) fn calls_clone(&self, action: CloneAction) -> bool {
        self.reaches_clone(action, &mut HashSet::default())
    }

    fn reaches_clone(&self, action: CloneAction, seen: &mut HashSet<PhysicalVariantId>) -> bool {
        match action {
            CloneAction::User(_) => true,
            // A callable type does not name what its environment captured.
            CloneAction::Callable => self.has_authored_clone(),
            CloneAction::Aggregate(id) => self.module.aggregate_glue[id.0 as usize]
                .fields
                .iter()
                .filter_map(|field| field.clone)
                .any(|action| self.reaches_clone(action, seen)),
            CloneAction::Variant(id) => {
                seen.insert(id)
                    && self.module.variant_glue[id.0 as usize]
                        .variants
                        .iter()
                        .flat_map(|case| &case.fields)
                        .filter_map(|field| field.clone)
                        .any(|action| self.reaches_clone(action, seen))
            }
            _ => false,
        }
    }

    fn has_authored_clone(&self) -> bool {
        has_authored_clone(self.module)
    }

    /// The failure path of a field copy: release the `copied` fields that
    /// precede it, newest first, then leave through `failure`.
    fn failure_after(
        &self,
        copies: inkwell::values::StructValue<'ctx>,
        copied: &[PhysicalValueRecipe],
        next: CloneAction,
        failure: Option<CloneFailure<'ctx>>,
    ) -> CodegenResult<Option<CloneFailure<'ctx>>> {
        let Some(exit) = failure.filter(|_| !copied.is_empty() && self.calls_clone(next)) else {
            return Ok(failure);
        };
        let resume = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::FailClosed("field copy has no insertion block".into()))?;
        let block = self.ctx.append_basic_block(self.value, "clone.rollback");
        self.builder.position_at_end(block);
        for (index, field) in copied.iter().enumerate().rev() {
            if field.destroy.is_none() {
                continue;
            }
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("copied field index exceeds u32".into()))?;
            let owner = self
                .builder
                .build_extract_value(copies, index, "clone.rollback.field")
                .llvm_ctx("take a copied field")?;
            let layout = target_layout(&self.module.target, &field.ty)?;
            let slot = self.entry_scratch(owner.get_type(), "clone.rollback.slot")?;
            self.store_value(slot, layout, owner)?;
            self.abandon_copy(slot, &field.ty)?;
        }
        self.builder
            .build_unconditional_branch(exit.block)
            .llvm_ctx("finish clone rollback")?;
        self.builder.position_at_end(resume);
        Ok(Some(CloneFailure { block, ..exit }))
    }

    pub(super) fn clone_with_failure(
        &self,
        value: BasicValueEnum<'ctx>,
        layout: &PhysicalLayout,
        action: CloneAction,
        failure: Option<CloneFailure<'ctx>>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        match action {
            CloneAction::User(id) => self.emit_authored_clone(
                value,
                layout,
                id,
                failure.ok_or_else(|| {
                    CodegenError::FailClosed("authored clone lacks its failure path".into())
                })?,
            ),
            CloneAction::Encoding => {
                let function = external_unary_ptr(
                    self.ctx,
                    self.llvm,
                    hew_mir::physical::EncodingOp::Clone.c_symbol(),
                )?;
                self.builder
                    .build_call(
                        function,
                        &[value.into_pointer_value().into()],
                        "encoding.clone",
                    )
                    .llvm_ctx("clone encoding value")?
                    .try_as_basic_value()
                    .basic()
                    .ok_or_else(|| CodegenError::FailClosed("encoding clone returned void".into()))
            }
            CloneAction::TraitObjectDetach => Err(CodegenError::FailClosed(
                "a trait object's explicit clone is a checked materialization".into(),
            )),
            CloneAction::TraitObjectRetain => {
                self.shared_dyn_op(value, "hew_dyn_shared_retain")?;
                Ok(value)
            }
            CloneAction::Callable => self.clone_callable_value(value, layout, failure),
            CloneAction::Bitwise => Ok(value),
            CloneAction::ActorRetain => {
                let token = value.into_int_value();
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_actor_handle_retain",
                    token.get_type().fn_type(&[token.get_type().into()], false),
                )?;
                self.builder
                    .build_call(function, &[token.into()], "actor.retain")
                    .llvm_ctx("share actor descriptor")?
                    .try_as_basic_value()
                    .basic()
                    .ok_or_else(|| CodegenError::FailClosed("actor retain returned void".into()))
            }
            CloneAction::ChildrenRetain => {
                let view = value.into_struct_value();
                let token = self
                    .builder
                    .build_extract_value(view, 0, "children.supervisor")
                    .llvm_ctx("read the children set's supervisor")?;
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_actor_handle_retain",
                    token.get_type().fn_type(&[token.get_type().into()], false),
                )?;
                let shared = self
                    .builder
                    .build_call(function, &[token.into()], "children.retain")
                    .llvm_ctx("share the children set's supervisor")?
                    .try_as_basic_value()
                    .basic()
                    .ok_or_else(|| CodegenError::FailClosed("actor retain returned void".into()))?;
                Ok(self
                    .builder
                    .build_insert_value(view, shared, 0, "children.clone")
                    .llvm_ctx("copy the pool view")?
                    .into_struct_value()
                    .into())
            }
            CloneAction::StringRetain => {
                let pointer = value.into_pointer_value();
                let function = external_unary_ptr(self.ctx, self.llvm, "hew_string_clone")?;
                self.builder
                    .build_call(function, &[pointer.into()], "string.retain")
                    .llvm_ctx("retain physical string")?
                    .try_as_basic_value()
                    .basic()
                    .ok_or_else(|| CodegenError::FailClosed("string retain returned void".into()))
            }
            CloneAction::RcRetain | CloneAction::WeakRetain => {
                let symbol = if action == CloneAction::RcRetain {
                    RuntimeCallFamily::RcClone.row().symbol
                } else {
                    RuntimeCallFamily::WeakCloneRc.row().symbol
                };
                let function = external_unary_ptr(self.ctx, self.llvm, symbol)?;
                self.builder
                    .build_call(
                        function,
                        &[value.into_pointer_value().into()],
                        "shared.retain",
                    )
                    .llvm_ctx("retain a shared allocation")?
                    .try_as_basic_value()
                    .basic()
                    .ok_or_else(|| CodegenError::FailClosed("shared retain returned void".into()))
            }
            CloneAction::BytesRetain => {
                let aggregate = value.into_struct_value();
                let pointer = self
                    .builder
                    .build_extract_value(aggregate, runtime_abi::bytes_triple::PTR, "bytes.ptr")
                    .llvm_ctx("extract physical bytes pointer")?
                    .into_pointer_value();
                let ptr = self.ctx.ptr_type(AddressSpace::default());
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_bytes_clone_ref",
                    self.ctx.void_type().fn_type(&[ptr.into()], false),
                )?;
                self.builder
                    .build_call(function, &[pointer.into()], "bytes.retain")
                    .llvm_ctx("retain physical bytes")?;
                Ok(aggregate.into())
            }
            CloneAction::Aggregate(id) => {
                let glue = self.aggregate_glue(id)?;
                let source = value.into_struct_value();
                let BasicTypeEnum::StructType(aggregate_ty) = llvm_type(self.ctx, &layout.repr)?
                else {
                    return Err(CodegenError::FailClosed(
                        "physical aggregate clone has a non-struct layout".into(),
                    ));
                };
                let mut clone = aggregate_ty.get_undef();
                for (index, field) in glue.fields.iter().enumerate() {
                    let index = u32::try_from(index).map_err(|_| {
                        CodegenError::FailClosed(
                            "physical aggregate field index exceeds u32".into(),
                        )
                    })?;
                    let value = self
                        .builder
                        .build_extract_value(source, index, "aggregate.clone.field")
                        .llvm_ctx("extract physical aggregate clone field")?;
                    let action = field.clone.ok_or_else(|| {
                        CodegenError::FailClosed(format!(
                            "physical aggregate glue {} field {index} has no clone action",
                            id.0
                        ))
                    })?;
                    let layout = self.module.target.layout(&field.ty).ok_or_else(|| {
                        CodegenError::FailClosed(format!(
                            "physical aggregate glue {} field {index} has no target layout",
                            id.0
                        ))
                    })?;
                    let field_failure =
                        self.failure_after(clone, &glue.fields[..index as usize], action, failure)?;
                    let value = self.clone_with_failure(value, layout, action, field_failure)?;
                    clone = match self
                        .builder
                        .build_insert_value(clone, value, index, "aggregate.clone")
                        .llvm_ctx("insert physical aggregate clone field")?
                    {
                        inkwell::values::AggregateValueEnum::StructValue(value) => value,
                        inkwell::values::AggregateValueEnum::ArrayValue(_) => {
                            return Err(CodegenError::FailClosed(
                                "physical aggregate clone produced an LLVM array".into(),
                            ));
                        }
                    };
                }
                Ok(clone.into())
            }
            CloneAction::Variant(id) => self.clone_variant_value(value, id, failure),
            CloneAction::Array(_)
            | CloneAction::Vector(_)
            | CloneAction::Map(_)
            | CloneAction::Set(_) => {
                let symbol = match action {
                    CloneAction::Array(id) => {
                        self.vector_glue(id)?;
                        "hew_array_clone"
                    }
                    CloneAction::Vector(id) => {
                        self.vector_glue(id)?;
                        "hew_vec_clone_owned"
                    }
                    CloneAction::Map(id) => {
                        self.module
                            .map_glue
                            .get(id.0 as usize)
                            .filter(|glue| glue.id == id)
                            .ok_or_else(|| {
                                CodegenError::FailClosed("unknown physical map glue".into())
                            })?;
                        "hew_hashmap_clone_layout"
                    }
                    CloneAction::Set(id) => {
                        self.module
                            .set_glue
                            .get(id.0 as usize)
                            .filter(|glue| glue.id == id)
                            .ok_or_else(|| {
                                CodegenError::FailClosed("unknown physical set glue".into())
                            })?;
                        "hew_hashset_clone_layout"
                    }
                    _ => unreachable!("matched collection clone"),
                };
                let function = external_unary_ptr(self.ctx, self.llvm, symbol)?;
                self.builder
                    .build_call(function, &[value.into()], "collection.clone")
                    .llvm_ctx("clone descriptor-backed collection")?
                    .try_as_basic_value()
                    .basic()
                    .ok_or_else(|| {
                        CodegenError::FailClosed("collection clone returned void".into())
                    })
            }
        }
    }

    pub(super) fn destroy_loaded_value(
        &self,
        value: BasicValueEnum<'ctx>,
        layout: &PhysicalLayout,
        action: DestroyAction,
    ) -> CodegenResult<()> {
        match action {
            DestroyAction::Resource(id) => {
                let resource = self.module.resources.get(id.0 as usize).ok_or_else(|| {
                    CodegenError::FailClosed("resource drop lacks its verified contract".into())
                })?;
                if let hew_mir::physical::ResourceRelease::RecordClose { close, .. }
                | hew_mir::physical::ResourceRelease::OpaqueClose { close, .. } =
                    &resource.release
                {
                    return self.emit_authored_close(value, *close);
                }
                let symbol = resource
                    .release
                    .release_symbol()
                    .map_err(CodegenError::FailClosed)?;
                let result = resource.release.release_result();
                let parameters = [value.get_type().into()];
                let signature = if result == ResolvedTy::Unit {
                    self.ctx.void_type().fn_type(&parameters, false)
                } else {
                    let result_layout = self.module.target.layout(&result).ok_or_else(|| {
                        CodegenError::FailClosed(
                            "resource release result lacks its ABI layout".into(),
                        )
                    })?;
                    llvm_type(self.ctx, &result_layout.repr)?.fn_type(&parameters, false)
                };
                let function = get_or_declare_external(self.llvm, symbol, signature)?;
                self.builder
                    .build_call(function, &[value.into()], "")
                    .llvm_ctx("release resource owner")?;
                Ok(())
            }
            DestroyAction::SharedTraitObject => {
                self.emit_release_in_sink(|| self.shared_dyn_op(value, "hew_dyn_shared_drop"))
            }
            DestroyAction::TraitObject => self.destroy_trait_object(value),
            DestroyAction::EndHandle => Ok(()),
            DestroyAction::ActorRelease => {
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_actor_handle_release",
                    self.ctx
                        .void_type()
                        .fn_type(&[value.get_type().into()], false),
                )?;
                self.builder
                    .build_call(function, &[value.into()], "")
                    .llvm_ctx("release actor descriptor")?;
                Ok(())
            }
            DestroyAction::StartKeysRelease => {
                let release = get_or_declare_external(
                    self.llvm,
                    "hew_supervisor_member_free",
                    self.ctx
                        .void_type()
                        .fn_type(&[value.get_type().into()], false),
                )?;
                self.builder
                    .build_call(release, &[value.into()], "")
                    .llvm_ctx("release sealed member keys")?;
                Ok(())
            }
            DestroyAction::ChildrenRelease => {
                let token = self
                    .builder
                    .build_extract_value(value.into_struct_value(), 0, "children.supervisor")
                    .llvm_ctx("read the children set's supervisor")?;
                let function = get_or_declare_external(
                    self.llvm,
                    "hew_actor_handle_release",
                    self.ctx
                        .void_type()
                        .fn_type(&[token.get_type().into()], false),
                )?;
                self.builder
                    .build_call(function, &[token.into()], "")
                    .llvm_ctx("release the children set's supervisor")?;
                Ok(())
            }
            DestroyAction::Callable => {
                let slot =
                    self.entry_scratch(llvm_type(self.ctx, &layout.repr)?, "callable.drop.slot")?;
                self.builder
                    .build_store(slot, value)
                    .llvm_ctx("stage callable destruction")?;
                self.emit_callable_release(slot, || Ok(()))
            }

            // Releasing a strong handle may run the payload's own release,
            // which the runtime already holds as this allocation's destructor.
            DestroyAction::RcRelease(_) | DestroyAction::WeakRelease => {
                let symbol = if matches!(action, DestroyAction::WeakRelease) {
                    RuntimeCallFamily::WeakDropRc.row().symbol
                } else if self.module.releases.runs_user_code(action) {
                    "hew_rc_drop_managed"
                } else {
                    "hew_rc_drop_walk"
                };
                let function = external_drop(self.ctx, self.llvm, symbol)?;
                self.emit_release_in_sink(|| {
                    self.builder
                        .build_call(function, &[value.into_pointer_value().into()], "")
                        .llvm_ctx("release a shared allocation")?;
                    Ok(())
                })
            }
            DestroyAction::Encoding
            | DestroyAction::StringRelease
            | DestroyAction::BytesRelease => {
                let pointer = match action {
                    DestroyAction::Encoding | DestroyAction::StringRelease => {
                        value.into_pointer_value()
                    }
                    DestroyAction::BytesRelease => self
                        .builder
                        .build_extract_value(
                            value.into_struct_value(),
                            runtime_abi::bytes_triple::PTR,
                            "bytes.drop.ptr",
                        )
                        .llvm_ctx("extract bytes release pointer")?
                        .into_pointer_value(),
                    DestroyAction::Resource(_)
                    | DestroyAction::Callable
                    | DestroyAction::SharedTraitObject
                    | DestroyAction::TraitObject
                    | DestroyAction::RcRelease(_)
                    | DestroyAction::WeakRelease
                    | DestroyAction::EndHandle
                    | DestroyAction::ActorRelease
                    | DestroyAction::StartKeysRelease
                    | DestroyAction::ChildrenRelease
                    | DestroyAction::Aggregate(_) => {
                        unreachable!("matched primitive release")
                    }
                    DestroyAction::Variant(_) => unreachable!("matched primitive release"),
                    DestroyAction::Array(_)
                    | DestroyAction::Vector(_)
                    | DestroyAction::Map(_)
                    | DestroyAction::Set(_) => {
                        unreachable!("matched primitive release")
                    }
                };
                let symbol = match action {
                    DestroyAction::Encoding => "hew_data_free_managed",
                    DestroyAction::StringRelease => "hew_string_drop_managed",
                    DestroyAction::BytesRelease => "hew_bytes_drop_managed",
                    DestroyAction::Resource(_)
                    | DestroyAction::Callable
                    | DestroyAction::SharedTraitObject
                    | DestroyAction::TraitObject
                    | DestroyAction::RcRelease(_)
                    | DestroyAction::WeakRelease
                    | DestroyAction::EndHandle
                    | DestroyAction::ActorRelease
                    | DestroyAction::StartKeysRelease
                    | DestroyAction::ChildrenRelease
                    | DestroyAction::Aggregate(_) => {
                        unreachable!("matched primitive release")
                    }
                    DestroyAction::Variant(_) => unreachable!("matched primitive release"),
                    DestroyAction::Array(_)
                    | DestroyAction::Vector(_)
                    | DestroyAction::Map(_)
                    | DestroyAction::Set(_) => {
                        unreachable!("matched primitive release")
                    }
                };
                let function = external_drop(self.ctx, self.llvm, symbol)?;
                self.builder
                    .build_call(function, &[pointer.into()], "physical.drop")
                    .llvm_ctx("release physical owner")?;
                Ok(())
            }
            DestroyAction::Aggregate(id) => {
                let glue = self.aggregate_glue(id)?;
                let value = value.into_struct_value();
                let PhysicalRepr::Struct(layout_fields) = &layout.repr else {
                    return Err(CodegenError::FailClosed(
                        "physical aggregate destroy has a non-struct layout".into(),
                    ));
                };
                for (index, _, action) in hew_mir::physical::release_fields(&glue.fields) {
                    let index = u32::try_from(index).map_err(|_| {
                        CodegenError::FailClosed(
                            "physical aggregate field index exceeds u32".into(),
                        )
                    })?;
                    let field_value = self
                        .builder
                        .build_extract_value(value, index, "aggregate.destroy.field")
                        .llvm_ctx("extract physical aggregate destroy field")?;
                    self.destroy_loaded_value(field_value, &layout_fields[index as usize], action)?;
                }
                Ok(())
            }
            DestroyAction::Variant(id) => self.destroy_variant_value(value, layout, id),
            DestroyAction::Array(_)
            | DestroyAction::Vector(_)
            | DestroyAction::Map(_)
            | DestroyAction::Set(_) => {
                // Physical MIR decides whether this release runs any
                // user-visible action. When it does not, the `_walk` entry
                // joins a release already in progress instead of nesting one
                // native frame per level; anything that can reach a resource
                // drains synchronously so its `close` keeps today's order.
                let walk = !self.module.releases.runs_user_code(action);
                let symbol = match action {
                    DestroyAction::Array(id) => {
                        self.vector_glue(id)?;
                        match hew_mir::physical::SEQUENCE_RELEASE_ORDER {
                            hew_mir::physical::SequenceReleaseOrder::Forward if walk => {
                                "hew_array_free_walk"
                            }
                            hew_mir::physical::SequenceReleaseOrder::Forward => "hew_array_free",
                        }
                    }
                    DestroyAction::Vector(id) => {
                        self.vector_glue(id)?;
                        match hew_mir::physical::SEQUENCE_RELEASE_ORDER {
                            hew_mir::physical::SequenceReleaseOrder::Forward if walk => {
                                "hew_vec_free_owned_walk"
                            }
                            hew_mir::physical::SequenceReleaseOrder::Forward => {
                                "hew_vec_free_owned"
                            }
                        }
                    }
                    DestroyAction::Map(id) => {
                        self.module
                            .map_glue
                            .get(id.0 as usize)
                            .filter(|glue| glue.id == id)
                            .ok_or_else(|| {
                                CodegenError::FailClosed("unknown physical map glue".into())
                            })?;
                        if walk {
                            "hew_hashmap_free_layout_walk"
                        } else {
                            "hew_hashmap_free_layout"
                        }
                    }
                    DestroyAction::Set(id) => {
                        self.module
                            .set_glue
                            .get(id.0 as usize)
                            .filter(|glue| glue.id == id)
                            .ok_or_else(|| {
                                CodegenError::FailClosed("unknown physical set glue".into())
                            })?;
                        if walk {
                            "hew_hashset_free_layout_walk"
                        } else {
                            "hew_hashset_free_layout"
                        }
                    }
                    _ => unreachable!("matched collection destroy"),
                };
                let function = external_drop(self.ctx, self.llvm, symbol)?;
                let emit = || {
                    self.builder
                        .build_call(function, &[value.into()], "collection.drop")
                        .llvm_ctx("destroy descriptor-backed collection")?;
                    Ok(())
                };
                if self.module.releases.raises_fault(action) {
                    self.emit_release_in_sink(emit)
                } else {
                    emit()
                }
            }
        }
    }

    fn clone_variant_value(
        &self,
        value: BasicValueEnum<'ctx>,
        id: PhysicalVariantId,
        failure: Option<CloneFailure<'ctx>>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let glue = self.variant_glue(id)?;
        let variant_layout = self.variant_layout(&glue.ty)?;
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        if glue.shares_node {
            let retain = external_unary_ptr(self.ctx, self.llvm, "hew_variant_retain")?;
            return self
                .builder
                .build_call(retain, &[value.into()], "variant.retain")
                .llvm_ctx("share an indirect variant node")?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::FailClosed("variant retain returned void".into()));
        }
        let fallible = self.calls_clone(CloneAction::Variant(id));
        let failure = failure.filter(|_| fallible);
        if fallible && failure.is_none() {
            return Err(CodegenError::FailClosed(
                "variant copy lacks its failure path".into(),
            ));
        }
        let copy_glue = |name: String| {
            self.glue_function(
                &name,
                self.ctx.i32_type().fn_type(&[pointer.into(); 3], false),
                |emitter, function| {
                    let [source, destination, walk] = [0, 1, 2]
                        .map(|at| function.get_nth_param(at).unwrap().into_pointer_value());
                    let emitter = ValueEmitter {
                        node_walk: Some(walk),
                        ..*emitter
                    };
                    let failure = fallible.then(|| emitter.glue_clone_failure()).transpose()?;
                    emitter.clone_variant_object(
                        source,
                        destination,
                        glue,
                        variant_layout,
                        failure,
                    )?;
                    emitter
                        .builder
                        .build_return(Some(&emitter.ctx.i32_type().const_zero()))
                        .llvm_ctx("finish variant copy")?;
                    Ok(())
                },
            )
        };
        let walk = self.node_walk.unwrap_or_else(|| pointer.const_null());
        if variant_layout.is_indirect {
            // The step fills a node whose storage already exists, so a parent
            // can hold its child before the child's own fields are copied and
            // a value of any depth copies in constant native stack.
            let fill = copy_glue(format!("__hew_variant_fill_{}", id.0))?;
            let destination = self.alloc_variant_node(glue)?;
            if self.has_authored_clone() {
                self.mark_unfilled_node(destination, variant_layout)?;
            }
            let status = self.walk_node(fill, value.into_pointer_value(), destination, walk)?;
            if let Some(failure) = failure {
                self.check_clone_status(status, failure, || {
                    let root = self.entry_scratch(pointer.into(), "clone.unfinished.node")?;
                    self.builder
                        .build_store(root, destination)
                        .llvm_ctx("address the unfinished nodes")?;
                    self.abandon_copy(root, &glue.ty)
                })?;
            }
            return Ok(destination.into());
        }
        let object_ty = llvm_type(self.ctx, &variant_layout.object.repr)?.into_struct_type();
        let source = self.entry_scratch(object_ty.into(), "variant.clone.source")?;
        let destination = self.entry_scratch(object_ty.into(), "variant.clone.destination")?;
        self.builder
            .build_store(source, value)
            .llvm_ctx("store physical variant clone source")?;
        let clone = copy_glue(format!("__hew_variant_copy_{}", id.0))?;
        clone.add_attribute(
            inkwell::attributes::AttributeLoc::Function,
            self.ctx.create_enum_attribute(
                inkwell::attributes::Attribute::get_named_enum_kind_id("noinline"),
                0,
            ),
        );
        let status = suspend::call_value(
            self.builder,
            clone,
            &[source.into(), destination.into(), walk.into()],
            "variant.clone.status",
        )?
        .into_int_value();
        if let Some(failure) = failure {
            self.check_clone_status(status, failure, || Ok(()))?;
        }
        self.builder
            .build_load(object_ty, destination, "variant.clone.result")
            .llvm_ctx("load cloned physical variant")
    }

    /// The object an owned indirect enum hands its payload from. A node with
    /// no other owner hands over its own payload, and [`Self::end_take`] frees
    /// it afterwards. A node that other values share keeps its payload: the
    /// object is a copy on the stack, and this value's reference is gone.
    pub(super) fn begin_take(
        &self,
        node: PointerValue<'ctx>,
        glue: &PhysicalVariantGlue,
    ) -> CodegenResult<(PointerValue<'ctx>, NodeTake<'ctx>)> {
        if !glue.is_indirect {
            return Ok((node, NodeTake::Nothing));
        }
        if !glue.shares_node {
            return Ok((node, NodeTake::Node(node)));
        }
        let layout = self.variant_layout(&glue.ty)?;
        let word = self.ctx.ptr_sized_int_type(self.target_data, None);
        let owners = self
            .builder
            .build_load(word, self.node_owners(node)?, "variant.owners")
            .llvm_ctx("load variant owner count")?;
        owners
            .as_instruction_value()
            .ok_or_else(|| {
                CodegenError::FailClosed("variant owner count is not read by a load".into())
            })?
            .set_atomic_ordering(inkwell::AtomicOrdering::Acquire)
            .map_err(|_| {
                CodegenError::FailClosed("variant owner count refuses its ordering".into())
            })?;
        let sole = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                owners.into_int_value(),
                word.const_int(1, false),
                "variant.sole",
            )
            .llvm_ctx("test for the only owner of a variant node")?;
        let object_ty = llvm_type(self.ctx, &layout.object.repr)?;
        let copy = self.entry_scratch(object_ty, "variant.shared.copy")?;
        let shared = self
            .ctx
            .append_basic_block(self.value, "variant.take.shared");
        let taken = self.ctx.append_basic_block(self.value, "variant.take");
        let before = self
            .builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::FailClosed("a variant is taken outside a block".into()))?;
        self.builder
            .build_conditional_branch(sole, taken, shared)
            .llvm_ctx("branch on a shared variant node")?;
        self.builder.position_at_end(shared);
        self.builder
            .build_call(
                self.copy_out_glue(glue, layout)?,
                &[node.into(), copy.into()],
                "",
            )
            .llvm_ctx("copy a shared variant payload")?;
        self.builder
            .build_unconditional_branch(taken)
            .llvm_ctx("finish copying a shared variant payload")?;
        self.builder.position_at_end(taken);
        let object = self
            .builder
            .build_phi(
                self.ctx.ptr_type(AddressSpace::default()),
                "variant.take.object",
            )
            .llvm_ctx("select the taken variant object")?;
        object.add_incoming(&[(&node, before), (&copy, shared)]);
        Ok((
            object.as_basic_value().into_pointer_value(),
            NodeTake::Sole(sole, node),
        ))
    }

    /// Free the node whose payload [`Self::begin_take`] handed over.
    pub(super) fn end_take(
        &self,
        take: NodeTake<'ctx>,
        glue: &PhysicalVariantGlue,
    ) -> CodegenResult<()> {
        match take {
            NodeTake::Nothing => Ok(()),
            NodeTake::Node(node) => self.free_variant_node(node, glue),
            NodeTake::Sole(sole, node) => {
                let free = self.ctx.append_basic_block(self.value, "variant.take.free");
                let done = self.ctx.append_basic_block(self.value, "variant.take.done");
                self.builder
                    .build_conditional_branch(sole, free, done)
                    .llvm_ctx("branch on a node to free")?;
                self.builder.position_at_end(free);
                self.free_variant_node(node, glue)?;
                self.builder
                    .build_unconditional_branch(done)
                    .llvm_ctx("finish freeing a variant node")?;
                self.builder.position_at_end(done);
                Ok(())
            }
        }
    }

    /// Glue that copies the object of a shared node and gives up the caller's
    /// reference. The copy comes first, so it stays valid if the other owners
    /// are gone by the time the reference is given up.
    fn copy_out_glue(
        &self,
        glue: &PhysicalVariantGlue,
        layout: &PhysicalVariantLayout,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let function = self.glue_function(
            &format!("__hew_variant_copy_out_{}", glue.id.0),
            self.ctx.void_type().fn_type(&[pointer.into(); 2], false),
            |emitter, function| {
                let [node, copy] =
                    [0, 1].map(|at| function.get_nth_param(at).unwrap().into_pointer_value());
                emitter.clone_variant_object(node, copy, glue, layout, None)?;
                let retain = get_or_declare_external(
                    emitter.llvm,
                    "hew_variant_retain_payload",
                    emitter.ctx.void_type().fn_type(&[pointer.into(); 2], false),
                )?;
                emitter
                    .builder
                    .build_call(
                        retain,
                        &[
                            node.into(),
                            managed::managed_descriptor_for(
                                emitter.module,
                                emitter.llvm,
                                &glue.ty,
                            )?
                            .into(),
                        ],
                        "",
                    )
                    .llvm_ctx("charge a copied variant payload")?;
                let value = emitter.module.target.layout(&glue.ty).ok_or_else(|| {
                    CodegenError::FailClosed("shared variant has no target layout".into())
                })?;
                emitter.destroy_variant_value(node.into(), value, glue.id)?;
                emitter
                    .builder
                    .build_return(None)
                    .llvm_ctx("finish copying a shared variant")?;
                Ok(())
            },
        )?;
        function.add_attribute(
            inkwell::attributes::AttributeLoc::Function,
            self.ctx.create_enum_attribute(
                inkwell::attributes::Attribute::get_named_enum_kind_id("noinline"),
                0,
            ),
        );
        Ok(function)
    }

    /// Copy the active case of `source` into the uninitialized `destination`
    /// object; both are tag-and-payload objects of one variant layout. A field
    /// that refuses its copy leaves `destination` unwritten.
    fn clone_variant_object(
        &self,
        source: PointerValue<'ctx>,
        destination: PointerValue<'ctx>,
        glue: &PhysicalVariantGlue,
        variant_layout: &PhysicalVariantLayout,
        failure: Option<CloneFailure<'ctx>>,
    ) -> CodegenResult<()> {
        let id = glue.id;
        let object_ty = llvm_type(self.ctx, &variant_layout.object.repr)?.into_struct_type();
        let tag = self.load_variant_tag(source, variant_layout)?;
        let invalid = self
            .ctx
            .append_basic_block(self.value, "variant.clone.invalid");
        let complete = self
            .ctx
            .append_basic_block(self.value, "variant.clone.complete");
        let cases = glue
            .variants
            .iter()
            .enumerate()
            .map(|(index, _)| {
                (
                    tag.get_type().const_int(index as u64, false),
                    self.ctx
                        .append_basic_block(self.value, &format!("variant.clone.case.{index}")),
                )
            })
            .collect::<Vec<_>>();
        self.builder
            .build_switch(tag, invalid, &cases)
            .llvm_ctx("dispatch physical variant clone")?;
        for (index, (_, case_block)) in cases.iter().enumerate() {
            self.builder.position_at_end(*case_block);
            let tag_value = tag.get_type().const_int(index as u64, false);
            let object = self
                .builder
                .build_insert_value(object_ty.const_zero(), tag_value, 0, "variant.clone.object")
                .llvm_ctx("write cloned physical variant tag")?
                .into_struct_value();
            let write_object = || {
                self.builder
                    .build_store(destination, object)
                    .llvm_ctx("initialize cloned physical variant")
            };
            let recipe = &glue.variants[index];
            if recipe.fields.is_empty() {
                write_object()?;
            } else {
                let payload_layout = &variant_layout.variants[index];
                let payload_ty = llvm_type(self.ctx, &payload_layout.repr)?.into_struct_type();
                let source_ptr = self.variant_payload_ptr(source, variant_layout)?;
                let source_payload = self
                    .load_value(source_ptr, payload_layout, "variant.clone.payload")?
                    .into_struct_value();
                let mut destination_payload = payload_ty.get_undef();
                for (field_index, field) in recipe.fields.iter().enumerate() {
                    let field_index = u32::try_from(field_index).map_err(|_| {
                        CodegenError::FailClosed("variant clone field index exceeds u32".into())
                    })?;
                    let field_value = self
                        .builder
                        .build_extract_value(source_payload, field_index, "variant.clone.field")
                        .llvm_ctx("extract physical variant clone field")?;
                    let action = field.clone.ok_or_else(|| {
                        CodegenError::FailClosed(format!(
                            "physical variant glue {} case {index} field {field_index} has no clone action",
                            id.0
                        ))
                    })?;
                    let field_layout = self.module.target.layout(&field.ty).ok_or_else(|| {
                        CodegenError::FailClosed("variant clone field has no target layout".into())
                    })?;
                    let field_failure = self.failure_after(
                        destination_payload,
                        &recipe.fields[..field_index as usize],
                        action,
                        failure,
                    )?;
                    let cloned =
                        self.clone_with_failure(field_value, field_layout, action, field_failure)?;
                    destination_payload = self
                        .builder
                        .build_insert_value(
                            destination_payload,
                            cloned,
                            field_index,
                            "variant.clone.payload.result",
                        )
                        .llvm_ctx("insert physical variant clone field")?
                        .into_struct_value();
                }
                write_object()?;
                let destination_ptr = self.variant_payload_ptr(destination, variant_layout)?;
                self.store_value(destination_ptr, payload_layout, destination_payload.into())?;
            }
            self.builder
                .build_unconditional_branch(complete)
                .llvm_ctx("finish physical variant clone case")?;
        }
        self.builder.position_at_end(invalid);
        self.emit_invalid_variant_tag()?;
        self.builder.position_at_end(complete);
        Ok(())
    }

    fn destroy_variant_value(
        &self,
        value: BasicValueEnum<'ctx>,
        _layout: &PhysicalLayout,
        id: PhysicalVariantId,
    ) -> CodegenResult<()> {
        let glue = self.variant_glue(id)?;
        let variant_layout = self.variant_layout(&glue.ty)?;
        // Checked acquisitions add many cleanup edges to the same owning
        // variants. Keep their synchronous, non-user-code recipes shared
        // instead of duplicating every case into each coroutine fault edge.
        let shared = !self
            .module
            .releases
            .runs_user_code(DestroyAction::Variant(id));
        // An indirect node of ordinary data is released on the thread's
        // release walk, and its glue queues each child node there in turn, so
        // a value of any depth releases in constant native stack. The order is
        // unobservable because no `close` runs below it.
        let walk = variant_layout.is_indirect && shared;
        if variant_layout.is_indirect || shared {
            let pointer = self.ctx.ptr_type(AddressSpace::default());
            let drop = self.glue_function(
                &format!("__hew_variant_drop_{}", id.0),
                self.ctx.void_type().fn_type(&[pointer.into()], false),
                |emitter, function| {
                    let node = function
                        .get_nth_param(0)
                        .ok_or_else(|| {
                            CodegenError::FailClosed("variant drop lacks its node".into())
                        })?
                        .into_pointer_value();
                    emitter.destroy_variant_object(
                        node,
                        glue,
                        variant_layout,
                        walk.then_some(node),
                    )?;
                    if variant_layout.is_indirect && !walk {
                        emitter.free_variant_node(node, glue)?;
                    }
                    emitter
                        .builder
                        .build_return(None)
                        .llvm_ctx("finish indirect variant drop")?;
                    Ok(())
                },
            )?;
            if shared {
                drop.add_attribute(
                    inkwell::attributes::AttributeLoc::Function,
                    self.ctx.create_enum_attribute(
                        inkwell::attributes::Attribute::get_named_enum_kind_id("noinline"),
                        0,
                    ),
                );
            }
            if glue.shares_node {
                let release = get_or_declare_external(
                    self.llvm,
                    "hew_variant_release_shared",
                    self.ctx.void_type().fn_type(&[pointer.into(); 4], false),
                )?;
                self.builder
                    .build_call(
                        release,
                        &[
                            value.into(),
                            drop.as_global_value().as_pointer_value().into(),
                            code_owner_slot(self.ctx, self.llvm).into(),
                            managed::managed_descriptor_for(self.module, self.llvm, &glue.ty)?
                                .into(),
                        ],
                        "",
                    )
                    .llvm_ctx("give up a reference to a variant node")?;
                return Ok(());
            }
            if walk {
                let free_walk = get_or_declare_external(
                    self.llvm,
                    "hew_variant_free_walk",
                    self.ctx
                        .void_type()
                        .fn_type(&[pointer.into(), pointer.into(), pointer.into()], false),
                )?;
                self.builder
                    .build_call(
                        free_walk,
                        &[
                            value.into(),
                            drop.as_global_value().as_pointer_value().into(),
                            code_owner_slot(self.ctx, self.llvm).into(),
                        ],
                        "",
                    )
                    .llvm_ctx("release indirect variant on the release walk")?;
                return Ok(());
            }
            let source = if variant_layout.is_indirect {
                value.into_pointer_value()
            } else {
                let slot = self.entry_scratch(
                    llvm_type(self.ctx, &variant_layout.object.repr)?,
                    "variant.destroy.source",
                )?;
                self.builder
                    .build_store(slot, value)
                    .llvm_ctx("stage shared variant destruction")?;
                slot
            };
            self.builder
                .build_call(drop, &[source.into()], "")
                .llvm_ctx("destroy variant through its shared recipe")?;
            return Ok(());
        }
        let object_ty = llvm_type(self.ctx, &variant_layout.object.repr)?.into_struct_type();
        let source = self.entry_scratch(object_ty.into(), "variant.destroy.source")?;
        self.builder
            .build_store(source, value)
            .llvm_ctx("store physical variant destroy source")?;
        self.destroy_variant_object(source, glue, variant_layout, None)
    }

    /// Release the owned fields of the active case in `source`, a
    /// tag-and-payload object. The object's own storage stays the caller's,
    /// unless `node` names it: that indirect node is freed once its payload is
    /// read and before its fields are released, so a walk queueing the
    /// children never holds the parents.
    fn destroy_variant_object(
        &self,
        source: PointerValue<'ctx>,
        glue: &PhysicalVariantGlue,
        variant_layout: &PhysicalVariantLayout,
        node: Option<PointerValue<'ctx>>,
    ) -> CodegenResult<()> {
        let tag = self.load_variant_tag(source, variant_layout)?;
        let invalid = self
            .ctx
            .append_basic_block(self.value, "variant.destroy.invalid");
        let complete = self
            .ctx
            .append_basic_block(self.value, "variant.destroy.complete");
        let mut cases = glue
            .variants
            .iter()
            .enumerate()
            .map(|(index, _)| {
                (
                    tag.get_type().const_int(index as u64, false),
                    self.ctx
                        .append_basic_block(self.value, &format!("variant.destroy.case.{index}")),
                )
            })
            .collect::<Vec<_>>();
        let unfilled = self.unfilled_case(variant_layout, tag, "variant.destroy.unfilled");
        cases.extend(unfilled);
        self.builder
            .build_switch(tag, invalid, &cases)
            .llvm_ctx("dispatch physical variant destroy")?;
        if let Some((_, unfilled)) = unfilled {
            self.builder.position_at_end(unfilled);
            if let Some(node) = node {
                self.free_variant_node(node, glue)?;
            }
            self.builder
                .build_unconditional_branch(complete)
                .llvm_ctx("finish releasing an unfilled node")?;
        }
        for (index, (_, case_block)) in cases.iter().take(glue.variants.len()).enumerate() {
            self.builder.position_at_end(*case_block);
            let recipe = &glue.variants[index];
            if recipe.fields.is_empty() {
                if let Some(node) = node {
                    self.free_variant_node(node, glue)?;
                }
            } else {
                let payload_layout = &variant_layout.variants[index];
                let source_ptr = self.variant_payload_ptr(source, variant_layout)?;
                let payload = self
                    .load_value(source_ptr, payload_layout, "variant.destroy.payload")?
                    .into_struct_value();
                if let Some(node) = node {
                    self.free_variant_node(node, glue)?;
                }
                for (field_index, field, action) in
                    hew_mir::physical::release_fields(&recipe.fields)
                {
                    let field_index = u32::try_from(field_index).map_err(|_| {
                        CodegenError::FailClosed("variant destroy field index exceeds u32".into())
                    })?;
                    let field_value = self
                        .builder
                        .build_extract_value(payload, field_index, "variant.destroy.field")
                        .llvm_ctx("extract physical variant destroy field")?;
                    let field_layout = self.module.target.layout(&field.ty).ok_or_else(|| {
                        CodegenError::FailClosed(
                            "variant destroy field has no target layout".into(),
                        )
                    })?;
                    self.destroy_loaded_value(field_value, field_layout, action)?;
                }
            }
            self.builder
                .build_unconditional_branch(complete)
                .llvm_ctx("finish physical variant destroy case")?;
        }
        self.builder.position_at_end(invalid);
        self.emit_invalid_variant_tag()?;
        self.builder.position_at_end(complete);
        Ok(())
    }

    pub(super) fn aggregate_glue(
        &self,
        id: PhysicalAggregateId,
    ) -> CodegenResult<&'a PhysicalAggregateGlue> {
        self.module
            .aggregate_glue
            .get(id.0 as usize)
            .filter(|glue| glue.id == id)
            .ok_or_else(|| {
                CodegenError::FailClosed(format!("unknown physical aggregate glue {}", id.0))
            })
    }

    pub(super) fn vector_glue(
        &self,
        id: PhysicalVectorId,
    ) -> CodegenResult<&'a PhysicalVectorGlue> {
        self.module
            .vector_glue
            .get(id.0 as usize)
            .filter(|glue| glue.id == id)
            .ok_or_else(|| {
                CodegenError::FailClosed(format!("unknown physical vector glue {}", id.0))
            })
    }

    pub(super) fn variant_glue(
        &self,
        id: PhysicalVariantId,
    ) -> CodegenResult<&'a PhysicalVariantGlue> {
        self.module
            .variant_glue
            .get(id.0 as usize)
            .filter(|glue| glue.id == id)
            .ok_or_else(|| {
                CodegenError::FailClosed(format!("unknown physical variant glue {}", id.0))
            })
    }

    pub(super) fn variant_layout(
        &self,
        ty: &ResolvedTy,
    ) -> CodegenResult<&'a PhysicalVariantLayout> {
        self.module.target.variant_layout(ty).ok_or_else(|| {
            CodegenError::FailClosed(format!(
                "physical variant `{}` has no target layout",
                ty.user_facing()
            ))
        })
    }
}

pub(super) fn vector_descriptor_symbol(id: PhysicalVectorId) -> String {
    format!("__hew_vector_element_layout_{}", id.0)
}

pub(super) fn map_key_descriptor_symbol(id: PhysicalMapId) -> String {
    format!("__hew_map_key_{}", id.0)
}

pub(super) fn map_value_descriptor_symbol(id: PhysicalMapId) -> String {
    format!("__hew_map_value_{}", id.0)
}

pub(super) fn set_key_descriptor_symbol(id: PhysicalSetId) -> String {
    format!("__hew_set_key_{}", id.0)
}

pub(super) fn value_descriptor_type<'ctx>(
    ctx: &'ctx Context,
    target: &TargetData,
) -> inkwell::types::StructType<'ctx> {
    runtime_abi::value_layout::RECORD.llvm_type(ctx, target)
}
