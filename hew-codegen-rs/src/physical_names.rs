//! Synchronous publication and typed completion of a lookup.

use super::*;

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    /// Interceptor specializations of one actor share its local identity.
    /// The exact monomorphized type selects a module slot. This index is
    /// process-local and never enters a remote contract.
    pub(super) fn publication_actor(
        &self,
        ty: &ResolvedTy,
    ) -> CodegenResult<&hew_mir::physical::SemActor> {
        self.module
            .actors
            .iter()
            .find(|actor| actor.handle_ty == *ty)
            .ok_or_else(|| CodegenError::FailClosed("publication requires a checked actor".into()))
    }

    /// Emit the concrete slot, followed, when demanded, by the implemented
    /// interface slot and the provider message ID for each interface method.
    /// A provider may reorder methods and interleave private handlers.
    fn publication_slots(
        &self,
        actor: &hew_mir::physical::SemActor,
    ) -> CodegenResult<(PointerValue<'ctx>, u64)> {
        let int = self.ctx.i32_type();
        let slot = |value| int.const_int(u64::from(value), false);
        let mut slots = vec![slot(actor.id.0)];
        if let Some(interface) = actor.service_interface.as_ref().and_then(|instance| {
            self.module.actors.iter().find(|candidate| {
                candidate.handle_ty.actor_handle_instance().as_ref() == Some(instance)
            })
        }) {
            slots.push(slot(interface.id.0));
            for method in &interface.handlers {
                let handler = actor
                    .handlers
                    .iter()
                    .find(|handler| {
                        handler.wire_declaration == method.wire_declaration
                            && handler.params == method.params
                            && handler.return_ty == method.return_ty
                            && handler.declared_failure == method.declared_failure
                    })
                    .ok_or_else(|| {
                        CodegenError::FailClosed("missing checked interface implementation".into())
                    })?;
                slots.push(slot(handler.message_id));
            }
        }
        let name = format!("__hew_local_actor_{}", actor.id.0);
        let global = self.llvm.get_global(&name).unwrap_or_else(|| {
            let value = int.const_array(&slots);
            let global = self.llvm.add_global(value.get_type(), None, &name);
            global.set_initializer(&value);
            global.set_constant(true);
            global.set_linkage(inkwell::module::Linkage::Private);
            global
        });
        Ok((global.as_pointer_value(), slots.len() as u64))
    }

    /// Write `Ok(payload)` for a zero `status`, or the error variant its
    /// failure row selects (the last row for any other status).
    fn write_status_result(
        &self,
        status: IntValue<'ctx>,
        payload: BasicValueEnum<'ctx>,
        failures: &[(u64, u32)],
        destination: StorageId,
        (result_glue, error_glue): (PhysicalVariantId, PhysicalVariantId),
        name: &str,
    ) -> CodegenResult<()> {
        let destination = self.slots[destination.0 as usize];
        let success = self
            .ctx
            .append_basic_block(self.value, &format!("{name}.ok"));
        let complete = self
            .ctx
            .append_basic_block(self.value, &format!("{name}.complete"));
        let mut cases = Vec::new();
        for (status_value, variant) in failures {
            let block = self
                .ctx
                .append_basic_block(self.value, &format!("{name}.err{variant}"));
            cases.push((
                status.get_type().const_int(*status_value, false),
                block,
                *variant,
            ));
        }
        let fallback = cases
            .last()
            .map(|(_, block, _)| *block)
            .ok_or_else(|| CodegenError::FailClosed(format!("{name} has no failure variants")))?;
        let mut switch_cases = vec![(status.get_type().const_zero(), success)];
        switch_cases.extend(cases.iter().map(|(value, block, _)| (*value, *block)));
        self.builder
            .build_switch(status, fallback, &switch_cases)
            .llvm_ctx("select name operation result")?;
        self.builder.position_at_end(success);
        self.write_variant_value(destination, 0, &[payload], result_glue)?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish name operation success")?;
        let error_layout = self
            .value_emitter()
            .variant_layout(&self.value_emitter().variant_glue(error_glue)?.ty)?;
        let error_repr = llvm_type(self.ctx, &error_layout.object.repr)?;
        let error_storage = self
            .value_emitter()
            .entry_scratch(error_repr, &format!("{name}.error"))?;
        for (_, block, variant) in cases {
            self.builder.position_at_end(block);
            self.value_emitter()
                .write_variant_value(error_storage, variant, &[], error_glue)?;
            let error = self
                .builder
                .build_load(error_repr, error_storage, &format!("{name}.error.value"))
                .llvm_ctx("load name operation error")?;
            self.write_variant_value(destination, 1, &[error], result_glue)?;
            self.builder
                .build_unconditional_branch(complete)
                .llvm_ctx("finish name operation failure")?;
        }
        self.builder.position_at_end(complete);
        Ok(())
    }

    pub(super) fn emit_publication(
        &self,
        action: PhysicalRuntimeAction,
        args: &[ArgumentTransfer],
        destination: StorageId,
    ) -> CodegenResult<()> {
        let PhysicalRuntimeCarrier::NodeResult { result, error } = action.carrier else {
            return Err(CodegenError::FailClosed(
                "publication lacks its Result".into(),
            ));
        };
        let [ArgumentTransfer::Borrow(name), ArgumentTransfer::Borrow(target), ArgumentTransfer::Move(visibility)] =
            args
        else {
            return Err(CodegenError::FailClosed(
                "invalid publication arguments".into(),
            ));
        };
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let size = self.ctx.ptr_sized_int_type(self.target_data, None);
        let int = self.ctx.i32_type();
        let actor = self.publication_actor(&self.storage(*target)?.ty)?;
        let (identity, slots) = self.publication_slots(actor)?;
        let (contract, len) = if actor.admits_service(true) {
            actor_codec::service_descriptor(self.ctx, self.llvm, actor)?
        } else {
            (pointer.const_null(), 0)
        };
        let values = self.value_emitter();
        let layout = values.variant_layout(&self.storage(*visibility)?.ty)?;
        if layout.is_indirect {
            return Err(CodegenError::FailClosed(
                "Visibility requires inline storage".into(),
            ));
        }
        let object = self.slots[visibility.0 as usize];
        let tag = values.load_variant_tag(object, layout)?;
        let tag = self
            .builder
            .build_int_cast(tag, int, "visibility")
            .llvm_ctx("read visibility")?;
        let filter = values.variant_payload_ptr(object, layout)?;
        let handle = self.load(*target, "publication.target")?;
        let output = values.entry_scratch(pointer.into(), "publication.lease")?;
        self.builder
            .build_store(output, pointer.const_null())
            .llvm_ctx("initialize lease")?;
        let publish = get_or_declare_external(
            self.llvm,
            "hew_node_publish",
            int.fn_type(
                &[
                    pointer.into(),
                    handle.get_type().into(),
                    pointer.into(),
                    size.into(),
                    pointer.into(),
                    size.into(),
                    int.into(),
                    pointer.into(),
                    pointer.into(),
                ],
                false,
            ),
        )?;
        let status = self
            .runtime_call_value(
                publish,
                &[
                    self.load(*name, "publication.name")?.into(),
                    handle.into(),
                    identity.into(),
                    size.const_int(slots, false).into(),
                    contract.into(),
                    size.const_int(len, false).into(),
                    tag.into(),
                    filter.into(),
                    output.into(),
                ],
                "publication",
            )?
            .into_int_value();
        let payload = self
            .builder
            .build_load(pointer, output, "publication.value")
            .llvm_ctx("read publication lease")?;
        self.write_status_result(
            status,
            payload,
            &[(1, 0), (2, 1)],
            destination,
            (result, error),
            "publication",
        )
    }

    pub(super) fn emit_lookup_result(
        &self,
        result: StorageId,
        status: IntValue<'ctx>,
        reply: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        use hew_runtime::internal::types::AskError;
        let ty = &self.storage(result)?.ty;
        let glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *ty)
            .ok_or_else(|| CodegenError::FailClosed("lookup lacks Result glue".into()))?;
        let error_ty = &glue.variants[1].fields[0].ty;
        let error = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *error_ty)
            .ok_or_else(|| CodegenError::FailClosed("lookup lacks error glue".into()))?;
        let handle = self
            .builder
            .build_load(self.ctx.i64_type(), reply, "lookup.handle")
            .llvm_ctx("read lookup handle")?;
        // AskError to LookupError. A missing route or unpublished name is
        // indistinguishable from a denial at the publishing node.
        self.write_status_result(
            status,
            handle,
            &[
                (AskError::WorkerAtCapacity as u64, 7),
                (AskError::Refused as u64, 6),
                (AskError::Cancelled as u64, 3),
                (AskError::LocalShutdown as u64, 4),
                (AskError::VersionMismatch as u64, 5),
                (AskError::Partition as u64, 1),
                (AskError::ConnectionDropped as u64, 1),
                (AskError::Timeout as u64, 1),
                (AskError::StaleRef as u64, 0),
            ],
            result,
            (glue.id, error.id),
            "lookup",
        )
    }
}
