//! Runtime buffers enter through the same typed message layout and destructor
//! as source submissions. A refused submission releases the copied field here.

use super::*;
use hew_runtime::actor_native::HewSubmitStatus;

impl<'ctx> ModuleEmitter<'ctx, '_> {
    pub(in super::super) fn emit_actor_ingress_adapters(&self) -> CodegenResult<()> {
        let mut emitted = std::collections::HashSet::new();
        for function in &self.module.functions {
            for operation in function.blocks.iter().flat_map(|block| block.operations()) {
                if let PhysicalOp::Const {
                    value: PhysicalConst::ActorIngressAdapter(adapter),
                    ..
                } = operation
                {
                    if emitted.insert(*adapter) {
                        self.emit_actor_ingress_adapter(*adapter)?;
                    }
                }
            }
        }
        Ok(())
    }

    #[allow(
        clippy::too_many_lines,
        reason = "message construction, admission and refused-owner cleanup form one callback boundary"
    )]
    fn emit_actor_ingress_adapter(&self, adapter: ActorIngressAdapter) -> CodegenResult<()> {
        let handler = adapter
            .handler(&self.module.actors)
            .map_err(CodegenError::FailClosed)?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let i32_ty = self.ctx.i32_type();
        let function = self.llvm.add_function(
            &ingress_symbol(adapter),
            i32_ty.fn_type(&[size_ty.into(), ptr.into(), size_ty.into()], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        let entry_block = self.ctx.append_basic_block(function, "entry");
        builder.position_at_end(entry_block);
        let pid = function.get_nth_param(0).unwrap();
        let data = function.get_nth_param(1).unwrap();
        let length = function.get_nth_param(2).unwrap().into_int_value();
        let refused = self.ctx.append_basic_block(function, "refused");
        let allocate_block = self.ctx.append_basic_block(function, "allocate");
        let too_long = builder
            .build_int_compare(
                IntPredicate::UGT,
                length,
                size_ty.const_int(u64::from(u32::MAX), false),
                "ingress.too_long",
            )
            .llvm_ctx("check ingress buffer length")?;
        builder
            .build_conditional_branch(too_long, refused, allocate_block)
            .llvm_ctx("admit representable ingress buffer")?;
        builder.position_at_end(refused);
        builder
            .build_return(Some(&i32_ty.const_int(3, false)))
            .llvm_ctx("return ingress allocation refusal")?;
        builder.position_at_end(allocate_block);
        let wrapper_ty = message_type(self.module, self.ctx, handler)?;
        let size = target.get_abi_size(&wrapper_ty);
        let use_inline = size <= hew_runtime::cow_envelope::INLINE_PAYLOAD_CAP as u64;
        let wrapper = if use_inline {
            let slot = coro::entry_storage_aligned(
                self.ctx,
                entry_block,
                wrapper_ty.into(),
                16,
                "ingress.wrapper",
            )?;
            coro::emit_lifetime_start(self.ctx, &self.llvm, &builder, slot)?;
            slot
        } else {
            let allocator = get_or_declare_external(
                &self.llvm,
                "hew_actor_payload_try_alloc",
                ptr.fn_type(&[size_ty.into()], false),
            )?;
            let wrapper = call_value(
                &builder,
                allocator,
                &[size_ty.const_int(size, false).into()],
                "ingress.wrapper",
            )?
            .into_pointer_value();
            let allocated = self.ctx.append_basic_block(function, "allocated");
            let missing = builder
                .build_is_null(wrapper, "ingress.no_memory")
                .llvm_ctx("check ingress allocation")?;
            builder
                .build_conditional_branch(missing, refused, allocated)
                .llvm_ctx("admit allocated ingress wrapper")?;
            builder.position_at_end(allocated);
            wrapper
        };
        builder
            .build_store(wrapper, self.ctx.i8_type().const_int(1, false))
            .llvm_ctx("initialize ingress payload ownership")?;
        let payload = if let Some(ty) = handler.params.first() {
            let slot = builder
                .build_struct_gep(wrapper_ty, wrapper, 1, "ingress.field")
                .llvm_ctx("address ingress payload")?;
            let symbol = match ty {
                ResolvedTy::Bytes => "hew_bytes_literal_new",
                // Text producers validate UTF-8 before invoking this adapter.
                ResolvedTy::String => "hew_string_literal_new",
                _ => {
                    return Err(CodegenError::FailClosed(
                        "unsupported actor ingress payload".into(),
                    ))
                }
            };
            let constructor = get_or_declare_external(
                &self.llvm,
                symbol,
                self.ctx
                    .void_type()
                    .fn_type(&[ptr.into(), i32_ty.into(), ptr.into()], false),
            )?;
            let length = builder
                .build_int_cast(length, i32_ty, "ingress.length")
                .llvm_ctx("realize checked ingress length")?;
            builder
                .build_call(constructor, &[data.into(), length.into(), slot.into()], "")
                .llvm_ctx("copy borrowed ingress bytes")?;
            let layout =
                self.module.target.layout(ty).ok_or_else(|| {
                    CodegenError::FailClosed("ingress payload lacks layout".into())
                })?;
            let value = builder
                .build_load(llvm_type(self.ctx, &layout.repr)?, slot, "ingress.owner")
                .llvm_ctx("preserve unpublished ingress owner")?;
            Some((ty, layout, value))
        } else {
            None
        };
        let drop = self
            .llvm
            .get_function(&message_symbol(adapter.actor, adapter.message))
            .ok_or_else(|| {
                CodegenError::FailClosed("ingress lacks its exact message destructor".into())
            })?;
        let mut parameters = vec![
            size_ty.into(),
            i32_ty.into(),
            ptr.into(),
            size_ty.into(),
            ptr.into(),
        ];
        let mut arguments = CallArgs::new();
        arguments.push(pid);
        arguments.push(i32_ty.const_int(u64::from(adapter.message), false));
        arguments.pass_wrapper(wrapper, use_inline);
        arguments.push(size_ty.const_int(size, false));
        arguments.push(drop.as_global_value().as_pointer_value());
        let symbol = match (handler.params.is_empty(), use_inline) {
            (true, true) => "hew_actor_submit_native_terminal_inline",
            (true, false) => "hew_actor_submit_native_terminal",
            (false, true) => {
                parameters.push(i32_ty.into());
                arguments.push(i32_ty.const_zero());
                "hew_actor_submit_native_inline"
            }
            (false, false) => {
                parameters.push(i32_ty.into());
                arguments.push(i32_ty.const_zero());
                "hew_actor_submit_native"
            }
        };
        parameters.push(ptr.into());
        arguments.push(message_release(
            &self.llvm,
            self.ctx,
            adapter.actor,
            adapter.message,
        ));
        let discarded =
            coro::entry_storage(self.ctx, entry_block, ptr.into(), "ingress.discarded")?;
        coro::emit_lifetime_start(self.ctx, &self.llvm, &builder, discarded)?;
        builder
            .build_store(discarded, ptr.const_null())
            .llvm_ctx("initialize ingress discard cursor")?;
        parameters.push(ptr.into());
        arguments.lend(discarded);
        parameters.push(ptr.into());
        let stamp = sender_stamp(self.ctx, &self.llvm, &builder, None)?;
        arguments.lend(stamp);
        parameters.push(ptr.into());
        arguments.push(message_layout(&self.llvm, adapter.actor, adapter.message)?);
        let submit =
            get_or_declare_external(&self.llvm, symbol, i32_ty.fn_type(&parameters, false))?;
        let status = arguments
            .value(&builder, submit, "ingress.status")?
            .into_int_value();
        coro::emit_lifetime_end(self.ctx, &self.llvm, &builder, stamp)?;
        coro::emit_lifetime_end(self.ctx, &self.llvm, &builder, discarded)?;
        if use_inline {
            coro::emit_lifetime_end(self.ctx, &self.llvm, &builder, wrapper)?;
        }
        if let Some((ty, layout, value)) = payload {
            let rejected = self.ctx.append_basic_block(function, "rejected");
            let done = self.ctx.append_basic_block(function, "done");
            let accepted = builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    super::actor::submit_status(self.ctx, HewSubmitStatus::Accepted),
                    "ingress.accepted",
                )
                .llvm_ctx("classify ingress admission")?;
            // A destination that discarded the message under its declared
            // mailbox policy still consumed the typed fields, so only a
            // refusal leaves this frame an owner to release.
            let discarded_status = builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    super::actor::submit_status(self.ctx, HewSubmitStatus::Discarded),
                    "ingress.discarded",
                )
                .llvm_ctx("classify a declared-policy discard")?;
            let transferred = builder
                .build_or(accepted, discarded_status, "ingress.transferred")
                .llvm_ctx("combine the statuses that take the payload")?;
            builder
                .build_conditional_branch(transferred, done, rejected)
                .llvm_ctx("release only refused ingress owner")?;
            builder.position_at_end(rejected);
            let action = self
                .module
                .actor_recipes
                .get(ty)
                .and_then(|recipe| recipe.destroy)
                .ok_or_else(|| {
                    CodegenError::FailClosed("ingress payload lacks destructor".into())
                })?;
            ValueEmitter {
                module: self.module,
                target_data: self.target_data,
                ctx: self.ctx,
                llvm: &self.llvm,
                builder: &builder,
                value: function,
                fault_sink: None,
            }
            .destroy_loaded_value(value, layout, action)?;
            builder
                .build_unconditional_branch(done)
                .llvm_ctx("finish refused ingress cleanup")?;
            builder.position_at_end(done);
        }
        builder
            .build_return(Some(&status))
            .llvm_ctx("return ingress admission status")?;
        Ok(())
    }
}
