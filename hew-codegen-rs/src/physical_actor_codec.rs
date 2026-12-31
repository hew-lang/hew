//! Native actor codec adapters and target-walked module registration.

use super::*;
use hew_mir::physical::SemActorHandler;
use inkwell::types::StructType;
#[cfg(feature = "llvm")]
use inkwell::values::AsValueRef;

/// One immutable byte range serves both registration and acquisition.
pub(super) fn service_descriptor<'ctx>(
    ctx: &'ctx Context,
    llvm: &Module<'ctx>,
    actor: &hew_mir::physical::SemActor,
) -> CodegenResult<(PointerValue<'ctx>, u64)> {
    let bytes = actor
        .service_contract
        .as_deref()
        .ok_or_else(|| CodegenError::FailClosed("actor codec lacks a service contract".into()))?;
    let name = format!("__hew_service_contract_{}", actor.id.0);
    let global = llvm.get_global(&name).unwrap_or_else(|| {
        let initializer = ctx.const_string(bytes, false);
        let global = llvm.add_global(initializer.get_type(), None, &name);
        global.set_initializer(&initializer);
        global.set_constant(true);
        global.set_linkage(Linkage::Private);
        global
    });
    Ok((global.as_pointer_value(), bytes.len() as u64))
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    fn codec_runtime(
        &self,
        builder: &Builder<'ctx>,
        name: &str,
        result: Option<BasicTypeEnum<'ctx>>,
        args: &[BasicValueEnum<'ctx>],
    ) -> CodegenResult<Option<BasicValueEnum<'ctx>>> {
        let params = args
            .iter()
            .map(|value| value.get_type().into())
            .collect::<Vec<_>>();
        let ty = result.map_or_else(
            || self.ctx.void_type().fn_type(&params, false),
            |ty| ty.fn_type(&params, false),
        );
        let callee = get_or_declare_external(&self.llvm, name, ty)?;
        let args = args.iter().copied().map(Into::into).collect::<Vec<_>>();
        Ok(builder
            .build_call(
                callee,
                &args,
                if result.is_some() {
                    "codec.runtime"
                } else {
                    ""
                },
            )
            .llvm_ctx("call actor codec runtime")?
            .try_as_basic_value()
            .basic())
    }

    /// Publish the same checked decoder an interceptor uses, plus the drop
    /// recipe for a value decoded only to validate an inbound request.
    fn register_metadata_readers(&self, builder: &Builder<'ctx>) -> CodegenResult<()> {
        let mut readers = std::collections::BTreeSet::new();
        for block in self
            .module
            .functions
            .iter()
            .flat_map(|function| &function.blocks)
        {
            let PhysicalTerminator::WireCodec {
                codec:
                    hew_types::Codec {
                        direction: hew_types::CodecDirection::MetaGet(key),
                        format,
                    },
                plan,
                recipes,
                ..
            } = &block.terminator
            else {
                continue;
            };
            if !readers.insert(*key) {
                continue;
            }
            let decoder = wire::emit_callback(
                self.module,
                self.ctx,
                self.target_data,
                &self.llvm,
                plan,
                &plan.root,
                recipes,
                &self.value_callbacks,
                true,
                *format,
            )?;
            if decoder.get_type().get_return_type() != Some(self.ctx.i32_type().into()) {
                return Err(CodegenError::FailClosed(
                    "metadata needs a synchronous wire decoder".into(),
                ));
            }
            let name = format!("__hew_metadata_layout_{:016x}", key.identity);
            self.emit_value_descriptor(&name, &recipes[&plan.root])?;
            let layout = self
                .llvm
                .get_global(&name)
                .expect("emitted metadata layout");
            self.codec_runtime(
                builder,
                "hew_meta_register",
                None,
                &[
                    self.ctx.i64_type().const_int(key.identity, false).into(),
                    self.ctx.i64_type().const_int(key.schema, false).into(),
                    decoder.as_global_value().as_pointer_value().into(),
                    layout.as_pointer_value().into(),
                ],
            )?;
        }
        Ok(())
    }

    pub(super) fn emit_actor_codec_registration(&self) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let mut registrations = Vec::new();
        for actor in &self.module.actors {
            // Interceptors specialize execution, not the concrete actor's wire
            // or in-memory payload types. Share their codecs and ownership glue.
            let codec_actor = self
                .module
                .actors
                .iter()
                .find(|candidate| {
                    candidate.declaration == actor.declaration
                        && candidate.handle_ty == actor.handle_ty
                })
                .expect("the current actor has its own codec identity");
            // Only an acquired service has a descriptor. Publish it on the
            // first request registration for this dispatch.
            let mut descriptor = actor
                .service_contract
                .as_ref()
                .map(|_| service_descriptor(self.ctx, &self.llvm, actor))
                .transpose()?;
            for handler in &actor.handlers {
                let Some(codec) = &handler.codec else {
                    continue;
                };
                let dispatch = self
                    .llvm
                    .get_function(&format!("__hew_actor_{}_dispatch", actor.id.0))
                    .ok_or_else(|| CodegenError::FailClosed("actor codec lacks dispatch".into()))?;
                let payload = actor::message_type(self.module, self.ctx, handler)?;
                for reply in [false, true] {
                    let plans = if reply {
                        codec.reply.iter().cloned().collect()
                    } else {
                        codec.params.clone()
                    };
                    let label = format!(
                        "__hew_actor_{}_codec_{}_{}",
                        codec_actor.id.0,
                        handler.message_id,
                        if reply { "reply" } else { "request" }
                    );
                    let encode = self
                        .emit_actor_codec_adapter(&label, handler, payload, &plans, reply, false)?;
                    let decode = self
                        .emit_actor_codec_adapter(&label, handler, payload, &plans, reply, true)?;
                    // A received value the runtime never delivers is released
                    // by the same destructor a local mailbox or reply uses.
                    let (drop, size) = if reply {
                        (
                            actor::reply_symbol(codec_actor.id, handler.message_id),
                            self.module
                                .target
                                .layout(&handler.return_ty)
                                .ok_or_else(|| {
                                    CodegenError::FailClosed(
                                        "actor codec reply lacks layout".into(),
                                    )
                                })?
                                .size,
                        )
                    } else {
                        (
                            actor::message_symbol(codec_actor.id, handler.message_id),
                            self.target_data.get_store_size(&payload),
                        )
                    };
                    let drop = self
                        .llvm
                        .get_function(&drop)
                        .map_or(ptr.const_null(), |drop| {
                            drop.as_global_value().as_pointer_value()
                        });
                    let layout_name = if reply {
                        actor::reply_layout_symbol(codec_actor.id, handler.message_id)
                    } else {
                        actor::message_layout_symbol(codec_actor.id, handler.message_id)
                    };
                    let layout = self
                        .llvm
                        .get_global(&layout_name)
                        .ok_or_else(|| {
                            CodegenError::FailClosed(
                                "actor codec lacks its canonical value descriptor".into(),
                            )
                        })?
                        .as_pointer_value();
                    registrations.push((
                        dispatch,
                        handler.message_id,
                        handler.wire_declaration.clone(),
                        descriptor.take().unwrap_or((ptr.const_null(), 0)),
                        encode,
                        decode,
                        drop,
                        size,
                        reply,
                        layout,
                    ));
                }
            }
        }
        if registrations.is_empty() {
            return Ok(());
        }
        let live_owner = self.llvm.get_global(hew_cabi::live::SYMBOL_CODE_OWNER);
        let init = self.llvm.add_function(
            if live_owner.is_some() {
                hew_cabi::live::SYMBOL_INITIALIZE
            } else {
                "hew_module_init_actor_codecs"
            },
            self.ctx.void_type().fn_type(&[], false),
            Some(if live_owner.is_some() {
                Linkage::External
            } else {
                Linkage::Internal
            }),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(init, "entry"));
        let size_ty = self.ctx.ptr_sized_int_type(self.target_data, None);
        if !self.module.target.triple.starts_with("wasm32") {
            self.register_metadata_readers(&builder)?;
        }
        for (
            dispatch,
            message,
            declaration,
            (data, len),
            encode,
            decode,
            drop,
            size,
            reply,
            layout,
        ) in registrations
        {
            let declaration = builder
                .build_global_string_ptr(&declaration, "actor.wire.declaration")
                .llvm_ctx("emit wire declaration identity")?;
            let mut args: Vec<BasicValueEnum<'ctx>> = vec![
                dispatch.as_global_value().as_pointer_value().into(),
                self.ctx
                    .i32_type()
                    .const_int(u64::from(message), false)
                    .into(),
                declaration.as_pointer_value().into(),
                encode.as_global_value().as_pointer_value().into(),
                decode.as_global_value().as_pointer_value().into(),
                drop.into(),
                size_ty.const_int(size, false).into(),
                layout.into(),
            ];
            let register = if reply {
                "hew_xnode_register_reply_codec"
            } else {
                args.push(data.into());
                args.push(size_ty.const_int(len, false).into());
                "hew_xnode_register_codec"
            };
            self.codec_runtime(&builder, register, None, &args)?;
        }
        builder
            .build_return(None)
            .llvm_ctx("finish actor codec registration")?;
        if let Some(owner) = live_owner {
            let finalize = self.llvm.add_function(
                hew_cabi::live::SYMBOL_FINALIZE,
                self.ctx.void_type().fn_type(&[], false),
                Some(Linkage::External),
            );
            builder.position_at_end(self.ctx.append_basic_block(finalize, "entry"));
            self.codec_runtime(
                &builder,
                "hew_xnode_unregister_code",
                None,
                &[owner.as_pointer_value().into()],
            )?;
            builder
                .build_return(None)
                .llvm_ctx("finish explicit codec retirement")?;
            return Ok(());
        }
        #[cfg(not(feature = "llvm"))]
        self.llvm.register_ctor(init);
        #[cfg(feature = "llvm")]
        {
            let initializer = ptr.const_array(&[init.as_global_value().as_pointer_value()]);
            let global = self
                .llvm
                .add_global(initializer.get_type(), None, "hew.actor.codec.init");
            global.set_initializer(&initializer);
            global.set_linkage(Linkage::Internal);
            let section = if self.module.target.triple.contains("apple") {
                "__DATA,__mod_init_func,mod_init_funcs"
            } else if self.module.target.triple.contains("windows") {
                ".CRT$XCU"
            } else {
                ".init_array"
            };
            let section = std::ffi::CString::new(section).expect("static section has no NUL");
            // Inkwell's set_section applies host-specific Mach-O rewriting. Section
            // spelling must follow this module's target when cross-compiling.
            // SAFETY: the global and NUL-terminated section name remain live for this call.
            unsafe {
                inkwell::llvm_sys::core::LLVMSetSection(global.as_value_ref(), section.as_ptr());
            }
            let used = ptr.const_array(&[global.as_pointer_value()]);
            let retained = self.llvm.add_global(used.get_type(), None, "llvm.used");
            retained.set_initializer(&used);
            retained.set_linkage(Linkage::Appending);
            let metadata = c"llvm.metadata";
            // SAFETY: both the LLVM global and static section string are live.
            unsafe {
                inkwell::llvm_sys::core::LLVMSetSection(retained.as_value_ref(), metadata.as_ptr());
            }
        }
        Ok(())
    }

    #[expect(
        clippy::too_many_lines,
        reason = "codec publication and malformed-input rollback share one ownership flow"
    )]
    fn emit_actor_codec_adapter(
        &self,
        name: &str,
        handler: &SemActorHandler,
        payload: StructType<'ctx>,
        plans: &[std::sync::Arc<hew_mir::physical::SemWirePlans>],
        reply: bool,
        decode: bool,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        let name = format!("{name}_{}", if decode { "decode" } else { "encode" });
        if let Some(function) = self.llvm.get_function(&name) {
            return Ok(function);
        }
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let signature = if decode {
            ptr.fn_type(&[ptr.into(), size_ty.into(), ptr.into()], false)
        } else {
            ptr.fn_type(&[ptr.into(), ptr.into()], false)
        };
        // Adapter addresses identify local payload types and must remain
        // address-significant (not unnamed_addr) through optimization.
        let function = self
            .llvm
            .add_function(&name, signature, Some(Linkage::Internal));
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let runtime = |name, result, args: &[BasicValueEnum<'ctx>]| {
            self.codec_runtime(&builder, name, result, args)
        };
        let input = function.get_nth_param(0).unwrap().into_pointer_value();
        let cursor = if decode {
            runtime(
                "hew_de_new_raw",
                Some(ptr.into()),
                &[
                    self.ctx.i32_type().const_zero().into(),
                    input.into(),
                    function.get_nth_param(1).unwrap(),
                ],
            )?
            .unwrap()
            .into_pointer_value()
        } else {
            runtime(
                "hew_ser_new",
                Some(ptr.into()),
                &[self.ctx.i32_type().const_zero().into()],
            )?
            .unwrap()
            .into_pointer_value()
        };
        let byte_size = if reply {
            self.module
                .target
                .layout(&handler.return_ty)
                .ok_or_else(|| CodegenError::FailClosed("actor codec reply lacks layout".into()))?
                .size
        } else {
            target.get_store_size(&payload)
        };
        let output = if decode {
            actor::allocate(self.ctx, self.target_data, &self.llvm, &builder, byte_size)?
        } else {
            input
        };
        let rollback = self.ctx.append_basic_block(function, "rollback");
        let fault = builder
            .build_alloca(ptr, "codec.fault")
            .llvm_ctx("allocate codec fault")?;
        builder
            .build_store(fault, ptr.const_null())
            .llvm_ctx("initialize codec fault")?;
        let mut owners = Vec::new();
        for (index, plan) in plans.iter().enumerate() {
            let slot = if reply {
                output
            } else {
                builder
                    .build_struct_gep(
                        payload,
                        output,
                        u32::try_from(index + 1).map_err(|_| {
                            CodegenError::FailClosed("actor codec index exceeds u32".into())
                        })?,
                        "codec.field",
                    )
                    .llvm_ctx("address native message field")?
            };
            let live = builder
                .build_alloca(self.ctx.bool_type(), "codec.live")
                .llvm_ctx("allocate decode live bit")?;
            builder
                .build_store(live, self.ctx.bool_type().const_zero())
                .llvm_ctx("initialize decode live bit")?;
            owners.push((slot, live, plan));
        }
        if !reply {
            let arity = self.ctx.i32_type().const_int(plans.len() as u64, false);
            if decode {
                runtime("hew_de_tuple_begin", None, &[cursor.into(), arity.into()])?;
            } else {
                runtime(
                    "hew_ser_seq_begin",
                    None,
                    &[
                        cursor.into(),
                        self.ctx
                            .i64_type()
                            .const_int(plans.len() as u64, false)
                            .into(),
                    ],
                )?;
            }
        }
        for (slot, live, plan) in &owners {
            let callback = wire::emit_callback(
                self.module,
                self.ctx,
                self.target_data,
                &self.llvm,
                plan,
                &plan.root,
                &self.module.actor_recipes,
                &self.value_callbacks,
                decode,
                hew_types::CodecFormat::Cbor,
            )?;
            if decode {
                if callback.get_type().get_return_type() != Some(self.ctx.i32_type().into()) {
                    return Err(CodegenError::FailClosed(
                        "actor decoding requires a synchronous portable value codec".into(),
                    ));
                }
                if !reply {
                    let available = runtime(
                        "hew_de_seq_next",
                        Some(self.ctx.i32_type().into()),
                        &[cursor.into()],
                    )?
                    .unwrap()
                    .into_int_value();
                    let next = self.ctx.append_basic_block(function, "decode.field");
                    let yes = builder
                        .build_int_compare(
                            IntPredicate::EQ,
                            available,
                            self.ctx.i32_type().const_int(1, false),
                            "codec.available",
                        )
                        .llvm_ctx("check request arity")?;
                    builder
                        .build_conditional_branch(yes, next, rollback)
                        .llvm_ctx("reject missing request field")?;
                    builder.position_at_end(next);
                }
                let status = builder
                    .build_call(
                        callback,
                        &[cursor.into(), (*slot).into(), fault.into()],
                        "codec.status",
                    )
                    .llvm_ctx("decode actor field")?
                    .try_as_basic_value()
                    .basic()
                    .unwrap()
                    .into_int_value();
                let next = self.ctx.append_basic_block(function, "decode.next");
                let ok = builder
                    .build_int_compare(
                        IntPredicate::EQ,
                        status,
                        self.ctx.i32_type().const_zero(),
                        "codec.ok",
                    )
                    .llvm_ctx("check decoded field")?;
                builder
                    .build_conditional_branch(ok, next, rollback)
                    .llvm_ctx("retain only initialized field")?;
                builder.position_at_end(next);
                builder
                    .build_store(*live, self.ctx.bool_type().const_int(1, false))
                    .llvm_ctx("own decoded field")?;
            } else {
                builder
                    .build_call(callback, &[cursor.into(), (*slot).into()], "")
                    .llvm_ctx("encode actor field")?;
            }
        }
        if decode {
            if !reply {
                let extra = runtime(
                    "hew_de_seq_next",
                    Some(self.ctx.i32_type().into()),
                    &[cursor.into()],
                )?
                .unwrap()
                .into_int_value();
                let exact = self.ctx.append_basic_block(function, "decode.exact");
                let ok = builder
                    .build_int_compare(
                        IntPredicate::EQ,
                        extra,
                        self.ctx.i32_type().const_zero(),
                        "codec.arity",
                    )
                    .llvm_ctx("check exact request arity")?;
                builder
                    .build_conditional_branch(ok, exact, rollback)
                    .llvm_ctx("reject extra request fields")?;
                builder.position_at_end(exact);
            }
            let status = runtime(
                "hew_de_failed",
                Some(self.ctx.i32_type().into()),
                &[cursor.into()],
            )?
            .unwrap()
            .into_int_value();
            let success = self.ctx.append_basic_block(function, "decode.success");
            let ok = builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    self.ctx.i32_type().const_zero(),
                    "codec.complete",
                )
                .llvm_ctx("check complete decode")?;
            builder
                .build_conditional_branch(ok, success, rollback)
                .llvm_ctx("publish only valid payload")?;
            builder.position_at_end(success);
            if !reply {
                actor::initialize_message_occupancy(
                    self.module,
                    self.ctx,
                    &builder,
                    handler,
                    output,
                )?;
            }
            builder
                .build_store(
                    function.get_nth_param(2).unwrap().into_pointer_value(),
                    size_ty.const_int(byte_size, false),
                )
                .llvm_ctx("publish decoded payload size")?;
            runtime("hew_de_free", None, &[cursor.into()])?;
            builder
                .build_return(Some(&output))
                .llvm_ctx("return decoded actor payload")?;
        } else {
            if !reply {
                runtime("hew_ser_seq_end", None, &[cursor.into()])?;
            }
            let bytes = runtime(
                "hew_ser_finish_raw",
                Some(ptr.into()),
                &[cursor.into(), function.get_nth_param(1).unwrap()],
            )?
            .unwrap();
            builder
                .build_return(Some(&bytes))
                .llvm_ctx("return encoded actor payload")?;
        }
        builder.position_at_end(rollback);
        if decode {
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
            for (slot, live, plan) in owners.iter().rev() {
                if let Some(action) = self.module.actor_recipes[&plan.root].destroy {
                    let release = self.ctx.append_basic_block(function, "decode.release");
                    let next = self.ctx.append_basic_block(function, "decode.released");
                    let initialized = builder
                        .build_load(self.ctx.bool_type(), *live, "codec.initialized")
                        .llvm_ctx("inspect decoded owner")?
                        .into_int_value();
                    builder
                        .build_conditional_branch(initialized, release, next)
                        .llvm_ctx("release initialized fields")?;
                    builder.position_at_end(release);
                    let layout = self.module.target.layout(&plan.root).ok_or_else(|| {
                        CodegenError::FailClosed("decoded owner lacks layout".into())
                    })?;
                    let value = builder
                        .build_load(llvm_type(self.ctx, &layout.repr)?, *slot, "codec.owner")
                        .llvm_ctx("load decoded owner")?;
                    values.destroy_loaded_value(value, layout, action)?;
                    builder
                        .build_unconditional_branch(next)
                        .llvm_ctx("continue decode rollback")?;
                    builder.position_at_end(next);
                }
            }
            let failed = builder
                .build_load(ptr, fault, "codec.failure")
                .llvm_ctx("load decode fault")?;
            runtime("hew_fault_drop", None, &[failed])?;
            runtime("hew_actor_payload_free", None, &[output.into()])?;
            runtime("hew_de_free", None, &[cursor.into()])?;
            builder
                .build_store(
                    function.get_nth_param(2).unwrap().into_pointer_value(),
                    size_ty.const_zero(),
                )
                .llvm_ctx("clear rejected payload size")?;
            builder
                .build_return(Some(&ptr.const_null()))
                .llvm_ctx("reject malformed actor payload")?;
        } else {
            builder
                .build_unreachable()
                .llvm_ctx("seal unused encode rollback")?;
        }
        Ok(function)
    }
}
