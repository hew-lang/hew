//! `#[offload]` extern calls: the job's environment and its two thunks.
//!
//! The environment is one struct holding every argument, then the result.
//! `run` calls the extern with those arguments and stores its result; it runs
//! on a pool thread. `release` destroys the arguments and, when asked, the
//! result; it runs on whichever thread drops the environment last.

use super::encoding::ForeignResult;
use super::*;
use hew_mir::physical::{PhysicalOffload, PhysicalOffloadSlot};

/// One offloaded extern's environment layout and thunks.
pub(super) struct OffloadThunks<'ctx> {
    env: inkwell::types::StructType<'ctx>,
    run: FunctionValue<'ctx>,
    release: FunctionValue<'ctx>,
}

fn env_type<'ctx>(
    ctx: &'ctx Context,
    target: &hew_mir::physical::PhysicalTarget,
    offload: &PhysicalOffload,
) -> CodegenResult<inkwell::types::StructType<'ctx>> {
    let fields = offload
        .params
        .iter()
        .chain(&offload.result)
        .map(|slot| llvm_type(ctx, &target_layout(target, &slot.recipe.ty)?.repr))
        .collect::<CodegenResult<Vec<_>>>()?;
    Ok(ctx.struct_type(&fields, false))
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    fn offload_thunks(
        &self,
        id: hew_mir::physical::OffloadId,
    ) -> CodegenResult<OffloadThunks<'ctx>> {
        let offload =
            self.module.offloads.get(id.0 as usize).ok_or_else(|| {
                CodegenError::FailClosed("offload names no published extern".into())
            })?;
        let env = env_type(self.ctx, &self.module.target, offload)?;
        let run_name = format!("__hew_offload_run_{}", id.0);
        let release_name = format!("__hew_offload_release_{}", id.0);
        if let (Some(run), Some(release)) = (
            self.llvm.get_function(&run_name),
            self.llvm.get_function(&release_name),
        ) {
            return Ok(OffloadThunks { env, run, release });
        }
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let run = self.llvm.add_function(
            &run_name,
            self.ctx.void_type().fn_type(&[pointer.into()], false),
            Some(Linkage::Internal),
        );
        let release = self.llvm.add_function(
            &release_name,
            self.ctx
                .void_type()
                .fn_type(&[pointer.into(), self.ctx.i32_type().into()], false),
            Some(Linkage::Internal),
        );
        self.emit_offload_run(offload, env, run)?;
        self.emit_offload_release(offload, env, release)?;
        Ok(OffloadThunks { env, run, release })
    }

    fn thunk_emitter<'b>(
        &'b self,
        builder: &'b Builder<'ctx>,
        function: FunctionValue<'ctx>,
    ) -> ValueEmitter<'b, 'ctx> {
        ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: self.llvm,
            builder,
            value: function,
            fault_sink: None,
            node_walk: None,
        }
    }

    /// `run(env)`: call the extern exactly as a direct call would.
    fn emit_offload_run(
        &self,
        offload: &PhysicalOffload,
        env_ty: inkwell::types::StructType<'ctx>,
        function: FunctionValue<'ctx>,
    ) -> CodegenResult<()> {
        let builder = self.ctx.create_builder();
        let entry = self.ctx.append_basic_block(function, "entry");
        let body = self.ctx.append_basic_block(function, "body");
        builder.position_at_end(entry);
        builder
            .build_unconditional_branch(body)
            .llvm_ctx("enter offload run")?;
        builder.position_at_end(body);
        let env = function
            .get_nth_param(0)
            .ok_or_else(|| CodegenError::FailClosed("offload run lacks its environment".into()))?
            .into_pointer_value();
        let mut values = Vec::with_capacity(offload.params.len());
        let widen = (0_u32..)
            .zip(&offload.params)
            .filter_map(|(index, slot)| Widen::of(&slot.recipe.ty).map(|kind| (index, kind)))
            .collect::<Vec<_>>();
        for (index, slot) in offload.params.iter().enumerate() {
            let field = builder
                .build_struct_gep(env_ty, env, index as u32, "offload.argument")
                .llvm_ctx("address offload argument")?;
            if slot.carrier == ParamCarrier::Indirect {
                values.push(field.into());
            } else {
                let value = builder
                    .build_load(
                        llvm_type(self.ctx, &self.layout(&slot.recipe.ty)?.repr)?,
                        field,
                        "offload.value",
                    )
                    .llvm_ctx("load offload argument")?;
                values.push(
                    self.thunk_emitter(&builder, function)
                        .c_scalar_argument(value, &slot.recipe.ty)?,
                );
            }
        }
        let result = offload
            .result
            .as_ref()
            .map(|slot| {
                let layout = self.layout(&slot.recipe.ty)?;
                Ok::<_, CodegenError>(ForeignResult {
                    destination: builder
                        .build_struct_gep(
                            env_ty,
                            env,
                            offload.params.len() as u32,
                            "offload.result",
                        )
                        .llvm_ctx("address offload result")?,
                    storage: llvm_type(self.ctx, &layout.repr)?,
                    align: layout.align,
                })
            })
            .transpose()?;
        self.thunk_emitter(&builder, function).call_foreign(
            &offload.symbol,
            &values,
            &widen,
            &offload
                .params
                .iter()
                .map(|p| &p.recipe.ty)
                .collect::<Vec<_>>(),
            result,
            &offload.result_abi,
            None,
        )?;
        builder.build_return(None).llvm_ctx("finish offload run")?;
        Ok(())
    }

    /// `release(env, result)`: destroy the arguments, or the result when the
    /// job produced one nobody took. They belong to different accounts, so the
    /// runtime asks for each.
    fn emit_offload_release(
        &self,
        offload: &PhysicalOffload,
        env_ty: inkwell::types::StructType<'ctx>,
        function: FunctionValue<'ctx>,
    ) -> CodegenResult<()> {
        let builder = self.ctx.create_builder();
        let entry = self.ctx.append_basic_block(function, "entry");
        let body = self.ctx.append_basic_block(function, "body");
        builder.position_at_end(entry);
        builder
            .build_unconditional_branch(body)
            .llvm_ctx("enter offload release")?;
        builder.position_at_end(body);
        let env = function
            .get_nth_param(0)
            .ok_or_else(|| {
                CodegenError::FailClosed("offload release lacks its environment".into())
            })?
            .into_pointer_value();
        let result = function
            .get_nth_param(1)
            .ok_or_else(|| {
                CodegenError::FailClosed("offload release lacks its result flag".into())
            })?
            .into_int_value();
        let values = self.thunk_emitter(&builder, function);
        let destroy = |index: usize, slot: &PhysicalOffloadSlot| -> CodegenResult<()> {
            let Some(action) = slot.recipe.destroy else {
                return Ok(());
            };
            let field = builder
                .build_struct_gep(env_ty, env, index as u32, "offload.owned")
                .llvm_ctx("address offload owner")?;
            let layout = self.layout(&slot.recipe.ty)?;
            let value = builder
                .build_load(llvm_type(self.ctx, &layout.repr)?, field, "offload.owner")
                .llvm_ctx("load offload owner")?;
            values.destroy_loaded_value(value, layout, action)
        };
        let inputs = self.ctx.append_basic_block(function, "offload.inputs");
        let output = self.ctx.append_basic_block(function, "offload.result");
        let done = self.ctx.append_basic_block(function, "offload.released");
        let of_result = builder
            .build_int_compare(
                IntPredicate::NE,
                result,
                self.ctx.i32_type().const_zero(),
                "offload.releases.result",
            )
            .llvm_ctx("test which offload owner to release")?;
        builder
            .build_conditional_branch(of_result, output, inputs)
            .llvm_ctx("select offload release")?;
        builder.position_at_end(inputs);
        for (index, slot) in offload.params.iter().enumerate() {
            if !offload.kind.borrows(index) {
                destroy(index, slot)?;
            }
        }
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish offload input release")?;
        builder.position_at_end(output);
        if let Some(slot) = &offload.result {
            destroy(offload.params.len(), slot)?;
        }
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish offload result release")?;
        builder.position_at_end(done);
        builder
            .build_return(None)
            .llvm_ctx("finish offload release")?;
        Ok(())
    }

    /// Move the inputs into a fresh environment, hand it to the pool, and
    /// park until completion or cancellation. A resource loan also requires
    /// quiescence on both paths before the frame can use the handle again.
    pub(super) fn emit_offload(
        &self,
        id: hew_mir::physical::OffloadId,
        args: &[ArgumentTransfer],
        result: Option<StorageId>,
        normal: &PhysicalEdge,
        cancel: &PhysicalEdge,
        unwind: &PhysicalEdge,
    ) -> CodegenResult<()> {
        use hew_mir::RuntimeVariantRole as Role;
        let thunks = self.offload_thunks(id)?;
        let offload = &self.module.offloads[id.0 as usize];
        let out = result
            .ok_or_else(|| CodegenError::FailClosed("offload lacks its outer result".into()))?;
        let out_ty = &self.storage(out)?.ty;
        let glue = self
            .module
            .variant_glue
            .iter()
            .find(|g| &g.ty == out_ty)
            .ok_or_else(|| CodegenError::FailClosed("missing offload outcome recipe".into()))?;
        let tag = |g: &PhysicalVariantGlue, role| {
            g.runtime_tag(role)
                .ok_or_else(|| CodegenError::FailClosed(format!("missing offload role {role:?}")))
        };
        let ok_tag = tag(glue, Role::ResultOk)?;
        let err_tag = tag(glue, Role::ResultErr)?;
        let error_ty = &glue.variants[err_tag as usize].fields[0].ty;
        let error = self
            .module
            .variant_glue
            .iter()
            .find(|g| &g.ty == error_ty)
            .ok_or_else(|| CodegenError::FailClosed("missing offload error recipe".into()))?;
        let dest = self.slots[out.0 as usize];
        let data = self.target_data;
        let size = data.get_abi_size(&thunks.env);
        let align = u64::from(data.get_abi_alignment(&thunks.env));
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let i64_ty = self.ctx.i64_type();
        let usize_ty = self.ctx.ptr_sized_int_type(data, None);
        let alloc = get_or_declare_external(
            self.llvm,
            "hew_alloc",
            pointer.fn_type(&[i64_ty.into(), i64_ty.into()], false),
        )?;
        let env = suspend::call_value(
            &self.builder,
            alloc,
            &[
                i64_ty.const_int(size.max(1), false).into(),
                i64_ty.const_int(align, false).into(),
            ],
            "offload.env",
        )?
        .into_pointer_value();
        for (index, transfer) in args.iter().enumerate() {
            let value = match transfer {
                ArgumentTransfer::Move(source) => {
                    let value = self.load(*source, "offload.input")?;
                    self.clear_owned(*source)?;
                    value
                }
                ArgumentTransfer::Clone { source, action } => self.clone_value(*source, *action)?,
                ArgumentTransfer::BorrowMut(source) if offload.kind.borrows(index) => {
                    self.load(*source, "offload.resource")?
                }
                ArgumentTransfer::Borrow(_) | ArgumentTransfer::BorrowMut(_) => {
                    return Err(CodegenError::FailClosed(
                        "unexpected borrow in offload environment".into(),
                    ));
                }
            };
            let field = self
                .builder
                .build_struct_gep(thunks.env, env, index as u32, "offload.input.slot")
                .llvm_ctx("address offload input")?;
            self.builder
                .build_store(field, value)
                .llvm_ctx("move input into offload environment")?;
        }
        // A resumable body suspends its frame; an ordinary function parks
        // the turn's stack on a wait state of its own.
        let wait = self.begin_wait()?;
        let waker = self.task_pointer_call("hew_coro_state_waker", &[wait.state().into()])?;
        use hew_types::{extern_table::OffloadKind, runtime_call::AsyncIoLoan};
        let mut inputs: Vec<BasicMetadataValueEnum<'ctx>> = vec![
            thunks.run.as_global_value().as_pointer_value().into(),
            thunks.release.as_global_value().as_pointer_value().into(),
            env.into(),
            usize_ty.const_int(size.max(1), false).into(),
            usize_ty.const_int(align, false).into(),
            waker.into(),
        ];
        let mut types = vec![
            pointer.into(),
            pointer.into(),
            pointer.into(),
            usize_ty.into(),
            usize_ty.into(),
            pointer.into(),
        ];
        let (symbol, loan) = match &offload.kind {
            OffloadKind::Shared => {
                types.push(self.ctx.i32_type().into());
                inputs.push(
                    self.ctx
                        .i32_type()
                        .const_int(u64::from(offload.observes_deadline), false)
                        .into(),
                );
                ("hew_async_offload", AsyncIoLoan::UntilSubmitReturns)
            }
            OffloadKind::BlockingOn {
                parameter,
                interrupt,
            } => {
                let Some(ArgumentTransfer::BorrowMut(handle)) = args.get(*parameter) else {
                    return Err(CodegenError::FailClosed(
                        "missing offload resource loan".into(),
                    ));
                };
                let hook = if let Some((_, symbol)) = interrupt {
                    get_or_declare_external(
                        self.llvm,
                        symbol,
                        self.ctx.void_type().fn_type(&[pointer.into()], false),
                    )?
                    .as_global_value()
                    .as_pointer_value()
                } else {
                    pointer.const_null()
                };
                types.push(pointer.into());
                types.push(pointer.into());
                inputs.push(self.load(*handle, "offload.handle")?.into());
                inputs.push(hook.into());
                ("hew_async_blocking_on", AsyncIoLoan::UntilQuiescent)
            }
        };
        let submit = get_or_declare_external(self.llvm, symbol, pointer.fn_type(&types, false))?;
        let request = suspend::call_value(&self.builder, submit, &inputs, "offload.request")?
            .into_pointer_value();
        self.await_request(loan, request, waker, wait, cancel)?;
        let taken = self.ctx.append_basic_block(self.value, "offload.taken");
        let invalid = self.ctx.append_basic_block(self.value, "offload.invalid");
        let success = self.ctx.append_basic_block(self.value, "offload.success");
        let failed = self.ctx.append_basic_block(self.value, "offload.failed");
        // Restore the carried error slot before the take consumes the result.
        let status = self.state_value("hew_async_io_restore_error", request)?;
        self.builder
            .build_switch(
                status,
                invalid,
                &[
                    (self.ctx.i32_type().const_int(1, false), success),
                    (self.ctx.i32_type().const_int(2, false), failed),
                ],
            )
            .llvm_ctx("select offload result")?;
        self.builder.position_at_end(failed);
        let i32_ty = self.ctx.i32_type();
        let getter = get_or_declare_external(
            self.llvm,
            "hew_stream_last_error_kind",
            i32_ty.fn_type(&[], false),
        )?;
        let kind =
            suspend::call_value(&self.builder, getter, &[], "offload.error.kind")?.into_int_value();
        let expired = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                kind,
                i32_ty.const_int(
                    hew_runtime::stream_error::IO_ERROR_KIND_TIMED_OUT as u64,
                    false,
                ),
                "offload.expired",
            )
            .llvm_ctx("classify offload failure")?;
        let error_tag = self
            .builder
            .build_select(
                expired,
                i32_ty.const_int(u64::from(tag(error, Role::OffloadTimedOut)?), false),
                i32_ty.const_int(u64::from(tag(error, Role::OffloadFailed)?), false),
                "offload.error.tag",
            )
            .llvm_ctx("select offload failure")?
            .into_int_value();
        let failure = self.actor_unit_variant(error_ty, error_tag)?;
        self.write_variant_value(dest, err_tag, &[failure], glue.id)?;
        let done = self.ctx.append_basic_block(self.value, "offload.done");
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("return offload error")?;
        self.builder.position_at_end(success);
        let (output, offset, length) = match &offload.result {
            Some(slot) => {
                let index = u32::try_from(args.len())
                    .map_err(|_| CodegenError::FailClosed("offload arity exceeds u32".into()))?;
                let offset = data.offset_of_element(&thunks.env, index).ok_or_else(|| {
                    CodegenError::FailClosed("offload result has no offset".into())
                })?;
                let layout = self.layout(&slot.recipe.ty)?;
                let raw = llvm_type(self.ctx, &layout.repr)?;
                (
                    self.body_storage_aligned(raw, layout.align, "offload.raw")?,
                    offset,
                    data.get_abi_size(&raw),
                )
            }
            None => (pointer.const_null(), 0, 0),
        };
        let take = get_or_declare_external(
            self.llvm,
            "hew_async_io_take_offload",
            self.ctx.i32_type().fn_type(
                &[
                    pointer.into(),
                    pointer.into(),
                    usize_ty.into(),
                    usize_ty.into(),
                ],
                false,
            ),
        )?;
        let status = suspend::call_value(
            &self.builder,
            take,
            &[
                request.into(),
                output.into(),
                usize_ty.const_int(offset, false).into(),
                usize_ty.const_int(length, false).into(),
            ],
            "offload.take",
        )?
        .into_int_value();
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_int(1, false),
                "offload.took",
            )
            .llvm_ctx("check offload result transfer")?;
        self.builder
            .build_conditional_branch(ok, taken, invalid)
            .llvm_ctx("validate offload take")?;
        self.builder.position_at_end(invalid);
        self.reject_invalid_task_state()?;
        self.builder.position_at_end(taken);
        let payload = if let Some(slot) = &offload.result {
            let raw = llvm_type(self.ctx, &self.layout(&slot.recipe.ty)?.repr)?;
            Some(
                self.builder
                    .build_load(raw, output, "offload.value")
                    .llvm_ctx("load completed offload")?,
            )
        } else if glue.variants[ok_tag as usize].fields.is_empty() {
            None
        } else {
            Some(llvm_type(self.ctx, &self.layout(&ResolvedTy::Unit)?.repr)?.const_zero())
        };
        self.write_variant_value(dest, ok_tag, payload.as_slice(), glue.id)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("return offload value")?;
        self.builder.position_at_end(done);
        self.free_handle("hew_async_io_free", request)?;
        wait.end(self)?;
        // The pool built the outcome off the actor's turn, so a bounded actor
        // charges it, an error included, before using it.
        if self.module.managed_types.contains_key(out_ty) {
            self.publish_managed_result(out, unwind)?;
        }
        self.emit_result_edge(result, normal)?;
        self.stack_wait.set(None);
        Ok(())
    }
}
