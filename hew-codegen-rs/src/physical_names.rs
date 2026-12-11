//! Actor names: `Node.register`, `Node.unregister` and `whereis<A>`.
//!
//! A registration records the identity of the actor type it binds, and
//! `whereis<A>` presents the identity of `A`; the runtime answers only when the
//! two agree. The identity is a stable hash of the checked actor type, so two
//! instantiations of one generic actor are different types here too.

use super::*;

/// `hew_node_name_register` statuses beyond 0 and the `RegisterError`
/// variant each selects.
const REGISTER_FAILURES: [(u64, u32); 2] = [(1, 0), (2, 1)];
/// `hew_node_name_whereis` statuses beyond 0 and the `LookupError` variant
/// each selects: `NotFound` and `TypeMismatch`.
const WHEREIS_FAILURES: [(u64, u32); 2] = [(1, 0), (2, 6)];

/// The identity a registration and a lookup compare.
fn actor_type_identity(ty: &ResolvedTy) -> u64 {
    let rendered = format!("{ty:?}");
    rendered.bytes().fold(0xcbf2_9ce4_8422_2325, |hash, byte| {
        (hash ^ u64::from(byte)).wrapping_mul(0x0100_0000_01b3)
    })
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    fn storage_ty(&self, storage: StorageId) -> &ResolvedTy {
        &self.function.storage[storage.0 as usize].ty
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

    pub(super) fn emit_node_name_call(
        &self,
        action: PhysicalRuntimeAction,
        args: &[ArgumentTransfer],
        result: Option<StorageId>,
    ) -> CodegenResult<()> {
        let source = |index: usize| {
            args.get(index).map(argument_source).ok_or_else(|| {
                CodegenError::FailClosed(format!("{:?} lacks argument {index}", action.family))
            })
        };
        let carrier = || match action.carrier {
            PhysicalRuntimeCarrier::NodeResult { result, error } => Ok((result, error)),
            _ => Err(CodegenError::FailClosed(format!(
                "{:?} has no Result carrier",
                action.family
            ))),
        };
        let required_result = || {
            result.ok_or_else(|| {
                CodegenError::FailClosed(format!("{:?} lacks result storage", action.family))
            })
        };
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let status_ty = self.ctx.i32_type();
        let i64_ty = self.ctx.i64_type();
        match action.family {
            RuntimeCallFamily::NodeRegister => {
                let (result_glue, error_glue) = carrier()?;
                let actor = source(1)?;
                let handle = self.load(actor, "node.register.handle")?.into_int_value();
                let register = get_or_declare_external(
                    self.llvm,
                    "hew_node_name_register",
                    status_ty.fn_type(
                        &[ptr.into(), handle.get_type().into(), i64_ty.into()],
                        false,
                    ),
                )?;
                let identity = actor_type_identity(self.storage_ty(actor));
                let status = self
                    .runtime_call_value(
                        register,
                        &[
                            self.load(source(0)?, "node.register.name")?.into(),
                            handle.into(),
                            i64_ty.const_int(identity, false).into(),
                        ],
                        "node.register",
                    )?
                    .into_int_value();
                let result_case = self.value_emitter().variant_glue(result_glue)?;
                let unit_ty = &result_case.variants[0].fields[0].ty;
                let unit_layout = self.module.target.layout(unit_ty).ok_or_else(|| {
                    CodegenError::FailClosed("Node.register Ok payload has no layout".into())
                })?;
                self.write_status_result(
                    status,
                    llvm_type(self.ctx, &unit_layout.repr)?.const_zero(),
                    &REGISTER_FAILURES,
                    required_result()?,
                    (result_glue, error_glue),
                    "node.register",
                )
            }
            RuntimeCallFamily::NodeUnregister => {
                let unregister = get_or_declare_external(
                    self.llvm,
                    "hew_node_name_unregister",
                    self.ctx.void_type().fn_type(&[ptr.into()], false),
                )?;
                self.builder
                    .build_call(
                        unregister,
                        &[self.load(source(0)?, "node.unregister.name")?.into()],
                        "",
                    )
                    .llvm_ctx("call Node.unregister")?;
                Ok(())
            }
            RuntimeCallFamily::NodeWhereis => {
                let (result_glue, error_glue) = carrier()?;
                let destination = required_result()?;
                let ResolvedTy::Named {
                    args: result_args, ..
                } = self.storage_ty(destination)
                else {
                    return Err(CodegenError::FailClosed(
                        "whereis result is not a Result".into(),
                    ));
                };
                let actor_ty = result_args.first().ok_or_else(|| {
                    CodegenError::FailClosed("whereis result names no actor".into())
                })?;
                let identity = actor_type_identity(actor_ty);
                let actor_layout = self.module.target.layout(actor_ty).ok_or_else(|| {
                    CodegenError::FailClosed("whereis actor handle has no layout".into())
                })?;
                let handle_repr = llvm_type(self.ctx, &actor_layout.repr)?;
                let out = self
                    .value_emitter()
                    .entry_scratch(handle_repr, "whereis.handle")?;
                self.builder
                    .build_store(out, handle_repr.const_zero())
                    .llvm_ctx("initialize whereis handle")?;
                let whereis = get_or_declare_external(
                    self.llvm,
                    "hew_node_name_whereis",
                    status_ty.fn_type(&[ptr.into(), i64_ty.into(), ptr.into()], false),
                )?;
                let status = self
                    .runtime_call_value(
                        whereis,
                        &[
                            self.load(source(0)?, "whereis.name")?.into(),
                            i64_ty.const_int(identity, false).into(),
                            out.into(),
                        ],
                        "whereis",
                    )?
                    .into_int_value();
                let handle = self
                    .builder
                    .build_load(handle_repr, out, "whereis.handle.value")
                    .llvm_ctx("load whereis handle")?;
                self.write_status_result(
                    status,
                    handle,
                    &WHEREIS_FAILURES,
                    destination,
                    (result_glue, error_glue),
                    "whereis",
                )
            }
            family => Err(CodegenError::FailClosed(format!(
                "{family:?} is not an actor-name operation"
            ))),
        }
    }
}
