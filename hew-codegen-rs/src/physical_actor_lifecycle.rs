//! Typed lifecycle callbacks at the native actor boundary.

use super::*;

fn native_crash_context_type(ctx: &Context) -> StructType<'_> {
    let ptr = ctx.ptr_type(AddressSpace::default());
    ctx.struct_type(
        &[
            ptr.into(),
            ctx.i32_type().into(),
            ctx.i64_type().into(),
            ctx.i32_type().into(),
            ptr.into(),
        ],
        false,
    )
}

pub(super) const CRASH_KIND_ROLE_MAPPING: &[(i32, hew_mir::RuntimeVariantRole)] = &[
    (
        hew_runtime::internal::types::CrashKind::Crashed as i32,
        hew_mir::RuntimeVariantRole::CrashKindFault,
    ),
    (
        hew_runtime::internal::types::CrashKind::HeapExceeded as i32,
        hew_mir::RuntimeVariantRole::CrashKindHeapExceeded,
    ),
    (
        hew_runtime::internal::types::CrashKind::PartitionDetected as i32,
        hew_mir::RuntimeVariantRole::CrashKindPartitionDetected,
    ),
    (
        hew_runtime::internal::types::CrashKind::HandlerFailed as i32,
        hew_mir::RuntimeVariantRole::CrashKindHandlerFailed,
    ),
    (
        hew_runtime::internal::types::CrashKind::TimerOverdue as i32,
        hew_mir::RuntimeVariantRole::CrashKindTimerOverdue,
    ),
    (
        hew_runtime::internal::types::CrashKind::StackOverflow as i32,
        hew_mir::RuntimeVariantRole::CrashKindStackOverflow,
    ),
    (
        hew_runtime::internal::types::CrashKind::WaitCycle as i32,
        hew_mir::RuntimeVariantRole::CrashKindWaitCycle,
    ),
];

const DOWN_REASON_ROLE_MAPPING: &[(i32, hew_mir::RuntimeVariantRole)] = &[
    (
        hew_runtime::monitor::DownReason::Stopped as i32,
        hew_mir::RuntimeVariantRole::DownReasonStopped,
    ),
    (
        hew_runtime::monitor::DownReason::Terminated as i32,
        hew_mir::RuntimeVariantRole::DownReasonTerminated,
    ),
    (
        hew_runtime::monitor::DownReason::Crashed as i32,
        hew_mir::RuntimeVariantRole::DownReasonCrashed,
    ),
    (
        hew_runtime::monitor::DownReason::MonitorLost as i32,
        hew_mir::RuntimeVariantRole::DownReasonMonitorLost,
    ),
    (
        hew_runtime::monitor::DownReason::LocalShutdown as i32,
        hew_mir::RuntimeVariantRole::DownReasonLocalShutdown,
    ),
];

pub(super) fn map_runtime_enum_tag<'ctx>(
    ctx: &'ctx Context,
    builder: &Builder<'ctx>,
    module: &PhysicalModule,
    ty: &ResolvedTy,
    c_discriminant: IntValue<'ctx>,
    mapping: &[(i32, hew_mir::RuntimeVariantRole)],
    invalid_block: Option<BasicBlock<'ctx>>,
) -> CodegenResult<IntValue<'ctx>> {
    let glue = module
        .variant_glue
        .iter()
        .find(|glue| glue.ty == *ty)
        .ok_or_else(|| {
            CodegenError::FailClosed(format!(
                "missing lifecycle variant recipe for {}",
                ty.user_facing()
            ))
        })?;
    let i32_ty = ctx.i32_type();
    let pairs: Vec<(IntValue<'ctx>, IntValue<'ctx>)> = mapping
        .iter()
        .map(|&(c_val, role)| {
            let tag = glue.runtime_tag(role).ok_or_else(|| {
                CodegenError::FailClosed(format!("lifecycle variant lacks role {role:?}"))
            })?;
            Ok((
                i32_ty.const_int(u64::from(c_val.cast_unsigned()), false),
                i32_ty.const_int(u64::from(tag), false),
            ))
        })
        .collect::<CodegenResult<Vec<_>>>()?;
    let c_val = builder
        .build_int_cast(c_discriminant, i32_ty, "runtime.discriminant")
        .llvm_ctx("convert runtime enum discriminant")?;
    if let Some(invalid) = invalid_block {
        let function = builder
            .get_insert_block()
            .and_then(|block| block.get_parent())
            .ok_or_else(|| {
                CodegenError::FailClosed("lifecycle enum mapper lacks function".into())
            })?;
        let mut any_match = ctx.bool_type().const_zero();
        for (expected, _) in &pairs {
            let matches = builder
                .build_int_compare(IntPredicate::EQ, c_val, *expected, "note.tag.eq")
                .llvm_ctx("compare runtime enum discriminant")?;
            any_match = builder
                .build_or(any_match, matches, "note.tag.any")
                .llvm_ctx("accumulate runtime enum match")?;
        }
        let accepted = ctx.append_basic_block(function, "note.tag.accepted");
        builder
            .build_conditional_branch(any_match, accepted, invalid)
            .llvm_ctx("guard runtime enum discriminant")?;
        builder.position_at_end(accepted);
    }
    let mut mapped = pairs[0].1;
    for &(expected, tag) in &pairs[1..] {
        let matches = builder
            .build_int_compare(IntPredicate::EQ, c_val, expected, "note.tag.match")
            .llvm_ctx("select runtime enum tag")?;
        mapped = builder
            .build_select(matches, tag, mapped, "note.tag.selected")
            .llvm_ctx("map runtime enum tag")?
            .into_int_value();
    }
    Ok(mapped)
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    fn lifecycle_word(
        &self,
        builder: &Builder<'ctx>,
        data: PointerValue<'ctx>,
        offset: usize,
        bits: u32,
    ) -> CodegenResult<IntValue<'ctx>> {
        // SAFETY: the caller validates the complete fixed-width runtime payload.
        let field = unsafe {
            builder.build_gep(
                self.ctx.i8_type(),
                data,
                &[self.ctx.i64_type().const_int(offset as u64, false)],
                "note.runtime.field",
            )
        }
        .llvm_ctx("address runtime notification field")?;
        Ok(builder
            .build_load(
                match bits {
                    32 => self.ctx.i32_type(),
                    64 => self.ctx.i64_type(),
                    _ => {
                        return Err(CodegenError::FailClosed(
                            "invalid notification word width".into(),
                        ))
                    }
                },
                field,
                "note.runtime.value",
            )
            .llvm_ctx("load runtime notification field")?
            .into_int_value())
    }

    fn lifecycle_variant_layout(
        &self,
        builtin: hew_types::BuiltinType,
    ) -> CodegenResult<&hew_mir::physical::PhysicalVariantLayout> {
        let name = match builtin {
            hew_types::BuiltinType::CrashKind => "std.failure.CrashKind",
            hew_types::BuiltinType::DownTarget => "std.failure.DownTarget",
            hew_types::BuiltinType::DownReason => "std.link_monitor.DownReason",
            _ => return Err(CodegenError::FailClosed("unexpected lifecycle enum".into())),
        };
        self.module
            .target
            .variant_layout(&ResolvedTy::named_builtin(builtin, Vec::new()))
            .filter(|layout| !layout.is_indirect)
            .ok_or_else(|| {
                CodegenError::FailClosed(format!("missing inline notification layout for {name}"))
            })
    }

    fn lifecycle_variant_tag(
        &self,
        builtin: hew_types::BuiltinType,
        role: hew_mir::RuntimeVariantRole,
    ) -> CodegenResult<u32> {
        let ty = ResolvedTy::named_builtin(builtin, Vec::new());
        self.module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == ty)
            .ok_or_else(|| {
                CodegenError::FailClosed(format!(
                    "missing lifecycle variant recipe for {}",
                    ty.user_facing()
                ))
            })?
            .runtime_tag(role)
            .ok_or_else(|| {
                CodegenError::FailClosed(format!("lifecycle variant lacks role {role:?}"))
            })
    }

    fn lifecycle_variant_store(
        &self,
        builder: &Builder<'ctx>,
        destination: PointerValue<'ctx>,
        builtin: hew_types::BuiltinType,
        tag: IntValue<'ctx>,
    ) -> CodegenResult<()> {
        let layout = self.lifecycle_variant_layout(builtin)?;
        let object = llvm_type(self.ctx, &layout.object.repr)?.into_struct_type();
        let tag_ty = object
            .get_field_type_at_index(0)
            .ok_or_else(|| CodegenError::FailClosed("notification enum lacks tag".into()))?
            .into_int_type();
        let tag = builder
            .build_int_cast(tag, tag_ty, "note.tag")
            .llvm_ctx("convert notification tag")?;
        let value = builder
            .build_insert_value(object.const_zero(), tag, 0, "note.enum")
            .llvm_ctx("construct notification enum")?;
        builder
            .build_store(destination, value)
            .llvm_ctx("store notification enum")?;
        Ok(())
    }

    fn lifecycle_variant_payload(
        &self,
        builder: &Builder<'ctx>,
        destination: PointerValue<'ctx>,
        builtin: hew_types::BuiltinType,
        variant: usize,
        fields: &[BasicValueEnum<'ctx>],
    ) -> CodegenResult<()> {
        let layout = self.lifecycle_variant_layout(builtin)?;
        let object = llvm_type(self.ctx, &layout.object.repr)?.into_struct_type();
        let payload_layout = layout
            .variants
            .get(variant)
            .ok_or_else(|| CodegenError::FailClosed("notification variant absent".into()))?;
        let payload_ty = llvm_type(self.ctx, &payload_layout.repr)?.into_struct_type();
        if payload_ty.count_fields() as usize != fields.len() {
            return Err(CodegenError::FailClosed(
                "notification variant field count differs".into(),
            ));
        }
        let mut value = payload_ty.const_zero();
        for (index, field) in fields.iter().enumerate() {
            value = builder
                .build_insert_value(value, *field, index as u32, "note.payload.field")
                .llvm_ctx("construct notification payload")?
                .into_struct_value();
        }
        let address = builder
            .build_struct_gep(object, destination, 1, "note.payload")
            .llvm_ctx("address notification enum payload")?;
        builder
            .build_store(address, value)
            .llvm_ctx("store notification enum payload")?;
        Ok(())
    }

    fn emit_notification_target(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        data: PointerValue<'ctx>,
        target: PointerValue<'ctx>,
        base: usize,
    ) -> CodegenResult<()> {
        use hew_mir::RuntimeVariantRole as Role;
        use hew_runtime::monitor::{
            HewNotificationTarget, DOWN_TARGET_LOCAL, DOWN_TARGET_REMOTE, DOWN_TARGET_REMOTE_ROLE,
            DOWN_TARGET_ROLE,
        };
        use hew_types::BuiltinType;
        let local_tag =
            self.lifecycle_variant_tag(BuiltinType::DownTarget, Role::DownTargetLocal)?;
        let remote_tag =
            self.lifecycle_variant_tag(BuiltinType::DownTarget, Role::DownTargetRemote)?;
        let role_tag = self.lifecycle_variant_tag(BuiltinType::DownTarget, Role::DownTargetRole)?;
        let word = |offset, bits| self.lifecycle_word(builder, data, base + offset, bits);
        let target_tag = word(std::mem::offset_of!(HewNotificationTarget, kind), 32)?;
        let remote_role = builder
            .build_int_compare(
                inkwell::IntPredicate::EQ,
                target_tag,
                self.ctx
                    .i32_type()
                    .const_int(u64::from(DOWN_TARGET_REMOTE_ROLE), false),
                "down.remote.role",
            )
            .llvm_ctx("identify remote role DOWN")?;
        let local = self.ctx.append_basic_block(function, "down.local");
        let remote = self.ctx.append_basic_block(function, "down.remote");
        let role = self.ctx.append_basic_block(function, "down.role");
        let reason = self
            .ctx
            .append_basic_block(function, "notification.target.done");
        let invalid = self.ctx.append_basic_block(function, "down.invalid");
        builder
            .build_switch(
                target_tag,
                invalid,
                &[
                    (
                        self.ctx
                            .i32_type()
                            .const_int(u64::from(DOWN_TARGET_LOCAL), false),
                        local,
                    ),
                    (
                        self.ctx
                            .i32_type()
                            .const_int(u64::from(DOWN_TARGET_REMOTE), false),
                        remote,
                    ),
                    (
                        self.ctx
                            .i32_type()
                            .const_int(u64::from(DOWN_TARGET_ROLE), false),
                        role,
                    ),
                    (
                        self.ctx
                            .i32_type()
                            .const_int(u64::from(DOWN_TARGET_REMOTE_ROLE), false),
                        remote,
                    ),
                ],
            )
            .llvm_ctx("decode DOWN target")?;
        builder.position_at_end(invalid);
        builder
            .build_return(Some(
                &self.ctx.ptr_type(AddressSpace::default()).const_null(),
            ))
            .llvm_ctx("ignore invalid DOWN tag")?;
        builder.position_at_end(local);
        self.lifecycle_variant_store(
            builder,
            target,
            BuiltinType::DownTarget,
            self.ctx.i32_type().const_int(u64::from(local_tag), false),
        )?;
        let slot = word(std::mem::offset_of!(HewNotificationTarget, slot), 64)?;
        self.lifecycle_variant_payload(
            builder,
            target,
            BuiltinType::DownTarget,
            local_tag as usize,
            &[slot.into()],
        )?;
        builder
            .build_unconditional_branch(reason)
            .llvm_ctx("finish local DOWN target")?;
        builder.position_at_end(remote);
        self.lifecycle_variant_store(
            builder,
            target,
            BuiltinType::DownTarget,
            self.ctx.i32_type().const_int(u64::from(remote_tag), false),
        )?;
        let remote_layout = self.lifecycle_variant_layout(BuiltinType::DownTarget)?;
        let fields = llvm_type(self.ctx, &remote_layout.variants[remote_tag as usize].repr)?
            .into_struct_type();
        let location_ty = fields
            .get_field_type_at_index(0)
            .ok_or_else(|| CodegenError::FailClosed("remote DOWN lacks location".into()))?
            .into_struct_type();
        let mut location = location_ty.const_zero();
        for (index, (offset, bits)) in [
            (std::mem::offset_of!(HewNotificationTarget, node_hi), 64),
            (std::mem::offset_of!(HewNotificationTarget, node_lo), 64),
            (std::mem::offset_of!(HewNotificationTarget, slot), 64),
            (
                std::mem::offset_of!(HewNotificationTarget, session_incarnation),
                32,
            ),
        ]
        .into_iter()
        .enumerate()
        {
            location = builder
                .build_insert_value(
                    location,
                    word(offset, bits)?,
                    index as u32,
                    "down.location.field",
                )
                .llvm_ctx("construct remote DOWN location")?
                .into_struct_value();
        }
        let target_kind = builder
            .build_int_z_extend(remote_role, self.ctx.i32_type(), "down.location.kind")
            .llvm_ctx("construct remote DOWN target kind")?;
        location = builder
            .build_insert_value(location, target_kind, 4, "down.location.target.kind")
            .llvm_ctx("insert remote DOWN target kind")?
            .into_struct_value();
        self.lifecycle_variant_payload(
            builder,
            target,
            BuiltinType::DownTarget,
            remote_tag as usize,
            &[location.into()],
        )?;
        builder
            .build_unconditional_branch(reason)
            .llvm_ctx("finish remote DOWN target")?;
        builder.position_at_end(role);
        self.lifecycle_variant_store(
            builder,
            target,
            BuiltinType::DownTarget,
            self.ctx.i32_type().const_int(u64::from(role_tag), false),
        )?;
        let role_token = word(std::mem::offset_of!(HewNotificationTarget, slot), 64)?;
        self.lifecycle_variant_payload(
            builder,
            target,
            BuiltinType::DownTarget,
            role_tag as usize,
            &[role_token.into()],
        )?;
        builder
            .build_unconditional_branch(reason)
            .llvm_ctx("finish role DOWN target")?;
        builder.position_at_end(reason);
        Ok(())
    }

    fn emit_down_payload(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        data: PointerValue<'ctx>,
        destination: PointerValue<'ctx>,
        object: inkwell::types::StructType<'ctx>,
    ) -> CodegenResult<()> {
        use hew_mir::RuntimeVariantRole as Role;
        use hew_runtime::monitor::HewDownMessage;
        use hew_types::BuiltinType;
        let word = |offset, bits| self.lifecycle_word(builder, data, offset, bits);
        let monitor_id = word(std::mem::offset_of!(HewDownMessage, monitor_id), 64)?;
        let monitor = builder
            .build_struct_gep(object, destination, 0, "down.monitor")
            .llvm_ctx("address monitor identity")?;
        let monitor_ty = object
            .get_field_type_at_index(0)
            .ok_or_else(|| CodegenError::FailClosed("DOWN lacks monitor field".into()))?
            .into_struct_type();
        let monitor_value = builder
            .build_insert_value(monitor_ty.const_zero(), monitor_id, 0, "down.monitor.value")
            .llvm_ctx("construct monitor identity")?;
        builder
            .build_store(monitor, monitor_value)
            .llvm_ctx("store monitor identity")?;
        let target = builder
            .build_struct_gep(object, destination, 1, "down.target")
            .llvm_ctx("address DOWN target")?;
        self.emit_notification_target(
            builder,
            function,
            data,
            target,
            std::mem::offset_of!(HewDownMessage, target),
        )?;
        let invalid = self.ctx.append_basic_block(function, "down.invalid.reason");
        let reason_start = builder
            .get_insert_block()
            .ok_or_else(|| CodegenError::FailClosed("DOWN decoder lacks insertion block".into()))?;
        builder.position_at_end(invalid);
        builder
            .build_return(Some(
                &self.ctx.ptr_type(AddressSpace::default()).const_null(),
            ))
            .llvm_ctx("ignore invalid DOWN reason")?;
        builder.position_at_end(reason_start);
        let reason_ptr = builder
            .build_struct_gep(object, destination, 2, "down.reason")
            .llvm_ctx("address DOWN reason")?;
        let crashed_tag =
            self.lifecycle_variant_tag(BuiltinType::DownReason, Role::DownReasonCrashed)?;
        let raw_reason = word(std::mem::offset_of!(HewDownMessage, reason_kind), 32)?;
        let down_reason_ty = ResolvedTy::named_builtin(BuiltinType::DownReason, Vec::new());
        let reason_tag = map_runtime_enum_tag(
            self.ctx,
            builder,
            self.module,
            &down_reason_ty,
            raw_reason,
            DOWN_REASON_ROLE_MAPPING,
            Some(invalid),
        )?;
        self.lifecycle_variant_store(builder, reason_ptr, BuiltinType::DownReason, reason_tag)?;
        let is_crashed = builder
            .build_int_compare(
                IntPredicate::EQ,
                reason_tag,
                self.ctx.i32_type().const_int(u64::from(crashed_tag), false),
                "down.reason.crashed",
            )
            .llvm_ctx("check crashed DOWN reason")?;
        let crashed = self.ctx.append_basic_block(function, "down.crashed");
        let done = self.ctx.append_basic_block(function, "down.decoded");
        builder
            .build_conditional_branch(is_crashed, crashed, done)
            .llvm_ctx("branch on crashed DOWN reason")?;
        builder.position_at_end(crashed);
        let kind_layout = self.lifecycle_variant_layout(BuiltinType::CrashKind)?;
        let kind_ty = llvm_type(self.ctx, &kind_layout.object.repr)?;
        let kind_ptr = builder
            .build_alloca(kind_ty, "down.crash.kind")
            .llvm_ctx("allocate DOWN crash kind")?;
        let crash_kind_ty = ResolvedTy::named_builtin(BuiltinType::CrashKind, Vec::new());
        let raw_kind = word(std::mem::offset_of!(HewDownMessage, crash_kind), 32)?;
        let kind_tag = map_runtime_enum_tag(
            self.ctx,
            builder,
            self.module,
            &crash_kind_ty,
            raw_kind,
            CRASH_KIND_ROLE_MAPPING,
            Some(invalid),
        )?;
        self.lifecycle_variant_store(builder, kind_ptr, BuiltinType::CrashKind, kind_tag)?;
        let kind = builder
            .build_load(kind_ty, kind_ptr, "down.crash.value")
            .llvm_ctx("read DOWN crash kind")?;
        self.lifecycle_variant_payload(
            builder,
            reason_ptr,
            BuiltinType::DownReason,
            crashed_tag as usize,
            &[kind],
        )?;
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish crashed DOWN reason")?;
        builder.position_at_end(done);
        Ok(())
    }
    /// Run the restart ruling on the existing cleanup continuation. Its own
    /// checked deadline is distinct from the later shielded state release.
    #[expect(
        clippy::too_many_lines,
        reason = "one retained context spans deadline entry, checked invocation and drained release"
    )]
    pub(super) fn emit_actor_crash(&self, actor: &SemActor) -> CodegenResult<()> {
        let hook = actor
            .crash
            .ok_or_else(|| CodegenError::FailClosed("crash descriptor lacks hook".into()))?;
        let callable = callable(self.module, hook)?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let i64_ty = self.ctx.i64_type();
        let i32_ty = self.ctx.i32_type();
        let context_ty = native_crash_context_type(self.ctx);
        release::custom(
            self.ctx,
            self.target_data,
            &self.llvm,
            self.module,
            &symbol(actor.id, "on_crash"),
            |values, frame, context| {
                let builder = values.builder;
                let (fault, status) = values.fault_sink.ok_or_else(|| {
                    CodegenError::FailClosed("crash hook lacks fault output".into())
                })?;
                let field = |index, name| {
                    builder
                        .build_struct_gep(context_ty, context, index, name)
                        .llvm_ctx("address retained crash context")
                };
                let token_fn = get_or_declare_external(
                    &self.llvm,
                    "hew_coro_state_token",
                    ptr.fn_type(&[ptr.into()], false),
                )?;
                let token = call_value(
                    builder,
                    token_fn,
                    &[frame.state.into()],
                    "crash.enclosing.token",
                )?;
                let scope_new = get_or_declare_external(
                    &self.llvm,
                    "hew_checked_scope_new",
                    ptr.fn_type(&[ptr.into()], false),
                )?;
                let scope = call_value(builder, scope_new, &[token.into()], "crash.scope")?;
                let duration = builder
                    .build_load(i64_ty, field(2, "crash.budget")?, "crash.budget.ns")
                    .llvm_ctx("read child stop budget")?
                    .into_int_value();
                // A child with no `stop:` bound runs its crash hook until it
                // returns; a negative budget arms nothing.
                let bounded = builder
                    .build_int_compare(
                        IntPredicate::SGE,
                        duration,
                        i64_ty.const_zero(),
                        "crash.bounded",
                    )
                    .llvm_ctx("check crash hook stop budget")?;
                let arm = self.ctx.append_basic_block(values.value, "crash.arm");
                let armed = self.ctx.append_basic_block(values.value, "crash.armed");
                builder
                    .build_conditional_branch(bounded, arm, armed)
                    .llvm_ctx("arm only a bounded crash hook")?;
                builder.position_at_end(arm);
                let deadline = get_or_declare_external(
                    &self.llvm,
                    "hew_checked_scope_deadline",
                    self.ctx
                        .void_type()
                        .fn_type(&[ptr.into(), i64_ty.into()], false),
                )?;
                builder
                    .build_call(deadline, &[scope.into(), duration.into()], "")
                    .llvm_ctx("arm crash hook stop budget")?;
                builder
                    .build_unconditional_branch(armed)
                    .llvm_ctx("enter the armed crash hook")?;
                builder.position_at_end(armed);
                let scope_token = get_or_declare_external(
                    &self.llvm,
                    "hew_task_scope_cancel_token",
                    ptr.fn_type(&[ptr.into()], false),
                )?;
                let token = call_value(builder, scope_token, &[scope.into()], "crash.scope.token")?;
                let enter = get_or_declare_external(
                    &self.llvm,
                    "hew_coro_state_enter_token",
                    self.ctx.void_type().fn_type(&[ptr.into(); 2], false),
                )?;
                builder
                    .build_call(enter, &[frame.state.into(), token.into()], "")
                    .llvm_ctx("enter crash hook deadline")?;
                let cancelled = get_or_declare_external(
                    &self.llvm,
                    "hew_coro_state_is_cancelled",
                    i32_ty.fn_type(&[ptr.into()], false),
                )?;
                let cancelled =
                    call_value(builder, cancelled, &[frame.state.into()], "crash.expired")?
                        .into_int_value();
                let expired = builder
                    .build_int_compare(
                        IntPredicate::NE,
                        cancelled,
                        i32_ty.const_zero(),
                        "crash.skip",
                    )
                    .llvm_ctx("check initial crash hook budget")?;
                let run = self.ctx.append_basic_block(values.value, "crash.run");
                let skip = self.ctx.append_basic_block(values.value, "crash.expired");
                let done = self.ctx.append_basic_block(values.value, "crash.done");
                builder
                    .build_conditional_branch(expired, skip, run)
                    .llvm_ctx("guard crash hook entry")?;
                builder.position_at_end(skip);
                let code = i32_ty.const_int(hew_runtime::fault::HEW_FAULT_DEADLINE as u64, true);
                let new_fault = get_or_declare_external(
                    &self.llvm,
                    "hew_fault_new",
                    ptr.fn_type(&[i32_ty.into()], false),
                )?;
                let raised =
                    call_value(builder, new_fault, &[code.into()], "crash.deadline.fault")?;
                builder
                    .build_store(fault, raised)
                    .llvm_ctx("retain crash deadline fault")?;
                builder
                    .build_store(status, code)
                    .llvm_ctx("retain crash deadline status")?;
                builder
                    .build_unconditional_branch(done)
                    .llvm_ctx("skip expired crash hook")?;
                builder.position_at_end(run);
                let state = builder
                    .build_load(ptr, field(0, "crash.state")?, "crash.actor.state")
                    .llvm_ctx("borrow initialized crash state")?;
                let kind = builder
                    .build_load(i32_ty, field(1, "crash.kind")?, "crash.kind.value")
                    .llvm_ctx("read crash kind")?
                    .into_int_value();
                let failure = builder
                    .build_load(ptr, field(4, "crash.failure")?, "crash.failure.value")
                    .llvm_ctx("borrow retained failure")?
                    .into_pointer_value();
                let parameter = callable.params.get(1).ok_or_else(|| {
                    CodegenError::FailClosed("crash hook lacks info parameter".into())
                })?;
                let object_ty =
                    llvm_type(self.ctx, &self.layout(&parameter.ty)?.repr)?.into_struct_type();
                let object = frame.storage(self.ctx, object_ty.into(), "crash.info")?;
                values.emit_failure_info(&parameter.ty, object, failure, kind)?;
                let output_ty = llvm_type(
                    self.ctx,
                    &self
                        .callable_return_layout(callable)?
                        .ok_or_else(|| {
                            CodegenError::FailClosed("crash hook lacks action layout".into())
                        })?
                        .repr,
                )?;
                let output = frame.storage(self.ctx, output_ty, "crash.action")?;
                let args = [state.into(), object.into(), output.into(), fault.into()];
                let outcome = if callable.is_resumable {
                    suspend::invoke_child(
                        self.ctx,
                        &self.llvm,
                        builder,
                        values.value,
                        frame,
                        self.ramps[&hook],
                        &args,
                    )?
                } else {
                    call_value(builder, self.functions[&hook], &args, "crash.hook.status")?
                        .into_int_value()
                };
                builder
                    .build_store(status, outcome)
                    .llvm_ctx("retain crash hook outcome")?;
                let success = self.ctx.append_basic_block(values.value, "crash.success");
                let ok = builder
                    .build_int_compare(IntPredicate::EQ, outcome, i32_ty.const_zero(), "crash.ok")
                    .llvm_ctx("check crash hook outcome")?;
                builder
                    .build_conditional_branch(ok, success, done)
                    .llvm_ctx("accept only a completed crash ruling")?;
                builder.position_at_end(success);
                let action = builder
                    .build_load(output_ty, output, "crash.action.value")
                    .llvm_ctx("read crash ruling")?
                    .into_struct_value();
                let tag = builder
                    .build_extract_value(action, 0, "crash.action.tag")
                    .llvm_ctx("read crash ruling tag")?
                    .into_int_value();
                let hew_tag = builder
                    .build_int_cast(tag, i32_ty, "crash.action.abi")
                    .llvm_ctx("convert crash ruling tag")?;
                let mut native_action = i32_ty.const_int(
                    u64::from(hew_runtime::supervisor::CRASH_ACTION_GIVE_UP.cast_unsigned()),
                    false,
                );
                for (role, runtime_action) in [
                    (
                        hew_mir::RuntimeVariantRole::CrashActionRestart,
                        hew_runtime::supervisor::CRASH_ACTION_RESTART,
                    ),
                    (
                        hew_mir::RuntimeVariantRole::CrashActionEscalate,
                        hew_runtime::supervisor::CRASH_ACTION_ESCALATE,
                    ),
                    (
                        hew_mir::RuntimeVariantRole::CrashActionGiveUp,
                        hew_runtime::supervisor::CRASH_ACTION_GIVE_UP,
                    ),
                ] {
                    let role_tag =
                        self.lifecycle_variant_tag(hew_types::BuiltinType::CrashAction, role)?;
                    let matches = builder
                        .build_int_compare(
                            IntPredicate::EQ,
                            hew_tag,
                            i32_ty.const_int(u64::from(role_tag), false),
                            "crash.action.match",
                        )
                        .llvm_ctx("compare CrashAction role tag")?;
                    native_action = builder
                        .build_select(
                            matches,
                            i32_ty.const_int(u64::from(runtime_action.cast_unsigned()), false),
                            native_action,
                            "crash.action.native",
                        )
                        .llvm_ctx("translate CrashAction role to supervisor ruling")?
                        .into_int_value();
                }
                builder
                    .build_store(field(3, "crash.action.out")?, native_action)
                    .llvm_ctx("publish crash ruling to its owner")?;
                builder
                    .build_unconditional_branch(done)
                    .llvm_ctx("finish crash ruling")?;
                builder.position_at_end(done);
                let leave = get_or_declare_external(
                    &self.llvm,
                    "hew_coro_state_leave_token",
                    self.ctx.void_type().fn_type(&[ptr.into()], false),
                )?;
                builder
                    .build_call(leave, &[frame.state.into()], "")
                    .llvm_ctx("leave drained crash hook deadline")?;
                let close = get_or_declare_external(
                    &self.llvm,
                    "hew_checked_scope_close",
                    self.ctx.void_type().fn_type(&[ptr.into()], false),
                )?;
                builder
                    .build_call(close, &[scope.into()], "")
                    .llvm_ctx("release drained crash hook deadline")?;
                Ok(())
            },
        )?;
        Ok(())
    }

    /// Route runtime EXIT/DOWN signals to the actor's typed lifecycle hook.
    /// The system lane is separate from application dispatch, so these hooks
    /// cannot be forged by an ordinary actor message. Like application
    /// dispatch, it returns the parked continuation of a hook that suspended,
    /// or null once the signal is handled.
    pub(super) fn emit_actor_sys_dispatch(&self, actor: &SemActor) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let function = self.llvm.add_function(
            &symbol(actor.id, "sys_dispatch"),
            ptr.fn_type(
                &[
                    ptr.into(),
                    ptr.into(),
                    self.ctx.i32_type().into(),
                    ptr.into(),
                    size_ty.into(),
                ],
                false,
            ),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let message = function.get_nth_param(2).unwrap().into_int_value();
        let data = function.get_nth_param(3).unwrap().into_pointer_value();
        let data_size = function.get_nth_param(4).unwrap().into_int_value();
        let done = self.ctx.append_basic_block(function, "done");
        let exit = self.ctx.append_basic_block(function, "exit");
        let down = self.ctx.append_basic_block(function, "down");
        let unknown = self.ctx.append_basic_block(function, "unknown");
        builder
            .build_switch(
                message,
                unknown,
                &[
                    (
                        self.ctx.i32_type().const_int(
                            hew_runtime::mailbox_header::HewSysMsg::Exit.as_i32() as u64,
                            false,
                        ),
                        exit,
                    ),
                    (
                        self.ctx.i32_type().const_int(
                            hew_runtime::mailbox_header::HewSysMsg::Down.as_i32() as u64,
                            false,
                        ),
                        down,
                    ),
                ],
            )
            .llvm_ctx("dispatch actor lifecycle signal")?;
        builder.position_at_end(unknown);
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("ignore unknown lifecycle signal")?;
        builder.position_at_end(exit);
        if let Some(hook) = actor.exit {
            self.emit_actor_notification(&builder, function, actor, data, data_size, hook, true)?;
        } else {
            self.emit_unhandled_actor_exit(&builder, function, data, data_size, done)?;
        }
        builder.position_at_end(down);
        if let Some(hook) = actor.down {
            self.emit_actor_notification(&builder, function, actor, data, data_size, hook, false)?;
        } else {
            builder
                .build_unconditional_branch(done)
                .llvm_ctx("ignore unhandled down")?;
        }
        builder.position_at_end(done);
        builder
            .build_return(Some(&ptr.const_null()))
            .llvm_ctx("return from actor lifecycle signal")?;
        Ok(())
    }

    /// Publish the default linked failure through the checked activation.
    /// The callback has the C ABI, so it must never call an unwinding trap.
    fn emit_unhandled_actor_exit(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        data: PointerValue<'ctx>,
        data_size: IntValue<'ctx>,
        done: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let present = builder
            .build_is_not_null(data, "exit.present")
            .llvm_ctx("check EXIT payload pointer")?;
        let sized = builder
            .build_int_compare(
                IntPredicate::EQ,
                data_size,
                data_size.get_type().const_int(
                    std::mem::size_of::<hew_runtime::link::ExitMessage>() as u64,
                    false,
                ),
                "exit.sized",
            )
            .llvm_ctx("check EXIT payload size")?;
        let valid = builder
            .build_and(present, sized, "exit.valid")
            .llvm_ctx("validate default EXIT payload")?;
        let fail = self.ctx.append_basic_block(function, "exit.unhandled");
        builder
            .build_conditional_branch(valid, fail, done)
            .llvm_ctx("guard default EXIT decoding")?;
        builder.position_at_end(fail);
        let new_fault = get_or_declare_external(
            &self.llvm,
            "hew_fault_new_linked_exit",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let fault = call_value(builder, new_fault, &[data.into()], "exit.fault")?;
        let publish = get_or_declare_external(
            &self.llvm,
            "hew_actor_dispatch_set_fault",
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        builder
            .build_call(
                publish,
                &[function.get_nth_param(0).unwrap().into(), fault.into()],
                "",
            )
            .llvm_ctx("transfer unhandled EXIT fault to checked dispatch")?;
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish unhandled EXIT")?;
        Ok(())
    }

    /// Validate a runtime notification, then run its hook: synchronously, or
    /// through a ramp whose continuation the system lane parks when it suspends.
    #[allow(clippy::too_many_arguments, reason = "one typed lifecycle signal")]
    fn emit_actor_notification(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        actor: &SemActor,
        data: PointerValue<'ctx>,
        data_size: IntValue<'ctx>,
        hook: hew_mir::physical::CallableId,
        exit: bool,
    ) -> CodegenResult<()> {
        let ctx = function.get_nth_param(0).unwrap().into_pointer_value();
        let state = function.get_nth_param(1).unwrap().into_pointer_value();
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let required = if exit {
            std::mem::size_of::<hew_runtime::link::ExitMessage>()
        } else {
            std::mem::size_of::<hew_runtime::monitor::HewDownMessage>()
        };
        let present = builder
            .build_is_not_null(data, "note.present")
            .llvm_ctx("check notification pointer")?;
        let sized = builder
            .build_int_compare(
                IntPredicate::EQ,
                data_size,
                data_size.get_type().const_int(required as u64, false),
                "note.sized",
            )
            .llvm_ctx("check notification size")?;
        let valid = builder
            .build_and(present, sized, "note.valid")
            .llvm_ctx("validate notification buffer")?;
        let accepted = self.ctx.append_basic_block(function, "note.accepted");
        let invalid = self.ctx.append_basic_block(function, "note.invalid");
        builder
            .build_conditional_branch(valid, accepted, invalid)
            .llvm_ctx("guard notification loads")?;
        builder.position_at_end(invalid);
        builder
            .build_return(Some(&ptr.const_null()))
            .llvm_ctx("ignore malformed notification")?;
        builder.position_at_end(accepted);
        let payload = self.decode_notification(builder, function, data, hook, exit)?;
        if callable(self.module, hook)?.is_resumable {
            let ramp = self.emit_actor_notification_ramp(actor, hook, exit)?;
            let handle = call_value(builder, ramp, &[state.into(), payload.into()], "hook.frame")?
                .into_pointer_value();
            let is_done = get_or_declare_external(
                &self.llvm,
                "hew_cont_done",
                self.ctx.bool_type().fn_type(&[ptr.into()], false),
            )?;
            let complete =
                call_value(builder, is_done, &[handle.into()], "hook.done")?.into_int_value();
            let ready = self.ctx.append_basic_block(function, "hook.ready");
            let pending = self.ctx.append_basic_block(function, "hook.pending");
            builder
                .build_conditional_branch(complete, ready, pending)
                .llvm_ctx("select lifecycle hook completion")?;
            builder.position_at_end(pending);
            builder
                .build_return(Some(&handle))
                .llvm_ctx("park suspended lifecycle hook")?;
            builder.position_at_end(ready);
            let destroy = external_drop(self.ctx, &self.llvm, "hew_cont_destroy")?;
            builder
                .build_call(destroy, &[handle.into()], "")
                .llvm_ctx("destroy completed lifecycle hook")?;
            builder
                .build_return(Some(&ptr.const_null()))
                .llvm_ctx("finish completed lifecycle hook")?;
            return Ok(());
        }
        let fault = builder
            .build_alloca(ptr, "hook.fault")
            .llvm_ctx("allocate lifecycle hook fault")?;
        builder
            .build_store(fault, ptr.const_null())
            .llvm_ctx("initialize lifecycle hook fault")?;
        let args = self.notification_args(builder, state, payload, hook, fault)?;
        builder
            .build_call(self.functions[&hook], &args, "hook.status")
            .llvm_ctx("invoke lifecycle hook")?;
        let fault_value = builder
            .build_load(ptr, fault, "hook.fault.value")
            .llvm_ctx("read lifecycle hook fault")?;
        let publish = get_or_declare_external(
            &self.llvm,
            "hew_actor_dispatch_set_fault",
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        builder
            .build_call(
                publish,
                &[ctx.into(), fault_value.into()],
                "hook.publish_fault",
            )
            .llvm_ctx("publish lifecycle hook fault")?;
        builder
            .build_return(Some(&ptr.const_null()))
            .llvm_ctx("finish lifecycle hook")?;
        Ok(())
    }

    /// A suspending EXIT/DOWN hook's continuation, shaped like a suspending
    /// handler's: it copies the decoded notification into its own frame before
    /// its first suspension, runs the hook and publishes its fault under the
    /// current activation.
    fn emit_actor_notification_ramp(
        &self,
        actor: &SemActor,
        hook: hew_mir::physical::CallableId,
        exit: bool,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let ramp = self.llvm.add_function(
            &symbol(actor.id, if exit { "exit_start" } else { "down_start" }),
            ptr.fn_type(&[ptr.into(), ptr.into()], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(ramp, "entry"));
        let new_state = get_or_declare_external(
            &self.llvm,
            "hew_actor_coro_state_new",
            ptr.fn_type(&[], false),
        )?;
        let child = call_value(&builder, new_state, &[], "hook.invocation")?.into_pointer_value();
        let frame = coro::begin(
            self.ctx,
            self.target_data,
            &self.llvm,
            &builder,
            ramp,
            child,
        )?;
        let fault = builder
            .build_alloca(ptr, "hook.fault")
            .llvm_ctx("allocate persistent lifecycle hook fault")?;
        builder
            .build_store(fault, ptr.const_null())
            .llvm_ctx("initialize lifecycle hook fault")?;
        let object_ty = self.notification_type(hook)?;
        let payload = builder
            .build_alloca(object_ty, "hook.notification")
            .llvm_ctx("allocate persistent notification")?;
        let source = builder
            .build_load(
                object_ty,
                ramp.get_nth_param(1).unwrap().into_pointer_value(),
                "hook.notification.value",
            )
            .llvm_ctx("read decoded notification")?;
        builder
            .build_store(payload, source)
            .llvm_ctx("keep the notification across suspension")?;
        let state = ramp.get_nth_param(0).unwrap().into_pointer_value();
        let args = self.notification_args(&builder, state, payload, hook, fault)?;
        suspend::invoke_child(
            self.ctx,
            &self.llvm,
            &builder,
            ramp,
            &frame,
            self.ramps[&hook],
            &args,
        )?;
        let completion = self.ctx.create_builder();
        completion.position_before(
            &frame.finish.get_terminator().ok_or_else(|| {
                CodegenError::FailClosed("lifecycle finish lacks its branch".into())
            })?,
        );
        let returned_fault = completion
            .build_load(ptr, fault, "hook.returned.fault")
            .llvm_ctx("read completed lifecycle hook fault")?;
        let finish = get_or_declare_external(
            &self.llvm,
            "hew_actor_coro_finish",
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        completion
            .build_call(finish, &[child.into(), returned_fault.into()], "")
            .llvm_ctx("finish lifecycle hook after retiring its managed view")?;
        builder
            .build_unconditional_branch(frame.finish)
            .llvm_ctx("finish lifecycle hook frame")?;
        Ok(ramp)
    }

    fn notification_type(
        &self,
        hook: hew_mir::physical::CallableId,
    ) -> CodegenResult<inkwell::types::StructType<'ctx>> {
        let parameter = callable(self.module, hook)?.params.get(1).ok_or_else(|| {
            CodegenError::FailClosed("lifecycle hook lacks its payload parameter".into())
        })?;
        Ok(llvm_type(self.ctx, &self.layout(&parameter.ty)?.repr)?.into_struct_type())
    }

    /// Decode a validated runtime notification into the hook's typed payload.
    fn decode_notification(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        data: PointerValue<'ctx>,
        hook: hew_mir::physical::CallableId,
        exit: bool,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let object_ty = self.notification_type(hook)?;
        let payload = builder
            .build_alloca(object_ty, "note.source")
            .llvm_ctx("allocate source notification")?;
        builder
            .build_store(payload, object_ty.const_zero())
            .llvm_ctx("initialize source notification")?;
        if exit {
            let field = builder
                .build_struct_gep(object_ty, payload, 0, "note.target")
                .llvm_ctx("address notification target")?;
            self.emit_notification_target(
                builder,
                function,
                data,
                field,
                std::mem::offset_of!(hew_runtime::link::ExitMessage, target),
            )?;
            let raw_kind = self.lifecycle_word(
                builder,
                data,
                std::mem::offset_of!(hew_runtime::link::ExitMessage, crash_kind),
                32,
            )?;
            let invalid = self.ctx.append_basic_block(function, "exit.kind.invalid");
            let current = builder.get_insert_block().ok_or_else(|| {
                CodegenError::FailClosed("exit notification decoder lacks block".into())
            })?;
            builder.position_at_end(invalid);
            builder
                .build_return(Some(
                    &self.ctx.ptr_type(AddressSpace::default()).const_null(),
                ))
                .llvm_ctx("ignore invalid exit crash kind")?;
            builder.position_at_end(current);
            let crash_kind_ty =
                ResolvedTy::named_builtin(hew_types::BuiltinType::CrashKind, Vec::new());
            let kind = map_runtime_enum_tag(
                self.ctx,
                builder,
                self.module,
                &crash_kind_ty,
                raw_kind,
                CRASH_KIND_ROLE_MAPPING,
                Some(invalid),
            )?;
            let field = builder
                .build_struct_gep(object_ty, payload, 1, "note.kind")
                .llvm_ctx("address notification kind")?;
            self.lifecycle_variant_store(builder, field, hew_types::BuiltinType::CrashKind, kind)?;
        } else {
            self.emit_down_payload(builder, function, data, payload, object_ty)?;
        }
        Ok(payload)
    }

    /// The hook's arguments: state, the decoded payload by its carrier, the
    /// optional output slot and the fault slot.
    fn notification_args(
        &self,
        builder: &Builder<'ctx>,
        state: PointerValue<'ctx>,
        payload: PointerValue<'ctx>,
        hook: hew_mir::physical::CallableId,
        fault: PointerValue<'ctx>,
    ) -> CodegenResult<Vec<BasicMetadataValueEnum<'ctx>>> {
        let callable = callable(self.module, hook)?;
        let parameter = callable.params.get(1).ok_or_else(|| {
            CodegenError::FailClosed("lifecycle hook lacks its payload parameter".into())
        })?;
        let mut args: Vec<BasicMetadataValueEnum<'ctx>> = vec![state.into()];
        args.push(match parameter.carrier {
            ParamCarrier::Indirect => payload.into(),
            ParamCarrier::Direct => builder
                .build_load(
                    llvm_type(self.ctx, &self.layout(&parameter.ty)?.repr)?,
                    payload,
                    "hook.payload",
                )
                .llvm_ctx("load lifecycle hook payload")?
                .into(),
        });
        if let Some(layout) = self.callable_return_layout(callable)? {
            let output = builder
                .build_alloca(llvm_type(self.ctx, &layout.repr)?, "hook.output")
                .llvm_ctx("allocate lifecycle hook output")?;
            args.push(output.into());
        }
        args.push(fault.into());
        Ok(args)
    }
}

#[cfg(test)]
mod abi_tests {
    use super::super::actor::{c_mirror_mismatch, field_size};
    use super::*;
    use hew_runtime::actor_native::HewNativeCrashContext;
    use std::mem::{align_of, offset_of, size_of};

    #[test]
    fn runtime_crash_kind_tags_match_std_enum() {
        use hew_runtime::internal::types::CrashKind;

        let source = hew_types::builtin_enums::monomorphic_builtin_enum("std.failure.CrashKind")
            .expect("CrashKind must be derived from its stdlib declaration");
        // Runtime Crashed is exposed to Hew as Fault. Compare actual runtime
        // tags with the source-derived order rather than another list of tags.
        let kinds = [
            (CrashKind::Crashed, "Fault"),
            (CrashKind::HeapExceeded, "HeapExceeded"),
            (CrashKind::PartitionDetected, "PartitionDetected"),
            (CrashKind::HandlerFailed, "HandlerFailed"),
            (CrashKind::TimerOverdue, "TimerOverdue"),
            (CrashKind::StackOverflow, "StackOverflow"),
            (CrashKind::WaitCycle, "WaitCycle"),
        ];
        assert_eq!(source.variants.len(), kinds.len());
        for (runtime, name) in kinds {
            let source_tag = source
                .variants
                .iter()
                .position(|variant| variant.name == name)
                .unwrap_or_else(|| panic!("std.failure.CrashKind must declare {name}"));
            assert_eq!(
                usize::try_from(runtime.tag()).expect("crash tags are nonnegative"),
                source_tag,
                "runtime crash kind {runtime:?} must carry the std enum tag for {name}"
            );
        }
    }

    #[test]
    fn native_crash_context_matches_the_runtime_c_abi() {
        let ctx = Context::create();
        let fields = [
            (
                offset_of!(HewNativeCrashContext, state),
                field_size(|c: &HewNativeCrashContext| &c.state),
            ),
            (
                offset_of!(HewNativeCrashContext, kind),
                field_size(|c: &HewNativeCrashContext| &c.kind),
            ),
            (
                offset_of!(HewNativeCrashContext, stop_ns),
                field_size(|c: &HewNativeCrashContext| &c.stop_ns),
            ),
            (
                offset_of!(HewNativeCrashContext, action),
                field_size(|c: &HewNativeCrashContext| &c.action),
            ),
            (
                offset_of!(HewNativeCrashContext, failure),
                field_size(|c: &HewNativeCrashContext| &c.failure),
            ),
        ];
        let mismatch = |mirror| {
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewNativeCrashContext>(),
                align_of::<HewNativeCrashContext>(),
            )
        };
        assert_eq!(mismatch(native_crash_context_type(&ctx)), None);
        // A misplaced narrow action must be rejected.
        let ptr = ctx.ptr_type(AddressSpace::default());
        let reordered = ctx.struct_type(
            &[
                ptr.into(),
                ctx.i32_type().into(),
                ctx.i64_type().into(),
                ptr.into(),
                ctx.i64_type().into(),
            ],
            false,
        );
        assert!(mismatch(reordered).is_some());
    }
}

#[cfg(test)]
mod variant_permutation_tests {
    use std::collections::BTreeMap;
    use std::ffi::c_void;
    use std::sync::atomic::{AtomicI64, Ordering};

    use hew_hir::{lower_program_host_target, ResolutionCtx};
    use hew_mir::physical::physical_type_inventory;
    use hew_sir::{RuntimeVariantRole, SemModule, SemOpKind, SemTerminator, VariantShapeId};
    use inkwell::context::Context;
    use inkwell::module::Linkage;

    use crate::physical::{
        build_module, native_emission_triple, physical_target_for_inventory, test_runtime, OptLevel,
    };

    static RECORDED_EXIT: AtomicI64 = AtomicI64::new(0);
    static RECORDED_DOWN: AtomicI64 = AtomicI64::new(0);

    extern "C" fn record_test_tag(slot: i64, val: i64) {
        match slot {
            1 => RECORDED_EXIT.store(val, Ordering::SeqCst),
            2 => RECORDED_DOWN.store(val, Ordering::SeqCst),
            other => panic!("unexpected record slot {other}"),
        }
    }

    fn is_permuted_lifecycle_role(role: RuntimeVariantRole) -> bool {
        matches!(
            role,
            RuntimeVariantRole::CrashActionRestart
                | RuntimeVariantRole::CrashActionEscalate
                | RuntimeVariantRole::CrashActionGiveUp
                | RuntimeVariantRole::CrashKindFault
                | RuntimeVariantRole::CrashKindHeapExceeded
                | RuntimeVariantRole::CrashKindPartitionDetected
                | RuntimeVariantRole::CrashKindHandlerFailed
                | RuntimeVariantRole::CrashKindTimerOverdue
                | RuntimeVariantRole::CrashKindStackOverflow
                | RuntimeVariantRole::CrashKindWaitCycle
                | RuntimeVariantRole::DownTargetLocal
                | RuntimeVariantRole::DownTargetRemote
                | RuntimeVariantRole::DownTargetRole
                | RuntimeVariantRole::DownReasonStopped
                | RuntimeVariantRole::DownReasonTerminated
                | RuntimeVariantRole::DownReasonCrashed
                | RuntimeVariantRole::DownReasonMonitorLost
                | RuntimeVariantRole::DownReasonLocalShutdown
        )
    }

    /// Reverse variant order for every lifecycle enum (`CrashAction`,
    /// `CrashKind`, `DownTarget`, `DownReason`) across SIR shapes, tags, ops,
    /// and switch terminators so no declaration-order index stays in place.
    fn permute_lifecycle_enums(module: &mut SemModule) -> usize {
        let mut reversals: BTreeMap<VariantShapeId, u32> = BTreeMap::new();
        for shape in &mut module.variant_shapes {
            if !shape
                .runtime_tags
                .iter()
                .any(|(role, _)| is_permuted_lifecycle_role(*role))
            {
                continue;
            }
            let len = u32::try_from(shape.variants.len()).expect("variant count fits u32");
            assert!(
                len >= 3,
                "expected at least 3 variants for {:?}",
                shape.enum_ty
            );
            shape.variants.reverse();
            for (_, tag) in &mut shape.runtime_tags {
                *tag = (len - 1) - *tag;
            }
            reversals.insert(shape.id, len);
        }
        let flip = |shape: VariantShapeId, variant: &mut u32| {
            if let Some(&len) = reversals.get(&shape) {
                *variant = (len - 1) - *variant;
            }
        };
        for function in &mut module.functions {
            for block in &mut function.blocks {
                for op in &mut block.ops {
                    match &mut op.kind {
                        SemOpKind::VariantMake { shape, variant, .. }
                        | SemOpKind::VariantIs { shape, variant, .. }
                        | SemOpKind::VariantProjectCopy { shape, variant, .. }
                        | SemOpKind::VariantProjectBorrow { shape, variant, .. }
                        | SemOpKind::VariantDestructure { shape, variant, .. } => {
                            flip(*shape, variant);
                        }
                        _ => {}
                    }
                }
                if let SemTerminator::SwitchVariant { shape, arms, .. } = &mut block.terminator {
                    for arm in arms {
                        flip(*shape, &mut arm.variant);
                    }
                }
            }
        }
        reversals.len()
    }

    fn lower_permuted_lifecycle_program() -> (SemModule, u32) {
        let source = r#"
import std.failure.{ CrashAction, CrashInfo, CrashKind, CrashNotification, DownTarget };
import std.link_monitor.{ DownNotification, DownReason };

extern "C" {
    fn hew_test_record(slot: i64, val: i64);
}

actor Probe {
    let tag: i64;

    #[on(crash)]
    fn on_crash(info: CrashInfo) -> CrashAction {
        match info.kind {
            CrashKind.HeapExceeded => CrashAction.GiveUp,
            CrashKind.WaitCycle => CrashAction.Escalate,
            _ => CrashAction.Restart,
        }
    }

    #[on(link)]
    fn on_exit(note: CrashNotification) {
        let target_tag = match note.target {
            DownTarget.Local(_) => 10,
            DownTarget.Remote(_) => 20,
            DownTarget.Role(_) => 30,
        };
        let kind_tag = match note.kind {
            CrashKind.Fault => 1,
            CrashKind.HeapExceeded => 2,
            CrashKind.PartitionDetected => 3,
            CrashKind.HandlerFailed => 4,
            CrashKind.TimerOverdue => 5,
            CrashKind.StackOverflow => 6,
            CrashKind.WaitCycle => 7,
        };
        unsafe {
            hew_test_record(1, target_tag + kind_tag);
        }
    }

    #[on(down)]
    fn on_down(msg: DownNotification) {
        let target_tag = match msg.target {
            DownTarget.Local(_) => 100,
            DownTarget.Remote(_) => 200,
            DownTarget.Role(_) => 300,
        };
        let reason_tag = match msg.reason {
            DownReason.Stopped => 1,
            DownReason.Terminated => 2,
            DownReason.Crashed(k) => match k {
                CrashKind.HeapExceeded => 32,
                CrashKind.WaitCycle => 37,
                _ => 31,
            },
            DownReason.MonitorLost => 4,
            DownReason.LocalShutdown => 5,
        };
        unsafe {
            hew_test_record(2, target_tag + reason_tag);
        }
    }
}

fn main() {
    let _p = spawn Probe { tag: 0 };
}
"#;
        let repo_root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("crate dir has workspace parent")
            .to_path_buf();
        let frontend = hew_compile::run_source_frontend(
            source,
            "lifecycle_permute.hew",
            &hew_compile::FrontendOptions {
                module_search_paths: Some(vec![repo_root]),
                ..hew_compile::FrontendOptions::default()
            },
        );
        assert!(
            frontend.stopped.is_none() && frontend.diagnostics.is_empty(),
            "frontend errors: {:?} {:?}",
            frontend.stopped,
            frontend.diagnostics
        );
        let checked = frontend
            .typecheck_result
            .expect("typecheck result missing")
            .tco
            .expect("typecheck output missing");
        assert!(checked.errors.is_empty(), "{:?}", checked.errors);
        let hir = lower_program_host_target(&frontend.program, &checked, &ResolutionCtx);
        assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
        let mut lowered = hew_sir::lower_module(&hir.module, &checked);
        let permuted = permute_lifecycle_enums(&mut lowered.module);
        assert_eq!(
            permuted, 4,
            "expected CrashAction, CrashKind, DownTarget, and DownReason shapes to permute"
        );
        let diags = hew_sir::verify_module(&lowered.module);
        assert!(diags.is_empty(), "permuted SIR failed verify: {diags:?}");
        let actor_id = lowered.module.actors[0].id.0;
        (lowered.module, actor_id)
    }

    unsafe fn verify_on_crash_roles(
        on_crash: inkwell::execution_engine::JitFunction<
            '_,
            unsafe extern "C" fn(*mut c_void, *mut *mut c_void, *mut c_void) -> *mut c_void,
        >,
        state_ptr: *mut c_void,
        level: OptLevel,
    ) {
        use hew_runtime::actor_native::HewNativeCrashContext;
        use hew_runtime::cont::{hew_cont_destroy, hew_cont_done};
        use hew_runtime::coro_state::{hew_coro_state_free, hew_coro_state_new};
        use hew_runtime::internal::types::CrashKind;
        use hew_runtime::supervisor::{
            CRASH_ACTION_ESCALATE, CRASH_ACTION_GIVE_UP, CRASH_ACTION_RESTART,
        };
        use hew_runtime::wake::HewWaker;

        unsafe extern "C" fn noop_wake(_ctx: *mut c_void) {}
        let test_waker = HewWaker {
            context: std::ptr::null_mut(),
            wake: noop_wake,
            retain: noop_wake,
            release: noop_wake,
        };
        for (kind, expected_action) in [
            (CrashKind::HeapExceeded, CRASH_ACTION_GIVE_UP),
            (CrashKind::WaitCycle, CRASH_ACTION_ESCALATE),
            (CrashKind::Crashed, CRASH_ACTION_RESTART),
        ] {
            let mut crash_ctx = HewNativeCrashContext {
                state: state_ptr,
                kind,
                stop_ns: -1,
                action: -1,
                failure: std::ptr::null(),
            };
            // SAFETY: test_waker lives through the synchronous hook call and state free.
            let coro_state =
                unsafe { hew_coro_state_new(&raw const test_waker, std::ptr::null_mut()) };
            assert!(!coro_state.is_null());
            let mut fault_out: *mut c_void = std::ptr::null_mut();
            // SAFETY: matches emitted HewValueReleaseStart ABI for `on_crash`.
            let cont = unsafe {
                on_crash.call(
                    (&raw mut crash_ctx).cast::<c_void>(),
                    &raw mut fault_out,
                    coro_state.cast::<c_void>(),
                )
            };
            if !cont.is_null() {
                // SAFETY: `cont` is a valid coroutine frame handle returned above.
                unsafe {
                    assert!(
                        hew_cont_done(cont),
                        "on_crash suspended unexpectedly at {level:?}"
                    );
                    hew_cont_destroy(cont);
                }
            }
            assert!(
                fault_out.is_null(),
                "on_crash faulted unexpectedly at {level:?}: code={}",
                // SAFETY: `fault_out` is a non-null owned HewFault reported above.
                unsafe { hew_runtime::fault::hew_fault_code(fault_out.cast()) }
            );
            // SAFETY: `coro_state` was allocated above and its frame is already destroyed.
            unsafe { hew_coro_state_free(coro_state) };
            assert_eq!(
                crash_ctx.action, expected_action,
                "on_crash at {level:?} must map permuted {kind:?} -> {expected_action}"
            );
        }
    }

    fn target(
        kind: u32,
        session_incarnation: u32,
        node_lo: u64,
        slot: u64,
    ) -> hew_runtime::monitor::HewNotificationTarget {
        hew_runtime::monitor::HewNotificationTarget {
            kind,
            session_incarnation,
            node_hi: 0,
            node_lo,
            slot,
        }
    }

    unsafe fn dispatch_sys_msg<T>(
        sys_dispatch: &inkwell::execution_engine::JitFunction<
            '_,
            unsafe extern "C" fn(
                *mut hew_runtime::execution_context::HewExecutionContext,
                *mut c_void,
                i32,
                *mut c_void,
                usize,
            ) -> *mut c_void,
        >,
        exec_ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        state_ptr: *mut c_void,
        msg_type: hew_runtime::mailbox_header::HewSysMsg,
        payload: &mut T,
    ) {
        use hew_runtime::cont::{hew_cont_destroy, hew_cont_done};

        // SAFETY: matches emitted sys_dispatch signature with live context/payload.
        let ret = unsafe {
            sys_dispatch.call(
                exec_ctx,
                state_ptr,
                msg_type as i32,
                std::ptr::from_mut(payload).cast::<c_void>(),
                std::mem::size_of::<T>(),
            )
        };
        if !ret.is_null() {
            // SAFETY: `ret` is a finished coroutine handle returned by `sys_dispatch`.
            unsafe {
                assert!(hew_cont_done(ret), "sys_dispatch suspended unexpectedly");
                hew_cont_destroy(ret);
            }
        }
    }

    unsafe fn verify_exit_roles(
        sys_dispatch: &inkwell::execution_engine::JitFunction<
            '_,
            unsafe extern "C" fn(
                *mut hew_runtime::execution_context::HewExecutionContext,
                *mut c_void,
                i32,
                *mut c_void,
                usize,
            ) -> *mut c_void,
        >,
        exec_ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        state_ptr: *mut c_void,
        level: OptLevel,
    ) {
        use hew_runtime::internal::types::{
            CrashKind, HEW_TRAP_DIVIDE_BY_ZERO, HEW_TRAP_HEAP_EXCEEDED,
        };
        use hew_runtime::link::ExitMessage;
        use hew_runtime::mailbox_header::HewSysMsg;
        use hew_runtime::monitor::{
            DownReason, DOWN_TARGET_LOCAL, DOWN_TARGET_REMOTE, DOWN_TARGET_ROLE,
        };

        let mut exit_cases = [
            (
                ExitMessage {
                    target: target(DOWN_TARGET_LOCAL, 0, 0, 7),
                    reason: HEW_TRAP_HEAP_EXCEEDED,
                    end_reason: DownReason::Crashed as u32,
                    crash_kind: CrashKind::HeapExceeded as i32,
                },
                12,
            ),
            (
                ExitMessage {
                    target: target(DOWN_TARGET_REMOTE, 1, 2, 9),
                    reason: HEW_TRAP_DIVIDE_BY_ZERO,
                    end_reason: DownReason::Crashed as u32,
                    crash_kind: CrashKind::WaitCycle as i32,
                },
                27,
            ),
            (
                ExitMessage {
                    target: target(DOWN_TARGET_ROLE, 0, 0, 42),
                    reason: 0,
                    end_reason: DownReason::Stopped as u32,
                    crash_kind: CrashKind::TimerOverdue as i32,
                },
                35,
            ),
        ];
        for (exit_msg, expected_code) in &mut exit_cases {
            RECORDED_EXIT.store(0, Ordering::SeqCst);
            // SAFETY: caller ensures live context, state, and exit payload.
            unsafe {
                dispatch_sys_msg(sys_dispatch, exec_ctx, state_ptr, HewSysMsg::Exit, exit_msg);
            }
            assert_eq!(
                RECORDED_EXIT.load(Ordering::SeqCst),
                *expected_code,
                "#[on(link)] tag mismatch at {level:?}"
            );
        }
    }

    unsafe fn verify_down_roles(
        sys_dispatch: &inkwell::execution_engine::JitFunction<
            '_,
            unsafe extern "C" fn(
                *mut hew_runtime::execution_context::HewExecutionContext,
                *mut c_void,
                i32,
                *mut c_void,
                usize,
            ) -> *mut c_void,
        >,
        exec_ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        state_ptr: *mut c_void,
        level: OptLevel,
    ) {
        use hew_runtime::internal::types::CrashKind;
        use hew_runtime::mailbox_header::HewSysMsg;
        use hew_runtime::monitor::{
            DownReason, HewDownMessage, DOWN_TARGET_LOCAL, DOWN_TARGET_REMOTE, DOWN_TARGET_ROLE,
        };

        let mut down_cases = [
            (
                HewDownMessage {
                    monitor_id: 1,
                    target: target(DOWN_TARGET_LOCAL, 0, 0, 11),
                    reason_kind: DownReason::Crashed as u32,
                    crash_kind: CrashKind::HeapExceeded as u32,
                },
                132,
            ),
            (
                HewDownMessage {
                    monitor_id: 2,
                    target: target(DOWN_TARGET_REMOTE, 3, 4, 12),
                    reason_kind: DownReason::MonitorLost as u32,
                    crash_kind: 0,
                },
                204,
            ),
            (
                HewDownMessage {
                    monitor_id: 3,
                    target: target(DOWN_TARGET_ROLE, 0, 0, 55),
                    reason_kind: DownReason::LocalShutdown as u32,
                    crash_kind: 0,
                },
                305,
            ),
        ];
        for (down_msg, expected_code) in &mut down_cases {
            RECORDED_DOWN.store(0, Ordering::SeqCst);
            // SAFETY: caller ensures live context, state, and down payload.
            unsafe {
                dispatch_sys_msg(sys_dispatch, exec_ctx, state_ptr, HewSysMsg::Down, down_msg);
            }
            assert_eq!(
                RECORDED_DOWN.load(Ordering::SeqCst),
                *expected_code,
                "#[on(down)] tag mismatch at {level:?}"
            );
        }
    }

    unsafe fn verify_sys_dispatch_roles(
        sys_dispatch: &inkwell::execution_engine::JitFunction<
            '_,
            unsafe extern "C" fn(
                *mut hew_runtime::execution_context::HewExecutionContext,
                *mut c_void,
                i32,
                *mut c_void,
                usize,
            ) -> *mut c_void,
        >,
        exec_ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        state_ptr: *mut c_void,
        level: OptLevel,
    ) {
        // SAFETY: caller ensures live context and state across both sys_dispatch checks.
        unsafe {
            verify_exit_roles(sys_dispatch, exec_ctx, state_ptr, level);
            verify_down_roles(sys_dispatch, exec_ctx, state_ptr, level);
        }
    }

    fn verify_permuted_lifecycle_at_level(
        physical: &crate::physical::PhysicalModule,
        actor_id: u32,
        level: OptLevel,
    ) {
        use hew_runtime::actor::{hew_actor_free, hew_actor_spawn};
        use hew_runtime::execution_context::{set_current_context, HewExecutionContext};

        type OnCrashFn =
            unsafe extern "C" fn(*mut c_void, *mut *mut c_void, *mut c_void) -> *mut c_void;
        type SysDispatchFn = unsafe extern "C" fn(
            *mut HewExecutionContext,
            *mut c_void,
            i32,
            *mut c_void,
            usize,
        ) -> *mut c_void;

        let on_crash_sym = format!("__hew_actor_{actor_id}_on_crash");
        let sys_dispatch_sym = format!("__hew_actor_{actor_id}_sys_dispatch");

        let ctx = Context::create();
        let machine =
            crate::llvm::target_machine_for_triple_with_opt_level(&physical.target.triple, level)
                .unwrap();
        let llvm = build_module(&ctx, physical, "lifecycle_permute", &machine).unwrap();
        for sym in [&on_crash_sym, &sys_dispatch_sym] {
            llvm.get_function(sym)
                .unwrap_or_else(|| panic!("missing lifecycle function {sym}"))
                .set_linkage(Linkage::External);
        }
        llvm.set_triple(&machine.get_triple());
        crate::llvm::run_module_pipeline(&llvm, &machine, level).unwrap();
        test_runtime::disable_stack_check_for_jit(&llvm);
        let engine = llvm
            .create_jit_execution_engine(inkwell::OptimizationLevel::None)
            .unwrap();
        test_runtime::bind_runtime(&llvm, &engine);
        if let Some(record_fn) = llvm.get_function("hew_test_record") {
            engine.add_global_mapping(&record_fn, record_test_tag as *const () as usize);
        }

        // SAFETY: JIT symbols match the exact signatures emitted by codegen.
        unsafe {
            let on_crash = engine
                .get_function::<OnCrashFn>(&on_crash_sym)
                .expect("JIT on_crash");
            let sys_dispatch = engine
                .get_function::<SysDispatchFn>(&sys_dispatch_sym)
                .expect("JIT sys_dispatch");

            assert_eq!(hew_runtime::scheduler::hew_sched_init(), 0);
            let actor = hew_actor_spawn(std::ptr::null_mut(), 0, None);
            assert!(!actor.is_null());
            let mut state_slot = [0_u64; 32];
            let state_ptr = state_slot.as_mut_ptr().cast::<c_void>();
            let mut exec_ctx = HewExecutionContext {
                actor,
                actor_id: (*actor).id,
                ..HewExecutionContext::default()
            };
            let prev_ctx = set_current_context(&raw mut exec_ctx);
            verify_on_crash_roles(on_crash, state_ptr, level);
            verify_sys_dispatch_roles(&sys_dispatch, &raw mut exec_ctx, state_ptr, level);
            let _ = set_current_context(prev_ctx);
            hew_actor_free(actor);
        }
    }

    #[test]
    fn runtime_variant_roles_survive_enum_tag_permutation_at_o0_and_o2() {
        let (sem, actor_id) = lower_permuted_lifecycle_program();
        let target = physical_target_for_inventory(
            &native_emission_triple(),
            &physical_type_inventory(&sem),
        )
        .unwrap();
        let physical = hew_mir::lower_physical_module(&sem, target)
            .unwrap()
            .module()
            .clone();
        for level in [OptLevel::O0, OptLevel::O2] {
            verify_permuted_lifecycle_at_level(&physical, actor_id, level);
        }
    }
}
