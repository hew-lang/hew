//! Native actor adapters over verified state, message and callable contracts.

use super::suspend::call_value;
use super::*;
use hew_mir::physical::{
    ActorId, ActorIngressAdapter, ActorOperation, SemActor, SemActorField, SemActorHandler,
    SemCoalesceFallback, SemFailureDisplay,
};
use inkwell::types::StructType;

#[path = "physical_actor_ask.rs"]
mod ask;

#[path = "physical_actor_failure.rs"]
mod failure;

#[path = "physical_actor_ingress.rs"]
mod ingress;

pub(super) fn ingress_symbol(adapter: ActorIngressAdapter) -> String {
    format!("hew.actor.{}.ingress.{}", adapter.actor.0, adapter.message)
}
#[path = "physical_actor_lifecycle.rs"]
mod lifecycle;

#[path = "physical_actor_remote.rs"]
mod remote;

#[path = "physical_actor_wait.rs"]
mod wait;

pub(super) fn caller_stamp_type<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
) -> StructType<'ctx> {
    runtime_abi::caller_stamp::RECORD.llvm_type(ctx, target_data)
}

fn sender_stamp<'ctx>(
    ctx: &'ctx Context,
    llvm: &Module<'ctx>,
    builder: &Builder<'ctx>,
    invocation: Option<(PointerValue<'ctx>, PointerValue<'ctx>)>,
) -> CodegenResult<PointerValue<'ctx>> {
    let ptr = ctx.ptr_type(AddressSpace::default());
    let entry = builder
        .get_insert_block()
        .and_then(BasicBlock::get_parent)
        .and_then(FunctionValue::get_first_basic_block)
        .ok_or_else(|| CodegenError::FailClosed("sender stamp lacks entry block".into()))?;
    let stamp = coro::entry_storage(
        ctx,
        entry,
        ctx.struct_type(
            &[
                caller_stamp_type(ctx, &runtime_abi::module_target_data(llvm)).into(),
                ptr.into(),
            ],
            false,
        )
        .into(),
        "sender.stamp",
    )?;
    coro::emit_lifetime_start(ctx, llvm, builder, stamp)?;
    let mut arguments = CallArgs::new();
    let name = match invocation {
        Some((state, metadata)) => {
            arguments.push(state);
            // The stamp holds this pointer until admission copies the snapshot.
            arguments.push(metadata);
            "hew_coro_state_sender"
        }
        None => "hew_local_sender",
    };
    arguments.lend(stamp);
    let parameters = vec![ptr.into(); arguments.values().len()];
    let snapshot =
        get_or_declare_external(llvm, name, ctx.void_type().fn_type(&parameters, false))?;
    arguments.emit(builder, snapshot, "")?;
    Ok(stamp)
}

pub(super) fn symbol(actor: ActorId, suffix: &str) -> String {
    format!("__hew_actor_{}_{}", actor.0, suffix)
}

/// Actor occupancy storage follows its target layout. Physical recipes omit
/// trailing fields whose contents need neither cleanup nor managed traversal.
pub(super) fn state_allocation_size(
    layout: &PhysicalLayout,
    field_count: usize,
) -> CodegenResult<u64> {
    layout
        .size
        .checked_add(
            u64::try_from(field_count).map_err(|_| {
                CodegenError::FailClosed("actor state field count exceeds u64".into())
            })?,
        )
        .ok_or_else(|| CodegenError::FailClosed("actor state allocation size overflow".into()))
}

pub(super) fn state_field_initialized<'ctx>(
    ctx: &'ctx Context,
    builder: &Builder<'ctx>,
    state: PointerValue<'ctx>,
    layout: &PhysicalLayout,
    field: u32,
) -> CodegenResult<PointerValue<'ctx>> {
    let offset = layout
        .size
        .checked_add(u64::from(field))
        .ok_or_else(|| CodegenError::FailClosed("actor state flag offset overflow".into()))?;
    // SAFETY: physical occupancy recipes reserve this tracked field's byte
    // after the target-realized state value.
    unsafe {
        builder.build_gep(
            ctx.i8_type(),
            state,
            &[ctx.i64_type().const_int(offset, false)],
            "actor.state.initialized",
        )
    }
    .llvm_ctx("address actor state initialization flag")
}

pub(super) fn message_symbol(actor: ActorId, message: u32) -> String {
    symbol(actor, &format!("message_{message}_drop"))
}

pub(super) fn message_layout_symbol(actor: ActorId, message: u32) -> String {
    format!("{}_layout", message_symbol(actor, message))
}

pub(super) fn reply_layout_symbol(actor: ActorId, message: u32) -> String {
    format!("{}_layout", reply_symbol(actor, message))
}

pub(super) fn message_layout<'ctx>(
    llvm: &Module<'ctx>,
    actor: ActorId,
    message: u32,
) -> CodegenResult<PointerValue<'ctx>> {
    llvm.get_global(&message_layout_symbol(actor, message))
        .map(|global| global.as_pointer_value())
        .ok_or_else(|| CodegenError::FailClosed("actor request lacks its value descriptor".into()))
}

fn message_release_symbol(actor: ActorId, message: u32) -> String {
    symbol(actor, &format!("message_{message}_release"))
}

/// Whether `handler`'s parameter types contain no transfer provider (`Rc`/`Weak`,
/// closure, trait object, generator, actor call, stream, sink, task, or encoded
/// data). A local non-blocking one-way send of a provider-free payload can never
/// return `TransferPending` or `WouldWait`, so it submits directly without a
/// wait edge or call state machine.
fn handler_is_provider_free(module: &PhysicalModule, handler: &SemActorHandler) -> bool {
    let mut seen = BTreeSet::new();
    handler
        .params
        .iter()
        .all(|ty| ty_is_provider_free(module, ty, &mut seen))
}

fn ty_is_provider_free(
    module: &PhysicalModule,
    ty: &ResolvedTy,
    seen: &mut BTreeSet<ResolvedTy>,
) -> bool {
    if !seen.insert(ty.clone()) {
        return true;
    }
    let Some(row) = module.managed_types.get(ty) else {
        return false;
    };
    use hew_mir::physical::ManagedStorageShape as Shape;
    match &row.shape {
        Shape::Scalar | Shape::Handle(_) | Shape::String | Shape::Bytes => true,
        Shape::Vector { element }
        | Shape::Array { element, .. }
        | Shape::Slice { element }
        | Shape::Set { element } => ty_is_provider_free(module, element, seen),
        Shape::Map { key, value } => {
            ty_is_provider_free(module, key, seen) && ty_is_provider_free(module, value, seen)
        }
        Shape::Aggregate { fields } => fields
            .iter()
            .all(|field| ty_is_provider_free(module, field, seen)),
        Shape::Variant { cases, .. } => cases
            .iter()
            .flatten()
            .all(|field| ty_is_provider_free(module, field, seen)),
        Shape::Callable { .. }
        | Shape::Shared { .. }
        | Shape::Dynamic
        | Shape::Generator { .. }
        | Shape::ActorCall { .. }
        | Shape::Provider { .. } => false,
    }
}

fn message_release<'ctx>(
    module: &Module<'ctx>,
    ctx: &'ctx Context,
    actor: ActorId,
    message: u32,
) -> PointerValue<'ctx> {
    module
        .get_function(&message_release_symbol(actor, message))
        .map_or_else(
            || ctx.ptr_type(AddressSpace::default()).const_null(),
            |function| function.as_global_value().as_pointer_value(),
        )
}

pub(super) fn reply_symbol(actor: ActorId, message: u32) -> String {
    symbol(actor, &format!("reply_{message}_drop"))
}

fn actor_value_release<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    ty: &ResolvedTy,
) -> CodegenResult<PointerValue<'ctx>> {
    let pointer = ctx.ptr_type(AddressSpace::default());
    let action = module
        .actor_recipes
        .get(ty)
        .and_then(|recipe| recipe.destroy);
    match action {
        Some(action)
            if module.releases.suspends(action) || module.releases.raises_fault(action) =>
        {
            let layout = module.target.layout(ty).ok_or_else(|| {
                CodegenError::FailClosed("actor value release lacks layout".into())
            })?;
            Ok(
                release::callback(ctx, target_data, llvm, module, layout, action)?
                    .as_global_value()
                    .as_pointer_value(),
            )
        }
        _ => Ok(pointer.const_null()),
    }
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    /// The fault site of the value the handler returns, where a refused reply
    /// is located. A body with several returns takes the last in source order.
    fn handler_return_site(&self, handler: &SemActorHandler) -> Option<u32> {
        let attribution = self.module.debug.functions.get(&handler.callable)?;
        self.module
            .debug
            .fault_site_id(hew_mir::physical::SemSourceSite {
                file: attribution.file,
                offset: attribution.returned?,
            })
    }

    #[allow(
        clippy::too_many_arguments,
        reason = "reply emission needs the handler ABI and its enclosing cleanup frame"
    )]
    fn emit_actor_reply(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        actor: &SemActor,
        handler: &SemActorHandler,
        output: Option<PointerValue<'ctx>>,
        fault_slot: PointerValue<'ctx>,
        frame: Option<&coro::Frame<'ctx>>,
    ) -> CodegenResult<()> {
        // A void handler replies too: its completion is the unit reply a
        // completion call waits for. The publication completes with no
        // receiver when the message arrived through a one-way mailbox view
        // and carries no channel.
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let complete = self.ctx.append_basic_block(function, "reply.complete");
        let publish = self.ctx.append_basic_block(function, "reply.publish");
        let fault = builder
            .build_load(ptr, fault_slot, "reply.fault")
            .llvm_ctx("inspect handler completion")?
            .into_pointer_value();
        let success = builder
            .build_is_null(fault, "reply.success")
            .llvm_ctx("check successful reply")?;
        builder
            .build_conditional_branch(success, publish, complete)
            .llvm_ctx("publish only an initialized reply")?;
        builder.position_at_end(publish);
        // A `fails` handler submitted one way through a mailbox view has no
        // caller to receive its declared error, so the error becomes this
        // actor's own fault instead of being discarded with the reply.
        if let (Some(display), Some(output)) = (handler.failure_display, output) {
            let reply = self.ctx.append_basic_block(function, "reply.transfer");
            self.emit_unhandled_failure(
                builder, function, actor, handler, output, fault_slot, display, reply, complete,
            )?;
            builder.position_at_end(reply);
        } else if output.is_none() {
            // A unit-returning handler submitted through a one-way mailbox view
            // carries no reply channel and no reply payload to release; skip
            // creating and polling a `HewNativeReply` altogether.
            let get_channel = get_or_declare_external(
                &self.llvm,
                "hew_get_reply_channel",
                ptr.fn_type(&[], false),
            )?;
            let channel =
                call_value(builder, get_channel, &[], "reply.channel")?.into_pointer_value();
            let has_channel = builder
                .build_is_not_null(channel, "reply.has.channel")
                .llvm_ctx("check unit handler reply channel")?;
            let reply = self.ctx.append_basic_block(function, "reply.transfer");
            builder
                .build_conditional_branch(has_channel, reply, complete)
                .llvm_ctx("skip reply operation when one-way handler has no channel")?;
            builder.position_at_end(reply);
        }
        let frame = frame.ok_or_else(|| {
            CodegenError::FailClosed("reply publication lacks its checked continuation".into())
        })?;
        let status = frame.storage(self.ctx, self.ctx.i32_type().into(), "reply.cleanup.status")?;
        builder
            .build_store(status, self.ctx.i32_type().const_zero())
            .llvm_ctx("initialize reply cleanup status")?;
        let values = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: &self.llvm,
            builder,
            value: function,
            fault_sink: Some((fault_slot, status)),
            node_walk: None,
        };
        let layout = self
            .llvm
            .get_global(&reply_layout_symbol(actor.id, handler.message_id))
            .ok_or_else(|| CodegenError::FailClosed("reply lacks canonical value layout".into()))?
            .as_pointer_value();
        let start = get_or_declare_external(
            &self.llvm,
            "hew_actor_reply_start_native",
            ptr.fn_type(&[ptr.into(); 4], false),
        )?;
        let operation = call_value(
            builder,
            start,
            &[
                output.unwrap_or(ptr.const_null()).into(),
                layout.into(),
                frame.state.into(),
                status.into(),
            ],
            "reply.operation",
        )?
        .into_pointer_value();
        let failed = self.ctx.append_basic_block(function, "reply.refused");
        let poll = self.ctx.append_basic_block(function, "reply.poll");
        let refused = builder
            .build_is_null(operation, "reply.not.consumed")
            .llvm_ctx("inspect reply preflight")?;
        builder
            .build_conditional_branch(refused, failed, poll)
            .llvm_ctx("consume reply only after preflight")?;
        builder.position_at_end(failed);
        self.emit_reply_refusal(builder, handler, fault_slot)?;
        if let (Some(output), Some(action)) = (
            output,
            self.module.actor_recipes[&handler.return_ty].destroy,
        ) {
            let target_layout = self
                .module
                .target
                .layout(&handler.return_ty)
                .ok_or_else(|| {
                    CodegenError::FailClosed("reply cleanup lacks target layout".into())
                })?;
            release::slot(&values, frame, output, target_layout, action)?;
        }
        builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish refused reply cleanup")?;
        self.emit_reply_delivery(&values, frame, operation, poll)?;
        builder
            .build_unconditional_branch(complete)
            .llvm_ctx("complete typed reply")?;
        builder.position_at_end(complete);
        Ok(())
    }

    /// Record that the reply exceeded the replying actor's heap limit as this
    /// handler's fault, at its return.
    fn emit_reply_refusal(
        &self,
        builder: &Builder<'ctx>,
        handler: &SemActorHandler,
        fault_slot: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let create_fault = external_fault_new(self.ctx, &self.llvm)?;
        let fault = call_value(
            builder,
            create_fault,
            &[self
                .ctx
                .i32_type()
                .const_int(
                    hew_runtime::internal::types::HEW_TRAP_HEAP_EXCEEDED as u64,
                    false,
                )
                .into()],
            "reply.quota.fault",
        )?;
        if let Some(site) = self.handler_return_site(handler) {
            let sites = control::BodySites::of(&self.llvm, &self.module.debug, handler.callable)
                .expect("a fault site belongs to the body that has it");
            control::attach_fault_site(
                self.ctx,
                &self.llvm,
                builder,
                fault,
                sites.address(self.ctx, builder, site)?,
            )?;
        }
        builder
            .build_store(fault_slot, fault)
            .llvm_ctx("retain failed reply preflight")?;
        Ok(())
    }

    /// Drive a reply operation to its end from block `poll`: wait while the
    /// receiver has no room, then release what the delivery left behind.
    fn emit_reply_delivery(
        &self,
        values: &ValueEmitter<'_, 'ctx>,
        frame: &coro::Frame<'ctx>,
        operation: PointerValue<'ctx>,
        poll: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let builder = values.builder;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let wait = self.ctx.append_basic_block(values.value, "reply.wait");
        let delivered = self.ctx.append_basic_block(values.value, "reply.delivered");
        let invalid = self.ctx.append_basic_block(values.value, "reply.invalid");
        builder.position_at_end(poll);
        let poll_fn = get_or_declare_external(
            &self.llvm,
            "hew_actor_reply_poll_native",
            self.ctx.i32_type().fn_type(&[ptr.into(); 2], false),
        )?;
        let ready = call_value(
            builder,
            poll_fn,
            &[operation.into(), frame.state.into()],
            "reply.status",
        )?
        .into_int_value();
        builder
            .build_switch(
                ready,
                invalid,
                &[
                    (self.ctx.i32_type().const_zero(), wait),
                    (self.ctx.i32_type().const_int(1, false), delivered),
                ],
            )
            .llvm_ctx("route checked reply readiness")?;
        builder.position_at_end(wait);
        frame.suspend(
            self.ctx,
            builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
        )?;
        builder.position_at_end(invalid);
        builder
            .build_unreachable()
            .llvm_ctx("refuse an invalid reply completion")?;
        builder.position_at_end(delivered);
        let take = get_or_declare_external(
            &self.llvm,
            "hew_actor_reply_take_cleanup_native",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let cleanup =
            call_value(builder, take, &[operation.into()], "reply.cleanup")?.into_pointer_value();
        release::drain(values, Some(frame), cleanup)?;
        let free = external_drop(self.ctx, &self.llvm, "hew_actor_reply_free_native")?;
        builder
            .build_call(free, &[operation.into()], "")
            .llvm_ctx("release completed reply publication")?;
        Ok(())
    }

    /// One shared module-level coroutine adapter for a direct (non-resumable)
    /// handler whose reply has to wait for room or a concurrent transfer.
    /// Drives the exact same `HewNativeReply` poll/cleanup/free sequence as
    /// `emit_actor_reply`.
    fn emit_actor_reply_wait_ramp(&self) -> CodegenResult<FunctionValue<'ctx>> {
        let name = "__hew_actor_reply_wait_start";
        if let Some(ramp) = self.llvm.get_function(name) {
            return Ok(ramp);
        }
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let ramp = self.llvm.add_function(
            name,
            ptr.fn_type(&[ptr.into()], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(ramp, "entry"));
        let new_state = get_or_declare_external(
            &self.llvm,
            "hew_actor_coro_state_new",
            ptr.fn_type(&[], false),
        )?;
        let child =
            call_value(&builder, new_state, &[], "reply.wait.invocation")?.into_pointer_value();
        let frame = coro::begin(
            self.ctx,
            self.target_data,
            &self.llvm,
            &builder,
            ramp,
            child,
        )?;
        let fault = builder
            .build_alloca(ptr, "reply.wait.fault")
            .llvm_ctx("allocate reply wait fault")?;
        builder
            .build_store(fault, ptr.const_null())
            .llvm_ctx("initialize reply wait fault")?;
        let status = frame.storage(
            self.ctx,
            self.ctx.i32_type().into(),
            "reply.wait.cleanup.status",
        )?;
        builder
            .build_store(status, self.ctx.i32_type().const_zero())
            .llvm_ctx("initialize reply wait cleanup status")?;
        let values = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: &self.llvm,
            builder: &builder,
            value: ramp,
            fault_sink: Some((fault, status)),
            node_walk: None,
        };
        let operation = ramp.get_nth_param(0).unwrap().into_pointer_value();
        let poll = self.ctx.append_basic_block(ramp, "reply.poll");
        builder
            .build_unconditional_branch(poll)
            .llvm_ctx("enter reply wait poll")?;
        self.emit_reply_delivery(&values, &frame, operation, poll)?;
        let completion = self.ctx.create_builder();
        completion.position_before(
            &frame
                .finish
                .get_terminator()
                .ok_or_else(|| CodegenError::FailClosed("reply wait lacks its branch".into()))?,
        );
        let returned_fault = completion
            .build_load(ptr, fault, "reply.wait.returned.fault")
            .llvm_ctx("read reply wait fault")?;
        let finish = get_or_declare_external(
            &self.llvm,
            "hew_actor_coro_finish",
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        completion
            .build_call(finish, &[child.into(), returned_fault.into()], "")
            .llvm_ctx("finish reply wait invocation")?;
        builder
            .build_unconditional_branch(frame.finish)
            .llvm_ctx("finish reply wait adapter")?;
        Ok(ramp)
    }

    /// Publish a direct (non-resumable) handler's reply without allocating a
    /// `HewCoroState` or coroutine frame on the synchronous fast path. When a
    /// reply must wait for room or a concurrent transfer, hands the pending
    /// `HewNativeReply` to the shared `__hew_actor_reply_wait_start` coroutine.
    #[allow(
        clippy::too_many_arguments,
        reason = "direct reply emission needs the handler ABI, scratch slots and dispatch exit"
    )]
    fn emit_actor_reply_direct(
        &self,
        builder: &Builder<'ctx>,
        dispatch: FunctionValue<'ctx>,
        actor: &SemActor,
        handler: &SemActorHandler,
        output: Option<PointerValue<'ctx>>,
        fault_slot: PointerValue<'ctx>,
        status_slot: PointerValue<'ctx>,
        cleanup_slot: PointerValue<'ctx>,
        done: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let publish = self.ctx.append_basic_block(dispatch, "reply.publish");
        let fault = builder
            .build_load(ptr, fault_slot, "reply.fault")
            .llvm_ctx("inspect direct handler completion")?
            .into_pointer_value();
        let success = builder
            .build_is_null(fault, "reply.success")
            .llvm_ctx("check successful direct reply")?;
        builder
            .build_conditional_branch(success, publish, done)
            .llvm_ctx("publish only an initialized direct reply")?;
        builder.position_at_end(publish);
        if let (Some(display), Some(output)) = (handler.failure_display, output) {
            let reply = self.ctx.append_basic_block(dispatch, "reply.transfer");
            self.emit_unhandled_failure(
                builder, dispatch, actor, handler, output, fault_slot, display, reply, done,
            )?;
            builder.position_at_end(reply);
        }
        builder
            .build_store(status_slot, self.ctx.i32_type().const_zero())
            .llvm_ctx("initialize direct reply status")?;
        builder
            .build_store(cleanup_slot, ptr.const_null())
            .llvm_ctx("initialize direct reply cleanup")?;
        let layout = self
            .llvm
            .get_global(&reply_layout_symbol(actor.id, handler.message_id))
            .ok_or_else(|| CodegenError::FailClosed("reply lacks canonical value layout".into()))?
            .as_pointer_value();
        let direct_fn = get_or_declare_external(
            &self.llvm,
            "hew_actor_reply_direct_native",
            ptr.fn_type(&[ptr.into(); 4], false),
        )?;
        let pending_op = call_value(
            builder,
            direct_fn,
            &[
                output.unwrap_or(ptr.const_null()).into(),
                layout.into(),
                status_slot.into(),
                cleanup_slot.into(),
            ],
            "reply.pending.op",
        )?
        .into_pointer_value();
        let sync = self.ctx.append_basic_block(dispatch, "reply.sync");
        let pending = self.ctx.append_basic_block(dispatch, "reply.pending");
        let is_sync = builder
            .build_is_null(pending_op, "reply.is.sync")
            .llvm_ctx("test synchronous direct reply completion")?;
        builder
            .build_conditional_branch(is_sync, sync, pending)
            .llvm_ctx("branch on direct reply readiness")?;

        // Cold path: reply waits for room or a concurrent transfer.
        builder.position_at_end(pending);
        let wait_ramp = self.emit_actor_reply_wait_ramp()?;
        let handle = call_value(builder, wait_ramp, &[pending_op.into()], "reply.wait.frame")?
            .into_pointer_value();
        let is_done = get_or_declare_external(
            &self.llvm,
            "hew_cont_done",
            self.ctx.bool_type().fn_type(&[ptr.into()], false),
        )?;
        let complete =
            call_value(builder, is_done, &[handle.into()], "reply.wait.done")?.into_int_value();
        let ready = self.ctx.append_basic_block(dispatch, "reply.wait.ready");
        let parked = self.ctx.append_basic_block(dispatch, "reply.wait.parked");
        let finished = builder
            .build_int_compare(
                IntPredicate::NE,
                complete,
                self.ctx.bool_type().const_zero(),
                "reply.wait.complete",
            )
            .llvm_ctx("test reply wait completion")?;
        builder
            .build_conditional_branch(finished, ready, parked)
            .llvm_ctx("select reply wait completion")?;
        builder.position_at_end(parked);
        builder
            .build_return(Some(&handle))
            .llvm_ctx("park strict actor turn on pending reply")?;
        builder.position_at_end(ready);
        let destroy = external_drop(self.ctx, &self.llvm, "hew_cont_destroy")?;
        builder
            .build_call(destroy, &[handle.into()], "")
            .llvm_ctx("destroy completed reply wait adapter")?;
        builder
            .build_return(Some(&ptr.const_null()))
            .llvm_ctx("finish ready reply wait turn")?;

        // Hot path: finished synchronously (delivered, refused, or cancelled).
        builder.position_at_end(sync);
        let status = builder
            .build_load(self.ctx.i32_type(), status_slot, "reply.direct.status")
            .llvm_ctx("read direct reply preflight status")?
            .into_int_value();
        let preflight_ok = builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "reply.preflight.ok",
            )
            .llvm_ctx("check direct reply preflight")?;
        let refused = self.ctx.append_basic_block(dispatch, "reply.refused");
        let settled = self.ctx.append_basic_block(dispatch, "reply.settled");
        builder
            .build_conditional_branch(preflight_ok, settled, refused)
            .llvm_ctx("handle refused direct reply preflight")?;

        let values = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: &self.llvm,
            builder,
            value: dispatch,
            fault_sink: Some((fault_slot, status_slot)),
            node_walk: None,
        };
        builder.position_at_end(refused);
        self.emit_reply_refusal(builder, handler, fault_slot)?;
        if let (Some(output), Some(action)) = (
            output,
            self.module.actor_recipes[&handler.return_ty].destroy,
        ) {
            let target_layout = self
                .module
                .target
                .layout(&handler.return_ty)
                .ok_or_else(|| {
                    CodegenError::FailClosed("reply cleanup lacks target layout".into())
                })?;
            let loaded = builder
                .build_load(
                    llvm_type(self.ctx, &target_layout.repr)?,
                    output,
                    "reply.refused.value",
                )
                .llvm_ctx("load refused direct reply value")?;
            values.destroy_loaded_value(loaded, target_layout, action)?;
        }
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish refused direct reply")?;

        builder.position_at_end(settled);
        let cleanup = builder
            .build_load(ptr, cleanup_slot, "reply.direct.cleanup")
            .llvm_ctx("read direct reply cleanup cursor")?
            .into_pointer_value();
        release::drain(&values, None, cleanup)?;
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish direct reply")?;
        Ok(())
    }

    fn unpack_handler_args(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        handler: &SemActorHandler,
        callable: &PhysicalCallable,
        state: PointerValue<'ctx>,
        payload: PointerValue<'ctx>,
    ) -> CodegenResult<Vec<BasicMetadataValueEnum<'ctx>>> {
        let message_ty = message_type(self.module, self.ctx, handler)?;
        let mut args: Vec<BasicMetadataValueEnum<'ctx>> = vec![state.into()];
        for (index, parameter) in callable.params.iter().skip(1).enumerate() {
            let slot = builder
                .build_struct_gep(message_ty, payload, (index + 1) as u32, "handler.argument")
                .llvm_ctx("address handler argument")?;
            args.push(match parameter.carrier {
                ParamCarrier::Indirect => slot.into(),
                ParamCarrier::Direct => ValueEmitter {
                    module: self.module,
                    target_data: self.target_data,
                    ctx: self.ctx,
                    llvm: &self.llvm,
                    builder,
                    value: function,
                    fault_sink: None,
                    node_walk: None,
                }
                .load_value(slot, self.layout(&parameter.ty)?, "handler.value")?
                .into(),
            });
        }
        Ok(args)
    }

    fn handler_is_direct(&self, handler: &SemActorHandler, callable: &PhysicalCallable) -> bool {
        let reply_release_suspends = self.module.actor_recipes[&handler.return_ty]
            .destroy
            .is_some_and(|action| self.module.releases.suspends(action));
        !callable.is_resumable && handler.stream.is_none() && !reply_release_suspends
    }

    /// Raise a `fails` handler's declared error as this actor's own fault when
    /// the submission carried no reply channel. The caller positions the
    /// builder in the reply-publishing block; on return control reaches
    /// `transfer` for every completion that still owes a reply.
    #[allow(
        clippy::too_many_arguments,
        reason = "one failure raise owns the reply slot, the fault seat and its rendering"
    )]
    fn emit_unhandled_failure(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        actor: &SemActor,
        handler: &SemActorHandler,
        output: PointerValue<'ctx>,
        fault_slot: PointerValue<'ctx>,
        display: SemFailureDisplay,
        transfer: BasicBlock<'ctx>,
        complete: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let values = ValueEmitter {
            module: self.module,
            target_data: self.target_data,
            ctx: self.ctx,
            llvm: &self.llvm,
            builder,
            value: function,
            fault_sink: None,
            node_walk: None,
        };
        let inspect = self.ctx.append_basic_block(function, "reply.oneway");
        let raise = self.ctx.append_basic_block(function, "reply.unhandled");
        let channel =
            get_or_declare_external(&self.llvm, "hew_get_reply_channel", ptr.fn_type(&[], false))?;
        let channel = call_value(builder, channel, &[], "reply.channel")?.into_pointer_value();
        let one_way = builder
            .build_is_null(channel, "reply.oneway.test")
            .llvm_ctx("classify a one-way submission")?;
        builder
            .build_conditional_branch(one_way, inspect, transfer)
            .llvm_ctx("select the one-way completion")?;
        builder.position_at_end(inspect);
        let layout = values.variant_layout(&handler.return_ty)?;
        let object = values.variant_object_ptr(output, layout)?;
        let tag = values.load_variant_tag(object, layout)?;
        let succeeded = builder
            .build_int_compare(
                IntPredicate::EQ,
                tag,
                tag.get_type().const_zero(),
                "reply.declared.ok",
            )
            .llvm_ctx("classify the declared handler outcome")?;
        builder
            .build_conditional_branch(succeeded, transfer, raise)
            .llvm_ctx("raise only a declared failure")?;
        builder.position_at_end(raise);
        let payload_ty = llvm_type(self.ctx, &layout.variants[1].repr)?.into_struct_type();
        let payload = builder
            .build_load(
                payload_ty,
                values.variant_payload_ptr(object, layout)?,
                "reply.declared.payload",
            )
            .llvm_ctx("read the declared failure payload")?
            .into_struct_value();
        let error = builder
            .build_extract_value(payload, 0, "reply.declared.error")
            .llvm_ctx("take the declared failure")?;
        // `Identity` means the error is already its text and stays owned by the
        // reply; a rendered error is a fresh string this block owns.
        let (text, release_text, drop_reply) = match display {
            SemFailureDisplay::Identity => (error.into_pointer_value(), false, true),
            SemFailureDisplay::Callable(id) => {
                let render = callable(self.module, id)?;
                let parameter = render.params.first().ok_or_else(|| {
                    CodegenError::FailClosed("declared failure Display takes no receiver".into())
                })?;
                let out = builder
                    .build_alloca(ptr, "reply.declared.text")
                    .llvm_ctx("allocate the rendered failure")?;
                let argument: BasicMetadataValueEnum<'ctx> = match parameter.carrier {
                    ParamCarrier::Direct => error.into(),
                    ParamCarrier::Indirect => {
                        let slot = builder
                            .build_alloca(
                                llvm_type(self.ctx, &self.layout(&parameter.ty)?.repr)?,
                                "reply.declared.arg",
                            )
                            .llvm_ctx("allocate the failure Display argument")?;
                        builder
                            .build_store(slot, error)
                            .llvm_ctx("place the failure Display argument")?;
                        slot.into()
                    }
                };
                builder
                    .build_call(
                        self.functions[&id],
                        &[argument, out.into(), fault_slot.into()],
                        "reply.render",
                    )
                    .llvm_ctx("render the declared failure")?;
                let rendered = builder
                    .build_load(ptr, out, "reply.declared.rendered")
                    .llvm_ctx("take the rendered failure")?
                    .into_pointer_value();
                // A consuming renderer took the payload with it; only a
                // borrowing one leaves the reply for its own drop glue.
                let borrows = !matches!(
                    parameter.passing,
                    hew_mir::physical::SemParamPassing::Consume
                );
                (rendered, true, borrows)
            }
        };
        // A renderer that faulted owns the diagnostic; its fault is already in
        // the seat and the rendered text was never produced.
        let rendered = self.ctx.append_basic_block(function, "reply.rendered");
        let faulted = builder
            .build_load(ptr, fault_slot, "reply.render.fault")
            .llvm_ctx("inspect the renderer's completion")?
            .into_pointer_value();
        let clean = builder
            .build_is_null(faulted, "reply.render.clean")
            .llvm_ctx("check the renderer's completion")?;
        let discard = self.ctx.append_basic_block(function, "reply.discard");
        builder
            .build_conditional_branch(clean, rendered, discard)
            .llvm_ctx("keep the first fault")?;
        builder.position_at_end(rendered);
        let create = get_or_declare_external(
            &self.llvm,
            "hew_fault_new_unhandled_failure",
            ptr.fn_type(&[ptr.into()], false),
        )?;
        let raised = call_value(builder, create, &[text.into()], "reply.unhandled.fault")?;
        builder
            .build_store(fault_slot, raised)
            .llvm_ctx("retain the unhandled failure")?;
        if release_text {
            let release = external_drop(self.ctx, &self.llvm, "hew_string_drop_managed")?;
            builder
                .build_call(release, &[text.into()], "")
                .llvm_ctx("release the rendered failure")?;
        }
        builder
            .build_unconditional_branch(discard)
            .llvm_ctx("discard the unreplied outcome")?;
        builder.position_at_end(discard);
        if drop_reply {
            if let Some(glue) = self
                .llvm
                .get_function(&reply_symbol(actor.id, handler.message_id))
            {
                builder
                    .build_call(glue, &[output.into()], "")
                    .llvm_ctx("destroy the unreplied outcome")?;
            }
        }
        builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish the unreplied completion")?;
        Ok(())
    }
}

/// One runtime submission status as the i32 generated code compares against.
pub(super) fn submit_status(
    ctx: &Context,
    status: hew_runtime::actor_native::HewSubmitStatus,
) -> IntValue<'_> {
    ctx.i32_type().const_int(status as i32 as u64, true)
}

/// `HewNativePeriodicHandler`: the handler's message id and its interval.
fn periodic_handler_type<'ctx>(ctx: &'ctx Context, target_data: &TargetData) -> StructType<'ctx> {
    runtime_abi::native_periodic_handler::RECORD.llvm_type(ctx, target_data)
}

pub(super) fn message_type<'ctx>(
    module: &PhysicalModule,
    ctx: &'ctx Context,
    handler: &SemActorHandler,
) -> CodegenResult<StructType<'ctx>> {
    let mut fields = vec![ctx.i8_type().into()];
    for ty in &handler.params {
        fields.push(llvm_type(
            ctx,
            &module
                .target
                .layout(ty)
                .ok_or_else(|| {
                    CodegenError::FailClosed("actor message field lacks its target layout".into())
                })?
                .repr,
        )?);
    }
    Ok(ctx.struct_type(&fields, false))
}

pub(super) fn initialize_message_occupancy<'ctx>(
    module: &PhysicalModule,
    ctx: &'ctx Context,
    builder: &Builder<'ctx>,
    handler: &SemActorHandler,
    payload: PointerValue<'ctx>,
) -> CodegenResult<()> {
    if module.actor_message_tracks_occupancy(handler) {
        builder
            .build_store(payload, ctx.i8_type().const_int(1, false))
            .llvm_ctx("initialize request ownership")?;
    }
    Ok(())
}

pub(super) fn allocate<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    builder: &Builder<'ctx>,
    size: u64,
) -> CodegenResult<PointerValue<'ctx>> {
    let size_ty = ctx.ptr_sized_int_type(target_data, None);
    let allocate = get_or_declare_external(
        llvm,
        "hew_actor_payload_alloc",
        ctx.ptr_type(AddressSpace::default())
            .fn_type(&[size_ty.into()], false),
    )?;
    builder
        .build_call(
            allocate,
            &[size_ty.const_int(size, false).into()],
            "actor.allocate",
        )
        .llvm_ctx("allocate actor wrapper")?
        .try_as_basic_value()
        .basic()
        .map(BasicValueEnum::into_pointer_value)
        .ok_or_else(|| CodegenError::FailClosed("actor allocation returned void".into()))
}

impl<'ctx> ModuleEmitter<'ctx, '_> {
    fn needs_process_runtime(&self) -> bool {
        // A patch may bring in anything, and has no entry to start it from.
        self.replaceable
            || !self.module.actors.is_empty()
            || self.module.resources.iter().any(|resource| {
                matches!(resource.release, hew_mir::physical::ResourceRelease::Sink)
            })
            || self.module.functions.iter().flat_map(|function| &function.blocks).any(|block| {
                if block.operations().any(|op| matches!(op, PhysicalOp::TaskSpawn { .. } | PhysicalOp::TaskInvoke { .. })) {
                    return true;
                }
                match &block.terminator {
                    PhysicalTerminator::NativeIo { .. }
                | PhysicalTerminator::SemaphoreAcquire { .. } | PhysicalTerminator::ServiceAcquire { .. }
                    | PhysicalTerminator::Offload { .. }
                    // Content-backed stream operations offload producer work
                    // through the installed runtime's blocking pool.
                    | PhysicalTerminator::StreamNext { park: true, .. }
                    | PhysicalTerminator::StreamSend { .. } => true,
                    PhysicalTerminator::ExternCall { runtime_capability, .. } => runtime_capability.is_some(),
                    PhysicalTerminator::RuntimeCall { action, .. } => action.family.runtime_capability().is_some(),
                    _ => false,
                }
            })
    }

    /// Whether ending `main` early runs code of the program: a deferred action
    /// or the release of a resource.
    fn has_cleanup(&self) -> bool {
        use hew_mir::physical::ResourceRelease;
        self.module.resources.iter().any(|resource| {
            matches!(
                resource.release,
                ResourceRelease::RecordClose { .. }
                    | ResourceRelease::OpaqueClose { .. }
                    | ResourceRelease::Nominal { .. }
            )
        }) || self
            .module
            .functions
            .iter()
            .flat_map(|function| &function.blocks)
            .any(|block| {
                block
                    .operations()
                    .any(|op| matches!(op, PhysicalOp::RegisterDefer { .. }))
            })
    }

    /// Name every actor type and handler for the profiler before the root
    /// runs: `hew_actor_register_type` keys the dispatch function to the
    /// actor's name and `hew_register_handler_name` keys each message id to
    /// `Actor.handler`, so the dashboard, pprof export and observe scrape
    /// report source names instead of addresses. A `#[background]` type is
    /// marked with `hew_actor_register_background`, before any actor of it is
    /// constructed.
    pub(super) fn emit_actor_observe_registration(
        &self,
        builder: &Builder<'ctx>,
        source_name: fn(&str) -> String,
    ) -> CodegenResult<()> {
        if self.module.actors.is_empty() {
            return Ok(());
        }
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let i32_ty = self.ctx.i32_type();
        let register_type = get_or_declare_external(
            &self.llvm,
            "hew_actor_register_type",
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        let register_handler = get_or_declare_external(
            &self.llvm,
            "hew_register_handler_name",
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), i32_ty.into(), ptr.into()], false),
        )?;
        for actor in &self.module.actors {
            let ResolvedTy::Named { head, .. } = &actor.handle_ty else {
                return Err(CodegenError::FailClosed(format!(
                    "actor {} has a handle type without a name: {}",
                    actor.id.0, actor.handle_ty
                )));
            };
            let name = &source_name(head.registry_key());
            let dispatch = self
                .llvm
                .get_function(&symbol(actor.id, "dispatch"))
                .ok_or_else(|| {
                    CodegenError::FailClosed(format!("actor `{name}` lacks its dispatch function"))
                })?
                .as_global_value()
                .as_pointer_value();
            let type_name =
                c_string_literal(self.ctx, &self.llvm, name, &symbol(actor.id, "type_name"));
            builder
                .build_call(register_type, &[dispatch.into(), type_name.into()], "")
                .llvm_ctx("register the actor type name")?;
            if actor.is_background {
                let register_background = get_or_declare_external(
                    &self.llvm,
                    "hew_actor_register_background",
                    self.ctx.void_type().fn_type(&[ptr.into()], false),
                )?;
                builder
                    .build_call(register_background, &[dispatch.into()], "")
                    .llvm_ctx("register the background actor type")?;
            }
            for handler in &actor.handlers {
                let handler_name = c_string_literal(
                    self.ctx,
                    &self.llvm,
                    &format!("{name}.{}", handler.name),
                    &symbol(actor.id, &format!("message_{}_name", handler.message_id)),
                );
                let message_id = i32_ty.const_int(u64::from(handler.message_id), false);
                builder
                    .build_call(
                        register_handler,
                        &[dispatch.into(), message_id.into(), handler_name.into()],
                        "",
                    )
                    .llvm_ctx("register the actor handler name")?;
            }
        }
        Ok(())
    }

    pub(super) fn emit_process_runtime_start(
        &self,
        builder: &Builder<'ctx>,
        wrapper: FunctionValue<'ctx>,
    ) -> CodegenResult<()> {
        if !self.needs_process_runtime() {
            // A termination signal still has to run the cleanup of `main`. A
            // WASI module receives none.
            if self.has_cleanup() && !self.module.target.triple.starts_with("wasm32") {
                let start = get_or_declare_external(
                    &self.llvm,
                    "hew_main_signals_start",
                    self.ctx.void_type().fn_type(&[], false),
                )?;
                builder
                    .build_call(start, &[], "")
                    .llvm_ctx("start the reaction to termination signals")?;
            }
            return Ok(());
        }
        let start = get_or_declare_external(
            &self.llvm,
            "hew_sched_init",
            self.ctx.i32_type().fn_type(&[], false),
        )?;
        let status = builder
            .build_call(start, &[], "runtime.start")
            .llvm_ctx("start required process runtime")?
            .try_as_basic_value()
            .basic()
            .unwrap()
            .into_int_value();
        let ready = self.ctx.append_basic_block(wrapper, "runtime.ready");
        let failed = self.ctx.append_basic_block(wrapper, "runtime.failed");
        let ok = builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "runtime.ok",
            )
            .llvm_ctx("check required runtime startup")?;
        builder
            .build_conditional_branch(ok, ready, failed)
            .llvm_ctx("enter source root after runtime startup")?;
        builder.position_at_end(failed);
        builder
            .build_return(Some(&status))
            .llvm_ctx("return runtime startup failure")?;
        builder.position_at_end(ready);
        Ok(())
    }

    pub(super) fn emit_process_runtime_finish(
        &self,
        builder: &Builder<'ctx>,
        status: IntValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        if !self.needs_process_runtime() {
            // No actors, spawns or other process-runtime dependency: skip
            // `hew_native_runtime_finish` (it would pull in the scheduler for
            // a program that never needs it), but the returned status is
            // still this program's process exit code, so it still needs the
            // portable byte rule (HEW-SPEC-2026 5.8; see
            // `exit_status::to_process_exit_byte`'s doc for why every native
            // `main`-return path applies it, not only `exit()`).
            let byte_status = get_or_declare_external(
                &self.llvm,
                "hew_process_exit_byte",
                self.ctx
                    .i32_type()
                    .fn_type(&[self.ctx.i32_type().into()], false),
            )?;
            return builder
                .build_call(byte_status, &[status.into()], "runtime.exit_byte")
                .llvm_ctx("apply the portable exit-status byte rule")?
                .try_as_basic_value()
                .basic()
                .map(BasicValueEnum::into_int_value)
                .ok_or_else(|| CodegenError::FailClosed("exit byte rule returned void".into()));
        }
        let finish = get_or_declare_external(
            &self.llvm,
            "hew_native_runtime_finish",
            self.ctx
                .i32_type()
                .fn_type(&[self.ctx.i32_type().into()], false),
        )?;
        builder
            .build_call(finish, &[status.into()], "runtime.finish")
            .llvm_ctx("drain work and finish process runtime")?
            .try_as_basic_value()
            .basic()
            .map(BasicValueEnum::into_int_value)
            .ok_or_else(|| CodegenError::FailClosed("runtime finish returned void".into()))
    }

    pub(super) fn emit_actor_descriptors(&self) -> CodegenResult<()> {
        for actor in &self.module.actors {
            self.emit_actor_state_callbacks(actor)?;
            for handler in &actor.handlers {
                self.emit_actor_message_drop(actor, handler)?;
                if let Some(recipe) = self.module.actor_recipes.get(&handler.return_ty) {
                    self.emit_value_descriptor(
                        &reply_layout_symbol(actor.id, handler.message_id),
                        recipe,
                    )?;
                    if let Some(action) = recipe.destroy {
                        let layout =
                            self.module
                                .target
                                .layout(&handler.return_ty)
                                .ok_or_else(|| {
                                    CodegenError::FailClosed("reply lacks its exact layout".into())
                                })?;
                        self.emit_value_drop_callback(
                            &reply_symbol(actor.id, handler.message_id),
                            layout,
                            action,
                        )?;
                    }
                }
            }
            self.emit_actor_dispatch(actor)?;
            if actor.coalesce.is_some() {
                self.emit_actor_coalesce_match(actor)?;
            }
            if actor.crash.is_some() {
                self.emit_actor_crash(actor)?;
            }
            self.emit_actor_sys_dispatch(actor)?;
            if !actor.stop.is_empty() {
                self.emit_actor_stop_release(actor)?;
            }
        }
        self.emit_supervisor_descriptors()
    }

    /// `#[on(stop)]` hooks run in lexical order on the live state after a
    /// cooperative stop, as a resumable release continuation terminal cleanup
    /// drives before the state release, so a hook may suspend. The first fault
    /// ends the sequence and becomes the actor's retained lifecycle diagnostic.
    fn emit_actor_stop_release(&self, actor: &SemActor) -> CodegenResult<()> {
        release::custom(
            self.ctx,
            self.target_data,
            &self.llvm,
            self.module,
            &symbol(actor.id, "stop_release"),
            |values, frame, state| {
                let builder = values.builder;
                let (fault, status) = values.fault_sink.ok_or_else(|| {
                    CodegenError::FailClosed("stop sequence lacks its fault slot".into())
                })?;
                let done = self.ctx.append_basic_block(values.value, "stop.done");
                for hook in &actor.stop {
                    // The release entry cleared the fault slot, and a fault
                    // ends the sequence, so every hook starts with it empty.
                    let args = [state.into(), fault.into()];
                    let hook_status = if callable(self.module, *hook)?.is_resumable {
                        suspend::invoke_child(
                            self.ctx,
                            &self.llvm,
                            builder,
                            values.value,
                            frame,
                            self.ramps[hook],
                            &args,
                        )?
                    } else {
                        call_value(builder, self.functions[hook], &args, "stop.hook.status")?
                            .into_int_value()
                    };
                    let next = self.ctx.append_basic_block(values.value, "stop.next");
                    let failed = self.ctx.append_basic_block(values.value, "stop.failed");
                    let ok = builder
                        .build_int_compare(
                            IntPredicate::EQ,
                            hook_status,
                            self.ctx.i32_type().const_zero(),
                            "stop.hook.ok",
                        )
                        .llvm_ctx("check stop hook outcome")?;
                    builder
                        .build_conditional_branch(ok, next, failed)
                        .llvm_ctx("continue stop hook sequence")?;
                    builder.position_at_end(failed);
                    builder
                        .build_store(status, hook_status)
                        .llvm_ctx("retain stop hook failure")?;
                    builder
                        .build_unconditional_branch(done)
                        .llvm_ctx("end stop hooks at the first fault")?;
                    builder.position_at_end(next);
                }
                builder
                    .build_unconditional_branch(done)
                    .llvm_ctx("finish stop hooks")?;
                builder.position_at_end(done);
                Ok(())
            },
        )?;
        Ok(())
    }

    fn emit_actor_state_callbacks(&self, actor: &SemActor) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let recipe = self
            .module
            .actor_recipes
            .get(&actor.state_ty)
            .ok_or_else(|| CodegenError::FailClosed("actor state lacks its value recipe".into()))?;
        let layout = self
            .module
            .target
            .layout(&actor.state_ty)
            .ok_or_else(|| CodegenError::FailClosed("actor state lacks its layout".into()))?;
        let drop = self.llvm.add_function(
            &symbol(actor.id, "state_drop"),
            self.ctx.void_type().fn_type(&[ptr.into()], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(drop, "entry"));
        if recipe.destroy.is_some() {
            let state = drop.get_first_param().unwrap().into_pointer_value();
            let state_repr = llvm_type(self.ctx, &layout.repr)?.into_struct_type();
            // The terminal sequence releases initialized fields in reverse
            // declaration order. A consuming handler clears its field's
            // persistent bit before the call, so a faulting call cannot make
            // teardown read or release the transferred value again.
            let record = crate::physical::glue_fault_record(self.ctx, &builder)?;
            for index in hew_mir::physical::release_field_indices(actor.fields.len()) {
                let field = &actor.fields[index];
                let Some(action) = self.module.actor_recipes[&field.ty].destroy else {
                    continue;
                };
                let index = u32::try_from(index)
                    .map_err(|_| CodegenError::FailClosed("actor field exceeds u32".into()))?;
                let flag = state_field_initialized(self.ctx, &builder, state, layout, index)?;
                let initialized = builder
                    .build_load(self.ctx.bool_type(), flag, "actor.state.field.initialized")
                    .llvm_ctx("read actor state initialization flag")?
                    .into_int_value();
                let release = self.ctx.append_basic_block(drop, "actor.state.release");
                let next = self.ctx.append_basic_block(drop, "actor.state.next");
                let present = builder
                    .build_int_compare(
                        IntPredicate::NE,
                        initialized,
                        self.ctx.bool_type().const_zero(),
                        "actor.state.field.present",
                    )
                    .llvm_ctx("test actor state field initialization")?;
                builder
                    .build_conditional_branch(present, release, next)
                    .llvm_ctx("skip absent actor state field")?;
                builder.position_at_end(release);
                builder
                    .build_store(flag, self.ctx.bool_type().const_zero())
                    .llvm_ctx("consume actor state field initialization")?;
                let slot = builder
                    .build_struct_gep(state_repr, state, index, "actor.state.field")
                    .llvm_ctx("address initialized actor state field")?;
                let field_layout = self.module.target.layout(&field.ty).ok_or_else(|| {
                    CodegenError::FailClosed("actor state field lacks its layout".into())
                })?;
                let loaded = builder
                    .build_load(
                        llvm_type(self.ctx, &field_layout.repr)?,
                        slot,
                        "actor.state.field.value",
                    )
                    .llvm_ctx("load initialized actor state field")?;
                ValueEmitter {
                    module: self.module,
                    target_data: self.target_data,
                    ctx: self.ctx,
                    llvm: &self.llvm,
                    builder: &builder,
                    value: drop,
                    fault_sink: Some(record),
                    node_walk: None,
                }
                .destroy_loaded_value(loaded, field_layout, action)?;
                builder
                    .build_unconditional_branch(next)
                    .llvm_ctx("finish actor state field release")?;
                builder.position_at_end(next);
            }
            crate::physical::raise_glue_fault_record(self.ctx, &self.llvm, &builder, drop, record)?;
        }
        builder
            .build_return(None)
            .llvm_ctx("finish actor state destruction")?;
        if recipe.destroy.is_some_and(|action| {
            self.module.releases.suspends(action) || self.module.releases.raises_fault(action)
        }) {
            self.emit_actor_state_release(actor, layout)?;
        }
        // The descriptor describes source payload fields. Initialization bytes
        // remain runtime wrapper storage; these existing callbacks consume only
        // present fields and are also used by terminal actor cleanup.
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let descriptor_ty = value_descriptor_type(self.ctx, target);
        let descriptor =
            self.llvm
                .add_global(descriptor_ty, None, &symbol(actor.id, "state_layout"));
        descriptor.set_linkage(Linkage::Internal);
        descriptor.set_constant(true);
        let release = self
            .llvm
            .get_function(&symbol(actor.id, "state_release"))
            .map_or(ptr.const_null(), |function| {
                function.as_global_value().as_pointer_value()
            });
        descriptor.set_initializer(
            &runtime_abi::value_layout::RECORD.constant(
                descriptor_ty,
                &[
                    (
                        runtime_abi::value_layout::SIZE,
                        size_ty.const_int(layout.size, false).into(),
                    ),
                    (
                        runtime_abi::value_layout::ALIGN,
                        size_ty.const_int(u64::from(layout.align), false).into(),
                    ),
                    (
                        runtime_abi::value_layout::OWNERSHIP_KIND,
                        self.ctx
                            .i8_type()
                            .const_int(HewTypeOwnershipKind::LayoutManaged as u64, false)
                            .into(),
                    ),
                    (
                        runtime_abi::value_layout::RELEASE_FLAGS,
                        self.ctx.i8_type().const_zero().into(),
                    ),
                    (runtime_abi::value_layout::CLONE_FN, ptr.const_null().into()),
                    (
                        runtime_abi::value_layout::DROP_FN,
                        drop.as_global_value().as_pointer_value().into(),
                    ),
                    (runtime_abi::value_layout::RELEASE_START, release.into()),
                    (
                        runtime_abi::value_layout::CODE_OWNER,
                        self.code_owner().into(),
                    ),
                    (
                        runtime_abi::value_layout::MANAGED,
                        self.emit_actor_state_managed(actor, layout)?.into(),
                    ),
                ],
            ),
        );
        Ok(())
    }

    /// The terminal release continuation for state whose release can suspend
    /// or fail. Like `state_drop`, it releases only the initialized seats: a
    /// seat a faulting handler consumed holds nothing to release.
    fn emit_actor_state_release(
        &self,
        actor: &SemActor,
        layout: &PhysicalLayout,
    ) -> CodegenResult<()> {
        let state_repr = llvm_type(self.ctx, &layout.repr)?.into_struct_type();
        release::custom(
            self.ctx,
            self.target_data,
            &self.llvm,
            self.module,
            &symbol(actor.id, "state_release"),
            |values, frame, state| {
                let builder = values.builder;
                for index in hew_mir::physical::release_field_indices(actor.fields.len()) {
                    let field = &actor.fields[index];
                    let Some(action) = self.module.actor_recipes[&field.ty].destroy else {
                        continue;
                    };
                    let index = u32::try_from(index)
                        .map_err(|_| CodegenError::FailClosed("actor field exceeds u32".into()))?;
                    let flag = state_field_initialized(self.ctx, builder, state, layout, index)?;
                    let initialized = builder
                        .build_load(self.ctx.bool_type(), flag, "actor.state.field.initialized")
                        .llvm_ctx("read actor state initialization flag")?
                        .into_int_value();
                    let release = self
                        .ctx
                        .append_basic_block(values.value, "actor.state.release");
                    let next = self
                        .ctx
                        .append_basic_block(values.value, "actor.state.next");
                    builder
                        .build_conditional_branch(initialized, release, next)
                        .llvm_ctx("skip absent actor state field")?;
                    builder.position_at_end(release);
                    builder
                        .build_store(flag, self.ctx.bool_type().const_zero())
                        .llvm_ctx("consume actor state field initialization")?;
                    let slot = builder
                        .build_struct_gep(state_repr, state, index, "actor.state.field")
                        .llvm_ctx("address initialized actor state field")?;
                    let field_layout = self.module.target.layout(&field.ty).ok_or_else(|| {
                        CodegenError::FailClosed("actor state field lacks its layout".into())
                    })?;
                    release::slot(values, frame, slot, field_layout, action)?;
                    builder
                        .build_unconditional_branch(next)
                        .llvm_ctx("finish actor state field release")?;
                    builder.position_at_end(next);
                }
                Ok(())
            },
        )?;
        Ok(())
    }

    fn emit_actor_message_drop(
        &self,
        actor: &SemActor,
        handler: &SemActorHandler,
    ) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let message_ty = message_type(self.module, self.ctx, handler)?;
        if handler.params.iter().any(|ty| {
            self.module.actor_recipes[ty].destroy.is_some_and(|action| {
                self.module.releases.suspends(action) || self.module.releases.raises_fault(action)
            })
        }) {
            release::custom(
                self.ctx,
                self.target_data,
                &self.llvm,
                self.module,
                &message_release_symbol(actor.id, handler.message_id),
                |values, frame, payload| {
                    let builder = values.builder;
                    let function = values.value;
                    let active = builder
                        .build_load(self.ctx.i8_type(), payload, "message.active")
                        .llvm_ctx("read queued payload ownership")?
                        .into_int_value();
                    let live = builder
                        .build_int_compare(
                            IntPredicate::NE,
                            active,
                            self.ctx.i8_type().const_zero(),
                            "message.live",
                        )
                        .llvm_ctx("test queued payload ownership")?;
                    let owned = self
                        .ctx
                        .append_basic_block(function, "message.release.owned");
                    let done = self
                        .ctx
                        .append_basic_block(function, "message.release.done");
                    builder
                        .build_conditional_branch(live, owned, done)
                        .llvm_ctx("release only retained payload fields")?;
                    builder.position_at_end(owned);
                    builder
                        .build_store(payload, self.ctx.i8_type().const_zero())
                        .llvm_ctx("consume queued payload ownership")?;
                    for index in hew_mir::physical::release_field_indices(handler.params.len()) {
                        let ty = &handler.params[index];
                        if let Some(action) = self.module.actor_recipes[ty].destroy {
                            let field = builder
                                .build_struct_gep(
                                    message_ty,
                                    payload,
                                    (index + 1) as u32,
                                    "message.field",
                                )
                                .llvm_ctx("address queued payload owner")?;
                            let layout = self.module.target.layout(ty).ok_or_else(|| {
                                CodegenError::FailClosed("queued payload owner lacks layout".into())
                            })?;
                            release::slot(values, frame, field, layout, action)?;
                        }
                    }
                    builder
                        .build_unconditional_branch(done)
                        .llvm_ctx("complete queued payload release")?;
                    builder.position_at_end(done);
                    Ok(())
                },
            )?;
        }
        let function = self.llvm.add_function(
            &message_symbol(actor.id, handler.message_id),
            self.ctx.void_type().fn_type(&[ptr.into()], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(function, "entry"));
        let payload = function.get_first_param().unwrap().into_pointer_value();
        if self.module.actor_message_tracks_occupancy(handler) {
            let active = builder
                .build_load(self.ctx.i8_type(), payload, "message.active")
                .llvm_ctx("read message ownership")?
                .into_int_value();
            let destroy = self.ctx.append_basic_block(function, "destroy");
            let done = self.ctx.append_basic_block(function, "done");
            let live = builder
                .build_int_compare(
                    IntPredicate::NE,
                    active,
                    self.ctx.i8_type().const_zero(),
                    "message.live",
                )
                .llvm_ctx("test queued message owner")?;
            builder
                .build_conditional_branch(live, destroy, done)
                .llvm_ctx("drop only unconsumed message payload")?;
            builder.position_at_end(destroy);
            builder
                .build_store(payload, self.ctx.i8_type().const_zero())
                .llvm_ctx("consume queued message owner")?;
            for index in hew_mir::physical::release_field_indices(handler.params.len()) {
                let ty = &handler.params[index];
                let recipe = &self.module.actor_recipes[ty];
                if let Some(action) = recipe.destroy {
                    let layout = self.module.target.layout(ty).ok_or_else(|| {
                        CodegenError::FailClosed("message drop lacks field layout".into())
                    })?;
                    let slot = builder
                        .build_struct_gep(
                            message_ty,
                            payload,
                            u32::try_from(index + 1).map_err(|_| {
                                CodegenError::FailClosed("message field index exceeds u32".into())
                            })?,
                            "message.field",
                        )
                        .llvm_ctx("address queued field")?;
                    let loaded = builder
                        .build_load(llvm_type(self.ctx, &layout.repr)?, slot, "message.value")
                        .llvm_ctx("load queued field")?;
                    ValueEmitter {
                        module: self.module,
                        target_data: self.target_data,
                        ctx: self.ctx,
                        llvm: &self.llvm,
                        builder: &builder,
                        value: function,
                        fault_sink: None,
                        node_walk: None,
                    }
                    .destroy_loaded_value(loaded, layout, action)?;
                }
            }
            builder
                .build_unconditional_branch(done)
                .llvm_ctx("finish queued message destruction")?;
            builder.position_at_end(done);
        }
        builder
            .build_return(None)
            .llvm_ctx("return from queued message drop")?;
        let target = self.target_data;
        let size = self.ctx.ptr_sized_int_type(target, None);
        let descriptor_ty = value_descriptor_type(self.ctx, target);
        let descriptor = self.llvm.add_global(
            descriptor_ty,
            None,
            &message_layout_symbol(actor.id, handler.message_id),
        );
        descriptor.set_linkage(Linkage::Internal);
        descriptor.set_constant(true);
        let managed = self.emit_actor_message_managed(actor, handler, message_ty)?;
        let message_transfer_inert = handler.params.iter().all(|ty| {
            self.module
                .managed_types
                .get(ty)
                .is_some_and(|row| row.transfer_inert_unbudgeted)
        });
        let release_flags = if message_transfer_inert {
            hew_cabi::value::HewValueLayout::TRANSFER_INERT_UNBUDGETED
        } else {
            0
        };
        descriptor.set_initializer(
            &runtime_abi::value_layout::RECORD.constant(
                descriptor_ty,
                &[
                    (
                        runtime_abi::value_layout::SIZE,
                        size.const_int(target.get_abi_size(&message_ty), false)
                            .into(),
                    ),
                    (
                        runtime_abi::value_layout::ALIGN,
                        size.const_int(u64::from(target.get_abi_alignment(&message_ty)), false)
                            .into(),
                    ),
                    (
                        runtime_abi::value_layout::OWNERSHIP_KIND,
                        self.ctx
                            .i8_type()
                            .const_int(HewTypeOwnershipKind::LayoutManaged as u64, false)
                            .into(),
                    ),
                    (
                        runtime_abi::value_layout::RELEASE_FLAGS,
                        self.ctx
                            .i8_type()
                            .const_int(u64::from(release_flags), false)
                            .into(),
                    ),
                    (runtime_abi::value_layout::CLONE_FN, ptr.const_null().into()),
                    (
                        runtime_abi::value_layout::DROP_FN,
                        function.as_global_value().as_pointer_value().into(),
                    ),
                    (
                        runtime_abi::value_layout::RELEASE_START,
                        message_release(&self.llvm, self.ctx, actor.id, handler.message_id).into(),
                    ),
                    (
                        runtime_abi::value_layout::CODE_OWNER,
                        self.code_owner().into(),
                    ),
                    (runtime_abi::value_layout::MANAGED, managed.into()),
                ],
            ),
        );
        Ok(())
    }

    /// Exact equality of the checked key on two requests of the same handler.
    /// An unkeyed handler never supersedes a queued request.
    fn emit_actor_coalesce_match(&self, actor: &SemActor) -> CodegenResult<()> {
        let coalesce = actor
            .coalesce
            .as_ref()
            .ok_or_else(|| CodegenError::FailClosed("actor lacks its coalesce contract".into()))?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let i32_ty = self.ctx.i32_type();
        let key_fn = self.llvm.add_function(
            &symbol(actor.id, "coalesce_same_key"),
            i32_ty.fn_type(&[i32_ty.into(), ptr.into(), ptr.into()], false),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        let entry = self.ctx.append_basic_block(key_fn, "entry");
        let unkeyed = self.ctx.append_basic_block(key_fn, "unkeyed");
        builder.position_at_end(entry);
        let message = key_fn.get_nth_param(0).unwrap().into_int_value();
        let queued = key_fn.get_nth_param(1).unwrap().into_pointer_value();
        let incoming = key_fn.get_nth_param(2).unwrap().into_pointer_value();

        let mut cases = Vec::with_capacity(coalesce.keys.len());
        for key in &coalesce.keys {
            cases.push((
                i32_ty.const_int(u64::from(key.message), false),
                self.ctx
                    .append_basic_block(key_fn, &format!("message_{}", key.message)),
            ));
        }
        builder
            .build_switch(message, unkeyed, &cases)
            .llvm_ctx("select the coalesce key projection")?;

        for (key, (_, block)) in coalesce.keys.iter().zip(&cases) {
            builder.position_at_end(*block);
            let handler = actor
                .handlers
                .iter()
                .find(|handler| handler.message_id == key.message)
                .ok_or_else(|| {
                    CodegenError::FailClosed("coalesce key names an unknown message".into())
                })?;
            let ty = handler.params.get(key.param as usize).ok_or_else(|| {
                CodegenError::FailClosed("coalesce key names an absent parameter".into())
            })?;
            let field_ty = llvm_type(
                self.ctx,
                &self
                    .module
                    .target
                    .layout(ty)
                    .ok_or_else(|| {
                        CodegenError::FailClosed("coalesce key lacks its target layout".into())
                    })?
                    .repr,
            )?;
            let mut values = Vec::with_capacity(2);
            for payload in [queued, incoming] {
                let slot = builder
                    .build_struct_gep(
                        message_type(self.module, self.ctx, handler)?,
                        payload,
                        key.param + 1,
                        "coalesce.key.slot",
                    )
                    .llvm_ctx("address the coalesce key field")?;
                values.push(
                    builder
                        .build_load(field_ty, slot, "coalesce.key.field")
                        .llvm_ctx("read the coalesce key field")?,
                );
            }
            let same = match key.equality {
                hew_mir::physical::CoalesceEq::String => {
                    let equals = get_or_declare_external(
                        &self.llvm,
                        "hew_string_equals",
                        i32_ty.fn_type(&[ptr.into(), ptr.into()], false),
                    )?;
                    call_value(
                        &builder,
                        equals,
                        &[values[0].into(), values[1].into()],
                        "coalesce.same",
                    )?
                    .into_int_value()
                }
                hew_mir::physical::CoalesceEq::Integer | hew_mir::physical::CoalesceEq::Bool => {
                    let equal = builder
                        .build_int_compare(
                            IntPredicate::EQ,
                            values[0].into_int_value(),
                            values[1].into_int_value(),
                            "coalesce.equal",
                        )
                        .llvm_ctx("compare the coalesce keys")?;
                    builder
                        .build_int_z_extend(equal, i32_ty, "coalesce.same")
                        .llvm_ctx("return the coalesce equality flag")?
                }
            };
            builder
                .build_return(Some(&same))
                .llvm_ctx("return coalesce equality")?;
        }

        builder.position_at_end(unkeyed);
        builder
            .build_return(Some(&i32_ty.const_zero()))
            .llvm_ctx("leave an unkeyed request distinct")?;
        Ok(())
    }

    fn emit_actor_dispatch(&self, actor: &SemActor) -> CodegenResult<()> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let dispatch = self.llvm.add_function(
            &symbol(actor.id, "dispatch"),
            ptr.fn_type(
                &[
                    ptr.into(),
                    ptr.into(),
                    self.ctx.i32_type().into(),
                    ptr.into(),
                    size_ty.into(),
                    self.ctx.i32_type().into(),
                ],
                false,
            ),
            Some(Linkage::Internal),
        );
        let builder = self.ctx.create_builder();
        builder.position_at_end(self.ctx.append_basic_block(dispatch, "entry"));
        let ctx = dispatch.get_nth_param(0).unwrap().into_pointer_value();
        let state = dispatch.get_nth_param(1).unwrap().into_pointer_value();
        let message = dispatch.get_nth_param(2).unwrap().into_int_value();
        let payload = dispatch.get_nth_param(3).unwrap().into_pointer_value();
        let fault = builder
            .build_alloca(ptr, "handler.fault")
            .llvm_ctx("allocate synchronous handler fault")?;
        builder
            .build_store(fault, ptr.const_null())
            .llvm_ctx("initialize handler fault")?;
        // A dispatch runs one handler, so its direct handlers share one reply
        // slot as large and as aligned as any of them needs.
        let mut direct_handlers = Vec::with_capacity(actor.handlers.len());
        let mut reply_storage: Option<(u64, u32)> = None;
        for handler in &actor.handlers {
            let target_callable = callable(self.module, handler.callable)?;
            let direct = self.handler_is_direct(handler, target_callable);
            let reply = if direct {
                self.callable_return_layout(target_callable)?
            } else {
                None
            };
            if let Some(layout) = reply {
                let (size, align) = reply_storage.unwrap_or((0, 1));
                reply_storage = Some((size.max(layout.size), align.max(layout.align)));
            }
            direct_handlers.push((direct, reply.is_some()));
        }
        let any_direct = direct_handlers.iter().any(|(direct, _)| *direct);
        let reply_slot = reply_storage
            .map(|(size, align)| {
                let size = u32::try_from(size).map_err(|_| {
                    CodegenError::FailClosed("handler reply exceeds the stack slot limit".into())
                })?;
                let slot = builder
                    .build_alloca(self.ctx.i8_type().array_type(size), "handler.reply")
                    .llvm_ctx("allocate direct handler reply")?;
                slot.as_instruction()
                    .ok_or_else(|| CodegenError::FailClosed("reply slot is not an alloca".into()))?
                    .set_alignment(align)
                    .llvm_ctx("align direct handler reply")?;
                Ok::<_, CodegenError>(slot)
            })
            .transpose()?;
        let direct_reply_scratch = if any_direct {
            let status_slot = builder
                .build_alloca(self.ctx.i32_type(), "reply.direct.status")
                .llvm_ctx("allocate direct reply status")?;
            let cleanup_slot = builder
                .build_alloca(ptr, "reply.direct.cleanup")
                .llvm_ctx("allocate direct reply cleanup")?;
            Some((status_slot, cleanup_slot))
        } else {
            None
        };
        let done = self.ctx.append_basic_block(dispatch, "done");
        let unknown = self.ctx.append_basic_block(dispatch, "unknown.message");
        let handlers: Vec<_> = actor
            .handlers
            .iter()
            .zip(direct_handlers)
            .map(|(handler, (direct, has_reply))| {
                (
                    handler,
                    direct,
                    reply_slot.filter(|_| has_reply),
                    self.ctx.append_basic_block(dispatch, &handler.name),
                )
            })
            .collect();
        let cases: Vec<_> = handlers
            .iter()
            .map(|(handler, _, _, block)| {
                (
                    self.ctx
                        .i32_type()
                        .const_int(u64::from(handler.message_id), false),
                    *block,
                )
            })
            .collect();
        builder
            .build_switch(message, unknown, &cases)
            .llvm_ctx("dispatch exact actor protocol")?;
        builder.position_at_end(unknown);
        let create_fault = external_fault_new(self.ctx, &self.llvm)?;
        let invalid = builder
            .build_call(
                create_fault,
                &[self.ctx.i32_type().const_int(1, false).into()],
                "protocol.fault",
            )
            .llvm_ctx("create invalid protocol fault")?
            .try_as_basic_value()
            .basic()
            .unwrap();
        builder
            .build_store(fault, invalid)
            .llvm_ctx("retain protocol fault")?;
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("complete invalid protocol dispatch")?;
        for (handler, direct, output, block) in handlers {
            builder.position_at_end(block);
            let target_callable = callable(self.module, handler.callable)?;
            let stage = target_callable.instance.initial_delivery_stage();
            let set_stage = get_or_declare_external(
                &self.llvm,
                "hew_call_set_stage",
                self.ctx
                    .void_type()
                    .fn_type(&[self.ctx.i32_type().into()], false),
            )?;
            builder
                .build_call(
                    set_stage,
                    &[self.ctx.i32_type().const_int(stage as u64, false).into()],
                    "",
                )
                .llvm_ctx("begin receive delivery")?;
            if direct {
                let mut args = self.unpack_handler_args(
                    &builder,
                    dispatch,
                    handler,
                    target_callable,
                    state,
                    payload,
                )?;
                if self.module.actor_message_tracks_occupancy(handler) {
                    builder
                        .build_store(payload, self.ctx.i8_type().const_zero())
                        .llvm_ctx("transfer message fields to direct handler")?;
                }
                if let Some(output) = output {
                    args.push(output.into());
                }
                args.push(fault.into());
                call_value(
                    &builder,
                    self.functions[&handler.callable],
                    &args,
                    "handler.body.status",
                )?;
                let (status_slot, cleanup_slot) = direct_reply_scratch.unwrap();
                self.emit_actor_reply_direct(
                    &builder,
                    dispatch,
                    actor,
                    handler,
                    output,
                    fault,
                    status_slot,
                    cleanup_slot,
                    done,
                )?;
                continue;
            }
            let ramp = self.emit_actor_handler_ramp(actor, handler)?;
            let handle = call_value(
                &builder,
                ramp,
                &[state.into(), payload.into()],
                "handler.frame",
            )?
            .into_pointer_value();
            let is_done = get_or_declare_external(
                &self.llvm,
                "hew_cont_done",
                self.ctx.bool_type().fn_type(&[ptr.into()], false),
            )?;
            let complete =
                call_value(&builder, is_done, &[handle.into()], "handler.done")?.into_int_value();
            let ready = self.ctx.append_basic_block(dispatch, "handler.ready");
            let pending = self.ctx.append_basic_block(dispatch, "handler.pending");
            let finished = builder
                .build_int_compare(
                    IntPredicate::NE,
                    complete,
                    self.ctx.bool_type().const_zero(),
                    "handler.complete",
                )
                .llvm_ctx("test actor turn completion")?;
            builder
                .build_conditional_branch(finished, ready, pending)
                .llvm_ctx("select actor turn completion")?;
            builder.position_at_end(pending);
            builder
                .build_return(Some(&handle))
                .llvm_ctx("park strict actor turn")?;
            builder.position_at_end(ready);
            let destroy = external_drop(self.ctx, &self.llvm, "hew_cont_destroy")?;
            builder
                .build_call(destroy, &[handle.into()], "")
                .llvm_ctx("destroy completed actor adapter")?;
            builder
                .build_return(Some(&ptr.const_null()))
                .llvm_ctx("finish ready actor turn")?;
        }
        builder.position_at_end(done);
        let set_fault = get_or_declare_external(
            &self.llvm,
            "hew_actor_dispatch_set_fault",
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        let returned_fault = builder
            .build_load(ptr, fault, "returned.fault")
            .llvm_ctx("load actor dispatch fault")?;
        builder
            .build_call(set_fault, &[ctx.into(), returned_fault.into()], "")
            .llvm_ctx("transfer handler fault to scheduler")?;
        builder
            .build_return(Some(&ptr.const_null()))
            .llvm_ctx("complete synchronous strict actor turn")?;
        Ok(())
    }

    fn emit_actor_handler_ramp(
        &self,
        actor: &SemActor,
        handler: &SemActorHandler,
    ) -> CodegenResult<FunctionValue<'ctx>> {
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let ramp = self.llvm.add_function(
            &symbol(actor.id, &format!("handler_{}_start", handler.message_id)),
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
        let child =
            call_value(&builder, new_state, &[], "handler.invocation")?.into_pointer_value();
        let frame = coro::begin(
            self.ctx,
            self.target_data,
            &self.llvm,
            &builder,
            ramp,
            child,
        )?;
        let fault = builder
            .build_alloca(ptr, "handler.fault")
            .llvm_ctx("allocate persistent handler fault")?;
        builder
            .build_store(fault, ptr.const_null())
            .llvm_ctx("initialize handler fault")?;
        let callable = callable(self.module, handler.callable)?;
        let output = self
            .callable_return_layout(callable)?
            .map(|layout| {
                builder
                    .build_alloca(llvm_type(self.ctx, &layout.repr)?, "handler.reply")
                    .llvm_ctx("allocate persistent handler reply")
            })
            .transpose()?;
        let state = ramp.get_nth_param(0).unwrap().into_pointer_value();
        let payload = ramp.get_nth_param(1).unwrap().into_pointer_value();
        let message_ty = message_type(self.module, self.ctx, handler)?;
        let mut args =
            self.unpack_handler_args(&builder, ramp, handler, callable, state, payload)?;
        if handler.stream.is_some() {
            let sink_field = u32::try_from(handler.params.len()).map_err(|_| {
                CodegenError::FailClosed("stream sink field index exceeds u32".into())
            })?;
            let sink_slot = builder
                .build_struct_gep(message_ty, payload, sink_field, "handler.stream.sink.slot")
                .llvm_ctx("address actor stream sink")?;
            let sink = builder
                .build_load(ptr, sink_slot, "handler.stream.sink")
                .llvm_ctx("load actor stream sink")?
                .into_pointer_value();
            let bind_stream = get_or_declare_external(
                &self.llvm,
                "hew_actor_coro_bind_stream",
                self.ctx
                    .void_type()
                    .fn_type(&[ptr.into(), ptr.into()], false),
            )?;
            builder
                .build_call(bind_stream, &[child.into(), sink.into()], "")
                .llvm_ctx("bind actor stream cancellation to its producer")?;
            // Closing a stream before its queued actor turn starts must keep
            // the message payload with the dispatcher and skip user code.
            let cancelled = get_or_declare_external(
                &self.llvm,
                "hew_coro_state_is_cancelled",
                self.ctx.i32_type().fn_type(&[ptr.into()], false),
            )?;
            let status = call_value(&builder, cancelled, &[child.into()], "stream.cancelled")?
                .into_int_value();
            let invoke = self.ctx.append_basic_block(ramp, "handler.invoke");
            let skip = self.ctx.append_basic_block(ramp, "handler.cancelled");
            builder
                .build_conditional_branch(
                    builder
                        .build_int_compare(
                            IntPredicate::NE,
                            status,
                            self.ctx.i32_type().const_zero(),
                            "stream.cancelled.condition",
                        )
                        .llvm_ctx("compare actor stream cancellation")?,
                    skip,
                    invoke,
                )
                .llvm_ctx("skip a cancelled actor stream before user code")?;
            builder.position_at_end(skip);
            let cancel_code = get_or_declare_external(
                &self.llvm,
                "hew_coro_state_cancel_code",
                self.ctx.i32_type().fn_type(&[ptr.into()], false),
            )?;
            let code = call_value(&builder, cancel_code, &[child.into()], "stream.cancel.code")?;
            let create_fault =
                runtime_abi::declare(self.ctx, &self.llvm, "hew_fault_from_cancellation")?;
            let cancellation = call_value(
                &builder,
                create_fault,
                &[child.into(), code.into()],
                "stream.cancel.fault",
            )?;
            builder
                .build_store(fault, cancellation)
                .llvm_ctx("retain cancellation until the actor frame retires")?;
            builder
                .build_unconditional_branch(frame.finish)
                .llvm_ctx("finish cancelled actor stream adapter")?;
            builder.position_at_end(invoke);
        }
        if self.module.actor_message_tracks_occupancy(handler) {
            builder
                .build_store(payload, self.ctx.i8_type().const_zero())
                .llvm_ctx("transfer message fields to handler frame")?;
        }
        if let Some(output) = output {
            args.push(output.into());
        }
        args.push(fault.into());
        if callable.is_resumable {
            suspend::invoke_child(
                self.ctx,
                &self.llvm,
                &builder,
                ramp,
                &frame,
                self.ramps[&handler.callable],
                &args,
            )?;
        } else {
            call_value(
                &builder,
                self.functions[&handler.callable],
                &args,
                "handler.body.status",
            )?;
        }
        if handler.stream.is_some() {
            // The body and its cleanup have finished. Keep only this adapter
            // parked until the reader commits EOF or releases its endpoint.
            let poll = self.ctx.append_basic_block(ramp, "stream.release.poll");
            let pending = self.ctx.append_basic_block(ramp, "stream.release.pending");
            let done = self.ctx.append_basic_block(ramp, "stream.release.done");
            builder
                .build_unconditional_branch(poll)
                .llvm_ctx("wait for stream reader")?;
            builder.position_at_end(poll);
            let check = get_or_declare_external(
                &self.llvm,
                "hew_actor_stream_poll_release",
                self.ctx
                    .i32_type()
                    .fn_type(&[ptr.into(), ptr.into()], false),
            )?;
            let failure = builder
                .build_load(ptr, fault, "stream.fault")
                .llvm_ctx("load producer fault")?;
            let status = call_value(
                &builder,
                check,
                &[child.into(), failure.into()],
                "stream.released",
            )?
            .into_int_value();
            let ready = builder
                .build_int_compare(
                    IntPredicate::NE,
                    status,
                    self.ctx.i32_type().const_zero(),
                    "stream.done",
                )
                .llvm_ctx("test stream release")?;
            builder
                .build_conditional_branch(ready, done, pending)
                .llvm_ctx("park until stream release")?;
            builder.position_at_end(pending);
            frame.suspend(
                self.ctx,
                &builder,
                TurnWait::Named(HewTurnWait::Unnamed),
                poll,
            )?;
            builder.position_at_end(done);
        } else {
            self.emit_actor_reply(&builder, ramp, actor, handler, output, fault, Some(&frame))?;
        }
        let completion = self.ctx.create_builder();
        completion.position_before(
            &frame
                .finish
                .get_terminator()
                .ok_or_else(|| CodegenError::FailClosed("actor finish lacks its branch".into()))?,
        );
        let returned_fault = completion
            .build_load(ptr, fault, "handler.returned.fault")
            .llvm_ctx("read completed handler fault")?;
        let finish = get_or_declare_external(
            &self.llvm,
            "hew_actor_coro_finish",
            self.ctx
                .void_type()
                .fn_type(&[ptr.into(), ptr.into()], false),
        )?;
        completion
            .build_call(finish, &[child.into(), returned_fault.into()], "")
            .llvm_ctx("finish handler invocation after retiring its managed view")?;
        builder
            .build_unconditional_branch(frame.finish)
            .llvm_ctx("finish actor adapter frame")?;
        Ok(ramp)
    }
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    pub(super) fn emit_actor_call(
        &self,
        operation: ActorOperation,
        transfers: &[ArgumentTransfer],
        result: Option<StorageId>,
        normal: &PhysicalEdge,
        unwind: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        if matches!(operation, ActorOperation::MailboxLimits) {
            return self.emit_mailbox_limits(transfers, result, normal);
        }
        if let ActorOperation::Identity { .. } = &operation {
            let [ArgumentTransfer::Borrow(left), ArgumentTransfer::Borrow(right)] = transfers
            else {
                return Err(CodegenError::FailClosed(
                    "actor identity requires two borrowed handles".into(),
                ));
            };
            let result = result
                .ok_or_else(|| CodegenError::FailClosed("actor identity has no result".into()))?;
            let left = self.load(*left, "identity.left")?;
            let right = self.load(*right, "identity.right")?;
            let compare = get_or_declare_external(
                self.llvm,
                "hew_actor_handle_identical",
                self.ctx
                    .i32_type()
                    .fn_type(&[left.get_type().into(), right.get_type().into()], false),
            )?;
            let status = call_value(
                &self.builder,
                compare,
                &[left.into(), right.into()],
                "identity.status",
            )?
            .into_int_value();
            let equal = self
                .builder
                .build_int_compare(
                    IntPredicate::NE,
                    status,
                    self.ctx.i32_type().const_zero(),
                    "identity.equal",
                )
                .llvm_ctx("compare actor identity")?;
            let equal = self
                .builder
                .build_int_z_extend(equal, self.ctx.i8_type(), "identity.value")
                .llvm_ctx("store the actor identity boolean")?;
            self.store(result, equal.into())?;
            return self.emit_result_edge(Some(result), normal);
        }
        if let ActorOperation::LocalObservation { kind, .. } = &operation {
            return self.emit_local_observation(*kind, transfers, result, normal, unwind);
        }
        match &operation {
            ActorOperation::CallStart(protocol) => {
                let result = result.ok_or_else(|| {
                    CodegenError::FailClosed("completion start has no result owner".into())
                })?;
                let value = self.emit_actor_call_start(
                    protocol.actor,
                    protocol.message,
                    protocol.policy,
                    protocol.sealed,
                    transfers,
                    unwind,
                    false,
                )?;
                self.store(result, value.into())?;
                return self.emit_result_edge(Some(result), normal);
            }
            ActorOperation::CallTake(protocol) => {
                let [ArgumentTransfer::Move(operation), ArgumentTransfer::Borrow(target)] =
                    transfers
                else {
                    return Err(CodegenError::FailClosed(
                        "completion take changes its owners".into(),
                    ));
                };
                let result = result.ok_or_else(|| {
                    CodegenError::FailClosed("completion take has no result".into())
                })?;
                let value = self
                    .load(*operation, "ask.selected.operation")?
                    .into_pointer_value();
                self.emit_actor_call_take(
                    value,
                    protocol.actor,
                    protocol.message,
                    protocol.policy,
                    *target,
                    result,
                )?;
                self.release_handle(release::Handle::ActorCall, value)?;
                self.clear_owned(*operation)?;
                return self.emit_result_edge(Some(result), normal);
            }
            _ => {}
        }
        if let ActorOperation::Stop(target)
        | ActorOperation::Terminate(target)
        | ActorOperation::AwaitStopped(target, _)
        | ActorOperation::AwaitRestarted(target) = &operation
        {
            let [ArgumentTransfer::Borrow(source)] = transfers else {
                return Err(CodegenError::FailClosed(
                    "actor lifecycle requires one borrowed handle".into(),
                ));
            };
            if matches!(operation, ActorOperation::AwaitStopped(..)) {
                self.emit_actor_await_stopped(*source, result, unwind)?;
            } else if matches!(operation, ActorOperation::AwaitRestarted(_)) {
                self.emit_actor_await_restarted(*source, unwind)?;
            } else {
                let value = self.load(*source, "lifecycle.handle")?.into_int_value();
                let symbol = match (&operation, target) {
                    (ActorOperation::Stop(_), hew_mir::physical::LifecycleTarget::Actor(_)) => {
                        "hew_actor_stop_native"
                    }
                    (
                        ActorOperation::Terminate(_),
                        hew_mir::physical::LifecycleTarget::Actor(_),
                    ) => "hew_actor_terminate_native",
                    (
                        ActorOperation::Stop(_),
                        hew_mir::physical::LifecycleTarget::Supervisor(_),
                    ) => "hew_supervisor_stop_native",
                    (
                        ActorOperation::Terminate(_),
                        hew_mir::physical::LifecycleTarget::Supervisor(_),
                    ) => "hew_supervisor_terminate_native",
                    _ => unreachable!("lifecycle operation selected above"),
                };
                let request = get_or_declare_external(
                    self.llvm,
                    symbol,
                    self.ctx
                        .void_type()
                        .fn_type(&[value.get_type().into()], false),
                )?;
                self.builder
                    .build_call(request, &[value.into()], "")
                    .llvm_ctx("request actor lifecycle transition")?;
            }
            let status = self.ctx.i32_type().const_zero();
            self.builder
                .build_store(self.active_status, status)
                .llvm_ctx("record actor lifecycle status")?;
            return self.emit_call_outcome(status, result, Some(normal), unwind);
        }
        let id = match &operation {
            ActorOperation::MailboxLimits
            | ActorOperation::Identity { .. }
            | ActorOperation::LocalObservation { .. }
            | ActorOperation::CallStart(_)
            | ActorOperation::CallTake(_)
            | ActorOperation::Stop(_)
            | ActorOperation::Terminate(_)
            | ActorOperation::AwaitStopped(..)
            | ActorOperation::AwaitRestarted(_) => {
                unreachable!("special boundary returned above")
            }
            ActorOperation::Spawn(id)
            | ActorOperation::SelfHandle(id)
            | ActorOperation::StreamStart { actor: id, .. }
            | ActorOperation::Submit { actor: id, .. }
            | ActorOperation::TimerSchedule { actor: id, .. } => *id,
            ActorOperation::SupervisorSpawn { .. }
            | ActorOperation::SupervisorStart { .. }
            | ActorOperation::SupervisorReplay { .. }
            | ActorOperation::RetryStart { .. }
            | ActorOperation::SupervisorChild { .. }
            | ActorOperation::SupervisorChildren { .. } => ActorId(u32::MAX),
        };
        let (transfers, metadata) = match operation {
            ActorOperation::StreamStart { metadata: true, .. }
            | ActorOperation::TimerSchedule { metadata: true, .. } => {
                self.split_actor_metadata(transfers)?
            }
            _ => (
                transfers,
                self.ctx.ptr_type(AddressSpace::default()).const_null(),
            ),
        };
        let mut sources = Vec::new();
        for transfer in transfers {
            let ArgumentTransfer::Move(source) = transfer else {
                return Err(CodegenError::FailClosed(
                    "actor boundary lacks payload transfer".into(),
                ));
            };
            sources.push(*source);
        }
        if let Some(status) = self.emit_supervisor_boundary(&operation, &sources, result)? {
            // Construction clears config owners at adoption, before its first
            // poll. Child and set accessors take only copyable role handles.
            self.builder
                .build_store(self.active_status, status)
                .llvm_ctx("record supervisor boundary status")?;
            return self.emit_call_outcome(status, result, Some(normal), unwind);
        }
        let actor =
            self.module.actors.get(id.0 as usize).ok_or_else(|| {
                CodegenError::FailClosed("missing native actor descriptor".into())
            })?;
        let retains_cleanup_fault = operation.retains_cleanup_fault();
        let status = match operation {
            ActorOperation::MailboxLimits
            | ActorOperation::Identity { .. }
            | ActorOperation::LocalObservation { .. }
            | ActorOperation::CallStart(_)
            | ActorOperation::CallTake(_)
            | ActorOperation::Stop(_)
            | ActorOperation::Terminate(_)
            | ActorOperation::AwaitStopped(..)
            | ActorOperation::AwaitRestarted(_) => {
                unreachable!("special boundary returned above")
            }
            ActorOperation::Spawn(_) => self.emit_actor_spawn(actor, &sources, result)?,
            ActorOperation::SelfHandle(_) => {
                let result = result.ok_or_else(|| {
                    CodegenError::FailClosed("`self` requires its actor handle result".into())
                })?;
                let target = self.target_data;
                let size_ty = self.ctx.ptr_sized_int_type(target, None);
                let token = get_or_declare_external(
                    self.llvm,
                    "hew_actor_self_token",
                    size_ty.fn_type(&[self.ctx.ptr_type(AddressSpace::default()).into()], false),
                )?;
                let value = self
                    .builder
                    .build_call(
                        token,
                        &[self
                            .frame
                            .as_ref()
                            .ok_or_else(|| {
                                CodegenError::FailClosed("self handle lacks its invocation".into())
                            })?
                            .state
                            .into()],
                        "self.token",
                    )
                    .llvm_ctx("read the running actor's own handle")?
                    .try_as_basic_value()
                    .basic()
                    .ok_or_else(|| CodegenError::FailClosed("self handle returned void".into()))?;
                self.store(result, value)?;
                self.ctx.i32_type().const_zero()
            }
            ActorOperation::SupervisorSpawn { .. }
            | ActorOperation::SupervisorStart { .. }
            | ActorOperation::SupervisorReplay { .. }
            | ActorOperation::RetryStart { .. }
            | ActorOperation::SupervisorChild { .. }
            | ActorOperation::SupervisorChildren { .. } => unreachable!("emitted above"),
            ActorOperation::StreamStart { message, .. } => {
                self.emit_actor_stream_start(actor, message, &sources, metadata)?
            }
            ActorOperation::TimerSchedule {
                message, policy, ..
            } => self.emit_actor_timer(actor, message, policy, &sources, metadata, result)?,
            ActorOperation::Submit {
                policy,
                admission,
                message_ty,
                result_ty,
                ..
            } => {
                let [source] = sources.as_slice() else {
                    return Err(CodegenError::FailClosed(
                        "submission requires one message owner".into(),
                    ));
                };
                let result = result.ok_or_else(|| {
                    CodegenError::FailClosed("submission requires its typed result".into())
                })?;
                self.emit_actor_submit(
                    actor,
                    policy,
                    admission,
                    &message_ty,
                    &result_ty,
                    *source,
                    result,
                    unwind,
                )?;
                self.ctx.i32_type().const_zero()
            }
        };
        for source in sources {
            self.clear_owned(source)?;
        }
        if !retains_cleanup_fault {
            self.builder
                .build_store(self.active_status, status)
                .llvm_ctx("record actor boundary status")?;
        }
        self.emit_call_outcome(status, result, Some(normal), unwind)
    }

    fn emit_mailbox_limits(
        &self,
        transfers: &[ArgumentTransfer],
        result: Option<StorageId>,
        normal: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let (
            [ArgumentTransfer::Move(operation), ArgumentTransfer::Move(capacity), ArgumentTransfer::Move(waiters)],
            Some(result),
        ) = (transfers, result)
        else {
            return Err(CodegenError::FailClosed(
                "mailbox limits require a selector, two bounds and a result".into(),
            ));
        };
        let access = runtime_abi::declare(self.ctx, self.llvm, "hew_actor_mailbox_limits")?;
        let value = call_value(
            &self.builder,
            access,
            &[
                self.waiting_state()?.into(),
                self.load(*operation, "mailbox.operation")?.into(),
                self.load(*capacity, "mailbox.capacity")?.into(),
                self.load(*waiters, "mailbox.waiters")?.into(),
            ],
            "mailbox.status",
        )?;
        self.store(result, value)?;
        self.emit_result_edge(Some(result), normal)
    }

    #[allow(
        clippy::too_many_lines,
        reason = "one native observation boundary owns fault routing and the checked Result construction"
    )]
    fn emit_local_observation(
        &self,
        kind: hew_mir::physical::LocalObservationKind,
        transfers: &[ArgumentTransfer],
        result: Option<StorageId>,
        normal: &PhysicalEdge,
        unwind: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        use hew_mir::physical::LocalObservationKind;
        let [ArgumentTransfer::Borrow(target)] = transfers else {
            return Err(CodegenError::FailClosed(
                "local observation lacks its value target".into(),
            ));
        };
        let target_value = self.load(*target, "observation.target")?;
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        // One scratch seat per invocation, even when an O0 loop registers
        // repeatedly. An alloca in the loop body would accumulate stack space.
        let id = if kind == LocalObservationKind::Monitor {
            let scratch = self.ctx.create_builder();
            let entry = self.value.get_first_basic_block().ok_or_else(|| {
                CodegenError::FailClosed("monitor boundary lacks its callable entry".into())
            })?;
            if let Some(first) = entry.get_first_instruction() {
                scratch.position_before(&first);
            } else {
                scratch.position_at_end(entry);
            }
            scratch
                .build_alloca(self.ctx.i64_type(), "monitor.id")
                .llvm_ctx("allocate monitor identity output")?
        } else {
            ptr.const_null()
        };
        if matches!(
            kind,
            LocalObservationKind::Unlink | LocalObservationKind::Demonitor
        ) {
            // Unlinking acts for the running actor; a registration id names
            // its own watcher.
            let (symbol, arguments) = if kind == LocalObservationKind::Unlink {
                let state = self.waiting_state()?;
                (
                    "hew_native_actor_unlink",
                    vec![state.into(), target_value.into()],
                )
            } else {
                ("hew_actor_demonitor", vec![target_value.into()])
            };
            let function = runtime_abi::declare(self.ctx, self.llvm, symbol)?;
            self.builder
                .build_call(function, &arguments, "")
                .llvm_ctx("remove actor observation")?;
            return self.emit_result_edge(None, normal);
        }
        // The runtime's observation kinds: 0 monitor, 1 link, 2 a link that a
        // partition only removes.
        let status = self.emit_actor_observation_wait(
            target_value,
            match kind {
                LocalObservationKind::Monitor => 0,
                LocalObservationKind::LinkUnlinkOnPartition => 2,
                _ => 1,
            },
            id,
            unwind,
        )?;
        let typed = self.ctx.append_basic_block(self.value, "observation.typed");
        let fault = self.ctx.append_basic_block(self.value, "observation.fault");
        let failed = self
            .builder
            .build_int_compare(
                inkwell::IntPredicate::SLT,
                status,
                self.ctx.i32_type().const_zero(),
                "observation.faulted",
            )
            .llvm_ctx("separate logical faults from typed refusal")?;
        self.builder
            .build_conditional_branch(failed, fault, typed)
            .llvm_ctx("route observation fault")?;
        self.builder.position_at_end(fault);
        let code = self
            .builder
            .build_int_neg(status, "observation.fault.code")
            .llvm_ctx("decode observation fault")?;
        self.initialize_active_fault_value(code)?;
        if let Some(unwind) = unwind {
            self.emit_edge(unwind)?;
        } else {
            self.emit_propagate_fault()?;
        }
        self.builder.position_at_end(typed);
        self.emit_observation_result(
            result,
            status,
            (kind == LocalObservationKind::Monitor).then_some(id),
            normal,
        )
    }

    /// Status `0` is `Ok`, carrying the registration id a monitor wrote; the
    /// one positive status is `NoContext`, chosen by its runtime role.
    pub(super) fn emit_observation_result(
        &self,
        result: Option<StorageId>,
        status: IntValue<'ctx>,
        monitor_id: Option<PointerValue<'ctx>>,
        normal: &PhysicalEdge,
    ) -> CodegenResult<()> {
        let result = result.ok_or_else(|| {
            CodegenError::FailClosed("observation lacks its checked result".into())
        })?;
        let result_ty = &self.storage(result)?.ty;
        let glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *result_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("observation result lacks its variant recipe".into())
            })?;
        let ok_tag = glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultOk)
            .ok_or_else(|| {
                CodegenError::FailClosed("observation result lacks Result.Ok role".into())
            })?;
        let err_tag = glue
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultErr)
            .ok_or_else(|| {
                CodegenError::FailClosed("observation result lacks Result.Err role".into())
            })?;
        let error_ty = &glue.variants[err_tag as usize].fields[0].ty;
        let success = self
            .ctx
            .append_basic_block(self.value, "observation.success");
        let failure = self
            .ctx
            .append_basic_block(self.value, "observation.failure");
        let complete = self
            .ctx
            .append_basic_block(self.value, "observation.complete");
        let ok = self
            .builder
            .build_int_compare(
                inkwell::IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "observation.ok",
            )
            .llvm_ctx("classify local observation")?;
        self.builder
            .build_conditional_branch(ok, success, failure)
            .llvm_ctx("select observation result")?;
        self.builder.position_at_end(success);
        let fields = if let Some(id) = monitor_id {
            let id = self
                .builder
                .build_load(self.ctx.i64_type(), id, "monitor.identity")
                .llvm_ctx("take monitor identity")?;
            vec![self.ask_record(&glue.variants[ok_tag as usize].fields[0].ty, &[id])?]
        } else {
            let layout = self
                .module
                .target
                .layout(&ResolvedTy::Unit)
                .ok_or_else(|| {
                    CodegenError::FailClosed("link success lacks its unit layout".into())
                })?;
            vec![llvm_type(self.ctx, &layout.repr)?.const_zero()]
        };
        self.write_variant_value(self.slots[result.0 as usize], ok_tag, &fields, glue.id)?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("complete successful observation")?;
        self.builder.position_at_end(failure);
        let no_context = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *error_ty)
            .and_then(|glue| glue.runtime_tag(hew_mir::RuntimeVariantRole::LinkErrorNoContext))
            .ok_or_else(|| {
                CodegenError::FailClosed("LinkError lacks its NoContext runtime role".into())
            })?;
        let tag = self.ctx.i32_type().const_int(u64::from(no_context), false);
        let error = self.actor_unit_variant(error_ty, tag)?;
        self.write_variant_value(self.slots[result.0 as usize], err_tag, &[error], glue.id)?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("complete refused observation")?;
        self.builder.position_at_end(complete);
        self.emit_result_edge(Some(result), normal)
    }

    /// A fresh request borrows the lexical snapshot until admission starts.
    /// Keep it separate from the payload fields transferred to the receiver.
    fn split_actor_metadata<'a>(
        &self,
        transfers: &'a [ArgumentTransfer],
    ) -> CodegenResult<(&'a [ArgumentTransfer], PointerValue<'ctx>)> {
        let [payload @ .., ArgumentTransfer::Borrow(snapshot)] = transfers else {
            return Err(CodegenError::FailClosed(
                "actor request lacks its metadata borrow".into(),
            ));
        };
        if self.storage(*snapshot)?.ty != ResolvedTy::Bytes {
            return Err(CodegenError::FailClosed(
                "actor metadata must be a Bytes snapshot".into(),
            ));
        }
        Ok((payload, self.slots[snapshot.0 as usize]))
    }

    fn sender_stamp(&self, metadata: PointerValue<'ctx>) -> CodegenResult<PointerValue<'ctx>> {
        let state = self.waiting_state()?;
        sender_stamp(self.ctx, self.llvm, &self.builder, Some((state, metadata)))
    }

    /// Validate before narrowing. Only a statically unbounded mailbox may
    /// pass capacity zero. The constructor releases refused state on -1.
    fn mailbox_bound(&self, source: StorageId, minimum: u64) -> CodegenResult<IntValue<'ctx>> {
        let n = self.load(source, "mailbox.bound")?.into_int_value();
        let i64_ty = self.ctx.i64_type();
        let i32_ty = self.ctx.i32_type();
        let lower = self
            .builder
            .build_int_compare(
                IntPredicate::SGE,
                n,
                i64_ty.const_int(minimum, false),
                "mailbox.lower",
            )
            .llvm_ctx("check minimum mailbox bound")?;
        let upper = self
            .builder
            .build_int_compare(
                IntPredicate::SLE,
                n,
                i64_ty.const_int(2_147_483_647, false),
                "mailbox.upper",
            )
            .llvm_ctx("check maximum mailbox bound")?;
        let valid = self
            .builder
            .build_and(lower, upper, "mailbox.valid")
            .llvm_ctx("check mailbox range")?;
        let narrowed = self
            .builder
            .build_int_truncate(n, i32_ty, "mailbox.limit")
            .llvm_ctx("narrow mailbox bound")?;
        Ok(self
            .builder
            .build_select(valid, narrowed, i32_ty.const_all_ones(), "mailbox.checked")
            .llvm_ctx("reject invalid mailbox bound")?
            .into_int_value())
    }

    /// Those of `sources` that own something, each with its release.
    pub(super) fn owned_arguments(
        &self,
        sources: &[StorageId],
    ) -> CodegenResult<Vec<(StorageId, DestroyAction)>> {
        let mut owned = Vec::new();
        for source in sources {
            let recipe = self.module.actor_recipes.get(&self.storage(*source)?.ty);
            if let Some(action) = recipe.and_then(|recipe| recipe.destroy) {
                owned.push((*source, action));
            }
        }
        Ok(owned)
    }

    /// Name the arguments in `owned` in a table that a runtime transfer walks.
    pub(super) fn argument_table(
        &self,
        frame: &coro::Frame<'ctx>,
        owned: &[(StorageId, DestroyAction)],
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let mut rows = Vec::with_capacity(owned.len());
        for (source, _) in owned {
            let layout = managed::ensure_value_layout(
                self.ctx,
                self.target_data,
                self.llvm,
                self.module,
                &self.storage(*source)?.ty,
            )?;
            rows.push((layout, self.slots[source.0 as usize]));
        }
        frame.value_table(self.ctx, &self.builder, &rows, name)
    }

    /// Release the arguments of an `init` that never ran.
    fn release_init_arguments(&self, owned: &[(StorageId, DestroyAction)]) -> CodegenResult<()> {
        for (source, action) in owned.iter().rev() {
            self.release_loaded(
                self.load(*source, "spawn.unused.init.argument")?,
                self.layout(&self.storage(*source)?.ty)?,
                *action,
            )?;
        }
        Ok(())
    }

    fn emit_actor_spawn(
        &self,
        actor: &SemActor,
        sources: &[StorageId],
        result: Option<StorageId>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let result = result
            .ok_or_else(|| CodegenError::FailClosed("spawn lacks stable handle output".into()))?;
        let (sources, capacity, waiters) = if actor.mailbox_dynamic {
            let [keys @ .., capacity, waiters] = sources else {
                return Err(CodegenError::FailClosed("missing mailbox limits".into()));
            };
            (
                keys,
                self.mailbox_bound(*capacity, 1)?,
                self.mailbox_bound(*waiters, 0)?,
            )
        } else {
            let bound = |limit: Option<u32>| {
                self.ctx
                    .i32_type()
                    .const_int(u64::from(limit.unwrap_or(0)), false)
            };
            (
                sources,
                bound(actor.mailbox_capacity),
                bound(actor.mailbox_waiters),
            )
        };
        let layout = self
            .module
            .target
            .layout(&actor.state_ty)
            .ok_or_else(|| CodegenError::FailClosed("missing actor state layout".into()))?;
        let allocation_size =
            state_allocation_size(layout, self.module.actor_state_flag_count(actor))?;
        let state = allocate(
            self.ctx,
            self.target_data,
            self.llvm,
            &self.builder,
            allocation_size,
        )?;
        let state_repr = llvm_type(self.ctx, &layout.repr)?.into_struct_type();
        for index in 0..actor.fields.len() {
            if !self.module.managed_types[&actor.fields[index].ty].tracks_occupancy() {
                continue;
            }
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("actor field exceeds u32".into()))?;
            let flag = state_field_initialized(self.ctx, &self.builder, state, layout, index)?;
            self.builder
                .build_store(flag, self.ctx.bool_type().const_zero())
                .llvm_ctx("initialize empty actor state seat")?;
        }
        // Deferred fields (D447) receive their value inside init; the spawn
        // operands cover the remaining fields in declaration order.
        let spawn_fields: Vec<(u32, &SemActorField)> = actor
            .fields
            .iter()
            .enumerate()
            .filter(|(_, field)| !field.deferred)
            .map(|(index, field)| {
                u32::try_from(index)
                    .map(|index| (index, field))
                    .map_err(|_| CodegenError::FailClosed("actor field exceeds u32".into()))
            })
            .collect::<CodegenResult<_>>()?;
        if sources.len() < spawn_fields.len() {
            return Err(CodegenError::FailClosed(
                "spawn operands do not cover the spawn-supplied fields".into(),
            ));
        }
        let (fields, init_arguments) = sources.split_at(spawn_fields.len());
        let handed = self.owned_arguments(init_arguments)?;
        for ((index, _), source) in spawn_fields.iter().zip(fields) {
            let field = self
                .builder
                .build_struct_gep(state_repr, state, *index, "spawn.field")
                .llvm_ctx("address initial actor field")?;
            self.value_emitter().store_value(
                field,
                self.slot_layout(*source)?,
                self.load(*source, "spawn.value")?,
            )?;
            if self.module.managed_types[&actor.fields[*index as usize].ty].tracks_occupancy() {
                let flag = state_field_initialized(self.ctx, &self.builder, state, layout, *index)?;
                self.builder
                    .build_store(flag, self.ctx.bool_type().const_int(1, false))
                    .llvm_ctx("publish spawn-supplied actor field")?;
            }
        }
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let target = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target, None);
        let periodic_ty = periodic_handler_type(self.ctx, self.target_data);
        let periodic: Vec<_> = actor
            .handlers
            .iter()
            .filter_map(|handler| handler.every_ns.map(|ns| (handler, ns)))
            .map(|(handler, ns)| {
                let interval = u64::try_from(ns).ok().filter(|ns| *ns > 0).ok_or_else(|| {
                    CodegenError::FailClosed("invalid checked periodic interval".into())
                })?;
                Ok(runtime_abi::native_periodic_handler::RECORD.constant(
                    periodic_ty,
                    &[
                        (
                            runtime_abi::native_periodic_handler::MESSAGE,
                            self.ctx
                                .i32_type()
                                .const_int(u64::from(handler.message_id), false)
                                .into(),
                        ),
                        (
                            runtime_abi::native_periodic_handler::INTERVAL_NS,
                            self.ctx.i64_type().const_int(interval, false).into(),
                        ),
                    ],
                ))
            })
            .collect::<CodegenResult<Vec<_>>>()?;
        let periodic_count = u32::try_from(periodic.len())
            .map_err(|_| CodegenError::FailClosed("too many periodic handlers".into()))?;
        let periodic_table = if periodic.is_empty() {
            ptr.const_null()
        } else {
            let table = self.llvm.add_global(
                periodic_ty.array_type(periodic_count),
                None,
                &symbol(actor.id, "periodic"),
            );
            table.set_linkage(Linkage::Internal);
            table.set_constant(true);
            table.set_initializer(&periodic_ty.const_array(&periodic));
            table.as_pointer_value()
        };
        let spawn = runtime_abi::declare(self.ctx, self.llvm, "hew_actor_construct_native")?;
        let callback = |suffix| {
            self.llvm
                .get_function(&symbol(actor.id, suffix))
                .map(|function| function.as_global_value().as_pointer_value())
                .ok_or_else(|| CodegenError::FailClosed("missing actor callback".into()))
        };
        let stop_release = if actor.stop.is_empty() {
            ptr.const_null()
        } else {
            callback("stop_release")?
        };
        use hew_runtime::internal::types::HewOverflowPolicy as Policy;
        let overflow = match actor.overflow {
            hew_mir::physical::SemActorOverflow::Block => Policy::Block,
            hew_mir::physical::SemActorOverflow::DropNew => Policy::DropNew,
            hew_mir::physical::SemActorOverflow::DropOld => Policy::DropOld,
            hew_mir::physical::SemActorOverflow::Fail => Policy::Fail,
            hew_mir::physical::SemActorOverflow::Coalesce => Policy::Coalesce,
        } as u64;
        let (coalesce_key, coalesce_fallback) = match &actor.coalesce {
            None => (ptr.const_null(), Policy::DropNew),
            Some(coalesce) => (
                callback("coalesce_same_key")?,
                match coalesce.fallback {
                    SemCoalesceFallback::DropNew => Policy::DropNew,
                    SemCoalesceFallback::DropOld => Policy::DropOld,
                    SemCoalesceFallback::Fail => Policy::Fail,
                },
            ),
        };
        let coalesce_fallback = coalesce_fallback as u64;
        let state_release = match self.module.actor_recipes[&actor.state_ty].destroy {
            Some(action)
                if self.module.releases.suspends(action)
                    || self.module.releases.raises_fault(action) =>
            {
                callback("state_release")?
            }
            _ => ptr.const_null(),
        };
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("actor construction lacks its invocation owner".into())
        })?;
        let construction = frame.state;
        let rejected = self
            .builder
            .build_alloca(ptr, "spawn.rejected.release")
            .llvm_ctx("allocate rejected state cleanup cursor")?;
        self.builder
            .build_store(rejected, ptr.const_null())
            .llvm_ctx("initialize rejected state cleanup cursor")?;
        let token = self
            .builder
            .build_call(
                spawn,
                &[
                    state.into(),
                    size_ty.const_int(allocation_size, false).into(),
                    callback("dispatch")?.into(),
                    callback("state_drop")?.into(),
                    stop_release.into(),
                    capacity.into(),
                    waiters.into(),
                    self.ctx.i32_type().const_int(overflow, false).into(),
                    self.ctx
                        .i64_type()
                        .const_int(actor.max_heap_bytes.unwrap_or(0), false)
                        .into(),
                    callback("sys_dispatch")?.into(),
                    if actor.crash.is_some() {
                        callback("on_crash")?
                    } else {
                        ptr.const_null()
                    }
                    .into(),
                    self.active_fault.into(),
                    coalesce_key.into(),
                    self.ctx
                        .i32_type()
                        .const_int(coalesce_fallback, false)
                        .into(),
                    state_release.into(),
                    rejected.into(),
                    construction.into(),
                    self.ctx
                        .i32_type()
                        .const_int(u64::from(actor.max_heap_bytes.is_some()), false)
                        .into(),
                    self.llvm
                        .get_global(&symbol(actor.id, "state_layout"))
                        .ok_or_else(|| {
                            CodegenError::FailClosed(
                                "actor state descriptor was not emitted".into(),
                            )
                        })?
                        .as_pointer_value()
                        .into(),
                ],
                "spawn.token",
            )
            .llvm_ctx("reserve actor identity and cleanup")?
            .try_as_basic_value()
            .basic()
            .unwrap()
            .into_int_value();
        let cursor = self
            .builder
            .build_load(ptr, rejected, "spawn.rejected.cursor")
            .llvm_ctx("take rejected state cleanup cursor")?
            .into_pointer_value();
        release::drain(&self.value_emitter(), Some(frame), cursor)?;
        self.store(result, token.into())?;
        let missing = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                token,
                size_ty.const_zero(),
                "spawn.missing",
            )
            .llvm_ctx("check actor reservation")?;
        let unavailable = self.ctx.append_basic_block(self.value, "spawn.unavailable");
        let initialize = self.ctx.append_basic_block(self.value, "spawn.initialize");
        let rollback = self.ctx.append_basic_block(self.value, "spawn.rollback");
        let complete = self.ctx.append_basic_block(self.value, "spawn.complete");
        self.builder
            .build_conditional_branch(missing, unavailable, initialize)
            .llvm_ctx("enter actor construction")?;
        self.builder.position_at_end(unavailable);
        // Reservation consumed state, but init has not consumed its parameters.
        self.release_init_arguments(&handed)?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish refused actor construction")?;
        let unavailable_end = self.builder.get_insert_block().unwrap();
        self.builder.position_at_end(initialize);
        // `init` consumes its arguments as the new actor, so they change owner
        // together with the state.
        let arguments = self.argument_table(frame, &handed, "spawn.init.arguments")?;
        let prepare = get_or_declare_external(
            self.llvm,
            "hew_actor_prepare_managed_state",
            self.ctx.i32_type().fn_type(
                &[
                    size_ty.into(),
                    ptr.into(),
                    ptr.into(),
                    size_ty.into(),
                    ptr.into(),
                ],
                false,
            ),
        )?;
        let poll = self
            .ctx
            .append_basic_block(self.value, "spawn.managed.poll");
        let pending = self
            .ctx
            .append_basic_block(self.value, "spawn.managed.pending");
        let ready = self
            .ctx
            .append_basic_block(self.value, "spawn.managed.ready");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("prepare initial actor ownership")?;
        self.builder.position_at_end(poll);
        let status = call_value(
            &self.builder,
            prepare,
            &[
                token.into(),
                construction.into(),
                arguments.into(),
                size_ty.const_int(handed.len() as u64, false).into(),
                self.active_fault.into(),
            ],
            "spawn.managed.status",
        )?
        .into_int_value();
        let refused = self
            .ctx
            .append_basic_block(self.value, "spawn.managed.refused");
        self.builder
            .build_switch(
                status,
                refused,
                &[
                    (self.ctx.i32_type().const_zero(), pending),
                    (self.ctx.i32_type().const_int(1, false), ready),
                ],
            )
            .llvm_ctx("route initial managed adoption")?;
        self.builder.position_at_end(refused);
        self.release_init_arguments(&handed)?;
        self.builder
            .build_unconditional_branch(rollback)
            .llvm_ctx("roll back a refused adoption")?;
        self.builder.position_at_end(pending);
        frame.suspend(
            self.ctx,
            &self.builder,
            TurnWait::Named(HewTurnWait::Unnamed),
            poll,
        )?;
        self.builder.position_at_end(ready);
        for body in actor.init.iter().chain(&actor.start).copied() {
            let callable = callable(self.module, body)?;
            let mut arguments: Vec<BasicMetadataValueEnum<'ctx>> = vec![state.into()];
            if Some(body) == actor.init {
                for (source, parameter) in init_arguments.iter().zip(callable.params.iter().skip(1))
                {
                    arguments.push(match parameter.carrier {
                        ParamCarrier::Direct => self.load(*source, "init.argument")?.into(),
                        ParamCarrier::Indirect => self.slots[source.0 as usize].into(),
                    });
                }
            }
            arguments.push(self.active_fault.into());
            let status = if callable.is_resumable {
                self.emit_resumable_call(body, &arguments, &[], false)?
            } else {
                call_value(
                    &self.builder,
                    self.functions[&body],
                    &arguments,
                    "actor.init.status",
                )?
                .into_int_value()
            };
            let next = self.ctx.append_basic_block(self.value, "actor.initialized");
            let ok = self
                .builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    self.ctx.i32_type().const_zero(),
                    "actor.init.ok",
                )
                .llvm_ctx("check actor initialization")?;
            self.builder
                .build_conditional_branch(ok, next, rollback)
                .llvm_ctx("select construction rollback")?;
            self.builder.position_at_end(next);
        }
        let publish = get_or_declare_external(
            self.llvm,
            "hew_actor_publish_native",
            self.ctx.i32_type().fn_type(
                &[
                    size_ty.into(),
                    ptr.into(),
                    size_ty.into(),
                    ptr.into(),
                    ptr.into(),
                ],
                false,
            ),
        )?;
        let status = call_value(
            &self.builder,
            publish,
            &[
                token.into(),
                periodic_table.into(),
                size_ty.const_int(u64::from(periodic_count), false).into(),
                construction.into(),
                self.active_fault.into(),
            ],
            "spawn.publication.status",
        )?
        .into_int_value();
        let ok = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "spawn.published",
            )
            .llvm_ctx("check actor publication")?;
        self.builder
            .build_conditional_branch(ok, complete, rollback)
            .llvm_ctx("publish or roll back actor")?;
        let published_end = self.builder.get_insert_block().unwrap();
        self.builder.position_at_end(rollback);
        // Terminal cleanup runs on a separate activation. Publish the same
        // unwind disposition as an in-frame release before handing it off.
        release::publish_fault(&self.value_emitter(), frame)?;
        let abort = runtime_abi::declare(self.ctx, self.llvm, "hew_actor_abort_construction")?;
        self.builder
            .build_call(
                abort,
                &[token.into(), construction.into(), self.active_fault.into()],
                "",
            )
            .llvm_ctx("return construction to terminal cleanup")?;
        self.emit_actor_wait(result, None, None, true)?;
        let identity = self.load(result, "spawn.rollback.identity")?;
        self.value_emitter().destroy_loaded_value(
            identity,
            self.slot_layout(result)?,
            DestroyAction::ActorRelease,
        )?;
        self.store(result, size_ty.const_zero().into())?;
        self.builder
            .build_unconditional_branch(complete)
            .llvm_ctx("finish construction rollback")?;
        let rollback_end = self.builder.get_insert_block().unwrap();
        self.builder.position_at_end(complete);
        let outcome = self
            .builder
            .build_phi(self.ctx.i32_type(), "spawn.status")
            .llvm_ctx("join actor construction")?;
        outcome.add_incoming(&[
            (&self.ctx.i32_type().const_int(1, false), unavailable_end),
            (&self.ctx.i32_type().const_int(1, false), rollback_end),
            (&self.ctx.i32_type().const_zero(), published_end),
        ]);
        Ok(outcome.as_basic_value().into_int_value())
    }

    /// The stream owns the request until first pull. A declared failure edge
    /// also supplies the item descriptor for terminal delivery errors.
    fn emit_actor_stream_start(
        &self,
        actor: &SemActor,
        message: u32,
        sources: &[StorageId],
        metadata: PointerValue<'ctx>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let [target, payload] = sources else {
            return Err(CodegenError::FailClosed(
                "stream start requires its target and request payload".into(),
            ));
        };
        let handler = actor
            .handlers
            .iter()
            .find(|handler| handler.message_id == message)
            .ok_or_else(|| CodegenError::FailClosed("stream start lacks its producer".into()))?;
        let wrapper_ty = message_type(self.module, self.ctx, handler)?;
        let target_data = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target_data, None);
        let size = target_data.get_abi_size(&wrapper_ty);
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let refused = self
            .ctx
            .append_basic_block(self.value, "stream.start.refused");
        let done = self.ctx.append_basic_block(self.value, "stream.start.done");
        let wrapper = {
            let allocate = get_or_declare_external(
                self.llvm,
                "hew_actor_payload_try_alloc",
                ptr.fn_type(&[size_ty.into()], false),
            )?;
            let wrapper = call_value(
                &self.builder,
                allocate,
                &[size_ty.const_int(size, false).into()],
                "stream.start.allocate",
            )?
            .into_pointer_value();
            let allocated = self
                .ctx
                .append_basic_block(self.value, "stream.start.allocated");
            let missing = self
                .builder
                .build_is_null(wrapper, "stream.start.no_memory")
                .llvm_ctx("check request allocation")?;
            self.builder
                .build_conditional_branch(missing, refused, allocated)
                .llvm_ctx("branch on request allocation")?;
            self.builder.position_at_end(allocated);
            wrapper
        };
        initialize_message_occupancy(self.module, self.ctx, &self.builder, handler, wrapper)?;
        let fields = self
            .load(*payload, "stream.start.payload")?
            .into_struct_value();
        let sink_index = u32::try_from(handler.params.len() - 1)
            .map_err(|_| CodegenError::FailClosed("stream sink index exceeds u32".into()))?;
        let sink = self
            .builder
            .build_extract_value(fields, sink_index, "stream.result.sink")
            .llvm_ctx("load actor stream sink")?;
        {
            let item = handler.stream.as_ref().ok_or_else(|| {
                CodegenError::FailClosed("actor stream lacks its item type".into())
            })?;
            let glue = self
                .module
                .variant_glue
                .iter()
                .find(|glue| &glue.ty == item)
                .ok_or_else(|| {
                    CodegenError::FailClosed("actor stream lacks its result recipe".into())
                })?;
            let writer = ask::ask_result_thunk(
                self.ctx,
                self.target_data,
                self.llvm,
                self.module,
                glue,
                item,
                false,
            )?;
            let is_error = self.stream_error_test(glue)?;
            let register = get_or_declare_external(
                self.llvm,
                "hew_actor_stream_result",
                self.ctx
                    .void_type()
                    .fn_type(&[ptr.into(), ptr.into(), ptr.into()], false),
            )?;
            self.builder
                .build_call(
                    register,
                    &[
                        sink.into(),
                        writer.as_global_value().as_pointer_value().into(),
                        is_error.as_global_value().as_pointer_value().into(),
                    ],
                    "",
                )
                .llvm_ctx("bind actor stream failure writer")?;
        }
        for (index, ty) in handler.params.iter().enumerate() {
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("request index exceeds u32".into()))?;
            let slot = self
                .builder
                .build_struct_gep(wrapper_ty, wrapper, index + 1, "stream.start.field")
                .llvm_ctx("address request field")?;
            let field = self
                .builder
                .build_extract_value(fields, index, "stream.start.value")
                .llvm_ctx("read request field")?;
            let layout = self.module.target.layout(ty).ok_or_else(|| {
                CodegenError::FailClosed("stream request field lacks its layout".into())
            })?;
            self.value_emitter().store_value(slot, layout, field)?;
        }
        let drop = self
            .llvm
            .get_function(&message_symbol(actor.id, message))
            .ok_or_else(|| {
                CodegenError::FailClosed("stream request lacks its payload destructor".into())
            })?;
        let mut request = CallArgs::new();
        request.push(self.load_actor_target(*target, "stream.start.target")?);
        request.push(self.ctx.i32_type().const_int(u64::from(message), false));
        request.pass_wrapper(wrapper, false);
        request.push(size_ty.const_int(size, false));
        request.push(drop.as_global_value().as_pointer_value());
        let stamp = sender_stamp(
            self.ctx,
            self.llvm,
            &self.builder,
            Some((self.invocation_state(), metadata)),
        )?;
        request.push(message_release(self.llvm, self.ctx, actor.id, message));
        request.lend(stamp);
        request.push(message_layout(self.llvm, actor.id, message)?);
        request.push(sink);
        let register = get_or_declare_external(
            self.llvm,
            "hew_actor_stream_request",
            self.ctx.i32_type().fn_type(
                &[
                    size_ty.into(),
                    self.ctx.i32_type().into(),
                    ptr.into(),
                    size_ty.into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                ],
                false,
            ),
        )?;
        let status = request
            .value(&self.builder, register, "stream.request")?
            .into_int_value();
        coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, stamp)?;
        let taken = self
            .ctx
            .append_basic_block(self.value, "stream.start.taken");
        let failed = self
            .ctx
            .append_basic_block(self.value, "stream.start.failed");
        let admitted = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "stream.start.admitted",
            )
            .llvm_ctx("check request admission")?;
        self.builder
            .build_conditional_branch(admitted, taken, refused)
            .llvm_ctx("select request admission")?;
        self.builder.position_at_end(taken);
        self.clear_owned(*payload)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish admitted stream start")?;
        self.builder.position_at_end(refused);
        self.discard_pending_message(*payload)?;
        self.builder
            .build_unconditional_branch(failed)
            .llvm_ctx("finish refused stream start")?;
        self.builder.position_at_end(failed);
        self.initialize_active_fault(HEW_TRAP_ACTOR_SEND_FAILED)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish failed stream start")?;
        self.builder.position_at_end(done);
        let outcome = self
            .builder
            .build_phi(self.ctx.i32_type(), "stream.start.status")
            .llvm_ctx("join stream start outcome")?;
        outcome.add_incoming(&[
            (&self.ctx.i32_type().const_zero(), taken),
            (&self.ctx.i32_type().const_int(1, false), failed),
        ]);
        Ok(outcome.as_basic_value().into_int_value())
    }

    fn emit_actor_timer(
        &self,
        actor: &SemActor,
        message: u32,
        policy: hew_types::actor_delivery::SendPolicy,
        sources: &[StorageId],
        metadata: PointerValue<'ctx>,
        result: Option<StorageId>,
    ) -> CodegenResult<IntValue<'ctx>> {
        let [target, after, overdue, has_overdue, payload] = sources else {
            return Err(CodegenError::FailClosed(
                "timer requires its owner, timing and payload".into(),
            ));
        };
        let result = result.ok_or_else(|| {
            CodegenError::FailClosed("timer lacks its cancellation handle".into())
        })?;
        let handler = actor
            .handlers
            .iter()
            .find(|handler| handler.message_id == message && handler.owes_no_reply())
            .ok_or_else(|| {
                CodegenError::FailClosed("timer lost its exact handler protocol".into())
            })?;
        let wrapper_ty = message_type(self.module, self.ctx, handler)?;
        let target_data = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target_data, None);
        let size = target_data.get_abi_size(&wrapper_ty);
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let use_inline = size <= hew_runtime::cow_envelope::INLINE_PAYLOAD_CAP as u64;
        let failed = self.ctx.append_basic_block(self.value, "timer.failed");
        let accepted = self.ctx.append_basic_block(self.value, "timer.accepted");
        let done = self.ctx.append_basic_block(self.value, "timer.done");
        let entry = self.value.get_first_basic_block().unwrap();
        // The runtime reports a refused account seal here; allocation failure
        // reaches the same failure edge with the zero written first.
        let status = coro::entry_storage_aligned(
            self.ctx,
            entry,
            self.ctx.i32_type().into(),
            4,
            "timer.seal.status",
        )?;
        self.builder
            .build_store(status, self.ctx.i32_type().const_zero())
            .llvm_ctx("initialize timer seal status")?;
        let wrapper = if use_inline {
            let entry = self.value.get_first_basic_block().unwrap();
            let slot = coro::entry_storage_aligned(
                self.ctx,
                entry,
                wrapper_ty.into(),
                16,
                "timer.wrapper",
            )?;
            coro::emit_lifetime_start(self.ctx, self.llvm, &self.builder, slot)?;
            slot
        } else {
            let allocate = get_or_declare_external(
                self.llvm,
                "hew_actor_payload_try_alloc",
                ptr.fn_type(&[size_ty.into()], false),
            )?;
            let wrapper = call_value(
                &self.builder,
                allocate,
                &[size_ty.const_int(size, false).into()],
                "timer.wrapper",
            )?
            .into_pointer_value();
            let allocated = self.ctx.append_basic_block(self.value, "timer.allocated");
            let missing = self
                .builder
                .build_is_null(wrapper, "timer.no_memory")
                .llvm_ctx("check timer wrapper allocation")?;
            self.builder
                .build_conditional_branch(missing, failed, allocated)
                .llvm_ctx("route timer allocation")?;
            self.builder.position_at_end(allocated);
            wrapper
        };
        initialize_message_occupancy(self.module, self.ctx, &self.builder, handler, wrapper)?;
        let fields = self.load(*payload, "timer.payload")?.into_struct_value();
        for (index, ty) in handler.params.iter().enumerate() {
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("timer field index overflow".into()))?;
            let slot = self
                .builder
                .build_struct_gep(wrapper_ty, wrapper, index + 1, "timer.field")
                .llvm_ctx("address timer field")?;
            let value = self
                .builder
                .build_extract_value(fields, index, "timer.value")
                .llvm_ctx("read timer field")?;
            let layout =
                self.module.target.layout(ty).ok_or_else(|| {
                    CodegenError::FailClosed("timer field lacks its layout".into())
                })?;
            self.value_emitter().store_value(slot, layout, value)?;
        }
        let schedule = get_or_declare_external(
            self.llvm,
            if use_inline {
                "hew_actor_timer_new_inline"
            } else {
                "hew_actor_timer_new"
            },
            ptr.fn_type(
                &[
                    size_ty.into(),
                    self.ctx.i32_type().into(),
                    ptr.into(),
                    size_ty.into(),
                    ptr.into(),
                    ptr.into(),
                    self.ctx.i64_type().into(),
                    self.ctx.i64_type().into(),
                    self.ctx.bool_type().into(),
                    self.ctx.bool_type().into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                    ptr.into(),
                ],
                false,
            ),
        )?;
        let drop = self
            .llvm
            .get_function(&message_symbol(actor.id, message))
            .ok_or_else(|| CodegenError::FailClosed("timer lacks its payload destructor".into()))?;
        let mut arguments = CallArgs::new();
        arguments.push(self.load(*target, "timer.owner")?);
        arguments.push(self.ctx.i32_type().const_int(u64::from(message), false));
        arguments.pass_wrapper(wrapper, use_inline);
        arguments.push(size_ty.const_int(size, false));
        arguments.push(drop.as_global_value().as_pointer_value());
        arguments.push(message_release(self.llvm, self.ctx, actor.id, message));
        arguments.push(self.load(*after, "timer.after")?);
        arguments.push(self.load(*overdue, "timer.overdue")?);
        arguments.push(self.load(*has_overdue, "timer.has_overdue")?);
        let reject = policy == hew_types::actor_delivery::SendPolicy::Reject;
        arguments.push(self.ctx.bool_type().const_int(u64::from(reject), false));
        arguments.push(
            self.frame
                .as_ref()
                .ok_or_else(|| CodegenError::FailClosed("timer lacks its invocation".into()))?
                .state,
        );
        arguments.push(message_layout(self.llvm, actor.id, message)?);
        arguments.lend(metadata);
        arguments.lend(status);
        let timer = arguments
            .value(&self.builder, schedule, "timer.handle")?
            .into_pointer_value();
        if use_inline {
            coro::emit_lifetime_end(self.ctx, self.llvm, &self.builder, wrapper)?;
        }
        let missing = self
            .builder
            .build_is_null(timer, "timer.not_scheduled")
            .llvm_ctx("check timer registration")?;
        self.builder
            .build_conditional_branch(missing, failed, accepted)
            .llvm_ctx("route timer registration")?;
        self.builder.position_at_end(accepted);
        self.store(result, timer.into())?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish accepted timer")?;
        self.builder.position_at_end(failed);
        let sealed = self
            .builder
            .build_load(self.ctx.i32_type(), status, "timer.seal.status")
            .llvm_ctx("read timer seal status")?
            .into_int_value();
        let unsealed = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                sealed,
                self.ctx.i32_type().const_zero(),
                "timer.seal.refused",
            )
            .llvm_ctx("classify timer refusal")?;
        let code = self
            .builder
            .build_select(
                unsealed,
                self.ctx.i32_type().const_int(
                    hew_runtime::internal::types::HEW_TRAP_HEAP_EXCEEDED as u64,
                    true,
                ),
                self.ctx.i32_type().const_int(
                    hew_runtime::internal::types::HEW_TRAP_ACTOR_SEND_FAILED as u64,
                    true,
                ),
                "timer.fault",
            )
            .llvm_ctx("select timer fault")?
            .into_int_value();
        self.initialize_active_fault_value(code)?;
        self.discard_pending_message(*payload)?;
        let failed_end = self.builder.get_insert_block().unwrap();
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish failed timer")?;
        self.builder.position_at_end(done);
        let status = self
            .builder
            .build_phi(self.ctx.i32_type(), "timer.status")
            .llvm_ctx("join timer status")?;
        status.add_incoming(&[
            (&self.ctx.i32_type().const_zero(), accepted),
            (&self.ctx.i32_type().const_int(1, false), failed_end),
        ]);
        Ok(status.as_basic_value().into_int_value())
    }

    fn submission_snapshot(
        &self,
        message: inkwell::values::StructValue<'ctx>,
    ) -> CodegenResult<inkwell::values::StructValue<'ctx>> {
        Ok(self
            .builder
            .build_extract_value(message, 3, "submission.metadata")
            .llvm_ctx("read sealed metadata")?
            .into_struct_value())
    }

    fn drop_submission_snapshot(
        &self,
        snapshot: inkwell::values::StructValue<'ctx>,
    ) -> CodegenResult<()> {
        let data = self
            .builder
            .build_extract_value(snapshot, 0, "metadata.backing")
            .llvm_ctx("take metadata byte owner")?;
        let release = external_drop(self.ctx, self.llvm, "hew_bytes_drop_managed")?;
        self.runtime_call_void(release, &[data.into()], "hew_bytes_drop_managed")
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "typed submission operands and cleanup edge"
    )]
    fn emit_actor_submit(
        &self,
        actor: &SemActor,
        policy: hew_types::actor_delivery::SendPolicy,
        admission: hew_types::actor_delivery::Admission,
        message_ty: &ResolvedTy,
        result_ty: &ResolvedTy,
        source: StorageId,
        destination: StorageId,
        unwind: Option<&PhysicalEdge>,
    ) -> CodegenResult<()> {
        let ResolvedTy::Named { args, .. } = message_ty else {
            return Err(CodegenError::FailClosed(
                "message has no typed payload".into(),
            ));
        };
        let Some(ResolvedTy::Tuple(params)) = args.get(1) else {
            return Err(CodegenError::FailClosed(
                "message payload is not a protocol tuple".into(),
            ));
        };
        let handler = actor
            .handlers
            .iter()
            .find(|handler| handler.owes_no_reply() && handler.params == *params)
            .ok_or_else(|| {
                CodegenError::FailClosed(
                    "message payload has no exact actor protocol signature".into(),
                )
            })?;
        let object = self.load(source, "submission.message")?.into_struct_value();
        let target = self
            .builder
            .build_extract_value(object, 0, "submission.target")
            .llvm_ctx("read message target")?;
        let member = self
            .builder
            .build_extract_value(object, 1, "submission.member")
            .llvm_ctx("read message member")?;
        let fields = self
            .builder
            .build_extract_value(object, 2, "submission.payload")
            .llvm_ctx("read message payload")?
            .into_struct_value();
        let wrapper_ty = message_type(self.module, self.ctx, handler)?;
        let target_data = self.target_data;
        let size_ty = self.ctx.ptr_sized_int_type(target_data, None);
        let size = target_data.get_abi_size(&wrapper_ty);
        let ptr = self.ctx.ptr_type(AddressSpace::default());
        let use_inline = size <= hew_runtime::cow_envelope::INLINE_PAYLOAD_CAP as u64;
        let (wrapper, inline_wrapper, oom_and_submitted) = if use_inline {
            let entry = self.value.get_first_basic_block().unwrap();
            let slot = coro::entry_storage_aligned(
                self.ctx,
                entry,
                wrapper_ty.into(),
                16,
                "submission.wrapper",
            )?;
            coro::emit_lifetime_start(self.ctx, self.llvm, &self.builder, slot)?;
            (slot, Some(slot), None)
        } else {
            let submitted = self.ctx.append_basic_block(self.value, "submission.result");
            let allocate = get_or_declare_external(
                self.llvm,
                "hew_actor_payload_try_alloc",
                ptr.fn_type(&[size_ty.into()], false),
            )?;
            let wrapper = self
                .builder
                .build_call(
                    allocate,
                    &[size_ty.const_int(size, false).into()],
                    "submission.allocate",
                )
                .llvm_ctx("allocate unpublished message wrapper")?
                .try_as_basic_value()
                .basic()
                .ok_or_else(|| CodegenError::FailClosed("message allocation returned void".into()))?
                .into_pointer_value();
            let allocated = self
                .ctx
                .append_basic_block(self.value, "submission.allocated");
            let oom = self.ctx.append_basic_block(self.value, "submission.oom");
            let failed = self
                .builder
                .build_is_null(wrapper, "submission.no_memory")
                .llvm_ctx("check message allocation")?;
            self.builder
                .build_conditional_branch(failed, oom, allocated)
                .llvm_ctx("branch on message allocation")?;
            self.builder.position_at_end(oom);
            self.builder
                .build_unconditional_branch(submitted)
                .llvm_ctx("return allocation failure")?;
            self.builder.position_at_end(allocated);
            (wrapper, None, Some((oom, submitted)))
        };
        initialize_message_occupancy(self.module, self.ctx, &self.builder, handler, wrapper)?;
        for (index, ty) in params.iter().enumerate() {
            let index = u32::try_from(index)
                .map_err(|_| CodegenError::FailClosed("message index exceeds u32".into()))?;
            let slot = self
                .builder
                .build_struct_gep(wrapper_ty, wrapper, index + 1, "submission.field")
                .llvm_ctx("address message field")?;
            let field = self
                .builder
                .build_extract_value(fields, index, "submission.value")
                .llvm_ctx("read message field")?;
            let layout =
                self.module.target.layout(ty).ok_or_else(|| {
                    CodegenError::FailClosed("message field lacks its layout".into())
                })?;
            self.value_emitter().store_value(slot, layout, field)?;
        }
        let drop = self
            .llvm
            .get_function(&message_symbol(actor.id, handler.message_id))
            .ok_or_else(|| {
                CodegenError::FailClosed("message lacks its exact payload destructor".into())
            })?;
        let mut request = CallArgs::new();
        request.push(target);
        request.push(member);
        request.pass_wrapper(wrapper, use_inline);
        request.push(size_ty.const_int(size, false));
        request.push(drop.as_global_value().as_pointer_value());
        let dispatch = self
            .llvm
            .get_function(&symbol(actor.id, "dispatch"))
            .ok_or_else(|| {
                CodegenError::FailClosed("submission lacks its actor dispatch key".into())
            })?;
        let immediate = admission == hew_types::actor_delivery::Admission::Immediate;
        let can_wait = !(immediate
            || (admission == hew_types::actor_delivery::Admission::Local
                && handler_is_provider_free(self.module, handler)));
        let (status, refused, discarded) = self.emit_actor_submission(
            &request,
            inline_wrapper,
            message_release(self.llvm, self.ctx, actor.id, handler.message_id),
            message_layout(self.llvm, actor.id, handler.message_id)?,
            source,
            self.submission_snapshot(object)?,
            unwind,
            policy,
            immediate,
            can_wait,
            dispatch.as_global_value().as_pointer_value(),
            true,
        )?;
        let (final_status, final_refusal, final_dropped) =
            if let Some((oom, submitted)) = oom_and_submitted {
                let admission_block = self.builder.get_insert_block().unwrap();
                self.builder
                    .build_unconditional_branch(submitted)
                    .llvm_ctx("join admission outcome")?;
                self.builder.position_at_end(submitted);
                let outcome = self
                    .builder
                    .build_phi(self.ctx.i32_type(), "submission.outcome")
                    .llvm_ctx("join submission status")?;
                outcome.add_incoming(&[
                    (
                        &self.ctx.i32_type().const_int(
                            hew_runtime::internal::types::AskError::SendFailed as u64,
                            false,
                        ),
                        oom,
                    ),
                    (&status, admission_block),
                ]);
                let refusal = self
                    .builder
                    .build_phi(self.ctx.bool_type(), "submission.refusal")
                    .llvm_ctx("join refusal evidence")?;
                let dropped = self
                    .builder
                    .build_phi(self.ctx.bool_type(), "submission.discarded")
                    .llvm_ctx("join discard outcome")?;
                refusal.add_incoming(&[
                    (&self.ctx.bool_type().const_int(1, false), oom),
                    (&refused, admission_block),
                ]);
                dropped.add_incoming(&[
                    (&self.ctx.bool_type().const_zero(), oom),
                    (&discarded, admission_block),
                ]);
                (
                    outcome.as_basic_value().into_int_value(),
                    refusal.as_basic_value().into_int_value(),
                    dropped.as_basic_value().into_int_value(),
                )
            } else {
                (status, refused, discarded)
            };

        self.write_actor_delivery_result(
            final_status,
            final_refusal,
            final_dropped,
            object,
            result_ty,
            destination,
        )
    }

    #[allow(
        clippy::too_many_arguments,
        reason = "typed admission evidence and original message"
    )]
    fn write_actor_delivery_result(
        &self,
        status: IntValue<'ctx>,
        refused: IntValue<'ctx>,
        discarded: IntValue<'ctx>,
        message: inkwell::values::StructValue<'ctx>,
        result_ty: &ResolvedTy,
        destination: StorageId,
    ) -> CodegenResult<()> {
        let result = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *result_ty)
            .ok_or_else(|| CodegenError::FailClosed("submission lacks its result recipe".into()))?;
        let ok_tag = result
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultOk)
            .ok_or_else(|| CodegenError::FailClosed("submission lacks Result.Ok role".into()))?;
        let err_tag = result
            .runtime_tag(hew_mir::RuntimeVariantRole::ResultErr)
            .ok_or_else(|| CodegenError::FailClosed("submission lacks Result.Err role".into()))?;
        let delivery_ty = &result.variants[ok_tag as usize].fields[0].ty;
        let error_ty = &result.variants[err_tag as usize].fields[0].ty;
        let delivery_glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *delivery_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("submission lacks its Delivery recipe".into())
            })?;
        let accepted_tag = delivery_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::DeliveryAccepted)
            .ok_or_else(|| {
                CodegenError::FailClosed("Delivery lacks its Accepted runtime role".into())
            })?;
        let discarded_tag = delivery_glue
            .runtime_tag(hew_mir::RuntimeVariantRole::DeliveryDiscarded)
            .ok_or_else(|| {
                CodegenError::FailClosed("Delivery lacks its Discarded runtime role".into())
            })?;
        let error = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *error_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("submission lacks its ActorError recipe".into())
            })?;
        let rejected_tag = error
            .runtime_tag(hew_mir::RuntimeVariantRole::ActorErrorRejected)
            .ok_or_else(|| {
                CodegenError::FailClosed("ActorError lacks its Rejected runtime role".into())
            })?;
        let failure_ty = &error.variants[rejected_tag as usize].fields[0].ty;
        let failure = self
            .module
            .aggregate_glue
            .iter()
            .find(|glue| glue.ty == *failure_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("submission lacks its SendFailure recipe".into())
            })?;
        let reason_ty = &failure.fields[0].ty;
        let success = self
            .ctx
            .append_basic_block(self.value, "submission.accepted");
        let failure_block = self.ctx.append_basic_block(self.value, "submission.failed");
        let rejected = self
            .ctx
            .append_basic_block(self.value, "submission.rejected");
        let uncertain = self
            .ctx
            .append_basic_block(self.value, "submission.uncertain");
        let done = self.ctx.append_basic_block(self.value, "submission.done");
        let accepted = self
            .builder
            .build_int_compare(
                IntPredicate::EQ,
                status,
                self.ctx.i32_type().const_zero(),
                "submission.accepted",
            )
            .llvm_ctx("classify admission outcome")?;
        self.builder
            .build_conditional_branch(accepted, success, failure_block)
            .llvm_ctx("route admission result")?;
        self.builder.position_at_end(success);
        self.drop_submission_snapshot(self.submission_snapshot(message)?)?;
        let delivery_tag = self
            .builder
            .build_select(
                discarded,
                self.ctx
                    .i8_type()
                    .const_int(u64::from(discarded_tag), false),
                self.ctx.i8_type().const_int(u64::from(accepted_tag), false),
                "delivery.tag",
            )
            .llvm_ctx("select delivery variant")?
            .into_int_value();
        let delivery = self.actor_unit_variant(delivery_ty, delivery_tag)?;
        self.write_variant_value(
            self.slots[destination.0 as usize],
            ok_tag,
            &[delivery],
            result.id,
        )?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish delivery")?;
        self.builder.position_at_end(failure_block);
        self.builder
            .build_conditional_branch(refused, rejected, uncertain)
            .llvm_ctx("return the message only on proven nonadmission")?;
        self.builder.position_at_end(uncertain);
        self.drop_submission_snapshot(self.submission_snapshot(message)?)?;
        self.emit_ask_result(destination, status, None, delivery_ty, None)?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish unknown delivery")?;
        self.builder.position_at_end(rejected);
        let reason = self.actor_send_error_reason(status, reason_ty)?;
        let failure = self.ask_record(failure_ty, &[reason, message.into()])?;
        let slot = self.value_emitter().entry_scratch(
            llvm_type(
                self.ctx,
                &self
                    .module
                    .target
                    .layout(error_ty)
                    .ok_or_else(|| CodegenError::FailClosed("ActorError lacks layout".into()))?
                    .repr,
            )?,
            "submission.error",
        )?;
        self.write_variant_value(slot, rejected_tag, &[failure], error.id)?;
        let error_value = self.value_emitter().load_value(
            slot,
            self.module.target.layout(error_ty).unwrap(),
            "submission.rejected.error",
        )?;
        self.write_variant_value(
            self.slots[destination.0 as usize],
            err_tag,
            &[error_value],
            result.id,
        )?;
        self.builder
            .build_unconditional_branch(done)
            .llvm_ctx("finish rejected submission")?;
        self.builder.position_at_end(done);
        Ok(())
    }

    /// Translate runtime refusal status through the same SendError roles for
    /// mailbox submissions and returned completion requests.
    pub(super) fn actor_send_error_reason(
        &self,
        status: IntValue<'ctx>,
        reason_ty: &ResolvedTy,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let reason = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *reason_ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("submission lacks its SendError recipe".into())
            })?;
        use hew_mir::RuntimeVariantRole as Role;
        use hew_runtime::internal::types::AskError;
        let mut reason_tag = self.ctx.i8_type().const_zero();
        for code in AskError::ALL
            .iter()
            .copied()
            .filter(|code| *code != AskError::None)
        {
            let role = match code {
                AskError::MailboxFull => Role::SendErrorFull,
                AskError::ActorStopped | AskError::OrphanedAsk | AskError::StaleRef => {
                    Role::SendErrorDead
                }
                AskError::ActorRestarting => Role::SendErrorRestarting,
                AskError::NodeNotRunning | AskError::LocalShutdown => Role::SendErrorLocalShutdown,
                AskError::RoutingFailed | AskError::Partition => Role::SendErrorPartition,
                AskError::Unauthorized => Role::SendErrorUnauthorized,
                AskError::EncodeFailed
                | AskError::DecodeFailure
                | AskError::PayloadSizeMismatch => Role::SendErrorInvalidMessage,
                AskError::MessageTooLarge => Role::SendErrorMessageTooLarge,
                AskError::Timeout | AskError::NoRunnableWork => Role::SendErrorTimedOut,
                AskError::Cancelled => Role::SendErrorCancelled,
                AskError::VersionMismatch => Role::SendErrorVersionMismatch,
                AskError::ConnectionDropped | AskError::MonitorLost => Role::SendErrorClosed,
                _ => Role::SendErrorBackpressure,
            };
            let tag = reason.runtime_tag(role).ok_or_else(|| {
                CodegenError::FailClosed("send refusal lacks its semantic tag".into())
            })?;
            let matches = self
                .builder
                .build_int_compare(
                    IntPredicate::EQ,
                    status,
                    self.ctx.i32_type().const_int(code as u64, false),
                    "submission.reason.matches",
                )
                .llvm_ctx("select refusal reason")?;
            reason_tag = self
                .builder
                .build_select(
                    matches,
                    self.ctx.i8_type().const_int(u64::from(tag), false),
                    reason_tag,
                    "submission.reason.tag",
                )
                .llvm_ctx("name refusal reason")?
                .into_int_value();
        }
        self.actor_unit_variant(reason_ty, reason_tag)
    }

    /// Construct the field-less variant a runtime status tag names. The payload
    /// seat stays zeroed: the enum's drop glue dispatches on the tag, so a
    /// variant that declares no fields never reads it. Enums whose other
    /// variants do carry payloads (`ActorError.Rejected`, `ActorError.Failed`)
    /// are built at their own construction sites, never from a status tag.
    pub(super) fn actor_unit_variant(
        &self,
        ty: &ResolvedTy,
        tag: IntValue<'ctx>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.value_emitter().actor_unit_variant(ty, tag)
    }
}

impl<'ctx> ValueEmitter<'_, 'ctx> {
    /// Construct the field-less variant a runtime status tag names. The payload
    /// seat stays zeroed: the enum's drop glue dispatches on the tag, so a
    /// variant that declares no fields never reads it. Enums whose other
    /// variants do carry payloads (`ActorError.Rejected`, `ActorError.Failed`)
    /// are built at their own construction sites, never from a status tag.
    pub(super) fn actor_unit_variant(
        &self,
        ty: &ResolvedTy,
        tag: IntValue<'ctx>,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        let glue = self
            .module
            .variant_glue
            .iter()
            .find(|glue| glue.ty == *ty)
            .ok_or_else(|| {
                CodegenError::FailClosed("delivery status requires its exact variant recipe".into())
            })?;
        let layout = self.variant_layout(&glue.ty)?;
        let object = llvm_type(self.ctx, &layout.object.repr)?
            .into_struct_type()
            .const_zero();
        let tag = self
            .builder
            .build_int_cast(
                tag,
                object
                    .get_type()
                    .get_field_type_at_index(0)
                    .unwrap()
                    .into_int_type(),
                "actor.error.tag",
            )
            .llvm_ctx("materialize the enum's physical discriminator")?;
        Ok(self
            .builder
            .build_insert_value(object, tag, 0, "submission.unit_variant")
            .llvm_ctx("construct delivery status")?
            .into_struct_value()
            .into())
    }
}

#[cfg(test)]
pub(super) use super::{c_mirror_mismatch, field_size};

#[cfg(test)]
mod abi_tests {
    use super::*;
    use hew_runtime::actor::HewNativePeriodicHandler;
    use hew_runtime::actor_caller::HewCallerStamp;
    use std::mem::{align_of, offset_of, size_of};

    fn fields() -> [(usize, usize); 2] {
        [
            (
                offset_of!(HewNativePeriodicHandler, message),
                field_size(|handler: &HewNativePeriodicHandler| &handler.message),
            ),
            (
                offset_of!(HewNativePeriodicHandler, interval_ns),
                field_size(|handler: &HewNativePeriodicHandler| &handler.interval_ns),
            ),
        ]
    }

    #[test]
    fn periodic_handler_matches_the_runtime_c_abi() {
        let ctx = Context::create();
        assert_eq!(
            c_mirror_mismatch(
                periodic_handler_type(&ctx, &host_target_data()),
                &fields(),
                size_of::<HewNativePeriodicHandler>(),
                align_of::<HewNativePeriodicHandler>(),
            ),
            None
        );
    }

    /// The guard sees a reordered mirror: the interval ahead of the message id.
    #[test]
    fn a_reordered_periodic_handler_mirror_is_caught() {
        let ctx = Context::create();
        let reordered = ctx.struct_type(&[ctx.i64_type().into(), ctx.i32_type().into()], false);
        assert!(c_mirror_mismatch(
            reordered,
            &fields(),
            size_of::<HewNativePeriodicHandler>(),
            align_of::<HewNativePeriodicHandler>(),
        )
        .is_some());
    }

    #[test]
    fn caller_stamp_matches_the_runtime_c_abi() {
        let ctx = Context::create();
        let stamp_fields = [
            (
                offset_of!(HewCallerStamp, kind),
                field_size(|stamp: &HewCallerStamp| &stamp.kind),
            ),
            (
                offset_of!(HewCallerStamp, identity),
                field_size(|stamp: &HewCallerStamp| &stamp.identity),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                caller_stamp_type(&ctx, &host_target_data()),
                &stamp_fields,
                size_of::<HewCallerStamp>(),
                align_of::<HewCallerStamp>(),
            ),
            None
        );
        let narrowed = ctx.struct_type(
            &[
                ctx.i32_type().into(),
                ctx.i64_type().into(),
                ctx.i64_type().into(),
            ],
            false,
        );
        assert!(c_mirror_mismatch(
            narrowed,
            &stamp_fields,
            size_of::<HewCallerStamp>(),
            align_of::<HewCallerStamp>(),
        )
        .is_some());
    }
}
