//! Consuming release continuations from the ordinary physical value recipes.

use super::*;

fn symbol(action: DestroyAction) -> String {
    format!("__hew_release_{action:?}")
}

fn scratch<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    ty: BasicTypeEnum<'ctx>,
    name: &str,
) -> CodegenResult<PointerValue<'ctx>> {
    frame.storage(values.ctx, ty, name)
}

pub(super) fn callback<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    layout: &PhysicalLayout,
    action: DestroyAction,
) -> CodegenResult<FunctionValue<'ctx>> {
    let name = symbol(action);
    custom(
        ctx,
        target_data,
        llvm,
        module,
        &name,
        |values, frame, source| {
            if module.releases.suspends(action) {
                body(values, frame, source, layout, action)
            } else {
                let value = values
                    .builder
                    .build_load(llvm_type(ctx, &layout.repr)?, source, "release.sync.owner")
                    .llvm_ctx("consume synchronous callback owner")?;
                values.destroy_loaded_value(value, layout, action)
            }
        },
    )
}

pub(super) fn custom<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    llvm: &Module<'ctx>,
    module: &PhysicalModule,
    name: &str,
    emit: impl FnOnce(
        &ValueEmitter<'_, 'ctx>,
        &coro::Frame<'ctx>,
        PointerValue<'ctx>,
    ) -> CodegenResult<()>,
) -> CodegenResult<FunctionValue<'ctx>> {
    if let Some(function) = llvm.get_function(name) {
        return Ok(function);
    }
    let pointer = ctx.ptr_type(AddressSpace::default());
    let function = llvm.add_function(
        name,
        pointer.fn_type(&[pointer.into(); 3], false),
        Some(Linkage::Internal),
    );
    let builder = ctx.create_builder();
    builder.position_at_end(ctx.append_basic_block(function, "entry"));
    let source = function.get_nth_param(0).unwrap().into_pointer_value();
    let fault = function.get_nth_param(1).unwrap().into_pointer_value();
    let state = function.get_nth_param(2).unwrap().into_pointer_value();
    let frame = coro::begin(ctx, target_data, llvm, &builder, function, state)?;
    let status = builder
        .build_alloca(ctx.i32_type(), "release.status")
        .llvm_ctx("allocate release outcome")?;
    builder
        .build_store(status, ctx.i32_type().const_zero())
        .llvm_ctx("initialize release status")?;
    builder
        .build_store(fault, pointer.const_null())
        .llvm_ctx("initialize release fault")?;
    let values = ValueEmitter {
        module,
        target_data,
        ctx,
        llvm,
        builder: &builder,
        value: function,
        fault_sink: Some((fault, status)),
        node_walk: None,
    };
    emit(&values, &frame, source)?;
    publish_fault(&values, &frame)?;
    let status = builder
        .build_load(ctx.i32_type(), status, "release.outcome")
        .llvm_ctx("read release outcome")?;
    let finish = get_or_declare_external(
        llvm,
        "hew_coro_state_finish",
        ctx.i32_type()
            .fn_type(&[pointer.into(), ctx.i32_type().into()], false),
    )?;
    builder
        .build_call(finish, &[state.into(), status.into()], "")
        .llvm_ctx("finish consuming release")?;
    builder
        .build_unconditional_branch(frame.finish)
        .llvm_ctx("complete release continuation")?;
    Ok(function)
}

fn invoke<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    callee: PointerValue<'ctx>,
    source: PointerValue<'ctx>,
    last: bool,
) -> CodegenResult<()> {
    publish_fault(values, frame)?;
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let fault = scratch(values, frame, pointer.into(), "release.child.fault")?;
    values
        .builder
        .build_store(fault, pointer.const_null())
        .llvm_ctx("clear release child fault")?;
    let create = get_or_declare_external(
        values.llvm,
        if last {
            "hew_coro_state_tail_cleanup_child"
        } else {
            "hew_coro_state_cleanup_child"
        },
        pointer.fn_type(&[pointer.into()], false),
    )?;
    let child = suspend::call_value(
        values.builder,
        create,
        &[frame.state.into()],
        "release.child.state",
    )?
    .into_pointer_value();
    let child_frame = values
        .builder
        .build_indirect_call(
            pointer.fn_type(&[pointer.into(); 3], false),
            callee,
            &[source.into(), fault.into(), child.into()],
            "release.child.frame",
        )
        .llvm_ctx("start consuming child release")?
        .try_as_basic_value()
        .basic()
        .ok_or_else(|| CodegenError::FailClosed("release start returned no frame".into()))?
        .into_pointer_value();
    let status = suspend::await_child(
        values.ctx,
        values.llvm,
        values.builder,
        values.value,
        frame,
        child,
        child_frame,
    )?;
    combine(values, frame.state, fault, status)
}

pub(super) fn publish_fault<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
) -> CodegenResult<()> {
    let (fault, _) = values
        .fault_sink
        .ok_or_else(|| CodegenError::FailClosed("release context lacks a fault slot".into()))?;
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let raised = values
        .builder
        .build_load(pointer, fault, "release.context.fault")
        .llvm_ctx("borrow retained cleanup fault")?;
    let publish = get_or_declare_external(
        values.llvm,
        "hew_coro_state_set_cleanup_fault",
        values.ctx.void_type().fn_type(&[pointer.into(); 2], false),
    )?;
    values
        .builder
        .build_call(publish, &[frame.state.into(), raised.into()], "")
        .llvm_ctx("publish cleanup context to following siblings")?;
    Ok(())
}

/// Fold a finished release into the frame's fault record: a non-zero `status`
/// joins the raised fault in `fault` to the sink and republishes the sink to
/// the siblings still to release. The rule is emitted once as
/// `__hew_release_outcome`, so a release site is one call.
fn combine<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    state: PointerValue<'ctx>,
    fault: PointerValue<'ctx>,
    status: IntValue<'ctx>,
) -> CodegenResult<()> {
    let (primary, primary_status) = values
        .fault_sink
        .ok_or_else(|| CodegenError::FailClosed("consuming release has no fault owner".into()))?;
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let name = "__hew_release_outcome";
    let thunk = if let Some(thunk) = values.llvm.get_function(name) {
        thunk
    } else {
        let thunk = values.llvm.add_function(
            name,
            values.ctx.void_type().fn_type(
                &[
                    pointer.into(),
                    pointer.into(),
                    pointer.into(),
                    values.ctx.i32_type().into(),
                    pointer.into(),
                ],
                false,
            ),
            Some(Linkage::Internal),
        );
        thunk.add_attribute(
            inkwell::attributes::AttributeLoc::Function,
            values.ctx.create_enum_attribute(
                inkwell::attributes::Attribute::get_named_enum_kind_id("noinline"),
                0,
            ),
        );
        let builder = values.ctx.create_builder();
        builder.position_at_end(values.ctx.append_basic_block(thunk, "entry"));
        let inner = ValueEmitter {
            module: values.module,
            target_data: values.target_data,
            ctx: values.ctx,
            llvm: values.llvm,
            builder: &builder,
            value: thunk,
            fault_sink: None,
            node_walk: None,
        };
        let param = |index| thunk.get_nth_param(index).unwrap();
        let failed = values.ctx.append_basic_block(thunk, "release.failed");
        let done = values.ctx.append_basic_block(thunk, "release.continue");
        let ok = builder
            .build_int_compare(
                IntPredicate::EQ,
                param(3).into_int_value(),
                values.ctx.i32_type().const_zero(),
                "release.ok",
            )
            .llvm_ctx("test release outcome")?;
        builder
            .build_conditional_branch(ok, done, failed)
            .llvm_ctx("preserve release failure")?;
        builder.position_at_end(failed);
        let raised = builder
            .build_load(pointer, param(2).into_pointer_value(), "release.fault")
            .llvm_ctx("take release fault")?;
        inner.fold_release_fault(
            param(0).into_pointer_value(),
            param(1).into_pointer_value(),
            raised,
            param(3).into_int_value(),
        )?;
        let active = builder
            .build_load(
                pointer,
                param(0).into_pointer_value(),
                "release.context.fault",
            )
            .llvm_ctx("borrow retained cleanup fault")?;
        let publish = get_or_declare_external(
            values.llvm,
            "hew_coro_state_set_cleanup_fault",
            values.ctx.void_type().fn_type(&[pointer.into(); 2], false),
        )?;
        builder
            .build_call(publish, &[param(4).into(), active.into()], "")
            .llvm_ctx("publish cleanup context to following siblings")?;
        builder
            .build_unconditional_branch(done)
            .llvm_ctx("continue releasing siblings")?;
        builder.position_at_end(done);
        builder
            .build_return(None)
            .llvm_ctx("finish release outcome")?;
        thunk
    };
    values
        .builder
        .build_call(
            thunk,
            &[
                primary.into(),
                primary_status.into(),
                fault.into(),
                status.into(),
                state.into(),
            ],
            "",
        )
        .llvm_ctx("fold the release outcome")?;
    Ok(())
}

/// How the parts of a value are released, in their order.
#[derive(Default)]
pub(super) struct Parts {
    /// Whether an earlier part may have left owners to the traversal that
    /// started the enclosing release.
    left: bool,
}

impl Parts {
    /// Release the next part of the value the enclosing release consumes.
    ///
    /// A part whose release can suspend is left to the traversal in progress
    /// instead of nesting another, so a chain of any length takes the same
    /// native stack. Every later part whose release a program can observe is
    /// left too, and so keeps its place.
    pub(super) fn release<'ctx>(
        &mut self,
        values: &ValueEmitter<'_, 'ctx>,
        frame: &coro::Frame<'ctx>,
        source: PointerValue<'ctx>,
        recipe: &PhysicalValueRecipe,
        action: DestroyAction,
    ) -> CodegenResult<()> {
        let layout = values
            .module
            .target
            .layout(&recipe.ty)
            .ok_or_else(|| CodegenError::FailClosed("released part lacks layout".into()))?;
        let releases = &values.module.releases;
        if self.left {
            return if releases.is_observable(action) {
                leave(values, frame, source, &recipe.ty, action)
            } else {
                slot(values, frame, source, layout, action)
            };
        }
        if !releases.suspends(action) {
            return slot(values, frame, source, layout, action);
        }
        self.left = true;
        let inline = match action {
            // A close may leave the owners its body releases last.
            DestroyAction::Resource(_) | DestroyAction::Aggregate(_) => true,
            DestroyAction::Variant(_) => !values.variant_layout(&recipe.ty)?.is_indirect,
            _ => false,
        };
        if !inline {
            return leave(values, frame, source, &recipe.ty, action);
        }
        let callee = callback(
            values.ctx,
            values.target_data,
            values.llvm,
            values.module,
            layout,
            action,
        )?;
        invoke(
            values,
            frame,
            callee.as_global_value().as_pointer_value(),
            source,
            true,
        )
    }
}

/// Leave the value in `source` to the traversal that started this release, or
/// release it here where none did.
fn leave<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    source: PointerValue<'ctx>,
    ty: &ResolvedTy,
    action: DestroyAction,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let descriptor = managed::ensure_release_layout(
        values.ctx,
        values.target_data,
        values.llvm,
        values.module,
        ty,
        action,
    )?;
    let take = get_or_declare_external(
        values.llvm,
        "hew_release_value_begin",
        pointer.fn_type(&[pointer.into(); 2], false),
    )?;
    let cursor = suspend::call_value(
        values.builder,
        take,
        &[source.into(), descriptor.into()],
        "release.cursor",
    )?
    .into_pointer_value();
    leave_or_drain(values, frame, cursor)
}

/// Release the owners of a value that was built but never published, and so
/// never charged to an account.
pub(super) fn drain_unpublished<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: Option<&coro::Frame<'ctx>>,
    cursor: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let unpublished = get_or_declare_external(
        values.llvm,
        "hew_release_unpublished",
        pointer.fn_type(&[pointer.into()], false),
    )?;
    let cursor = suspend::call_value(
        values.builder,
        unpublished,
        &[cursor.into()],
        "release.unpublished",
    )?
    .into_pointer_value();
    drain(values, frame, cursor)
}

/// Take the value in `slot`, which was never published, and release it.
pub(super) fn unpublished_slot<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: Option<&coro::Frame<'ctx>>,
    slot: PointerValue<'ctx>,
    ty: &ResolvedTy,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let descriptor = managed::ensure_value_layout(
        values.ctx,
        values.target_data,
        values.llvm,
        values.module,
        ty,
    )?;
    let take = get_or_declare_external(
        values.llvm,
        "hew_release_value_begin",
        pointer.fn_type(&[pointer.into(); 2], false),
    )?;
    let cursor = suspend::call_value(
        values.builder,
        take,
        &[slot.into(), descriptor.into()],
        "release.cursor",
    )?
    .into_pointer_value();
    drain_unpublished(values, frame, cursor)
}

/// Leave owners to the traversal that started this release, or release them
/// here where none did.
fn leave_or_drain<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    cursor: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let i32_ty = values.ctx.i32_type();
    let leave = get_or_declare_external(
        values.llvm,
        "hew_release_leave",
        i32_ty.fn_type(&[pointer.into(); 2], false),
    )?;
    let left = suspend::call_value(
        values.builder,
        leave,
        // A close runs in a cleanup invocation of its own, which its callers'
        // traversal does not reach. It leaves owners through its caller's.
        &[frame.completion_state.into(), cursor.into()],
        "release.left",
    )?
    .into_int_value();
    let here = values
        .ctx
        .append_basic_block(values.value, "release.leave.none");
    let done = values
        .ctx
        .append_basic_block(values.value, "release.leave.done");
    let none = values
        .builder
        .build_int_compare(
            IntPredicate::EQ,
            left,
            i32_ty.const_zero(),
            "release.leave.absent",
        )
        .llvm_ctx("test for a traversal in progress")?;
    values
        .builder
        .build_conditional_branch(none, here, done)
        .llvm_ctx("select the traversal for remaining owners")?;
    values.builder.position_at_end(here);
    drain_cursor_inline(values, frame, cursor)?;
    values
        .builder
        .build_unconditional_branch(done)
        .llvm_ctx("finish remaining owners")?;
    values.builder.position_at_end(done);
    Ok(())
}

/// The operations of an authored close's body that only release what it still
/// owns before it returns, as the first such operation of each block. Nothing
/// the body does can tell whether these releases finish before or after it
/// returns, so they may be left to the traversal that runs the close.
///
/// Empty unless one of them can release a chain without a bound: any other
/// close releases in place. A `close` that ends by making another value of its
/// own chaining type for ever never returns. No depth tells it from a chain.
///
/// A type that can chain pays for its continuation frame, about a microsecond
/// each value, also without a chain. If a program shows that, compile the close
/// in place as well, release through that down to a fixed number of nested
/// closes, and drive this traversal to completion only below it.
pub(super) fn last_releases(
    module: &PhysicalModule,
    function: &PhysicalFunction,
) -> BTreeMap<BlockId, usize> {
    use hew_mir::physical::ReturnTransfer;
    let signature = &module.callables[function.callable.0 as usize];
    if !(signature.is_authored_close && signature.is_resumable) {
        return BTreeMap::new();
    }
    let quiet = |op: &PhysicalOp| {
        matches!(
            op,
            PhysicalOp::StorageLive { .. }
                | PhysicalOp::StorageDead { .. }
                | PhysicalOp::Destroy { .. }
                | PhysicalOp::Transfer { .. }
                | PhysicalOp::Borrow { .. }
                | PhysicalOp::EndBorrow { .. }
        )
    };
    // The blocks that may end the body with releases alone, and where their
    // exits lead. Dropping those with any other exit leaves the last ones.
    let mut first = function
        .blocks
        .iter()
        .filter_map(|block| {
            let exits = match &block.terminator {
                PhysicalTerminator::Return {
                    value: None | Some(ReturnTransfer::Borrow(_) | ReturnTransfer::Move(_)),
                }
                | PhysicalTerminator::PropagateFault { handback: None }
                | PhysicalTerminator::Unreachable => Vec::new(),
                PhysicalTerminator::Goto(edge) => vec![edge.target],
                PhysicalTerminator::CleanupDispatch { normal, fault } => {
                    vec![normal.target, fault.target]
                }
                _ => return None,
            };
            let from = block
                .ops
                .iter()
                .rposition(|op| !quiet(op))
                .map_or(0, |last| last + 1);
            Some((block.id, (from, exits)))
        })
        .collect::<BTreeMap<_, _>>();
    loop {
        let whole = first
            .iter()
            .filter(|(_, (from, _))| *from == 0)
            .map(|(id, _)| *id)
            .collect::<BTreeSet<_>>();
        let before = first.len();
        first.retain(|_, (_, exits)| exits.iter().all(|exit| whole.contains(exit)));
        if first.len() == before {
            break;
        }
    }
    let chains = function.blocks.iter().any(|block| {
        first.get(&block.id).is_some_and(|(from, _)| {
            block.ops[*from..]
                .iter()
                .any(|op| module.releases_chain(function, op))
        })
    });
    if !chains {
        return BTreeMap::new();
    }
    first
        .into_iter()
        .map(|(block, (from, _))| (block, from))
        .collect()
}

pub(super) fn slot<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    source: PointerValue<'ctx>,
    layout: &PhysicalLayout,
    action: DestroyAction,
) -> CodegenResult<()> {
    if action == DestroyAction::Callable {
        return callable_slot(values, frame, source, layout);
    }
    if values.module.releases.suspends(action) {
        let callee = callback(
            values.ctx,
            values.target_data,
            values.llvm,
            values.module,
            layout,
            action,
        )?;
        invoke(
            values,
            frame,
            callee.as_global_value().as_pointer_value(),
            source,
            false,
        )
    } else {
        let value = values
            .builder
            .build_load(
                llvm_type(values.ctx, &layout.repr)?,
                source,
                "release.value",
            )
            .llvm_ctx("load synchronous release value")?;
        values.destroy_loaded_value(value, layout, action)?;
        publish_fault(values, frame)
    }
}

fn callable_slot<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    source: PointerValue<'ctx>,
    layout: &PhysicalLayout,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let carrier = values
        .builder
        .build_load(
            llvm_type(values.ctx, &layout.repr)?,
            source,
            "release.callable",
        )
        .llvm_ctx("read callable release contract")?
        .into_struct_value();
    let descriptor = values
        .builder
        .build_extract_value(
            carrier,
            runtime_abi::callable_value::DESCRIPTOR,
            "release.callable.descriptor",
        )
        .llvm_ctx("read callable descriptor")?
        .into_pointer_value();
    let inspect = values
        .ctx
        .append_basic_block(values.value, "callable.release.inspect");
    let synchronous = values
        .ctx
        .append_basic_block(values.value, "callable.release.sync");
    let asynchronous = values
        .ctx
        .append_basic_block(values.value, "callable.release.async");
    let done = values
        .ctx
        .append_basic_block(values.value, "callable.release.done");
    let cleared = values
        .builder
        .build_is_null(descriptor, "callable.cleared")
        .llvm_ctx("check cleared callable")?;
    values
        .builder
        .build_conditional_branch(cleared, synchronous, inspect)
        .llvm_ctx("select live callable descriptor")?;
    values.builder.position_at_end(inspect);
    // The descriptor's first field is its environment's authoritative layout.
    let environment = values
        .builder
        .build_load(pointer, descriptor, "release.callable.layout")
        .llvm_ctx("read callable environment layout")?
        .into_pointer_value();
    let start = descriptor_release_start(values, environment)?;
    let suspends = values
        .builder
        .build_is_not_null(start, "callable.release.suspends")
        .llvm_ctx("check callable release continuation")?;
    values
        .builder
        .build_conditional_branch(suspends, asynchronous, synchronous)
        .llvm_ctx("select callable release path")?;
    values.builder.position_at_end(synchronous);
    let drop = external_drop(values.ctx, values.llvm, "hew_callable_drop")?;
    values.emit_release_in_sink(|| {
        values
            .builder
            .build_call(drop, &[source.into()], "")
            .llvm_ctx("release synchronous callable")?;
        Ok(())
    })?;
    publish_fault(values, frame)?;
    values
        .builder
        .build_unconditional_branch(done)
        .llvm_ctx("finish synchronous callable release")?;
    values.builder.position_at_end(asynchronous);
    let callee = callback(
        values.ctx,
        values.target_data,
        values.llvm,
        values.module,
        layout,
        DestroyAction::Callable,
    )?;
    invoke(
        values,
        frame,
        callee.as_global_value().as_pointer_value(),
        source,
        false,
    )?;
    values
        .builder
        .build_unconditional_branch(done)
        .llvm_ctx("finish suspending callable release")?;
    values.builder.position_at_end(done);
    Ok(())
}

/// A runtime operation handle whose release drains the operation before it
/// frees it. Every site releases through one `__hew_release_handle_*` thunk per
/// kind, so a suspending site carries one call rather than the drain loop.
#[derive(Clone, Copy)]
pub(super) enum Handle {
    ActorCall,
    /// A detached-owner cursor, or null when nothing was displaced.
    Cursor,
}

impl Handle {
    const fn thunk(self) -> &'static str {
        match self {
            Self::ActorCall => "__hew_release_handle_actor_call",
            Self::Cursor => "__hew_release_handle_cursor",
        }
    }

    /// The runtime's cleanup poll, cleanup fault and free for a drained
    /// operation; a cursor has none.
    const fn operation(self) -> Option<(&'static str, &'static str, &'static str)> {
        match self {
            Self::ActorCall => Some((
                "hew_actor_call_cleanup_poll",
                "hew_actor_call_cleanup_fault",
                "hew_actor_call_free",
            )),
            Self::Cursor => None,
        }
    }
}

/// Drain and free `handle` through its shared thunk; a drain fault joins the
/// caller's active fault after every remaining owner is released.
pub(super) fn handle<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    handle: PointerValue<'ctx>,
    kind: Handle,
) -> CodegenResult<()> {
    // An operation with nothing left to drain, the usual case, completes in
    // one plain call; only an unfinished drain starts the suspending thunk.
    let settled = if let Some(operation) = kind.operation() {
        let ready = ready_release(values, kind, operation)?;
        let (fault, status) = values
            .fault_sink
            .ok_or_else(|| CodegenError::FailClosed("release context lacks a fault slot".into()))?;
        let done = suspend::call_value(
            values.builder,
            ready,
            &[
                handle.into(),
                frame.state.into(),
                fault.into(),
                status.into(),
            ],
            "release.operation.ready",
        )?
        .into_int_value();
        let draining = values
            .ctx
            .append_basic_block(values.value, "release.operation.drain");
        let settled = values
            .ctx
            .append_basic_block(values.value, "release.operation.settled");
        let finished = values
            .builder
            .build_int_compare(
                IntPredicate::NE,
                done,
                done.get_type().const_zero(),
                "release.operation.finished",
            )
            .llvm_ctx("test settled operation")?;
        values
            .builder
            .build_conditional_branch(finished, settled, draining)
            .llvm_ctx("skip the drain of a settled operation")?;
        values.builder.position_at_end(draining);
        Some(settled)
    } else {
        None
    };
    let callee = custom(
        values.ctx,
        values.target_data,
        values.llvm,
        values.module,
        kind.thunk(),
        |values, frame, source| handle_body(values, frame, source, kind),
    )?;
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let source = scratch(values, frame, pointer.into(), "release.handle")?;
    values
        .builder
        .build_store(source, handle)
        .llvm_ctx("transfer operation handle to consuming release")?;
    invoke(
        values,
        frame,
        callee.as_global_value().as_pointer_value(),
        source,
        false,
    )?;
    if let Some(settled) = settled {
        values
            .builder
            .build_unconditional_branch(settled)
            .llvm_ctx("finish the drained operation")?;
        values.builder.position_at_end(settled);
    }
    Ok(())
}

/// The plain function that releases an operation whose cleanup is already
/// complete: poll once, and when ready fold any cleanup fault into the
/// caller's record and free it, returning one. A zero return leaves the
/// operation untouched for the suspending thunk to drain.
fn ready_release<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    kind: Handle,
    (poll, fault, free): (&str, &str, &str),
) -> CodegenResult<FunctionValue<'ctx>> {
    let name = format!("{}$ready", kind.thunk());
    if let Some(function) = values.llvm.get_function(&name) {
        return Ok(function);
    }
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let i32_ty = values.ctx.i32_type();
    let function = values.llvm.add_function(
        &name,
        i32_ty.fn_type(&[pointer.into(); 4], false),
        Some(Linkage::Internal),
    );
    function.add_attribute(
        inkwell::attributes::AttributeLoc::Function,
        values.ctx.create_enum_attribute(
            inkwell::attributes::Attribute::get_named_enum_kind_id("noinline"),
            0,
        ),
    );
    let builder = values.ctx.create_builder();
    builder.position_at_end(values.ctx.append_basic_block(function, "entry"));
    let param = |index| function.get_nth_param(index).unwrap().into_pointer_value();
    let (owner, state) = (param(0), param(1));
    let inner = ValueEmitter {
        module: values.module,
        target_data: values.target_data,
        ctx: values.ctx,
        llvm: values.llvm,
        builder: &builder,
        value: function,
        fault_sink: Some((param(2), param(3))),
        node_walk: None,
    };
    let settled = values.ctx.append_basic_block(function, "settled");
    let pending = values.ctx.append_basic_block(function, "pending");
    let poll_fn = get_or_declare_external(
        values.llvm,
        poll,
        i32_ty.fn_type(&[pointer.into(); 2], false),
    )?;
    let status = suspend::call_value(
        &builder,
        poll_fn,
        &[owner.into(), state.into()],
        "release.operation.status",
    )?
    .into_int_value();
    let waiting = builder
        .build_int_compare(
            IntPredicate::EQ,
            status,
            i32_ty.const_zero(),
            "release.operation.waiting",
        )
        .llvm_ctx("test unfinished operation cleanup")?;
    builder
        .build_conditional_branch(waiting, pending, settled)
        .llvm_ctx("wait for operation cleanup")?;
    builder.position_at_end(pending);
    builder
        .build_return(Some(&i32_ty.const_zero()))
        .llvm_ctx("leave an unfinished drain to the thunk")?;
    builder.position_at_end(settled);
    let take_fault = get_or_declare_external(
        values.llvm,
        fault,
        pointer.fn_type(&[pointer.into()], false),
    )?;
    let raised = suspend::call_value(
        &builder,
        take_fault,
        &[owner.into()],
        "release.operation.fault",
    )?;
    let slot = builder
        .build_alloca(pointer, "release.operation.fault.slot")
        .llvm_ctx("own operation cleanup fault")?;
    builder
        .build_store(slot, raised)
        .llvm_ctx("own operation cleanup fault")?;
    let code_fn = get_or_declare_external(
        values.llvm,
        "hew_fault_code",
        i32_ty.fn_type(&[pointer.into()], false),
    )?;
    let code = suspend::call_value(
        &builder,
        code_fn,
        &[raised.into()],
        "release.operation.code",
    )?
    .into_int_value();
    combine(&inner, state, slot, code)?;
    let free = external_drop(values.ctx, values.llvm, free)?;
    builder
        .build_call(free, &[owner.into()], "")
        .llvm_ctx("free drained operation")?;
    builder
        .build_return(Some(&i32_ty.const_int(1, false)))
        .llvm_ctx("finish a settled operation")?;
    Ok(function)
}

fn handle_body<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    source: PointerValue<'ctx>,
    kind: Handle,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let owner = values
        .builder
        .build_load(pointer, source, "release.handle.owner")
        .llvm_ctx("consume operation handle")?
        .into_pointer_value();
    let (poll, fault, free) = match kind {
        Handle::ActorCall => (
            "hew_actor_call_cleanup_poll",
            "hew_actor_call_cleanup_fault",
            "hew_actor_call_free",
        ),
        Handle::Cursor => return drain_cursor_inline(values, frame, owner),
    };
    drain_operation(values, frame, owner, poll, fault)?;
    let free = external_drop(values.ctx, values.llvm, free)?;
    values
        .builder
        .build_call(free, &[owner.into()], "")
        .llvm_ctx("free drained operation")?;
    Ok(())
}

impl<'ctx> FunctionEmitter<'_, 'ctx> {
    /// Release the value loaded from `source`, which no longer owns it. One of
    /// a close's last releases is left to the traversal that runs the close.
    pub(super) fn release_stored(
        &self,
        value: BasicValueEnum<'ctx>,
        source: StorageId,
        action: DestroyAction,
    ) -> CodegenResult<()> {
        let frame = self
            .frame
            .as_ref()
            .filter(|_| self.releasing_last.get() && self.module.releases.is_observable(action));
        let Some(frame) = frame else {
            return self.release_loaded(value, self.slot_layout(source)?, action);
        };
        let values = self.value_emitter();
        let owner = scratch(&values, frame, value.get_type(), "release.owner")?;
        self.builder
            .build_store(owner, value)
            .llvm_ctx("transfer owner to the enclosing release")?;
        leave(&values, frame, owner, &self.storage(source)?.ty, action)
    }

    pub(super) fn release_loaded(
        &self,
        value: BasicValueEnum<'ctx>,
        layout: &PhysicalLayout,
        action: DestroyAction,
    ) -> CodegenResult<()> {
        let values = self.value_emitter();
        if !self.module.releases.suspends(action) {
            return values.destroy_loaded_value(value, layout, action);
        }
        let frame = self.frame.as_ref().ok_or_else(|| {
            CodegenError::FailClosed("resumable destruction lacks caller continuation".into())
        })?;
        let source = scratch(&values, frame, value.get_type(), "release.owner")?;
        self.builder
            .build_store(source, value)
            .llvm_ctx("transfer owner to consuming release")?;
        slot(&values, frame, source, layout, action)
    }

    /// Release a stream operation: any displaced owners drain through the
    /// shared cursor thunk, and nothing starts when none were displaced.
    pub(super) fn release_stream_operation(
        &self,
        operation: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let pointer = self.ctx.ptr_type(AddressSpace::default());
        let begin = get_or_declare_external(
            self.llvm,
            "hew_stream_operation_release_begin",
            pointer.fn_type(&[pointer.into()], false),
        )?;
        if let Some(frame) = &self.frame {
            frame.clear_operation(self.ctx, &self.builder)?;
        }
        let cursor = suspend::call_value(
            &self.builder,
            begin,
            &[operation.into()],
            "stream.release.cursor",
        )?
        .into_pointer_value();
        drain(&self.value_emitter(), self.frame.as_ref(), cursor)
    }

    pub(super) fn release_handle(
        &self,
        kind: Handle,
        operation: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        match self.frame.as_ref() {
            Some(frame) => handle(&self.value_emitter(), frame, operation, kind),
            None => self.release_handle_on_stack(kind, operation),
        }
    }

    /// Release an operation in an ordinary function: poll its cleanup until
    /// it settles, parking the turn's stack on the wait the operation was
    /// polled with while the cleanup is unfinished.
    fn release_handle_on_stack(
        &self,
        kind: Handle,
        operation: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let state = self
            .stack_wait
            .get()
            .ok_or_else(|| CodegenError::FailClosed("operation release lacks its wait".into()))?;
        let calls = kind.operation().ok_or_else(|| {
            CodegenError::FailClosed("cursor release requires a resumable invocation".into())
        })?;
        let values = self.value_emitter();
        let ready = ready_release(&values, kind, calls)?;
        let (fault, status) = values
            .fault_sink
            .ok_or_else(|| CodegenError::FailClosed("release context lacks a fault slot".into()))?;
        let poll = self
            .ctx
            .append_basic_block(self.value, "release.operation.poll");
        let draining = self
            .ctx
            .append_basic_block(self.value, "release.operation.drain");
        let settled = self
            .ctx
            .append_basic_block(self.value, "release.operation.settled");
        self.builder
            .build_unconditional_branch(poll)
            .llvm_ctx("poll operation cleanup")?;
        self.builder.position_at_end(poll);
        let done = suspend::call_value(
            &self.builder,
            ready,
            &[operation.into(), state.into(), fault.into(), status.into()],
            "release.operation.ready",
        )?
        .into_int_value();
        let finished = self
            .builder
            .build_int_compare(
                IntPredicate::NE,
                done,
                done.get_type().const_zero(),
                "release.operation.finished",
            )
            .llvm_ctx("test settled operation")?;
        self.builder
            .build_conditional_branch(finished, settled, draining)
            .llvm_ctx("wait for an unfinished drain")?;
        self.builder.position_at_end(draining);
        self.stack_wait(state, coro::TurnWait::Unchanged, poll)?;
        self.builder.position_at_end(settled);
        Ok(())
    }
}

fn fields<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    source: PointerValue<'ctx>,
    object: inkwell::types::StructType<'ctx>,
    recipes: &[PhysicalValueRecipe],
    backing: Option<(PointerValue<'ctx>, PointerValue<'ctx>, PointerValue<'ctx>)>,
) -> CodegenResult<()> {
    let mut roots = backing.into_iter().collect::<Vec<_>>();
    let mut fields = Vec::new();
    for (index, recipe, action) in hew_mir::physical::release_fields(recipes) {
        let field = values
            .builder
            .build_struct_gep(object, source, index as u32, "release.field")
            .llvm_ctx("address owned release field")?;
        let descriptor = managed::ensure_value_layout(
            values.ctx,
            values.target_data,
            values.llvm,
            values.module,
            &recipe.ty,
        )?;
        let initialized = scratch(
            values,
            frame,
            values.ctx.i8_type().into(),
            "release.field.initialized",
        )?;
        values
            .builder
            .build_store(initialized, values.ctx.i8_type().const_int(1, false))
            .llvm_ctx("retain each unreleased field")?;
        roots.push((descriptor, field, initialized));
        fields.push((recipe, action, field, initialized));
    }
    frame.bind_root_entries(values.ctx, values.builder, &roots)?;
    let mut parts = Parts::default();
    for (recipe, action, field, initialized) in fields {
        // The selected child's own invocation takes over its live descendants.
        values
            .builder
            .build_store(initialized, values.ctx.i8_type().const_zero())
            .llvm_ctx("transfer a field into its consuming release")?;
        parts.release(values, frame, field, recipe, action)?;
    }
    Ok(())
}

fn body<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    source: PointerValue<'ctx>,
    layout: &PhysicalLayout,
    action: DestroyAction,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    match action {
        DestroyAction::Resource(id) => match &values.module.resources[id.0 as usize].release {
            hew_mir::physical::ResourceRelease::RecordClose { close, .. }
            | hew_mir::physical::ResourceRelease::OpaqueClose { close, .. } => {
                let signature = callable(values.module, *close)?;
                let callee = values
                    .llvm
                    .get_function(&format!(
                        "{}$resume",
                        emitted_symbol(values.module, signature)
                    ))
                    .ok_or_else(|| {
                        CodegenError::FailClosed("resumable close lacks its selected ramp".into())
                    })?;
                let receiver = match signature.params[0].carrier {
                    ParamCarrier::Indirect => source.into(),
                    ParamCarrier::Direct => values
                        .builder
                        .build_load(
                            llvm_type(values.ctx, &layout.repr)?,
                            source,
                            "release.receiver",
                        )
                        .llvm_ctx("take close receiver")?
                        .into(),
                };
                let fault = scratch(values, frame, pointer.into(), "release.authored.fault")?;
                values
                    .builder
                    .build_store(fault, pointer.const_null())
                    .llvm_ctx("clear authored close fault")?;
                let status = suspend::invoke_child(
                    values.ctx,
                    values.llvm,
                    values.builder,
                    values.value,
                    frame,
                    callee,
                    &[receiver, fault.into()],
                )?;
                combine(values, frame.state, fault, status)
            }
            hew_mir::physical::ResourceRelease::Generator => generator(values, frame, source),
            hew_mir::physical::ResourceRelease::ActorRequest => drain_cursor_inline(
                values,
                frame,
                open(
                    values,
                    source,
                    "hew_msg_envelope_release_begin",
                    false,
                    None,
                )?,
            ),
            hew_mir::physical::ResourceRelease::ActorCall => {
                handle_body(values, frame, source, Handle::ActorCall)
            }
            hew_mir::physical::ResourceRelease::Stream => drain_cursor_inline(
                values,
                frame,
                open(values, source, "hew_stream_release_begin", false, None)?,
            ),
            hew_mir::physical::ResourceRelease::Sink => release_sink(values, frame, source),
            _ => Err(CodegenError::FailClosed(
                "synchronous resource selected for consuming continuation".into(),
            )),
        },
        DestroyAction::Aggregate(id) => fields(
            values,
            frame,
            source,
            llvm_type(values.ctx, &layout.repr)?.into_struct_type(),
            &values.aggregate_glue(id)?.fields,
            None,
        ),
        DestroyAction::Variant(id) => {
            let glue = values.variant_glue(id)?;
            let variant = values.variant_layout(&glue.ty)?;
            let node = values.variant_object_ptr(source, variant)?;
            let backing = if variant.is_indirect {
                let row = &values.module.managed_types[&glue.ty];
                let hew_mir::physical::ManagedStorageShape::Variant { payload_bytes, .. } =
                    row.shape
                else {
                    return Err(CodegenError::FailClosed(
                        "variant cleanup lacks canonical backing width".into(),
                    ));
                };
                let identity = scratch(values, frame, pointer.into(), "release.variant.backing")?;
                values
                    .builder
                    .build_store(identity, node)
                    .llvm_ctx("retain variant allocation through child cleanup")?;
                let present = scratch(
                    values,
                    frame,
                    values.ctx.i8_type().into(),
                    "release.variant.present",
                )?;
                values
                    .builder
                    .build_store(present, values.ctx.i8_type().const_int(1, false))
                    .llvm_ctx("retain variant backing until actual free")?;
                Some((
                    managed::flat_backing_layout(
                        values.ctx,
                        values.target_data,
                        values.llvm,
                        payload_bytes,
                    )?,
                    identity,
                    present,
                ))
            } else {
                None
            };
            let tag = values.load_variant_tag(node, variant)?;
            let invalid = values
                .ctx
                .append_basic_block(values.value, "release.variant.invalid");
            let done = values
                .ctx
                .append_basic_block(values.value, "release.variant.done");
            let mut cases = glue
                .variants
                .iter()
                .enumerate()
                .map(|(index, _)| {
                    (
                        tag.get_type().const_int(index as u64, false),
                        values
                            .ctx
                            .append_basic_block(values.value, "release.variant.case"),
                    )
                })
                .collect::<Vec<_>>();
            // An unfilled node has no fields to release.
            let unfilled = values.unfilled_case(variant, tag, "release.variant.unfilled");
            cases.extend(unfilled);
            values
                .builder
                .build_switch(tag, invalid, &cases)
                .llvm_ctx("select consuming variant release")?;
            for (index, (_, block)) in cases.iter().take(glue.variants.len()).enumerate() {
                values.builder.position_at_end(*block);
                {
                    let payload = values.variant_payload_ptr(node, variant)?;
                    fields(
                        values,
                        frame,
                        payload,
                        llvm_type(values.ctx, &variant.variants[index].repr)?.into_struct_type(),
                        &glue.variants[index].fields,
                        backing,
                    )?;
                }
                values
                    .builder
                    .build_unconditional_branch(done)
                    .llvm_ctx("complete variant fields")?;
            }
            if let Some((_, unfilled)) = unfilled {
                values.builder.position_at_end(unfilled);
                values
                    .builder
                    .build_unconditional_branch(done)
                    .llvm_ctx("finish releasing an unfilled node")?;
            }
            values.builder.position_at_end(invalid);
            values.emit_invalid_variant_tag()?;
            values.builder.position_at_end(done);
            if variant.is_indirect {
                values
                    .builder
                    .build_store(backing.unwrap().2, values.ctx.i8_type().const_zero())
                    .llvm_ctx("retire variant backing at actual disposal")?;
                values.free_variant_node(node, variant)?;
            }
            Ok(())
        }
        _ => {
            let cursor = begin(values, source, action)?;
            leave_or_drain(values, frame, cursor)
        }
    }
}

/// Take the contents of a collection, shared handle or erased value as a fresh
/// traversal.
fn begin<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    source: PointerValue<'ctx>,
    action: DestroyAction,
) -> CodegenResult<PointerValue<'ctx>> {
    use hew_mir::physical::{SequenceReleaseOrder, SEQUENCE_RELEASE_ORDER};
    let (symbol, by_slot, extra) = match action {
        DestroyAction::Vector(_) => match SEQUENCE_RELEASE_ORDER {
            SequenceReleaseOrder::Forward => ("hew_vec_release_begin", false, None),
        },
        DestroyAction::Array(_) => match SEQUENCE_RELEASE_ORDER {
            SequenceReleaseOrder::Forward => ("hew_array_release_begin", false, None),
        },
        DestroyAction::Map(_) => ("hew_hashmap_release_begin", false, None),
        DestroyAction::Set(_) => ("hew_hashset_release_begin", false, None),
        DestroyAction::Callable => ("hew_callable_release_begin", true, None),
        DestroyAction::RcRelease(id) => {
            let name = format!("__hew_shared_payload_{}_layout", id.0);
            let target = values.target_data;
            let descriptor = values.llvm.get_global(&name).unwrap_or_else(|| {
                values
                    .llvm
                    .add_global(value_descriptor_type(values.ctx, target), None, &name)
            });
            (
                "hew_rc_release_begin",
                false,
                Some(descriptor.as_pointer_value().into()),
            )
        }
        DestroyAction::SharedTraitObject => ("hew_dyn_shared_release_begin", true, None),
        DestroyAction::TraitObject => (
            "hew_trait_object_release_begin",
            true,
            Some(values.ctx.i32_type().const_int(1, false).into()),
        ),
        _ => {
            return Err(CodegenError::FailClosed(
                "plain release selected for continuation".into(),
            ))
        }
    };
    open(values, source, symbol, by_slot, extra)
}

fn release_sink<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    source: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let owner = values
        .builder
        .build_load(pointer, source, "sink.release.owner")
        .llvm_ctx("take sink owner for release")?
        .into_pointer_value();
    let begin = get_or_declare_external(
        values.llvm,
        "hew_sink_release_begin",
        pointer.fn_type(&[pointer.into(); 2], false),
    )?;
    let cursor = suspend::call_value(
        values.builder,
        begin,
        &[owner.into(), frame.state.into()],
        "sink.release.cursor",
    )?
    .into_pointer_value();
    let waker = get_or_declare_external(
        values.llvm,
        "hew_coro_state_waker",
        pointer.fn_type(&[pointer.into()], false),
    )?;
    let waker = suspend::call_value(
        values.builder,
        waker,
        &[frame.state.into()],
        "sink.release.waker",
    )?;
    let finish = get_or_declare_external(
        values.llvm,
        "hew_async_sink_finish",
        pointer.fn_type(&[pointer.into(); 2], false),
    )?;
    let request = suspend::call_value(
        values.builder,
        finish,
        &[owner.into(), waker.into()],
        "sink.release.finish",
    )?
    .into_pointer_value();
    drain_operation(
        values,
        frame,
        request,
        "hew_sink_finish_cleanup_poll",
        "hew_sink_finish_cleanup_fault",
    )?;
    let free = external_drop(values.ctx, values.llvm, "hew_async_io_free")?;
    values
        .builder
        .build_call(free, &[request.into()], "")
        .llvm_ctx("free sink finish request")?;
    drain_cursor_inline(values, frame, cursor)
}

fn drain_operation<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    owner: PointerValue<'ctx>,
    poll_name: &str,
    fault_name: &str,
) -> CodegenResult<()> {
    let visit = match poll_name {
        "hew_release_driver_poll" => Some("hew_managed_visit_release_driver_slot"),
        "hew_actor_call_cleanup_poll" => Some("hew_managed_visit_actor_call"),
        _ => None,
    };
    if let Some(visit) = visit {
        frame.bind_operation(
            values.ctx,
            values.builder,
            managed::operation_layout(values.ctx, values.target_data, values.llvm, visit)?,
            owner,
        )?;
    }
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let poll = values
        .ctx
        .append_basic_block(values.value, "release.operation.poll");
    let wait = values
        .ctx
        .append_basic_block(values.value, "release.operation.wait");
    let done = values
        .ctx
        .append_basic_block(values.value, "release.operation.done");
    values
        .builder
        .build_unconditional_branch(poll)
        .llvm_ctx("drain operation owners")?;
    values.builder.position_at_end(poll);
    let poll_fn = get_or_declare_external(
        values.llvm,
        poll_name,
        values.ctx.i32_type().fn_type(&[pointer.into(); 2], false),
    )?;
    let status = suspend::call_value(
        values.builder,
        poll_fn,
        &[owner.into(), frame.state.into()],
        "release.operation.status",
    )?
    .into_int_value();
    values
        .builder
        .build_switch(status, done, &[(values.ctx.i32_type().const_zero(), wait)])
        .llvm_ctx("wait for operation cleanup")?;
    values.builder.position_at_end(wait);
    frame.suspend(
        values.ctx,
        values.builder,
        TurnWait::Named(HewTurnWait::Unnamed),
        poll,
    )?;
    values.builder.position_at_end(done);
    if visit.is_some() {
        frame.clear_operation(values.ctx, values.builder)?;
    }
    let take_fault = get_or_declare_external(
        values.llvm,
        fault_name,
        pointer.fn_type(&[pointer.into()], false),
    )?;
    let raised = suspend::call_value(
        values.builder,
        take_fault,
        &[owner.into()],
        "release.operation.fault",
    )?;
    let fault = scratch(
        values,
        frame,
        pointer.into(),
        "release.operation.fault.slot",
    )?;
    values
        .builder
        .build_store(fault, raised)
        .llvm_ctx("own operation cleanup fault")?;
    let code_fn = get_or_declare_external(
        values.llvm,
        "hew_fault_code",
        values.ctx.i32_type().fn_type(&[pointer.into()], false),
    )?;
    let code = suspend::call_value(
        values.builder,
        code_fn,
        &[raised.into()],
        "release.operation.code",
    )?
    .into_int_value();
    combine(values, frame.state, fault, code)
}

/// Transfer an owner to the runtime traversal `begin_name` opens.
fn open<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    source: PointerValue<'ctx>,
    begin_name: &str,
    by_slot: bool,
    extra: Option<BasicMetadataValueEnum<'ctx>>,
) -> CodegenResult<PointerValue<'ctx>> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let owner = if by_slot {
        source.into()
    } else {
        values
            .builder
            .build_load(pointer, source, "release.container")
            .llvm_ctx("consume container owner")?
            .into()
    };
    let mut types = vec![pointer.into()];
    let mut args = vec![owner];
    if let Some(extra) = extra {
        types.push(match extra {
            BasicMetadataValueEnum::IntValue(value) => value.get_type().into(),
            _ => pointer.into(),
        });
        args.push(extra);
    }
    let begin = get_or_declare_external(values.llvm, begin_name, pointer.fn_type(&types, false))?;
    Ok(suspend::call_value(values.builder, begin, &args, "release.cursor")?.into_pointer_value())
}

fn release_displaced<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    cursor: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let run = external_drop(values.ctx, values.llvm, "hew_release_sync")?;
    values.emit_release_in_sink(|| {
        values
            .builder
            .build_call(run, &[cursor.into()], "")
            .llvm_ctx("release synchronous displaced owners")?;
        Ok(())
    })
}

/// Drain detached owners using the caller's checked suspension capability.
/// Nothing is started when no owner was displaced.
pub(super) fn drain<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: Option<&coro::Frame<'ctx>>,
    cursor: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let pointer_ty = values.ctx.ptr_type(AddressSpace::default());
    let drain = values
        .ctx
        .append_basic_block(values.value, "release.cursor.drain");
    let done = values
        .ctx
        .append_basic_block(values.value, "release.cursor.skip");
    let present = values
        .builder
        .build_is_not_null(cursor, "release.cursor.displaced")
        .llvm_ctx("test displaced owners")?;
    values
        .builder
        .build_conditional_branch(present, drain, done)
        .llvm_ctx("skip an empty cursor")?;
    values.builder.position_at_end(drain);
    if let Some(frame) = frame {
        handle(values, frame, cursor, Handle::Cursor)?;
    } else if let Some((fault, status)) = values.fault_sink {
        let helper = values.cold_helper(
            "__hew_release_displaced",
            &[pointer_ty.into(); 3],
            |helper| {
                let parameter = |index| {
                    helper
                        .value
                        .get_nth_param(index)
                        .unwrap()
                        .into_pointer_value()
                };
                let sink = ValueEmitter {
                    fault_sink: Some((parameter(1), parameter(2))),
                    ..*helper
                };
                release_displaced(&sink, parameter(0))
            },
        )?;
        values
            .builder
            .build_call(helper, &[cursor.into(), fault.into(), status.into()], "")
            .llvm_ctx("release displaced owners into the frame's fault")?;
    } else {
        release_displaced(values, cursor)?;
    }
    values
        .builder
        .build_unconditional_branch(done)
        .llvm_ctx("finish displaced owners")?;
    values.builder.position_at_end(done);
    Ok(())
}

fn drain_cursor_inline<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    cursor: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let create = get_or_declare_external(
        values.llvm,
        "hew_release_driver_new",
        pointer.fn_type(&[pointer.into()], false),
    )?;
    let driver = suspend::call_value(values.builder, create, &[cursor.into()], "release.driver")?
        .into_pointer_value();
    drain_operation(
        values,
        frame,
        driver,
        "hew_release_driver_poll",
        "hew_release_driver_fault",
    )?;
    let free = external_drop(values.ctx, values.llvm, "hew_release_driver_free")?;
    values
        .builder
        .build_call(free, &[driver.into()], "")
        .llvm_ctx("release the completed typed driver")?;
    Ok(())
}

fn descriptor_release_start<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    descriptor: PointerValue<'ctx>,
) -> CodegenResult<PointerValue<'ctx>> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let target = values.target_data;
    let layout = value_descriptor_type(values.ctx, target);
    let address = values
        .builder
        .build_struct_gep(
            layout,
            descriptor,
            runtime_abi::value_layout::RELEASE_START,
            "release.start.slot",
        )
        .llvm_ctx("address descriptor continuation")?;
    let start = values
        .builder
        .build_load(pointer, address, "release.start")
        .llvm_ctx("read descriptor continuation")?
        .into_pointer_value();
    Ok(start)
}

fn generator<'ctx>(
    values: &ValueEmitter<'_, 'ctx>,
    frame: &coro::Frame<'ctx>,
    source: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let pointer = values.ctx.ptr_type(AddressSpace::default());
    let owner = values
        .builder
        .build_load(pointer, source, "release.generator")
        .llvm_ctx("consume generator")?;
    let fault = scratch(values, frame, pointer.into(), "release.generator.fault")?;
    let poll = values
        .ctx
        .append_basic_block(values.value, "release.generator.poll");
    let wait = values
        .ctx
        .append_basic_block(values.value, "release.generator.wait");
    let done = values
        .ctx
        .append_basic_block(values.value, "release.generator.done");
    values
        .builder
        .build_unconditional_branch(poll)
        .llvm_ctx("drain generator before release")?;
    values.builder.position_at_end(poll);
    values
        .builder
        .build_store(fault, pointer.const_null())
        .llvm_ctx("clear generator cleanup fault")?;
    let poll_fn = get_or_declare_external(
        values.llvm,
        "hew_checked_generator_close_poll",
        values.ctx.i32_type().fn_type(&[pointer.into(); 3], false),
    )?;
    let status = suspend::call_value(
        values.builder,
        poll_fn,
        &[owner.into(), frame.state.into(), fault.into()],
        "release.generator.status",
    )?
    .into_int_value();
    values
        .builder
        .build_switch(status, done, &[(values.ctx.i32_type().const_zero(), wait)])
        .llvm_ctx("wait for generator cleanup")?;
    values.builder.position_at_end(wait);
    frame.suspend(
        values.ctx,
        values.builder,
        TurnWait::Named(HewTurnWait::Unnamed),
        poll,
    )?;
    values.builder.position_at_end(done);
    let raised = values
        .builder
        .build_load(pointer, fault, "release.generator.raised")
        .llvm_ctx("read generator cleanup fault")?
        .into_pointer_value();
    let fault_code = get_or_declare_external(
        values.llvm,
        "hew_fault_code",
        values.ctx.i32_type().fn_type(&[pointer.into()], false),
    )?;
    let code = suspend::call_value(
        values.builder,
        fault_code,
        &[raised.into()],
        "release.generator.code",
    )?
    .into_int_value();
    combine(values, frame.state, fault, code)?;
    let free = external_drop(values.ctx, values.llvm, "hew_checked_generator_free")?;
    values
        .builder
        .build_call(free, &[owner.into()], "")
        .llvm_ctx("free completed generator")?;
    Ok(())
}
