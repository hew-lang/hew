//! LLVM switched-resume coroutines; physical MIR owns semantic cleanup edges.

use super::suspend::call_value;
use super::*;
use inkwell::attributes::{Attribute, AttributeLoc};
#[cfg(not(feature = "llvm"))]
use inkwell::builder::{token_call, token_none};
#[cfg(feature = "llvm")]
use inkwell::context::AsContextRef;
use inkwell::intrinsics::Intrinsic;
#[cfg(feature = "llvm")]
use inkwell::llvm_sys::{core::LLVMBuildCall2, prelude::LLVMValueRef};
#[cfg(feature = "llvm")]
use inkwell::types::AsTypeRef;
use inkwell::values::AsValueRef;
#[cfg(feature = "llvm")]
use inkwell::values::{BasicValue, CallSiteValue};
use runtime_abi::{
    coro_invocation, managed_frame, managed_frame_operation, managed_frame_slot, poll,
};
use std::cell::Cell;

#[cfg(feature = "llvm")]
fn token_none(ctx: &Context) -> LLVMValueRef {
    // SAFETY: the token constant belongs to this context.
    unsafe {
        inkwell::llvm_sys::core::LLVMConstNull(inkwell::llvm_sys::core::LLVMTokenTypeInContext(
            ctx.as_ctx_ref(),
        ))
    }
}

/// What a turn parked at a suspension waits on, as the reports name it.
#[derive(Clone, Copy)]
pub(super) enum TurnWait<'ctx> {
    /// The suspension yields, or relays a callee that recorded its own wait.
    Unchanged,
    /// A sleep, named with the time its operation wakes.
    Sleep(PointerValue<'ctx>),
    Named(hew_runtime::turn_wait::HewTurnWait),
}

pub(super) struct Frame<'ctx> {
    pub state: PointerValue<'ctx>,
    /// An authored close executes in private cleanup ancestry but completes
    /// the invocation supplied by its caller.
    pub completion_state: PointerValue<'ctx>,
    handle: PointerValue<'ctx>,
    pub budget: PointerValue<'ctx>,
    pub finish: BasicBlock<'ctx>,
    entry: BasicBlock<'ctx>,
    start: BasicBlock<'ctx>,
    suspend: FunctionValue<'ctx>,
    turn_waits: FunctionValue<'ctx>,
    turn_sleeps: FunctionValue<'ctx>,
    exit: BasicBlock<'ctx>,
    pub invalid_destroy: BasicBlock<'ctx>,
    child: Cell<Option<(PointerValue<'ctx>, PointerValue<'ctx>)>>,
    child_invocation: Cell<Option<PointerValue<'ctx>>>,
    managed_view: Cell<Option<PointerValue<'ctx>>>,
    managed_operation: Cell<Option<(PointerValue<'ctx>, PointerValue<'ctx>)>>,
    shared_actor_call: Cell<Option<PointerValue<'ctx>>>,
    managed_frame_type: inkwell::types::StructType<'ctx>,
    managed_frame_slot_type: inkwell::types::StructType<'ctx>,
    managed_frame_operation_type: inkwell::types::StructType<'ctx>,
    invocation_type: inkwell::types::StructType<'ctx>,
    /// The invocation this running segment replaced, restored at suspension.
    published: Publication<'ctx>,
}

fn intrinsic<'ctx>(
    module: &Module<'ctx>,
    name: &str,
    overload: &[BasicTypeEnum<'ctx>],
) -> CodegenResult<FunctionValue<'ctx>> {
    Intrinsic::find(name)
        .and_then(|intrinsic| intrinsic.get_declaration(module, overload))
        .ok_or_else(|| CodegenError::FailClosed(format!("missing LLVM intrinsic {name}")))
}

// Inkwell's basic values exclude tokens. Confine the raw API to calls carrying
// coroutine identity and suspension tokens.
#[cfg(feature = "llvm")]
fn token_call<'ctx>(
    builder: &Builder<'ctx>,
    function: FunctionValue<'ctx>,
    args: &mut [LLVMValueRef],
) -> CallSiteValue<'ctx> {
    // SAFETY: callers supply live values with the intrinsic's declared types;
    // the builder is positioned in the function being emitted.
    unsafe {
        CallSiteValue::new(LLVMBuildCall2(
            builder.as_mut_ptr(),
            function.get_type().as_type_ref(),
            function.as_value_ref(),
            args.as_mut_ptr(),
            u32::try_from(args.len()).expect("coroutine intrinsic argument count fits u32"),
            c"".as_ptr(),
        ))
    }
}

/// The runtime's per-thread poll slots, `hew_cabi::HewPoll`: the countdown an
/// ordinary function's polls spend, the count of deferred regions that
/// suppress them, and the innermost resumable invocation running on the
/// thread, whose cancellation those polls observe.
#[derive(Clone, Copy)]
pub(super) struct PollSlots<'ctx> {
    record: inkwell::types::StructType<'ctx>,
    global: inkwell::values::GlobalValue<'ctx>,
    address: FunctionValue<'ctx>,
}

pub(super) const POLL_BUDGET: u32 = poll::BUDGET;
pub(super) const POLL_SUPPRESSED: u32 = poll::SUPPRESSED;
pub(super) const POLL_STATE: u32 = poll::STATE;

impl<'ctx> PollSlots<'ctx> {
    /// The slots, where the module's target parks turns at polls.
    pub(super) fn of(
        ctx: &'ctx Context,
        target_data: &TargetData,
        module: &Module<'ctx>,
    ) -> CodegenResult<Option<Self>> {
        let triple = module.get_triple();
        if !hew_mir::physical::stackful_polls(&triple.as_str().to_string_lossy()) {
            return Ok(None);
        }
        let pointer = ctx.ptr_type(AddressSpace::default());
        let record = poll::RECORD.llvm_type(ctx, target_data);
        let global = module.get_global(hew_cabi::POLL_SYMBOL).unwrap_or_else(|| {
            let global = module.add_global(record, None, hew_cabi::POLL_SYMBOL);
            global.set_thread_local(true);
            global.set_linkage(inkwell::module::Linkage::External);
            global
        });
        Ok(Some(Self {
            record,
            global,
            address: intrinsic(module, "llvm.threadlocal.address", &[pointer.into()])?,
        }))
    }

    /// The address of one slot on the running thread. It is taken afresh at
    /// each use, so a resumed coroutine never reuses another thread's slot.
    pub(super) fn field(
        &self,
        builder: &Builder<'ctx>,
        index: u32,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let base = if self.global.is_thread_local() {
            call_value(
                builder,
                self.address,
                &[self.global.as_pointer_value().into()],
                "poll.slots",
            )?
            .into_pointer_value()
        } else {
            self.global.as_pointer_value()
        };
        builder
            .build_struct_gep(self.record, base, index, "poll.slot")
            .llvm_ctx("address poll slot")
    }
}

/// Ordinary calls and I/O submission read the active invocation on every
/// target. Without stackful polls the runtime owns the slot itself.
enum InvocationSlot<'ctx> {
    Inline(PollSlots<'ctx>),
    Runtime(FunctionValue<'ctx>),
}

struct Publication<'ctx> {
    slot: InvocationSlot<'ctx>,
    saved: PointerValue<'ctx>,
}

impl<'ctx> Publication<'ctx> {
    fn enter(
        &self,
        ctx: &'ctx Context,
        builder: &Builder<'ctx>,
        state: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let outer = match self.slot {
            InvocationSlot::Inline(slots) => {
                let slot = slots.field(builder, POLL_STATE)?;
                let outer = builder
                    .build_load(ctx.ptr_type(AddressSpace::default()), slot, "poll.outer")
                    .llvm_ctx("read published invocation")?;
                builder
                    .build_store(slot, state)
                    .llvm_ctx("publish invocation")?;
                outer
            }
            InvocationSlot::Runtime(publish) => {
                call_value(builder, publish, &[state.into()], "poll.outer")?
            }
        };
        builder
            .build_store(self.saved, outer)
            .llvm_ctx("keep outer invocation")?;
        Ok(())
    }

    fn leave(&self, ctx: &'ctx Context, builder: &Builder<'ctx>) -> CodegenResult<()> {
        let outer = builder
            .build_load(
                ctx.ptr_type(AddressSpace::default()),
                self.saved,
                "poll.restored",
            )
            .llvm_ctx("read outer invocation")?;
        match self.slot {
            InvocationSlot::Inline(slots) => {
                let slot = slots.field(builder, POLL_STATE)?;
                builder
                    .build_store(slot, outer)
                    .llvm_ctx("restore outer invocation")?;
            }
            InvocationSlot::Runtime(publish) => {
                builder
                    .build_call(publish, &[outer.into()], "")
                    .llvm_ctx("restore outer invocation")?;
            }
        }
        Ok(())
    }
}

pub(super) fn entry_storage<'ctx>(
    ctx: &'ctx Context,
    entry: BasicBlock<'ctx>,
    ty: BasicTypeEnum<'ctx>,
    name: &str,
) -> CodegenResult<PointerValue<'ctx>> {
    let builder = ctx.create_builder();
    if let Some(first) = entry.get_first_instruction() {
        builder.position_before(&first);
    } else {
        builder.position_at_end(entry);
    }
    builder
        .build_alloca(ty, name)
        .llvm_ctx("allocate local storage")
}

pub(super) fn entry_storage_aligned<'ctx>(
    ctx: &'ctx Context,
    entry: BasicBlock<'ctx>,
    ty: BasicTypeEnum<'ctx>,
    align: u32,
    name: &str,
) -> CodegenResult<PointerValue<'ctx>> {
    let slot = entry_storage(ctx, entry, ty, name)?;
    slot.as_instruction()
        .ok_or_else(|| CodegenError::FailClosed("entry alloca lacks instruction".into()))?
        .set_alignment(align)
        .llvm_ctx("align local storage")?;
    Ok(slot)
}

pub(super) fn emit_lifetime_start<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    slot: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let ptr = ctx.ptr_type(AddressSpace::default());
    let func = intrinsic(module, "llvm.lifetime.start", &[ptr.into()])?;
    if func.count_params() == 1 {
        builder
            .build_call(func, &[slot.into()], "")
            .llvm_ctx("start stack slot lifetime")?;
    } else {
        builder
            .build_call(
                func,
                &[ctx.i64_type().const_all_ones().into(), slot.into()],
                "",
            )
            .llvm_ctx("start stack slot lifetime")?;
    }
    Ok(())
}

pub(super) fn emit_lifetime_end<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    slot: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let ptr = ctx.ptr_type(AddressSpace::default());
    let func = intrinsic(module, "llvm.lifetime.end", &[ptr.into()])?;
    if func.count_params() == 1 {
        builder
            .build_call(func, &[slot.into()], "")
            .llvm_ctx("end stack slot lifetime")?;
    } else {
        builder
            .build_call(
                func,
                &[ctx.i64_type().const_all_ones().into(), slot.into()],
                "",
            )
            .llvm_ctx("end stack slot lifetime")?;
    }
    Ok(())
}

/// Publish or retire an invocation's managed root view in its ABI record.
/// The executing invocation owns this field; providers read it only while
/// execution is frozen.
fn bind_managed_frame<'ctx>(
    invocation: inkwell::types::StructType<'ctx>,
    builder: &Builder<'ctx>,
    state: PointerValue<'ctx>,
    view: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let field = builder
        .build_struct_gep(
            invocation,
            state,
            coro_invocation::MANAGED_FRAME,
            "invocation.managed.frame",
        )
        .llvm_ctx("address invocation root view")?;
    builder
        .build_store(field, view)
        .llvm_ctx("publish invocation root view")?;
    Ok(())
}

/// Publish a checked invocation's terminal outcome, as
/// `hew_coro_state_finish` does: record the private status, then move the
/// public status from pending to its terminal value once.
pub(super) fn publish_outcome<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    state: PointerValue<'ctx>,
    status: IntValue<'ctx>,
) -> CodegenResult<()> {
    use hew_runtime::coro_state::CoroStatus;
    let record = coro_invocation::RECORD.llvm_type(ctx, &runtime_abi::module_target_data(module));
    let i32_ty = ctx.i32_type();
    let public = builder
        .build_struct_gep(
            record,
            state,
            coro_invocation::STATUS,
            "invocation.status.slot",
        )
        .llvm_ctx("address invocation status")?;
    let private = builder
        .build_struct_gep(
            record,
            state,
            coro_invocation::PRIVATE_STATUS,
            "invocation.private.slot",
        )
        .llvm_ctx("address invocation private status")?;
    let current = builder
        .build_load(i32_ty, public, "invocation.status")
        .llvm_ctx("read invocation status")?;
    current
        .as_instruction_value()
        .ok_or_else(|| CodegenError::FailClosed("invocation status is not a load".into()))?
        .set_atomic_ordering(inkwell::AtomicOrdering::Acquire)
        .llvm_ctx("observe invocation status")?;
    let pending = builder
        .build_int_compare(
            IntPredicate::EQ,
            current.into_int_value(),
            i32_ty.const_int(CoroStatus::Pending as u64, false),
            "invocation.pending",
        )
        .llvm_ctx("test pending invocation")?;
    let function = builder
        .get_insert_block()
        .and_then(BasicBlock::get_parent)
        .ok_or_else(|| CodegenError::FailClosed("outcome publication lacks a function".into()))?;
    let publish = ctx.append_basic_block(function, "invocation.publish");
    let published = ctx.append_basic_block(function, "invocation.published");
    builder
        .build_conditional_branch(pending, publish, published)
        .llvm_ctx("publish a pending invocation once")?;
    builder.position_at_end(publish);
    let store = builder
        .build_store(private, status)
        .llvm_ctx("record invocation private status")?;
    store
        .set_atomic_ordering(inkwell::AtomicOrdering::Monotonic)
        .llvm_ctx("order invocation private status")?;
    let complete = builder
        .build_int_compare(
            IntPredicate::EQ,
            status,
            i32_ty.const_zero(),
            "invocation.complete",
        )
        .llvm_ctx("test completed invocation")?;
    let cancelled = builder
        .build_int_compare(
            IntPredicate::EQ,
            status,
            i32_ty.const_int(
                u64::from(hew_runtime::fault::HEW_FAULT_CANCELLED.cast_unsigned()),
                false,
            ),
            "invocation.cancelled",
        )
        .llvm_ctx("test cancelled invocation")?;
    let failed = builder
        .build_select(
            cancelled,
            i32_ty.const_int(CoroStatus::Cancelled as u64, false),
            i32_ty.const_int(CoroStatus::Fault as u64, false),
            "invocation.failed",
        )
        .llvm_ctx("classify failed invocation")?
        .into_int_value();
    let terminal = builder
        .build_select(
            complete,
            i32_ty.const_int(CoroStatus::Complete as u64, false),
            failed,
            "invocation.terminal",
        )
        .llvm_ctx("classify terminal invocation")?
        .into_int_value();
    builder
        .build_cmpxchg(
            public,
            i32_ty.const_int(CoroStatus::Pending as u64, false),
            terminal,
            inkwell::AtomicOrdering::Release,
            inkwell::AtomicOrdering::Monotonic,
        )
        .llvm_ctx("publish invocation outcome")?;
    builder
        .build_unconditional_branch(published)
        .llvm_ctx("finish outcome publication")?;
    builder.position_at_end(published);
    Ok(())
}

/// Release a completed child invocation record. A record without owned
/// context, heap storage or entered lexical scopes has nothing to release.
pub(super) fn release_invocation<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    state: PointerValue<'ctx>,
) -> CodegenResult<()> {
    let record = coro_invocation::RECORD.llvm_type(ctx, &runtime_abi::module_target_data(module));
    let depth_slot = builder
        .build_struct_gep(
            record,
            state,
            coro_invocation::LEXICAL_DEPTH,
            "invocation.depth.slot",
        )
        .llvm_ctx("address invocation scope depth")?;
    let flags_slot = builder
        .build_struct_gep(
            record,
            state,
            coro_invocation::FLAGS,
            "invocation.flags.slot",
        )
        .llvm_ctx("address invocation ownership flags")?;
    let depth = builder
        .build_load(ctx.i32_type(), depth_slot, "invocation.depth")
        .llvm_ctx("read invocation scope depth")?
        .into_int_value();
    let flags = builder
        .build_load(ctx.i8_type(), flags_slot, "invocation.flags")
        .llvm_ctx("read invocation ownership flags")?
        .into_int_value();
    let widened = builder
        .build_int_z_extend(flags, ctx.i32_type(), "invocation.flags.wide")
        .llvm_ctx("widen invocation ownership flags")?;
    let owned = builder
        .build_or(depth, widened, "invocation.owned")
        .llvm_ctx("combine invocation release facts")?;
    let trivial = builder
        .build_int_compare(
            IntPredicate::EQ,
            owned,
            ctx.i32_type().const_zero(),
            "invocation.trivial",
        )
        .llvm_ctx("test trivial invocation release")?;
    let function = builder
        .get_insert_block()
        .and_then(BasicBlock::get_parent)
        .ok_or_else(|| CodegenError::FailClosed("invocation release lacks a function".into()))?;
    let release = ctx.append_basic_block(function, "invocation.release");
    let released = ctx.append_basic_block(function, "invocation.released");
    builder
        .build_conditional_branch(trivial, released, release)
        .llvm_ctx("select invocation release")?;
    builder.position_at_end(release);
    let free = get_or_declare_external(
        module,
        "hew_coro_state_free",
        ctx.void_type()
            .fn_type(&[ctx.ptr_type(AddressSpace::default()).into()], false),
    )?;
    builder
        .build_call(free, &[state.into()], "")
        .llvm_ctx("release child invocation record")?;
    builder
        .build_unconditional_branch(released)
        .llvm_ctx("finish child invocation release")?;
    builder.position_at_end(released);
    Ok(())
}

/// Checked child ramps publish a private result on every terminal exit. Acquire
/// completion before observing outputs; after completion or synchronous child
/// destruction, the private result needs only a relaxed load.
pub(super) fn invocation_outcome<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    state: PointerValue<'ctx>,
    private: bool,
) -> CodegenResult<IntValue<'ctx>> {
    let field = builder
        .build_struct_gep(
            coro_invocation::RECORD.llvm_type(ctx, &runtime_abi::module_target_data(module)),
            state,
            if private {
                coro_invocation::PRIVATE_STATUS
            } else {
                coro_invocation::STATUS
            },
            "call.outcome.slot",
        )
        .llvm_ctx("address invocation outcome")?;
    let outcome = builder
        .build_load(ctx.i32_type(), field, "call.outcome")
        .llvm_ctx("read invocation outcome")?;
    outcome
        .as_instruction_value()
        .ok_or_else(|| CodegenError::FailClosed("invocation outcome is not a load".into()))?
        .set_atomic_ordering(if private {
            inkwell::AtomicOrdering::Monotonic
        } else {
            inkwell::AtomicOrdering::Acquire
        })
        .llvm_ctx("observe invocation publication")?;
    Ok(outcome.into_int_value())
}

pub(super) fn begin<'ctx>(
    ctx: &'ctx Context,
    target_data: &TargetData,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    function: FunctionValue<'ctx>,
    state: PointerValue<'ctx>,
) -> CodegenResult<Frame<'ctx>> {
    function.add_attribute(
        AttributeLoc::Function,
        ctx.create_enum_attribute(Attribute::get_named_enum_kind_id("presplitcoroutine"), 0),
    );
    let entry = function
        .get_first_basic_block()
        .ok_or_else(|| CodegenError::FailClosed("coroutine lacks an entry block".into()))?;
    let pointer = ctx.ptr_type(AddressSpace::default());
    let null = pointer.const_null();
    let published = Publication {
        slot: match PollSlots::of(ctx, target_data, module)? {
            Some(slots) => InvocationSlot::Inline(slots),
            None => InvocationSlot::Runtime(get_or_declare_external(
                module,
                "hew_stackful_publish",
                pointer.fn_type(&[pointer.into()], false),
            )?),
        },
        saved: entry_storage(ctx, entry, pointer.into(), "poll.saved")?,
    };
    let id = token_call(
        builder,
        intrinsic(module, "llvm.coro.id", &[])?,
        &mut [
            ctx.i32_type().const_int(16, false).as_value_ref(),
            null.as_value_ref(),
            null.as_value_ref(),
            null.as_value_ref(),
        ],
    );
    let alloc = token_call(
        builder,
        intrinsic(module, "llvm.coro.alloc", &[])?,
        &mut [id.as_value_ref()],
    )
    .try_as_basic_value()
    .basic()
    .unwrap()
    .into_int_value();
    let initial = builder.get_insert_block().unwrap();
    let allocate = ctx.append_basic_block(function, "coro.allocate");
    let start = ctx.append_basic_block(function, "coro.begin");
    builder
        .build_conditional_branch(alloc, allocate, start)
        .llvm_ctx("select coroutine allocation")?;
    builder.position_at_end(allocate);
    let size = call_value(
        builder,
        intrinsic(module, "llvm.coro.size", &[ctx.i64_type().into()])?,
        &[],
        "frame.size",
    )?;
    let allocator = get_or_declare_external(
        module,
        "hew_cont_frame_alloc",
        pointer.fn_type(&[ctx.i64_type().into()], false),
    )?;
    let memory =
        call_value(builder, allocator, &[size.into()], "frame.memory")?.into_pointer_value();
    builder
        .build_unconditional_branch(start)
        .llvm_ctx("initialize coroutine")?;
    builder.position_at_end(start);
    let storage = builder
        .build_phi(pointer, "frame.storage")
        .llvm_ctx("select coroutine storage")?;
    storage.add_incoming(&[(&null, initial), (&memory, allocate)]);
    let handle = token_call(
        builder,
        intrinsic(module, "llvm.coro.begin", &[])?,
        &mut [id.as_value_ref(), storage.as_basic_value().as_value_ref()],
    )
    .try_as_basic_value()
    .basic()
    .unwrap()
    .into_pointer_value();
    let budget_fn = get_or_declare_external(
        module,
        "hew_coro_safepoint_budget",
        pointer.fn_type(&[pointer.into(), ctx.i32_type().into()], false),
    )?;
    let budget = call_value(
        builder,
        budget_fn,
        &[
            state.into(),
            ctx.i32_type()
                .const_int(u64::from(hew_mir::SAFEPOINT_BUDGET), false)
                .into(),
        ],
        "safepoint.budget",
    )?
    .into_pointer_value();
    let body = ctx.append_basic_block(function, "coro.body");
    builder
        .build_unconditional_branch(body)
        .llvm_ctx("enter coroutine body")?;
    let finish = ctx.append_basic_block(function, "coro.finish");
    let final_block = ctx.append_basic_block(function, "coro.final");
    let cleanup = ctx.append_basic_block(function, "coro.cleanup");
    let free_block = ctx.append_basic_block(function, "coro.free");
    let exit = ctx.append_basic_block(function, "coro.exit");
    let invalid_destroy = ctx.append_basic_block(function, "coro.invalid.destroy");
    let suspend = intrinsic(module, "llvm.coro.suspend", &[])?;
    let none = token_none(ctx);
    builder.position_at_end(finish);
    builder
        .build_unconditional_branch(final_block)
        .llvm_ctx("settle coroutine")?;
    builder.position_at_end(final_block);
    published.leave(ctx, builder)?;
    let outcome = token_call(
        builder,
        suspend,
        &mut [none, ctx.bool_type().const_int(1, false).as_value_ref()],
    )
    .try_as_basic_value()
    .basic()
    .unwrap()
    .into_int_value();
    builder
        .build_switch(
            outcome,
            exit,
            &[
                (ctx.i8_type().const_zero(), invalid_destroy),
                (ctx.i8_type().const_int(1, false), cleanup),
            ],
        )
        .llvm_ctx("finish coroutine")?;
    builder.position_at_end(cleanup);
    let memory = token_call(
        builder,
        intrinsic(module, "llvm.coro.free", &[])?,
        &mut [id.as_value_ref(), handle.as_value_ref()],
    )
    .try_as_basic_value()
    .basic()
    .unwrap()
    .into_pointer_value();
    let allocated = builder
        .build_is_not_null(memory, "frame.allocated")
        .llvm_ctx("test heap frame")?;
    builder
        .build_conditional_branch(allocated, free_block, exit)
        .llvm_ctx("release only heap storage")?;
    builder.position_at_end(free_block);
    let free = get_or_declare_external(
        module,
        "hew_cont_frame_free",
        ctx.void_type().fn_type(&[pointer.into()], false),
    )?;
    builder
        .build_call(free, &[memory.into()], "")
        .llvm_ctx("free coroutine storage")?;
    builder
        .build_unconditional_branch(exit)
        .llvm_ctx("finish destruction")?;
    builder.position_at_end(exit);
    token_call(
        builder,
        intrinsic(module, "llvm.coro.end", &[])?,
        &mut [
            handle.as_value_ref(),
            ctx.bool_type().const_zero().as_value_ref(),
            none,
        ],
    );
    builder
        .build_return(Some(&handle))
        .llvm_ctx("return coroutine handle")?;
    builder.position_at_end(invalid_destroy);
    let abort = get_or_declare_external(module, "abort", ctx.void_type().fn_type(&[], false))?;
    builder
        .build_call(abort, &[], "")
        .llvm_ctx("refuse invalid coroutine entry")?;
    builder
        .build_unreachable()
        .llvm_ctx("terminate invalid coroutine entry")?;
    builder.position_at_end(body);
    published.enter(ctx, builder, state)?;
    Ok(Frame {
        published,
        state,
        handle,
        completion_state: state,
        budget,
        finish,
        entry,
        start,
        suspend,
        turn_waits: get_or_declare_external(
            module,
            "hew_turn_waits",
            ctx.void_type().fn_type(&[ctx.i32_type().into()], false),
        )?,
        turn_sleeps: get_or_declare_external(
            module,
            "hew_turn_sleeps",
            ctx.void_type().fn_type(&[pointer.into()], false),
        )?,
        exit,
        invalid_destroy,
        child: Cell::new(None),
        child_invocation: Cell::new(None),
        managed_view: Cell::new(None),
        managed_operation: Cell::new(None),
        shared_actor_call: Cell::new(None),
        managed_frame_type: managed_frame::RECORD.llvm_type(ctx, target_data),
        managed_frame_slot_type: managed_frame_slot::RECORD.llvm_type(ctx, target_data),
        managed_frame_operation_type: managed_frame_operation::RECORD.llvm_type(ctx, target_data),
        invocation_type: coro_invocation::RECORD.llvm_type(ctx, target_data),
    })
}

impl<'ctx> Frame<'ctx> {
    /// Suspend at entry so the authored body lives only in the resume part,
    /// with its fault attribution, and is not copied into the ramp. The ramp
    /// enters the first segment immediately on the current thread.
    pub(super) fn start_in_resume_body(
        &self,
        ctx: &'ctx Context,
        module: &Module<'ctx>,
        builder: &Builder<'ctx>,
    ) -> CodegenResult<()> {
        let f = self.entry.get_parent().unwrap();
        let start = ctx.append_basic_block(f, "coro.first.resume");
        let body = ctx.append_basic_block(f, "coro.first.segment");
        self.end_segment(ctx, builder)?;
        let outcome = self.nonfinal_suspend(ctx, builder);
        builder
            .build_switch(
                outcome,
                start,
                &[
                    (ctx.i8_type().const_zero(), body),
                    (ctx.i8_type().const_int(1, false), self.invalid_destroy),
                ],
            )
            .llvm_ctx("select first coroutine segment")?;
        builder.position_at_end(start);
        builder
            .build_call(
                intrinsic(module, "llvm.coro.resume", &[])?,
                &[self.handle.into()],
                "",
            )
            .llvm_ctx("enter coroutine without yielding")?
            .add_attribute(
                AttributeLoc::Function,
                ctx.create_enum_attribute(Attribute::get_named_enum_kind_id("noinline"), 0),
            );
        builder
            .build_unconditional_branch(self.exit)
            .llvm_ctx("return started coroutine")?;
        builder.position_at_end(body);
        self.begin_segment(ctx, builder)
    }

    /// Publish this invocation for the ordinary polls its segment reaches.
    fn begin_segment(&self, ctx: &'ctx Context, builder: &Builder<'ctx>) -> CodegenResult<()> {
        self.published.enter(ctx, builder, self.state)
    }

    /// Hand the thread's ordinary polls back to the code this segment
    /// returns to.
    fn end_segment(&self, ctx: &'ctx Context, builder: &Builder<'ctx>) -> CodegenResult<()> {
        self.published.leave(ctx, builder)
    }

    /// The caller observes completion while authored cleanup uses shielded
    /// execution ancestry. Keep that private execution in the same live view.
    pub(super) fn bind_cleanup_execution(
        &self,
        ctx: &'ctx Context,
        module: &Module<'ctx>,
        builder: &Builder<'ctx>,
    ) -> CodegenResult<()> {
        let pointer = ctx.ptr_type(AddressSpace::default());
        let view_ty = self.managed_frame_type;
        let child = self.storage(ctx, pointer.into(), "close.execution.root")?;
        builder
            .build_store(child, self.state)
            .llvm_ctx("retain the authored close execution root")?;
        let view = self.storage(ctx, view_ty.into(), "close.completion.view")?;
        let row = builder
            .build_insert_value(
                view_ty.const_zero(),
                child,
                managed_frame::CHILD,
                "close.execution.view",
            )
            .llvm_ctx("link completion to authored cleanup execution")?;
        builder
            .build_store(view, row.into_struct_value())
            .llvm_ctx("initialize the completion invocation view")?;
        bind_managed_frame(self.invocation_type, builder, self.completion_state, view)?;
        let finish = ctx.create_builder();
        finish.position_before(
            &self.finish.get_terminator().ok_or_else(|| {
                CodegenError::FailClosed("cleanup finish lacks its branch".into())
            })?,
        );
        bind_managed_frame(
            self.invocation_type,
            &finish,
            self.completion_state,
            pointer.const_null(),
        )?;
        let free = get_or_declare_external(
            module,
            "hew_coro_state_free",
            ctx.void_type().fn_type(&[pointer.into()], false),
        )?;
        finish
            .build_call(free, &[self.state.into()], "")
            .llvm_ctx("release private cleanup state after retiring its root view")?;
        Ok(())
    }

    pub(super) fn bind_root_entries(
        &self,
        ctx: &'ctx Context,
        builder: &Builder<'ctx>,
        roots: &[(PointerValue<'ctx>, PointerValue<'ctx>, PointerValue<'ctx>)],
    ) -> CodegenResult<()> {
        let row_ty = self.managed_frame_slot_type;
        if roots.is_empty() {
            return Ok(());
        }
        let count = u32::try_from(roots.len())
            .map_err(|_| CodegenError::FailClosed("too many frame roots".into()))?;
        let table_ty = row_ty.array_type(count);
        let table = self.storage(ctx, table_ty.into(), "managed.frame.slots")?;
        for (index, (layout, slot, flag)) in roots.iter().copied().enumerate() {
            // SAFETY: each index names one declared entry of the exact table.
            let row = unsafe {
                builder.build_in_bounds_gep(
                    table_ty,
                    table,
                    &[
                        ctx.i32_type().const_zero(),
                        ctx.i32_type().const_int(index as u64, false),
                    ],
                    "managed.frame.slot",
                )
            }
            .llvm_ctx("address a live frame root")?;
            for (index, entry) in [
                (managed_frame_slot::LAYOUT, layout),
                (managed_frame_slot::SLOT, slot),
                (managed_frame_slot::INITIALIZED, flag),
            ] {
                let field = builder
                    .build_struct_gep(row_ty, row, index, "managed.frame.field")
                    .llvm_ctx("address typed root metadata")?;
                builder
                    .build_store(field, entry)
                    .llvm_ctx("bind typed root metadata")?;
            }
        }
        let view = self.root_view(ctx)?;
        let view_ty = self.managed_frame_type;
        let size = view_ty
            .get_field_type_at_index(managed_frame::COUNT)
            .unwrap()
            .into_int_type();
        let fields: [(u32, BasicValueEnum<'ctx>); 2] = [
            (managed_frame::SLOTS, table.into()),
            (
                managed_frame::COUNT,
                size.const_int(u64::from(count), false).into(),
            ),
        ];
        for (index, value) in fields {
            let field = builder
                .build_struct_gep(view_ty, view, index, "managed.frame.field")
                .llvm_ctx("address managed slot table")?;
            builder
                .build_store(field, value)
                .llvm_ctx("bind managed slot table")?;
        }
        Ok(())
    }

    /// Name `values`, each a layout and its slot, in a table that lives as long
    /// as this frame.
    pub(super) fn value_table(
        &self,
        ctx: &'ctx Context,
        builder: &Builder<'ctx>,
        values: &[(PointerValue<'ctx>, PointerValue<'ctx>)],
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        if values.is_empty() {
            return Ok(ctx.ptr_type(AddressSpace::default()).const_null());
        }
        let row_ty = self.managed_frame_operation_type;
        let count = u32::try_from(values.len())
            .map_err(|_| CodegenError::FailClosed("too many values in a table".into()))?;
        let table_ty = row_ty.array_type(count);
        let table = self.storage(ctx, table_ty.into(), name)?;
        for (index, (layout, slot)) in (0..count).zip(values) {
            // SAFETY: each index names one declared entry of the exact table.
            let row = unsafe {
                builder.build_in_bounds_gep(
                    table_ty,
                    table,
                    &[
                        ctx.i32_type().const_zero(),
                        ctx.i32_type().const_int(u64::from(index), false),
                    ],
                    name,
                )
            }
            .llvm_ctx("address a value table row")?;
            for (index, entry) in [
                (managed_frame_operation::LAYOUT, layout),
                (managed_frame_operation::SLOT, slot),
            ] {
                let field = builder
                    .build_struct_gep(row_ty, row, index, name)
                    .llvm_ctx("address a value table field")?;
                builder
                    .build_store(field, *entry)
                    .llvm_ctx("name a value in its table")?;
            }
        }
        Ok(table)
    }

    fn ramp_builder(&self, ctx: &'ctx Context) -> Builder<'ctx> {
        let builder = ctx.create_builder();
        builder.position_before(&self.start.get_terminator().expect("closed coroutine ramp"));
        builder
    }

    /// Publish only the roots this callable can actually retain. Frame addresses
    /// become persistent after coro.begin, and must dominate every suspend edge.
    fn root_view(&self, ctx: &'ctx Context) -> CodegenResult<PointerValue<'ctx>> {
        if let Some(view) = self.managed_view.get() {
            return Ok(view);
        }
        let view = self.storage(ctx, self.managed_frame_type.into(), "managed.frame")?;
        let builder = self.ramp_builder(ctx);
        builder
            .build_store(view, self.managed_frame_type.const_zero())
            .llvm_ctx("initialize managed roots")?;
        bind_managed_frame(self.invocation_type, &builder, self.state, view)?;
        builder.position_before(
            &self
                .finish
                .get_first_instruction()
                .expect("nonempty coroutine finish"),
        );
        bind_managed_frame(
            self.invocation_type,
            &builder,
            self.state,
            ctx.ptr_type(AddressSpace::default()).const_null(),
        )?;
        self.managed_view.set(Some(view));
        Ok(view)
    }

    fn bind_protocol_root(
        &self,
        ctx: &'ctx Context,
        index: u32,
        slot: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let view = self.root_view(ctx)?;
        let builder = self.ramp_builder(ctx);
        let field = builder
            .build_struct_gep(
                self.managed_frame_type,
                view,
                index,
                "managed.frame.protocol",
            )
            .llvm_ctx("address protocol root")?;
        builder
            .build_store(field, slot)
            .llvm_ctx("bind protocol root")?;
        Ok(())
    }

    fn operation_storage(
        &self,
        ctx: &'ctx Context,
    ) -> CodegenResult<(PointerValue<'ctx>, PointerValue<'ctx>)> {
        if let Some(operation) = self.managed_operation.get() {
            return Ok(operation);
        }
        let pointer = ctx.ptr_type(AddressSpace::default());
        let row = self.managed_frame_operation_type;
        let metadata = self.storage(ctx, row.into(), "managed.operation")?;
        let owner = self.storage(ctx, pointer.into(), "managed.operation.owner")?;
        let builder = self.ramp_builder(ctx);
        let layout = builder
            .build_struct_gep(
                row,
                metadata,
                managed_frame_operation::LAYOUT,
                "managed.operation.layout",
            )
            .llvm_ctx("address active operation descriptor")?;
        let slot = builder
            .build_struct_gep(
                row,
                metadata,
                managed_frame_operation::SLOT,
                "managed.operation.slot",
            )
            .llvm_ctx("address active operation owner")?;
        builder
            .build_store(layout, pointer.const_null())
            .llvm_ctx("initialize inactive operation")?;
        builder
            .build_store(slot, pointer.const_null())
            .llvm_ctx("initialize inactive operation slot")?;
        builder
            .build_store(owner, pointer.const_null())
            .llvm_ctx("initialize protocol owner")?;
        let result = (metadata, owner);
        self.bind_protocol_root(ctx, managed_frame::OPERATION, metadata)?;
        self.managed_operation.set(Some(result));
        Ok(result)
    }

    pub(super) fn bind_operation(
        &self,
        ctx: &'ctx Context,
        builder: &Builder<'ctx>,
        layout: PointerValue<'ctx>,
        owner: PointerValue<'ctx>,
    ) -> CodegenResult<()> {
        let (metadata, slot) = self.operation_storage(ctx)?;
        let row = self.managed_frame_operation_type;
        let field = builder
            .build_struct_gep(
                row,
                metadata,
                managed_frame_operation::LAYOUT,
                "managed.operation.layout",
            )
            .llvm_ctx("address active protocol descriptor")?;
        let address = builder
            .build_struct_gep(
                row,
                metadata,
                managed_frame_operation::SLOT,
                "managed.operation.slot",
            )
            .llvm_ctx("address active protocol slot")?;
        builder
            .build_store(slot, owner)
            .llvm_ctx("retain current protocol handle")?;
        // Publish this address after coro.begin, when coroutine splitting can
        // place the owner cell in its persistent frame. A pointer stored in
        // the ramp's aggregate initializer would retain the ramp stack slot.
        builder
            .build_store(address, slot)
            .llvm_ctx("bind persistent protocol handle slot")?;
        builder
            .build_store(field, layout)
            .llvm_ctx("publish typed protocol owner")?;
        Ok(())
    }

    pub(super) fn clear_operation(
        &self,
        ctx: &'ctx Context,
        builder: &Builder<'ctx>,
    ) -> CodegenResult<()> {
        let pointer = ctx.ptr_type(AddressSpace::default());
        self.bind_operation(ctx, builder, pointer.const_null(), pointer.const_null())
    }

    fn child_invocation_storage(&self, ctx: &'ctx Context) -> CodegenResult<PointerValue<'ctx>> {
        if let Some(storage) = self.child_invocation.get() {
            return Ok(storage);
        }
        let storage = self.storage(ctx, self.invocation_type.into(), "call.child.invocation")?;
        self.child_invocation.set(Some(storage));
        Ok(storage)
    }

    /// Initialize an ordinary child invocation in this frame. The child
    /// borrows this invocation's execution context and inherits its poll
    /// suppression; it owns nothing the release must free.
    pub fn init_child(
        &self,
        ctx: &'ctx Context,
        builder: &Builder<'ctx>,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let storage = self.child_invocation_storage(ctx)?;
        let record = self.invocation_type;
        let parent_field = |index: u32, ty: BasicTypeEnum<'ctx>, name: &str| {
            let field = builder
                .build_struct_gep(record, self.state, index, name)
                .llvm_ctx("address parent invocation field")?;
            builder
                .build_load(ty, field, name)
                .llvm_ctx("read parent invocation field")
        };
        let context = parent_field(
            coro_invocation::CONTEXT,
            ctx.ptr_type(AddressSpace::default()).into(),
            "parent.context",
        )?;
        let suppression = parent_field(
            coro_invocation::POLL_SUPPRESSION,
            ctx.i32_type().into(),
            "parent.poll.suppression",
        )?;
        let i32_ty = ctx.i32_type();
        let i8_ty = ctx.i8_type();
        let fields: [(u32, BasicValueEnum<'ctx>); 9] = [
            (coro_invocation::CONTEXT, context),
            (
                coro_invocation::STATUS,
                i32_ty
                    .const_int(hew_runtime::coro_state::CoroStatus::Pending as u64, false)
                    .into(),
            ),
            // A private status of one is "not yet completed".
            (
                coro_invocation::PRIVATE_STATUS,
                i32_ty.const_int(1, false).into(),
            ),
            (coro_invocation::POLL_SUPPRESSION, suppression),
            (coro_invocation::LEXICAL_DEPTH, i32_ty.const_zero().into()),
            (coro_invocation::FLAGS, i8_ty.const_zero().into()),
            (coro_invocation::CLEANUP_FAULT, i8_ty.const_zero().into()),
            (
                coro_invocation::CLEANUP_ABANDON_IO,
                i8_ty.const_zero().into(),
            ),
            (
                coro_invocation::MANAGED_FRAME,
                ctx.ptr_type(AddressSpace::default()).const_null().into(),
            ),
        ];
        for (index, value) in fields {
            let field = builder
                .build_struct_gep(record, storage, index, "child.invocation.field")
                .llvm_ctx("address child invocation field")?;
            builder
                .build_store(field, value)
                .llvm_ctx("initialize child invocation field")?;
        }
        Ok(storage)
    }

    pub fn init_child_with(
        &self,
        ctx: &'ctx Context,
        module: &Module<'ctx>,
        builder: &Builder<'ctx>,
        init_symbol: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let pointer = ctx.ptr_type(AddressSpace::default());
        let storage = self.child_invocation_storage(ctx)?;
        let init = get_or_declare_external(
            module,
            init_symbol,
            ctx.void_type().fn_type(&[pointer.into(); 2], false),
        )?;
        builder
            .build_call(init, &[storage.into(), self.state.into()], "")
            .llvm_ctx("initialize the frame-owned child invocation")?;
        Ok(storage)
    }

    pub fn child_storage(
        &self,
        ctx: &'ctx Context,
    ) -> CodegenResult<(PointerValue<'ctx>, PointerValue<'ctx>)> {
        if let Some(slots) = self.child.get() {
            return Ok(slots);
        }
        let pointer = ctx.ptr_type(AddressSpace::default());
        let slots = (
            self.storage(ctx, pointer.into(), "call.child.state")?,
            self.storage(ctx, pointer.into(), "call.child.frame")?,
        );
        let builder = self.ramp_builder(ctx);
        builder
            .build_store(slots.0, pointer.const_null())
            .llvm_ctx("initialize child root view")?;
        self.bind_protocol_root(ctx, managed_frame::CHILD, slots.0)?;
        self.child.set(Some(slots));
        Ok(slots)
    }

    pub fn storage(
        &self,
        ctx: &'ctx Context,
        ty: BasicTypeEnum<'ctx>,
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        entry_storage(ctx, self.entry, ty, name)
    }

    pub fn storage_aligned(
        &self,
        ctx: &'ctx Context,
        ty: BasicTypeEnum<'ctx>,
        align: u32,
        name: &str,
    ) -> CodegenResult<PointerValue<'ctx>> {
        entry_storage_aligned(ctx, self.entry, ty, align, name)
    }

    pub fn shared_actor_call_storage(
        &self,
        ctx: &'ctx Context,
    ) -> CodegenResult<PointerValue<'ctx>> {
        if let Some(slot) = self.shared_actor_call.get() {
            return Ok(slot);
        }
        let words = u32::try_from(
            hew_runtime::actor_call_native::HEW_ACTOR_CALL_SLOT_BYTES / std::mem::size_of::<u64>(),
        )
        .expect("actor call slot words fit u32");
        let slot = self.storage_aligned(
            ctx,
            ctx.i64_type().array_type(words).into(),
            hew_runtime::actor_call_native::HEW_ACTOR_CALL_SLOT_ALIGN,
            "frame.actor.call.shared",
        )?;
        self.shared_actor_call.set(Some(slot));
        Ok(slot)
    }

    pub fn select_actor_call_storage(
        &self,
        ctx: &'ctx Context,
    ) -> CodegenResult<PointerValue<'ctx>> {
        let words = u32::try_from(
            hew_runtime::actor_call_native::HEW_ACTOR_CALL_SLOT_BYTES / std::mem::size_of::<u64>(),
        )
        .expect("actor call slot words fit u32");
        self.storage_aligned(
            ctx,
            ctx.i64_type().array_type(words).into(),
            hew_runtime::actor_call_native::HEW_ACTOR_CALL_SLOT_ALIGN,
            "frame.actor.call.select",
        )
    }

    fn nonfinal_suspend(&self, ctx: &'ctx Context, builder: &Builder<'ctx>) -> IntValue<'ctx> {
        let none = token_none(ctx);
        token_call(
            builder,
            self.suspend,
            &mut [none, ctx.bool_type().const_zero().as_value_ref()],
        )
        .try_as_basic_value()
        .basic()
        .unwrap()
        .into_int_value()
    }

    /// Park the invocation until it is resumed, recording what an actor turn
    /// parked here waits on for the program-end reports.
    ///
    /// Cancellation resumes the body, which runs its own cleanup and completes.
    /// Only a completed frame may be destroyed, so the destroy part holds
    /// nothing but the frame's release instead of a second copy of the body.
    pub fn suspend(
        &self,
        ctx: &'ctx Context,
        builder: &Builder<'ctx>,
        wait: TurnWait<'ctx>,
        resumed: BasicBlock<'ctx>,
    ) -> CodegenResult<()> {
        let function = self.entry.get_parent().unwrap();
        match wait {
            TurnWait::Unchanged => {}
            TurnWait::Sleep(sleep) => {
                builder
                    .build_call(self.turn_sleeps, &[sleep.into()], "")
                    .llvm_ctx("record the sleep a turn parks on")?;
            }
            TurnWait::Named(wait) => {
                let wait = ctx.i32_type().const_int(wait as u64, false);
                builder
                    .build_call(self.turn_waits, &[wait.into()], "")
                    .llvm_ctx("record what a turn parks on")?;
            }
        }
        self.end_segment(ctx, builder)?;
        let outcome = self.nonfinal_suspend(ctx, builder);
        let resuming = ctx.append_basic_block(function, "coro.resume.segment");
        builder
            .build_switch(
                outcome,
                self.exit,
                &[
                    (ctx.i8_type().const_zero(), resuming),
                    (ctx.i8_type().const_int(1, false), self.invalid_destroy),
                ],
            )
            .llvm_ctx("dispatch coroutine suspension")?;
        builder.position_at_end(resuming);
        self.begin_segment(ctx, builder)?;
        builder
            .build_unconditional_branch(resumed)
            .llvm_ctx("continue resumed segment")?;
        Ok(())
    }
}

pub(super) fn handle_operation<'ctx>(
    ctx: &'ctx Context,
    module: &Module<'ctx>,
    builder: &Builder<'ctx>,
    handle: PointerValue<'ctx>,
    name: &str,
) -> CodegenResult<()> {
    let function = builder
        .get_insert_block()
        .and_then(|block| block.get_parent())
        .unwrap();
    let invoke = ctx.append_basic_block(function, "coro.handle.invoke");
    let done = ctx.append_basic_block(function, "coro.handle.done");
    let present = builder
        .build_is_not_null(handle, "coro.handle.present")
        .llvm_ctx("test optional coroutine handle")?;
    builder
        .build_conditional_branch(present, invoke, done)
        .llvm_ctx("select coroutine operation")?;
    builder.position_at_end(invoke);
    builder
        .build_call(intrinsic(module, name, &[])?, &[handle.into()], "")
        .llvm_ctx("operate on coroutine")?;
    builder
        .build_unconditional_branch(done)
        .llvm_ctx("finish coroutine operation")?;
    builder.position_at_end(done);
    Ok(())
}

#[cfg(test)]
mod abi_tests {
    use super::super::{c_mirror_mismatch, field_size, host_target_data};
    use super::*;
    use hew_cabi::coro::HewCoroInvocation;
    use hew_cabi::managed::{HewManagedFrame, HewManagedFrameOperation, HewManagedFrameSlot};
    use runtime_abi::{
        coro_invocation, managed_frame, managed_frame_operation, managed_frame_slot,
    };
    use std::mem::{align_of, offset_of, size_of};

    #[test]
    fn invocation_storage_matches_the_runtime_c_abi() {
        let fields = [
            (
                offset_of!(HewCoroInvocation, context),
                field_size(|record: &HewCoroInvocation| &record.context),
            ),
            (
                offset_of!(HewCoroInvocation, status),
                field_size(|record: &HewCoroInvocation| &record.status),
            ),
            (
                offset_of!(HewCoroInvocation, private_status),
                field_size(|record: &HewCoroInvocation| &record.private_status),
            ),
            (
                offset_of!(HewCoroInvocation, poll_suppression),
                field_size(|record: &HewCoroInvocation| &record.poll_suppression),
            ),
            (
                offset_of!(HewCoroInvocation, lexical_depth),
                field_size(|record: &HewCoroInvocation| &record.lexical_depth),
            ),
            (
                offset_of!(HewCoroInvocation, flags),
                field_size(|record: &HewCoroInvocation| &record.flags),
            ),
            (
                offset_of!(HewCoroInvocation, cleanup_fault),
                field_size(|record: &HewCoroInvocation| &record.cleanup_fault),
            ),
            (
                offset_of!(HewCoroInvocation, cleanup_abandon_io),
                field_size(|record: &HewCoroInvocation| &record.cleanup_abandon_io),
            ),
            (
                offset_of!(HewCoroInvocation, managed_frame),
                field_size(|record: &HewCoroInvocation| &record.managed_frame),
            ),
        ];
        let ctx = Context::create();
        let record = coro_invocation::RECORD.llvm_type(&ctx, &host_target_data());
        let mismatch = |mirror| {
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewCoroInvocation>(),
                align_of::<HewCoroInvocation>(),
            )
        };
        assert_eq!(mismatch(record), None);
        let mut reordered = record.get_field_types();
        reordered.swap(0, 1);
        assert!(mismatch(ctx.struct_type(&reordered, false)).is_some());
    }

    #[test]
    fn managed_frame_matches_the_cabi_layout() {
        let ctx = Context::create();
        let target = host_target_data();
        let mirror = managed_frame::RECORD.llvm_type(&ctx, &target);
        let fields = [
            (
                offset_of!(HewManagedFrame, slots),
                field_size(|frame: &HewManagedFrame| &frame.slots),
            ),
            (
                offset_of!(HewManagedFrame, count),
                field_size(|frame: &HewManagedFrame| &frame.count),
            ),
            (
                offset_of!(HewManagedFrame, child),
                field_size(|frame: &HewManagedFrame| &frame.child),
            ),
            (
                offset_of!(HewManagedFrame, operation),
                field_size(|frame: &HewManagedFrame| &frame.operation),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewManagedFrame>(),
                align_of::<HewManagedFrame>(),
            ),
            None
        );
        let truncated = ctx.struct_type(&mirror.get_field_types()[..3], false);
        assert!(c_mirror_mismatch(
            truncated,
            &fields,
            size_of::<HewManagedFrame>(),
            align_of::<HewManagedFrame>(),
        )
        .is_some());
    }

    #[test]
    fn managed_frame_slot_matches_the_cabi_layout() {
        let ctx = Context::create();
        let mirror = managed_frame_slot::RECORD.llvm_type(&ctx, &host_target_data());
        let fields = [
            (
                offset_of!(HewManagedFrameSlot, layout),
                field_size(|slot: &HewManagedFrameSlot| &slot.layout),
            ),
            (
                offset_of!(HewManagedFrameSlot, slot),
                field_size(|slot: &HewManagedFrameSlot| &slot.slot),
            ),
            (
                offset_of!(HewManagedFrameSlot, initialized),
                field_size(|slot: &HewManagedFrameSlot| &slot.initialized),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewManagedFrameSlot>(),
                align_of::<HewManagedFrameSlot>(),
            ),
            None
        );
        let truncated = ctx.struct_type(&mirror.get_field_types()[..2], false);
        assert!(c_mirror_mismatch(
            truncated,
            &fields,
            size_of::<HewManagedFrameSlot>(),
            align_of::<HewManagedFrameSlot>(),
        )
        .is_some());
    }

    #[test]
    fn managed_frame_operation_matches_the_cabi_layout() {
        let ctx = Context::create();
        let mirror = managed_frame_operation::RECORD.llvm_type(&ctx, &host_target_data());
        let fields = [
            (
                offset_of!(HewManagedFrameOperation, layout),
                field_size(|operation: &HewManagedFrameOperation| &operation.layout),
            ),
            (
                offset_of!(HewManagedFrameOperation, slot),
                field_size(|operation: &HewManagedFrameOperation| &operation.slot),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewManagedFrameOperation>(),
                align_of::<HewManagedFrameOperation>(),
            ),
            None
        );
        let wrong = ctx.struct_type(&[ctx.i32_type().into(), ctx.i32_type().into()], false);
        assert!(c_mirror_mismatch(
            wrong,
            &fields,
            size_of::<HewManagedFrameOperation>(),
            align_of::<HewManagedFrameOperation>(),
        )
        .is_some());
    }
}
