//! How C integers narrower than `int` cross a call boundary.
//!
//! A `bool`, `u8`, `i8`, `u16` or `i16` travels in a full register, and the
//! bits above the value are only defined when one side widens them. LLVM
//! records that with `zeroext`/`signext`, and the attribute means different
//! things on each side of a call:
//!
//! - On a parameter, it is the caller's promise and the callee's assumption.
//!   rustc marks narrow parameters on x86-64 and Apple AArch64, and every
//!   `bool` on every target, so a release-built runtime reads the whole
//!   register. Hew therefore widens every narrow argument it passes to a C
//!   symbol. Widening is never wrong, so this needs no per-target table.
//! - On a return, it is the callee's promise and the caller's assumption.
//!   rustc on x86-64 Linux returns `u8`/`i8` unwidened, so an imported
//!   narrow return is never marked and LLVM masks the value itself. The one
//!   exception is a C `bool` (`i1`), which every target widens.
//! - A Hew definition that C may call never assumes its caller widened a
//!   parameter (rustc on AArch64 Linux does not), and widens every narrow
//!   value it returns, which a caller on Apple AArch64 relies on.
//!
//! [`seal_c_scalar_widening`] enforces those rules over the whole module
//! before LLVM verification, so an unwidened narrow argument cannot reach an
//! object file.

use inkwell::attributes::{Attribute, AttributeLoc};
use inkwell::values::{CallSiteValue, InstructionOpcode};

use super::*;

/// How a C integer narrower than `int` fills the rest of its register.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Widen {
    /// `bool` and unsigned integers: `zeroext`.
    Zero,
    /// Signed integers: `signext`.
    Sign,
}

impl Widen {
    const KINDS: [Self; 2] = [Self::Zero, Self::Sign];

    /// The widening a Hew scalar takes as a C argument, or `None` when it
    /// already fills a register.
    pub(super) fn of(ty: &ResolvedTy) -> Option<Self> {
        match ty {
            ResolvedTy::Bool | ResolvedTy::U8 | ResolvedTy::U16 => Some(Self::Zero),
            ResolvedTy::I8 | ResolvedTy::I16 => Some(Self::Sign),
            _ => None,
        }
    }

    fn kind_id(self) -> u32 {
        Attribute::get_named_enum_kind_id(match self {
            Self::Zero => "zeroext",
            Self::Sign => "signext",
        })
    }

    /// The attribute, in the context that owns `function`.
    pub(super) fn attribute(self, function: FunctionValue<'_>) -> Attribute {
        function
            .get_type()
            .get_context()
            .create_enum_attribute(self.kind_id(), 0)
    }
}

/// The width of `ty` when it is an integer narrower than a C `int`.
fn narrow_bits<'ctx>(ty: impl Into<BasicMetadataTypeEnum<'ctx>>) -> Option<u32> {
    match ty.into() {
        BasicMetadataTypeEnum::IntType(int) if int.get_bit_width() < 32 => {
            Some(int.get_bit_width())
        }
        _ => None,
    }
}

/// The per-parameter widening for a C declaration. An `i1` parameter can
/// only be a C `bool`; every other narrow parameter must be named in
/// `widen`, because its LLVM type has lost its signedness.
fn parameter_widening(
    symbol: &str,
    ty: FunctionType<'_>,
    widen: &[(u32, Widen)],
) -> CodegenResult<Vec<Option<Widen>>> {
    let params = ty.get_param_types();
    let mut plan = vec![None; params.len()];
    for &(index, kind) in widen {
        let slot = plan.get_mut(index as usize).ok_or_else(|| {
            CodegenError::FailClosed(format!(
                "C declaration `{symbol}` widens missing parameter {index}"
            ))
        })?;
        if narrow_bits(params[index as usize]).is_none() {
            return Err(CodegenError::FailClosed(format!(
                "C declaration `{symbol}` widens parameter {index}, which fills a register"
            )));
        }
        *slot = Some(kind);
    }
    for (index, (param, slot)) in params.iter().zip(&mut plan).enumerate() {
        match narrow_bits(*param) {
            Some(1) => {
                if slot.is_some_and(|kind| kind != Widen::Zero) {
                    return Err(CodegenError::FailClosed(format!(
                        "C declaration `{symbol}` sign-extends its bool parameter {index}"
                    )));
                }
                *slot = Some(Widen::Zero);
            }
            Some(_) if slot.is_none() => {
                return Err(CodegenError::FailClosed(format!(
                    "C declaration `{symbol}` leaves narrow parameter {index} without a widening"
                )));
            }
            _ => {}
        }
    }
    Ok(plan)
}

/// Declare a C symbol whose parameters all fill a register or are `bool`
/// (`i1`), or reuse its existing declaration.
pub(super) fn get_or_declare_external<'ctx>(
    module: &Module<'ctx>,
    symbol: &str,
    expected: FunctionType<'ctx>,
) -> CodegenResult<FunctionValue<'ctx>> {
    get_or_declare_external_widened(module, symbol, expected, &[])
}

/// Declare a C symbol, widening each narrow parameter named in `widen` by
/// its C type, or reuse an existing declaration that agrees exactly.
pub(super) fn get_or_declare_external_widened<'ctx>(
    module: &Module<'ctx>,
    symbol: &str,
    expected: FunctionType<'ctx>,
    widen: &[(u32, Widen)],
) -> CodegenResult<FunctionValue<'ctx>> {
    let plan = parameter_widening(symbol, expected, widen)?;
    if let Some(existing) = module.get_function(symbol) {
        if existing.get_type() != expected {
            return Err(CodegenError::FailClosed(format!(
                "runtime declaration `{symbol}` has type {:?}, expected {:?}",
                existing.get_type(),
                expected
            )));
        }
        for (index, kind) in plan.iter().enumerate() {
            if param_widening(existing, index as u32) != *kind {
                return Err(CodegenError::FailClosed(format!(
                    "runtime declaration `{symbol}` disagrees on how parameter {index} widens"
                )));
            }
        }
        return Ok(existing);
    }
    let function = module.add_function(symbol, expected, Some(Linkage::External));
    for (index, kind) in plan.iter().enumerate() {
        if let Some(kind) = kind {
            function.add_attribute(AttributeLoc::Param(index as u32), kind.attribute(function));
        }
    }
    if expected.get_return_type().and_then(narrow_bits) == Some(1) {
        function.add_attribute(AttributeLoc::Return, Widen::Zero.attribute(function));
    }
    annotate_runtime_attributes(symbol, function);
    Ok(function)
}

/// What a runtime body promises about every call to it.
///
/// Every runtime symbol with a row is `extern "C"`: a panic aborts at its
/// boundary, so no call unwinds and each gets `nounwind`. Each row holds only
/// while the body it names keeps the promise; a body that changes moves to
/// the row it now satisfies.
#[derive(Clone, Copy, Debug)]
struct Effects {
    /// `willreturn`: the body finishes in bounded steps without waiting on
    /// another thread or running code it does not own, such as value drop
    /// thunks, terminate functions and callbacks.
    returns: bool,
    /// Return `noalias`: the result is storage the body allocated and has not
    /// published to any other owner.
    fresh: bool,
    /// `nosync`, `nofree`, a `readonly` first argument and
    /// [`READS_ARGUMENT_AND_REACHABLE`]: the body only reads, through its first
    /// argument and the memory that argument reaches.
    reads: bool,
}

/// May wait on another thread or run code the body does not own.
const UNWIND_FREE: Effects = Effects {
    returns: false,
    fresh: false,
    reads: false,
};
const RETURNS: Effects = Effects {
    returns: true,
    ..UNWIND_FREE
};
const FRESH: Effects = Effects {
    fresh: true,
    ..UNWIND_FREE
};
const FRESH_RETURNS: Effects = Effects {
    returns: true,
    fresh: true,
    reads: false,
};
const READS: Effects = Effects {
    returns: true,
    fresh: false,
    reads: true,
};

/// `memory(argmem: read, other: read)` in LLVM's `MemoryEffects` encoding:
/// two bits per location with `Ref` as 1, argument memory at location 0 and
/// other memory at location 3.
const READS_ARGUMENT_AND_REACHABLE: u64 = 1 | 1 << 6;

fn runtime_effects(symbol: &str) -> Option<Effects> {
    Some(match symbol {
        // Reads the primary diagnostic code behind the fault's `Arc`.
        "hew_fault_code" => READS,
        // Allocate unpublished storage, or return null on refusal.
        "hew_actor_payload_try_alloc"
        | "hew_cont_frame_alloc"
        | "hew_actor_send_wait_new"
        | "hew_actor_send_wait_new_inline" => FRESH_RETURNS,
        // Capture a failure origin or acquire a code lease while allocating.
        "hew_vec_new_with_elem_layout" | "hew_fault_new" | "hew_fault_new_bounds" => FRESH,
        // Plain reads, stamps, frees and stores into caller storage. A null
        // vector records a C-ABI guard error, so its length is no pure read.
        "hew_vec_len"
        | "hew_coro_state_waker"
        | "hew_coro_state_request_deadline"
        | "hew_coro_state_token"
        | "hew_stack_check"
        | "hew_coro_state_sender"
        | "hew_local_sender"
        | "hew_coro_safepoint_budget"
        | "hew_actor_payload_free"
        | "hew_cont_frame_free" => RETURNS,
        // Cancel expired tokens, fire timers, take locks, publish objects,
        // drop payloads or free actors.
        "hew_coro_state_is_cancelled"
        | "hew_coro_state_cancel_code"
        | "hew_actor_call_failure"
        | "hew_fault_set_site_in_image"
        | "hew_coro_safepoint"
        | "hew_actor_wait_edge_prepare"
        | "hew_actor_wait_edge_pending"
        | "hew_actor_wait_edge_free"
        | "hew_actor_wait_edge_new_for_call"
        | "hew_actor_turn_wait_prepare"
        | "hew_actor_turn_wait_pending"
        | "hew_checked_scope_wait_pending"
        | "hew_actor_timer_new"
        | "hew_actor_timer_new_inline"
        | "hew_actor_call_init_in_place"
        | "hew_actor_call_init_inline"
        | "hew_actor_call_resume_in_place"
        | "hew_actor_submit_init_in_place"
        | "hew_actor_submit_init_inline"
        | "hew_actor_call_poll"
        | "hew_actor_call_free"
        | "hew_actor_submit_native"
        | "hew_actor_submit_native_inline"
        | "hew_actor_submit_native_terminal"
        | "hew_actor_submit_native_terminal_inline"
        | "hew_actor_handle_retain"
        | "hew_actor_handle_release" => UNWIND_FREE,
        _ => return None,
    })
}

fn enum_attribute(function: FunctionValue<'_>, name: &str, value: u64) -> Attribute {
    function
        .get_type()
        .get_context()
        .create_enum_attribute(Attribute::get_named_enum_kind_id(name), value)
}

/// Attach the [`Effects`] of a runtime declaration.
fn annotate_runtime_attributes(symbol: &str, function: FunctionValue<'_>) {
    let Some(effects) = runtime_effects(symbol) else {
        return;
    };
    let mut on_function = vec![("nounwind", 0)];
    if effects.returns {
        on_function.push(("willreturn", 0));
    }
    if effects.reads {
        on_function.extend([
            ("nosync", 0),
            ("nofree", 0),
            ("memory", READS_ARGUMENT_AND_REACHABLE),
        ]);
        function.add_attribute(
            AttributeLoc::Param(0),
            enum_attribute(function, "readonly", 0),
        );
    }
    for (name, value) in on_function {
        function.add_attribute(
            AttributeLoc::Function,
            enum_attribute(function, name, value),
        );
    }
    if effects.fresh {
        function.add_attribute(AttributeLoc::Return, enum_attribute(function, "noalias", 0));
    }
}

/// The arguments of one C call, marking the storage the callee only borrows.
#[derive(Clone, Debug, Default)]
pub(super) struct CallArgs<'ctx> {
    values: Vec<BasicMetadataValueEnum<'ctx>>,
    lent: Vec<u32>,
}

impl<'ctx> CallArgs<'ctx> {
    pub(super) fn new() -> Self {
        Self::default()
    }

    pub(super) fn values(&self) -> &[BasicMetadataValueEnum<'ctx>] {
        &self.values
    }

    /// Pass an argument whose ownership or address the callee may keep.
    pub(super) fn push(&mut self, value: impl Into<BasicMetadataValueEnum<'ctx>>) {
        self.values.push(value.into());
    }

    /// Pass storage the callee reads or fills during the call and never keeps,
    /// so the call site records `captures(none)` for it.
    pub(super) fn lend(&mut self, storage: PointerValue<'ctx>) {
        self.lent.push(self.len());
        self.values.push(storage.into());
    }

    /// Pass `wrapper` lent when it is call-scoped inline storage, or owned.
    pub(super) fn pass_wrapper(&mut self, wrapper: PointerValue<'ctx>, inline: bool) {
        if inline {
            self.lend(wrapper);
        } else {
            self.push(wrapper);
        }
    }

    /// Append `other`, keeping what it lends.
    pub(super) fn append(&mut self, other: &Self) {
        let offset = self.len();
        self.lent
            .extend(other.lent.iter().map(|index| offset + index));
        self.values.extend_from_slice(&other.values);
    }

    fn len(&self) -> u32 {
        u32::try_from(self.values.len()).expect("a C call has fewer than 2^32 arguments")
    }

    /// Emit the call through [`emit_call`] and record what it borrows.
    pub(super) fn emit(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        name: &str,
    ) -> CodegenResult<CallSiteValue<'ctx>> {
        let call = emit_call(builder, function, &self.values, name)?;
        for &index in &self.lent {
            call.add_attribute(
                AttributeLoc::Param(index),
                enum_attribute(function, "captures", 0),
            );
        }
        Ok(call)
    }

    /// Emit a call that returns a value.
    pub(super) fn value(
        &self,
        builder: &Builder<'ctx>,
        function: FunctionValue<'ctx>,
        name: &str,
    ) -> CodegenResult<BasicValueEnum<'ctx>> {
        self.emit(builder, function, name)?
            .try_as_basic_value()
            .basic()
            .ok_or_else(|| CodegenError::FailClosed(format!("C call `{name}` returned no value")))
    }
}

fn param_widening(function: FunctionValue<'_>, index: u32) -> Option<Widen> {
    Widen::KINDS.into_iter().find(|kind| {
        function
            .get_enum_attribute(AttributeLoc::Param(index), kind.kind_id())
            .is_some()
    })
}

fn return_widening(function: FunctionValue<'_>) -> Option<Widen> {
    Widen::KINDS.into_iter().find(|kind| {
        function
            .get_enum_attribute(AttributeLoc::Return, kind.kind_id())
            .is_some()
    })
}

/// Realize stored Hew booleans at a declared C call boundary. Other scalar
/// carriers already have their ABI widths; an arbitrary integer is not a bool.
pub(super) fn emit_call<'ctx>(
    builder: &Builder<'ctx>,
    function: FunctionValue<'ctx>,
    arguments: &[BasicMetadataValueEnum<'ctx>],
    name: &str,
) -> CodegenResult<CallSiteValue<'ctx>> {
    let mut arguments = arguments.to_vec();
    if function.count_basic_blocks() == 0 && function.get_intrinsic_id() == 0 {
        for (parameter, argument) in function
            .get_type()
            .get_param_types()
            .iter()
            .zip(&mut arguments)
        {
            let BasicMetadataTypeEnum::IntType(parameter) = parameter else {
                continue;
            };
            if parameter.get_bit_width() != 1 {
                continue;
            }
            let BasicMetadataValueEnum::IntValue(value) = *argument else {
                return Err(CodegenError::FailClosed(
                    "C bool argument lacks an integer carrier".into(),
                ));
            };
            match value.get_type().get_bit_width() {
                1 => {}
                8 => {
                    *argument = builder
                        .build_int_truncate(value, *parameter, "c.bool")
                        .llvm_ctx("convert stored bool to C bool")?
                        .into();
                }
                _ => {
                    return Err(CodegenError::FailClosed(
                        "C bool argument is not a stored Hew bool".into(),
                    ))
                }
            }
        }
    }
    builder
        .build_call(function, &arguments, name)
        .llvm_ctx("emit physical runtime call")
}

/// Check every function against the narrow-scalar contract and mirror each
/// declaration's widening onto its direct call sites.
///
/// A body-less non-intrinsic function is a C import: every narrow parameter
/// carries its widening. A definition trusts no caller's widening, and
/// widens every narrow value it returns.
pub(super) fn seal_c_scalar_widening(module: &Module<'_>) -> CodegenResult<()> {
    for function in module.get_functions() {
        // Intrinsics are LLVM's own contract, and some take tokens, which have
        // no basic type to inspect.
        if function.get_intrinsic_id() != 0 {
            continue;
        }
        let name = function.get_name().to_string_lossy();
        let ty = function.get_type();
        let params = ty.get_param_types();
        if function.count_basic_blocks() == 0 {
            for (index, param) in params.iter().enumerate() {
                if narrow_bits(*param).is_some() && param_widening(function, index as u32).is_none()
                {
                    return Err(CodegenError::FailClosed(format!(
                        "C declaration `{name}` passes narrow parameter {index} unwidened"
                    )));
                }
            }
            continue;
        }
        for index in 0..params.len() {
            if param_widening(function, index as u32).is_some() {
                return Err(CodegenError::FailClosed(format!(
                    "definition `{name}` assumes its caller widened parameter {index}"
                )));
            }
        }
        if ty.get_return_type().and_then(narrow_bits).is_some()
            && return_widening(function).is_none()
        {
            return Err(CodegenError::FailClosed(format!(
                "definition `{name}` returns a narrow integer unwidened"
            )));
        }
        for block in function.get_basic_block_iter() {
            for instruction in block.get_instructions() {
                if instruction.get_opcode() != InstructionOpcode::Call {
                    continue;
                }
                let Ok(call) = CallSiteValue::try_from(instruction) else {
                    continue;
                };
                let Some(callee) = call.get_called_fn_value() else {
                    continue;
                };
                for index in 0..callee.count_params() {
                    if let Some(kind) = param_widening(callee, index) {
                        call.add_attribute(AttributeLoc::Param(index), kind.attribute(callee));
                    }
                }
                if let Some(kind) = return_widening(callee) {
                    call.add_attribute(AttributeLoc::Return, kind.attribute(callee));
                }
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use inkwell::values::{AnyValue, BasicValue};

    fn error(result: CodegenResult<impl Sized>) -> String {
        match result {
            Err(CodegenError::FailClosed(message)) => message,
            Err(other) => panic!("expected a fail-closed refusal, got {other:?}"),
            Ok(_) => panic!("expected a fail-closed refusal"),
        }
    }

    #[test]
    fn declarations_widen_by_c_type() {
        let ctx = Context::create();
        let module = ctx.create_module("widen");
        let ty = ctx.void_type().fn_type(
            &[
                ctx.bool_type().into(),
                ctx.i8_type().into(),
                ctx.i16_type().into(),
                ctx.i32_type().into(),
            ],
            false,
        );
        let function = get_or_declare_external_widened(
            &module,
            "c_narrow",
            ty,
            &[(1, Widen::Sign), (2, Widen::Zero)],
        )
        .expect("declare narrow C function");
        assert_eq!(
            (0..4)
                .map(|index| param_widening(function, index))
                .collect::<Vec<_>>(),
            [
                Some(Widen::Zero),
                Some(Widen::Sign),
                Some(Widen::Zero),
                None
            ]
        );
        let truth =
            get_or_declare_external(&module, "c_truth", ctx.bool_type().fn_type(&[], false))
                .expect("declare C bool result");
        assert_eq!(return_widening(truth), Some(Widen::Zero));
        let byte = get_or_declare_external(&module, "c_byte", ctx.i8_type().fn_type(&[], false))
            .expect("declare C byte result");
        assert_eq!(
            return_widening(byte),
            None,
            "a consumed narrow return is never trusted"
        );
        seal_c_scalar_widening(&module).expect("widened declarations seal");
    }

    #[test]
    fn a_narrow_parameter_without_its_c_type_is_refused() {
        let ctx = Context::create();
        let module = ctx.create_module("widen");
        let ty = ctx.void_type().fn_type(&[ctx.i8_type().into()], false);
        assert!(error(get_or_declare_external(&module, "c_byte_arg", ty))
            .contains("without a widening"));
        get_or_declare_external_widened(&module, "c_byte_arg", ty, &[(0, Widen::Zero)])
            .expect("declare with its C type");
        assert!(error(get_or_declare_external_widened(
            &module,
            "c_byte_arg",
            ty,
            &[(0, Widen::Sign)]
        ))
        .contains("disagrees"));
    }

    #[test]
    fn the_seal_refuses_an_unwidened_import() {
        let ctx = Context::create();
        let module = ctx.create_module("widen");
        module.add_function(
            "c_raw",
            ctx.void_type().fn_type(&[ctx.i8_type().into()], false),
            Some(Linkage::External),
        );
        assert!(error(seal_c_scalar_widening(&module)).contains("unwidened"));
    }

    #[test]
    fn the_seal_holds_definitions_to_the_callee_side() {
        let ctx = Context::create();
        let returns = ctx.create_module("returns");
        let narrow = returns.add_function("returns_byte", ctx.i8_type().fn_type(&[], false), None);
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(narrow, "entry"));
        builder
            .build_return(Some(&ctx.i8_type().const_zero()))
            .expect("return");
        assert!(error(seal_c_scalar_widening(&returns)).contains("returns a narrow integer"));

        let trusts = ctx.create_module("trusts");
        let ty = ctx.void_type().fn_type(&[ctx.i8_type().into()], false);
        let function = trusts.add_function("trusts_byte", ty, None);
        function.add_attribute(AttributeLoc::Param(0), Widen::Zero.attribute(function));
        builder.position_at_end(ctx.append_basic_block(function, "entry"));
        builder.build_return(None).expect("return");
        assert!(error(seal_c_scalar_widening(&trusts)).contains("assumes its caller widened"));
    }

    #[test]
    fn the_seal_mirrors_widening_onto_calls_and_skips_intrinsics() {
        let ctx = Context::create();
        let module = ctx.create_module("calls");
        let callee = get_or_declare_external(
            &module,
            "c_flag",
            ctx.void_type().fn_type(&[ctx.bool_type().into()], false),
        )
        .expect("declare");
        let memset = Intrinsic::find("llvm.memset")
            .and_then(|intrinsic| {
                intrinsic.get_declaration(
                    &module,
                    &[
                        ctx.ptr_type(AddressSpace::default()).into(),
                        ctx.i64_type().into(),
                    ],
                )
            })
            .expect("memset intrinsic");
        let caller = module.add_function("caller", ctx.void_type().fn_type(&[], false), None);
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(caller, "entry"));
        assert!(error(emit_call(
            &builder,
            callee,
            &[ctx.i64_type().const_int(1, false).into()],
            ""
        ))
        .contains("not a stored Hew bool"));
        let call = emit_call(
            &builder,
            callee,
            &[ctx.i8_type().const_int(1, false).into()],
            "",
        )
        .expect("stored bool call");
        let slot = builder.build_alloca(ctx.i64_type(), "slot").expect("slot");
        builder
            .build_call(
                memset,
                &[
                    slot.into(),
                    ctx.i8_type().const_zero().into(),
                    ctx.i64_type().const_int(8, false).into(),
                    ctx.bool_type().const_zero().into(),
                ],
                "",
            )
            .expect("memset");
        builder.build_return(None).expect("return");
        seal_c_scalar_widening(&module).expect("seal");
        module
            .verify()
            .expect("the bool argument has its declared ABI width");
        assert!(call
            .get_enum_attribute(AttributeLoc::Param(0), Widen::Zero.kind_id())
            .is_some());
    }

    /// The read-only row prints as the effect it names, so the hand-built
    /// `MemoryEffects` encoding cannot drift from LLVM's location layout.
    #[test]
    fn a_read_only_runtime_body_declares_argument_and_reachable_reads() {
        let ctx = Context::create();
        let module = ctx.create_module("reads");
        let ptr = ctx.ptr_type(AddressSpace::default());
        let code = get_or_declare_external(
            &module,
            "hew_fault_code",
            ctx.i32_type().fn_type(&[ptr.into()], false),
        )
        .expect("declare fault code");
        let printed = code.print_to_string().to_string();
        assert!(
            printed.contains(
                "nofree nosync nounwind willreturn \
                 memory(read, inaccessiblemem: none, errnomem: none, target_mem: none)"
            ) && printed.contains("(ptr readonly)"),
            "{printed}"
        );
    }

    /// Lent storage is marked at the call that borrows it; the declaration
    /// and the owned arguments promise nothing about capture.
    #[test]
    fn lent_storage_is_marked_only_at_its_call() {
        let ctx = Context::create();
        let module = ctx.create_module("lend");
        let ptr = ctx.ptr_type(AddressSpace::default());
        let callee = get_or_declare_external(
            &module,
            "c_fill",
            ctx.void_type().fn_type(&[ptr.into(), ptr.into()], false),
        )
        .expect("declare");
        let caller = module.add_function(
            "caller",
            ctx.void_type().fn_type(&[ptr.into()], false),
            None,
        );
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(caller, "entry"));
        let slot = builder.build_alloca(ctx.i64_type(), "slot").expect("slot");
        let mut owned = CallArgs::new();
        owned.push(caller.get_nth_param(0).expect("owned").into_pointer_value());
        let mut arguments = CallArgs::new();
        arguments.append(&owned);
        arguments.lend(slot);
        let call = arguments.emit(&builder, callee, "").expect("call");
        builder.build_return(None).expect("return");
        module.verify().expect("valid call");
        let captures = Attribute::get_named_enum_kind_id("captures");
        assert!(call
            .get_enum_attribute(AttributeLoc::Param(0), captures)
            .is_none());
        assert!(call
            .get_enum_attribute(AttributeLoc::Param(1), captures)
            .is_some_and(|attribute| attribute.get_enum_value() == 0));
        assert!((0..2).all(|index| callee
            .get_enum_attribute(AttributeLoc::Param(index), captures)
            .is_none()));
    }

    /// Run the production O2 pipeline over `module`.
    fn optimize(module: &Module<'_>) {
        let machine = crate::llvm::target_machine_for_triple_with_opt_level(
            &crate::llvm::native_emission_triple(),
            crate::llvm::OptLevel::O2,
        )
        .expect("host target machine");
        crate::llvm::run_module_pipeline(module, &machine, crate::llvm::OptLevel::O2)
            .expect("O2 pipeline");
    }

    /// Whether `block` can reach itself through its terminators' successors.
    fn on_cycle(block: BasicBlock<'_>) -> bool {
        fn successors(block: BasicBlock<'_>) -> Vec<BasicBlock<'_>> {
            block.get_terminator().map_or_else(Vec::new, |terminator| {
                (0..terminator.get_num_operands())
                    .filter_map(|index| terminator.get_operand(index)?.block())
                    .collect()
            })
        }
        let mut seen = Vec::new();
        let mut pending = successors(block);
        while let Some(next) = pending.pop() {
            if next == block {
                return true;
            }
            if !seen.contains(&next) {
                seen.push(next);
                pending.extend(successors(next));
            }
        }
        false
    }

    /// A cancellation poll reads state another thread writes, so O2 must keep
    /// it inside the loop that waits for it.
    #[test]
    fn o2_keeps_a_cancellation_poll_inside_its_loop() {
        let ctx = Context::create();
        let module = ctx.create_module("poll");
        let ptr = ctx.ptr_type(AddressSpace::default());
        let poll = get_or_declare_external(
            &module,
            "hew_coro_state_is_cancelled",
            ctx.i32_type().fn_type(&[ptr.into()], false),
        )
        .expect("declare cancellation poll");
        let spin = module.add_function("spin", ctx.void_type().fn_type(&[ptr.into()], false), None);
        let builder = ctx.create_builder();
        let entry = ctx.append_basic_block(spin, "entry");
        let wait = ctx.append_basic_block(spin, "wait");
        let done = ctx.append_basic_block(spin, "done");
        builder.position_at_end(entry);
        builder.build_unconditional_branch(wait).expect("enter");
        builder.position_at_end(wait);
        let state = spin.get_nth_param(0).expect("state");
        let cancelled = emit_call(&builder, poll, &[state.into()], "cancelled")
            .expect("poll")
            .try_as_basic_value()
            .basic()
            .expect("poll result")
            .into_int_value();
        let stop = builder
            .build_int_compare(
                IntPredicate::NE,
                cancelled,
                ctx.i32_type().const_zero(),
                "stop",
            )
            .expect("compare");
        builder
            .build_conditional_branch(stop, done, wait)
            .expect("loop");
        builder.position_at_end(done);
        builder.build_return(None).expect("return");
        optimize(&module);
        let polls: Vec<_> = spin
            .get_basic_block_iter()
            .flat_map(|block| block.get_instructions())
            .filter_map(|instruction| CallSiteValue::try_from(instruction).ok())
            .filter(|call| call.get_called_fn_value() == Some(poll))
            .collect();
        assert!(
            !polls.is_empty()
                && polls.iter().all(|call| call
                    .try_as_basic_value()
                    .basic()
                    .and_then(|value| value.as_instruction_value())
                    .and_then(|instruction| instruction.get_parent())
                    .is_some_and(on_cycle)),
            "O2 hoisted the cancellation poll out of its loop:\n{}",
            module.print_to_string().to_string()
        );
    }

    /// `hew_stack_check` stores the thread's limit into its slot, so O2 must
    /// reload the slot after the call.
    #[test]
    fn o2_reloads_the_stack_limit_slot_after_a_check() {
        let ctx = Context::create();
        let module = ctx.create_module("stack");
        let ptr = ctx.ptr_type(AddressSpace::default());
        let word = ctx.i64_type();
        let check = get_or_declare_external(
            &module,
            "hew_stack_check",
            ctx.i32_type().fn_type(&[ptr.into(), word.into()], false),
        )
        .expect("declare stack check");
        let probe = module.add_function("probe", word.fn_type(&[word.into()], false), None);
        let builder = ctx.create_builder();
        builder.position_at_end(ctx.append_basic_block(probe, "entry"));
        let slot = builder.build_alloca(word, "slot").expect("slot");
        builder
            .build_store(slot, word.const_int(7, false))
            .expect("seed slot");
        let sp = probe.get_nth_param(0).expect("sp");
        emit_call(&builder, check, &[slot.into(), sp.into()], "overflow").expect("check");
        let limit = builder.build_load(word, slot, "limit").expect("reload");
        builder.build_return(Some(&limit)).expect("return");
        optimize(&module);
        let folded = probe
            .get_basic_block_iter()
            .filter_map(BasicBlock::get_terminator)
            .filter(|terminator| terminator.get_opcode() == InstructionOpcode::Return)
            .filter_map(|terminator| terminator.get_operand(0)?.value())
            .any(|value| {
                value
                    .into_int_value()
                    .get_zero_extended_constant()
                    .is_some()
            });
        assert!(
            !folded,
            "O2 dropped the slot write made by hew_stack_check:\n{}",
            module.print_to_string().to_string()
        );
    }
}
