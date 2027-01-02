//! Shared LLVM and browser lowering for verified physical MIR.
//!
//! This path consumes no raw, checked, or elaborated MIR. All ownership,
//! storage, layout, and private ABI choices are already explicit in the
//! verified physical module.

#[path = "../physical_actor.rs"]
mod actor;
#[path = "../physical_actor_codec.rs"]
mod actor_codec;

#[path = "../physical_supervisor.rs"]
mod supervisor;

#[path = "../physical_callable.rs"]
mod callable;

#[path = "../physical_wire.rs"]
mod wire;

#[path = "../physical_collection_callbacks.rs"]
mod collection_callbacks;
#[path = "../physical_encoding.rs"]
mod encoding;
#[path = "../physical_key.rs"]
mod key;
#[path = "../physical_partial.rs"]
mod partial;
#[path = "../physical_tcp.rs"]
mod tcp;

#[path = "../physical_build_info.rs"]
#[cfg(feature = "llvm")]
mod build_info;
#[path = "../physical_coro.rs"]
mod coro;
#[path = "../physical_debug.rs"]
#[cfg(feature = "llvm")]
mod debug;
#[path = "../physical_generators.rs"]
mod generators;
#[path = "../physical_io.rs"]
mod io;
#[path = "../physical_names.rs"]
mod names;
#[path = "../physical_offload.rs"]
mod offload;
#[path = "../physical_select.rs"]
mod select;
#[path = "../physical_semaphore.rs"]
mod semaphore;
#[path = "../physical_stream.rs"]
mod stream;
#[path = "../physical_suspend.rs"]
mod suspend;

#[path = "../physical_session.rs"]
mod session;
#[path = "../physical_tasks.rs"]
mod tasks;

#[path = "../physical_dyn.rs"]
mod dyn_object;
#[path = "../physical_host.rs"]
#[cfg(feature = "llvm")]
mod host;
#[path = "../physical_release.rs"]
mod release;
#[path = "../physical_shared.rs"]
mod shared;
#[path = "../physical_structural.rs"]
mod structural;

mod c_abi;
mod c_export;
mod collections;
mod control;
#[cfg(feature = "llvm")]
mod finish;
mod function;
mod helpers;
mod loop_chunks;
mod managed;
mod materialize;
mod module_emitter;
#[cfg(feature = "llvm")]
mod native;
#[cfg(feature = "llvm")]
mod objects;
#[cfg(feature = "llvm")]
mod reload;
mod runtime_abi;
mod runtime_calls;
mod source_tables;
#[cfg(feature = "llvm")]
mod symtab;
mod text;
mod timestamp;
#[cfg(feature = "llvm")]
mod transports;
#[cfg(feature = "llvm")]
mod units;
mod value_emitter;
#[cfg(feature = "llvm")]
mod verify;
#[cfg(feature = "llvm")]
pub use native::*;
#[cfg(not(feature = "llvm"))]
mod browser;
#[cfg(not(feature = "llvm"))]
pub use browser::*;

use c_abi::{get_or_declare_external, get_or_declare_external_widened, CallArgs, Widen};
use coro::TurnWait;
use helpers::*;
use module_emitter::*;
use runtime_abi::RecordLlvm;
use value_emitter::*;
#[cfg(feature = "llvm")]
use verify::keep_frames_walkable;
#[cfg(feature = "llvm")]
pub(crate) use verify::verify_bounded;

use collection_callbacks::CollectionProbe;

use crate::llvm::{entry_body_symbol_for_triple, CodegenError, CodegenResult, LlvmResultExt};
#[cfg(test)]
use hew_mir::physical::{
    realize_target_for_inventory, realize_target_for_triple, realize_target_for_types,
    PhysicalTypeInventory,
};
use hew_mir::physical::{
    BlockId, CallableId, OwnKind, PhysicalAggregateGlue, PhysicalAggregateId, PhysicalCleanup,
    PhysicalMapId, PhysicalMapOp, PhysicalSetId, PhysicalSetOp, PhysicalValueRecipe,
    PhysicalVariantArm, PhysicalVariantGlue, PhysicalVariantId, PhysicalVariantLayout,
    PhysicalVectorGlue, PhysicalVectorId, PhysicalVectorOp, TargetScalarLayout, TargetScalars,
    TrapKind,
};
use hew_mir::{
    ArgumentTransfer, CloneAction, DestroyAction, ParamCarrier, PhysicalArguments, PhysicalBlock,
    PhysicalCallable, PhysicalCheckedFailure, PhysicalConst, PhysicalEdge, PhysicalFunction,
    PhysicalLayout, PhysicalModule, PhysicalOp, PhysicalRepr, PhysicalRuntimeAction,
    PhysicalRuntimeCarrier, PhysicalStorage, PhysicalTarget, PhysicalTerminator, ReturnTransfer,
    StorageId, VerifiedPhysicalModule,
};
use hew_parser::ast::{BinaryOp, UnaryOp};
use hew_runtime::internal::types::{
    HEW_TRAP_ACTOR_SEND_FAILED, HEW_TRAP_ACTOR_WAIT_CYCLE, HEW_TRAP_DIVIDE_BY_ZERO,
    HEW_TRAP_INDEX_OUT_OF_BOUNDS, HEW_TRAP_INTEGER_OVERFLOW, HEW_TRAP_SHIFT_OUT_OF_RANGE,
    HEW_TRAP_SIGNED_MIN_DIV_NEG_ONE, HEW_TRAP_STACK_OVERFLOW, HEW_TRAP_USER_PANIC,
};
use hew_runtime::turn_wait::HewTurnWait;
use hew_runtime::vec::HewTypeOwnershipKind;
use hew_types::runtime_call::{
    FloatMethodOp, IntArithKind, IntBitOp, IntMethodWidth, MathIntrinsic,
};
use rustc_hash::FxHashSet as HashSet;
use std::collections::{BTreeMap, BTreeSet};
use std::num::NonZeroU32;

use hew_types::{
    EntryExitAction, EntryIntegerType, ResolvedTy, RuntimeCallFamily, ValueCapability,
};
use inkwell::basic_block::BasicBlock;
use inkwell::builder::Builder;
use inkwell::context::Context;
use inkwell::intrinsics::Intrinsic;
use inkwell::module::{Linkage, Module};
use inkwell::targets::{TargetData, TargetMachine};
use inkwell::types::{BasicMetadataTypeEnum, BasicType, BasicTypeEnum, FunctionType};
use inkwell::values::{
    BasicMetadataValueEnum, BasicValueEnum, FunctionValue, IntValue, PointerValue, StructValue,
};
use inkwell::{AddressSpace, FloatPredicate, IntPredicate};

#[cfg(feature = "llvm")]
use crate::llvm::{native_emission_triple, EmitArtefacts, OptLevel};

fn target_scalars_from_data(
    ctx: &Context,
    data: &TargetData,
    triple: &str,
) -> CodegenResult<TargetScalars> {
    let data_layout = data
        .get_data_layout()
        .as_str()
        .to_string_lossy()
        .into_owned();
    let ptr_ty = ctx.ptr_type(AddressSpace::default());
    let pointer = TargetScalarLayout {
        size: data.get_abi_size(&ptr_ty),
        align: data.get_abi_alignment(&ptr_ty),
    };
    let int_scalar = |bits: u32| -> CodegenResult<TargetScalarLayout> {
        let width = NonZeroU32::new(bits)
            .ok_or_else(|| CodegenError::FailClosed("zero-width physical integer".into()))?;
        let ty = ctx
            .custom_width_int_type(width)
            .map_err(|error| CodegenError::FailClosed(error.into()))?;
        Ok(TargetScalarLayout {
            size: data.get_abi_size(&ty),
            align: data.get_abi_alignment(&ty),
        })
    };
    let pointer_width = match pointer.size {
        4 => hew_types::PointerWidth::Bits32,
        8 => hew_types::PointerWidth::Bits64,
        other => {
            return Err(CodegenError::FailClosed(format!(
                "unsupported target pointer byte size {other}"
            )));
        }
    };
    let f32_ty = ctx.f32_type();
    let f64_ty = ctx.f64_type();
    let scalars = TargetScalars {
        triple: triple.to_owned(),
        data_layout,
        pointer_width,
        pointer,
        i8: int_scalar(8)?,
        i16: int_scalar(16)?,
        i32: int_scalar(32)?,
        i64: int_scalar(64)?,
        i128: Some(int_scalar(128)?),
        f32: TargetScalarLayout {
            size: data.get_abi_size(&f32_ty),
            align: data.get_abi_alignment(&f32_ty),
        },
        f64: TargetScalarLayout {
            size: data.get_abi_size(&f64_ty),
            align: data.get_abi_alignment(&f64_ty),
        },
    };
    scalars
        .validate()
        .map_err(|error| CodegenError::FailClosed(error.to_string()))?;
    Ok(scalars)
}

#[cfg(test)]
pub fn physical_target_for_triple(triple: &str) -> Result<PhysicalTarget, CodegenError> {
    let scalars = target_scalars_for_triple(triple)?;
    realize_target_for_triple(&scalars).map_err(|error| CodegenError::FailClosed(error.to_string()))
}

#[cfg(test)]
pub fn physical_target_for_types<'a>(
    triple: &str,
    types: impl IntoIterator<Item = &'a ResolvedTy>,
) -> Result<PhysicalTarget, CodegenError> {
    let scalars = target_scalars_for_triple(triple)?;
    realize_target_for_types(&scalars, types)
        .map_err(|error| CodegenError::FailClosed(error.to_string()))
}

#[cfg(test)]
pub fn physical_target_for_inventory(
    triple: &str,
    inventory: &PhysicalTypeInventory,
) -> Result<PhysicalTarget, CodegenError> {
    let scalars = target_scalars_for_triple(triple)?;
    realize_target_for_inventory(&scalars, inventory)
        .map_err(|error| CodegenError::FailClosed(error.to_string()))
}

fn measure_layout(target: &TargetData, ty: BasicTypeEnum<'_>) -> (u64, u32) {
    match ty {
        BasicTypeEnum::ArrayType(ty) => (target.get_abi_size(&ty), target.get_abi_alignment(&ty)),
        BasicTypeEnum::FloatType(ty) => (target.get_abi_size(&ty), target.get_abi_alignment(&ty)),
        BasicTypeEnum::IntType(ty) => (target.get_abi_size(&ty), target.get_abi_alignment(&ty)),
        BasicTypeEnum::PointerType(ty) => (target.get_abi_size(&ty), target.get_abi_alignment(&ty)),
        BasicTypeEnum::StructType(ty) => (target.get_abi_size(&ty), target.get_abi_alignment(&ty)),
        BasicTypeEnum::VectorType(ty) => (target.get_abi_size(&ty), target.get_abi_alignment(&ty)),
        BasicTypeEnum::ScalableVectorType(ty) => {
            (target.get_abi_size(&ty), target.get_abi_alignment(&ty))
        }
    }
}

fn llvm_type<'ctx>(ctx: &'ctx Context, repr: &PhysicalRepr) -> CodegenResult<BasicTypeEnum<'ctx>> {
    Ok(match repr {
        PhysicalRepr::Unit => ctx.struct_type(&[], false).into(),
        PhysicalRepr::Integer { bits } => {
            let width = NonZeroU32::new(u32::from(*bits))
                .ok_or_else(|| CodegenError::FailClosed("zero-width physical integer".into()))?;
            ctx.custom_width_int_type(width)
                .map_err(|error| CodegenError::FailClosed(error.into()))?
                .into()
        }
        PhysicalRepr::Float { bits: 32 } => ctx.f32_type().into(),
        PhysicalRepr::Float { bits: 64 } => ctx.f64_type().into(),
        PhysicalRepr::Float { bits } => {
            return Err(CodegenError::FailClosed(format!(
                "unsupported physical float width {bits}"
            )));
        }
        PhysicalRepr::Pointer => ctx.ptr_type(AddressSpace::default()).into(),
        PhysicalRepr::Array { element, len } => {
            llvm_type(ctx, &element.repr)?.array_type(*len).into()
        }
        PhysicalRepr::Vector { element, len } => match llvm_type(ctx, &element.repr)? {
            BasicTypeEnum::IntType(ty) => ty.vec_type(*len).into(),
            BasicTypeEnum::FloatType(ty) => ty.vec_type(*len).into(),
            _ => {
                return Err(CodegenError::FailClosed(
                    "C register vector requires scalar elements".into(),
                ))
            }
        },
        PhysicalRepr::Struct(fields) => {
            let fields = fields
                .iter()
                .map(|field| llvm_type(ctx, &field.repr))
                .collect::<Result<Vec<_>, _>>()?;
            ctx.struct_type(&fields, false).into()
        }
    })
}

struct ModuleEmitter<'ctx, 'm> {
    ctx: &'ctx Context,
    module: &'m PhysicalModule,
    target_data: &'m TargetData,
    llvm: Module<'ctx>,
    functions: BTreeMap<CallableId, FunctionValue<'ctx>>,
    ramps: BTreeMap<CallableId, FunctionValue<'ctx>>,
    value_callbacks: key::CallbackTable<'ctx>,
    #[cfg(feature = "llvm")]
    debug: Option<debug::DebugEmitter<'ctx>>,
    /// Whether patches replace the program's code while it runs.
    replaceable: bool,
    /// [`value_emitter::has_authored_clone`] of `module`.
    authored_clone: bool,
}

struct FunctionEmitter<'a, 'ctx> {
    module: &'a PhysicalModule,
    target_data: &'a TargetData,
    function: &'a PhysicalFunction,
    ctx: &'ctx Context,
    llvm: &'a Module<'ctx>,
    builder: Builder<'ctx>,
    value: FunctionValue<'ctx>,
    blocks: BTreeMap<BlockId, BasicBlock<'ctx>>,
    slots: Vec<PointerValue<'ctx>>,
    place_flags: BTreeMap<StorageId, PointerValue<'ctx>>,
    result_out: Option<PointerValue<'ctx>>,
    fault_out: PointerValue<'ctx>,
    active_fault: PointerValue<'ctx>,
    active_status: PointerValue<'ctx>,
    fault_site: std::cell::Cell<Option<u32>>,
    body_sites: std::cell::OnceCell<control::BodySites<'ctx>>,
    fault_parks: BTreeMap<hew_mir::physical::FaultParkId, (PointerValue<'ctx>, PointerValue<'ctx>)>,
    functions: &'a BTreeMap<CallableId, FunctionValue<'ctx>>,
    value_callbacks: &'a key::CallbackTable<'ctx>,
    ramps: &'a BTreeMap<CallableId, FunctionValue<'ctx>>,
    frame: Option<coro::Frame<'ctx>>,
    /// In an ordinary function, the state of the wait being emitted: the
    /// invocation its operation polls and observes cancellation with, as a
    /// resumable body's frame state is.
    stack_wait: std::cell::Cell<Option<PointerValue<'ctx>>>,
    /// The one actor call slot an ordinary function's asks share; one ask
    /// waits at a time.
    stack_call_slot: std::cell::Cell<Option<PointerValue<'ctx>>>,
    /// The one probe record this body's map and set operations share.
    probe_slot: std::cell::Cell<Option<PointerValue<'ctx>>>,
    /// In an ordinary function, each task scope's published state and the
    /// invocation it replaced, kept while the scope is open.
    stack_scopes: std::cell::RefCell<
        BTreeMap<hew_mir::physical::TaskScopeId, (PointerValue<'ctx>, PointerValue<'ctx>)>,
    >,
    /// The one fault drain each task scope's fault exits share.
    fault_drains:
        std::cell::RefCell<BTreeMap<hew_mir::physical::TaskScopeId, tasks::FaultDrain<'ctx>>>,
    /// A loop chunk runs outside its coroutine frame but charges managed
    /// storage to the same invocation, which the caller passes in.
    chunk_invocation: Option<PointerValue<'ctx>>,
    /// [`release::last_releases`] of this body.
    last_releases: BTreeMap<BlockId, usize>,
    /// Whether the operation being emitted is one of them.
    releasing_last: std::cell::Cell<bool>,
    /// [`value_emitter::has_authored_clone`] of `module`.
    authored_clone: bool,
    /// [`hew_mir::physical::direct_refills`] of `function`.
    direct_refills: BTreeSet<BlockId>,
    task_scopes: BTreeMap<hew_mir::physical::TaskScopeId, PointerValue<'ctx>>,
    #[cfg(feature = "llvm")]
    debug: Option<(
        &'a debug::DebugEmitter<'ctx>,
        debug::FunctionDebug<'ctx>,
        &'a hew_mir::physical::PhysicalDebugFunction,
    )>,
}

/// Execute verified type recipes in either a language body or a container
/// element callback. Storage ownership and ABI transfers remain physical MIR facts.
struct ValueEmitter<'a, 'ctx> {
    module: &'a PhysicalModule,
    target_data: &'a TargetData,
    ctx: &'ctx Context,
    llvm: &'a Module<'ctx>,
    builder: &'a Builder<'ctx>,
    value: FunctionValue<'ctx>,
    /// The enclosing frame's fault record: its optional owner and the status
    /// that owner was raised with. A release emitted into a frame reports a
    /// failing `close` here and keeps releasing. Release glue has no
    /// frame, so it carries `None` and raises through the trap path instead.
    fault_sink: Option<(PointerValue<'ctx>, PointerValue<'ctx>)>,
    /// The queue that takes the indirect enum nodes copy and visit glue meets.
    /// Without one, a copied node copies everything below it before returning.
    node_walk: Option<PointerValue<'ctx>>,
}

#[cfg(test)]
pub(super) fn host_target_data() -> TargetData {
    let triple = crate::llvm::native_emission_triple();
    let physical = physical_target_for_triple(&triple).unwrap();
    TargetData::create(&physical.data_layout)
}

/// Where a codegen mirror of a runtime `#[repr(C)]` struct disagrees with the
/// struct itself on the host target: each field's `(offset, size)` in
/// declaration order, then the whole struct's size and alignment.
#[cfg(test)]
pub(super) fn c_mirror_mismatch(
    mirror: inkwell::types::StructType<'_>,
    fields: &[(usize, usize)],
    size: usize,
    align: usize,
) -> Option<String> {
    let target = host_target_data();
    if mirror.count_fields() as usize != fields.len() {
        return Some(format!(
            "{} mirror fields for {} runtime fields",
            mirror.count_fields(),
            fields.len()
        ));
    }
    for (index, (offset, field_size)) in fields.iter().enumerate() {
        let index = u32::try_from(index).unwrap();
        let actual = (
            target.offset_of_element(&mirror, index),
            mirror
                .get_field_type_at_index(index)
                .map(|field| target.get_abi_size(&field)),
        );
        if actual != (Some(*offset as u64), Some(*field_size as u64)) {
            return Some(format!(
                "field {index}: mirror (offset, size) {actual:?}, runtime ({offset}, {field_size})"
            ));
        }
    }
    let (actual_size, actual_align) = (
        target.get_abi_size(&mirror),
        target.get_abi_alignment(&mirror),
    );
    if actual_size != size as u64 || actual_align as usize != align {
        return Some(format!(
            "mirror size/align {actual_size}/{actual_align}, runtime {size}/{align}"
        ));
    }
    None
}

/// The size of the field `project` names, for [`c_mirror_mismatch`].
#[cfg(test)]
pub(super) const fn field_size<T, F>(_project: fn(&T) -> &F) -> usize {
    std::mem::size_of::<F>()
}

#[cfg(test)]
mod abi_tests {
    use super::*;
    use hew_runtime::node_identity::{HewLocation, HewNodeId};
    use hew_runtime::trait_object::{HewTraitObject, HewVtable};
    use std::ffi::c_void;
    use std::mem::{align_of, offset_of, size_of};

    fn builtin_struct_mirror<'ctx>(
        ctx: &'ctx Context,
        scalars: &TargetScalars,
        ty: &ResolvedTy,
    ) -> inkwell::types::StructType<'ctx> {
        let layout = hew_mir::physical::primitive_layout(scalars, ty).unwrap();
        llvm_type(ctx, &layout.repr).unwrap().into_struct_type()
    }

    #[test]
    fn node_id_matches_the_runtime_c_abi() {
        let ctx = Context::create();
        let scalars = target_scalars_for_triple(&native_emission_triple()).unwrap();
        let mirror = builtin_struct_mirror(
            &ctx,
            &scalars,
            &ResolvedTy::Named {
                head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::NodeId),
                args: Vec::new(),
                is_opaque: false,
            },
        );
        let fields = [
            (
                offset_of!(HewNodeId, hi),
                field_size(|id: &HewNodeId| &id.hi),
            ),
            (
                offset_of!(HewNodeId, lo),
                field_size(|id: &HewNodeId| &id.lo),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewNodeId>(),
                align_of::<HewNodeId>(),
            ),
            None
        );
        let truncated = ctx.struct_type(&[ctx.i64_type().into()], false);
        assert!(c_mirror_mismatch(
            truncated,
            &fields,
            size_of::<HewNodeId>(),
            align_of::<HewNodeId>(),
        )
        .is_some());
    }

    #[test]
    fn location_matches_the_runtime_c_abi() {
        let ctx = Context::create();
        let scalars = target_scalars_for_triple(&native_emission_triple()).unwrap();
        let mirror = builtin_struct_mirror(
            &ctx,
            &scalars,
            &ResolvedTy::Named {
                head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Location),
                args: Vec::new(),
                is_opaque: false,
            },
        );
        let fields = [
            (
                offset_of!(HewLocation, node),
                field_size(|location: &HewLocation| &location.node),
            ),
            (
                offset_of!(HewLocation, target_id),
                field_size(|location: &HewLocation| &location.target_id),
            ),
            (
                offset_of!(HewLocation, incarnation),
                field_size(|location: &HewLocation| &location.incarnation),
            ),
            (
                offset_of!(HewLocation, target_kind),
                field_size(|location: &HewLocation| &location.target_kind),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewLocation>(),
                align_of::<HewLocation>(),
            ),
            None
        );
        let mut reordered = mirror.get_field_types();
        reordered.swap(1, 2);
        assert!(c_mirror_mismatch(
            ctx.struct_type(&reordered, false),
            &fields,
            size_of::<HewLocation>(),
            align_of::<HewLocation>(),
        )
        .is_some());
    }

    #[test]
    fn trait_object_matches_the_runtime_c_abi() {
        let ctx = Context::create();
        let scalars = target_scalars_for_triple(&native_emission_triple()).unwrap();
        let mirror = builtin_struct_mirror(
            &ctx,
            &scalars,
            &ResolvedTy::TraitObject { traits: Vec::new() },
        );
        let fields = [
            (
                offset_of!(HewTraitObject, data),
                field_size(|object: &HewTraitObject| &object.data),
            ),
            (
                offset_of!(HewTraitObject, vtable),
                field_size(|object: &HewTraitObject| &object.vtable),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                mirror,
                &fields,
                size_of::<HewTraitObject>(),
                align_of::<HewTraitObject>(),
            ),
            None
        );
        let wrong = ctx.struct_type(&[ctx.i32_type().into(), ctx.i32_type().into()], false);
        assert!(c_mirror_mismatch(
            wrong,
            &fields,
            size_of::<HewTraitObject>(),
            align_of::<HewTraitObject>(),
        )
        .is_some());
    }

    #[test]
    fn vtable_prefix_matches_the_runtime_c_abi() {
        let ctx = Context::create();
        let target = host_target_data();
        let pointer = ctx.ptr_type(AddressSpace::default());
        let word = ctx.ptr_sized_int_type(&target, None);
        let prefix = runtime_abi::vtable::RECORD.llvm_type(&ctx, &target);
        let fields = [
            (
                offset_of!(HewVtable, drop_in_place),
                field_size(|table: &HewVtable| &table.drop_in_place),
            ),
            (
                offset_of!(HewVtable, size_of),
                field_size(|table: &HewVtable| &table.size_of),
            ),
            (
                offset_of!(HewVtable, align_of),
                field_size(|table: &HewVtable| &table.align_of),
            ),
            (
                offset_of!(HewVtable, value_layout),
                field_size(|table: &HewVtable| &table.value_layout),
            ),
        ];
        assert_eq!(
            c_mirror_mismatch(
                prefix,
                &fields,
                size_of::<HewVtable>(),
                align_of::<HewVtable>(),
            ),
            None
        );
        let word_bytes = size_of::<*const c_void>();
        for (slot, (offset, field_bytes)) in fields.iter().enumerate() {
            assert_eq!(*offset, slot * word_bytes);
            assert_eq!(*field_bytes, word_bytes);
        }
        let truncated = ctx.struct_type(&[pointer.into(), word.into(), word.into()], false);
        assert!(c_mirror_mismatch(
            truncated,
            &fields,
            size_of::<HewVtable>(),
            align_of::<HewVtable>(),
        )
        .is_some());
    }
}

#[cfg(test)]
#[path = "../physical_debug_tests.rs"]
mod debug_tests;

#[cfg(test)]
#[path = "../physical_test_runtime.rs"]
mod test_runtime;

#[cfg(test)]
#[path = "../physical_resource_tests.rs"]
mod resource_tests;

#[cfg(all(test, target_os = "linux"))]
#[path = "../physical_session_tests.rs"]
mod session_tests;

#[cfg(test)]
mod tests;
