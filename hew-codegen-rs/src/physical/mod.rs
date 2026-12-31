//! LLVM emitter for verified physical MIR.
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
mod objects;
#[cfg(feature = "llvm")]
mod reload;
mod runtime_abi;
mod runtime_calls;
mod symtab;
mod text;
mod timestamp;
#[cfg(feature = "llvm")]
mod transports;
#[cfg(feature = "llvm")]
mod units;
mod value_emitter;

use c_abi::{get_or_declare_external, get_or_declare_external_widened, CallArgs, Widen};
use coro::TurnWait;
use helpers::*;
#[cfg(feature = "llvm")]
pub(crate) use module_emitter::verify_bounded;
use module_emitter::*;
use runtime_abi::RecordLlvm;
use value_emitter::*;

#[cfg(feature = "llvm")]
pub use debug::DebugSource;
#[cfg(feature = "llvm")]
pub use host::HostExport;
#[cfg(feature = "llvm")]
pub use objects::ObjectCache;
#[cfg(feature = "llvm")]
pub use reload::{
    key_functions, metadata_schemas, reload_slots, KeyFunctions, ReloadHandler, ReloadKind,
    ReloadPlan, ReloadRedirect, ReloadSlot,
};
#[cfg(feature = "llvm")]
pub use units::NativeUnits;

use collection_callbacks::CollectionProbe;

#[cfg(not(feature = "llvm"))]
use crate::llvm::{entry_body_symbol_for_triple, CodegenError, CodegenResult, LlvmResultExt};
use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::num::NonZeroU32;
#[cfg(not(feature = "llvm"))]
type DebugSource<'a> = &'a std::convert::Infallible;
#[cfg(not(feature = "llvm"))]
type HostExport<'a> = &'a std::convert::Infallible;
#[cfg(not(feature = "llvm"))]
type ReloadPlan = std::convert::Infallible;

#[cfg(not(feature = "llvm"))]
pub fn target_scalars() -> CodegenResult<TargetScalars> {
    target_scalars_from_data(&Context::create(), &TargetData, inkwell::TRIPLE)
}

#[cfg(not(feature = "llvm"))]
pub fn emit_side_module(
    verified: &VerifiedPhysicalModule,
    runtime: &inkwell::Runtime,
) -> CodegenResult<Vec<u8>> {
    let ctx = Context::create();
    let module = build_module_with_host(
        &ctx,
        verified.module(),
        "main",
        &TargetMachine,
        None,
        None,
        None,
    )?;
    module.emit(runtime).map_err(CodegenError::FailClosed)
}
#[cfg(feature = "llvm")]
use std::path::Path;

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
#[cfg(feature = "llvm")]
use hew_types::timing::Phase;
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
use crate::llvm::{
    entry_body_symbol_for_triple, native_emission_triple, CodegenError, CodegenResult,
    EmitArtefacts, LlvmResultExt, OptLevel,
};

#[cfg(feature = "llvm")]
use crate::sanitizer::Sanitizer;

/// Native object emission options for the physical pipeline.
#[cfg(feature = "llvm")]
#[derive(Debug, Clone)]
pub struct PhysicalEmitOptions<'a> {
    pub module_name: &'a str,
    pub out_dir: &'a Path,
    pub target_triple: Option<&'a str>,
    pub opt_level: OptLevel,
    pub emit_llvm: bool,
    /// Instrument the generated code. The runtime archive it links with must
    /// be built for the same sanitizer.
    pub sanitizer: Option<Sanitizer>,
    /// Admitted source text and its display path for native debug metadata.
    /// `None` emits no debug info.
    pub debug_source: Option<DebugSource<'a>>,
    /// Link the freestanding `wasm32-unknown-unknown` object into a `.wasm`
    /// module with `wasm-ld --no-entry`. Ignored on every other triple: a WASI
    /// module is linked against the runtime archives by `hew-cli`'s linker.
    pub link_freestanding_wasm: bool,
    /// Compiler version to embed as a `HEW-BUILD-INFO` provenance string in
    /// native objects; `None` embeds nothing. Ignored on wasm32 triples.
    pub build_info: Option<&'a str>,
    /// Directory holding `hew-gdb.py`. A `-g` ELF image names it in a
    /// `.debug_gdb_scripts` entry so gdb loads the Hew extensions itself.
    /// `None` emits no entry.
    pub debug_script_dir: Option<std::path::PathBuf>,
}

/// Query LLVM `TargetData` for primitive scalar sizes and alignments only.
///
/// All Hew physical representation decisions (tag widths, payload carriers,
/// case limits, environment masks, aggregate/tuple structs) live in `hew-mir`
/// as pure functions of shapes and the returned [`TargetScalars`].
///
/// # Errors
///
/// Returns a target setup error when LLVM cannot create a machine for `triple`,
/// or a fail-closed error when LLVM reports invalid primitive scalar metrics.
#[cfg(feature = "llvm")]
pub fn target_scalars_for_triple(triple: &str) -> Result<TargetScalars, CodegenError> {
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(triple, OptLevel::O0)?;
    let data = machine.get_target_data();
    target_scalars_from_data(&Context::create(), &data, triple)
}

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

/// Choices for a program that owns its process entry.
#[cfg(feature = "llvm")]
#[derive(Clone, Copy, Debug, Default)]
pub struct ExecutableOptions<'a> {
    /// The caller links all of [`EmitArtefacts::native_objects`], so a large
    /// program may be optimized and emitted as several objects in parallel.
    pub link_units: bool,
    /// Explicit native carriers, or infer the set from verified endpoint values.
    pub node_support: Option<u8>,
    /// Emit code that a running program can replace. Such an image is always
    /// one object.
    pub reload: Option<&'a ReloadPlan>,
    /// Take the program's objects from here when they were compiled before,
    /// and keep them here otherwise. They carry no build information, which
    /// differs between compilers that emit the same code. Ignored for debug
    /// builds, sanitizers and `emit_llvm`.
    pub objects: Option<&'a ObjectCache>,
}

/// Emit one native object and, when requested, diagnostic LLVM IR from
/// verified physical MIR.
///
/// # Errors
///
/// Returns a fail-closed or LLVM error when the module target disagrees with
/// the requested machine, LLVM verification fails, or object emission fails.
#[cfg(feature = "llvm")]
pub fn emit_physical_object(
    verified: &VerifiedPhysicalModule,
    options: &PhysicalEmitOptions<'_>,
) -> Result<EmitArtefacts, CodegenError> {
    emit_executable_object(verified, options, ExecutableOptions::default())
}

/// Emit a program object with its process-wide transport policy.
///
/// # Errors
/// Returns target, policy, LLVM or output errors.
#[cfg(feature = "llvm")]
pub fn emit_executable_object(
    verified: &VerifiedPhysicalModule,
    options: &PhysicalEmitOptions<'_>,
    executable: ExecutableOptions<'_>,
) -> Result<EmitArtefacts, CodegenError> {
    if let Some(mask) = executable.node_support {
        let module = verified.module();
        if mask & !hew_cabi::node::ALL != 0 {
            return Err(CodegenError::Link("invalid transport mask".into()));
        }
        if mask != 0 && module.target.triple.starts_with("wasm32") {
            return Err(CodegenError::Link(
                "node transports require a native program".into(),
            ));
        }
        if module.entry_callable.is_none() && module.test_entries.is_empty() {
            return Err(CodegenError::Link(
                "--transports requires a process entry".into(),
            ));
        }
    }
    emit_physical_object_with_host(verified, options, None, executable)
}

/// Emit an experimental C wrapper and its verified library body.
///
/// # Errors
/// Returns target, LLVM or output errors.
#[cfg(feature = "llvm")]
pub fn emit_host_object(
    export: &HostExport<'_>,
    options: &PhysicalEmitOptions<'_>,
) -> Result<EmitArtefacts, CodegenError> {
    if export.live_code_ownership && export.verified.module().target.triple.starts_with("wasm") {
        return Err(CodegenError::FailClosed(
            "portable exports retain code through their instance, not native loader leases".into(),
        ));
    }
    emit_physical_object_with_host(
        export.verified,
        options,
        Some(export),
        ExecutableOptions::default(),
    )
}

#[cfg(feature = "llvm")]
fn emit_physical_object_with_host(
    verified: &VerifiedPhysicalModule,
    options: &PhysicalEmitOptions<'_>,
    host: Option<&HostExport<'_>>,
    executable: ExecutableOptions<'_>,
) -> Result<EmitArtefacts, CodegenError> {
    let triple = options
        .target_triple
        .map_or_else(native_emission_triple, ToOwned::to_owned);
    let module = verified.module();
    if module.target.triple != triple {
        return Err(CodegenError::FailClosed(format!(
            "physical module target `{}` cannot emit for `{triple}`",
            module.target.triple
        )));
    }
    std::fs::create_dir_all(options.out_dir)
        .map_err(|error| CodegenError::unwritable(options.out_dir, error))?;
    let ll_path = options
        .emit_llvm
        .then(|| options.out_dir.join(format!("{}.ll", options.module_name)));
    let wasm = triple.starts_with("wasm32");
    let suffix = if wasm { "wasm.o" } else { "o" };
    let object_path = options
        .out_dir
        .join(format!("{}.{suffix}", options.module_name));
    let native_units = emit_physical_to_paths(
        verified,
        options.module_name,
        &triple,
        options.opt_level,
        options.sanitizer,
        ll_path.as_deref(),
        Some(&object_path),
        host,
        options.debug_source,
        options.build_info,
        options.debug_script_dir.as_deref(),
        executable,
    )?;
    if !wasm {
        return Ok(EmitArtefacts {
            ll_path,
            native_obj_path: Some(object_path),
            native_units,
            ..EmitArtefacts::default()
        });
    }
    // The freestanding link produces a standalone module with no runtime
    // archive; a WASI module is linked by `hew-cli` against the wasm32
    // runtime and std archives instead.
    let wasm_path = if options.link_freestanding_wasm {
        let path = options
            .out_dir
            .join(format!("{}.wasm", options.module_name));
        crate::llvm::link_freestanding_wasm_module(&object_path, &path)?;
        Some(path)
    } else {
        None
    };
    Ok(EmitArtefacts {
        ll_path,
        wasm_obj_path: Some(object_path),
        wasm_path,
        ..EmitArtefacts::default()
    })
}

/// Build and LLVM-verify physical MIR without writing an object.
///
/// # Errors
///
/// Returns a target, physical-contract, or LLVM verifier error.
#[cfg(feature = "llvm")]
pub fn validate_physical_codegen(
    verified: &VerifiedPhysicalModule,
    module_name: &str,
) -> Result<(), CodegenError> {
    let triple = &verified.module().target.triple;
    emit_physical_to_paths(
        verified,
        module_name,
        triple,
        OptLevel::O0,
        None,
        None,
        None,
        None,
        None,
        None,
        None,
        ExecutableOptions::default(),
    )
    .map(|_| ())
}

#[allow(
    clippy::too_many_arguments,
    reason = "shared native output pipeline with an optional checked host export"
)]
#[cfg(feature = "llvm")]
fn emit_physical_to_paths(
    verified: &VerifiedPhysicalModule,
    module_name: &str,
    triple: &str,
    opt_level: OptLevel,
    sanitizer: Option<Sanitizer>,
    ll_path: Option<&Path>,
    object_path: Option<&Path>,
    host: Option<&HostExport<'_>>,
    debug_source: Option<DebugSource<'_>>,
    build_info: Option<&str>,
    debug_script_dir: Option<&Path>,
    executable: ExecutableOptions<'_>,
) -> CodegenResult<Option<std::sync::Arc<NativeUnits>>> {
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(triple, opt_level)?;
    if debug_source.is_some()
        && opt_level == OptLevel::O0
        && matches!(
            machine.get_target().get_name().to_bytes(),
            b"aarch64" | b"arm64"
        )
    {
        // LLVM 23's AArch64 GlobalISel inserts immediate materialization ahead
        // of preceding debug records. A breakpoint on the new line can then
        // miss an already initialized local. SelectionDAG preserves the order.
        // SAFETY: this function owns the live machine and has not emitted code.
        unsafe {
            inkwell::llvm_sys::target_machine::LLVMSetTargetMachineGlobalISel(
                machine.as_mut_ptr(),
                0,
            );
        }
    }
    let ctx = Context::create();
    if ll_path.is_none() && debug_source.is_none() {
        // Nobody reads this module, so its local names are not worth keeping.
        // SAFETY: the context is live and owned by this function.
        unsafe {
            inkwell::llvm_sys::core::LLVMContextSetDiscardValueNames(ctx.raw(), 1);
        }
    }
    let phase = Phase::start("LLVM construction");
    let llvm_module = build_module_with_host(
        &ctx,
        verified.module(),
        module_name,
        &machine,
        host,
        debug_source,
        executable.reload,
    )?;
    drop(phase);
    let cached = object_path.zip(executable.objects).filter(|_| {
        host.is_none()
            && executable.reload.is_none()
            && debug_source.is_none()
            && ll_path.is_none()
            && sanitizer.is_none()
    });
    if let Some(version) = build_info.filter(|_| cached.is_none() && !triple.starts_with("wasm32"))
    {
        build_info::emit_build_info(&llvm_module, version, triple);
    }
    if let (Some(dir), Some(_)) = (debug_script_dir, debug_source) {
        symtab::emit_gdb_script_section(&llvm_module, dir, triple);
    }
    let has_entry =
        verified.module().entry_callable.is_some() || !verified.module().test_entries.is_empty();
    let facts = finish::Facts {
        triple: triple.to_owned(),
        opt_level,
        sanitizer,
        symtab: symtab::SymtabFacts::of(verified.module()),
        carriers: executable
            .node_support
            .unwrap_or_else(|| transports::infer(verified)),
        divisible: executable.link_units
            && object_path.is_some()
            && has_entry
            && host.is_none()
            && executable.reload.is_none()
            && debug_source.is_none()
            && ll_path.is_none()
            && sanitizer.is_none()
            && !triple.starts_with("wasm"),
        hosted: host.is_some(),
        reloadable: executable.reload.is_some(),
    };
    let entry = cached.map(|(path, cache)| (path, cache.entry(&llvm_module, &facts)));
    if let Some((path, entry)) = &entry {
        if let Some(units) = entry.load(path)? {
            return Ok(units);
        }
    }
    let division =
        finish::emit_or_divide(&ctx, &llvm_module, &machine, &facts, ll_path, object_path)?;
    drop(llvm_module);
    drop(ctx);
    let units = match division.zip(object_path) {
        Some((division, path)) => Some(division.emit(&facts, path)?),
        None => None,
    };
    if let Some((path, entry)) = &entry {
        entry.keep(path, units.as_deref())?;
    }
    Ok(units)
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
