//! LLVM target selection, object emission and linking options.
pub use super::debug::DebugSource;
pub use super::host::HostExport;
pub use super::objects::ObjectCache;
pub use super::reload::{
    key_functions, metadata_schemas, reload_slots, KeyFunctions, ReloadHandler, ReloadKind,
    ReloadPlan, ReloadRedirect, ReloadSlot,
};
pub use super::units::NativeUnits;
use super::*;
use crate::sanitizer::Sanitizer;
use crate::store::Store;
use hew_types::timing::Phase;
use std::path::Path;

/// Native object emission options for the physical pipeline.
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
pub fn target_scalars_for_triple(triple: &str) -> Result<TargetScalars, CodegenError> {
    let machine = crate::llvm::target_machine_for_triple_with_opt_level(triple, OptLevel::O0)?;
    let data = machine.get_target_data();
    target_scalars_from_data(&Context::create(), &data, triple)
}

/// Choices for a program that owns its process entry.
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
    /// Keep the machine code of a large program's units here, and reuse it.
    /// The text identifies the code that makes it.
    pub units: Option<(&'a Store, &'a str)>,
}

/// Emit one native object and, when requested, diagnostic LLVM IR from
/// verified physical MIR.
///
/// # Errors
///
/// Returns a fail-closed or LLVM error when the module target disagrees with
/// the requested machine, LLVM verification fails, or object emission fails.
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
        Some((division, path)) => Some(division.emit(&facts, path, executable.units)?),
        None => None,
    };
    if let Some((path, entry)) = &entry {
        entry.keep(path, units.as_deref())?;
    }
    Ok(units)
}
