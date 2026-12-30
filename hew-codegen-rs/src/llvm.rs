//! Shared LLVM target, optimization, diagnostic and artifact mechanics.

use inkwell::module::Module;
use inkwell::targets::{
    CodeModel, InitializationConfig, RelocMode, Target, TargetMachine, TargetTriple,
};
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

#[derive(Debug)]
pub enum CodegenError {
    Llvm(String),
    Unsupported(&'static str),
    FailClosed(String),
    FailClosedAt { msg: String, span: (u32, u32) },
    UnsupportedAt { msg: &'static str, span: (u32, u32) },
    LlvmVerify(String),
    TargetSetup { triple: String, reason: String },
    Link(String),
    Io(std::io::Error),
}
impl CodegenError {
    /// The output at `path` could not be written.
    pub(crate) fn unwritable(path: &std::path::Path, reason: impl std::fmt::Display) -> Self {
        Self::Io(std::io::Error::other(format!(
            "cannot write `{}`: {}",
            path.display(),
            // LLVM's own messages print in quotes.
            reason.to_string().trim_matches('"')
        )))
    }

    /// Source byte range, when the emitter can attribute the failure.
    #[must_use]
    pub fn span(&self) -> Option<(u32, u32)> {
        match self {
            Self::FailClosedAt { span, .. } | Self::UnsupportedAt { span, .. } => Some(*span),
            _ => None,
        }
    }
}
impl std::fmt::Display for CodegenError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Llvm(message) => write!(f, "llvm: {message}"),
            Self::Unsupported(message) | Self::UnsupportedAt { msg: message, .. } => {
                write!(f, "unsupported construct: {message}")
            }
            Self::FailClosed(message) | Self::FailClosedAt { msg: message, .. } => {
                write!(f, "fail-closed: {message}")
            }
            Self::LlvmVerify(message) => write!(f, "llvm verify rejected module: {message}"),
            Self::TargetSetup { triple, reason } => {
                write!(f, "target setup for `{triple}` failed: {reason}")
            }
            Self::Link(message) => write!(f, "link: {message}"),
            Self::Io(error) => write!(f, "{error}"),
        }
    }
}
impl std::error::Error for CodegenError {}
impl From<std::io::Error> for CodegenError {
    fn from(error: std::io::Error) -> Self {
        Self::Io(error)
    }
}
pub(crate) type CodegenResult<T> = Result<T, CodegenError>;
pub(crate) trait LlvmResultExt<T> {
    fn llvm_ctx(self, context: &'static str) -> CodegenResult<T>;
}
impl<T, E: std::fmt::Debug> LlvmResultExt<T> for Result<T, E> {
    fn llvm_ctx(self, context: &'static str) -> CodegenResult<T> {
        self.map_err(|error| CodegenError::Llvm(format!("{context}: {error:?}")))
    }
}
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum OptLevel {
    #[default]
    O0,
    O2,
}
impl OptLevel {
    /// Parse supported optimization levels without silently changing a request.
    #[must_use]
    pub fn from_cli_str(value: &str) -> Option<Self> {
        match value {
            "0" => Some(Self::O0),
            "2" => Some(Self::O2),
            _ => None,
        }
    }
}
#[derive(Debug, Default, Clone)]
pub struct EmitArtefacts {
    pub ll_path: Option<PathBuf>,
    pub native_obj_path: Option<PathBuf>,
    pub(crate) native_units: Option<std::sync::Arc<crate::physical::NativeUnits>>,
    pub wasm_obj_path: Option<PathBuf>,
    pub wasm_path: Option<PathBuf>,
}
impl EmitArtefacts {
    /// Every native object of the program, `native_obj_path` first. The others
    /// are deleted with the last copy of these artefacts.
    #[must_use]
    pub fn native_objects(&self) -> Vec<PathBuf> {
        let units = self.native_units.iter().flat_map(|units| &units.objects);
        self.native_obj_path.iter().chain(units).cloned().collect()
    }
}
/// Report how long a compile phase took when `HEW_MEASURE_TIMINGS` is set.
pub(crate) fn measure(phase: &str, start: std::time::Instant) {
    if std::env::var_os("HEW_MEASURE_TIMINGS").is_some() {
        eprintln!(
            "hew measure: {phase} {:.3} ms",
            start.elapsed().as_secs_f64() * 1_000.0
        );
    }
}
/// Remove what nothing in `module` can reach.
pub(crate) fn drop_unreachable(module: &Module<'_>, machine: &TargetMachine) -> CodegenResult<()> {
    module
        .run_passes(
            "globaldce",
            machine,
            inkwell::passes::PassBuilderOptions::create(),
        )
        .map_err(|error| CodegenError::Llvm(format!("globaldce failed: {error}")))
}
pub(crate) fn run_module_pipeline(
    module: &Module<'_>,
    machine: &TargetMachine,
    level: OptLevel,
) -> CodegenResult<()> {
    let triple = machine.get_triple();
    let triple = triple.as_str().to_string_lossy();
    // Where every loop can suspend, nested calls are resumable, and only the
    // main pipeline can place a callee's frame inside its caller's.
    let split_first = triple.starts_with("wasm") || hew_mir::physical::stackful_polls(&triple);
    run_pipeline(module, machine, level, split_first)
}
pub(crate) fn run_pipeline(
    module: &Module<'_>,
    machine: &TargetMachine,
    level: OptLevel,
    split_first: bool,
) -> CodegenResult<()> {
    let wasm = machine
        .get_triple()
        .as_str()
        .to_bytes()
        .starts_with(b"wasm");
    let pipeline = match level {
        // Without debug info nothing observes where an O0 body keeps its
        // temporaries, so scalar storage is promoted, redundant loads and
        // trivial CFG are folded before coroutine splitting, and the split
        // parts are cleaned up again. Splitting then spills only the values
        // that really cross a suspension. This roughly halves O0 run time
        // and costs no compile time: the backend sees less IR.
        OptLevel::O0 if module.get_global_metadata_size("llvm.dbg.cu") == 0 => {
            "function(sroa,early-cse,instcombine<no-verify-fixpoint>,simplifycfg),\
             default<O0>,\
             function(mem2reg,instsimplify,simplifycfg),globaldce"
        }
        // Engines bound the number of locals in a Wasm function. At O0,
        // unpromoted scalar scratch seats create a distinct register for each
        // load and can make ordinary generated machine evaluators unloadable.
        // Promote nonescaping scalar storage after coroutine splitting; keep
        // the requested O0 IR and target-codegen profiles otherwise intact.
        OptLevel::O0 if wasm =>
            "default<O0>,function(mem2reg,instsimplify),globaldce",
        // A debuggable body keeps every local in its own memory home.
        // Coroutine splitting leaves constant cleanup selectors behind at O0.
        // Fold those selectors before reachability cleanup removes dead parts.
        OptLevel::O0 => "default<O0>,function(instsimplify),globaldce",
        // Physical loop chunks retain their shared-budget suppression choice
        // as an invariant branch. Once the main pipeline has promoted scalar
        // storage and established checked arithmetic bounds, unswitch that
        // choice and fold its CFG instead of cloning cyclic regions in emission.
        // A bare `instcombine` in a textual pipeline verifies that it reached
        // a fixpoint and aborts compilation otherwise; the default pipelines
        // do not, and this cleanup tail must not either.
        OptLevel::O2 => "default<O2>,function(loop-simplify,lcssa,loop-mssa(simple-loop-unswitch<nontrivial>),instcombine<no-verify-fixpoint>,simplifycfg,loop(loop-rotate),instcombine<no-verify-fixpoint>,simplifycfg)",
    };
    // Split coroutines before the main O2 pipeline, which would otherwise
    // simplify each body whole and then simplify its parts again. On Wasm this
    // also keeps the optimizer from sinking aggregate temporaries into the
    // resume function's linear stack, where an ask in the base case would
    // reserve its entire result in every recursive caller.
    let split;
    let pipeline = if split_first && level == OptLevel::O2 {
        split = format!(
            "coro-cond(function(sroa,early-cse,instcombine<no-verify-fixpoint>,simplifycfg),\
             coro-early,cgscc(coro-split),coro-cleanup,globaldce),{pipeline}"
        );
        split.as_str()
    } else {
        pipeline
    };
    module
        .run_passes(
            pipeline,
            machine,
            inkwell::passes::PassBuilderOptions::create(),
        )
        .map_err(|error| CodegenError::Llvm(format!("{pipeline} pass pipeline failed: {error}")))?;
    unsafe extern "C" {
        fn hewLLVMOrderDebugBlocks(module: inkwell::llvm_sys::prelude::LLVMModuleRef);
        fn hewLLVMStabilizeDebugFrameLocations(module: inkwell::llvm_sys::prelude::LLVMModuleRef);
        fn hewLLVMHomeRampFrameAddresses(module: inkwell::llvm_sys::prelude::LLVMModuleRef);
        fn hewLLVMDescribeRampArguments(module: inkwell::llvm_sys::prelude::LLVMModuleRef);
        fn hewLLVMMarkCoroutineDestroyParts(module: inkwell::llvm_sys::prelude::LLVMModuleRef);
        fn hewLLVMReferToHomedLocals(module: inkwell::llvm_sys::prelude::LLVMModuleRef);
    }
    // SAFETY: the shim replaces only the subprograms and debug locations of
    // coroutine destroy parts in this live module.
    unsafe { hewLLVMMarkCoroutineDestroyParts(module.as_mut_ptr()) };
    // Only an unoptimized body keeps its frame addresses in memory, and the
    // shim adds an alloca and a store per address a debug record reads.
    // Optimized code is never changed by debug information (D2), so it keeps
    // LLVM's own value locations.
    if level == OptLevel::O0 {
        // SAFETY: the shim only changes the order of blocks within each body.
        unsafe { hewLLVMOrderDebugBlocks(module.as_mut_ptr()) };
        // SAFETY: the shim only updates debug records and their pointer
        // storage in this live module, after coroutine splitting has selected
        // frame addresses.
        unsafe { hewLLVMStabilizeDebugFrameLocations(module.as_mut_ptr()) };
        // SAFETY: as above; the shim adds one alloca and store per ramp frame
        // address that a debug record reads.
        unsafe { hewLLVMHomeRampFrameAddresses(module.as_mut_ptr()) };
        // SAFETY: as above; the shim adds one record per ramp parameter home.
        unsafe { hewLLVMDescribeRampArguments(module.as_mut_ptr()) };
        // SAFETY: the shim only changes how CodeView describes a local.
        unsafe { hewLLVMReferToHomedLocals(module.as_mut_ptr()) };
    }
    crate::physical::verify_bounded(module).map_err(|error| match error {
        CodegenError::LlvmVerify(message) => {
            CodegenError::LlvmVerify(format!("module rejected after optimization: {message}"))
        }
        other => other,
    })
}
/// Link a freestanding `wasm32-unknown-unknown` object into a `.wasm` module.
///
/// No runtime archive participates, so every undefined `hew_*` symbol becomes
/// a host import the embedding host provides. A WASI module takes the other
/// path: `hew-cli`'s linker resolves those symbols against the wasm32 runtime
/// and std archives and refuses whatever is left.
///
/// # Errors
/// Returns a link error when neither `wasm-ld` nor `rust-lld` can be run, or
/// when the linker rejects the object.
pub fn link_freestanding_wasm_module(obj: &Path, out: &Path) -> CodegenResult<()> {
    let candidates: &[(&str, &[&str])] = &[("wasm-ld", &[]), ("rust-lld", &["-flavor", "wasm"])];
    let mut last_error: Option<String> = None;
    for (command_name, prefix_args) in candidates {
        let mut command = std::process::Command::new(command_name);
        command
            .args(*prefix_args)
            .arg("--no-entry")
            .arg("--allow-undefined")
            .arg("--export-dynamic")
            .arg("-o")
            .arg(out)
            .arg(obj);
        match command.output() {
            Ok(output) if output.status.success() => return Ok(()),
            Ok(output) => {
                last_error = Some(format!(
                    "{command_name} failed ({}): {}",
                    output.status,
                    String::from_utf8_lossy(&output.stderr).trim()
                ));
            }
            Err(error) => last_error = Some(format!("spawn {command_name}: {error}")),
        }
    }
    Err(CodegenError::Link(format!(
        "freestanding wasm link failed for {}: {} (install `wasm-ld` with LLVM, or put rustup's `rust-lld` on PATH)",
        obj.display(),
        last_error.unwrap_or_else(|| "no linker available".into())
    )))
}

/// The private process-entry body symbol; the platform entry remains an adapter.
#[must_use]
pub fn entry_body_symbol_for_triple(triple: &str) -> &'static str {
    if triple.starts_with("wasm32") {
        "__original_main"
    } else {
        "__hew_main_body"
    }
}
/// Returns the target triple to use when emitting native object files.
///
/// On macOS, `TargetMachine::get_default_triple()` returns the *system* triple
/// (e.g. `aarch64-apple-macosx26.0.0`), whose OS minimum is newer than the link
/// target and makes ld64.lld warn for every object. The triple is built from
/// `MACOSX_DEPLOYMENT_TARGET` (default `"13.0"`) instead.
///
/// On non-macOS hosts the system default triple is returned unchanged.
#[cfg(target_os = "macos")]
#[must_use]
pub fn native_emission_triple() -> String {
    let default = TargetMachine::get_default_triple();
    let default_str = default.as_str().to_string_lossy();

    // Determine the arch prefix from the system default triple so we don't
    // hard-code it; fall back to the raw default when the arch is unrecognized.
    let arch = if default_str.starts_with("x86_64") {
        "x86_64"
    } else if default_str.starts_with("aarch64") || default_str.starts_with("arm64") {
        "aarch64"
    } else {
        return default_str.into_owned();
    };

    let deployment = std::env::var("MACOSX_DEPLOYMENT_TARGET")
        .ok()
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| "13.0".to_string());

    format!("{arch}-apple-macosx{deployment}")
}

#[cfg(not(target_os = "macos"))]
#[must_use]
pub fn native_emission_triple() -> String {
    TargetMachine::get_default_triple()
        .as_str()
        .to_string_lossy()
        .into_owned()
}

pub(crate) fn target_machine_for_triple_with_opt_level(
    triple: &str,
    opt_level: OptLevel,
) -> CodegenResult<TargetMachine> {
    initialise_llvm_targets();
    let target_triple = TargetTriple::create(triple);
    let target = Target::from_triple(&target_triple).map_err(|e| CodegenError::TargetSetup {
        triple: triple.to_string(),
        reason: format!("from_triple: {e:?}"),
    })?;
    target
        .create_target_machine(
            &target_triple,
            "generic",
            "",
            target_machine_optimization_level(opt_level),
            RelocMode::PIC,
            CodeModel::Default,
        )
        .ok_or_else(|| CodegenError::TargetSetup {
            triple: triple.to_string(),
            reason: "create_target_machine returned None".to_string(),
        })
}

fn target_machine_optimization_level(opt_level: OptLevel) -> inkwell::OptimizationLevel {
    match opt_level {
        OptLevel::O0 => inkwell::OptimizationLevel::None,
        OptLevel::O2 => inkwell::OptimizationLevel::Default,
    }
}

pub(crate) fn initialise_llvm_targets() {
    static INIT: OnceLock<()> = OnceLock::new();
    INIT.get_or_init(|| {
        Target::initialize_all(&InitializationConfig::default());
    });
}

#[cfg(test)]
#[path = "llvm_pipeline_tests.rs"]
mod pipeline_tests;
