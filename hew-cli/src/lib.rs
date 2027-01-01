//! `hew` — the Hew programming language compiler driver.
//!
//! ```text
//! hew run [file.hew|DIR] [-- args...]
//!                                  # Compile and run a package or explicit file
//! hew debug file.hew [-- args...]  # Build a native program and launch a debugger
//! hew check [file.hew|DIR]          # Type-check a package or explicit file
//! hew build [file.hew|DIR]          # Build a package or explicit file
//! hew clean [DIR]                   # Remove build outputs and caches
//! hew doc [file.hew|DIR]...         # Document the package or the given paths
//! hew check --watch [file|DIR]   # Re-check on every save
//! hew fix [file.hew|DIR]           # Apply the machine-checked fixes
//! hew eval                         # Interactive eval with the native compiler
//! hew eval "<expression>"          # Evaluate with the native compiler
//! hew eval -f file.hew             # Evaluate a file with the native compiler
//! hew wire check file.hew --against baseline.hew
//!                                  # Validate wire compatibility
//! hew wire emit file.hew --actor Name
//!                                  # Print a public service interface
//! hew fmt file.hew                 # Format source file in-place
//! hew fmt                          # Format the enclosing package
//! hew fmt --stdin < file.hew       # Format source from stdin to stdout
//! hew fmt --check file.hew         # Check formatting (CI mode)
//! hew init [name] [--lib|--actor]  # Scaffold a manifest-first project (hew.toml + source)
//! hew add <pkg> / hew pkg install  # Dependencies and package commands
//! hew completions <shell>          # Print shell completion script
//! hew version                      # Print version info
//! hew observe [args...]             # Launch the TUI actor observer
//! hew lsp [args...]                 # Start the language server
//! ```

mod agent;
mod args;
mod batch;
mod clean;
mod compile;
mod cost;
mod debugger;
mod depfile;
mod diagnostic;
mod diagnostic_json;
mod doc;
mod doctor;
mod error_pages;
mod eval;
mod explain;
mod explain_cow;
mod failure;
mod fixes;
#[cfg(feature = "fuzzing")]
pub mod fuzzing;
mod generate;
mod help;
mod host;
mod host_text;
mod inspection;
mod link;
mod machine;
mod members;
mod native_link;
mod node;
mod observe;
mod owned_temp;
mod package;
mod platform;
mod playground;
mod process;
mod program_cache;
mod query;
mod reload;
mod router;
mod run_temp;
mod side_module;
#[cfg(unix)]
mod signal;
mod source_paths;
mod symbolize;
mod target;
mod test_runner;
mod toolchain_hint;
mod util;
mod wasi_runner;
mod wasmtime;
mod watch;
mod wire;

use rustc_hash::FxHashSet as HashSet;
use std::collections::BTreeSet;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};

use args::Cli;
use failure::{Failure, Kind};
use hew_codegen_rs::physical::ExecutableOptions;
use hew_types::error::DiagChannel;
use members::Scope;

pub(crate) use hew_compile::COMPILER_STACK_SIZE;

/// Rendered diagnostics and exit code produced by an in-process `hew check`.
#[doc(hidden)]
#[derive(Debug)]
pub struct CheckedDiagnostics {
    /// Exit code `hew check` would return.
    pub exit_code: i32,
    /// Diagnostic array rendered through `--format json`.
    pub json: String,
    /// Diagnostics rendered through the terminal text renderer.
    pub text: String,
}

/// RAII scope isolating per-thread diagnostic format, JSON buffer, and text
/// capture state so in-process diagnostic rendering is re-entrant and safe on unwind.
struct RenderStateGuard {
    format: args::OutputFormat,
    json: Vec<diagnostic_json::JsonDiagnostic>,
    capture: Option<String>,
}

impl RenderStateGuard {
    fn enter(format: args::OutputFormat, capture_text: bool) -> Self {
        Self {
            format: diagnostic_json::swap_output_format(format),
            json: diagnostic_json::swap_json_diagnostics(Vec::new()),
            capture: diagnostic::swap_diagnostic_capture(capture_text.then(String::new)),
        }
    }

    fn finish_json(self) -> String {
        let json = diagnostic_json::take_json_diagnostics();
        drop(self);
        json
    }

    fn finish_text(self) -> String {
        let text = diagnostic::finish_diagnostic_capture();
        drop(self);
        text
    }
}

impl Drop for RenderStateGuard {
    fn drop(&mut self) {
        diagnostic::swap_diagnostic_capture(self.capture.take());
        diagnostic_json::swap_json_diagnostics(std::mem::take(&mut self.json));
        diagnostic_json::swap_output_format(self.format);
    }
}

/// Run the shared `hew check` frontend, warning-promotion, and deep-gate
/// pipeline over `source` using `batch` as the single authoritative
/// configuration, then render the resulting diagnostics through both the JSON
/// and terminal text renderers.
#[doc(hidden)]
#[must_use]
pub fn check_source_for_diagnostics(
    batch: &mut hew_compile::SourceAnalysisBatch,
    source: &str,
    label: &str,
) -> CheckedDiagnostics {
    let target = batch.options().target.clone();
    let checked = batch.check_source_with_state(source, label);
    let outcome = finish_checked_program(label, target, checked, hew_compile::CheckSet::Check);

    let json_guard = RenderStateGuard::enter(args::OutputFormat::Json, false);
    let exit_code = render_check_outcome(&outcome, label, |_| {});
    let json = json_guard.finish_json();

    let text_guard = RenderStateGuard::enter(args::OutputFormat::Text, true);
    let text_exit_code = render_check_outcome(&outcome, label, |_| {});
    debug_assert_eq!(exit_code, text_exit_code);
    let text = text_guard.finish_text();

    CheckedDiagnostics {
        exit_code,
        json,
        text,
    }
}

/// Run the `hew` command line with the process arguments.
///
/// # Panics
///
/// Panics when the main compiler thread cannot be spawned, and resumes any
/// panic that thread raises.
pub fn main() {
    // Rust ignores SIGPIPE, so a write to a closed pipe panics, and with
    // `panic = "abort"` `hew check f.hew | head -3` would dump core. Restore
    // the default disposition once, before any output.
    #[cfg(unix)]
    {
        signal::reset_sigpipe_to_default();
    }

    // A large stack keeps deeply nested ASTs from overflowing.
    let builder = std::thread::Builder::new()
        .name("hew-main".into())
        .stack_size(COMPILER_STACK_SIZE);
    let handler = builder
        .spawn(hew_main)
        .expect("failed to spawn main thread");
    if let Err(e) = handler.join() {
        std::panic::resume_unwind(e);
    }
}

fn hew_main() {
    let cli = router::parse_cli_or_exit();
    if let Some(directory) = cli.directory.as_deref() {
        router::enter_directory(directory);
    }
    let mut dispatcher = router::MainCommandDispatcher;
    router::dispatch_command(cli.command.as_ref(), &mut dispatcher);
}

// ---------------------------------------------------------------------------
// Sub-commands
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CompileEmitTarget {
    Native,
    Wasm,
}

/// Flushes the accumulated JSON diagnostics exactly once when it drops.
///
/// The flush-completeness invariant is "accumulated advisories are emitted on
/// EVERY termination path in EVERY format." Constructing this guard once at the
/// top of a command's diagnostic scope discharges that invariant for every
/// normal return AND every unwind: `Drop` runs on all of them. It flushes only
/// when JSON output is active (text mode renders diagnostics inline and must not
/// print an empty `[]`), and because it is the SOLE flush site for its command
/// it cannot double-emit.
///
/// CAVEAT (load-bearing): `std::process::exit` does NOT run destructors, so a
/// command holding this guard must NEVER call `process::exit` while diagnostics
/// may be unflushed — it returns an exit code out to a single top-level
/// flush-then-exit point instead (see `cmd_compile`). That keeps the flush
/// unconditional by construction: no present or future exit branch inside the
/// guarded scope can bypass it.
struct JsonDiagnosticFlush;

impl Drop for JsonDiagnosticFlush {
    fn drop(&mut self) {
        if diagnostic_json::json_output_active() {
            diagnostic_json::flush_json_diagnostics();
        }
    }
}

/// Run a diagnostic-producing command body under [`JsonDiagnosticFlush`] and
/// exit with any non-zero status code only after the guard has dropped and
/// flushed.
fn run_with_json_diagnostic_flush(run: impl FnOnce() -> i32) {
    let code = {
        let _flush = JsonDiagnosticFlush;
        run()
    };
    if code != 0 {
        hew_compile::command::exit(code);
    }
}

fn lower_program_to_semantics(
    program: &hew_parser::ast::Program,
    tco: &hew_types::TypeCheckOutput,
    sources: &std::sync::Arc<hew_compile::SourceSnapshot>,
    target: &target::TargetSpec,
    checks: hew_compile::CheckSet,
) -> Result<hew_compile::SessionOutput, DiagChannel> {
    let mut session = hew_compile::Session::new(
        session_target(target),
        hew_compile::DiagnosticPolicy::default(),
    );
    session.checks = checks;
    session
        .lower_program_with_sources(program, tco, Some(sources))
        .map(|output| output.with_sources(std::sync::Arc::clone(sources)))
        .map_err(|error| render_session_error(error, sources))
}

fn render_session_error(
    error: hew_compile::SessionError,
    sources: &hew_compile::SourceSnapshot,
) -> DiagChannel {
    let diagnostics = hew_compile::session_error_to_frontend(error, sources);
    compile::render_frontend_diagnostics(&diagnostics).unwrap_or(DiagChannel::User)
}

fn emit_semantic_error(code: &str, message: &str, channel: DiagChannel) -> DiagChannel {
    if diagnostic_json::json_output_active() {
        diagnostic_json::push_json_diagnostic(diagnostic_json::coded_message_diagnostic(
            code, message, channel,
        ));
    } else {
        let line = match channel {
            DiagChannel::User => format!("error[{code}]: {message}"),
            _ => format!("{}{code}: {message}", channel.prefix()),
        };
        diagnostic::emit_plain_diagnostic_line(&line);
    }
    channel
}

fn lower_file_to_semantics(
    input_path: &Path,
    target: &target::TargetSpec,
    options: &compile::CompileOptions,
) -> Result<
    (
        hew_compile::SessionOutput,
        native_link::ProgramInputs,
        std::sync::Arc<hew_compile::SourceSnapshot>,
    ),
    DiagChannel,
> {
    lower_file_observed(input_path, target, options, &mut |_, _| ())
}

fn lower_file_observed(
    input_path: &Path,
    target: &target::TargetSpec,
    options: &compile::CompileOptions,
    observe: ObserveProgram<'_>,
) -> Result<
    (
        hew_compile::SessionOutput,
        native_link::ProgramInputs,
        std::sync::Arc<hew_compile::SourceSnapshot>,
    ),
    DiagChannel,
> {
    let input = input_path.display().to_string();
    let mut fopts = compile::frontend_options(target, options);
    if hew_compile::command::contained() {
        fopts.share_std();
    }
    let state = hew_compile::run_file_frontend_to_typecheck(&input, &fopts).map_err(|failure| {
        observe(None, failure.inputs);
        let channel = compile::render_frontend_diagnostics(&failure.diagnostics);
        if failure.diagnostics.is_empty() {
            failure::report_frontend(&input, &failure.message);
        }
        channel.unwrap_or(DiagChannel::User)
    })?;
    observe(
        Some(&state.program),
        state.typecheck_result.sources.inputs(),
    );
    compile::render_frontend_diagnostics(&state.diagnostics);
    let tco = state.typecheck_result.tco.as_ref().ok_or_else(|| {
        emit_semantic_error(
            "E_TYPECHECK_REQUIRED",
            "compilation requires a type-checked program",
            DiagChannel::Internal,
        )
    })?;
    let mut output = lower_program_to_semantics(
        &state.program,
        tco,
        &state.typecheck_result.sources,
        target,
        hew_compile::CheckSet::Build,
    )?;
    if let Some(path) = &options.coverage_map {
        let coverage = output.instrument_coverage(&state.typecheck_result.sources);
        let bytes = serde_json::to_vec(&coverage).map_err(|error| {
            failure::report_channel(&Failure::new(
                Kind::Command,
                format!("cannot encode coverage: {error}"),
            ))
        })?;
        std::fs::write(path, bytes).map_err(|error| {
            failure::report_channel(&Failure::new(
                Kind::File,
                format!("cannot write coverage: {error}"),
            ))
        })?;
    }
    let inputs =
        native_link::ProgramInputs::collect(&state.program, input_path, &fopts.std_roots())
            .map_err(|error| failure::report_native(&error))?;
    source_paths::register_packages(inputs.packages.iter().map(|package| package.root.as_path()));
    Ok((output, inputs, state.typecheck_result.sources))
}

/// Inspect semantic SSA before target storage and layout realization.
fn lower_file_to_sir(
    input_path: &Path,
    requested_target: Option<&str>,
    options: &compile::CompileOptions,
) -> Result<hew_sir::LoweredModule, DiagChannel> {
    let target = target::TargetSpec::from_requested(requested_target)
        .map_err(|error| failure::report_channel(&Failure::new(Kind::Usage, error)))?;
    Ok(lower_file_to_semantics(input_path, &target, options)?
        .0
        .into_semantics())
}

fn lower_file_to_physical_for_target(
    input_path: &Path,
    target: &target::TargetSpec,
    options: &compile::CompileOptions,
) -> Result<
    (
        hew_mir::VerifiedPhysicalModule,
        native_link::ProgramInputs,
        std::sync::Arc<hew_compile::SourceSnapshot>,
    ),
    DiagChannel,
> {
    let (output, inputs, sources) = lower_file_to_semantics(input_path, target, options)?;
    Ok((lower_session_to_physical(&output)?, inputs, sources))
}

/// Receives the resolved program behind a lowering, or none when the frontend
/// refused it, and every file the frontend read or looked for.
type ObserveProgram<'a> = &'a mut dyn FnMut(
    Option<&hew_parser::ast::Program>,
    Vec<hew_types::compile_time::CompilationInput>,
);

/// Lower a file that is built into an executable. An executable starts at
/// `main`; without one the link would fail on the platform's start symbol
/// instead of naming the program.
fn lower_program_to_physical(
    input_path: &Path,
    target: &target::TargetSpec,
    options: &compile::CompileOptions,
    observe: ObserveProgram<'_>,
) -> Result<
    (
        hew_mir::VerifiedPhysicalModule,
        native_link::ProgramInputs,
        std::sync::Arc<hew_compile::SourceSnapshot>,
    ),
    DiagChannel,
> {
    let (output, inputs, sources) = lower_file_observed(input_path, target, options, observe)?;
    if output.semantics().module.entry_callable.is_none() && !target.is_wasm_freestanding() {
        return Err(emit_semantic_error(
            "E_NO_MAIN",
            &format!(
                "{} has no `fn main`, so it cannot be built or run as a program\n  \
                 = help: add `fn main() {{ ... }}`, or check a library with `hew check` and run its tests with `hew test`",
                display_relative_to_cwd(input_path).display()
            ),
            DiagChannel::User,
        ));
    }
    Ok((lower_session_to_physical(&output)?, inputs, sources))
}

fn lower_session_to_physical(
    output: &hew_compile::SessionOutput,
) -> Result<hew_mir::VerifiedPhysicalModule, DiagChannel> {
    lower_session_for_caller(output, false)
}

fn lower_session_for_caller(
    output: &hew_compile::SessionOutput,
    async_host: bool,
) -> Result<hew_mir::VerifiedPhysicalModule, DiagChannel> {
    if output.compiled_roots().is_empty() {
        return Err(emit_semantic_error(
            "E_NO_COMPILATION_ROOTS",
            "nothing to compile: this source has no `fn main` and no concrete public function\n  \
             = help: mark a function to export `pub`, or check the library with `hew check`",
            DiagChannel::User,
        ));
    }
    let triple = output.target().codegen_triple().ok_or_else(|| {
        emit_semantic_error(
            "E_MISSING_CODEGEN_TRIPLE",
            "native emission requires a session target with a codegen triple",
            DiagChannel::Internal,
        )
    })?;
    let _phase = hew_types::timing::Phase::start("physical lowering");
    let plan = output.physical_plan();
    let scalars = hew_codegen_rs::physical::target_scalars_for_triple(triple)
        .map_err(|error| diagnostic::render_codegen_emit_error(&error))?;
    if scalars.pointer_width != output.target().pointer_width() {
        return Err(emit_semantic_error(
            "E_TARGET_POINTER_WIDTH_MISMATCH",
            &format!(
                "LLVM target `{triple}` has {}-bit pointers, but session target expects {}-bit",
                scalars.pointer_width.bits(),
                output.target().pointer_width().bits(),
            ),
            DiagChannel::Internal,
        ));
    }
    // An async C caller polls from its own stack. No Hew turn can park
    // that stack, even if the function has no resumable cleanup of its own.
    let module = if async_host {
        hew_mir::physical::realize_target_for_inventory(&scalars, plan.inventory())
            .and_then(|target| plan.lower(target.with_stackless_polls()))
    } else {
        plan.lower_for_target(&scalars)
    };
    module.map_err(|error| report_physical_error(&error))
}

fn report_physical_error(error: &hew_mir::PhysicalError) -> DiagChannel {
    if error.is_limit {
        emit_semantic_error("E_LIMIT_LAYOUT", &error.message, DiagChannel::Limitation)
    } else {
        emit_semantic_error("E_PHYSICAL_LOWERING", &error.message, DiagChannel::Internal)
    }
}

pub(crate) fn session_target(target: &target::TargetSpec) -> hew_compile::SessionTarget {
    let hir_arch = match target.arch() {
        target::TargetArch::Aarch64 => hew_hir::TargetArch::Aarch64,
        target::TargetArch::X86_64 => hew_hir::TargetArch::X86_64,
        target::TargetArch::Wasm32 => hew_hir::TargetArch::Wasm32,
    };
    hew_compile::SessionTarget::for_codegen(hir_arch, target.linker_triple())
}

/// The target a build checks against. Its link mode decides what a wasm
/// program's host supplies.
pub(crate) fn build_target(
    target: &target::TargetSpec,
    link: &link::LinkOptions,
) -> hew_compile::SessionTarget {
    if target.is_wasm() && link.runtime == link::RuntimeLink::Dynamic {
        hew_compile::SessionTarget::wasm_side_module(target.linker_triple())
    } else {
        session_target(target)
    }
}

enum CheckOutcome {
    FrontendFailed(hew_compile::FrontendFailure),
    DeepGateFailed {
        result: hew_compile::CheckOutput,
        diagnostics: Vec<hew_compile::FrontendDiagnostic>,
    },
    Passed {
        result: hew_compile::CheckOutput,
        semantics: Option<Box<hew_compile::SessionOutput>>,
    },
}

impl CheckOutcome {
    /// Drop the diagnostics that an earlier source already reported. Returns
    /// whether they were the whole reason for a frontend failure.
    fn retain_unreported(&mut self, reported: &mut HashSet<ReportedDiagnostic>) -> bool {
        match self {
            Self::FrontendFailed(failure) => {
                let explained = !failure.diagnostics.is_empty();
                retain_unreported(&mut failure.diagnostics, reported);
                return explained && failure.diagnostics.is_empty();
            }
            Self::DeepGateFailed {
                result,
                diagnostics,
            } => {
                retain_unreported(&mut result.diagnostics, reported);
                retain_unreported(diagnostics, reported);
            }
            Self::Passed { result, .. } => retain_unreported(&mut result.diagnostics, reported),
        }
        false
    }
}

fn finish_checked_program(
    input: &str,
    session_target: hew_compile::SessionTarget,
    checked: Result<
        (hew_compile::CheckOutput, hew_compile::FileFrontendState),
        hew_compile::FrontendFailure,
    >,
    checks: hew_compile::CheckSet,
) -> CheckOutcome {
    let (result, state) = match checked {
        Ok(checked) => checked,
        Err(failure) => return CheckOutcome::FrontendFailed(failure),
    };
    let lowered =
        state
            .typecheck_result
            .check_semantics(&state.program, input, session_target, checks);
    match lowered {
        Ok(semantics) => CheckOutcome::Passed {
            result,
            semantics: semantics.map(Box::new),
        },
        Err(diagnostics) => CheckOutcome::DeepGateFailed {
            result,
            diagnostics,
        },
    }
}

/// Render all diagnostics from `outcome` in the separate frontend and lowering
/// passes `hew check` uses, returning the resulting exit code.
fn render_check_outcome(
    outcome: &CheckOutcome,
    input: &str,
    on_frontend_ok: impl FnOnce(&hew_compile::CheckOutput),
) -> i32 {
    match outcome {
        CheckOutcome::FrontendFailed(failure) => {
            let channel = compile::render_frontend_diagnostics(&failure.diagnostics);
            if failure.diagnostics.is_empty() {
                failure::report_frontend(input, &failure.message);
            }
            channel.unwrap_or(DiagChannel::User).exit_code()
        }
        CheckOutcome::DeepGateFailed {
            result,
            diagnostics,
        } => {
            compile::render_frontend_diagnostics(&result.diagnostics);
            on_frontend_ok(result);
            let channel = compile::render_frontend_diagnostics(diagnostics);
            channel.unwrap_or(DiagChannel::User).exit_code()
        }
        CheckOutcome::Passed { result, .. } => {
            compile::render_frontend_diagnostics(&result.diagnostics);
            on_frontend_ok(result);
            0
        }
    }
}

#[allow(
    clippy::too_many_arguments,
    reason = "all args are direct fields of EmitOptions; no grouping improves clarity"
)]
fn emit_module(
    pipeline: &hew_mir::VerifiedPhysicalModule,
    module_name: &str,
    emit_dir: &Path,
    link_freestanding_wasm: bool,
    opt_level: hew_codegen_rs::OptLevel,
    emit_llvm: bool,
    source: Option<(&str, &str)>,
    emission: ExecutableOptions<'_>,
) -> Result<hew_codegen_rs::EmitArtefacts, DiagChannel> {
    emit_module_with_triple(
        pipeline,
        module_name,
        emit_dir,
        None,
        link_freestanding_wasm,
        false,
        opt_level,
        emit_llvm,
        None,
        source,
        emission,
    )
}

/// Codegen-emit `pipeline`, optionally for an explicit native target triple.
///
/// `target_triple = None` preserves the host-only behaviour (the codegen
/// `native_emission_triple()` default). `Some(triple)` emits the native object
/// for an explicit, clang-compatible triple — on Darwin the deployment-target
/// form — enabling cross-arch object/binary emission.
#[allow(
    clippy::too_many_arguments,
    reason = "all args are direct fields of EmitOptions; no grouping improves clarity"
)]
fn emit_module_with_triple(
    pipeline: &hew_mir::VerifiedPhysicalModule,
    module_name: &str,
    emit_dir: &Path,
    target_triple: Option<&str>,
    link_freestanding_wasm: bool,
    debug: bool,
    opt_level: hew_codegen_rs::OptLevel,
    emit_llvm: bool,
    source_path: Option<&Path>,
    source: Option<(&str, &str)>,
    emission: ExecutableOptions<'_>,
) -> Result<hew_codegen_rs::EmitArtefacts, DiagChannel> {
    let triple = target_triple.unwrap_or(&pipeline.module().target.triple);
    if emission.link_units && !triple.starts_with("wasm") {
        link::probe_native_tools();
    }
    let display_source = source_path.map(compile::debug_source_path);
    let options = hew_codegen_rs::PhysicalEmitOptions {
        module_name,
        out_dir: emit_dir,
        target_triple: Some(triple),
        opt_level,
        emit_llvm,
        sanitizer: link::requested_sanitizer(),
        debug_source: if debug {
            source
                .zip(display_source.as_deref())
                .map(|((text, _), path)| hew_codegen_rs::DebugSource { path, text })
        } else {
            None
        },
        link_freestanding_wasm,
        build_info: Some(hew_compile::VERSION),
        debug_script_dir: debug
            .then(|| find_debug_script("hew-gdb.py"))
            .flatten()
            .and_then(|script| {
                std::path::Path::new(&script)
                    .parent()
                    .map(Path::to_path_buf)
            }),
    };
    hew_codegen_rs::physical::emit_executable_object(pipeline, &options, emission)
        .map_err(|error| diagnostic::render_codegen_emit_error(&error))
}

/// Emit artefacts for an explicit target, threading the target triple into
/// codegen so cross-arch object/binary emission produces the foreign arch.
///
/// The codegen triple is `target.linker_triple()` — the deployment-target form
/// on Darwin (`<arch>-apple-macosx<version>`) so the emitted object's
/// minimum-OS tag matches the link step and no "newer macOS version" warning
/// fires — and the normalized triple elsewhere, wasm32 included.
#[allow(
    clippy::too_many_arguments,
    reason = "all args are direct fields of EmitOptions; no grouping improves clarity"
)]
fn emit_module_for_target(
    pipeline: &hew_mir::VerifiedPhysicalModule,
    module_name: &str,
    emit_dir: &Path,
    target: &target::TargetSpec,
    link_freestanding_wasm: bool,
    debug: bool,
    opt_level: hew_codegen_rs::OptLevel,
    emit_llvm: bool,
    source_path: Option<&Path>,
    source: Option<(&str, &str)>,
    emission: ExecutableOptions<'_>,
) -> Result<hew_codegen_rs::EmitArtefacts, DiagChannel> {
    emit_module_with_triple(
        pipeline,
        module_name,
        emit_dir,
        Some(&target.linker_triple()),
        link_freestanding_wasm,
        debug,
        opt_level,
        emit_llvm,
        source_path,
        source,
        emission,
    )
}

/// Every native object the emission produced, the program's own first.
fn native_objects(artefacts: &hew_codegen_rs::EmitArtefacts) -> Result<Vec<PathBuf>, DiagChannel> {
    let objects = artefacts.native_objects();
    if objects.is_empty() {
        return Err(emit_semantic_error(
            "E_CODEGEN_ARTEFACT_MISSING",
            "native codegen did not produce an object",
            DiagChannel::Internal,
        ));
    }
    Ok(objects)
}

fn link_native_objects_with_hew_lib_and_extra(
    objects: &[PathBuf],
    bin_path: &Path,
    hew_lib: Option<&Path>,
    extra_libs: &[String],
) -> Result<(), DiagChannel> {
    let target = target::TargetSpec::from_requested(None).map_err(|e| {
        failure::report_channel(&Failure::new(
            Kind::Toolchain,
            format!("cannot determine host target: {e}"),
        ))
    })?;
    let bin_str = bin_path.to_str().ok_or_else(|| {
        failure::report_channel(&Failure::new(Kind::File, "output path is not valid UTF-8"))
    })?;
    crate::link::link_executable_with_hew_lib(
        objects,
        bin_str,
        &target,
        extra_libs,
        false,
        hew_lib,
        &crate::link::LinkOptions {
            temporary: true,
            ..Default::default()
        },
    )
    .map_err(|e| failure::report_channel(&e))
}

pub(crate) fn compile_native_binary(
    input: &Path,
    bin_path: &Path,
    options: &compile::CompileOptions,
) -> Result<(), DiagChannel> {
    compile_native_binary_with_paths(input, bin_path, options, None).map(|_| ())
}

fn compile_native_binary_with_paths(
    input: &Path,
    bin_path: &Path,
    options: &compile::CompileOptions,
    paths: Option<&NativeBuildPaths>,
) -> Result<Vec<Vec<hew_codec::property::Shape>>, DiagChannel> {
    let target = target::TargetSpec::from_requested(options.target.as_deref())
        .map_err(|error| failure::report_channel(&Failure::new(Kind::Usage, error)))?;
    let opt_level = options.opt_level.unwrap_or(hew_codegen_rs::OptLevel::O2);
    let hew_lib = paths.map(|paths| paths.hew_lib.as_path());
    let intermediates = intermediate_dir(bin_path)?;
    let request = program_cache::Build {
        input,
        output: bin_path,
        target: &target,
        opt_level,
        options,
        hew_lib,
    };
    let built = reuse_or_build(Some(request), bin_path, &intermediates, || {
        build_host_program(&request, &intermediates)
    })?;
    Ok(built.properties)
}

fn build_host_program(
    build: &program_cache::Build<'_>,
    intermediates: &Intermediates,
) -> Result<BuiltProgram, DiagChannel> {
    let program_cache::Build {
        input,
        output: bin_path,
        target,
        opt_level,
        options,
        hew_lib,
    } = *build;
    let (pipeline, inputs, sources) = lower_file_to_physical_for_target(input, target, options)?;
    let native = link_program_native(&inputs, target, false, opt_level)?;
    let module_name = bin_path
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("module");
    let store = program_cache::store();
    let artefacts = emit_module(
        &pipeline,
        module_name,
        intermediates.path(),
        true,
        opt_level,
        false,
        Some(sources.root()),
        ExecutableOptions {
            link_units: true,
            units: store
                .as_ref()
                .map(|store| (store, env!("HEW_EMITTER_IDENTITY"))),
            ..Default::default()
        },
    )?;
    let objects = native_objects(&artefacts)?;
    link_native_objects_with_hew_lib_and_extra(
        &objects,
        bin_path,
        hew_lib,
        &native.libraries(&[]),
    )?;
    let properties = pipeline
        .module()
        .test_entries
        .iter()
        .map(|entry| entry.properties.clone())
        .collect();
    Ok(BuiltProgram::new(&native, inputs, &sources, properties))
}

/// Build the `[native]` code of every package `inputs` owns, reporting a
/// failure as a user diagnostic.
fn link_program_native(
    inputs: &native_link::ProgramInputs,
    target: &target::TargetSpec,
    debug: bool,
    opt_level: hew_codegen_rs::OptLevel,
) -> Result<native_link::NativeLink, DiagChannel> {
    let result = native_link::link(inputs, target, debug, opt_level);
    // Cargo may exit before the watcher polls. Unwind the build directories
    // without reporting a link failure or starting another tool.
    if process::build_interrupts_watched() && process::pending_build_interrupt().is_some() {
        return Err(DiagChannel::User);
    }
    result.map_err(|error| failure::report_native(&error))
}

/// Refuse a wasm build of a program that compiles a `[native]` package.
fn refuse_native_for_wasm(inputs: &native_link::ProgramInputs) -> Result<(), DiagChannel> {
    inputs
        .refuse_native_for_wasm()
        .map_err(|error| failure::report_channel(&Failure::new(Kind::Link, error)))
}

#[derive(Debug)]
pub(crate) struct NativeBuildPaths {
    pub(crate) module_search_paths: Vec<PathBuf>,
    pub(crate) hew_lib: PathBuf,
}

/// Lower, emit and link a program whose frontend run succeeded.
pub(crate) fn build_checked_program(
    state: &hew_compile::ProgramFrontendState,
    target: &target::TargetSpec,
    inputs: &native_link::ProgramInputs,
    output_path: &Path,
) -> Result<(), DiagChannel> {
    if target.is_wasm() {
        refuse_native_for_wasm(inputs)?;
    }
    compile::render_frontend_diagnostics(&state.diagnostics);

    let tco = state.typecheck_result.tco.as_ref().ok_or_else(|| {
        failure::report_channel(&Failure::new(
            Kind::Command,
            "eval compilation requires a type-checked program; \
             this path should be unreachable (no_typecheck = false)",
        ))
    })?;

    let output = lower_program_to_semantics(
        &state.program,
        tco,
        &state.typecheck_result.sources,
        target,
        hew_compile::CheckSet::Build,
    )?;
    let pipeline = lower_session_to_physical(&output)?;
    let emit_dir = output_path.parent().unwrap_or_else(|| Path::new("."));
    let module_name = output_path
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("module");
    let emit_target = if target.is_wasm() {
        CompileEmitTarget::Wasm
    } else if target.can_link_with_host_tools() {
        CompileEmitTarget::Native
    } else {
        return Err(failure::report_channel(&Failure::new(
            Kind::Usage,
            target.unsupported_native_link_error(),
        )));
    };
    let artefacts = emit_module(
        &pipeline,
        module_name,
        emit_dir,
        false,
        hew_codegen_rs::OptLevel::O0,
        false,
        Some(state.typecheck_result.sources.root()),
        ExecutableOptions {
            link_units: true,
            ..Default::default()
        },
    )?;

    match emit_target {
        CompileEmitTarget::Native => {
            let objects = native_objects(&artefacts)?;
            {
                let native =
                    link_program_native(inputs, target, false, hew_codegen_rs::OptLevel::O0)?;
                link_native_objects_with_hew_lib_and_extra(
                    &objects,
                    output_path,
                    None,
                    &native.libraries(&[]),
                )
            }
        }
        CompileEmitTarget::Wasm => {
            let obj = artefacts.wasm_obj_path.as_deref().ok_or_else(|| {
                emit_semantic_error(
                    "E_CODEGEN_ARTEFACT_MISSING",
                    "WASM codegen did not produce an object",
                    DiagChannel::Internal,
                )
            })?;
            let obj_str = obj.to_str().ok_or_else(|| {
                failure::report_channel(&Failure::new(
                    Kind::File,
                    "WASM object path is not valid UTF-8",
                ))
            })?;
            let output_str = output_path.to_str().ok_or_else(|| {
                failure::report_channel(&Failure::new(
                    Kind::File,
                    "WASM output path is not valid UTF-8",
                ))
            })?;
            crate::link::link_executable(obj_str, output_str, target, &[], false)
                .map_err(|e| failure::report_channel(&e))
        }
    }
}

/// Which build artefact [`resolve_output`] is naming.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Artifact {
    /// The linked, runnable binary `hew build` produces by default.
    Binary,
    /// The standalone relocatable object `hew build --emit-obj` produces.
    Object,
}

/// Resolve the output path for a build artefact using go-build/cargo naming.
///
/// `-o` (`explicit`) wins over every default, in both file mode and package
/// mode, for both `kind`s. Absent `-o`: a package writes into
/// `<root>/target/<profile>/`, named `<package-name><suffix>` — `profile` is
/// `"debug"` or `"release"`, `suffix` is the target's executable suffix for
/// [`Artifact::Binary`] (`""` on Unix targets, `.exe` on Windows targets,
/// `.wasm` on wasm targets) or its object suffix for [`Artifact::Object`]
/// (`.o`/`.obj`). An explicit file writes `<stem><suffix>` in the current
/// directory — a single-file program has no package root to own a `target/`.
fn resolve_output(
    kind: Artifact,
    input: &Path,
    package: Option<&hew_pkg::project::ResolvedPackage>,
    profile: &str,
    target: &target::TargetSpec,
    explicit: Option<&Path>,
) -> std::path::PathBuf {
    if let Some(output) = explicit {
        return output.to_path_buf();
    }
    let suffix = match kind {
        Artifact::Binary => target.executable_suffix(),
        Artifact::Object => target.object_suffix(),
    };
    if let Some(pkg) = package {
        return pkg.default_binary_path(profile, suffix);
    }
    let stem = input
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or(match kind {
            Artifact::Binary => "a.out",
            Artifact::Object => "module",
        });
    Path::new(".").join(format!("{stem}{suffix}"))
}

/// `"release"` when `--release` is given, else `"debug"` — the `target/`
/// profile directory `hew build` writes into.
fn build_profile(a: &args::BuildArgs) -> &'static str {
    if a.release {
        "release"
    } else {
        "debug"
    }
}

/// Link native objects into a binary for an explicit target.
///
/// Unlike `link_native_objects_with_hew_lib_and_extra` (which hardcodes the host target via
/// `from_requested(None)`), this passes the resolved `&target` so the link plan,
/// `linker_triple()`, and cross `libhew.a` resolution are correct for cross-arch
/// and same-arch explicit-target builds.
fn link_native_objects_for_target_with_hew_lib(
    objects: &[PathBuf],
    bin_path: &Path,
    target: &target::TargetSpec,
    debug: bool,
    extra_libs: &[String],
    hew_lib: Option<&Path>,
    link: &crate::link::LinkOptions,
) -> Result<(), DiagChannel> {
    let _phase = hew_types::timing::Phase::start("link");
    let bin_str = bin_path.to_str().ok_or_else(|| {
        failure::report_channel(&Failure::new(Kind::File, "output path is not valid UTF-8"))
    })?;
    crate::link::link_executable_with_hew_lib(
        objects, bin_str, target, extra_libs, debug, hew_lib, link,
    )
    .map_err(|e| failure::report_channel(&e))
}

/// Produce the `.wasm` module `output_path` names from an emitted wasm object.
///
/// A freestanding module was already linked by codegen with no archive; a WASI
/// module is linked here against the wasm32 runtime and std archives.
fn link_wasm_module_for_target(
    artefacts: &hew_codegen_rs::EmitArtefacts,
    output_path: &Path,
    target: &target::TargetSpec,
    runtime: link::RuntimeLink,
) -> Result<(), DiagChannel> {
    let object = artefacts.wasm_obj_path.as_deref().ok_or_else(|| {
        emit_semantic_error(
            "E_CODEGEN_ARTEFACT_MISSING",
            "physical codegen did not produce a WASM object",
            DiagChannel::Internal,
        )
    })?;
    if target.is_wasm_freestanding() {
        let linked = artefacts.wasm_path.as_deref().ok_or_else(|| {
            emit_semantic_error(
                "E_CODEGEN_ARTEFACT_MISSING",
                "freestanding WASM link produced no module",
                DiagChannel::Internal,
            )
        })?;
        if linked != output_path {
            publish_artefact(linked, output_path)?;
        }
        return Ok(());
    }
    let (Some(object), Some(output)) = (object.to_str(), output_path.to_str()) else {
        return Err(failure::report_channel(&Failure::new(
            Kind::File,
            "WASM artefact path is not valid UTF-8",
        )));
    };
    let linked = if runtime == link::RuntimeLink::Dynamic {
        crate::link::link_wasm_side_module(object, output, target.normalized_triple())
    } else {
        crate::link::link_executable(object, output, target, &[], false)
    };
    linked.map_err(|error| failure::report_channel(&error))
}

/// Build a native (or wasm) binary for an explicit target, writing it to
/// `output_path`. Reuses the front-end → MIR → emit → link chain. Returns
/// every file the build read, for `--emit-deps`.
#[allow(
    clippy::too_many_arguments,
    reason = "the build path threads each emit/link knob explicitly; grouping obscures the flow"
)]
fn compile_build_binary(
    input: &Path,
    output_path: &Path,
    target: &target::TargetSpec,
    debug: bool,
    opt_level: hew_codegen_rs::OptLevel,
    emit_llvm: bool,
    extra_libs: &[String],
    options: &compile::CompileOptions,
) -> Result<Vec<PathBuf>, DiagChannel> {
    compile_build_binary_with_hew_lib(
        input,
        output_path,
        target,
        debug,
        opt_level,
        emit_llvm,
        extra_libs,
        options,
        None,
    )
}

#[allow(
    clippy::too_many_arguments,
    reason = "the test path adds one pre-resolved runtime archive to the shared build pipeline"
)]
fn compile_build_binary_with_hew_lib(
    input: &Path,
    output_path: &Path,
    target: &target::TargetSpec,
    debug: bool,
    opt_level: hew_codegen_rs::OptLevel,
    emit_llvm: bool,
    extra_libs: &[String],
    options: &compile::CompileOptions,
    hew_lib: Option<&Path>,
) -> Result<Vec<PathBuf>, DiagChannel> {
    let _total = hew_types::timing::Phase::start("total");
    let intermediates = intermediate_dir(output_path)?;
    let request = (!debug && !emit_llvm && extra_libs.is_empty()).then_some(program_cache::Build {
        input,
        output: output_path,
        target,
        opt_level,
        options,
        hew_lib,
    });
    let built = reuse_or_build(request, output_path, &intermediates, || {
        build_program(
            input,
            output_path,
            target,
            debug,
            opt_level,
            emit_llvm,
            extra_libs,
            options,
            hew_lib,
            &intermediates,
        )
    })?;
    Ok(built.prerequisites)
}

/// Put the kept program of `build` at `output`, or run `work`, which makes it
/// there, and keep it.
fn reuse_or_build(
    build: Option<program_cache::Build<'_>>,
    output: &Path,
    intermediates: &Intermediates,
    work: impl FnOnce() -> Result<BuiltProgram, DiagChannel>,
) -> Result<program_cache::Built, DiagChannel> {
    let slot = build.and_then(program_cache::Slot::of);
    if let Some(slot) = &slot {
        let program = intermediates.path().join("program");
        if let Some(built) = slot.load(&program) {
            publish_artefact(&program, output)?;
            return Ok(built);
        }
    }
    let (made, printed) = hew_compile::command::record_err(work);
    let BuiltProgram {
        built,
        observations,
    } = made?;
    if let (Some(slot), Some(observations)) = (slot, observations) {
        if !diagnostic_json::has_json_diagnostics() {
            slot.keep(observations, &built, &printed);
        }
    }
    Ok(built)
}

struct BuiltProgram {
    built: program_cache::Built,
    /// What the build asked the file system, unless other tools than the
    /// linker read files of the program too.
    observations: Option<Vec<hew_compile::Observation>>,
}

impl BuiltProgram {
    fn new(
        native: &native_link::NativeLink,
        inputs: native_link::ProgramInputs,
        sources: &hew_compile::SourceSnapshot,
        properties: Vec<Vec<hew_codec::property::Shape>>,
    ) -> Self {
        let only_hew = inputs.native_packages().next().is_none();
        Self {
            built: program_cache::Built {
                prerequisites: depfile::prerequisites(&inputs, &native.dependencies),
                properties,
            },
            observations: only_hew.then(|| {
                let mut observations = sources.observations();
                observations.extend(inputs.observations);
                observations
            }),
        }
    }
}

#[allow(
    clippy::too_many_arguments,
    reason = "the build it was split from names every choice"
)]
fn build_program(
    input: &Path,
    output_path: &Path,
    target: &target::TargetSpec,
    debug: bool,
    opt_level: hew_codegen_rs::OptLevel,
    emit_llvm: bool,
    extra_libs: &[String],
    options: &compile::CompileOptions,
    hew_lib: Option<&Path>,
    intermediates: &Intermediates,
) -> Result<BuiltProgram, DiagChannel> {
    let (physical, inputs, sources) =
        lower_program_to_physical(input, target, options, &mut |_, _| ())?;
    if target.is_wasm() {
        refuse_native_for_wasm(&inputs)?;
    }
    let module_name = output_path
        .file_stem()
        .and_then(|name| name.to_str())
        .unwrap_or("module");
    let store = program_cache::store();
    let emission = ExecutableOptions {
        link_units: true,
        node_support: options.node_support.mask(),
        reload: None,
        objects: None,
        units: store
            .as_ref()
            .map(|store| (store, env!("HEW_EMITTER_IDENTITY"))),
    };
    let artefacts = emit_module_for_target(
        &physical,
        module_name,
        intermediates.path(),
        target,
        target.is_wasm_freestanding(),
        debug,
        opt_level,
        emit_llvm,
        Some(input),
        Some(sources.root()),
        emission,
    )?;
    publish_llvm(&artefacts, output_path)?;
    if target.is_wasm() {
        link_wasm_module_for_target(&artefacts, output_path, target, options.link.runtime)?;
        return Ok(BuiltProgram {
            built: program_cache::Built {
                prerequisites: depfile::prerequisites(&inputs, &[]),
                ..Default::default()
            },
            observations: None,
        });
    }
    let objects = native_objects(&artefacts)?;
    let native = link_program_native(&inputs, target, debug, opt_level)?;
    link_native_objects_for_target_with_hew_lib(
        &objects,
        output_path,
        target,
        debug,
        &native.libraries(extra_libs),
        hew_lib,
        &options.link,
    )?;
    Ok(BuiltProgram::new(&native, inputs, &sources, Vec::new()))
}

/// A directory of its own beside `output` for the intermediate files of one
/// build, removed when the build ends or is interrupted. No two builds share
/// one, whatever outputs they name, so neither can link or delete the other's
/// objects. It sits beside `output` so that a requested artefact moves out of
/// it by a rename on the same file system.
pub(crate) struct Intermediates {
    dir: Option<tempfile::TempDir>,
    /// The output's directories that this build created, deepest first. A
    /// build that publishes nothing leaves them empty, and they go with it.
    created: Vec<PathBuf>,
    _interrupts: Option<process::BuildInterrupts>,
}

impl Intermediates {
    pub(crate) fn path(&self) -> &Path {
        self.dir
            .as_ref()
            .expect("the directory lives until drop")
            .path()
    }
}

impl Drop for Intermediates {
    fn drop(&mut self) {
        // Removed before the interrupt watch ends.
        drop(self.dir.take());
        for dir in &self.created {
            if std::fs::remove_dir(dir).is_err() {
                break;
            }
        }
    }
}

fn output_error(output: &Path, reason: impl std::fmt::Display) -> DiagChannel {
    failure::report_channel(
        &Failure::new(
            Kind::File,
            format!("cannot write {}: {reason}", output.display()),
        )
        .file(output.display())
        .help("use `-o` to name a file in a writable directory"),
    )
}

pub(crate) fn intermediate_dir(output: &Path) -> Result<Intermediates, DiagChannel> {
    // A linker may report only that it failed, or unlink a read-only file
    // before writing. Diagnose these destinations while they are still intact.
    if let Ok(meta) = output.metadata() {
        if meta.is_dir() {
            return Err(output_error(output, "the output path is a directory"));
        }
        if meta.is_file() && meta.permissions().readonly() {
            return Err(output_error(output, "the file is read-only"));
        }
    }
    let parent = match output.parent() {
        Some(dir) if !dir.as_os_str().is_empty() => dir,
        _ => Path::new("."),
    };
    let created = parent
        .ancestors()
        .take_while(|dir| !dir.as_os_str().is_empty() && !dir.exists())
        .map(Path::to_path_buf)
        .collect::<Vec<_>>();
    process::create_build_parent(parent).map_err(|error| {
        output_error(
            output,
            format_args!("cannot create directory {}: {error}", parent.display()),
        )
    })?;
    // A build inside a watched directory, as `hew run` makes, goes with it.
    let armed = (!process::interrupt_removes(parent)).then(process::BuildInterrupts::arm);
    let dir = tempfile::Builder::new()
        .prefix(".hew-build-")
        .tempdir_in(parent)
        .map_err(|error| output_error(output, error))?;
    let interrupts = armed.map(|armed| armed.watch(dir.path()));
    Ok(Intermediates {
        dir: Some(dir),
        created,
        _interrupts: interrupts,
    })
}

/// Move an artefact the build was asked for from its intermediate directory
/// to `destination`.
pub(crate) fn publish_artefact(produced: &Path, destination: &Path) -> Result<(), DiagChannel> {
    std::fs::rename(produced, destination).map_err(|error| output_error(destination, error))
}

/// Publish the `--emit-llvm` text beside `output`, named after it.
fn publish_llvm(
    artefacts: &hew_codegen_rs::EmitArtefacts,
    output: &Path,
) -> Result<(), DiagChannel> {
    match &artefacts.ll_path {
        Some(ll) => publish_artefact(ll, &output.with_extension("ll")),
        None => Ok(()),
    }
}

/// Emit a single relocatable object for `hew build --emit-obj`, skipping the
/// link step entirely — even for foreign-OS targets that cannot be linked on
/// this host (the whole point of object-only emission). The object format/arch
/// are driven by the target triple, threaded into codegen. `output` is `-o`
/// when given; otherwise [`resolve_output`] names the object the same way it
/// names the linked binary (package → `target/<profile>/`, file mode → the
/// current directory).
#[allow(
    clippy::too_many_arguments,
    reason = "the emit-obj path threads each naming/emit knob explicitly; grouping obscures the flow"
)]
fn emit_obj_only(
    input: &Path,
    target: &target::TargetSpec,
    debug: bool,
    opt_level: hew_codegen_rs::OptLevel,
    emit_llvm: bool,
    options: &compile::CompileOptions,
    package: Option<&hew_pkg::project::ResolvedPackage>,
    profile: &str,
    output: Option<&Path>,
    host_export: &[String],
    host_export_async: &[String],
) -> Result<(PathBuf, Vec<PathBuf>), DiagChannel> {
    let final_path = resolve_output(Artifact::Object, input, package, profile, target, output);
    if !host_export.is_empty() || !host_export_async.is_empty() {
        // `--emit-deps` conflicts with both C selectors at the argument parser.
        host::emit(
            input,
            target,
            options,
            (host_export, host_export_async),
            &final_path,
            opt_level,
            emit_llvm,
        )?;
        return Ok((final_path, Vec::new()));
    }
    let (pipeline, inputs, sources) = lower_file_to_physical_for_target(input, target, options)?;
    let intermediates = intermediate_dir(&final_path)?;
    let stem = final_path
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("module");
    let emit_target = if target.is_wasm() {
        CompileEmitTarget::Wasm
    } else {
        CompileEmitTarget::Native
    };
    // Emit objects only — never link (no freestanding wasm link either).
    // `-g` threads debug info AND the source path so the object carries a
    // DWARF line table + variable/type DIEs, matching the linked-binary path.
    let artefacts = emit_module_for_target(
        &pipeline,
        stem,
        intermediates.path(),
        target,
        false,
        debug,
        opt_level,
        emit_llvm,
        if debug { Some(input) } else { None },
        Some(sources.root()),
        ExecutableOptions {
            node_support: options.node_support.mask(),
            ..ExecutableOptions::default()
        },
    )?;
    let produced = match emit_target {
        CompileEmitTarget::Native => artefacts.native_obj_path.as_deref(),
        CompileEmitTarget::Wasm => artefacts.wasm_obj_path.as_deref(),
    }
    .ok_or_else(|| {
        emit_semantic_error(
            "E_CODEGEN_ARTEFACT_MISSING",
            "codegen did not produce an object",
            DiagChannel::Internal,
        )
    })?;

    publish_artefact(produced, &final_path)?;
    publish_llvm(&artefacts, &final_path)?;
    // An object is not linked, so no package's native code is built.
    Ok((final_path, depfile::prerequisites(&inputs, &[])))
}

fn cmd_build(a: &args::BuildArgs) {
    if a.watch {
        watch::rerun_on_change(
            || watched(a.input.as_deref(), &a.members, Scope::Every),
            false,
        );
        return;
    }
    diagnostic_json::set_output_format(a.format);
    run_with_json_diagnostic_flush(|| {
        match a.members.select_in(a.input.as_deref(), Scope::Every) {
            Ok(None) => build_one(a),
            Ok(Some(members)) => build_members(a, &members),
            Err(failure) => failure::report(&failure),
        }
    });
}

fn build_one(a: &args::BuildArgs) -> i32 {
    let _path_scope = a.source_path_policy().enter();
    cmd_build_run(a)
}

/// Build each member that is a program and check each that is a library,
/// unless a flag asks for a file from it.
fn build_members(a: &args::BuildArgs, members: &[PathBuf]) -> i32 {
    if members.len() > 1 && (a.output.is_some() || a.emit_deps.is_some()) {
        return failure::report(&Failure::new(
            Kind::Usage,
            "--output and --emit-deps name one file, so they need a single package",
        ));
    }
    members::each(members, |member| {
        let build = args::BuildArgs {
            input: Some(member.to_path_buf()),
            members: members::MemberArgs::default(),
            ..a.clone()
        };
        let writes = build.output.is_some()
            || build.emit_deps.is_some()
            || build.emit_obj
            || !build.export_c.is_empty()
            || !build.export_c_async.is_empty();
        // A package that does not resolve is left for the build to explain.
        let library = members::has_main(member) == Some(false);
        if library && !writes {
            check_one(&build.to_check_args())
        } else {
            build_one(&build)
        }
    })
}

/// The directories `--watch` follows: the selected members, or the input's
/// package, each with the local packages it depends on.
fn watched(input: Option<&Path>, members: &members::MemberArgs, scope: Scope) -> Vec<PathBuf> {
    match members.select_in(input, scope) {
        Ok(Some(members)) => watch::with_local_dependencies(members),
        Ok(None) => watch::roots(input),
        Err(failure) => failure::exit_with(&failure),
    }
}

/// `--link` and `--rpath` describe the native link, which `--emit-obj` skips;
/// refuse rather than silently ignore them, and refuse a target without a
/// shared runtime before anything compiles.
fn validate_build_link(
    a: &args::BuildArgs,
    target: &target::TargetSpec,
    link: &link::LinkOptions,
) -> Result<(), String> {
    a.linking.node_support.validate(target)?;
    if a.linking.node_support != args::NodeSupport::Auto
        && (!a.export_c.is_empty() || !a.export_c_async.is_empty())
    {
        return Err(
            "--transports requires a process entry. C exports use their host's node support."
                .into(),
        );
    }
    if a.emit_obj && (link.runtime != link::RuntimeLink::Static || link.rpath.is_some()) {
        return Err("--link and --rpath apply to linked programs, not --emit-obj".into());
    }
    link::validate_link_options(target, link)
}

/// The level `--opt-level` names. Its `value_parser` accepts no other text, so
/// a failure here means the two no longer agree.
fn parse_opt_level(written: &str) -> Result<hew_codegen_rs::OptLevel, Failure> {
    hew_codegen_rs::OptLevel::from_cli_str(written).ok_or_else(|| {
        Failure::new(
            Kind::Usage,
            format!("invalid --opt-level `{written}` (expected 0 or 2)"),
        )
    })
}

/// Body of `hew build`. Returns the process exit code; MUST NOT call
/// `std::process::exit` (bypasses the [`JsonDiagnosticFlush`] guard).
fn cmd_build_run(a: &args::BuildArgs) -> i32 {
    // No input, or a directory: the manifest names the entry point and the
    // binary. A directory is resolved here and never handed to the compiler as
    // a source path.
    let resolved = match package::resolve(a.input.as_deref(), a.common.dependency_policy()) {
        Ok(resolved) => resolved,
        Err(failure) => {
            return failure::report(&failure);
        }
    };
    let source = resolved.source();
    let input = source.as_path();

    // A target parse error is a usage error before any compilation — exit 2.
    let target = match target::TargetSpec::from_requested(a.target.as_deref()) {
        Ok(target) => target,
        Err(e) => {
            return failure::report(&Failure::new(Kind::Usage, e));
        }
    };

    // `--link-lib` names a NATIVE archive; a wasm module cannot link one. The
    // wasm branch of `compile_build_binary` has no use for the archives, so
    // reject loudly here instead of silently dropping the flag (fail-open).
    if target.is_wasm() && !a.link_libs.is_empty() {
        return failure::report(&Failure::new(
            Kind::Usage,
            "--link-lib is not supported for wasm targets \
             (native archives cannot be linked into a wasm module)",
        ));
    }

    let options = a.to_compile_options();

    if let Err(error) = validate_build_link(a, &target, &options.link) {
        return failure::report(&Failure::new(Kind::Usage, error));
    }

    let opt_level = match parse_opt_level(&a.opt_level) {
        Ok(level) => level,
        Err(error) => return failure::report(&error),
    };

    let profile = build_profile(a);

    if a.emit_obj {
        return match emit_obj_only(
            input,
            &target,
            a.debug,
            opt_level,
            a.emit_llvm,
            &options,
            resolved.package(),
            profile,
            a.output.as_deref(),
            &a.export_c,
            &a.export_c_async,
        ) {
            Ok((object, prerequisites)) => {
                write_deps(a.emit_deps.as_deref(), &object, &prerequisites)
            }
            Err(channel) => channel.exit_code(),
        };
    }

    // Linked-binary path. Foreign-OS targets that cannot be linked on this host
    // are rejected fail-closed with a clear message pointing at `--emit-obj`.
    if !target.is_wasm() && !target.can_link_with_host_tools() {
        return failure::report(&Failure::new(
            Kind::Usage,
            target.unsupported_native_link_error(),
        ));
    }

    if a.split_debug && !target.is_wasm() {
        if let Err(error) = link::validate_split_debug(&target) {
            return failure::report(&error);
        }
    }

    let output_path = resolve_output(
        Artifact::Binary,
        input,
        resolved.package(),
        profile,
        &target,
        a.output.as_deref(),
    );
    match compile_build_binary(
        input,
        &output_path,
        &target,
        a.debug,
        opt_level,
        a.emit_llvm,
        &a.link_libs,
        &options,
    ) {
        Ok(prerequisites) => {
            hew_compile::errln!(
                "   Built {}",
                display_relative_to_cwd(&output_path).display()
            );
            if a.debug && !target.is_wasm() {
                match link::finish_debug_output(&output_path, &target, a.split_debug) {
                    Ok(lines) => lines
                        .iter()
                        .for_each(|line| hew_compile::errln!("   {line}")),
                    Err(error) => {
                        return failure::report(&error);
                    }
                }
                compile::print_debugger_source_map();
            }
            write_deps(a.emit_deps.as_deref(), &output_path, &prerequisites)
        }
        Err(channel) => channel.exit_code(),
    }
}

/// Write the `--emit-deps` file, when one was requested, and return the
/// command's exit code.
fn write_deps(path: Option<&Path>, target: &Path, prerequisites: &[PathBuf]) -> i32 {
    let Some(path) = path else { return 0 };
    match depfile::write(path, target, prerequisites) {
        Ok(()) => 0,
        Err(error) => failure::report(&Failure::new(
            Kind::File,
            format!("cannot write {}: {error}", path.display()),
        )),
    }
}

/// Render `path` relative to the current directory when it falls under it
/// (the common case: a package root is an absolute path, but invocation
/// happens from inside — or above — it), so the status line reads
/// `target/release/<name>` rather than a full absolute path. Otherwise only
/// a Windows verbatim prefix, which nobody types, is dropped.
fn display_relative_to_cwd(path: &Path) -> std::path::PathBuf {
    std::env::current_dir()
        .ok()
        .and_then(|cwd| path_below(path, &cwd))
        .unwrap_or_else(|| hew_compile::display_path(path).into())
}

/// `path` relative to `dir`, when it lies below it as written or as resolved.
/// A resolved source path differs in spelling from a directory reached through
/// a link (`/var` on macOS), a Windows short name, or the verbatim `\\?\`
/// prefix.
pub(crate) fn path_below(path: &Path, dir: &Path) -> Option<std::path::PathBuf> {
    let path = std::path::PathBuf::from(hew_compile::display_path(path));
    [Some(dir.to_path_buf()), std::fs::canonicalize(dir).ok()]
        .into_iter()
        .flatten()
        .find_map(|dir| {
            path.strip_prefix(hew_compile::display_path(&dir))
                .ok()
                .map(Path::to_path_buf)
        })
}

fn cmd_compile(a: &args::CompileArgs) {
    diagnostic_json::set_output_format(a.format);
    run_with_json_diagnostic_flush(|| cmd_compile_run(a));
}

fn cmd_dump_sir(a: &args::CompileArgs, json: bool) -> i32 {
    let sir = match lower_file_to_sir(
        &a.input,
        a.target.as_deref(),
        &compile::CompileOptions::default(),
    ) {
        Ok(sir) => sir,
        Err(channel) => return channel.exit_code(),
    };
    let dump = hew_sir::dump_lowering(&sir);
    if json {
        hew_compile::err!("{dump}");
    } else {
        hew_compile::out!("{dump}");
    }
    report_sir_inspection(&sir);
    0
}

/// Write the artefacts of `hew tool compile` for one optimization level.
#[allow(
    clippy::too_many_arguments,
    reason = "each argument is an independent result of the shared front end"
)]
fn emit_and_link(
    a: &args::CompileArgs,
    pipeline: &hew_mir::VerifiedPhysicalModule,
    inputs: &native_link::ProgramInputs,
    source: (&str, &str),
    target: &target::TargetSpec,
    module_name: &str,
    emit_dir: &Path,
    opt_level: hew_codegen_rs::OptLevel,
) -> Result<(), DiagChannel> {
    let objects = a.object_cache.clone().map(|directory| {
        hew_codegen_rs::physical::ObjectCache::new(directory, env!("HEW_EMITTER_IDENTITY"))
    });
    if !target.is_wasm() {
        link::probe_native_tools();
    }
    let artefacts = emit_module(
        pipeline,
        module_name,
        emit_dir,
        target.is_wasm_freestanding(),
        opt_level,
        a.emit_llvm,
        Some(source),
        ExecutableOptions {
            objects: objects.as_ref(),
            ..Default::default()
        },
    )?;

    if artefacts.native_obj_path.is_some() {
        // On Windows the linker writes `<stem>.exe` whatever stem it is
        // given, so the reported path must carry the target's suffix.
        let bin_path = target.executable_path(emit_dir, module_name);
        let native = link_program_native(inputs, target, false, opt_level)?;
        link_native_objects_for_target_with_hew_lib(
            &artefacts.native_objects(),
            &bin_path,
            target,
            false,
            &native.libraries(&[]),
            None,
            &link::LinkOptions {
                runtime: a.link,
                ..Default::default()
            },
        )?;
        if a.format != args::OutputFormat::Json {
            hew_compile::outln!("native: {}", bin_path.display());
        }
    }
    if artefacts.wasm_obj_path.is_some() {
        let module_path = target.executable_path(emit_dir, module_name);
        link_wasm_module_for_target(&artefacts, &module_path, target, a.link)?;
        if a.format != args::OutputFormat::Json {
            hew_compile::outln!("wasm:   {}", module_path.display());
        }
    }
    Ok(())
}

/// Body of `hew tool compile`. Returns the process exit code; MUST NOT call
/// `std::process::exit` (that bypasses the [`JsonDiagnosticFlush`] guard its
/// caller holds and would drop accumulated advisories). Every failure path is a
/// `return <code>`, so the caller's single flush chokepoint runs regardless.
fn cmd_compile_run(a: &args::CompileArgs) -> i32 {
    let json = a.format == args::OutputFormat::Json;
    if a.dump_sir {
        return cmd_dump_sir(a, json);
    }
    if a.dump_ast || a.dump_hir || a.dump_defs {
        return inspection::run(a);
    }
    let target = match target::TargetSpec::from_requested(a.target.as_deref()) {
        Ok(target) => target,
        Err(error) => {
            return failure::report(&Failure::new(Kind::Usage, error));
        }
    };
    let link = link::LinkOptions {
        runtime: a.link,
        ..Default::default()
    };
    if let Err(error) = link::validate_link_options(&target, &link) {
        return failure::report(&Failure::new(Kind::Usage, error));
    }
    let options = a.to_compile_options();
    let (pipeline, inputs, sources) =
        match lower_file_to_physical_for_target(&a.input, &target, &options) {
            Ok(result) => result,
            Err(channel) => return channel.exit_code(),
        };
    if a.dump_mir.is_some() {
        let dump = format!("{:#?}\n", pipeline.module());
        if json {
            hew_compile::err!("{dump}");
        } else {
            hew_compile::out!("{dump}");
        }
        return 0;
    }

    // Default emit dir: `.tmp/compile-out` under the cwd. `.tmp/` is
    // gitignored across the workspace.
    let default_dir = std::path::PathBuf::from(".tmp/compile-out");
    let emit_dir = a.emit_dir.as_ref().unwrap_or(&default_dir);
    let module_name = a
        .input
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("module");

    let mut levels = Vec::new();
    for level in &a.opt_level {
        let level = match parse_opt_level(level) {
            Ok(level) => level,
            Err(error) => return failure::report(&error),
        };
        if !levels.contains(&level) {
            levels.push(level);
        }
    }

    if !target.is_wasm() && !target.can_link_with_host_tools() {
        return failure::report(&Failure::new(
            Kind::Usage,
            target.unsupported_native_link_error(),
        ));
    }
    for level in &levels {
        let directory = match levels.len() {
            1 => emit_dir.clone(),
            _ => emit_dir.join(match level {
                hew_codegen_rs::OptLevel::O0 => "O0",
                hew_codegen_rs::OptLevel::O2 => "O2",
            }),
        };
        if let Err(channel) = emit_and_link(
            a,
            &pipeline,
            &inputs,
            sources.root(),
            &target,
            module_name,
            &directory,
            *level,
        ) {
            return channel.exit_code();
        }
    }
    // Clean compile: exit 0. The guard flushes the (possibly empty) JSON array.
    0
}

/// Summarize a `--dump-sir` inspection.
///
/// Per-declaration failure reasons belong to the dump itself
/// ([`hew_sir::dump_lowering`]), which prints every one of them. This line
/// only counts, so nothing is silently dropped past a detail limit.
fn report_sir_inspection(sir: &hew_sir::LoweredModule) {
    let lowered = sir
        .statuses
        .iter()
        .filter(|source| matches!(source.status, hew_sir::SirLoweringStatus::Lowered))
        .count();
    let templates = sir
        .statuses
        .iter()
        .filter(|source| {
            matches!(
                source.status,
                hew_sir::SirLoweringStatus::GenericTemplate { .. }
            )
        })
        .count();
    let not_reached = sir
        .statuses
        .iter()
        .filter(|source| matches!(source.status, hew_sir::SirLoweringStatus::NotReached))
        .count();
    hew_compile::errln!(
        "SIR inspect: verified {lowered} monomorphic HIR body/bodies and registered {templates} generic template(s) across {} HIR function declaration(s); emitted {} concrete SIR body/bodies; {not_reached} declaration(s) the entry never reached",
        sir.statuses.len(),
        sir.module.functions.len()
    );
}

struct CompiledTempExecutable {
    path: std::path::PathBuf,
    /// Every file the compile read, for `hew run --emit-deps`.
    prerequisites: Vec<PathBuf>,
    _cleanup: TempExecutableCleanup,
    /// Declared after the directory so it is dropped after it: requests keep
    /// their recorded disposition until the build directory is gone.
    interrupts: process::BuildInterrupts,
}

enum TempExecutableCleanup {
    TempDir { _temp_dir: run_temp::RunTempDir },
}

impl CompiledTempExecutable {
    fn path(&self) -> &Path {
        &self.path
    }
}

fn compile_temp_debug_artifact(
    input: &str,
    options: &compile::CompileOptions,
    target: &target::ExecutionTarget,
    extra_libs: &[String],
) -> Result<CompiledTempExecutable, DiagChannel> {
    // `hew debug` launches a native debugger on the artifact, so it must carry
    // DWARF debug info — emit it even though the shared `hew run` path does not.
    compile_temp_artifact(
        input,
        create_debug_temp_artifact(input, target),
        options,
        true,
        extra_libs,
    )
}

fn compile_temp_run_artifact(
    input: &str,
    options: &compile::CompileOptions,
    target: &target::ExecutionTarget,
    debug: bool,
    extra_libs: &[String],
) -> Result<CompiledTempExecutable, DiagChannel> {
    compile_temp_artifact(
        input,
        create_run_temp_artifact(input, target),
        options,
        debug,
        extra_libs,
    )
}

/// Compile a `.hew` source file to a temporary `.wasm` module for WASI execution.
///
/// Mirrors the `hew eval --target wasm32-wasi` compilation path:
///   1. Front-end → MIR (`lower_file_to_mir_for_target`)
///   2. Codegen emits a wasm object only (no freestanding link)
///   3. `link::link_executable` links against `libhew_runtime.a` for wasip1
///
fn compile_temp_wasi_module(
    input: &str,
    options: &compile::CompileOptions,
    target: &target::ExecutionTarget,
) -> Result<CompiledTempExecutable, DiagChannel> {
    // Compute the target spec before allocating temp files so that an early
    // `process::exit` does not leak a temp directory.
    let target_spec =
        target::TargetSpec::from_requested(options.target.as_deref()).unwrap_or_else(|e| {
            failure::exit(Kind::Usage, e);
        });

    let (tmp_dir, interrupts) = create_watched_run_temp("run");
    let stem = run_temp::program_stem(Path::new(input));
    let wasm_path = target.executable_path(tmp_dir.path(), &stem);

    let mut artifact = CompiledTempExecutable {
        path: wasm_path.clone(),
        prerequisites: Vec::new(),
        interrupts,
        _cleanup: TempExecutableCleanup::TempDir { _temp_dir: tmp_dir },
    };

    let result = (|| -> Result<Vec<PathBuf>, DiagChannel> {
        let (pipeline, inputs, sources) =
            lower_program_to_physical(Path::new(input), &target_spec, options, &mut |_, _| ())?;
        refuse_native_for_wasm(&inputs)?;
        let emit_dir = tmp_dir_of_path(&wasm_path);
        // Emit the wasm object only — the WASI runtime link happens in
        // `link::link_executable` below, which links against libhew_runtime.a.
        let artefacts = emit_module_for_target(
            &pipeline,
            &stem,
            emit_dir,
            &target_spec,
            false,
            false,
            options.opt_level.unwrap_or(hew_codegen_rs::OptLevel::O2),
            false,
            None,
            Some(sources.root()),
            ExecutableOptions::default(),
        )?;
        let obj = artefacts.wasm_obj_path.as_deref().ok_or_else(|| {
            emit_semantic_error(
                "E_CODEGEN_ARTEFACT_MISSING",
                "WASM codegen did not produce an object",
                DiagChannel::Internal,
            )
        })?;
        let obj_str = obj.to_str().ok_or_else(|| {
            failure::report_channel(&Failure::new(
                Kind::File,
                "WASM object path is not valid UTF-8",
            ))
        })?;
        let out_str = wasm_path.to_str().ok_or_else(|| {
            failure::report_channel(&Failure::new(
                Kind::File,
                "WASM output path is not valid UTF-8",
            ))
        })?;
        crate::link::link_executable(obj_str, out_str, &target_spec, &[], false)
            .map_err(|e| failure::report_channel(&e))?;
        Ok(depfile::prerequisites(&inputs, &[]))
    })();

    match result {
        Ok(prerequisites) => {
            artifact.prerequisites = prerequisites;
            artifact.interrupts.finish();
        }
        Err(channel) => {
            drop(artifact);
            if diagnostic_json::json_output_active() {
                diagnostic_json::flush_json_diagnostics();
            }
            return Err(channel);
        }
    }

    Ok(artifact)
}

fn tmp_dir_of_path(path: &Path) -> &Path {
    path.parent().unwrap_or_else(|| Path::new("."))
}

fn compile_temp_artifact(
    input: &str,
    mut artifact: CompiledTempExecutable,
    options: &compile::CompileOptions,
    debug: bool,
    extra_libs: &[String],
) -> Result<CompiledTempExecutable, DiagChannel> {
    // Route through the same path as `hew build` so `hew run` honours
    // `--pkg-path` (resolving `hew::<pkg>` imports), auto-links the native
    // (FFI) staticlibs declared by imported packages, and threads explicit
    // `--link-lib` archives into the final link.
    let target = match target::TargetSpec::from_requested(options.target.as_deref()) {
        Ok(target) => target,
        Err(e) => {
            drop(artifact);
            failure::exit(Kind::Usage, e);
        }
    };
    let mut options = options.clone();
    options.link.temporary = true;
    match compile_build_binary(
        Path::new(input),
        artifact.path(),
        &target,
        debug,
        options.opt_level.unwrap_or(if debug {
            hew_codegen_rs::OptLevel::O0
        } else {
            hew_codegen_rs::OptLevel::O2
        }),
        false,
        extra_libs,
        &options,
    ) {
        Ok(prerequisites) => {
            artifact.prerequisites = prerequisites;
            artifact.interrupts.finish();
            Ok(artifact)
        }
        Err(channel) => {
            drop(artifact);
            // Flush any collected JSON diagnostics before the caller exits.
            // No-op when JSON output is not active (e.g. `hew debug`).
            if diagnostic_json::json_output_active() {
                diagnostic_json::flush_json_diagnostics();
            }
            Err(channel)
        }
    }
}

fn create_watched_run_temp(purpose: &str) -> (run_temp::RunTempDir, process::BuildInterrupts) {
    // Arm interrupt handlers before creating the directory so a signal
    // arriving during creation cannot exit via the default disposition and
    // leave an orphaned temporary build directory behind.
    let interrupts = process::BuildInterrupts::arm();
    if let Some(end) = process::take_pending_interrupt() {
        drop(interrupts);
        process::exit_as_program(end);
    }
    let tmp_dir = match run_temp::create(purpose) {
        Ok(tmp_dir) => tmp_dir,
        Err(e) => {
            drop(interrupts);
            failure::exit(Kind::File, format!("cannot create temp dir: {e}"));
        }
    };
    let interrupts = interrupts.watch(tmp_dir.path());
    (tmp_dir, interrupts)
}

fn create_debug_temp_artifact(
    input: &str,
    target: &target::ExecutionTarget,
) -> CompiledTempExecutable {
    let (tmp_dir, interrupts) = create_watched_run_temp("debug");
    let path = target.executable_path(tmp_dir.path(), &run_temp::program_stem(Path::new(input)));

    CompiledTempExecutable {
        path,
        prerequisites: Vec::new(),
        interrupts,
        _cleanup: TempExecutableCleanup::TempDir { _temp_dir: tmp_dir },
    }
}

fn create_run_temp_artifact(
    input: &str,
    target: &target::ExecutionTarget,
) -> CompiledTempExecutable {
    let (tmp_dir, interrupts) = create_watched_run_temp("run");
    let path = target.executable_path(tmp_dir.path(), &run_temp::program_stem(Path::new(input)));

    CompiledTempExecutable {
        path,
        prerequisites: Vec::new(),
        interrupts,
        _cleanup: TempExecutableCleanup::TempDir { _temp_dir: tmp_dir },
    }
}

fn cmd_live(a: &reload::LiveArgs) {
    #[cfg(unix)]
    reload::run(a);
    #[cfg(not(unix))]
    {
        let _ = a;
        failure::exit(
            Kind::Usage,
            "`hew live` needs Linux, FreeBSD or macOS. \
             `hew run --watch` restarts a program on every change here.",
        );
    }
}

fn cmd_run(a: &args::RunArgs) {
    let selection = members::MemberArgs {
        package: a.package.iter().cloned().collect(),
        workspace: false,
    };
    if a.watch {
        watch::rerun_on_change(
            || watched(a.input.as_deref(), &selection, Scope::Program),
            true,
        );
        return;
    }
    // `--format=json` governs compile-time diagnostics. On a compile failure the
    // collected JSON array is flushed (in `compile_temp_artifact`); on a clean
    // compile the program runs normally and its own stdout is preserved — no
    // empty array is emitted so program output is never corrupted.
    diagnostic_json::set_output_format(a.format);

    // The flags are checked before resolving the input, which may install.
    let options = a.to_compile_options();
    let target = resolve_run_target(options.target.as_deref());

    // `--link-lib` names a NATIVE archive; a wasm module cannot link one.
    // Reject loudly before any compilation — silently dropping the flag would
    // produce a module missing the user's symbols (fail-open).
    if target.is_wasi() && !a.link_libs.is_empty() {
        failure::exit(
            Kind::Usage,
            "--link-lib is not supported for WASI targets \
             (native archives cannot be linked into a wasm module)",
        );
    }
    if target.is_wasi() && options.link.runtime == link::RuntimeLink::Dynamic {
        failure::exit(
            Kind::Usage,
            "`hew run` runs a wasm program with its runtime inside it; \
             --link=dynamic builds a module for a host that supplies the runtime. \
             Use `hew build --link=dynamic` to produce one.",
        );
    }
    if let Err(error) = options
        .node_support
        .validate(target.spec())
        .and_then(|()| link::validate_link_options(target.spec(), &options.link))
    {
        failure::exit(Kind::Usage, error);
    }

    let timeout = a.timeout.as_deref().map(|raw| {
        crate::util::parse_timeout(raw).unwrap_or_else(|e| {
            failure::exit(Kind::Usage, e);
        })
    });

    // No input, or a directory: the manifest names the entry point. Resolution
    // happens before any path reaches the compiler, so a directory is never
    // read as source.
    let resolved = selection
        .select_in(a.input.as_deref(), Scope::Program)
        .and_then(|member| {
            let member = member.and_then(|members| members.into_iter().next());
            package::resolve(
                member.as_deref().or(a.input.as_deref()),
                a.common.dependency_policy(),
            )
        })
        .unwrap_or_else(|failure| failure::exit_with(&failure));
    let input = resolved.source().display().to_string();

    // When --show-stack-hints is set, run the frontend early to collect and
    // print the escape-analysis hints before the program executes. Suppressed
    // under --format=json so program output is not corrupted. The full compile
    // still runs below; this is an intentional double-frontend so the run path
    // does not need to thread hints through the compilation pipeline.
    let json = a.format == args::OutputFormat::Json;
    if a.show_stack_hints && !json {
        let target_spec = target::TargetSpec::from_requested(options.target.as_deref())
            .unwrap_or_else(|e| {
                failure::exit(Kind::Usage, e);
            });
        let frontend_options = compile::frontend_options(&target_spec, &options);
        if let Ok((result, _)) = hew_compile::check_file_with_state(&input, &frontend_options) {
            diagnostic::print_stack_hints(&result.source, &input, &result.stack_hints);
        }
        // A frontend failure here is silently swallowed: the full compile below
        // will surface the same error with proper diagnostic attribution.
    }

    if target.is_wasi() {
        cmd_run_wasi(a, &input, &options, &target, timeout);
    } else {
        cmd_run_native(a, &input, &options, &target, &a.link_libs, timeout);
    }
}

/// `hew run` has no output file, so its `--emit-deps` file names itself as
/// the target: Make reruns the recipe whenever a prerequisite changes.
///
/// Also the last check before the program starts: a request that arrived as
/// the compile finished ends the run here. Either way the build directory is
/// removed before this process exits.
fn write_run_deps(a: &args::RunArgs, artifact: CompiledTempExecutable) -> CompiledTempExecutable {
    if std::env::var_os(watch::RUN_MARKER).is_some_and(|path| !Path::new(&path).exists()) {
        drop(artifact);
        std::process::exit(0);
    }
    if let Some(end) = process::take_pending_interrupt() {
        drop(artifact);
        process::exit_as_program(end);
    }
    if let Some(path) = a.emit_deps.as_deref() {
        let code = write_deps(Some(path), path, &artifact.prerequisites);
        if code != 0 {
            drop(artifact);
            std::process::exit(code);
        }
    }
    artifact
}

fn cmd_run_wasi(
    a: &args::RunArgs,
    input: &str,
    options: &compile::CompileOptions,
    target: &target::ExecutionTarget,
    timeout: Option<std::time::Duration>,
) -> ! {
    let artifact = compile_temp_wasi_module(input, options, target)
        .unwrap_or_else(|channel| std::process::exit(channel.exit_code()));
    let artifact = write_run_deps(a, artifact);

    match wasi_runner::run_module(
        artifact.path(),
        &a.program_args,
        timeout,
        a.deterministic_env().as_deref(),
    ) {
        Ok(wasi_runner::WasiRunOutcome::Exited(status)) => {
            drop(artifact);
            crate::process::exit_as_program(crate::process::ProgramEnd::of(status));
        }
        Ok(wasi_runner::WasiRunOutcome::Timeout) => {
            drop(artifact);
            let formatted =
                timeout.map_or_else(|| "unknown".to_string(), crate::process::format_timeout);
            failure::exit(
                Kind::Command,
                format!("program timed out after {formatted}"),
            );
        }
        Err(e) => {
            drop(artifact);
            failure::exit(
                Kind::Toolchain,
                format!("cannot run {input} under WASI: {e}"),
            );
        }
    }
}

fn cmd_run_native(
    a: &args::RunArgs,
    input: &str,
    options: &compile::CompileOptions,
    target: &target::ExecutionTarget,
    link_libs: &[String],
    timeout: Option<std::time::Duration>,
) -> ! {
    let artifact = compile_temp_run_artifact(input, options, target, a.debug, link_libs)
        .unwrap_or_else(|channel| std::process::exit(channel.exit_code()));
    let artifact = write_run_deps(a, artifact);

    let mut command = std::process::Command::new(artifact.path());
    command.args(&a.program_args);
    // Interactive runs show Hew frames by default. An explicit setting,
    // including `0`, remains authoritative.
    if std::env::var_os("HEW_BACKTRACE").is_none() {
        command.env("HEW_BACKTRACE", "1");
    }
    match a.deterministic_env() {
        Some(config) => command.env("HEW_DETERMINISTIC", config),
        None => command.env_remove("HEW_DETERMINISTIC"),
    };
    if a.profile && std::env::var_os("HEW_PPROF").is_none() {
        command.env("HEW_PPROF", default_profile_endpoint());
    }

    // In the foreground of a terminal the program joins this process group,
    // as `go run`'s does: it stays in the terminal's foreground group, so it
    // can read and write the terminal and receives Ctrl-C and Ctrl-\
    // directly. Otherwise (a pipe, a CI harness, a background job) it gets
    // its own group, which a timeout or termination request cleans as a
    // whole, descendants included.
    let shares_terminal = process::in_terminal_foreground();
    let status =
        match crate::process::run_program_interactive(&mut command, timeout, shares_terminal) {
            Ok(crate::process::ChildWaitOutcome::Exited(status)) => status,
            Ok(crate::process::ChildWaitOutcome::Timeout) => {
                drop(artifact);
                failure::exit(
                    Kind::Command,
                    format!(
                        "program timed out after {}",
                        crate::process::format_timeout(
                            timeout.expect("timeout outcome requires a deadline")
                        )
                    ),
                );
            }
            Err(e) => {
                drop(artifact);
                failure::exit(Kind::Command, format!("cannot run {input}: {e}"));
            }
        };

    drop(artifact);
    crate::process::exit_as_program(crate::process::ProgramEnd::of(status));
}

fn default_profile_endpoint() -> &'static str {
    #[cfg(unix)]
    {
        "auto"
    }
    #[cfg(not(unix))]
    {
        ":6060"
    }
}

fn resolve_run_target(requested: Option<&str>) -> target::ExecutionTarget {
    let target = target::ExecutionTarget::from_requested(requested).unwrap_or_else(|e| {
        failure::exit(Kind::Usage, e);
    });

    // WASI targets execute via wasmtime rather than directly on the host, so
    // they are allowed even though `can_run_on_host` returns false for them.
    if !target.is_wasi() && !target.can_run_on_host() {
        failure::exit(Kind::Usage, target.cross_target_run_error("run"));
    }

    target
}

/// Validate a package's manifest: package identity plus every declared
/// dependency's resolvability. Issues render on stderr as plain diagnostics so
/// stdout stays reserved for the `--format json` diagnostic array.
fn check_manifest(root: &Path) -> Result<(), i32> {
    let issues = match hew_pkg::cli::manifest_issues(root) {
        Ok(issues) => issues,
        Err(message) => {
            return Err(failure::report(&Failure::new(Kind::Command, message)));
        }
    };
    if issues.is_empty() {
        return Ok(());
    }
    for issue in &issues {
        failure::report(&Failure::new(Kind::Manifest, format!("hew.toml: {issue}")));
    }
    Err(1)
}

fn cmd_check(a: &args::CheckArgs) {
    if a.watch {
        watch::rerun_on_change(
            || watched(a.input.as_deref(), &a.members, Scope::Every),
            false,
        );
        return;
    }
    diagnostic_json::set_output_format(a.format);
    // Every diagnostic in the checked file names it as the command line did,
    // including those raised after a loader resolved it to an absolute path.
    if let Some(input) = a.input.as_deref() {
        diagnostic::set_root_input(input);
    }
    run_with_json_diagnostic_flush(|| {
        match a.members.select_in(a.input.as_deref(), Scope::Every) {
            Ok(None) => check_one(a),
            Ok(Some(members)) => check_members(a, &members),
            Err(failure) => failure::report(&failure),
        }
    });
}

fn check_members(a: &args::CheckArgs, members: &[PathBuf]) -> i32 {
    if a.show_costs && a.format.is_json() && members.len() > 1 {
        return failure::report(&Failure::new(
            Kind::Usage,
            "--show-costs --format json reports one package at a time; select it with --package",
        ));
    }
    members::each(members, |member| {
        check_one(&args::CheckArgs {
            input: Some(member.to_path_buf()),
            members: members::MemberArgs::default(),
            ..a.clone()
        })
    })
}

fn check_one(a: &args::CheckArgs) -> i32 {
    let code = cmd_check_run(a);
    if a.explain_cow && diagnostic_json::json_output_active() {
        explain_cow::print_json(&BTreeSet::new(), "", "");
    }
    if a.show_costs && diagnostic_json::json_output_active() {
        let diagnostics = diagnostic_json::take_json_diagnostics_vec();
        diagnostic_json::set_output_format(args::OutputFormat::Text);
        if let Err(error) = cost::print_json(&hew_compile::CostReport::default(), diagnostics) {
            return failure::report(&Failure::new(
                Kind::Command,
                format!("failed to serialize cost report: {error}"),
            ));
        }
    }
    code
}

/// Inspect macro expansions for a source file or position.
fn cmd_expand(args: &args::ExpandArgs) {
    package::require(Path::new(&args.input)).unwrap_or_else(|error| failure::exit_with(&error));
    match hew_compile::run_file_frontend_to_expansion(
        &args.input,
        &hew_compile::FrontendOptions::default(),
    ) {
        Ok(state) => {
            compile::render_frontend_diagnostics(&state.diagnostics);
            let offset = args.at.as_deref().map(|position| {
                let offset = position.split_once(':').and_then(|(line, column)| {
                    let line = line.parse::<usize>().ok()?.checked_sub(1)?;
                    let column = column.parse::<usize>().ok()?.checked_sub(1)?;
                    let lines = hew_analysis::util::compute_line_offsets(&state.source);
                    let start = *lines.get(line)?;
                    let text = state.source[start..].lines().next()?;
                    let byte = text
                        .char_indices()
                        .nth(column)
                        .map(|(byte, _)| byte)
                        .or_else(|| (text.chars().count() == column).then_some(text.len()))?;
                    Some(start + byte)
                });
                offset.unwrap_or_else(|| {
                    let problem = format!(
                        "invalid expansion position `{position}`; \
                         expected LINE:COL within the file"
                    );
                    failure::exit(Kind::Usage, problem);
                })
            });
            let path =
                std::fs::canonicalize(&args.input).unwrap_or_else(|_| args.input.clone().into());
            let Some(view) = hew_analysis::expansion::inspect(&state.program, &path, offset) else {
                failure::exit(Kind::Command, "no macro expansion at this position");
            };
            if args.format.is_json() {
                println!("{}", serde_json::json!(view));
            } else {
                println!("{}", view.text);
            }
        }
        Err(failure) => {
            let channel = compile::render_frontend_diagnostics(&failure.diagnostics);
            if failure.diagnostics.is_empty() {
                failure::report_frontend(&args.input, &failure.message);
            }
            std::process::exit(channel.unwrap_or(DiagChannel::User).exit_code());
        }
    }
}

/// Keep fix refusals on the selected diagnostic output channel.
fn render_fix_refusal(error: &str, json: bool) {
    if json {
        diagnostic_json::push_json_diagnostic(diagnostic_json::coded_message_diagnostic(
            "E_FIX_REFUSED",
            error,
            DiagChannel::User,
        ));
    } else {
        failure::report(&Failure::new(Kind::Usage, error));
    }
}

/// Body of `hew check`. Returns the process exit code; MUST NOT call
/// `std::process::exit` (bypasses the [`JsonDiagnosticFlush`] guard).
fn cmd_check_run(a: &args::CheckArgs) -> i32 {
    // No input, or a directory: the manifest names the entry point. A package
    // is checked manifest-first — an unresolvable dependency or a malformed
    // package identity stops the check before type-checking runs.
    let resolved = match package::resolve(a.input.as_deref(), a.common.dependency_policy()) {
        Ok(resolved) => resolved,
        Err(failure) => {
            return failure::report(&failure);
        }
    };
    if let Some(pkg) = resolved.package() {
        if let Err(code) = check_manifest(&pkg.root) {
            return code;
        }
    }

    let options = a.to_compile_options();
    let target = match target::TargetSpec::from_requested(options.target.as_deref()) {
        Ok(target) => target,
        Err(e) => {
            failure::report(&Failure::new(Kind::Usage, e));
            // Usage/configuration error before any diagnostics — exit 2.
            return 2;
        }
    };
    let mut frontend_options = compile::frontend_options(&target, &options);

    let sources = match CheckSources::select(a, &resolved) {
        Ok(sources) => sources,
        Err(failure) => return failure::report(&failure),
    };
    if sources.rest.is_some() || hew_compile::command::contained() {
        frontend_options.share_std();
    }
    check_sources(a, &frontend_options, sources)
}

/// The files `hew check` starts from: one that was named, or a package's entry
/// followed by the modules nothing checked so far has read.
struct CheckSources {
    first: PathBuf,
    rest: Option<hew_pkg::project::UnreadModules>,
    /// What the closing `OK` line names.
    label: String,
}

impl CheckSources {
    fn select(a: &args::CheckArgs, resolved: &package::Input) -> Result<Self, Failure> {
        let first = resolved.source();
        let Some(package) = resolved.package() else {
            return Ok(Self {
                label: first.display().to_string(),
                first,
                rest: None,
            });
        };
        let label = display_relative_to_cwd(&first).display().to_string();
        let unread = |directory: &Path| {
            hew_pkg::project::UnreadModules::below(directory).map_err(|error| {
                Failure::new(
                    Kind::File,
                    format!("cannot read {}: {error}", directory.display()),
                )
            })
        };
        // A directory inside the package selects the modules in it.
        if let Some(directory) = a
            .input
            .as_deref()
            .filter(|directory| !hew_compile::paths_name_same_file(directory, &package.root))
        {
            let mut rest = unread(directory)?;
            let first = rest.next_unread().ok_or_else(|| {
                Failure::new(
                    Kind::Usage,
                    format!("no modules in {}", directory.display()),
                )
                .help("`hew test` checks tests, examples and benchmarks")
            })?;
            return Ok(Self {
                first,
                rest: Some(rest),
                label: directory.display().to_string(),
            });
        }
        // The cost and copy reports describe one program. A target other than
        // the host gets the program built for it: a module nothing reaches may
        // be written for another one.
        let one_program = a.show_costs || a.explain_cow || a.target.is_some();
        let rest = if one_program {
            None
        } else {
            Some(unread(&package.root)?)
        };
        Ok(Self { first, rest, label })
    }
}

/// Check each source and return the most severe exit status.
fn check_sources(
    a: &args::CheckArgs,
    frontend_options: &hew_compile::FrontendOptions,
    sources: CheckSources,
) -> i32 {
    let CheckSources {
        first,
        mut rest,
        label,
    } = sources;
    let mut reported = HashSet::default();
    let mut worst = 0;
    let mut next = Some(first);
    while let Some(source) = next {
        let (code, inputs) = check_source(a, frontend_options, &source, &mut reported);
        worst = worst.max(code);
        next = rest.as_mut().and_then(|rest| {
            rest.mark_read(inputs.iter().map(PathBuf::as_path));
            rest.mark_read([source.as_path()]);
            rest.next_unread()
        });
    }
    if worst == 0 && a.format != args::OutputFormat::Json {
        hew_compile::errln!("{label}: OK");
    }
    // Clean program (warnings may still be in the array): the guard flushes the
    // collected diagnostics — `[]` when none — and we exit 0.
    worst
}

/// Identifies a diagnostic that two checks both reach through a shared module.
type ReportedDiagnostic = (Option<String>, String, Option<(usize, usize)>, String);

/// Drop the diagnostics that an earlier source already reported.
fn retain_unreported(
    diagnostics: &mut Vec<hew_compile::FrontendDiagnostic>,
    reported: &mut HashSet<ReportedDiagnostic>,
) {
    let fresh = diagnostics
        .iter()
        .map(|diagnostic| {
            (
                diagnostic.filename.clone(),
                diagnostic.code().to_string(),
                diagnostic.span().map(|span| (span.start, span.end)),
                diagnostic.text().to_string(),
            )
        })
        .collect::<Vec<_>>();
    let mut keys = fresh.iter();
    diagnostics.retain(|_| keys.next().is_some_and(|key| !reported.contains(key)));
    reported.extend(fresh);
}

/// Check `source` with everything it imports. Returns the exit status and the
/// files read.
fn check_source(
    a: &args::CheckArgs,
    frontend_options: &hew_compile::FrontendOptions,
    source: &Path,
    reported: &mut HashSet<ReportedDiagnostic>,
) -> (i32, Vec<PathBuf>) {
    let json = a.format == args::OutputFormat::Json;
    let input = source.display().to_string();
    // Only a peer that was named needs telling that its whole module is
    // checked.
    if !json && a.input.as_deref() == Some(source) {
        if let Some(membership) = hew_compile::module_membership(source, frontend_options)
            .filter(hew_types::module_registry::ModuleMembership::checks_as_directory_module)
        {
            hew_compile::errln!(
                "note: {input} belongs to directory module `{}`; checking the entry and all its peers",
                membership.module.dotted()
            );
        }
    }

    let mut checked = hew_compile::check_file_with_state(&input, frontend_options);
    if a.fix {
        let (diagnostics, inputs) = match &checked {
            Ok((result, _)) => (&result.diagnostics, &result.inputs),
            Err(failure) => (&failure.diagnostics, &failure.inputs),
        };
        match fixes::apply(source, frontend_options, diagnostics, inputs, a.dry_run) {
            Ok(changed) if changed > 0 && !a.dry_run => {
                checked = hew_compile::check_file_with_state(&input, frontend_options);
            }
            Ok(_) => {}
            Err(error) => {
                compile::render_frontend_diagnostics(diagnostics);
                render_fix_refusal(&error, json);
                return (1, inputs.iter().map(|input| input.path.clone()).collect());
            }
        }
    }
    let repairable = if json || a.dry_run {
        0
    } else {
        let (diagnostics, inputs) = match &checked {
            Ok((result, _)) => (&result.diagnostics, &result.inputs),
            Err(failure) => (&failure.diagnostics, &failure.inputs),
        };
        fixes::repairable(source, frontend_options, diagnostics, inputs)
    };
    let read = match &checked {
        Ok((result, _)) => &result.inputs,
        Err(failure) => &failure.inputs,
    };
    let read = read.iter().map(|input| input.path.clone()).collect();
    // `--show-costs` and `hew query cow` read the optimized SIR; a plain check verifies once.
    let checks = if a.show_costs || a.explain_cow {
        hew_compile::CheckSet::Build
    } else {
        hew_compile::CheckSet::Check
    };
    let mut outcome =
        finish_checked_program(&input, frontend_options.target.clone(), checked, checks);
    if outcome.retain_unreported(reported) {
        return (1, read);
    }
    let exit_code = render_check_outcome(&outcome, &input, |result| {
        // Stack hints are a human-only diagnostic surface; suppress
        // them under JSON so stdout carries only the structured JSON payload.
        if !json && a.show_stack_hints {
            diagnostic::print_stack_hints(&result.source, &input, &result.stack_hints);
        }
    });
    if repairable > 0 {
        let fixes = if repairable == 1 { "fix" } else { "fixes" };
        let input = hew_pkg::cli::shell_word(&input);
        hew_compile::errln!("help: run `hew fix {input}` to apply {repairable} {fixes}");
    }
    if exit_code != 0 {
        return (exit_code, read);
    }
    if let CheckOutcome::Passed { result, semantics } = outcome {
        if let Some(code) =
            emit_check_reports(a, json, &input, &result.source, semantics.as_deref())
        {
            return (code, read);
        }
    }
    (0, read)
}

fn emit_check_reports(
    a: &args::CheckArgs,
    json: bool,
    input: &str,
    source: &str,
    semantics: Option<&hew_compile::SessionOutput>,
) -> Option<i32> {
    if !(a.show_costs || a.explain_cow) {
        return None;
    }
    let Some(output) = semantics else {
        if a.show_costs && json {
            let diagnostics = diagnostic_json::take_json_diagnostics_vec();
            diagnostic_json::set_output_format(args::OutputFormat::Text);
            if let Err(error) = cost::print_json(&hew_compile::CostReport::default(), diagnostics) {
                return Some(failure::report(&Failure::new(
                    Kind::Command,
                    format!("failed to serialize cost report: {error}"),
                )));
            }
        }
        return None;
    };
    let report = match output.cost_report() {
        Ok(report) => report,
        Err(error) => {
            let code = report_physical_error(&error).exit_code();
            return Some(code);
        }
    };
    if a.explain_cow {
        let module = &output.semantics().module;
        if json {
            explain_cow::print_json(
                &explain_cow::entries(module, &report.boundary_sends),
                input,
                source,
            );
        } else {
            explain_cow::print(
                explain_cow::entries(module, &report.boundary_sends),
                input,
                source,
            );
        }
    }
    if a.show_costs {
        if json {
            let diagnostics = diagnostic_json::take_json_diagnostics_vec();
            diagnostic_json::set_output_format(args::OutputFormat::Text);
            if let Err(error) = cost::print_json(&report, diagnostics) {
                return Some(failure::report(&Failure::new(
                    Kind::Command,
                    format!("failed to serialize cost report: {error}"),
                )));
            }
        } else {
            cost::print_text(&report);
        }
    }
    None
}

fn cmd_debug_attach(pid: u32) {
    let (debugger, debugger_args) =
        debugger::Session::Attach(pid)
            .resolve()
            .unwrap_or_else(|message| {
                failure::exit(Kind::Toolchain, message);
            });
    eprintln!("Attaching {debugger} to process {pid}...");
    exit_after_debugger_run(&debugger, &debugger_args, None);
}

fn cmd_debug(a: &args::DebugArgs) {
    let input = a
        .input
        .as_ref()
        .expect("clap requires an input without a subcommand")
        .display()
        .to_string();
    if let Err(error) = package::prepare(Some(Path::new(&input)), a.common.dependency_policy()) {
        failure::exit_with(&error);
    }
    let options = a.to_compile_options();
    let target = resolve_debug_target(options.target.as_deref());
    if a.print_config {
        print_debug_config(a, &input, &options, &target);
        return;
    }
    let artifact = compile_temp_debug_artifact(&input, &options, &target, &a.link_libs)
        .unwrap_or_else(|channel| std::process::exit(channel.exit_code()));
    if let Some(end) = process::take_pending_interrupt() {
        drop(artifact);
        process::exit_as_program(end);
    }
    let (debugger, debugger_args) =
        match debugger::Session::Launch(artifact.path(), &a.program_args).resolve() {
            Ok(invocation) => invocation,
            Err(message) => {
                drop(artifact);
                failure::exit(Kind::Toolchain, message);
            }
        };

    eprintln!("Launching {debugger} with debug build of {input}...");
    exit_after_debugger_run(&debugger, &debugger_args, Some(artifact));
}

/// Build a durable executable for an external editor and print its launch
/// configuration. A temporary executable would disappear as soon as this
/// command exits, before the editor can start it.
fn print_debug_config(
    args: &args::DebugArgs,
    input: &str,
    options: &compile::CompileOptions,
    target: &target::ExecutionTarget,
) {
    use std::hash::{Hash, Hasher};
    let cwd = std::env::current_dir().unwrap_or_else(|error| {
        failure::exit(
            Kind::File,
            format!("cannot find the current directory: {error}"),
        );
    });
    let directory = cwd.join("target").join("hew-debug");
    if let Err(error) = std::fs::create_dir_all(&directory) {
        failure::exit(
            Kind::File,
            format!("cannot create {}: {error}", directory.display()),
        );
    }
    let source_input = args.input.as_ref().expect("debug config requires an input");
    let stem = source_input
        .file_stem()
        .unwrap_or_else(|| std::ffi::OsStr::new("hew"));
    // Distinguish identically named files in different directories without
    // placing an absolute source path below the output directory.
    let source = if source_input.is_absolute() {
        source_input.clone()
    } else {
        cwd.join(source_input)
    };
    let mut identity = std::collections::hash_map::DefaultHasher::new();
    source.hash(&mut identity);
    let name = format!("{}-{:016x}", stem.to_string_lossy(), identity.finish());
    let output = target.executable_path(&directory, &name);
    let spec =
        target::TargetSpec::from_requested(options.target.as_deref()).unwrap_or_else(|error| {
            failure::exit(Kind::Usage, error);
        });
    compile_build_binary(
        Path::new(input),
        &output,
        &spec,
        true,
        hew_codegen_rs::OptLevel::O0,
        false,
        &args.link_libs,
        options,
    )
    .unwrap_or_else(|channel| std::process::exit(channel.exit_code()));
    let program = output.to_string_lossy();
    let cwd = cwd.to_string_lossy();
    let config = if cfg!(target_os = "windows") {
        serde_json::json!({"name": "Debug Hew", "type": "cppvsdbg", "request": "launch",
            "program": program, "args": args.program_args, "cwd": cwd})
    } else if cfg!(target_os = "macos") {
        let helper = find_debug_script("hew_lldb.py").map(|script| {
            format!(
                "command script import {}",
                debugger::quoted_argument(&script)
            )
        });
        serde_json::json!({"name": "Debug Hew", "type": "lldb", "request": "launch",
            "program": program, "args": args.program_args, "cwd": cwd,
            "initCommands": Vec::from_iter(helper),
            "preRunCommands": ["breakpoint set --name hew_fault_raise"]})
    } else {
        // These run before the adapter names the program, so the breakpoint
        // has to wait for its symbols (`-f`).
        let mut setup = vec!["-gdb-set auto-load python-scripts off".to_owned()];
        if let Some(script) = find_debug_script("hew-gdb.py") {
            if let Some(command) = gdb_source_command(&script) {
                setup.push(command);
            }
        }
        setup.extend(
            [
                "-enable-pretty-printing",
                "-break-insert -f hew_fault_raise",
            ]
            .map(str::to_owned),
        );
        let setup: Vec<_> = setup
            .into_iter()
            .map(|text| serde_json::json!({ "text": text }))
            .collect();
        serde_json::json!({"name": "Debug Hew", "type": "cppdbg", "request": "launch",
            "program": program, "args": args.program_args, "cwd": cwd, "MIMode": "gdb",
            "setupCommands": setup})
    };
    println!("{config}");
}

fn gdb_source_command(script: &str) -> Option<String> {
    if script.is_empty() || script.contains(['\r', '\n', '\0']) {
        return None;
    }
    // GDB's `source` command reads the rest of the line as a literal path
    // (double quotes would be treated as part of the filename), but treats
    // leading `-s`/`-v` flags or leading whitespace specially.
    let path = if script.starts_with('-') || script.starts_with(char::is_whitespace) {
        format!("./{script}")
    } else {
        script.to_owned()
    };
    Some(format!(
        "-interpreter-exec console {}",
        debugger::quoted_argument(&format!("source {path}"))
    ))
}

fn resolve_debug_target(requested: Option<&str>) -> target::ExecutionTarget {
    let target = target::ExecutionTarget::from_requested(requested).unwrap_or_else(|e| {
        failure::exit(Kind::Usage, e);
    });

    if !target.can_run_on_host() {
        failure::exit(Kind::Usage, target.cross_target_run_error("debug"));
    }

    target
}

fn exit_after_debugger_run(
    debugger: &str,
    debugger_args: &[String],
    artifact: Option<CompiledTempExecutable>,
) -> ! {
    // The debugger shares the terminal and owns Ctrl-C (it interrupts the
    // debuggee). This runner outlives those interrupts so it can remove the
    // temporary build after the debugger exits.
    #[cfg(unix)]
    let signals = crate::signal::RunSignals::install();
    #[cfg(windows)]
    let console = crate::process::ConsoleInterrupts::install();
    let status = std::process::Command::new(debugger)
        .args(debugger_args)
        .status();
    #[cfg(unix)]
    drop(signals);
    #[cfg(windows)]
    drop(console);
    drop(artifact);

    match status {
        Ok(status) => std::process::exit(status.code().unwrap_or(1)),
        Err(e) => {
            failure::exit(Kind::Toolchain, format!("cannot launch {debugger}: {e}"));
        }
    }
}

fn which_exists(name: &str) -> bool {
    std::process::Command::new(name)
        .arg("--version")
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .status()
        .is_ok_and(|s| s.success())
}

fn find_debug_script(name: &str) -> Option<String> {
    link::debug_script_dir()
        .map(|dir| dir.join(name))
        .filter(|script| script.is_file())
        .map(|script| script.display().to_string())
}

fn cmd_fmt(a: &args::FmtArgs) {
    if a.stdin {
        let mut source = String::new();
        if let Err(e) = std::io::stdin().read_to_string(&mut source) {
            failure::exit(Kind::File, format!("cannot read stdin: {e}"));
        }

        let formatted = if hew_pkg::generate::is_generated(&source) {
            source.clone()
        } else {
            format_for_display("<stdin>", &source).unwrap_or_else(|| {
                std::process::exit(1);
            })
        };

        if a.check {
            if formatted != source {
                eprintln!("<stdin>: needs formatting");
                std::process::exit(1);
            }
            return;
        }

        if let Err(e) = std::io::stdout().write_all(formatted.as_bytes()) {
            failure::exit(Kind::File, format!("cannot write output: {e}"));
        }
        return;
    }

    let inputs = paths_or_package(&a.files);
    let files = match format_input_files(&inputs) {
        Ok(files) => files,
        Err(error) => {
            failure::exit(Kind::Usage, error);
        }
    };

    let mut status = 0;
    let mut needs_formatting = false;
    let formatted_files = format_files_parallel(&files);

    for outcome in formatted_files {
        match outcome {
            FormatFileOutcome::Skip => {}
            FormatFileOutcome::ReadError { file, error } => {
                status = status.max(failure::report(&Failure::new(
                    Kind::File,
                    format!("cannot read {file}: {error}"),
                )));
            }
            FormatFileOutcome::ParseError {
                file,
                source,
                errors,
            } => {
                diagnostic::render_parse_diagnostics(&source, &file, &errors);
                status = status.max(1);
            }
            FormatFileOutcome::Refused { file, error } => {
                status = status.max(failure::report(&Failure::new(
                    Kind::Command,
                    format!("{file}: formatter refused to rewrite the file: {error}"),
                )));
            }
            FormatFileOutcome::Formatted {
                path,
                file,
                source,
                formatted,
            } => {
                if a.check {
                    if formatted != source {
                        eprintln!("{file}: needs formatting");
                        needs_formatting = true;
                    }
                } else if formatted != source {
                    if let Err(e) = replace_file(path, &formatted) {
                        status = status.max(failure::report(&Failure::new(
                            Kind::File,
                            format!("cannot write {file}: {e}"),
                        )));
                    } else {
                        eprintln!("Formatted {file}");
                    }
                }
            }
        }
    }

    if needs_formatting {
        status = status.max(1);
    }
    if status != 0 {
        std::process::exit(status);
    }
}

enum FormatFileOutcome<'a> {
    Skip,
    ReadError {
        file: String,
        error: std::io::Error,
    },
    ParseError {
        file: String,
        source: String,
        errors: Vec<hew_parser::ParseError>,
    },
    Refused {
        file: String,
        error: String,
    },
    Formatted {
        path: &'a Path,
        file: String,
        source: String,
        formatted: String,
    },
}

fn check_one_format_file(file_path: &Path) -> FormatFileOutcome<'_> {
    let file = file_path.display().to_string();
    let source = match std::fs::read_to_string(file_path) {
        Ok(s) => s,
        Err(error) => return FormatFileOutcome::ReadError { file, error },
    };
    if hew_pkg::generate::is_generated(&source) {
        return FormatFileOutcome::Skip;
    }
    let result = hew_parser::parse(&source);
    let is_fatal = result
        .errors
        .iter()
        .any(|e| matches!(e.severity, hew_parser::Severity::Error));
    if is_fatal {
        return FormatFileOutcome::ParseError {
            file,
            source,
            errors: result.errors,
        };
    }
    match hew_parser::fmt::format_checked(&source, &result.program) {
        Ok(formatted) => FormatFileOutcome::Formatted {
            path: file_path,
            file,
            source,
            formatted,
        },
        Err(e) => FormatFileOutcome::Refused {
            file,
            error: e.to_string(),
        },
    }
}

fn format_files_parallel(files: &[PathBuf]) -> Vec<FormatFileOutcome<'_>> {
    if files.len() <= 1 {
        return files.iter().map(|p| check_one_format_file(p)).collect();
    }
    let workers = std::thread::available_parallelism()
        .map_or(1, std::num::NonZeroUsize::get)
        .min(files.len());
    let next = std::sync::atomic::AtomicUsize::new(0);
    let mut results: Vec<Option<FormatFileOutcome<'_>>> = (0..files.len()).map(|_| None).collect();
    let chunks = std::thread::scope(|scope| {
        let mut handles = Vec::with_capacity(workers);
        for _ in 0..workers {
            handles.push(scope.spawn(|| {
                let mut local = Vec::new();
                loop {
                    let idx = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                    let Some(path) = files.get(idx) else {
                        break;
                    };
                    local.push((idx, check_one_format_file(path)));
                }
                local
            }));
        }
        handles
            .into_iter()
            .map(|h| h.join().expect("format worker panicked"))
            .collect::<Vec<_>>()
    });
    for local in chunks {
        for (idx, outcome) in local {
            results[idx] = Some(outcome);
        }
    }
    results
        .into_iter()
        .map(|o| o.expect("all slots filled"))
        .collect()
}

/// With no explicit paths, format or document the enclosing package. Keep
/// paths relative at its root so messages name files the way the user would.
fn paths_or_package(paths: &[PathBuf]) -> Vec<PathBuf> {
    if !paths.is_empty() {
        return paths.to_vec();
    }
    let root = hew_pkg::cli::package_root_or_exit();
    vec![match std::env::current_dir() {
        Ok(cwd) if cwd == root => PathBuf::from("."),
        _ => root,
    }]
}

/// Expand explicit formatter inputs into a stable source list.
///
/// A directory is a project input: every regular `.hew` file below it is
/// included except package metadata/build directories. Explicit files remain
/// under the caller's control even when they live below an excluded directory.
fn format_input_files(inputs: &[PathBuf]) -> Result<Vec<PathBuf>, String> {
    let mut files_by_identity = std::collections::BTreeMap::new();

    for input in inputs {
        let metadata = std::fs::metadata(input).map_err(|error| {
            if error.kind() == std::io::ErrorKind::NotFound {
                format!("format input `{}` does not exist", input.display())
            } else {
                format!("cannot inspect format input `{}`: {error}", input.display())
            }
        })?;

        if metadata.is_file() {
            insert_format_file(&mut files_by_identity, input.clone())?;
            continue;
        }
        if !metadata.is_dir() {
            return Err(format!(
                "format input `{}` is not a regular file or directory",
                input.display()
            ));
        }

        let mut discovered = Vec::new();
        collect_format_directory(input, &mut discovered)?;
        if discovered.is_empty() {
            return Err(format!(
                "format directory `{}` contains no .hew source files",
                input.display()
            ));
        }
        for path in discovered {
            insert_format_file(&mut files_by_identity, path)?;
        }
    }

    let mut files: Vec<_> = files_by_identity.into_values().collect();
    files.sort();
    Ok(files)
}

fn insert_format_file(
    files_by_identity: &mut std::collections::BTreeMap<PathBuf, PathBuf>,
    path: PathBuf,
) -> Result<(), String> {
    let identity = std::fs::canonicalize(&path)
        .map_err(|error| format!("cannot resolve format path `{}`: {error}", path.display()))?;
    files_by_identity.entry(identity).or_insert(path);
    Ok(())
}

fn skip_format_directory(path: &Path) -> bool {
    path.file_name()
        .and_then(|name| name.to_str())
        .is_some_and(|name| name.starts_with('.') || matches!(name, "target" | "node_modules"))
}

fn collect_format_directory(dir: &Path, files: &mut Vec<PathBuf>) -> Result<(), String> {
    let entries = std::fs::read_dir(dir)
        .map_err(|error| format!("cannot read format directory `{}`: {error}", dir.display()))?;

    for entry in entries {
        let entry = entry.map_err(|error| {
            format!(
                "cannot read an entry in format directory `{}`: {error}",
                dir.display()
            )
        })?;
        let path = entry.path();
        let file_type = entry
            .file_type()
            .map_err(|error| format!("cannot inspect format path `{}`: {error}", path.display()))?;

        if file_type.is_dir() {
            if !skip_format_directory(&path) {
                collect_format_directory(&path, files)?;
            }
        } else if file_type.is_file()
            && path.extension().is_some_and(|extension| extension == "hew")
        {
            files.push(path);
        }
    }

    Ok(())
}

/// The apply phase rereads every planned file; any file whose bytes differ
/// from the ones the plan was built from stops the whole run before a write.
fn stale_source_inputs(changed: &[(&PathBuf, Vec<u8>, String)]) -> Vec<String> {
    changed
        .iter()
        .filter(|(file, original, _)| std::fs::read(file).ok().as_ref() != Some(original))
        .map(|(file, _, _)| file.display().to_string())
        .collect::<Vec<_>>()
}

/// Write each changed file in order. An I/O failure stops at that file and
/// names the files already updated and those still to do.
fn write_source_changes(changed: &[(&PathBuf, Vec<u8>, String)], action: &str) -> Result<(), ()> {
    for (index, (file, _, updated)) in changed.iter().enumerate() {
        if let Err(error) = replace_file(file, updated) {
            failure::report(&Failure::new(
                Kind::File,
                format!("cannot write {}: {error}", file.display()),
            ));
            let names = |files: &[(&PathBuf, Vec<u8>, String)]| {
                files
                    .iter()
                    .map(|(file, _, _)| file.display().to_string())
                    .collect::<Vec<_>>()
            };
            eprintln!(
                "updated before the failure: {}",
                list_or_none(&names(&changed[..index]))
            );
            eprintln!("not updated: {}", list_or_none(&names(&changed[index..])));
            eprintln!(
                "fix the cause and run the command again; updated files are left as they are"
            );
            return Err(());
        }
        eprintln!("{action} {}", file.display());
    }
    Ok(())
}

fn list_or_none(files: &[String]) -> String {
    if files.is_empty() {
        "none".to_string()
    } else {
        files.join(", ")
    }
}

/// Replace `path` with `contents` through a temporary file beside the file it
/// names, so a failed write never leaves a truncated source. The file keeps
/// its permissions, and a symbolic link keeps pointing at the rewritten file.
///
/// A file that can't be replaced is written in place: one with other hard
/// links, one in a directory that takes no new files, or a mount point.
fn replace_file(path: &Path, contents: &str) -> std::io::Result<()> {
    let target = std::fs::canonicalize(path)?;
    // Renaming over a read-only file would succeed, so ask for write access.
    let metadata = std::fs::OpenOptions::new()
        .write(true)
        .open(&target)?
        .metadata()?;
    if !has_other_links(&metadata) && replace_through_rename(&target, contents, &metadata).is_ok() {
        return Ok(());
    }
    std::fs::write(&target, contents)
}

fn replace_through_rename(
    target: &Path,
    contents: &str,
    metadata: &std::fs::Metadata,
) -> std::io::Result<()> {
    let directory = target.parent().unwrap_or_else(|| Path::new("."));
    let mut staged = tempfile::NamedTempFile::new_in(directory)?;
    staged.write_all(contents.as_bytes())?;
    staged.as_file().set_permissions(metadata.permissions())?;
    staged.persist(target).map_err(|error| error.error)?;
    Ok(())
}

#[cfg(unix)]
fn has_other_links(metadata: &std::fs::Metadata) -> bool {
    use std::os::unix::fs::MetadataExt;
    metadata.nlink() > 1
}

#[cfg(not(unix))]
fn has_other_links(_metadata: &std::fs::Metadata) -> bool {
    false
}

fn format_for_display(input_name: &str, source: &str) -> Option<String> {
    let result = hew_parser::parse(source);
    let is_fatal = result
        .errors
        .iter()
        .any(|e| matches!(e.severity, hew_parser::Severity::Error));
    if is_fatal {
        diagnostic::render_parse_diagnostics(source, input_name, &result.errors);
        return None;
    }

    match hew_parser::fmt::format_checked(source, &result.program) {
        Ok(formatted) => Some(formatted),
        Err(e) => {
            failure::report(&Failure::new(
                Kind::Command,
                format!("{input_name}: formatter refused to rewrite the file: {e}"),
            ));
            None
        }
    }
}

/// `hew init` — the single, manifest-first project scaffold.
///
/// Creates `hew.toml`, the template source file, and a merged `.gitignore` in
/// the target directory (created when a NAME is given). Never destructive by
/// construction: an existing `hew.toml` is a hard error, existing source files
/// are skipped, and `.gitignore` entries are merged — there is no overwrite
/// mode at all.
fn cmd_init(a: &args::InitArgs) {
    let project_dir = PathBuf::from(a.name.as_deref().unwrap_or("."));
    let template = if a.lib {
        hew_pkg::manifest::ManifestTemplate::Lib
    } else if a.actor {
        hew_pkg::manifest::ManifestTemplate::Actor
    } else {
        hew_pkg::manifest::ManifestTemplate::Bin
    };

    hew_pkg::cli::run_init(&project_dir, template);
}

/// `hew new <name>`: create `<name>/`, scaffold it exactly as `hew init`
/// would (sharing `hew_pkg::cli::run_init`'s template table — no second
/// scaffold writer), then `git init -q` unless the new directory already
/// sits inside a repository. `hew init` never touches git; this is the only
/// site that runs `git init`.
fn cmd_new(a: &args::NewArgs) {
    let project_dir = PathBuf::from(&a.name);
    let template = if a.lib {
        hew_pkg::manifest::ManifestTemplate::Lib
    } else if a.actor {
        hew_pkg::manifest::ManifestTemplate::Actor
    } else {
        hew_pkg::manifest::ManifestTemplate::Bin
    };

    hew_pkg::cli::run_init(&project_dir, template);

    let already_in_repo = std::process::Command::new("git")
        .args(["rev-parse", "--show-toplevel"])
        .current_dir(&project_dir)
        .output()
        .is_ok_and(|output| output.status.success());
    if already_in_repo {
        return;
    }
    match std::process::Command::new("git")
        .args(["init", "-q"])
        .current_dir(&project_dir)
        .status()
    {
        Ok(status) if status.success() => {}
        Ok(status) => eprintln!(
            "hew new: warning: git init exited {} (skipping)",
            status.code().unwrap_or(-1)
        ),
        // Hew needs no git, and the container image has none.
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => eprintln!("hew new: warning: could not run git init: {e}"),
    }
}

fn cmd_completions(a: &args::CompletionsArgs) {
    use clap::CommandFactory;
    use clap_complete::{generate, Shell};

    let mut cmd = Cli::command();
    let shell = match a.shell {
        args::ShellChoice::Bash => Shell::Bash,
        args::ShellChoice::Zsh => Shell::Zsh,
        args::ShellChoice::Fish => Shell::Fish,
        args::ShellChoice::PowerShell => Shell::PowerShell,
    };
    generate(shell, &mut cmd, "hew", &mut std::io::stdout());
}

fn cmd_version(args: args::VersionArgs) {
    println!("hew {}", hew_compile::VERSION);
    if args.verbose {
        // The identity a symbol store or debugger matches the shipped
        // `hew.debug`, `hew.dSYM` or `hew.pdb` against.
        match std::env::current_exe()
            .ok()
            .and_then(|exe| link::binary_identity(&exe))
        {
            Some(identity) => println!("{identity}"),
            None => println!("build identity unavailable"),
        }
    }
}

/// `hew env`: print the resolved package-manager environment, one
/// `NAME=value` line per variable, `(default)` appended when the variable
/// itself is unset and a compiled-in default is in effect. With
/// `--link-args`, print the host's runtime link arguments instead.
fn cmd_env(args: args::EnvArgs) {
    if args.link_args {
        match link::host_link_args() {
            Ok(link_args) => println!(
                "{}",
                link_args
                    .iter()
                    .map(|arg| hew_pkg::cli::portable_shell_word(arg))
                    .collect::<Vec<_>>()
                    .join(" ")
            ),
            Err(error) => {
                eprintln!("hew: {error}");
                std::process::exit(1);
            }
        }
        return;
    }
    let hew_home = hew_pkg::config::hew_home();
    let hew_home_set = std::env::var("HEW_HOME").is_ok();
    println!(
        "HEW_HOME={}{}",
        hew_home.display(),
        if hew_home_set { "" } else { " (default)" }
    );

    let registry = hew_pkg::config::discover_registry();
    let registry_set = std::env::var("HEW_REGISTRY").is_ok();
    println!(
        "HEW_REGISTRY={}{}",
        registry.api,
        if registry_set { "" } else { " (default)" }
    );

    let cache = program_cache::directory();
    println!(
        "{}={}{}",
        program_cache::VARIABLE,
        cache
            .as_deref()
            .and_then(Path::parent)
            .map_or_else(|| "off".into(), |path| path.display().to_string()),
        if std::env::var_os(program_cache::VARIABLE).is_some() {
            ""
        } else {
            " (default)"
        }
    );

    // The C driver is probed at link time, so there is no resolved default
    // to report here.
    match std::env::var("HEW_CC") {
        Ok(value) => println!("HEW_CC={value}"),
        Err(_) => println!("HEW_CC= (default)"),
    }
}

// ---------------------------------------------------------------------------
// Linked command libraries
// ---------------------------------------------------------------------------

fn cmd_observe(a: &args::ObserveArgs) {
    let shown = match a.program.as_deref() {
        None if a.package.is_some() || !a.program_args.is_empty() => observe::run(a, None),
        None => match hew_observe::run(&a.options, observe::startable_package().as_deref()) {
            Ok(hew_observe::Outcome::StartPackage) => observe::run(a, None),
            Ok(hew_observe::Outcome::Closed) => Ok(()),
            Err(error) => Err(error),
        },
        Some(path)
            if path
                .extension()
                .is_some_and(|extension| extension == "json") =>
        {
            hew_observe::run_recorded(&a.options, path)
        }
        Some(path) => observe::run(a, Some(path)),
    };
    if let Err(error) = shown {
        failure::exit(Kind::Command, error);
    }
}

fn cmd_lsp(options: &args::LspArgs) {
    if let Err(error) = hew_lsp::run(options) {
        failure::exit(Kind::Command, error);
    }
}

// ---------------------------------------------------------------------------
// Helper utilities
// ---------------------------------------------------------------------------

#[cfg(test)]
mod json_diagnostic_flush_tests {
    fn extract_fn_body<'a>(source: &'a str, fn_name: &str) -> &'a str {
        let marker = format!("fn {fn_name}(");
        let start = source
            .find(&marker)
            .unwrap_or_else(|| panic!("missing function `{fn_name}` in hew-cli/src/lib.rs"));
        let rest = &source[start..];
        let open_offset = rest
            .find('{')
            .unwrap_or_else(|| panic!("missing opening brace for `{fn_name}`"));
        let mut depth = 0usize;
        for (offset, ch) in rest[open_offset..].char_indices() {
            match ch {
                '{' => depth += 1,
                '}' => {
                    depth -= 1;
                    if depth == 0 {
                        return &rest[open_offset..=open_offset + offset];
                    }
                }
                _ => {}
            }
        }
        panic!("unterminated function body for `{fn_name}`");
    }

    fn body_calls_process_exit(body: &str) -> bool {
        body.lines().any(|line| {
            let code = line.split("//").next().unwrap_or("");
            code.contains("process::exit") || code.contains("exit_as_program")
        })
    }

    #[test]
    fn guarded_command_runners_never_bypass_json_diagnostic_flush() {
        let source = include_str!("lib.rs");
        for fn_name in ["cmd_build_run", "cmd_compile_run", "cmd_check_run"] {
            let body = extract_fn_body(source, fn_name);
            assert!(
                !body_calls_process_exit(body),
                "`{fn_name}` runs under JsonDiagnosticFlush and must return an exit code instead \
                 of calling process::exit"
            );
        }

        // Negative control: verify the detector catches an unguarded exit call.
        assert!(body_calls_process_exit(
            "fn bad() -> i32 {\n    std::process::exit(1);\n}"
        ));
    }

    #[test]
    fn render_state_guard_restores_format_buffers_and_capture_on_drop_and_unwind() {
        use super::{args, diagnostic, diagnostic_json, DiagChannel, RenderStateGuard};

        let outer = RenderStateGuard::enter(args::OutputFormat::Json, true);
        diagnostic_json::push_json_diagnostic(diagnostic_json::coded_message_diagnostic(
            "E_OUTER",
            "outer json",
            DiagChannel::User,
        ));
        diagnostic::emit_plain_diagnostic_line("outer text");

        {
            let inner = RenderStateGuard::enter(args::OutputFormat::Text, true);
            assert!(!diagnostic_json::json_output_active());
            diagnostic::emit_plain_diagnostic_line("inner text");
            assert_eq!(inner.finish_text(), "inner text\n");
        }

        assert!(diagnostic_json::json_output_active());
        let unwind = std::panic::catch_unwind(|| {
            let _panicking = RenderStateGuard::enter(args::OutputFormat::Text, false);
            assert!(!diagnostic_json::json_output_active());
            panic!("simulated render panic");
        });
        assert!(unwind.is_err());

        assert!(diagnostic_json::json_output_active());
        let outer_text = diagnostic::finish_diagnostic_capture();
        assert_eq!(outer_text, "outer text\n");
        let outer_json = outer.finish_json();
        assert!(outer_json.contains("E_OUTER"), "{outer_json}");
        assert!(!diagnostic_json::json_output_active());
    }
}

#[cfg(test)]
mod intermediate_dir_tests {
    /// Concurrent builds of one output never meet in one directory.
    #[test]
    fn builds_of_one_output_get_their_own_directories() {
        let parent = tempfile::tempdir().unwrap();
        let output = parent.path().join("target").join("program");
        let first = super::intermediate_dir(&output).unwrap();
        let second = super::intermediate_dir(&output).unwrap();
        assert_ne!(first.path(), second.path());
        for dir in [&first, &second] {
            assert_eq!(dir.path().parent(), output.parent());
        }
        let first_path = first.path().to_path_buf();
        drop(first);
        assert!(!first_path.exists());
        assert!(second.path().is_dir());
    }
}

#[cfg(test)]
mod hardening_tests {
    #[test]
    fn gdb_source_command_guards_control_chars_and_leading_flags() {
        assert_eq!(super::gdb_source_command(""), None);
        assert_eq!(super::gdb_source_command("/tmp/hew-gdb.py\nshell id"), None);
        assert_eq!(super::gdb_source_command("/tmp/hew-gdb.py\rshell id"), None);
        assert_eq!(super::gdb_source_command("/tmp/hew-gdb.py\0"), None);
        assert_eq!(
            super::gdb_source_command("-v/hew-gdb.py").as_deref(),
            Some("-interpreter-exec console \"source ./-v/hew-gdb.py\"")
        );
        assert_eq!(
            super::gdb_source_command(" dir/hew-gdb.py").as_deref(),
            Some("-interpreter-exec console \"source ./ dir/hew-gdb.py\"")
        );
        assert_eq!(
            super::gdb_source_command("/opt/my \"hew\"/hew-gdb.py").as_deref(),
            Some("-interpreter-exec console \"source /opt/my \\\"hew\\\"/hew-gdb.py\"")
        );
    }

    #[test]
    fn replace_file_rewrites_atomically_and_preserves_permissions() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("sample.hew");
        std::fs::write(&file, "fn main() {}\n").unwrap();
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            std::fs::set_permissions(&file, std::fs::Permissions::from_mode(0o640)).unwrap();
        }

        super::replace_file(&file, "fn main() {\n    println(1);\n}\n").unwrap();
        assert_eq!(
            std::fs::read_to_string(&file).unwrap(),
            "fn main() {\n    println(1);\n}\n"
        );
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = std::fs::metadata(&file).unwrap().permissions().mode() & 0o777;
            assert_eq!(mode, 0o640);
        }
        let entries: Vec<_> = std::fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(entries.len(), 1);
    }

    #[cfg(unix)]
    #[test]
    fn replace_file_keeps_hard_links_together() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("sample.hew");
        let link = dir.path().join("link.hew");
        std::fs::write(&file, "old").unwrap();
        std::fs::hard_link(&file, &link).unwrap();

        super::replace_file(&file, "new").unwrap();
        assert_eq!(std::fs::read_to_string(&link).unwrap(), "new");
    }

    #[cfg(unix)]
    #[test]
    fn replace_file_writes_in_a_directory_that_takes_no_new_files() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("sample.hew");
        std::fs::write(&file, "old").unwrap();
        let mode = |mode| std::fs::Permissions::from_mode(mode);
        std::fs::set_permissions(dir.path(), mode(0o555)).unwrap();
        let written = super::replace_file(&file, "new");
        std::fs::set_permissions(dir.path(), mode(0o755)).unwrap();

        written.unwrap();
        assert_eq!(std::fs::read_to_string(&file).unwrap(), "new");
    }
}
