//! `hew` — the Hew programming language compiler driver.
//!
//! ```text
//! hew run [file.hew|DIR] [-- args...]
//!                                  # Compile and run a package or explicit file
//! hew debug file.hew [-- args...]  # Build a native program and launch a debugger
//! hew check [file.hew|DIR]          # Type-check a package or explicit file
//! hew build [file.hew|DIR]          # Build a package or explicit file
//! hew watch file_or_dir [options]  # Watch for changes and re-check
//! hew eval                         # Interactive eval with the native compiler
//! hew eval "<expression>"          # Evaluate with the native compiler
//! hew eval -f file.hew             # Evaluate a file with the native compiler
//! hew wire check file.hew --against baseline.hew
//!                                  # Validate wire compatibility
//! hew fmt file.hew                 # Format source file in-place
//! hew fmt .                        # Format a project recursively
//! hew fmt --stdin < file.hew       # Format source from stdin to stdout
//! hew fmt --check file.hew         # Check formatting (CI mode)
//! hew init [name] [--lib|--actor]  # Scaffold a manifest-first project (hew.toml + source)
//! hew add <pkg> / hew install / …  # Package-manager commands (see hew --help)
//! hew tool compile file.hew        # Inspect compiler stages or emit native or WebAssembly artefacts
//! hew tool playground-verify       # Verify runnable playground examples
//! hew completions <shell>          # Print shell completion script
//! hew version                      # Print version info
//! hew observe [args...]             # Launch the TUI actor observer
//! hew lsp [args...]                 # Start the language server
//! ```

mod args;
mod compile;
mod depfile;
mod diagnostic;
mod diagnostic_json;
mod doc;
mod eval;
mod explain_cow;
mod fixes;
#[cfg(feature = "fuzzing")]
pub mod fuzzing;
mod generate;
mod help;
mod host;
mod host_text;
mod inspection;
mod link;
mod live;
mod machine;
mod migrate_checks;
mod migrate_fails;
mod migrate_variants;
mod native_link;
mod node;
mod package;
mod platform;
mod playground;
mod process;
mod router;
mod run_temp;
#[cfg(unix)]
mod signal;
mod source_paths;
mod symbolize;
mod target;
mod test_runner;
mod toolchain_hint;
mod util;
mod wasi_runner;
mod watch;
mod wire;

use std::io::{Read, Write};
use std::path::{Path, PathBuf};

use args::Cli;
use hew_types::error::DiagChannel;

pub(crate) use hew_compile::COMPILER_STACK_SIZE;

/// Run the `hew` command line with the process arguments.
///
/// # Panics
///
/// Panics when the main compiler thread cannot be spawned, and resumes any
/// panic that thread raises.
pub fn main() {
    // Spawn the real entry point on a thread with a large stack so deeply
    // nested ASTs (e.g. thousands of chained binary operators) don't cause
    // a stack overflow in the parser, type checker, or serializer.
    // A closed output pipe must not be able to abort the compiler. Rust
    // installs SIG_IGN for SIGPIPE before `main`, so a write to a pipe whose
    // reader has gone away returns EPIPE and the print macros panic on it —
    // and this workspace builds with `panic = "abort"`, so that panic is a
    // SIGABRT. `hew check f.hew 2>&1 | head -3` (what the stdlib ratchet does
    // when it reports a failure) then exits 134 with a core dump instead of
    // printing the three lines its consumer asked for. Restoring the default
    // disposition here, once, before any output is produced, covers every
    // subcommand and every write site rather than one stream at a time.
    #[cfg(unix)]
    {
        signal::reset_sigpipe_to_default();
    }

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
        std::process::exit(code);
    }
}

fn lower_program_to_semantics(
    program: &hew_parser::ast::Program,
    tco: &hew_types::TypeCheckOutput,
    sources: &hew_compile::SourceSnapshot,
    target: &target::TargetSpec,
    checks: hew_compile::CheckSet,
) -> Result<hew_compile::SessionOutput, DiagChannel> {
    let mut session = hew_compile::Session::new(
        session_target(target),
        hew_compile::DiagnosticPolicy::default(),
    );
    session.checks = checks;
    session
        .lower_program(program, tco)
        .map_err(|error| render_session_error(error, sources))
}

fn render_session_error(
    error: hew_compile::SessionError,
    sources: &hew_compile::SourceSnapshot,
) -> DiagChannel {
    match error {
        hew_compile::SessionError::Hir(diagnostics) => {
            let diagnostics = hew_compile::hir_diagnostics_to_frontend(diagnostics, sources);
            compile::render_frontend_diagnostics(&diagnostics).unwrap_or(DiagChannel::User)
        }
        hew_compile::SessionError::Ownership(diagnostics) => {
            let diagnostics = hew_compile::ownership_diagnostics_to_frontend(diagnostics, sources);
            compile::render_frontend_diagnostics(&diagnostics).unwrap_or(DiagChannel::User)
        }
        error @ hew_compile::SessionError::Semantic(_) => {
            emit_semantic_error("E_SIR_VERIFY", &error.to_string(), DiagChannel::Internal)
        }
        hew_compile::SessionError::Lowering { error, site, .. } => {
            // A refusal renders against the file its site indexes, an
            // imported module's included.
            let located = site.and_then(|site| {
                let (source, filename) = sources.unit_source(&site.source)?;
                Some((site.span, source, filename))
            });
            match located {
                Some((span, source, filename)) => {
                    diagnostic::render_lowering_error(&error, Some(&span), &source, &filename)
                }
                None => diagnostic::render_lowering_error(
                    &error,
                    None,
                    sources.root().0,
                    sources.root().1,
                ),
            }
        }
        hew_compile::SessionError::Refusals(refusals) => {
            // A refusal renders like the checker's ownership errors with its
            // code, in the file that declares the refused function.
            for refusal in &refusals {
                let located = refusal
                    .span
                    .as_ref()
                    .zip(sources.unit_source(&refusal.source));
                let (span, source, filename) = match &located {
                    Some((span, (source, filename))) => (Some(*span), &**source, filename.as_str()),
                    None => (None, sources.root().0, sources.root().1),
                };
                let step = refusal
                    .step
                    .as_ref()
                    .filter(|_| located.is_some())
                    .map(|note| (&note.span, note.message.as_str()));
                diagnostic::render_coded_error(
                    DiagChannel::User,
                    refusal.kind.code(),
                    &refusal.message,
                    span,
                    step,
                    source,
                    filename,
                );
            }
            DiagChannel::User
        }
        hew_compile::SessionError::Selection(message) => {
            emit_semantic_error("E_SOURCE_SELECTION", &message, DiagChannel::User)
        }
    }
}

fn emit_semantic_error(code: &str, message: &str, channel: DiagChannel) -> DiagChannel {
    if diagnostic_json::json_output_active() {
        diagnostic_json::push_json_diagnostic(diagnostic_json::coded_message_diagnostic(
            code, message, channel,
        ));
    } else {
        diagnostic::emit_plain_diagnostic_line(&format!("{}{code}: {message}", channel.prefix()));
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
    let input = input_path.display().to_string();
    let fopts = compile::frontend_options(target, options);
    let state = hew_compile::run_file_frontend_to_typecheck(&input, &fopts).map_err(|failure| {
        let channel = compile::render_frontend_diagnostics(&failure.diagnostics);
        if failure.diagnostics.is_empty() {
            diagnostic::emit_plain_diagnostic_line(&failure.message);
        }
        channel.unwrap_or(DiagChannel::User)
    })?;
    compile::render_frontend_diagnostics(&state.diagnostics);
    let tco = state.typecheck_result.tco.as_ref().ok_or_else(|| {
        emit_semantic_error(
            "E_TYPECHECK_REQUIRED",
            "compilation requires a type-checked program",
            DiagChannel::User,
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
            diagnostic::emit_plain_diagnostic_line(&format!(
                "Error: cannot encode coverage: {error}"
            ));
            DiagChannel::User
        })?;
        std::fs::write(path, bytes).map_err(|error| {
            diagnostic::emit_plain_diagnostic_line(&format!(
                "Error: cannot write coverage: {error}"
            ));
            DiagChannel::User
        })?;
    }
    let inputs =
        native_link::ProgramInputs::collect(&state.program, input_path, &fopts.std_roots())
            .map_err(|error| {
                diagnostic::emit_plain_diagnostic_line(&format!("Error: {error}"));
                DiagChannel::User
            })?;
    source_paths::register_packages(inputs.packages.iter().map(|package| package.root.as_path()));
    Ok((output, inputs, state.typecheck_result.sources))
}

/// Inspect semantic SSA before target storage and layout realization.
fn lower_file_to_sir(
    input_path: &Path,
    requested_target: Option<&str>,
    options: &compile::CompileOptions,
) -> Result<hew_sir::LoweredModule, DiagChannel> {
    let target = target::TargetSpec::from_requested(requested_target).map_err(|error| {
        diagnostic::emit_plain_diagnostic_line(&format!("Error: {error}"));
        DiagChannel::User
    })?;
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

/// Lower a file that is built into an executable. An executable starts at
/// `main`; without one the link would fail on the platform's start symbol
/// instead of naming the program.
fn lower_program_to_physical(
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
    if output.semantics().module.entry_callable.is_none() && !target.is_wasm_freestanding() {
        return Err(emit_semantic_error(
            "E_NO_MAIN",
            &format!(
                "{} has no `fn main`, so it cannot be built or run as a program\n  \
                 hint: add `fn main() {{ ... }}`, or check a library with `hew check` and run its tests with `hew test`",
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
    if output.compiled_roots().is_empty() {
        return Err(emit_semantic_error(
            "E_NO_COMPILATION_ROOTS",
            "native emission requires a selected entry or a concrete public source function",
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
    let plan = output.physical_plan();
    let scalars = hew_codegen_rs::physical::target_scalars_for_triple(triple).map_err(|error| {
        diagnostic::render_codegen_emit_error(&error, None);
        diagnostic::codegen_channel(&error)
    })?;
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
    plan.lower_for_target(&scalars).map_err(|error| {
        emit_semantic_error(
            "E_PHYSICAL_LOWERING",
            &error.to_string(),
            DiagChannel::Limitation,
        )
    })
}

pub(crate) fn session_target(target: &target::TargetSpec) -> hew_compile::SessionTarget {
    let hir_arch = match target.arch() {
        target::TargetArch::Aarch64 => hew_hir::TargetArch::Aarch64,
        target::TargetArch::X86_64 => hew_hir::TargetArch::X86_64,
        target::TargetArch::Wasm32 => hew_hir::TargetArch::Wasm32,
    };
    hew_compile::SessionTarget::for_codegen(hir_arch, target.linker_triple())
}

/// `true` when `input` is a compiler-owned, import-only stdlib substrate in a
/// Hew source checkout. Recognised by canonical path shape plus an enclosing
/// checkout root, so lookalike external paths cannot skip deep gates.
fn is_embedded_stdlib_substrate(input: &str, source: &str) -> bool {
    let Ok(path) = std::path::Path::new(input).canonicalize() else {
        return false;
    };
    if !path.ends_with(source) {
        return false;
    }
    hew_types::module_registry::find_enclosing_hew_root(&path).is_some()
}

fn run_check_deep_gates(
    input: &str,
    target: &target::TargetSpec,
    state: &hew_compile::FileFrontendState,
    levels: &hew_types::LintLevels,
    checks: hew_compile::CheckSet,
) -> Result<Option<hew_compile::SessionOutput>, DiagChannel> {
    // `std/builtins.hew` is compiler-embedded, while `std/prelude.hew` is an
    // import-only authority manifest. Neither has a standalone lowering
    // surface: the former is pre-registered by the checker and the latter's
    // imports are consumed by later user programs. Their type-check above is
    // authoritative, so do not lower their imported implementation bodies as
    // though they belonged to a standalone executable.
    if is_embedded_stdlib_substrate(input, "std/builtins.hew")
        || is_embedded_stdlib_substrate(input, "std/prelude.hew")
    {
        return Ok(None);
    }
    let Some(tco) = state.typecheck_result.tco.as_ref() else {
        return Ok(None);
    };

    let _ = levels;
    lower_program_to_semantics(
        &state.program,
        tco,
        &state.typecheck_result.sources,
        target,
        checks,
    )
    .map(Some)
}

#[derive(Clone, Copy)]
enum ObjectEmission {
    Monolithic,
    AllowParallel,
}

fn emit_module(
    pipeline: &hew_mir::VerifiedPhysicalModule,
    module_name: &str,
    emit_dir: &Path,
    link_freestanding_wasm: bool,
    opt_level: hew_codegen_rs::OptLevel,
    emit_llvm: bool,
    source: Option<(&str, &str)>,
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
        ObjectEmission::Monolithic,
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
    emission: ObjectEmission,
) -> Result<hew_codegen_rs::EmitArtefacts, DiagChannel> {
    let display_source = source_path.map(compile::debug_source_path);
    let options = hew_codegen_rs::PhysicalEmitOptions {
        module_name,
        out_dir: emit_dir,
        target_triple: Some(target_triple.unwrap_or(&pipeline.module().target.triple)),
        opt_level,
        emit_llvm,
        address_sanitizer: link::address_sanitizer_requested(),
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
    match emission {
        ObjectEmission::Monolithic => hew_codegen_rs::emit_physical_object(pipeline, &options),
        ObjectEmission::AllowParallel => {
            hew_codegen_rs::physical::emit_static_executable_object(pipeline, &options)
        }
    }
    .map_err(|error| {
        let channel = diagnostic::codegen_channel(&error);
        diagnostic::render_codegen_emit_error(&error, source);
        channel
    })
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
    emission: ObjectEmission,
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

fn link_native_object_with_hew_lib_and_extra(
    obj: &Path,
    bin_path: &Path,
    hew_lib: Option<&Path>,
    extra_libs: &[String],
) -> Result<(), DiagChannel> {
    let target = target::TargetSpec::from_requested(None).map_err(|e| {
        eprintln!("Error: cannot determine host target: {e}");
        DiagChannel::User
    })?;
    let obj_str = obj.to_str().ok_or_else(|| {
        eprintln!("Error: object path is not valid UTF-8");
        DiagChannel::User
    })?;
    let bin_str = bin_path.to_str().ok_or_else(|| {
        eprintln!("Error: output path is not valid UTF-8");
        DiagChannel::User
    })?;
    crate::link::link_executable_with_hew_lib(
        obj_str,
        bin_str,
        &target,
        extra_libs,
        false,
        hew_lib,
        &crate::link::LinkOptions::default(),
    )
    .map_err(|e| {
        crate::diagnostic::emit_plain_diagnostic_line(&e);
        DiagChannel::User
    })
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
    let target =
        target::TargetSpec::from_requested(options.target.as_deref()).map_err(|error| {
            eprintln!("Error: {error}");
            DiagChannel::User
        })?;
    let (pipeline, inputs, sources) = lower_file_to_physical_for_target(input, &target, options)?;
    let opt_level = options.opt_level.unwrap_or(hew_codegen_rs::OptLevel::O0);
    let native = link_program_native(&inputs, &target, false, opt_level)?;
    let emit_dir = bin_path.parent().unwrap_or_else(|| Path::new("."));
    let module_name = bin_path
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("module");
    let artefacts = emit_module(
        &pipeline,
        module_name,
        emit_dir,
        true,
        opt_level,
        false,
        Some(sources.root()),
    )?;
    let obj = artefacts.native_obj_path.as_deref().ok_or_else(|| {
        emit_semantic_error(
            "E_CODEGEN_ARTEFACT_MISSING",
            "native codegen did not produce an object",
            DiagChannel::Internal,
        )
    })?;
    link_native_object_with_hew_lib_and_extra(
        obj,
        bin_path,
        paths.map(|paths| paths.hew_lib.as_path()),
        &native.libraries(&[]),
    )?;
    Ok(pipeline
        .module()
        .test_entries
        .iter()
        .map(|entry| entry.properties.clone())
        .collect())
}

/// Build the `[native]` code of every package `inputs` owns, reporting a
/// failure as a user diagnostic.
fn link_program_native(
    inputs: &native_link::ProgramInputs,
    target: &target::TargetSpec,
    debug: bool,
    opt_level: hew_codegen_rs::OptLevel,
) -> Result<native_link::NativeLink, DiagChannel> {
    native_link::link(inputs, target, debug, opt_level).map_err(|error| {
        // Coded package diagnostics (`error[E_NATIVE_…]`) carry their own
        // heading; everything else gets the CLI's.
        if error.starts_with("error[") {
            diagnostic::emit_plain_diagnostic_line(&error);
        } else {
            diagnostic::emit_plain_diagnostic_line(&format!("Error: {error}"));
        }
        DiagChannel::User
    })
}

/// Refuse a wasm build of a program that compiles a `[native]` package.
fn refuse_native_for_wasm(inputs: &native_link::ProgramInputs) -> Result<(), DiagChannel> {
    inputs.refuse_native_for_wasm().map_err(|error| {
        diagnostic::emit_plain_diagnostic_line(&format!("Error: {error}"));
        DiagChannel::User
    })
}

#[derive(Debug)]
pub(crate) struct NativeBuildPaths {
    pub(crate) module_search_paths: Vec<PathBuf>,
    pub(crate) hew_lib: PathBuf,
}

pub(crate) fn compile_native_from_program(
    program: hew_parser::ast::Program,
    source: &str,
    source_label: &str,
    output_path: &Path,
    options: &compile::CompileOptions,
) -> Result<(), DiagChannel> {
    compile_native_from_program_with_paths(
        program,
        source,
        source_label,
        output_path,
        options,
        None,
        &[],
    )
}

#[allow(
    clippy::too_many_lines,
    reason = "cohesive frontend->MIR->emit->link pipeline already at the line boundary; \
              splitting it would obscure the linear flow"
)]
pub(crate) fn compile_native_from_program_with_paths(
    program: hew_parser::ast::Program,
    source: &str,
    source_label: &str,
    output_path: &Path,
    options: &compile::CompileOptions,
    paths: Option<&NativeBuildPaths>,
    extra_libs: &[String],
) -> Result<(), DiagChannel> {
    let target = target::TargetSpec::from_requested(options.target.as_deref()).map_err(|e| {
        eprintln!("Error: {e}");
        DiagChannel::User
    })?;
    let mut frontend_options = compile::frontend_options(&target, options);
    frontend_options.module_search_paths = paths.map(|paths| paths.module_search_paths.clone());
    let state = hew_compile::run_program_frontend_to_typecheck(
        program,
        source,
        source_label,
        &frontend_options,
    )
    .map_err(|failure| {
        let channel = compile::render_frontend_diagnostics(&failure.diagnostics);
        if failure.diagnostics.is_empty() {
            eprintln!("Error: {}", failure.message);
        }
        channel.unwrap_or(DiagChannel::User)
    })?;
    compile::render_frontend_diagnostics(&state.diagnostics);

    let tco = state.typecheck_result.tco.as_ref().ok_or_else(|| {
        eprintln!(
            "Error: eval compilation requires a type-checked program; \
             this path should be unreachable (no_typecheck = false)"
        );
        DiagChannel::User
    })?;

    let output = lower_program_to_semantics(
        &state.program,
        tco,
        &state.typecheck_result.sources,
        &target,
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
        eprintln!("{}", target.unsupported_native_link_error());
        return Err(DiagChannel::User);
    };
    let artefacts = emit_module(
        &pipeline,
        module_name,
        emit_dir,
        false,
        hew_codegen_rs::OptLevel::O0,
        false,
        Some(state.typecheck_result.sources.root()),
    )?;

    match emit_target {
        CompileEmitTarget::Native => {
            let obj = artefacts.native_obj_path.as_deref().ok_or_else(|| {
                emit_semantic_error(
                    "E_CODEGEN_ARTEFACT_MISSING",
                    "native codegen did not produce an object",
                    DiagChannel::Internal,
                )
            })?;
            link_native_object_with_hew_lib_and_extra(
                obj,
                output_path,
                paths.map(|paths| paths.hew_lib.as_path()),
                extra_libs,
            )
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
                eprintln!("Error: WASM object path is not valid UTF-8");
                DiagChannel::User
            })?;
            let output_str = output_path.to_str().ok_or_else(|| {
                eprintln!("Error: WASM output path is not valid UTF-8");
                DiagChannel::User
            })?;
            crate::link::link_executable(obj_str, output_str, &target, &[], false).map_err(|e| {
                eprintln!("{e}");
                DiagChannel::User
            })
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

/// Link a native object into a binary for an explicit target.
///
/// Unlike `link_native_object` (which hardcodes the host target via
/// `from_requested(None)`), this passes the resolved `&target` so the link plan,
/// `linker_triple()`, and cross `libhew.a` resolution are correct for cross-arch
/// and same-arch explicit-target builds.
fn link_native_object_for_target_with_hew_lib(
    obj: &Path,
    bin_path: &Path,
    target: &target::TargetSpec,
    debug: bool,
    extra_libs: &[String],
    hew_lib: Option<&Path>,
    link: &crate::link::LinkOptions,
) -> Result<(), DiagChannel> {
    let obj_str = obj.to_str().ok_or_else(|| {
        eprintln!("Error: object path is not valid UTF-8");
        DiagChannel::User
    })?;
    let bin_str = bin_path.to_str().ok_or_else(|| {
        eprintln!("Error: output path is not valid UTF-8");
        DiagChannel::User
    })?;
    crate::link::link_executable_with_hew_lib(
        obj_str, bin_str, target, extra_libs, debug, hew_lib, link,
    )
    .map_err(|e| {
        crate::diagnostic::emit_plain_diagnostic_line(&e);
        DiagChannel::User
    })
}

/// Produce the `.wasm` module `output_path` names from an emitted wasm object.
///
/// A freestanding module was already linked by codegen with no archive; a WASI
/// module is linked here against the wasm32 runtime and std archives.
fn link_wasm_module_for_target(
    artefacts: &hew_codegen_rs::EmitArtefacts,
    output_path: &Path,
    target: &target::TargetSpec,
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
            std::fs::rename(linked, output_path).map_err(|error| {
                eprintln!(
                    "Error: cannot move the WASM module to {}: {error}",
                    output_path.display()
                );
                DiagChannel::User
            })?;
        }
        return Ok(());
    }
    let (Some(object), Some(output)) = (object.to_str(), output_path.to_str()) else {
        eprintln!("Error: WASM artefact path is not valid UTF-8");
        return Err(DiagChannel::User);
    };
    crate::link::link_executable(object, output, target, &[], false).map_err(|error| {
        eprintln!("{error}");
        DiagChannel::User
    })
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
    let wall_started = std::time::Instant::now();
    let lower_started = std::time::Instant::now();
    let (physical, inputs, sources) = lower_program_to_physical(input, target, options)?;
    if target.is_wasm() {
        refuse_native_for_wasm(&inputs)?;
    }
    measure_compile_phase("physical lowering", lower_started.elapsed());
    let emit_dir = output_path.parent().unwrap_or_else(|| Path::new("."));
    let module_name = output_path
        .file_stem()
        .and_then(|name| name.to_str())
        .unwrap_or("module");
    let emission = if options.link.runtime == link::RuntimeLink::Static
        && !debug
        && std::env::var_os("HEW_COVERAGE").is_none()
    {
        ObjectEmission::AllowParallel
    } else {
        ObjectEmission::Monolithic
    };
    let artefacts = emit_module_for_target(
        &physical,
        module_name,
        emit_dir,
        target,
        target.is_wasm_freestanding(),
        debug,
        opt_level,
        emit_llvm,
        Some(input),
        Some(sources.root()),
        emission,
    )?;
    if target.is_wasm() {
        link_wasm_module_for_target(&artefacts, output_path, target)?;
        // The object is an intermediate here exactly as on the native path:
        // `hew build` names a module, not an emit directory.
        if let Some(object) = &artefacts.wasm_obj_path {
            remove_intermediate_object(object)?;
        }
        measure_compile_phase("total", wall_started.elapsed());
        return Ok(depfile::prerequisites(&inputs, &[]));
    }
    let object = artefacts.native_obj_path.as_deref().ok_or_else(|| {
        emit_semantic_error(
            "E_CODEGEN_ARTEFACT_MISSING",
            "physical codegen did not produce a native object",
            DiagChannel::Internal,
        )
    })?;
    let native = link_program_native(&inputs, target, debug, opt_level)?;
    link_native_object_for_target_with_hew_lib(
        object,
        output_path,
        target,
        debug,
        &native.libraries(extra_libs),
        hew_lib,
        &options.link,
    )?;
    remove_intermediate_object(object)?;
    measure_compile_phase("total", wall_started.elapsed());
    Ok(depfile::prerequisites(&inputs, &native.dependencies))
}

fn measure_compile_phase(phase: &str, elapsed: std::time::Duration) {
    if std::env::var_os("HEW_MEASURE_TIMINGS").is_some() {
        eprintln!(
            "hew measure: {phase} {:.3} ms",
            elapsed.as_secs_f64() * 1_000.0
        );
    }
}

fn remove_intermediate_object(path: &Path) -> Result<(), DiagChannel> {
    std::fs::remove_file(path).map_err(|error| {
        eprintln!(
            "Error: cannot remove intermediate object {}: {error}",
            path.display()
        );
        DiagChannel::User
    })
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
    let out_dir = match final_path.parent() {
        Some(dir) if !dir.as_os_str().is_empty() => dir,
        _ => Path::new("."),
    };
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
        out_dir,
        target,
        false,
        debug,
        opt_level,
        emit_llvm,
        if debug { Some(input) } else { None },
        Some(sources.root()),
        ObjectEmission::Monolithic,
    )?;
    let produced = match emit_target {
        CompileEmitTarget::Native => artefacts.native_obj_path,
        CompileEmitTarget::Wasm => artefacts.wasm_obj_path,
    }
    .ok_or_else(|| {
        emit_semantic_error(
            "E_CODEGEN_ARTEFACT_MISSING",
            "codegen did not produce an object",
            DiagChannel::Internal,
        )
    })?;

    // Codegen writes `<out_dir>/<stem>.o` (or `.wasm.o`); rename to the
    // requested/target-driven object path when it differs.
    if produced != final_path {
        std::fs::rename(&produced, &final_path).map_err(|e| {
            eprintln!("Error: cannot move object to {}: {e}", final_path.display());
            DiagChannel::User
        })?;
    }
    // An object is not linked, so no package's native code is built.
    Ok((final_path, depfile::prerequisites(&inputs, &[])))
}

fn cmd_build(a: &args::BuildArgs) {
    diagnostic_json::set_output_format(a.format.into());
    let _path_scope = a.source_path_policy().enter();
    run_with_json_diagnostic_flush(|| cmd_build_run(a));
}

/// `--link` and `--rpath` describe the native link, which `--emit-obj` skips;
/// refuse rather than silently ignore them, and refuse a target without a
/// shared runtime before anything compiles.
fn validate_build_link(
    a: &args::BuildArgs,
    target: &target::TargetSpec,
    link: &link::LinkOptions,
) -> Result<(), String> {
    if a.emit_obj && (link.runtime != link::RuntimeLink::Static || link.rpath.is_some()) {
        return Err("Error: --link and --rpath apply to linked programs, not --emit-obj".into());
    }
    link::validate_link_options(target, link)
}

/// Body of `hew build`. Returns the process exit code; MUST NOT call
/// `std::process::exit` (bypasses the [`JsonDiagnosticFlush`] guard).
fn cmd_build_run(a: &args::BuildArgs) -> i32 {
    // No input, or a directory: the manifest names the entry point and the
    // binary. A directory is resolved here and never handed to the compiler as
    // a source path.
    let resolved = match package::resolve(a.input.as_deref()) {
        Ok(resolved) => resolved,
        Err(failure) => {
            diagnostic::emit_plain_diagnostic_line(&format!("Error: {}", failure.message));
            return failure.code;
        }
    };
    let source = resolved.source();
    let input = source.as_path();

    // A target parse error is a usage error before any compilation — exit 2.
    let target = match target::TargetSpec::from_requested(a.target.as_deref()) {
        Ok(target) => target,
        Err(e) => {
            eprintln!("Error: {e}");
            return 2;
        }
    };

    // `--link-lib` names a NATIVE archive; a wasm module cannot link one. The
    // wasm branch of `compile_build_binary` has no use for the archives, so
    // reject loudly here instead of silently dropping the flag (fail-open).
    if target.is_wasm() && !a.link_libs.is_empty() {
        eprintln!(
            "Error: --link-lib is not supported for wasm targets \
             (native archives cannot be linked into a wasm module)"
        );
        return 2;
    }

    let options = a.to_compile_options();

    if let Err(error) = validate_build_link(a, &target, &options.link) {
        eprintln!("{error}");
        return 2;
    }

    // The clap `value_parser` already constrains `--opt-level` to {"0","2"}, so
    // `from_cli_str` cannot return `None` here; fail closed regardless rather than
    // silently defaulting if the parser contract ever drifts.
    let Some(opt_level) = hew_codegen_rs::OptLevel::from_cli_str(&a.opt_level) else {
        eprintln!(
            "Error: invalid --opt-level `{}` (expected 0 or 2)",
            a.opt_level
        );
        return 2;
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
        eprintln!("{}", target.unsupported_native_link_error());
        return 1;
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
            eprintln!(
                "   Built {}",
                display_relative_to_cwd(&output_path).display()
            );
            if a.debug && !target.is_wasm() {
                match link::finish_debug_output(&output_path, &target, a.split_debug) {
                    Ok(lines) => lines.iter().for_each(|line| eprintln!("   {line}")),
                    Err(error) => {
                        eprintln!("{error}");
                        return 1;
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
        Err(error) => {
            eprintln!("Error: cannot write {}: {error}", path.display());
            1
        }
    }
}

/// Render `path` relative to the current directory when it falls under it
/// (the common case: a package root is an absolute path, but invocation
/// happens from inside — or above — it), so the status line reads
/// `target/release/<name>` rather than a full absolute path. Falls back to
/// `path` unchanged when it is not.
fn display_relative_to_cwd(path: &Path) -> std::path::PathBuf {
    std::env::current_dir()
        .ok()
        .and_then(|cwd| path.strip_prefix(&cwd).ok())
        .map_or_else(|| path.to_path_buf(), std::path::Path::to_path_buf)
}

fn cmd_compile(a: &args::CompileArgs) {
    diagnostic_json::set_output_format(a.format.into());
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
        eprint!("{dump}");
    } else {
        print!("{dump}");
    }
    report_sir_inspection(&sir);
    0
}

/// Body of `hew tool compile`. Returns the process exit code; MUST NOT call
/// `std::process::exit` (that bypasses the [`JsonDiagnosticFlush`] guard its
/// caller holds and would drop accumulated advisories). Every failure path is a
/// `return <code>`, so the caller's single flush chokepoint runs regardless.
fn cmd_compile_run(a: &args::CompileArgs) -> i32 {
    let json = a.format == args::DiagnosticFormat::Json;
    if a.dump_sir {
        return cmd_dump_sir(a, json);
    }
    if a.dump_ast || a.dump_hir || a.dump_defs {
        return inspection::run(a);
    }
    let target = match target::TargetSpec::from_requested(a.target.as_deref()) {
        Ok(target) => target,
        Err(error) => {
            eprintln!("Error: {error}");
            return 2;
        }
    };
    let options = compile::CompileOptions::default();
    let (pipeline, inputs, sources) =
        match lower_file_to_physical_for_target(&a.input, &target, &options) {
            Ok(result) => result,
            Err(channel) => return channel.exit_code(),
        };
    if a.dump_mir.is_some() {
        let dump = format!("{:#?}\n", pipeline.module());
        if json {
            eprint!("{dump}");
        } else {
            print!("{dump}");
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

    // The clap `value_parser` constrains `--opt-level` to {"0","2"}; fail closed
    // if that contract ever drifts rather than silently defaulting.
    let Some(opt_level) = hew_codegen_rs::OptLevel::from_cli_str(&a.opt_level) else {
        eprintln!(
            "Error: invalid --opt-level `{}` (expected 0 or 2)",
            a.opt_level
        );
        return 2;
    };

    if !target.is_wasm() && !target.can_link_with_host_tools() {
        eprintln!("{}", target.unsupported_native_link_error());
        return 2;
    }
    let artefacts = match emit_module(
        &pipeline,
        module_name,
        emit_dir,
        target.is_wasm_freestanding(),
        opt_level,
        a.emit_llvm,
        Some(sources.root()),
    ) {
        Ok(artefacts) => artefacts,
        Err(channel) => return channel.exit_code(),
    };

    // Link the native object into an executable using the shared
    // `link::link_executable` path. This resolves `libhew.a` (the
    // combined runtime + stdlib staticlib built by `make stdlib` / `cargo
    // build -p hew-lib`) via `find_hew_lib`, applies the per-platform
    // link plan (dead-strip, strip, system libs including `-lpthread
    // -ldl -lm -lrt` on Linux, platform frameworks on macOS), and
    // routes through lld when available, so compile binaries use the same
    // linker behaviour as release builds.
    if let Some(obj) = &artefacts.native_obj_path {
        // Name the executable through the same authority `hew build` uses
        // (`resolve_output` → `TargetSpec::executable_suffix`).
        // `hew tool compile` links for the host, and on Windows the linker writes
        // `<stem>.exe` whatever stem it is given — so a suffixless name made
        // the reported `native:` path name a file that does not exist.
        let bin_path = target.executable_path(emit_dir, module_name);
        let native = match link_program_native(&inputs, &target, false, opt_level) {
            Ok(native) => native,
            Err(channel) => return channel.exit_code(),
        };
        if let Err(channel) = link_native_object_for_target_with_hew_lib(
            obj,
            &bin_path,
            &target,
            false,
            &native.libraries(&[]),
            None,
            &crate::link::LinkOptions::default(),
        ) {
            return channel.exit_code();
        }
        if !json {
            println!("native: {}", bin_path.display());
        }
    }
    let wasm_path = if artefacts.wasm_obj_path.is_some() {
        let module_path = target.executable_path(emit_dir, module_name);
        if let Err(channel) = link_wasm_module_for_target(&artefacts, &module_path, &target) {
            return channel.exit_code();
        }
        Some(module_path)
    } else {
        None
    };
    if let Some(wasm) = &wasm_path {
        if !json {
            println!("wasm:   {}", wasm.display());
        }
    }
    // Clean compile: exit 0. The guard flushes the (possibly empty) JSON array.
    0
}

/// Summarise a `--dump-sir` inspection.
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
    eprintln!(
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
    extra_libs: &[String],
) -> Result<CompiledTempExecutable, DiagChannel> {
    // `hew run` is the fast-exec path; no debug info.
    compile_temp_artifact(
        input,
        create_run_temp_artifact(input, target),
        options,
        false,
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
            eprintln!("Error: {e}");
            std::process::exit(1);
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
            lower_program_to_physical(Path::new(input), &target_spec, options)?;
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
            // The WASI `run`/`eval` path is debug-default O0; the `HEW_OPT_LEVEL`
            // env floor lifts the whole corpus to O2 for the differential gate.
            hew_codegen_rs::OptLevel::O0,
            false,
            None,
            Some(sources.root()),
            ObjectEmission::Monolithic,
        )?;
        let obj = artefacts.wasm_obj_path.as_deref().ok_or_else(|| {
            emit_semantic_error(
                "E_CODEGEN_ARTEFACT_MISSING",
                "WASM codegen did not produce an object",
                DiagChannel::Internal,
            )
        })?;
        let obj_str = obj.to_str().ok_or_else(|| {
            eprintln!("Error: WASM object path is not valid UTF-8");
            DiagChannel::User
        })?;
        let out_str = wasm_path.to_str().ok_or_else(|| {
            eprintln!("Error: WASM output path is not valid UTF-8");
            DiagChannel::User
        })?;
        crate::link::link_executable(obj_str, out_str, &target_spec, &[], false).map_err(|e| {
            eprintln!("{e}");
            DiagChannel::User
        })?;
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
            eprintln!("Error: {e}");
            drop(artifact);
            std::process::exit(1);
        }
    };
    match compile_build_binary(
        Path::new(input),
        artifact.path(),
        &target,
        debug,
        // `hew run` is debug-default O0; the `HEW_OPT_LEVEL` env floor lifts the
        // whole corpus to O2 for the differential-exec parity gate.
        hew_codegen_rs::OptLevel::O0,
        false,
        extra_libs,
        options,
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
            eprintln!("Error: cannot create temp dir: {e}");
            std::process::exit(1);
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

fn cmd_run(a: &args::RunArgs) {
    // `--format=json` governs compile-time diagnostics. On a compile failure the
    // collected JSON array is flushed (in `compile_temp_artifact`); on a clean
    // compile the program runs normally and its own stdout is preserved — no
    // empty array is emitted so program output is never corrupted.
    diagnostic_json::set_output_format(a.format.into());

    // No input, or a directory: the manifest names the entry point. Resolution
    // happens before any path reaches the compiler, so a directory is never
    // read as source.
    let resolved = match package::resolve(a.input.as_deref()) {
        Ok(resolved) => resolved,
        Err(failure) => {
            eprintln!("Error: {}", failure.message);
            std::process::exit(failure.code);
        }
    };
    let input = resolved.source().display().to_string();
    let options = a.to_compile_options();
    let target = resolve_run_target(options.target.as_deref());

    // `--link-lib` names a NATIVE archive; a wasm module cannot link one.
    // Reject loudly before any compilation — silently dropping the flag would
    // produce a module missing the user's symbols (fail-open).
    if target.is_wasi() && !a.link_libs.is_empty() {
        eprintln!(
            "Error: --link-lib is not supported for WASI targets \
             (native archives cannot be linked into a wasm module)"
        );
        std::process::exit(2);
    }
    if let Err(error) = link::validate_link_options(target.spec(), &options.link) {
        eprintln!("{error}");
        std::process::exit(2);
    }

    let timeout = a.timeout.as_deref().map(|raw| {
        crate::util::parse_timeout(raw).unwrap_or_else(|e| {
            eprintln!("Error: {e}");
            std::process::exit(1);
        })
    });

    // When --show-stack-hints is set, run the frontend early to collect and
    // print the escape-analysis hints before the program executes. Suppressed
    // under --format=json so program output is not corrupted. The full compile
    // still runs below; this is an intentional double-frontend so the run path
    // does not need to thread hints through the compilation pipeline.
    let json = a.format == args::DiagnosticFormat::Json;
    if a.show_stack_hints && !json {
        let target_spec = target::TargetSpec::from_requested(options.target.as_deref())
            .unwrap_or_else(|e| {
                eprintln!("Error: {e}");
                std::process::exit(1);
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
            eprintln!("Error: program timed out after {formatted}");
            std::process::exit(1);
        }
        Err(e) => {
            drop(artifact);
            eprintln!("Error: cannot run {input} under WASI: {e}");
            std::process::exit(1);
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
    let artifact = compile_temp_run_artifact(input, options, target, link_libs)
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
                eprintln!(
                    "Error: program timed out after {}",
                    crate::process::format_timeout(
                        timeout.expect("timeout outcome requires a deadline")
                    )
                );
                std::process::exit(1);
            }
            Err(e) => {
                drop(artifact);
                eprintln!("Error: cannot run {input}: {e}");
                std::process::exit(1);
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
        eprintln!("{e}");
        std::process::exit(1);
    });

    // WASI targets execute via wasmtime rather than directly on the host, so
    // they are allowed even though `can_run_on_host` returns false for them.
    if !target.is_wasi() && !target.can_run_on_host() {
        eprintln!("{}", target.cross_target_run_error("run"));
        std::process::exit(1);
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
            eprintln!("Error: {message}");
            return Err(1);
        }
    };
    if issues.is_empty() {
        return Ok(());
    }
    for issue in &issues {
        eprintln!("Error: hew.toml: {issue}");
    }
    Err(1)
}

fn cmd_check(a: &args::CheckArgs) {
    diagnostic_json::set_output_format(a.format.into());
    run_with_json_diagnostic_flush(|| cmd_check_run(a));
}

/// Inspect macro expansions for a source file or position.
fn cmd_expand(args: &args::ExpandArgs) {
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
                    let byte = text.char_indices().nth(column).map(|(byte, _)| byte)
                        .or_else(|| (text.chars().count() == column).then_some(text.len()))?;
                    Some(start + byte)
                });
                offset.unwrap_or_else(|| {
                    eprintln!("invalid expansion position `{position}`; expected LINE:COL within the file");
                    std::process::exit(2);
                })
            });
            let path =
                std::fs::canonicalize(&args.input).unwrap_or_else(|_| args.input.clone().into());
            let Some(view) = hew_analysis::expansion::inspect(&state.program, &path, offset) else {
                eprintln!("no macro expansion at this position");
                std::process::exit(1);
            };
            if args.json {
                println!("{}", serde_json::json!(view));
            } else {
                println!("{}", view.text);
            }
        }
        Err(failure) => {
            let channel = compile::render_frontend_diagnostics(&failure.diagnostics);
            if failure.diagnostics.is_empty() {
                eprintln!("{}", failure.message);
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
        eprintln!("Error: {error}");
    }
}

/// Body of `hew check`. Returns the process exit code; MUST NOT call
/// `std::process::exit` (bypasses the [`JsonDiagnosticFlush`] guard).
fn cmd_check_run(a: &args::CheckArgs) -> i32 {
    let json = a.format == args::DiagnosticFormat::Json;

    // No input, or a directory: the manifest names the entry point. A package
    // is checked manifest-first — an unresolvable dependency or a malformed
    // package identity stops the check before type-checking runs.
    let resolved = match package::resolve(a.input.as_deref()) {
        Ok(resolved) => resolved,
        Err(failure) => {
            eprintln!("Error: {}", failure.message);
            return failure.code;
        }
    };
    if let Some(pkg) = resolved.package() {
        if let Err(code) = check_manifest(&pkg.root) {
            return code;
        }
    }

    let input = resolved.source().display().to_string();
    let options = a.to_compile_options();
    let target = match target::TargetSpec::from_requested(options.target.as_deref()) {
        Ok(target) => target,
        Err(e) => {
            eprintln!("Error: {e}");
            // Usage/configuration error before any diagnostics — exit 2.
            return 2;
        }
    };
    let frontend_options = compile::frontend_options(&target, &options);

    if !json {
        if let Some(membership) =
            hew_compile::module_membership(&resolved.source(), &frontend_options)
                .filter(hew_types::module_registry::ModuleMembership::checks_as_directory_module)
        {
            eprintln!(
                "note: {input} belongs to directory module `{}`; checking the entry and all its peers",
                membership.module.dotted()
            );
        }
    }

    let frontend_started = std::time::Instant::now();
    let mut checked = hew_compile::check_file_with_state(&input, &frontend_options);
    if a.fix {
        let (diagnostics, inputs) = match &checked {
            Ok((result, _)) => (&result.diagnostics, &result.inputs),
            Err(failure) => (&failure.diagnostics, &failure.inputs),
        };
        match fixes::apply(
            &resolved.source(),
            &frontend_options,
            diagnostics,
            inputs,
            a.dry_run,
        ) {
            Ok(changed) if changed > 0 && !a.dry_run => {
                checked = hew_compile::check_file_with_state(&input, &frontend_options);
            }
            Ok(_) => {}
            Err(error) => {
                compile::render_frontend_diagnostics(diagnostics);
                render_fix_refusal(&error, json);
                return 1;
            }
        }
    }
    let (result, state) = match checked {
        Ok(result) => result,
        Err(failure) => {
            let channel = compile::render_frontend_diagnostics(&failure.diagnostics);
            if !json && failure.diagnostics.is_empty() {
                eprintln!("{}", failure.message);
            }
            return channel.unwrap_or(DiagChannel::User).exit_code();
        }
    };

    measure_compile_phase("frontend", frontend_started.elapsed());
    compile::render_frontend_diagnostics(&result.diagnostics);
    // Stack hints and explain-cow are human-only diagnostic surfaces; suppress
    // them under JSON so stdout carries only the diagnostic array.
    if !json && a.show_stack_hints {
        diagnostic::print_stack_hints(&result.source, &input, &result.stack_hints);
    }

    // Only `--explain-cow` reads the optimized SIR; a plain check verifies once.
    let checks = if !json && a.explain_cow {
        hew_compile::CheckSet::Build
    } else {
        hew_compile::CheckSet::Check
    };
    let deep_started = std::time::Instant::now();
    let semantics =
        match run_check_deep_gates(&input, &target, &state, &options.lint_levels, checks) {
            Ok(output) => output,
            Err(channel) => return channel.exit_code(),
        };
    measure_compile_phase("semantic lowering", deep_started.elapsed());
    if !json && a.explain_cow {
        if let Some(output) = semantics {
            explain_cow::print(&output.semantics().module, &input, &result.source);
        }
    }

    if !json {
        eprintln!("{input}: OK");
    }
    // Clean program (warnings may still be in the array): the guard flushes the
    // collected diagnostics — `[]` when none — and we exit 0.
    0
}

fn cmd_debug(a: &args::DebugArgs) {
    if let Some(pid) = a.attach {
        let (debugger, debugger_args) = resolve_debugger_attach(pid).unwrap_or_else(|message| {
            eprintln!("{message}");
            std::process::exit(1);
        });
        eprintln!("Attaching {debugger} to process {pid}...");
        exit_after_debugger_run(&debugger, &debugger_args, None);
    }
    let input = a
        .input
        .as_ref()
        .expect("clap requires an input when not attaching")
        .display()
        .to_string();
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
        match resolve_debugger_invocation(artifact.path(), &a.program_args) {
            Ok(invocation) => invocation,
            Err(message) => {
                drop(artifact);
                eprintln!("{message}");
                std::process::exit(1);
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
        eprintln!("Error: cannot find the current directory: {error}");
        std::process::exit(1);
    });
    let directory = cwd.join("target").join("hew-debug");
    if let Err(error) = std::fs::create_dir_all(&directory) {
        eprintln!("Error: cannot create {}: {error}", directory.display());
        std::process::exit(1);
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
            eprintln!("Error: {error}");
            std::process::exit(1);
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
        serde_json::json!({"name": "Debug Hew", "type": "lldb", "request": "launch",
            "program": program, "args": args.program_args, "cwd": cwd,
            "preRunCommands": ["breakpoint set --name hew_fault_raise"]})
    } else {
        serde_json::json!({"name": "Debug Hew", "type": "cppdbg", "request": "launch",
            "program": program, "args": args.program_args, "cwd": cwd, "MIMode": "gdb",
            "setupCommands": [{"text": "-break-insert hew_fault_raise"}]})
    };
    println!("{config}");
}

fn resolve_debug_target(requested: Option<&str>) -> target::ExecutionTarget {
    let target = target::ExecutionTarget::from_requested(requested).unwrap_or_else(|e| {
        eprintln!("{e}");
        std::process::exit(1);
    });

    if !target.can_run_on_host() {
        eprintln!("{}", target.cross_target_run_error("debug"));
        std::process::exit(1);
    }

    target
}

/// Quote one LLDB command argument, independently of the host shell.
fn lldb_script_import(path: &str) -> String {
    let escaped = path.replace('\\', "\\\\").replace('"', "\\\"");
    format!("command script import \"{escaped}\"")
}

fn resolve_debugger_invocation(
    program_path: &Path,
    program_args: &[String],
) -> Result<(String, Vec<String>), String> {
    let program = program_path.display().to_string();

    #[cfg(windows)]
    if std::env::var_os("PATH").is_some_and(|path| {
        std::env::split_paths(&path).any(|directory| directory.join("cdb.exe").is_file())
    }) {
        let mut cdb_args = vec!["-c".to_string(), "bu hew_fault_raise".to_string(), program];
        cdb_args.extend(program_args.iter().cloned());
        return Ok(("cdb.exe".to_string(), cdb_args));
    }

    if which_exists("gdb") {
        // Load the Hew GDB helper script if it exists
        let gdb_script = find_debug_script("hew-gdb.py");
        let mut gdb_args = Vec::new();
        if let Some(script) = &gdb_script {
            gdb_args.push("-x".to_string());
            gdb_args.push(script.clone());
        }
        // Stop at the common raise point before a failure unwinds, so the
        // debugger can inspect the failing frame and its record.
        gdb_args.extend(["-ex".to_string(), "break hew_fault_raise".to_string()]);
        gdb_args.push("--args".to_string());
        gdb_args.push(program);
        gdb_args.extend(program_args.iter().cloned());
        Ok(("gdb".to_string(), gdb_args))
    } else if which_exists("lldb") {
        let lldb_script = find_debug_script("hew_lldb.py");
        let mut lldb_args = Vec::new();
        if let Some(script) = &lldb_script {
            lldb_args.push("-o".to_string());
            lldb_args.push(lldb_script_import(script));
        }
        lldb_args.extend([
            "-o".to_string(),
            "breakpoint set --name hew_fault_raise".to_string(),
        ]);
        lldb_args.push("--".to_string());
        lldb_args.push(program);
        lldb_args.extend(program_args.iter().cloned());
        Ok(("lldb".to_string(), lldb_args))
    } else {
        Err("Error: no debugger found. Install gdb, lldb or cdb.".to_string())
    }
}

fn resolve_debugger_attach(pid: u32) -> Result<(String, Vec<String>), String> {
    #[cfg(windows)]
    if std::env::var_os("PATH").is_some_and(|path| {
        std::env::split_paths(&path).any(|directory| directory.join("cdb.exe").is_file())
    }) {
        return Ok((
            "cdb.exe".to_string(),
            vec![
                "-p".to_string(),
                pid.to_string(),
                "-c".to_string(),
                "bu hew_fault_raise".to_string(),
            ],
        ));
    }
    if which_exists("gdb") {
        let mut args = Vec::new();
        if let Some(script) = find_debug_script("hew-gdb.py") {
            args.extend(["-x".to_string(), script]);
        }
        args.extend([
            "-ex".to_string(),
            format!("attach {pid}"),
            "-ex".to_string(),
            "break hew_fault_raise".to_string(),
        ]);
        Ok(("gdb".to_string(), args))
    } else if which_exists("lldb") {
        let mut args = Vec::new();
        if let Some(script) = find_debug_script("hew_lldb.py") {
            args.extend(["-o".to_string(), lldb_script_import(&script)]);
        }
        args.extend([
            "-o".to_string(),
            format!("process attach --pid {pid}"),
            "-o".to_string(),
            "breakpoint set --name hew_fault_raise".to_string(),
        ]);
        Ok(("lldb".to_string(), args))
    } else {
        Err("Error: no debugger found. Install gdb, lldb or cdb.".to_string())
    }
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
            eprintln!("Error: cannot launch {debugger}: {e}");
            std::process::exit(1);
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
            eprintln!("Error: cannot read stdin: {e}");
            std::process::exit(1);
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
            eprintln!("Error: cannot write output: {e}");
            std::process::exit(1);
        }
        return;
    }

    if a.root.is_some() && !a.migrate {
        eprintln!("Error: --root requires --migrate");
        std::process::exit(2);
    }

    if a.files.is_empty() && !a.migrate {
        eprintln!("Usage: hew fmt [--check] (--stdin | <path>...)");
        std::process::exit(1);
    }

    let files = match resolve_format_files(a) {
        Ok(files) => files,
        Err(error) => {
            eprintln!("Error: {error}");
            std::process::exit(1);
        }
    };

    if a.migrate {
        match migrate_files(&files, &a.exclude, a.check) {
            Ok(false) => {}
            Ok(true) | Err(()) => std::process::exit(1),
        }
        return;
    }

    let mut had_errors = false;
    let mut needs_formatting = false;
    let formatted_files = format_files_parallel(&files);

    for outcome in formatted_files {
        match outcome {
            FormatFileOutcome::Skip => {}
            FormatFileOutcome::ReadError { file, error } => {
                eprintln!("Error: cannot read {file}: {error}");
                had_errors = true;
            }
            FormatFileOutcome::ParseError {
                file,
                source,
                errors,
            } => {
                diagnostic::render_parse_diagnostics(&source, &file, &errors);
                had_errors = true;
            }
            FormatFileOutcome::Refused { file, error } => {
                eprintln!("Error: {file}: formatter refused to rewrite the file: {error}");
                had_errors = true;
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
                    if let Err(e) = std::fs::write(path, &formatted) {
                        eprintln!("Error: cannot write {file}: {e}");
                        had_errors = true;
                    } else {
                        eprintln!("Formatted {file}");
                    }
                }
            }
        }
    }

    if had_errors || needs_formatting {
        std::process::exit(1);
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

fn resolve_format_files(a: &args::FmtArgs) -> Result<Vec<PathBuf>, String> {
    if a.migrate && a.files.is_empty() {
        let root = a.root.clone().unwrap_or_else(|| PathBuf::from("."));
        migration_files(&root)
    } else if a.migrate {
        for input in &a.files {
            if input.is_dir() {
                return Err(format!(
                    "directory migration input `{}` requires `--root`; run `hew fmt --migrate --root {}`",
                    input.display(),
                    input.display()
                ));
            }
        }
        Ok(a.files.clone())
    } else {
        format_input_files(&a.files)
    }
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

fn migration_files(root: &Path) -> Result<Vec<PathBuf>, String> {
    if !root.is_dir() {
        return Err(format!(
            "migration root `{}` is not a directory",
            root.display()
        ));
    }

    // A file reached through a symbolic link as well as directly migrates
    // once, under the path that is not a link.
    let mut by_identity = std::collections::BTreeMap::<PathBuf, PathBuf>::new();
    let mut pending = vec![root.to_path_buf()];
    let mut linked = Vec::new();
    let mut visited = std::collections::BTreeSet::new();
    while let Some(dir) = pending.pop().or_else(|| linked.pop()) {
        let identity = std::fs::canonicalize(&dir).unwrap_or_else(|_| dir.clone());
        if !visited.insert(identity) {
            continue;
        }
        let entries = std::fs::read_dir(&dir)
            .map_err(|error| format!("cannot read `{}`: {error}", dir.display()))?;
        for entry in entries {
            let entry = entry.map_err(|error| format!("cannot read directory entry: {error}"))?;
            let path = entry.path();
            if path.is_dir() {
                if !skip_format_directory(&path) {
                    if entry.file_type().is_ok_and(|kind| kind.is_symlink()) {
                        linked.push(path);
                    } else {
                        pending.push(path);
                    }
                }
            } else if path.extension().is_some_and(|extension| extension == "hew") {
                let identity = std::fs::canonicalize(&path).unwrap_or_else(|_| path.clone());
                let direct = std::path::absolute(&path).is_ok_and(|path| path == identity);
                match by_identity.entry(identity) {
                    std::collections::btree_map::Entry::Vacant(slot) => {
                        slot.insert(path);
                    }
                    std::collections::btree_map::Entry::Occupied(mut slot) => {
                        if direct {
                            slot.insert(path);
                        }
                    }
                }
            }
        }
    }
    let mut files: Vec<_> = by_identity.into_values().collect();
    files.sort();
    if files.is_empty() {
        return Err(format!(
            "migration root `{}` contains no .hew files",
            root.display()
        ));
    }
    Ok(files)
}

/// Rewrite each file's retired syntax to its current spelling.
///
/// Files at or below an `exclude` path are left out. A file that does not
/// parse is skipped, and one whose rewrite the checker refuses is left as it
/// is; both are named while the others migrate, and the run then fails.
/// Every selected file is migrated in memory first; a file that changed on
/// disk while it was being migrated leaves every file unwritten. `check`
/// previews the same report without writing. Each file is replaced
/// atomically; an I/O failure stops the run and names what was and was not
/// written. A second run changes nothing.
#[expect(
    clippy::too_many_lines,
    reason = "keeps per-file migration checks, diagnostics and write decisions together"
)]
fn migrate_files(files: &[PathBuf], exclude: &[PathBuf], check: bool) -> Result<bool, ()> {
    let excluded_roots = exclude
        .iter()
        .map(|path| {
            std::fs::canonicalize(path).map_err(|error| {
                eprintln!(
                    "Error: cannot resolve exclusion {}: {error}",
                    path.display()
                );
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let mut excluded = 0usize;
    let mut skipped = 0usize;
    let mut planned = Vec::new();
    for file in files {
        let canonical = std::fs::canonicalize(file).unwrap_or_else(|_| file.clone());
        if excluded_roots
            .iter()
            .any(|root| canonical.starts_with(root))
        {
            excluded += 1;
            continue;
        }
        let original = std::fs::read(file).map_err(|error| {
            eprintln!("Error: cannot read {}: {error}", file.display());
        })?;
        let Ok(source) = std::str::from_utf8(&original) else {
            skipped += 1;
            eprintln!(
                "Error: migration skipped {}: not UTF-8 text",
                file.display()
            );
            continue;
        };
        if hew_pkg::generate::is_generated(source) {
            continue;
        }
        match hew_parser::fmt::migrate_syntax(source) {
            Ok(migrated) => planned.push((file, original, migrated)),
            Err(error) => {
                // A file the migrator cannot read is left as it is; the
                // others migrate without it.
                skipped += 1;
                for site in error.refusals {
                    let (line, column) =
                        crate::diagnostic::offset_to_line_col(source, site.span.start);
                    eprintln!(
                        "Error: migration skipped {}:{line}:{column}: {}",
                        file.display(),
                        site.reason
                    );
                }
            }
        }
    }
    let refused_files = migrate_by_the_checker(&mut planned);
    let refused = refused_files.len();
    let (changed, unchanged): (Vec<_>, Vec<_>) = planned
        .into_iter()
        .filter(|(file, _, _)| !refused_files.contains(*file))
        .partition(|(_, original, migrated)| migrated.as_bytes() != original.as_slice());
    let unchanged = unchanged.len();
    let summary = |verb: &str| {
        let skipped = if skipped == 0 {
            String::new()
        } else {
            format!(", {skipped} skipped")
        };
        let refused = if refused == 0 {
            String::new()
        } else {
            format!(", {refused} refused")
        };
        eprintln!(
            "migration: {} {verb}, {unchanged} unchanged, {excluded} excluded{skipped}{refused}",
            changed.len()
        );
    };
    if check {
        for (file, _, _) in &changed {
            eprintln!("{}: needs migration", file.display());
        }
        summary("to migrate");
        return if skipped == 0 && refused == 0 {
            Ok(!changed.is_empty())
        } else {
            Err(())
        };
    }
    apply_migrations(&changed)?;
    summary("migrated");
    if skipped > 0 {
        eprintln!("the skipped files do not parse; fix them and run the migration again");
    }
    if refused > 0 {
        eprintln!(
            "the refused files are left as they are; convert them by hand or fix the \
             reported sites and run the migration again"
        );
    }
    if skipped > 0 || refused > 0 {
        return Err(());
    }
    Ok(false)
}

/// The checker-driven passes over every file's syntax-migrated text: bare
/// variants respell by the type their context expects, then failing
/// callables move to their failure edge. Returns the files either pass
/// refused, which keep their text on disk.
fn migrate_by_the_checker(
    planned: &mut [(&PathBuf, Vec<u8>, String)],
) -> std::collections::BTreeSet<PathBuf> {
    let mut texts: Vec<(PathBuf, String)> = planned
        .iter()
        .map(|(file, _, migrated)| ((*file).clone(), migrated.clone()))
        .collect();
    let sources: Vec<(&Path, &[u8])> = planned
        .iter()
        .map(|(file, original, _)| (file.as_path(), original.as_slice()))
        .collect();
    let mut refused = std::collections::BTreeSet::new();
    for refusal in migrate_variants::respell_bare_variants(&mut texts) {
        eprintln!(
            "Error: migration refused {}: {}",
            refusal_site(
                &sources,
                &texts,
                &refusal.file,
                refusal.line,
                refusal.column
            ),
            refusal.reason
        );
        refused.insert(refusal.file);
    }
    // A callable that fails through `?` or `return error` declares its
    // failure edge; which exits move with it is the checker's call too.
    let unconverted = texts.clone();
    let (refusals, notes) = migrate_fails::convert_failure_edges(&mut texts);
    for (refusal, prefix) in refusals
        .iter()
        .map(|refusal| (refusal, "Error: migration refused"))
        .chain(notes.iter().map(|note| (note, "note:")))
    {
        eprintln!(
            "{prefix} {}: {}",
            refusal_site(
                &sources,
                &unconverted,
                &refusal.file,
                refusal.line,
                refusal.column
            ),
            refusal.message
        );
    }
    refused.extend(refusals.into_iter().map(|refusal| refusal.file));
    for ((_, _, migrated), (_, respelled)) in planned.iter_mut().zip(texts) {
        *migrated = respelled;
    }
    refused
}

/// Where a position in a file's migrated text sits in the file itself. The
/// migrated text holds the file's tokens, reformatted and with retired
/// spellings respelled, so the two token streams are walked together.
fn refusal_site(
    sources: &[(&Path, &[u8])],
    texts: &[(PathBuf, String)],
    file: &Path,
    line: usize,
    column: usize,
) -> String {
    let canonical = |path: &Path| std::fs::canonicalize(path).ok();
    let wanted_file = canonical(file);
    let Some(index) = sources.iter().position(|(path, _)| {
        *path == file || (wanted_file.is_some() && canonical(path) == wanted_file)
    }) else {
        return format!("{}:{line}:{column}", file.display());
    };
    let (shown, original) = sources[index];
    let position = std::str::from_utf8(original).ok().and_then(|original| {
        let (_, migrated) = texts.get(index)?;
        let offset = line_col_to_offset(migrated, line, column);
        let offset = original_offset(original, migrated, offset)?;
        Some(crate::diagnostic::offset_to_line_col(original, offset))
    });
    match position {
        Some((line, column)) => format!("{}:{line}:{column}", shown.display()),
        None => format!(
            "{}:{line}:{column} (in the formatted text)",
            shown.display()
        ),
    }
}

/// The byte offset of a one-based line and column in `text`.
fn line_col_to_offset(text: &str, line: usize, column: usize) -> usize {
    let start = if line <= 1 {
        0
    } else {
        text.match_indices('\n')
            .nth(line - 2)
            .map_or(text.len(), |(offset, _)| offset + 1)
    };
    let line_text = text[start..].split('\n').next().unwrap_or_default();
    let within = line_text
        .char_indices()
        .nth(column.saturating_sub(1))
        .map_or(line_text.len(), |(offset, _)| offset);
    start + within
}

/// The offset in `original` of the token `offset` in `migrated` came from.
/// The token streams agree apart from the syntax migration's respellings; a
/// short look-ahead resynchronizes them past each one.
fn original_offset(original: &str, migrated: &str, offset: usize) -> Option<usize> {
    const LOOK_AHEAD: usize = 12;
    let tokens = |text: &str| -> Vec<std::ops::Range<usize>> {
        hew_lexer::Lexer::new(text)
            .map(|(_, span)| span.start..span.end)
            .collect()
    };
    let (from, to) = (tokens(original), tokens(migrated));
    let same = |i: usize, j: usize| match (from.get(i), to.get(j)) {
        (Some(a), Some(b)) => original[a.clone()] == migrated[b.clone()],
        _ => false,
    };
    let (mut i, mut j) = (0, 0);
    while let Some(token) = to.get(j) {
        if same(i, j) {
            if offset < token.end {
                let within = offset.saturating_sub(token.start);
                return Some(from[i].start + within.min(from[i].len()));
            }
            i += 1;
            j += 1;
            continue;
        }
        let (skip_from, skip_to) = (0..=LOOK_AHEAD * 2)
            .flat_map(|total| (0..=total).map(move |a| (a, total - a)))
            .find(|&(a, b)| a <= LOOK_AHEAD && b <= LOOK_AHEAD && same(i + a, j + b))?;
        if to[j..j + skip_to].iter().any(|token| offset < token.end) {
            return from.get(i).map(|token| token.start);
        }
        i += skip_from;
        j += skip_to;
    }
    Some(original.len())
}

/// Apply a migration plan: nothing is written unless every planned file still
/// holds the bytes the plan was built from.
fn apply_migrations(changed: &[(&PathBuf, Vec<u8>, String)]) -> Result<(), ()> {
    refuse_stale_inputs(changed)?;
    write_source_changes(changed, "Migrated")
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

fn refuse_stale_inputs(changed: &[(&PathBuf, Vec<u8>, String)]) -> Result<(), ()> {
    let stale = stale_source_inputs(changed);
    if stale.is_empty() {
        return Ok(());
    }
    for file in &stale {
        eprintln!("Error: {file} changed while it was being migrated");
    }
    eprintln!("no files were written; run the migration again");
    Err(())
}

/// Write each changed file in order. An I/O failure stops at that file and
/// names the files already updated and those still to do.
fn write_source_changes(changed: &[(&PathBuf, Vec<u8>, String)], action: &str) -> Result<(), ()> {
    for (index, (file, _, migrated)) in changed.iter().enumerate() {
        if let Err(error) = replace_file(file, migrated) {
            eprintln!("Error: cannot write {}: {error}", file.display());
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
/// its permissions, and a symbolic link keeps pointing at the migrated file.
fn replace_file(path: &Path, contents: &str) -> std::io::Result<()> {
    let target = std::fs::canonicalize(path)?;
    let directory = target.parent().unwrap_or_else(|| Path::new("."));
    let mut staged = tempfile::NamedTempFile::new_in(directory)?;
    staged.write_all(contents.as_bytes())?;
    staged
        .as_file()
        .set_permissions(std::fs::metadata(&target)?.permissions())?;
    staged.persist(&target).map_err(|error| error.error)?;
    Ok(())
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
            eprintln!("Error: {input_name}: formatter refused to rewrite the file: {e}");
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
    let project_dir = if let Some(ref name) = a.name {
        let dir = std::path::PathBuf::from(name);
        if let Err(e) = std::fs::create_dir_all(&dir) {
            eprintln!("Error: cannot create directory '{}': {e}", dir.display());
            std::process::exit(1);
        }
        dir
    } else {
        std::env::current_dir().unwrap_or_else(|e| {
            eprintln!("Error: cannot determine current directory: {e}");
            std::process::exit(1);
        })
    };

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
    let project_dir = std::path::PathBuf::from(&a.name);
    if let Err(e) = std::fs::create_dir_all(&project_dir) {
        eprintln!(
            "Error: cannot create directory '{}': {e}",
            project_dir.display()
        );
        std::process::exit(1);
    }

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
/// itself is unset and a compiled-in default is in effect.
fn cmd_env() {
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

    // HEW_CC has no reader yet (V060-FD-3): report the raw env value, with
    // no resolved default to fall back to.
    match std::env::var("HEW_CC") {
        Ok(value) => println!("HEW_CC={value}"),
        Err(_) => println!("HEW_CC= (default)"),
    }
}

// ---------------------------------------------------------------------------
// Linked command libraries
// ---------------------------------------------------------------------------

fn cmd_observe(options: &args::ObserveArgs) {
    if let Err(error) = hew_observe::run(options) {
        eprintln!("Error: {error}");
        std::process::exit(1);
    }
}

fn cmd_lsp(options: &args::LspArgs) {
    if let Err(error) = hew_lsp::run(options) {
        eprintln!("Error: {error}");
        std::process::exit(1);
    }
}

// ---------------------------------------------------------------------------
// Helper utilities
// ---------------------------------------------------------------------------

#[cfg(test)]
mod embedded_stdlib_tests {
    use super::is_embedded_stdlib_substrate;
    use std::path::PathBuf;

    #[test]
    fn embedded_stdlib_substrates_require_their_canonical_checkout_path() {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("hew-cli is in the workspace root")
            .to_path_buf();
        assert!(is_embedded_stdlib_substrate(
            &root.join("std/builtins.hew").display().to_string(),
            "std/builtins.hew"
        ));
        assert!(is_embedded_stdlib_substrate(
            &root.join("std/prelude.hew").display().to_string(),
            "std/prelude.hew"
        ));
        assert!(!is_embedded_stdlib_substrate(
            &root.join("std/prelude.hew").display().to_string(),
            "std/builtins.hew"
        ));
    }
}

#[cfg(test)]
mod migration_apply_tests {
    use super::apply_migrations;
    use std::path::PathBuf;

    #[test]
    fn an_input_changed_after_planning_leaves_every_file_unwritten() {
        let dir = tempfile::tempdir().unwrap();
        let first = dir.path().join("first.hew");
        let second = dir.path().join("second.hew");
        std::fs::write(&first, "before one").unwrap();
        std::fs::write(&second, "before two").unwrap();
        let plan: Vec<(&PathBuf, Vec<u8>, String)> = vec![
            (&first, b"before one".to_vec(), "after one".to_string()),
            (&second, b"before two".to_vec(), "after two".to_string()),
        ];

        std::fs::write(&second, "edited since the preview").unwrap();
        assert!(apply_migrations(&plan).is_err());
        assert_eq!(std::fs::read_to_string(&first).unwrap(), "before one");
        assert_eq!(
            std::fs::read_to_string(&second).unwrap(),
            "edited since the preview"
        );

        // Negative control: with the inputs as planned, both files are written.
        std::fs::write(&second, "before two").unwrap();
        assert!(apply_migrations(&plan).is_ok());
        assert_eq!(std::fs::read_to_string(&first).unwrap(), "after one");
        assert_eq!(std::fs::read_to_string(&second).unwrap(), "after two");
    }
}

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
}
