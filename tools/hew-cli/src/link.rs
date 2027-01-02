//! Linker invocation: drives `cc` (or `wasm-ld` for WASM targets) to produce
//! the final binary from the object file emitted by Hew's Rust codegen-rs
//! backend and the combined Hew library (`libhew.a`).

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, PoisonError};

use crate::diagnostic::emit_plain_diagnostic_line;
use crate::failure::{Failure, Kind};
use crate::target::{DebugInfoLayout, EntryAlias, TargetArch, TargetOs, TargetSpec};
use hew_codegen::Sanitizer;
use hew_mir::physical::debug_names::C_ENTRY_DEBUG_NAME;

/// The linker to use where it is installed: lld is about 20 times faster than
/// GNU ld for large static libraries. macOS links with Apple's system linker:
/// Homebrew's ld64.lld cannot read the TAPI stubs in current Xcode SDKs
/// (`unknown architecture arm64e.x1`), and people who install Hew have the
/// Command Line Tools linker, not Homebrew lld.
const FAST_LINKER: Option<&str> = if cfg!(target_os = "macos") {
    None
} else if cfg!(target_os = "windows") {
    Some("lld-link")
} else {
    Some("ld.lld")
};

#[derive(Debug, Clone, PartialEq, Eq)]
struct NativeCompiler {
    program: String,
    accepts_target_flag: bool,
}

#[derive(Debug)]
enum LinkerProbeError {
    CommandUnavailable {
        probe: &'static str,
        command: String,
        source: std::io::Error,
    },
    CommandFailed {
        probe: &'static str,
        command: String,
        status: std::process::ExitStatus,
        stderr: String,
    },
    NonUtf8Stdout {
        probe: &'static str,
        command: String,
    },
    EmptyStdout {
        probe: &'static str,
        command: String,
    },
    MissingArtifact {
        probe: &'static str,
        artifact: &'static str,
        tried: Vec<std::path::PathBuf>,
    },
    NoSuitableTool {
        probe: &'static str,
        tool_kind: &'static str,
        tried: Vec<String>,
    },
}

impl std::fmt::Display for LinkerProbeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::CommandUnavailable {
                probe,
                command,
                source,
            } => {
                write!(f, "{probe} failed: could not run `{command}`: {source}")
            }
            Self::CommandFailed {
                probe,
                command,
                status,
                stderr,
            } => {
                write!(f, "{probe} failed: `{command}` exited with status {status}")?;
                if !stderr.is_empty() {
                    write!(f, " ({stderr})")?;
                }
                Ok(())
            }
            Self::NonUtf8Stdout { probe, command } => {
                write!(f, "{probe} failed: `{command}` produced non-UTF-8 stdout")
            }
            Self::EmptyStdout { probe, command } => {
                write!(f, "{probe} failed: `{command}` returned empty stdout")
            }
            Self::MissingArtifact {
                probe,
                artifact,
                tried,
            } => {
                write!(f, "{probe} failed: could not find {artifact}")?;
                if !tried.is_empty() {
                    write!(
                        f,
                        "; tried: {}",
                        tried
                            .iter()
                            .map(|path| path.display().to_string())
                            .collect::<Vec<_>>()
                            .join(", ")
                    )?;
                }
                Ok(())
            }
            Self::NoSuitableTool {
                probe,
                tool_kind,
                tried,
            } => {
                write!(f, "{probe} failed: could not find a usable {tool_kind}")?;
                if !tried.is_empty() {
                    write!(f, "; tried: {}", tried.join(", "))?;
                }
                Ok(())
            }
        }
    }
}

/// How a native program links the Hew runtime and standard library.
///
/// System libraries (the C library, `libm`, platform frameworks) are linked
/// dynamically in both modes, as each platform expects.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, clap::ValueEnum)]
pub enum RuntimeLink {
    /// Copy the runtime into the program (`libhew.a`). The binary runs on any
    /// compatible system without Hew installed, and upgrading or removing Hew
    /// never affects it.
    #[default]
    Static,
    /// Load the shared runtime of this Hew release at run time
    /// (`libhew.so.<version>`, `libhew.<version>.dylib`). Smaller binaries that
    /// share one runtime; the program needs that runtime installed to run.
    Dynamic,
}

/// Link-step choices that do not change the compiled code.
#[derive(Debug, Clone, Default)]
pub struct LinkOptions {
    pub runtime: RuntimeLink,
    /// The program runs here and is then deleted, so it loads the shared
    /// runtime where it can, which links in a fraction of the time. It still
    /// gets its own copy without a shared runtime beside the compiler, with
    /// native libraries of its own, for a debugger, and when instrumented.
    pub temporary: bool,
    /// Run-time search directories for the shared runtime, replacing the
    /// defaults. `None` keeps the defaults; only meaningful when `runtime` is
    /// [`RuntimeLink::Dynamic`].
    pub rpath: Option<Vec<String>>,
    /// Record no build-machine directory in the default search path: only
    /// the program-relative entries. Set when a build trims paths
    /// (`--trim-paths`, the `--release` default), so such a program is
    /// reproducible and names no install location.
    pub relocatable: bool,
}

/// The Hew release this compiler is, which names its shared runtime.
pub(crate) const HEW_RELEASE: &str = env!("CARGO_PKG_VERSION");

/// The C driver and the runtime archive a native build links with, each found
/// or explained.
pub(crate) fn native_requirements() -> (Result<String, String>, Result<String, String>) {
    let target = match TargetSpec::from_requested(None) {
        Ok(target) => target,
        Err(error) => return (Err(error.clone()), Err(error)),
    };
    let driver = select_native_compiler(&target).map(|compiler| compiler.program);
    let runtime = find_hew_lib(target.hew_lib_name(), target.normalized_triple(), true);
    (driver, runtime)
}

/// What a C program needs on its link line beside a Hew object: the host's
/// runtime archive, then the system libraries the archive uses.
pub(crate) fn host_link_args() -> Result<Vec<String>, String> {
    let target = TargetSpec::from_requested(None)?;
    let mut args = vec![find_hew_lib(
        target.hew_lib_name(),
        target.normalized_triple(),
        true,
    )?];
    args.extend(
        target
            .native_link_plan()
            .platform_libs
            .iter()
            .map(ToString::to_string),
    );
    Ok(args)
}

/// The C compiler that links for `target`.
pub(crate) fn native_driver(target: &TargetSpec) -> Result<String, String> {
    Ok(select_native_compiler(target)?.program)
}

/// The linker a WASI build uses, when it and the wasm runtime are installed.
pub(crate) fn wasm_requirements() -> Result<String, String> {
    let linker = find_wasm_ld().map_err(|error| error.to_string())?;
    let exe = std::env::current_exe().map_err(|error| error.to_string())?;
    let directory = exe.parent().ok_or("the compiler has no directory")?;
    find_wasm_link_libs(directory, "wasm32-wasip1")?;
    Ok(linker)
}

/// Something the linker needs is not installed or does not run.
fn missing_tool(message: impl std::fmt::Display) -> Failure {
    Failure::new(Kind::Toolchain, message)
}

/// Link an object file with the combined Hew library into a native executable
/// (or `.wasm` binary when the target triple indicates a WASM platform).
///
/// When `debug` is `true`, debug symbols are preserved (no stripping).
///
/// # Errors
///
/// Returns a human-readable message when the linker cannot be invoked or exits
/// with a non-zero status.
pub fn link_executable(
    object_path: &str,
    output_path: &str,
    target: &TargetSpec,
    extra_libs: &[String],
    debug: bool,
) -> Result<(), Failure> {
    link_executable_with_hew_lib(
        &[object_path.into()],
        output_path,
        target,
        extra_libs,
        debug,
        None,
        &LinkOptions::default(),
    )
}

/// Link a program's objects with an optional, already-resolved Hew runtime archive.
///
/// Supplying `hew_lib` prevents in-process callers from accidentally resolving
/// the archive relative to their host executable rather than the compiler
/// whose pipeline they are invoking.
#[expect(
    clippy::too_many_lines,
    reason = "the link plan is assembled and executed at one boundary"
)]
pub(crate) fn link_executable_with_hew_lib(
    objects: &[std::path::PathBuf],
    output_path: &str,
    target: &TargetSpec,
    extra_libs: &[String],
    debug: bool,
    hew_lib: Option<&std::path::Path>,
    link: &LinkOptions,
) -> Result<(), Failure> {
    validate_link_options(target, link).map_err(|error| Failure::new(Kind::Usage, error))?;
    if target.is_wasm() {
        return link_wasm(objects, output_path, target.normalized_triple());
    }

    if !target.can_link_with_host_tools() {
        return Err(Failure::new(
            Kind::Usage,
            target.unsupported_native_link_error(),
        ));
    }

    // Platform decisions below derive from the target's plan, not the host
    // `#[cfg]`.
    let plan = target.native_link_plan();

    // An output path starting with '-' would be read as a cc flag.
    let safe_output = if output_path.starts_with('-') {
        format!("./{output_path}")
    } else {
        output_path.to_string()
    };

    // Prefer clang; host-native Unix installs may only have GCC `cc`, which
    // works as long as no clang-only flag such as `-target` is passed.
    let compiler = select_native_compiler(target).map_err(missing_tool)?;

    // An `instrument-coverage` libhew.a (`make coverage-runtime`) references
    // the profiler runtime as an undefined symbol: rustc bundles it only when
    // rustc links the final artifact, never into a `staticlib`. Without
    // clang's `-fprofile-instr-generate` at link time the counters are never
    // written and dead-strip drops the coverage sections. Used only by the
    // coverage harness; there is no first-class `hew build --coverage` yet.
    let coverage_instrument = coverage_instrument_enabled(
        &compiler.program,
        std::env::var_os("HEW_COVERAGE").as_deref() == Some(std::ffi::OsStr::new("1")),
    );

    let sanitizer = requested_sanitizer();
    validate_sanitizer_linker(&compiler, sanitizer).map_err(missing_tool)?;
    let instrumented = sanitizer.is_some() || coverage_instrument;
    let shared_runtime = (link.temporary && extra_libs.is_empty() && !debug && !instrumented)
        .then(|| find_shared_hew_lib(target).ok())
        .flatten();
    let dynamic = link.runtime == RuntimeLink::Dynamic || shared_runtime.is_some();
    if dynamic && instrumented {
        return Err(Failure::new(
            Kind::Usage,
            format!(
                "--link=dynamic cannot be combined with {}; the instrumented runtime \
             is only built as a static archive",
                match sanitizer {
                    Some(Sanitizer::Address) => "HEW_SANITIZE_ADDRESS=1",
                    Some(Sanitizer::Thread) => "HEW_SANITIZE_THREAD=1",
                    None => "HEW_COVERAGE=1",
                }
            ),
        ));
    }

    // A compiler running from a Cargo profile links the archive built in the
    // same profile family; picking an older release-lib sibling would
    // silently run stale runtime code.
    let hew_lib = match (shared_runtime, hew_lib) {
        (Some(shared), _) => shared,
        (None, Some(path)) if path.is_file() => path.display().to_string(),
        (None, Some(path)) => {
            return Err(missing_tool(format!(
                "Hew runtime archive is missing at `{}`",
                path.display()
            )));
        }
        (None, None) if dynamic => find_shared_hew_lib(target).map_err(missing_tool)?,
        (None, None) => find_hew_lib(
            target.hew_lib_name(),
            target.normalized_triple(),
            target.can_run_on_host(),
        )
        .map_err(missing_tool)?,
    };

    refuse_runtime_symbol_redefinitions(std::path::Path::new(&hew_lib), extra_libs)
        .map_err(|error| Failure::new(Kind::Link, error))?;

    let mut cmd = std::process::Command::new(&compiler.program);

    if let Some(linker) = FAST_LINKER.filter(|linker| has_tool(linker)) {
        // GCC and clang name ld.lld by its flavour alone.
        let flavour = linker.strip_prefix("ld.").unwrap_or(linker);
        cmd.arg(format!("-fuse-ld={flavour}"));
    }

    // GCC `cc` rejects `-target`, but for host-native links its default
    // target is already correct.
    if compiler.accepts_target_flag {
        cmd.arg("-target").arg(target.linker_triple());
    }

    // Before the inputs, so the driver resolves libhew.a's undefined
    // profiler references.
    if coverage_instrument {
        cmd.arg("-fprofile-instr-generate");
    }

    // Before the inputs, so the driver resolves the sanitizer's entry points
    // before scanning libhew.a. Needed at both compile and link; omitting
    // either silently produces a binary where the sanitizer reports nothing.
    if let Some(sanitizer) = sanitizer {
        cmd.arg(sanitizer.driver_flag());
    }

    // libhew.a is the only provider of runtime and stdlib symbols. Any second
    // runtime-carrying archive (a staticlib bundles its transitive rlibs)
    // fails the link on duplicate `hew_*` symbols.
    cmd.args(objects).arg(&hew_lib);

    cmd.arg("-o").arg(&safe_output);

    // The program records the runtime's versioned name (its SONAME or
    // install name) and finds it at run time through these directories.
    if dynamic {
        let search = link.rpath.clone().unwrap_or_else(|| {
            default_runtime_search_path(target, std::path::Path::new(&hew_lib), link.relocatable)
        });
        cmd.args(runtime_search_path_flags(target, &search));
    }

    if debug {
        cmd.arg("-g");
    }
    cmd.args(plan.build_id_flags);
    cmd.args(entry_alias_flags(plan.entry));

    add_debug_info_flags(&mut cmd, plan.debug_layout, &compiler, debug, &safe_output);

    // Coverage builds skip GC and stripping so `llvm-cov` can read back the
    // `__llvm_prf_*`/`__llvm_cov*` sections and the symbol table.
    if !coverage_instrument {
        cmd.args(plan.gc_flags);
    }
    // Sanitizer reports need function symbols even when source debug metadata
    // is not requested, including frames inside the linked runtime.
    if !debug && !coverage_instrument && sanitizer.is_none() {
        cmd.args(plan.strip_flags);
    }

    // Anchor the SDK explicitly so the linker finds system frameworks even
    // when invoked from a non-standard PATH (e.g. CI without Xcode on PATH).
    if plan.needs_darwin_sdk {
        if let Some(sdk) = find_darwin_sdk() {
            cmd.arg("-isysroot").arg(sdk);
        }
    }

    // Debian/Ubuntu cross libc linker scripts under /usr/<arch-tuple>/lib use
    // absolute paths, so do not pass that directory as --sysroot.  Instead,
    // point clang at the installed GCC cross toolchain so it finds crtbeginS.o
    // and libgcc while keeping "/" as the effective sysroot for those scripts.
    #[cfg(target_os = "linux")]
    if let Some(gcc_toolchain) = find_linux_cross_gcc_toolchain(target) {
        cmd.arg(format!("--gcc-toolchain={gcc_toolchain}"));
    }

    // Clang defaults to the static CRT (libcmt) but the Rust-compiled runtime
    // uses the DLL CRT (msvcrt).  Override so the CRT linkage matches.
    if plan.needs_windows_crt_fixup {
        cmd.args(["-Wl,/NODEFAULTLIB:libcmt", "-Wl,/DEFAULTLIB:msvcrt"]);
    }

    cmd.args(plan.main_stack_flags);

    cmd.args(plan.platform_libs);

    for lib in extra_libs {
        cmd.arg(lib);
    }
    // The coverage harness names rustc's own profile writer here so every
    // compile path (`hew build`, `hew test`, `hew tool compile`) links the
    // writer that matches the instrumented runtime's counter format.
    if coverage_instrument {
        if let Some(profiler) = std::env::var_os("HEW_COVERAGE_PROFILER") {
            cmd.arg(profiler);
        }
    }

    // Native packages and `--link-lib` staticlibs leave runtime symbols
    // undefined. A single-pass ELF archive linker only pulls members for
    // already-pending symbols, so libhew.a is repeated after them; Mach-O
    // resolves archives as a set, and a repeated archive never double-defines.
    cmd.arg(&hew_lib);

    let output = cmd
        .output()
        .map_err(|e| missing_tool(format!("cannot invoke linker: {e}")))?;

    // `hew run` shares this stderr with the program it runs, so benign linker
    // warnings on success would look like program output. Linker stderr is
    // surfaced only when the link fails.
    let stderr_text = String::from_utf8_lossy(&output.stderr);

    for line in linker_stderr_diagnostics(&stderr_text, output.status.success()) {
        emit_plain_diagnostic_line(&line);
    }

    if !output.status.success() {
        return Err(Failure::new(Kind::Link, "linking failed"));
    }

    if debug {
        finish_linked_debug_info(plan.debug_layout, &compiler, &safe_output);
    }
    // A stripped image has no symbol table left to clean.
    let symbols_kept = debug || coverage_instrument || sanitizer.is_some();
    if plan.entry == EntryAlias::Defsym && symbols_kept {
        strip_main_alias(&safe_output);
    }

    Ok(())
}

/// The linker flags that bind the C runtime's `main` to the compiler's C
/// entry, [`C_ENTRY_DEBUG_NAME`].
fn entry_alias_flags(alias: EntryAlias) -> Vec<String> {
    match alias {
        EntryAlias::Defsym => vec![format!("-Wl,--defsym=main={C_ENTRY_DEBUG_NAME}")],
        // Mach-O prefixes C symbols with an underscore.
        EntryAlias::DarwinEntry => vec![format!("-Wl,-e,_{C_ENTRY_DEBUG_NAME}")],
        // lld-link infers the entry and subsystem from a defined `main`, which
        // an alternate name does not provide, so both are stated.
        EntryAlias::MsvcAlternateName => vec![
            format!("-Wl,/alternatename:main={C_ENTRY_DEBUG_NAME}"),
            "-Wl,/entry:mainCRTStartup".to_string(),
            "-Wl,/subsystem:console".to_string(),
        ],
        EntryAlias::None => Vec::new(),
    }
}

/// Remove the `main` alias `--defsym` left in the symbol table, so a
/// debugger's `break main` resolves only the Hew entry. The C runtime's
/// reference to `main` was resolved at link time and does not need it. The
/// image runs either way, so a missing or failing tool only warns.
fn strip_main_alias(binary: &str) {
    let Some(objcopy) = ["llvm-objcopy", "objcopy"]
        .into_iter()
        .find(|tool| has_tool(tool))
    else {
        hew_compile::errln!("warning: no objcopy on PATH; `break main` also stops in the C entry");
        return;
    };
    match std::process::Command::new(objcopy)
        .arg("--strip-symbol=main")
        .arg(binary)
        .output()
    {
        Ok(output) if output.status.success() => {}
        Ok(output) => hew_compile::errln!(
            "warning: {objcopy} could not remove the main alias: {}",
            String::from_utf8_lossy(&output.stderr).trim()
        ),
        Err(error) => hew_compile::errln!("warning: cannot run {objcopy}: {error}"),
    }
}

/// Post-link work on a debug link's DWARF.
fn finish_linked_debug_info(layout: DebugInfoLayout, compiler: &NativeCompiler, binary: &str) {
    match layout {
        DebugInfoLayout::ElfDwarf => {
            if let DwarfShrink::Refused(reason) = shrink_elf_dwarf(compiler, binary) {
                hew_compile::errln!("warning: {reason}; debug info left as linked");
            }
        }
        // ── dSYM for Darwin debug builds ──────────────────────────────
        // The Darwin linker leaves DWARF in the objects and writes a debug
        // map (OSO stabs) naming them. dsymutil gathers it into a .dSYM
        // beside the binary while the object still exists, then the stabs
        // are stripped so a moved binary names no build paths and lldb
        // matches the dSYM by UUID.
        DebugInfoLayout::DarwinDsym => build_darwin_dsym(binary),
        DebugInfoLayout::WindowsPdb | DebugInfoLayout::Unsupported => {}
    }
}

/// The linker flags that decide where a link's debug info goes.
fn add_debug_info_flags(
    cmd: &mut std::process::Command,
    layout: DebugInfoLayout,
    compiler: &NativeCompiler,
    debug: bool,
    output: &str,
) {
    match layout {
        // ── Windows CodeView PDB ──────────────────────────────────────
        // lld-link writes the CodeView records codegen emits for windows-msvc
        // to a PDB only when asked: `/DEBUG:FULL` (complete line and local
        // info, not the `/DEBUG:GHASH` fast-link variant) and `/PDB:` naming
        // the sidecar beside the `.exe`. `/PDBALTPATH:%_PDB%` records the bare
        // file name in the executable's debug directory, so cdb and WinDbg find
        // the PDB beside the executable from any directory and no build path
        // is embedded. `/NOIMPLIB` stops the runtime's exported symbols from
        // leaving a stray import library beside every program.
        // `/Brepro` writes a hash of the image where the time of the link would
        // go, so the same program always links to the same file.
        DebugInfoLayout::WindowsPdb => {
            if debug {
                cmd.arg("-Wl,/DEBUG:FULL");
                cmd.arg(format!("-Wl,/PDB:{}", pdb_output_path(output)));
                cmd.arg("-Wl,/PDBALTPATH:%_PDB%");
                if let Some(natvis) = installed_natvis() {
                    cmd.arg(format!("-Wl,/NATVIS:{}", natvis.display()));
                }
            }
            cmd.arg("-Wl,/NOIMPLIB");
            cmd.arg("-Wl,/Brepro");
        }
        // zstd-compressed DWARF is several times smaller on disk and loads
        // faster; the flag needs a linker built with zstd, probed once.
        DebugInfoLayout::ElfDwarf if debug && compressed_debug_sections(compiler) => {
            cmd.arg(ZSTD_DEBUG_SECTIONS);
        }
        DebugInfoLayout::ElfDwarf | DebugInfoLayout::DarwinDsym | DebugInfoLayout::Unsupported => {}
    }
}

/// A runtime function every program's entry calls (it drops the entry's
/// fault slot), so its line lookup shows whether a DWARF rewrite kept the
/// runtime's line tables readable.
const DWARF_PROBE_SYMBOL: &str = "hew_fault_drop";

/// What [`shrink_elf_dwarf`] did to a linked binary.
#[derive(Debug, PartialEq, Eq)]
enum DwarfShrink {
    /// The binary now carries only the DWARF of code the link kept.
    Shrunk,
    /// The binary is unchanged: the LLVM tools are absent, the linked binary
    /// has no line lookup for [`DWARF_PROBE_SYMBOL`] to check a rewrite
    /// against, or the tools are too old to keep that lookup.
    Skipped,
    /// The rewrite failed; the binary is unchanged.
    Refused(String),
}

/// Drop the DWARF of code the link discarded, then recompress what remains.
///
/// `--gc-sections` drops unused runtime code but the linker still copies its
/// debug info; `llvm-dwarfutil --garbage-collection` removes it, roughly
/// halving a `-g` binary. The rewrite replaces the binary only when
/// `llvm-symbolizer` maps [`DWARF_PROBE_SYMBOL`] to a source line both before
/// and after it.
fn shrink_elf_dwarf(compiler: &NativeCompiler, binary: &str) -> DwarfShrink {
    let Some(tools) = dwarf_rewrite_tools() else {
        return DwarfShrink::Skipped;
    };
    if !resolves_probe_line(&tools.symbolizer, std::path::Path::new(binary)) {
        return DwarfShrink::Skipped;
    }
    let dir = std::path::Path::new(binary)
        .parent()
        .filter(|dir| !dir.as_os_str().is_empty())
        .unwrap_or(std::path::Path::new("."));
    let shrunk = match tempfile::NamedTempFile::new_in(dir) {
        Ok(file) => file.into_temp_path(),
        Err(error) => {
            return DwarfShrink::Refused(format!("cannot create a file beside {binary}: {error}"))
        }
    };
    let mut gc = std::process::Command::new(&tools.dwarfutil);
    gc.arg("--garbage-collection").arg(binary).arg(&shrunk);
    let mut steps = vec![gc];
    if compressed_debug_sections(compiler) {
        let mut compress = std::process::Command::new(&tools.objcopy);
        compress.arg("--compress-debug-sections=zstd").arg(&shrunk);
        steps.push(compress);
    }
    for mut step in steps {
        let program = step.get_program().to_string_lossy().into_owned();
        match step.output() {
            Ok(output) if output.status.success() => {}
            Ok(output) => {
                return DwarfShrink::Refused(format!("{program} exited with {}", output.status));
            }
            Err(error) => return DwarfShrink::Refused(format!("cannot run {program}: {error}")),
        }
    }
    if !resolves_probe_line(&tools.symbolizer, &shrunk) {
        return DwarfShrink::Skipped;
    }
    match shrunk.persist(binary) {
        Ok(()) => DwarfShrink::Shrunk,
        Err(error) => DwarfShrink::Refused(format!("cannot replace {binary}: {error}")),
    }
}

/// LLVM majors to probe for versioned tools, newest first: the release this
/// compiler was built against (`llvm-version.env`) down to the oldest a
/// distribution package can still serve.
fn llvm_majors_newest_first() -> impl Iterator<Item = u32> {
    let major: u32 = env!("HEW_LLVM_MAJOR").parse().expect("LLVM major version");
    (17..=major).rev()
}

/// The LLVM tools a DWARF rewrite needs, found once per process.
struct DwarfRewriteTools {
    dwarfutil: String,
    objcopy: String,
    symbolizer: String,
}

fn dwarf_rewrite_tools() -> Option<&'static DwarfRewriteTools> {
    static TOOLS: std::sync::OnceLock<Option<DwarfRewriteTools>> = std::sync::OnceLock::new();
    TOOLS
        .get_or_init(|| {
            // Prefer the matching version, then the toolchain on PATH. Older
            // distribution packages remain usable when the line probe passes.
            let first = |tool: &str| {
                let mut majors = llvm_majors_newest_first();
                let newest = majors.next().map(|major| format!("{tool}-{major}"));
                newest
                    .into_iter()
                    .chain(std::iter::once(tool.to_owned()))
                    .chain(majors.map(|major| format!("{tool}-{major}")))
                    .find(|name| has_tool(name))
            };
            Some(DwarfRewriteTools {
                dwarfutil: first("llvm-dwarfutil")?,
                objcopy: first("llvm-objcopy")?,
                symbolizer: first("llvm-symbolizer")?,
            })
        })
        .as_ref()
}

/// Whether `llvm-symbolizer` maps [`DWARF_PROBE_SYMBOL`] to a source line.
fn resolves_probe_line(symbolizer: &str, binary: &std::path::Path) -> bool {
    std::process::Command::new(symbolizer)
        .args(["--no-inlines", "--functions=none", "--obj"])
        .arg(binary)
        .arg(DWARF_PROBE_SYMBOL)
        .stderr(std::process::Stdio::null())
        .output()
        .is_ok_and(|output| {
            // `file:line:column` on success, `??:0:0` when the lookup fails.
            String::from_utf8_lossy(&output.stdout)
                .lines()
                .next()
                .is_some_and(|line| !line.starts_with("??"))
        })
}

/// The zstd DWARF compression flag for an ELF debug link.
const ZSTD_DEBUG_SECTIONS: &str = "-Wl,--compress-debug-sections=zstd";

/// Whether the selected driver and linker accept zstd-compressed DWARF.
///
/// Probed once per process by linking an empty program with the flag: a
/// linker built without zstd rejects it, and its absence only costs size.
fn compressed_debug_sections(compiler: &NativeCompiler) -> bool {
    static SUPPORTED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *SUPPORTED.get_or_init(|| probe_compressed_debug_sections(compiler))
}

fn probe_compressed_debug_sections(compiler: &NativeCompiler) -> bool {
    let Ok(dir) = tempfile::tempdir() else {
        return false;
    };
    let source = dir.path().join("probe.c");
    if std::fs::write(&source, "int main(void) { return 0; }\n").is_err() {
        return false;
    }
    let mut cmd = std::process::Command::new(&compiler.program);
    #[cfg(not(any(target_os = "windows", target_os = "macos")))]
    if has_tool("ld.lld") {
        cmd.arg("-fuse-ld=lld");
    }
    cmd.arg("-g")
        .arg(ZSTD_DEBUG_SECTIONS)
        .arg(&source)
        .arg("-o")
        .arg(dir.path().join("probe"))
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .status()
        .is_ok_and(|status| status.success())
}

/// Gather a Darwin debug link's DWARF into `<binary>.dSYM` and strip the
/// debug map from the binary.
///
/// The target is linkable only on a macOS host, where `dsymutil` and `strip`
/// ship with the Command Line Tools. Failure is non-fatal: the binary still
/// runs, and the warning says what the debugger will lack.
fn build_darwin_dsym(binary_path: &str) {
    let Some(dsymutil) = ["dsymutil", "llvm-dsymutil"]
        .into_iter()
        .find(|tool| has_tool(tool))
    else {
        hew_compile::errln!(
            "warning: dsymutil not found; no .dSYM was written and lldb will show no Hew source"
        );
        return;
    };
    match std::process::Command::new(dsymutil)
        .arg(binary_path)
        .status()
    {
        Ok(status) if status.success() => {}
        Ok(status) => {
            hew_compile::errln!(
                "warning: dsymutil exited with {status}; the .dSYM may be incomplete"
            );
            return;
        }
        Err(error) => {
            hew_compile::errln!("warning: cannot run dsymutil: {error}");
            return;
        }
    }
    // `strip -S` removes the OSO stabs (absolute object paths) and keeps the
    // symbol table; the dSYM already holds everything they pointed at.
    match std::process::Command::new("strip")
        .arg("-S")
        .arg(binary_path)
        .status()
    {
        Ok(status) if status.success() => {}
        Ok(status) => {
            hew_compile::errln!("warning: strip -S exited with {status}; object paths remain");
        }
        Err(error) => {
            hew_compile::errln!("warning: cannot run strip -S: {error}; object paths remain");
        }
    }
}

/// Derive the PDB sidecar path for a Windows debug link from the executable
/// output path: replace a trailing `.exe` (in any case, as Windows paths are
/// case-insensitive) with `.pdb`, otherwise append `.pdb`.
///
/// The PDB sits beside the `.exe` with the same stem, where cdb, `WinDbg` and
/// Visual Studio look for the bare name `/PDBALTPATH:%_PDB%` records.
fn pdb_output_path(output: &str) -> String {
    let stem_end = output.len().saturating_sub(".exe".len());
    match output.get(stem_end..) {
        Some(suffix) if suffix.eq_ignore_ascii_case(".exe") => {
            format!("{}.pdb", &output[..stem_end])
        }
        _ => format!("{output}.pdb"),
    }
}

/// The directory holding the debugger helpers (`hew-gdb.py`, `hew_lldb.py`,
/// `hew.natvis` and the init files): `<prefix>/share/hew` beside an installed
/// `bin/hew`, or `scripts/debug` beside a checkout's `target/<profile>/hew`.
pub(crate) fn debug_script_dir() -> Option<PathBuf> {
    let exe = std::env::current_exe().ok()?.canonicalize().ok()?;
    let bin = exe.parent()?;
    // Cargo may put this checkout's compiler on another volume. Load
    // executable scripts from the build tree only for that compiler, never
    // from the project being debugged or a relocated installation.
    #[cfg(debug_assertions)]
    let checkout = Path::new(env!("OUT_DIR"))
        .ancestors()
        .nth(3)
        .and_then(|profile| profile.canonicalize().ok())
        .filter(|profile| profile == bin)
        .map(|_| Path::new(env!("CARGO_MANIFEST_DIR")).join("../../scripts/debug"));
    #[cfg(not(debug_assertions))]
    let checkout: Option<PathBuf> = None;
    [bin.join("../share/hew"), bin.join("../../scripts/debug")]
        .into_iter()
        .chain(checkout)
        .find(|dir| dir.join("hew-gdb.py").is_file())
        .and_then(|dir| dir.canonicalize().ok())
}

/// The installed Visual Studio visualizer, embedded in a debug PDB when the
/// installation ships it.
fn installed_natvis() -> Option<PathBuf> {
    debug_script_dir()
        .map(|dir| dir.join("hew.natvis"))
        .filter(|natvis| natvis.is_file())
}

/// Reject an unsupported split before the linker replaces an existing binary.
pub(crate) fn validate_split_debug(target: &TargetSpec) -> Result<(), Failure> {
    let layout = target.native_link_plan().debug_layout;
    if layout != DebugInfoLayout::ElfDwarf {
        return Err(Failure::new(
            Kind::Usage,
            format!(
                "--split-debug applies to ELF targets; {} keeps its debug info in a {}",
                target.normalized_triple(),
                match layout {
                    DebugInfoLayout::DarwinDsym => ".dSYM beside the binary already",
                    DebugInfoLayout::WindowsPdb => ".pdb beside the executable already",
                    _ => "form no debugger reads",
                }
            ),
        ));
    }
    Ok(())
}

/// Finish a `hew build -g` binary's debug info and describe where it lives.
///
/// With `split`, ELF DWARF moves from the binary into `<binary>.debug`,
/// which the binary names in `.gnu_debuglink` beside its build-id; gdb
/// loads it from the same directory or from a `.build-id/` tree. Each
/// returned line names one artefact and the identity a debugger matches it
/// by.
///
/// # Errors
///
/// Returns a message when the split tools fail.
pub(crate) fn finish_debug_output(
    binary: &Path,
    target: &TargetSpec,
    split: bool,
) -> Result<Vec<String>, Failure> {
    match target.native_link_plan().debug_layout {
        DebugInfoLayout::ElfDwarf => {
            let identity = binary_identity(binary)
                .map(|id| format!(" ({id})"))
                .unwrap_or_default();
            if split {
                let debug_file = split_elf_debug_info(binary)?;
                Ok(vec![format!(
                    "Debug info {}{identity}",
                    debug_file.display()
                )])
            } else {
                Ok(vec![format!("Debug info embedded{identity}")])
            }
        }
        DebugInfoLayout::DarwinDsym => {
            let dsym = PathBuf::from(format!("{}.dSYM", binary.display()));
            let dwarf = binary
                .file_name()
                .map(|name| dsym.join("Contents/Resources/DWARF").join(name));
            match dwarf.as_deref().and_then(binary_identity) {
                Some(uuid) => Ok(vec![format!("dSYM {} ({uuid})", dsym.display())]),
                None => Ok(vec![format!("dSYM missing: {}", dsym.display())]),
            }
        }
        DebugInfoLayout::WindowsPdb => {
            let pdb = pdb_output_path(&binary.display().to_string());
            let identity = binary_identity(binary)
                .map(|id| format!(" ({id})"))
                .unwrap_or_default();
            Ok(vec![format!("PDB {pdb}{identity}")])
        }
        DebugInfoLayout::Unsupported => {
            let mut note = format!(
                "note: debugging {} is not verified and is unsupported",
                target.normalized_triple()
            );
            if target.os() == crate::target::TargetOs::Windows {
                note.push_str("; windows-msvc with cdb or WinDbg is the supported Windows path");
            }
            Ok(vec![note])
        }
    }
}

/// Move an ELF binary's DWARF into `<binary>.debug` and link it back.
///
/// `--only-keep-debug` copies the debug sections and symbol table, then
/// `--strip-debug` removes the DWARF from the binary while keeping its symbol
/// table (in-process backtraces still name functions) and adds a
/// `.gnu_debuglink` with the debug file's CRC beside the existing build-id.
fn split_elf_debug_info(binary: &Path) -> Result<PathBuf, Failure> {
    let objcopy = ["llvm-objcopy", "objcopy"]
        .into_iter()
        .find(|tool| has_tool(tool))
        .ok_or_else(|| {
            Failure::new(
                Kind::Toolchain,
                "--split-debug needs llvm-objcopy or objcopy on PATH",
            )
        })?;
    let debug_file = PathBuf::from(format!("{}.debug", binary.display()));
    let run = |args: &[&std::ffi::OsStr]| -> Result<(), Failure> {
        let output = std::process::Command::new(objcopy)
            .args(args)
            .output()
            .map_err(|error| {
                Failure::new(Kind::Toolchain, format!("cannot run {objcopy}: {error}"))
            })?;
        if output.status.success() {
            Ok(())
        } else {
            Err(Failure::new(
                Kind::Toolchain,
                format!(
                    "{objcopy} failed while splitting debug info: {}",
                    String::from_utf8_lossy(&output.stderr).trim()
                ),
            ))
        }
    };
    run(&[
        "--only-keep-debug".as_ref(),
        binary.as_os_str(),
        debug_file.as_os_str(),
    ])?;
    let debuglink = format!("--add-gnu-debuglink={}", debug_file.display());
    run(&[
        "--strip-debug".as_ref(),
        debuglink.as_ref(),
        binary.as_os_str(),
    ])?;
    Ok(debug_file)
}

/// The identity a debugger or symbol server matches this binary by, labelled
/// with its kind: `build-id <hex>` for ELF, `UUID <uuid>` for Mach-O, or
/// `PDB <guid>-<age> <name>` for a PE executable. It is how `.debug`, `.dSYM`
/// and `.pdb` files are found for the binary.
pub(crate) fn binary_identity(path: &Path) -> Option<String> {
    use object::read::{Object, ReadCache};
    let file = std::fs::File::open(path).ok()?;
    let cache = ReadCache::new(file);
    let parsed = object::File::parse(&cache).ok()?;
    if let Ok(Some(id)) = parsed.build_id() {
        return Some(format!("build-id {}", hex(id)));
    }
    if let Ok(Some(uuid)) = parsed.mach_uuid() {
        return Some(format!("UUID {}", format_uuid(uuid)));
    }
    if let Ok(Some(pdb)) = parsed.pdb_info() {
        return Some(format!(
            "PDB {}-{} {}",
            format_guid(pdb.guid()),
            pdb.age(),
            String::from_utf8_lossy(pdb.path())
        ));
    }
    None
}

fn hex(bytes: &[u8]) -> String {
    use std::fmt::Write as _;
    bytes.iter().fold(String::new(), |mut out, byte| {
        let _ = write!(out, "{byte:02x}");
        out
    })
}

/// Mach-O UUIDs print as dwarfdump and lldb show them.
fn format_uuid(uuid: [u8; 16]) -> String {
    let text = hex(&uuid).to_ascii_uppercase();
    format!(
        "{}-{}-{}-{}-{}",
        &text[0..8],
        &text[8..12],
        &text[12..16],
        &text[16..20],
        &text[20..32]
    )
}

/// PDB GUIDs store their first three fields little-endian; print them as
/// cdb's `lm` and symbol servers do.
fn format_guid(guid: [u8; 16]) -> String {
    let mut ordered = guid;
    ordered[0..4].reverse();
    ordered[4..6].reverse();
    ordered[6..8].reverse();
    format_uuid(ordered)
}

/// Find the Darwin SDK path using `xcrun --show-sdk-path`.
///
/// Returns `None` on non-macOS hosts where the SDK probe is not applicable.
/// On macOS, probe failures are already reported by `find_macos_sdk` and are
/// treated as "no SDK override" here.
fn find_darwin_sdk() -> Option<String> {
    #[cfg(target_os = "macos")]
    {
        match find_macos_sdk() {
            Ok(sdk) => sdk,
            Err(error) => {
                hew_compile::errln!("warning: {error}");
                None
            }
        }
    }
    #[cfg(not(target_os = "macos"))]
    {
        None
    }
}

fn select_native_compiler(target: &TargetSpec) -> Result<NativeCompiler, String> {
    select_native_compiler_with(target, driver_version)
}

/// The toolchain `[native]` C and C++ sources compile with: the same driver
/// that links the program, aimed at the same target, with the profile's
/// optimization and debug info and the runtime's code model (PIC on Unix, the
/// DLL CRT on Windows, `AddressSanitizer` when the runtime carries it).
///
/// # Errors
///
/// Returns the driver-selection diagnostic, or a refusal for a wasm target.
pub(crate) fn native_toolchain(
    target: &TargetSpec,
    debug: bool,
    opt_level: hew_codegen::OptLevel,
) -> Result<hew_pkg::native::NativeToolchain, String> {
    use hew_pkg::manifest::NativeOs;

    let os = match target.os() {
        TargetOs::Linux => NativeOs::Linux,
        TargetOs::Darwin => NativeOs::Macos,
        TargetOs::FreeBsd => NativeOs::FreeBsd,
        TargetOs::Windows => NativeOs::Windows,
        TargetOs::Wasi | TargetOs::WasmFreestanding => {
            return Err(format!(
                "[native] code cannot be compiled for {}",
                target.normalized_triple()
            ));
        }
    };
    let compiler = select_native_compiler(target)?;
    let plan = target.native_link_plan();
    let mut flags = Vec::new();
    if compiler.accepts_target_flag {
        flags.extend(["-target".to_string(), target.linker_triple()]);
    }
    flags.push(
        match opt_level {
            hew_codegen::OptLevel::O0 => "-O0",
            hew_codegen::OptLevel::O2 => "-O2",
        }
        .to_string(),
    );
    if debug {
        flags.push("-g".to_string());
    }
    if plan.needs_windows_crt_fixup {
        // Match the DLL CRT the link forces (`/DEFAULTLIB:msvcrt`).
        flags.push("-fms-runtime-lib=dll".to_string());
    } else {
        flags.push("-fPIC".to_string());
    }
    if let Some(sanitizer) = requested_sanitizer() {
        flags.push(sanitizer.driver_flag().to_string());
    }
    if plan.needs_darwin_sdk {
        if let Some(sdk) = find_darwin_sdk() {
            flags.extend(["-isysroot".to_string(), sdk]);
        }
    }
    #[cfg(target_os = "linux")]
    if let Some(gcc_toolchain) = find_linux_cross_gcc_toolchain(target) {
        flags.push(format!("--gcc-toolchain={gcc_toolchain}"));
    }
    Ok(hew_pkg::native::NativeToolchain {
        target: target.normalized_triple().to_string(),
        lockfile: None,
        os,
        driver: compiler.program,
        flags,
        object_suffix: target.object_suffix(),
    })
}

#[cfg_attr(
    not(target_os = "windows"),
    allow(
        dead_code,
        reason = "the Windows linker diagnostic is unit-tested cross-platform but only used on Windows builds"
    )
)]
fn windows_missing_clang_error() -> String {
    crate::toolchain_hint::missing_windows_clang()
}

/// Decide whether to link the LLVM profiler runtime into the final binary for
/// coverage capture. Gated on BOTH `HEW_COVERAGE` being set to the exact value
/// `"1"` AND the selected driver being clang — `-fprofile-instr-generate` is a
/// clang spelling, and GCC `cc` would need `-fprofile-generate`, which the
/// coverage harness does not target. Returns `false` for any non-clang driver
/// even when the env flag is set, so a `cc`-only host degrades to an ordinary
/// build rather than passing a flag the driver rejects.
///
/// **Contract**: instrumentation is enabled only when `HEW_COVERAGE=1`; any
/// other value (`0`, empty string, unset, or any other string) disables it.
fn coverage_instrument_enabled(compiler_program: &str, hew_coverage_env_set: bool) -> bool {
    hew_coverage_env_set && compiler_program == "clang"
}

/// The build setting shared by generated-code instrumentation and linking.
/// The runtime archive must be built for the same sanitizer.
pub(crate) fn requested_sanitizer() -> Option<Sanitizer> {
    let requested = |name: &str| std::env::var_os(name).is_some_and(|value| value == "1");
    if requested("HEW_SANITIZE_ADDRESS") {
        Some(Sanitizer::Address)
    } else if requested("HEW_SANITIZE_THREAD") {
        Some(Sanitizer::Thread)
    } else {
        None
    }
}

fn validate_sanitizer_linker(
    compiler: &NativeCompiler,
    requested: Option<Sanitizer>,
) -> Result<(), String> {
    match requested {
        Some(sanitizer) if !compiler.accepts_target_flag => Err(format!(
            "{} requires a clang linker; selected driver is `{}`",
            sanitizer.name(),
            compiler.program
        )),
        _ => Ok(()),
    }
}

/// Whether a C driver's `--version` banner identifies a clang-family driver.
fn driver_version_is_clang(version: &str) -> bool {
    version
        .lines()
        .next()
        .is_some_and(|first| first.to_lowercase().contains("clang"))
}

/// Build the "no C driver found" message: names what was tried and the one
/// command that installs a driver and the C library files on this host.
fn native_compiler_not_found_error(tried: &str) -> String {
    crate::toolchain_hint::missing_c_driver(tried, crate::toolchain_hint::HostFamily::host())
}

fn select_native_compiler_with<F>(
    target: &TargetSpec,
    driver_version: F,
) -> Result<NativeCompiler, String>
where
    F: Fn(&str) -> Option<String>,
{
    // `HEW_CC` overrides probing. Its version banner determines whether the
    // clang-only `-target` flag is valid.
    if let Some(hew_cc) = std::env::var_os("HEW_CC") {
        let hew_cc = hew_cc.to_string_lossy().into_owned();
        return match driver_version(&hew_cc) {
            Some(version) => Ok(NativeCompiler {
                accepts_target_flag: driver_version_is_clang(&version),
                program: hew_cc,
            }),
            None => Err(native_compiler_not_found_error(&format!(
                "HEW_CC={hew_cc} not found"
            ))),
        };
    }

    if driver_version("clang").is_some() {
        return Ok(NativeCompiler {
            program: "clang".to_string(),
            accepts_target_flag: true,
        });
    }

    #[cfg(target_os = "windows")]
    {
        let _ = target;
        Err(windows_missing_clang_error())
    }

    #[cfg(not(target_os = "windows"))]
    {
        if !target.can_run_on_host() {
            return Err(crate::toolchain_hint::missing_cross_clang(
                target.normalized_triple(),
                crate::toolchain_hint::HostFamily::host(),
            ));
        }

        // Verify `cc` exists so a host without either driver gets a named
        // diagnostic rather than a raw spawn failure.
        if driver_version("cc").is_some() {
            return Ok(NativeCompiler {
                program: "cc".to_string(),
                accepts_target_flag: false,
            });
        }

        Err(native_compiler_not_found_error(
            "no C compiler found (tried clang, cc)",
        ))
    }
}

/// Check `--link`/`--rpath` against the target before anything compiles, so
/// an unsupported request fails as a usage error rather than after codegen
/// (or, for paths that never reach the native link, not at all).
///
/// # Errors
///
/// Returns the diagnostic for `--rpath` without `--link=dynamic`, or for a
/// target with no shared runtime.
pub(crate) fn validate_link_options(target: &TargetSpec, link: &LinkOptions) -> Result<(), String> {
    match link.runtime {
        RuntimeLink::Static if link.rpath.is_some() => {
            Err("--rpath applies only with --link=dynamic".into())
        }
        RuntimeLink::Static => Ok(()),
        RuntimeLink::Dynamic if target.is_wasm() && !target.is_wasm_freestanding() => {
            if link.rpath.is_some() {
                Err(
                    "--rpath does not apply to wasm modules: the host supplies the runtime module"
                        .into(),
                )
            } else {
                Ok(())
            }
        }
        RuntimeLink::Dynamic => refuse_dynamic_runtime(target),
    }
}

/// Refuse `--link=dynamic` for targets without a shared Hew runtime, naming
/// why and what works instead.
fn refuse_dynamic_runtime(target: &TargetSpec) -> Result<(), String> {
    if target.shared_hew_lib_name(HEW_RELEASE).is_some() {
        return Ok(());
    }
    let reason = if target.is_wasm() {
        "a freestanding wasm module imports its runtime from the host already"
    } else if target.os() == TargetOs::Windows {
        "Windows has no shared Hew runtime yet; Windows programs link the runtime statically"
    } else if target.env() == Some("musl") {
        "musl programs link the runtime statically, so they run without any Hew files"
    } else {
        "Hew provides no shared runtime for this target"
    };
    Err(format!(
        "--link=dynamic is not supported for target {}: {reason}. \
         Use --link=static (the default).",
        target.normalized_triple()
    ))
}

/// Link a patch for a program that `hew live` runs: a shared module whose own
/// definitions bind to itself and whose runtime is the one the program loaded.
/// Code from native packages stays in the program, which exports it.
#[cfg(unix)]
pub(crate) fn link_reload_patch(
    objects: &[PathBuf],
    output: &Path,
    target: &TargetSpec,
    has_native_code: bool,
) -> Result<(), Failure> {
    let compiler = select_native_compiler(target).map_err(missing_tool)?;
    let runtime = find_shared_hew_lib(target).map_err(missing_tool)?;
    let mut cmd = std::process::Command::new(&compiler.program);
    if compiler.accepts_target_flag {
        cmd.arg("-target").arg(target.linker_triple());
    }
    if target.os() == TargetOs::Darwin {
        cmd.arg("-dynamiclib");
        if has_native_code {
            cmd.arg("-Wl,-undefined,dynamic_lookup");
        }
        if let Some(sdk) = find_darwin_sdk() {
            cmd.arg("-isysroot").arg(sdk);
        }
    } else {
        #[cfg(not(any(target_os = "windows", target_os = "macos")))]
        if has_tool("ld.lld") {
            cmd.arg("-fuse-ld=lld");
        }
        cmd.args(["-shared", "-Wl,-Bsymbolic", "-Wl,--build-id=none"]);
        if !has_native_code {
            cmd.arg("-Wl,-z,defs");
        }
    }
    cmd.args(objects)
        .arg(&runtime)
        .args(target.native_link_plan().platform_libs)
        .arg("-o")
        .arg(output);
    let output = cmd
        .output()
        .map_err(|error| missing_tool(format!("cannot invoke linker: {error}")))?;
    if !output.status.success() {
        for line in linker_stderr_diagnostics(&String::from_utf8_lossy(&output.stderr), false) {
            emit_plain_diagnostic_line(&line);
        }
        return Err(Failure::new(Kind::Link, "linking the change failed"));
    }
    Ok(())
}

/// The flag that lets patches of a program use its native packages' code.
#[cfg(unix)]
pub(crate) fn export_program_symbols(target: &TargetSpec) -> &'static str {
    if target.os() == TargetOs::Darwin {
        "-Wl,-export_dynamic"
    } else {
        "-Wl,--export-dynamic"
    }
}

/// Locate this release's shared runtime beside the compiler, the same way
/// [`find_hew_lib`] locates `libhew.a`.
pub(crate) fn find_shared_hew_lib(target: &TargetSpec) -> Result<String, String> {
    let name = target
        .shared_hew_lib_name(HEW_RELEASE)
        .ok_or_else(|| refuse_dynamic_runtime(target).unwrap_err())?;
    find_hew_lib(&name, target.normalized_triple(), target.can_run_on_host()).map_err(|_| {
        let exe = std::env::current_exe().ok();
        let searched = exe
            .as_deref()
            .and_then(std::path::Path::parent)
            .map(|dir| {
                hew_lib_candidates(
                    dir,
                    &name,
                    target.normalized_triple(),
                    target.can_run_on_host(),
                )
                .iter()
                .map(|path| path.display().to_string())
                .collect::<Vec<_>>()
                .join("\n  ")
            })
            .unwrap_or_default();
        format!(
            "the shared Hew runtime {name} is not installed beside this compiler, \
             so --link=dynamic cannot be used. Release packages include it; in a source \
             checkout, build it with `make hew`. Use --link=static (the default) to \
             link without it.\nSearched:\n  {searched}"
        )
    })
}

/// Locate the runtime that the `hew eval` prompt's lines share. Windows has one
/// for the prompt alone; elsewhere it is the one `--link=dynamic` uses.
pub(crate) fn find_prompt_runtime(target: &TargetSpec) -> Result<String, String> {
    if target.os() == TargetOs::Windows {
        find_hew_lib("hew_native.dll", target.normalized_triple(), true)
    } else {
        find_shared_hew_lib(target)
    }
}

/// Directories a dynamically linked program searches for the shared runtime,
/// in order: the program's own directory and its sibling `../lib`, so a program
/// shipped together with its runtime finds that copy first, then the
/// directory the runtime was linked from, so a program built against an
/// installed Hew runs in place. A runtime in a directory the loader searches
/// anyway (a distribution package's libdir) needs no entry of its own.
///
/// A `relocatable` build (one that trims paths) records only the
/// program-relative entries: the same program then links byte-identically on
/// every machine and names no build-machine directory, and it finds its
/// runtime once that ships beside it or is installed in the system libdir.
fn default_runtime_search_path(
    target: &TargetSpec,
    runtime: &std::path::Path,
    relocatable: bool,
) -> Vec<String> {
    let (here, beside) = if target.os() == TargetOs::Darwin {
        ("@executable_path", "@executable_path/../lib")
    } else {
        ("$ORIGIN", "$ORIGIN/../lib")
    };
    let mut search = vec![here.to_string(), beside.to_string()];
    if relocatable {
        return search;
    }
    if let Some(dir) = runtime.parent() {
        if !loader_searches_by_default(target, dir) {
            search.push(dir.display().to_string());
        }
    }
    search
}

/// Whether the dynamic loader searches `dir` without a run path, so a
/// runtime installed there by a distribution package needs no entry.
fn loader_searches_by_default(target: &TargetSpec, dir: &std::path::Path) -> bool {
    let dir = dir.to_string_lossy();
    let dir = dir.trim_end_matches('/');
    match target.os() {
        TargetOs::Darwin => return dir == "/usr/lib" || dir == "/usr/local/lib",
        TargetOs::FreeBsd => return matches!(dir, "/lib" | "/usr/lib" | "/usr/local/lib"),
        _ => {}
    }
    matches!(dir, "/lib" | "/lib64" | "/usr/lib" | "/usr/lib64")
        || linux_cross_arch_tuple_for(target).is_some_and(|tuple| {
            dir == format!("/lib/{tuple}") || dir == format!("/usr/lib/{tuple}")
        })
}

/// The Debian multiarch tuple for a Linux GNU target, whatever the host.
fn linux_cross_arch_tuple_for(target: &TargetSpec) -> Option<&'static str> {
    if target.os() != TargetOs::Linux || target.env() != Some("gnu") {
        return None;
    }
    match target.arch() {
        TargetArch::Aarch64 => Some("aarch64-linux-gnu"),
        TargetArch::X86_64 => Some("x86_64-linux-gnu"),
        TargetArch::Wasm32 => None,
    }
}

/// The driver flags that record `search` as the program's run-time search
/// path. ELF links use `DT_RUNPATH`, which `LD_LIBRARY_PATH` still overrides;
/// FreeBSD's loader expands `$ORIGIN` only for images flagged `DF_ORIGIN`.
fn runtime_search_path_flags(target: &TargetSpec, search: &[String]) -> Vec<String> {
    let mut flags = Vec::new();
    if target.os() != TargetOs::Darwin {
        flags.push("-Wl,--enable-new-dtags".to_string());
        if target.os() == TargetOs::FreeBsd {
            flags.push("-Wl,-z,origin".to_string());
        }
    }
    flags.extend(search.iter().filter(|dir| !dir.is_empty()).flat_map(|dir| {
        [
            "-Xlinker".to_string(),
            "-rpath".to_string(),
            "-Xlinker".to_string(),
            dir.clone(),
        ]
    }));
    flags
}

/// Probe for the Debian/Ubuntu GNU multiarch tuple for Linux cross-arch linking.
///
/// Returns `None` when:
/// - the target arch is the same as the host arch (no cross paths needed), or
/// - the target ABI environment is not GNU, or
/// - the arch has no known Debian multiarch tuple, or
/// - the multiarch directory does not exist on this host.
///
/// Paths follow the Debian/Ubuntu GNU multiarch convention:
/// - `/usr/aarch64-linux-gnu` — aarch64 GNU cross-libs on an `x86_64` host
/// - `/usr/x86_64-linux-gnu` — `x86_64` GNU cross-libs on an aarch64 host
#[cfg(target_os = "linux")]
fn linux_cross_multiarch_tuple(target: &TargetSpec) -> Option<&'static str> {
    let arch_tuple = linux_cross_arch_tuple(target)?;
    let multiarch_root = std::path::Path::new("/usr").join(arch_tuple);
    if multiarch_root.is_dir() {
        Some(arch_tuple)
    } else {
        None
    }
}

/// Probe for the GCC cross toolchain root that clang needs for Linux
/// cross-arch startup objects (`crtbeginS.o`) and libgcc search paths.
#[cfg(target_os = "linux")]
fn find_linux_cross_gcc_toolchain(target: &TargetSpec) -> Option<&'static str> {
    let arch_tuple = linux_cross_multiarch_tuple(target)?;
    let gcc_cross_root = std::path::Path::new("/usr/lib/gcc-cross").join(arch_tuple);

    if gcc_cross_root.is_dir() {
        Some("/usr")
    } else {
        None
    }
}

#[cfg(target_os = "linux")]
fn linux_cross_arch_tuple(target: &TargetSpec) -> Option<&'static str> {
    if target.os() != TargetOs::Linux || target.env() != Some("gnu") {
        return None;
    }

    let arch_tuple = match target.arch() {
        TargetArch::Aarch64 => "aarch64-linux-gnu",
        TargetArch::X86_64 => "x86_64-linux-gnu",
        TargetArch::Wasm32 => return None,
    };

    // Skip when the target arch matches the host — the default lib search path
    // is already correct, and an unnecessary --sysroot can confuse clang.
    let is_host_arch = cfg!(target_arch = "aarch64") && arch_tuple == "aarch64-linux-gnu"
        || cfg!(target_arch = "x86_64") && arch_tuple == "x86_64-linux-gnu";
    if is_host_arch {
        None
    } else {
        Some(arch_tuple)
    }
}

/// Link `object_path` as a side module that imports the runtime from this
/// release's `hew_runtime.wasm`, check that the runtime module provides every
/// import, and record the runtime build it was checked against.
///
/// # Errors
///
/// Returns a message when the runtime module or linker is missing, the link
/// fails, or the program imports something the runtime module lacks.
pub(crate) fn link_wasm_side_module(
    object_path: &str,
    output_path: &str,
    target: &str,
) -> Result<(), Failure> {
    use crate::side_module::{
        module_facts, unresolved_imports, with_custom_section, RUNTIME_MODULE, RUNTIME_SECTION,
    };

    let exe =
        std::env::current_exe().map_err(|e| missing_tool(format!("cannot find self: {e}")))?;
    let exe_dir = exe.parent().expect("exe should have a parent directory");
    let triple = wasm_runtime_target(target);
    let candidates = hew_wasm_lib_candidates(exe_dir, RUNTIME_MODULE, triple);
    let runtime_path = candidates
        .iter()
        .find(|path| path.is_file())
        .ok_or_else(|| {
            missing_tool(format!(
                "cannot find {RUNTIME_MODULE} for WASM target {triple}, which \
             --link=dynamic programs run against. Build it with `make wasm-runtime`; tried: {}",
                candidates
                    .iter()
                    .map(|path| path.display().to_string())
                    .collect::<Vec<_>>()
                    .join(", ")
            ))
        })?;
    let runtime_bytes = std::fs::read(runtime_path)
        .map_err(|e| missing_tool(format!("cannot read {}: {e}", runtime_path.display())))?;
    let runtime = module_facts(&runtime_bytes)
        .map_err(|e| missing_tool(format!("{}: {e}", runtime_path.display())))?;
    let identity = runtime.identity.clone().ok_or_else(|| {
        missing_tool(format!(
            "{} has no {RUNTIME_SECTION} section; rebuild it with `make wasm-runtime`",
            runtime_path.display()
        ))
    })?;

    let wasm_ld = find_wasm_ld().map_err(missing_tool)?;
    let output = std::process::Command::new(&wasm_ld)
        .args([
            "--experimental-pic",
            "-shared",
            "--unresolved-symbols=import-dynamic",
            object_path,
            "-o",
            output_path,
        ])
        .output()
        .map_err(|e| missing_tool(format!("cannot invoke wasm-ld: {e}")))?;
    if !output.status.success() {
        let version = probe_command_stdout("WASM linker version", &wasm_ld, &["--version"]);
        if let Some(message) = version.ok().and_then(|v| outdated_wasm_ld(&wasm_ld, &v)) {
            return Err(missing_tool(message));
        }
    }
    let stderr_text = String::from_utf8_lossy(&output.stderr);
    if !stderr_text.is_empty() {
        hew_compile::err!("{stderr_text}");
    }
    if !output.status.success() {
        return Err(Failure::new(Kind::Link, "WASM side-module linking failed"));
    }

    let side_bytes = std::fs::read(output_path).map_err(|e| {
        Failure::new(
            Kind::File,
            format!("cannot read linked WASM `{output_path}`: {e}"),
        )
    })?;
    let side = module_facts(&side_bytes)
        .map_err(|e| Failure::new(Kind::Link, format!("{output_path}: {e}")))?;
    let unresolved = unresolved_imports(&side, &runtime);
    if !unresolved.is_empty() {
        let _ = std::fs::remove_file(output_path);
        return Err(Failure::new(
            Kind::Link,
            format!(
                "{} does not provide imports this program needs: {}",
                runtime_path.display(),
                unresolved.join(", ")
            ),
        ));
    }
    let side_bytes = with_custom_section(
        side_bytes,
        hew_cabi::wasm_side::STACK_SECTION,
        &side.max_locals.to_le_bytes(),
    );
    std::fs::write(
        output_path,
        with_custom_section(side_bytes, RUNTIME_SECTION, identity.as_bytes()),
    )
    .map_err(|e| Failure::new(Kind::File, format!("cannot write `{output_path}`: {e}")))
}

fn link_wasm(
    objects: &[std::path::PathBuf],
    output_path: &str,
    target: &str,
) -> Result<(), Failure> {
    let wasm_ld = find_wasm_ld().map_err(missing_tool)?;

    let mut cmd = std::process::Command::new(&wasm_ld);

    // The program object file comes before libraries so its symbols (including
    // `main`) are visible and libraries can satisfy its undefined references.
    cmd.args(objects);

    let exe =
        std::env::current_exe().map_err(|e| missing_tool(format!("cannot find self: {e}")))?;
    let exe_dir = exe.parent().expect("exe should have a parent directory");
    cmd.args(find_wasm_link_libs(exe_dir, target).map_err(missing_tool)?);

    cmd.arg("-o")
        .arg(output_path)
        // Match the Rust WASI runtime's link policy. Generated entry checks
        // fail a call that would pass the stack's lower end with
        // `StackOverflow` (HEW-SPEC-2026 §2.2), and placing the stack first
        // keeps any underflow away from static data.
        .args(hew_cabi::WASM_SHADOW_STACK_LINK_ARGS)
        // The compiled Hew command supplies its WASI entry.
        .arg("--no-entry")
        .arg("--export=_start");

    let output = cmd
        .output()
        .map_err(|e| missing_tool(format!("cannot invoke wasm-ld: {e}")))?;

    let stderr_text = String::from_utf8_lossy(&output.stderr);
    if !stderr_text.is_empty() {
        hew_compile::err!("{stderr_text}");
    }

    if !output.status.success() {
        for hint in diagnose_linker_errors(&stderr_text) {
            hew_compile::errln!("{hint}");
        }
        return Err(Failure::new(Kind::Link, "WASM linking failed"));
    }

    verify_no_unresolved_hew_wasm_imports(output_path)
        .map_err(|error| Failure::new(Kind::Link, error))
}

const WASM_RUNTIME_ARCHIVE: &str = "libhew_runtime.a";

/// Select one target directory for the entire link. An installed runtime
/// must never pick up a different build's standard library or C library.
fn find_wasm_link_libs(exe_dir: &Path, target: &str) -> Result<Vec<PathBuf>, String> {
    let triple = wasm_runtime_target(target);
    let candidates = hew_wasm_lib_candidates(exe_dir, WASM_RUNTIME_ARCHIVE, triple);
    let runtime = candidates
        .iter()
        .find(|path| path.is_file())
        .ok_or_else(|| format_missing_wasm_runtime_error(triple, &candidates))?;

    // Put the standard library before its runtime dependencies. A raw
    // Cargo build can supply only the runtime and use Rust's WASI sysroot.
    let mut archives = Vec::new();
    let stdlib = runtime.with_file_name("libhew_std.a");
    if stdlib.is_file() {
        archives.push(stdlib);
    }
    archives.push(runtime.clone());
    let libc = runtime.with_file_name("libwasi_libc.a");
    archives.push(if libc.is_file() {
        libc
    } else {
        find_sysroot_wasi_libc(triple)
            .map_err(|e| format!("failed to locate WASI libc for target `{target}`: {e}"))?
    });
    Ok(archives)
}

fn wasm_runtime_target(target: &str) -> &str {
    if target == "wasm32-wasi" {
        "wasm32-wasip1"
    } else {
        target
    }
}

fn format_missing_wasm_runtime_error(triple: &str, candidates: &[std::path::PathBuf]) -> String {
    format!(
        "cannot find {WASM_RUNTIME_ARCHIVE} for WASM target {triple}. \
         Build it with `make wasm-runtime` or \
         `cargo build -p hew-runtime --target {triple} --no-default-features`; tried: {}",
        candidates
            .iter()
            .map(|path| path.display().to_string())
            .collect::<Vec<_>>()
            .join(", ")
    )
}

fn find_sysroot_wasi_libc(triple: &str) -> Result<PathBuf, LinkerProbeError> {
    let sysroot = probe_command_stdout("Rust sysroot probe", "rustc", &["--print", "sysroot"])?;
    let path = PathBuf::from(sysroot)
        .join("lib/rustlib")
        .join(triple)
        .join("lib/self-contained/libc.a");
    if path.is_file() {
        return Ok(path);
    }
    Err(LinkerProbeError::MissingArtifact {
        probe: "Rust sysroot probe",
        artifact: "WASI libc archive (`libc.a`)",
        tried: vec![path],
    })
}

fn hew_wasm_lib_candidates(
    exe_dir: &std::path::Path,
    name: &str,
    triple: &str,
) -> Vec<std::path::PathBuf> {
    let profile = exe_dir
        .file_name()
        .and_then(|name| name.to_str())
        .filter(|name| matches!(*name, "debug" | "release"));
    let other_profile = match profile {
        Some("debug") => Some("release"),
        Some("release") => Some("debug"),
        _ => None,
    };

    let mut candidates = vec![
        // Installed target-aware layouts. Do not use flat host fallbacks for
        // WASM: a native libhew_runtime.a must never satisfy a wasm link.
        exe_dir.join("../lib").join(triple).join(name),
        exe_dir.join("../lib/hew").join(triple).join(name),
        exe_dir.join("../lib64/hew").join(triple).join(name),
        // Assembled developer layout.
        exe_dir.join("../../build/lib").join(triple).join(name),
    ];

    if let Some(target_dir) = exe_dir.parent() {
        if let Some(profile) = profile {
            candidates.push(target_dir.join(triple).join(profile).join(name));
        }
        if let Some(profile) = other_profile {
            candidates.push(target_dir.join(triple).join(profile).join(name));
        }
    }

    candidates.extend([
        exe_dir
            .join("../../target")
            .join(triple)
            .join("release")
            .join(name),
        exe_dir
            .join("../../target")
            .join(triple)
            .join("debug")
            .join(name),
    ]);

    candidates
}

fn hew_lib_candidates(
    exe_dir: &std::path::Path,
    name: &str,
    triple: &str,
    target_matches_host: bool,
) -> Vec<std::path::PathBuf> {
    // Ignore archives left under the former Cargo name in reused target directories.
    let cargo_name = match name {
        "hew.lib" => "hew_native.lib",
        "libhew.a" => "libhew_native.a",
        _ => name,
    };
    let (matching_profile, cargo_profiles): (Option<&str>, &[&str]) =
        match exe_dir.file_name().and_then(|name| name.to_str()) {
            // A debug compiler normally has a matching debug archive. Keep the
            // shipped non-LTO profile ahead of a potentially stale release build.
            Some("debug") => (Some("debug"), &["debug", "release-lib", "release"]),
            Some("release" | "release-lib") => {
                (Some("release-lib"), &["release-lib", "release", "debug"])
            }
            // `bin`/`sbin` is an installation layout, not a Cargo profile.
            Some("bin" | "sbin") | None => (None, &[]),
            // A custom profile pairs with its own archive, ahead of any
            // fallback, so a stale release-lib cannot shadow it.
            Some(profile) => (Some(profile), &[]),
        };

    let mut candidates = Vec::new();
    if let Some(profile) = matching_profile {
        // Cross-target Cargo output first, then the host-profile archive next
        // to the compiler (`target/debug/hew` + `target/debug/libhew_native.a`). A
        // release compiler deliberately maps to the sibling `release-lib`
        // profile because the plain release archive is not consumer-linkable.
        if let Some(target_dir) = exe_dir.parent() {
            candidates.push(target_dir.join(triple).join(profile).join(cargo_name));
            if target_matches_host {
                candidates.push(target_dir.join(profile).join(cargo_name));
            }
        }
    }

    candidates.extend([
        // Installed target-aware layouts.
        exe_dir.join("../lib").join(triple).join(name),
        exe_dir.join("../lib/hew").join(triple).join(name), // /usr/lib/hew/<triple>/
        exe_dir.join("../lib64/hew").join(triple).join(name), // /usr/lib64/hew/<triple>/
    ]);

    // Cargo places a cross-target archive under the same target root as the
    // compiler binary: <target-dir>/<triple>/<profile>/<archive>. This must be
    // checked before any flat host archive, including when CARGO_TARGET_DIR is
    // outside the repository.
    if let Some(target_dir) = exe_dir.parent() {
        candidates.extend(
            cargo_profiles
                .iter()
                .map(|profile| target_dir.join(triple).join(profile).join(cargo_name)),
        );
        // A native build writes to `<target-dir>/<profile>/<archive>`. The
        // `../../target/<profile>` fallbacks below only match a target dir
        // literally named `target`, so a custom `CARGO_TARGET_DIR` needs this
        // flat path, in the same profile order.
        if target_matches_host {
            candidates.extend(
                cargo_profiles
                    .iter()
                    .map(|profile| target_dir.join(profile).join(cargo_name)),
            );
        }
    }

    candidates.extend([
        // Flat installed fallback layouts.
        exe_dir.join("../lib").join(name),
        exe_dir.join("../lib/hew").join(name), // /usr/lib/hew/
        exe_dir.join("../lib64/hew").join(name), // /usr/lib64/hew/
        // `release-lib` (the shipped non-LTO archive) before `release`: a
        // stale fat-LTO `target/release` archive is not linkable.
        exe_dir
            .join("../../target")
            .join(triple)
            .join("release-lib")
            .join(cargo_name),
        exe_dir
            .join("../../target")
            .join(triple)
            .join("release")
            .join(cargo_name),
        exe_dir
            .join("../../target")
            .join(triple)
            .join("debug")
            .join(cargo_name),
        // Same dir as the binary (target/debug/ or target/release/) for
        // host-target dev builds, preferring the release-lib sibling dir.
        exe_dir.join("../release-lib").join(cargo_name),
        exe_dir.join("../../target/release-lib").join(cargo_name),
        exe_dir.join(cargo_name),
        exe_dir.join("../../target/release").join(cargo_name),
        exe_dir.join("../../target/debug").join(cargo_name),
        exe_dir
            .join("../../target/wasm32-wasip1/release")
            .join(name),
        exe_dir.join("../../target/wasm32-wasip1/debug").join(name),
        exe_dir
            .join("../../runtime/hew-runtime/target/release")
            .join(name),
    ]);

    candidates
}

fn verify_no_unresolved_hew_wasm_imports(output_path: &str) -> Result<(), String> {
    let bytes = std::fs::read(output_path)
        .map_err(|e| format!("cannot read linked WASM `{output_path}`: {e}"))?;
    let imports = unresolved_hew_wasm_imports(&bytes)?;
    if imports.is_empty() {
        return Ok(());
    }

    Err(format!(
        "WASM link left unresolved Hew runtime imports: {}. \
         Rebuild the wasm runtime archive with `make wasm-runtime` and retry.",
        imports.join(", ")
    ))
}

fn unresolved_hew_wasm_imports(bytes: &[u8]) -> Result<Vec<String>, String> {
    let mut imports = std::collections::BTreeSet::new();

    for payload in wasmparser::Parser::new(0).parse_all(bytes) {
        let payload = payload.map_err(|e| format!("failed to parse linked WASM imports: {e}"))?;
        if let wasmparser::Payload::ImportSection(reader) = payload {
            for import in reader.into_imports() {
                let import = import.map_err(|e| format!("failed to parse WASM import: {e}"))?;
                if import.module == "env" && import.name.starts_with("hew_") {
                    imports.insert(format!("env::{}", import.name));
                }
            }
        }
    }

    Ok(imports.into_iter().collect())
}

/// Resolves the combined runtime + stdlib archive for the link line.
pub(crate) fn find_hew_lib(
    name: &str,
    triple: &str,
    target_matches_host: bool,
) -> Result<String, String> {
    let exe = std::env::current_exe().map_err(|e| format!("cannot find self: {e}"))?;
    let exe_dir = exe.parent().expect("exe should have a parent directory");
    let candidates = hew_lib_candidates(exe_dir, name, triple, target_matches_host);

    for c in &candidates {
        if c.exists() {
            let resolved = c.canonicalize().unwrap_or_else(|_| c.clone());
            return Ok(resolved.display().to_string());
        }
    }

    let searched = candidates
        .iter()
        .map(|c| c.display().to_string())
        .collect::<Vec<_>>()
        .join("\n  ");
    Err(format!(
        "cannot find {name}. Build with: make stdlib\nSearched:\n  {searched}"
    ))
}

/// Parse linker stderr for unresolved `hew_*` symbols and return human-readable
/// hints pointing to the runtime feature that must be enabled.
/// Decide which diagnostic lines hew should emit for a linker subprocess's
/// stderr, keeping BUILD-time linker output out of the compiled program's
/// RUNTIME stderr.
///
/// `hew run` execs the linked binary in the same process, so any line hew
/// writes to stderr here is indistinguishable from the program's own runtime
/// output. The split is therefore strict:
///
/// - On link **failure** (`success == false`): the linker's stderr is the
///   error. Every non-blank line is surfaced through hew's own channel with a
///   `hew: linker:` prefix, followed by the parsed feature/duplicate-symbol
///   hints. A real link error stays fully visible.
/// - On link **success** (`success == true`): benign, platform-specific linker
///   warnings are suppressed entirely. They are not the program's output and
///   must never appear in it (#1900).
fn linker_stderr_diagnostics(stderr: &str, success: bool) -> Vec<String> {
    if success {
        return Vec::new();
    }

    let mut lines: Vec<String> = stderr
        .lines()
        .filter(|line| !line.trim().is_empty())
        .map(|line| format!("hew: linker: {line}"))
        .collect();
    lines.extend(diagnose_linker_errors(stderr));
    lines
}

pub(crate) fn diagnose_linker_errors(stderr: &str) -> Vec<String> {
    let mut seen: std::collections::BTreeSet<(&'static str, &'static str)> =
        std::collections::BTreeSet::new();
    let mut dup_hew: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
    let mut dup_rust_internal = false;
    let mut dup_generic = false;

    for line in stderr.lines() {
        if let Some(sym) = extract_undefined_hew_symbol(line) {
            if let Some(hint) = symbol_to_feature_hint(sym) {
                seen.insert(hint);
            }
        }
        if let Some(sym) = extract_duplicate_symbol(line) {
            // mach-o prefixes a leading underscore; normalize before classifying.
            let norm = sym.strip_prefix('_').unwrap_or(sym);
            if norm.starts_with("hew_") {
                dup_hew.insert(norm.to_string());
            } else if is_rust_toolchain_internal_symbol(norm) {
                dup_rust_internal = true;
            } else {
                dup_generic = true;
            }
        }
    }

    let mut hints: Vec<String> = seen
        .into_iter()
        .map(|(module, feature)| {
            format!(
                "hint: The `{module}` module requires the `{feature}` runtime feature.\n      \
                 Rebuild the runtime with: cargo build -p hew-runtime --features {feature}"
            )
        })
        .collect();

    // Duplicate `hew_*` symbols mean a native library passed via --link-lib has
    // statically embedded a runtime symbol that libhew.a already owns. This is a
    // mis-shaped native package; emit the supported build recipe (fail-closed).
    if !dup_hew.is_empty() {
        hints.push(runtime_redefinition_hint(&dup_hew));
    } else if dup_rust_internal {
        hints.push(
            "hint: duplicate Rust-internal symbol(s) (libstd / personality) during link. \
             A library passed via --link-lib embeds a Rust standard library that does not \
             byte-match the one inside libhew.a — the usual cause is a package built with \
             a DIFFERENT Rust toolchain than libhew.a.\n      \
             Rebuild the package with the Hew toolchain's pinned rustc (as a `staticlib` \
             with `panic = \"abort\"`) and retry."
                .to_string(),
        );
    } else if dup_generic {
        hints.push(
            "hint: duplicate symbol(s) during link: two linked inputs define the same symbol. \
             Ensure a library passed via --link-lib does not also embed a copy of a symbol \
             already provided by another linked input (such as the Hew runtime)."
                .to_string(),
        );
    }

    if let Some(hint) = crate::toolchain_hint::missing_c_library_hint(
        stderr,
        crate::toolchain_hint::HostFamily::host(),
    ) {
        hints.push(hint);
    }

    hints
}

/// The fail-closed recipe for a linked library that defines symbols libhew.a
/// already owns.
fn runtime_redefinition_hint(symbols: &std::collections::BTreeSet<String>) -> String {
    let list = symbols
        .iter()
        .map(String::as_str)
        .collect::<Vec<_>>()
        .join(", ");
    format!(
        "hint: duplicate Hew runtime symbol(s): {list}\n      \
         A library linked via --link-lib bundles its own copy of a symbol that libhew.a \
         already provides. A native Hew package must depend on `hew-cabi` for shared ABI \
         types (hew-cabi declares runtime symbols as imports) and must NOT statically embed \
         hew-runtime or hew-native.\n      \
         Build the package as a `staticlib` with `panic = \"abort\"`, then link it with \
         --link-lib; do not re-export or bundle the runtime."
    )
}

/// Fail the link, with the package recipe, when a library on the link line
/// redefines a runtime symbol.
fn refuse_runtime_symbol_redefinitions(
    hew_lib: &std::path::Path,
    extra_libs: &[String],
) -> Result<(), String> {
    let redefined = runtime_symbol_redefinitions(hew_lib, extra_libs);
    if redefined.is_empty() {
        return Ok(());
    }
    emit_plain_diagnostic_line(&runtime_redefinition_hint(&redefined));
    Err("linking failed".into())
}

/// The `hew_*` runtime symbols a library archive on the link line defines but
/// libhew.a already owns.
///
/// Archive linkers disagree about such a pair. ELF and COFF links fail, but
/// Mach-O resolves archives as a set and binds whichever copy it loads first,
/// so a mis-shaped package can silently replace runtime code. Reading the
/// archives' symbol indexes before any linker runs gives every platform the
/// same fail-closed answer. Rust std symbols overlap legitimately (each
/// staticlib carries its own std), so only `hew_*` names count. A library the
/// scan cannot read, such as a `-l` search, stays with the linker's own
/// duplicate report and `diagnose_linker_errors`.
fn runtime_symbol_redefinitions(
    hew_lib: &std::path::Path,
    extra_libs: &[String],
) -> std::collections::BTreeSet<String> {
    let libraries: Vec<_> = extra_libs
        .iter()
        .filter(|lib| !lib.starts_with('-'))
        .filter_map(|lib| archive_hew_symbols(std::path::Path::new(lib)))
        .collect();
    if libraries.is_empty() {
        return std::collections::BTreeSet::new();
    }
    let Some(runtime) = archive_hew_symbols(hew_lib).or_else(|| shared_hew_symbols(hew_lib)) else {
        return std::collections::BTreeSet::new();
    };
    libraries
        .iter()
        .flat_map(|defined| defined.intersection(&runtime))
        .map(|name| name.strip_prefix('_').unwrap_or(name).to_string())
        .collect()
}

/// The `hew_*` symbols a shared runtime exports, retaining platform
/// decoration. With a shared runtime, a linked library defining one of them
/// would silently interpose on the runtime's own copy, so the same check
/// applies.
fn shared_hew_symbols(path: &std::path::Path) -> Option<std::collections::BTreeSet<String>> {
    use object::{Object as _, ObjectSymbol as _};
    let data = std::fs::read(path).ok()?;
    let file = object::File::parse(&*data).ok()?;
    let exported: std::collections::BTreeSet<String> = match file.format() {
        // A dylib's global defined symbols are its exports.
        object::BinaryFormat::MachO => file
            .symbols()
            .filter(|symbol| symbol.is_global() && !symbol.is_undefined())
            .filter_map(|symbol| symbol.name().ok().map(str::to_string))
            .collect(),
        _ => file
            .dynamic_symbols()
            .filter(|symbol| !symbol.is_undefined())
            .filter_map(|symbol| symbol.name().ok().map(str::to_string))
            .collect(),
    };
    Some(
        exported
            .into_iter()
            .filter(|name| name.starts_with("hew_") || name.starts_with("_hew_"))
            .collect(),
    )
}

/// Raw runtime names from the archive index, retaining platform decoration
/// for exact comparison. The index is read without loading archive members.
fn archive_hew_symbols(path: &std::path::Path) -> Option<std::collections::BTreeSet<String>> {
    let file = std::fs::File::open(path).ok()?;
    let data = object::ReadCache::new(file);
    let archive = object::read::archive::ArchiveFile::parse(&data).ok()?;
    let symbols = archive.symbols().ok()??;
    Some(
        symbols
            .filter_map(Result::ok)
            .filter_map(|symbol| std::str::from_utf8(symbol.name()).ok())
            .filter(|name| name.starts_with("hew_") || name.starts_with("_hew_"))
            .map(str::to_string)
            .collect(),
    )
}

/// Classify a duplicate NON-`hew_*` symbol as belonging to the Rust toolchain
/// itself (prebuilt libstd members, the panic personality, allocator shims).
/// Such duplicates mean two linked inputs carry libstd copies that did not
/// dedupe — the byte-identical-libstd contract (same pinned rustc, see
/// `native_link.rs` module docs) is broken, almost always by a `--link-lib`
/// archive built with a different rustc than `libhew.a`. lld demangles in its
/// error lines, so both mangled (`_ZN3std…`) and demangled (`std::…`) shapes
/// appear depending on linker and platform.
fn is_rust_toolchain_internal_symbol(symbol: &str) -> bool {
    symbol == "rust_eh_personality"
        || symbol.starts_with("__rust")
        || symbol.starts_with("std::")
        || symbol.starts_with("core::")
        || symbol.starts_with("alloc::")
        || symbol.starts_with("_ZN3std")
        || symbol.starts_with("_ZN4core")
        || symbol.starts_with("_ZN5alloc")
        || symbol.starts_with("ZN3std")
        || symbol.starts_with("ZN4core")
        || symbol.starts_with("ZN5alloc")
}

/// Extract a `hew_`-prefixed symbol name from a linker error line, or `None`
/// if the line does not contain an undefined `hew_*` reference.
fn extract_undefined_hew_symbol(line: &str) -> Option<&str> {
    // GNU ld / lld: undefined reference to `hew_foo_bar'
    if let Some(pos) = line.find("undefined reference to `hew_") {
        let start = pos + "undefined reference to `".len();
        let rest = &line[start..];
        let end = rest.find('\'').unwrap_or(rest.len());
        return Some(&rest[..end]);
    }
    // macOS ld64: "_hew_foo_bar", referenced from:
    if let Some(pos) = line.find("\"_hew_") {
        let start = pos + "\"_".len();
        let rest = &line[start..];
        let end = rest.find('"').unwrap_or(rest.len());
        return Some(&rest[..end]);
    }
    // MSVC lld-link: unresolved external symbol hew_foo_bar
    if let Some(pos) = line.find("unresolved external symbol hew_") {
        let start = pos + "unresolved external symbol ".len();
        let rest = &line[start..];
        let end = rest
            .find(|c: char| !c.is_alphanumeric() && c != '_')
            .unwrap_or(rest.len());
        return Some(&rest[..end]);
    }
    None
}

/// Extract the symbol name from a linker "duplicate symbol" / "multiple
/// definition" error line, or `None` if the line is not such an error.
///
/// Handles three linker message shapes (SYM is the symbol):
/// - lld (mach-o and ELF): `duplicate symbol: SYM`
/// - Apple ld: `duplicate symbol 'SYM' in:`
/// - GNU ld / gold: `multiple definition of SYM` (backtick + single-quote)
///
/// The returned name may carry a mach-o leading underscore; callers normalize it.
fn extract_duplicate_symbol(line: &str) -> Option<&str> {
    // lld (mach-o and ELF): "duplicate symbol: <sym>"
    if let Some(pos) = line.find("duplicate symbol: ") {
        let rest = line[pos + "duplicate symbol: ".len()..].trim_start();
        let end = rest.find(char::is_whitespace).unwrap_or(rest.len());
        let sym = &rest[..end];
        if !sym.is_empty() {
            return Some(sym);
        }
    }
    // Apple ld: "duplicate symbol '_sym' in:"
    if let Some(pos) = line.find("duplicate symbol '") {
        let rest = &line[pos + "duplicate symbol '".len()..];
        if let Some(end) = rest.find('\'') {
            return Some(&rest[..end]);
        }
    }
    // GNU ld / gold: "multiple definition of `sym'" (backtick + single-quote)
    if let Some(pos) = line.find("multiple definition of ") {
        let rest = line[pos + "multiple definition of ".len()..]
            .trim_start()
            .trim_start_matches(['`', '\'', '"']);
        let end = rest.find(['`', '\'', '"']).unwrap_or(rest.len());
        let sym = &rest[..end];
        if !sym.is_empty() {
            return Some(sym);
        }
    }
    None
}

/// Map a `hew_`-prefixed symbol name to a `(module_name, feature_name)` pair
/// describing which runtime feature is needed to resolve it.
fn symbol_to_feature_hint(symbol: &str) -> Option<(&'static str, &'static str)> {
    if symbol.starts_with("hew_json_") {
        return Some(("json", "serialization"));
    }
    if symbol.starts_with("hew_data_") {
        return Some(("value", "serialization"));
    }
    if symbol.starts_with("hew_postgres_") {
        return Some(("postgres", "db"));
    }
    if symbol.starts_with("hew_mysql_") {
        return Some(("mysql", "db"));
    }
    if symbol.starts_with("hew_redis_") {
        return Some(("redis", "db"));
    }
    if symbol.starts_with("hew_http_") {
        return Some(("http", "http"));
    }
    if symbol.starts_with("hew_grpc_") {
        return Some(("grpc", "http"));
    }
    if symbol.starts_with("hew_tcp_") {
        return Some(("tcp", "net"));
    }
    None
}

/// The first LLD whose `--unresolved-symbols` accepts `import-dynamic`.
const SIDE_MODULE_LLD_MAJOR: u32 = 15;

/// Why `wasm_ld` cannot link side modules, when its version is the reason.
fn outdated_wasm_ld(wasm_ld: &str, version: &str) -> Option<String> {
    let major = lld_major(version)?;
    (major < SIDE_MODULE_LLD_MAJOR).then(|| {
        format!(
            "`{wasm_ld}` is LLD {major}; building a side module needs LLD \
             {SIDE_MODULE_LLD_MAJOR} or later"
        )
    })
}

/// The major version in `wasm-ld --version`, such as `Debian LLD 14.0.6`.
fn lld_major(version: &str) -> Option<u32> {
    let mut words = version.split_whitespace();
    words.find(|word| *word == "LLD")?;
    words.next()?.split('.').next()?.parse().ok()
}

fn find_wasm_ld() -> Result<String, LinkerProbeError> {
    find_wasm_ld_with(has_tool, |path| std::path::Path::new(path).exists())
}

fn find_wasm_ld_with<F, G>(has_tool: F, path_exists: G) -> Result<String, LinkerProbeError>
where
    F: Fn(&str) -> bool,
    G: Fn(&str) -> bool,
{
    let mut tried = Vec::new();

    let names = std::iter::once("wasm-ld".to_owned())
        .chain(llvm_majors_newest_first().map(|major| format!("wasm-ld-{major}")));
    for name in names {
        tried.push(format!("PATH: {name}"));
        if has_tool(&name) {
            return Ok(name);
        }
    }

    for major in llvm_majors_newest_first() {
        let path = format!("/usr/lib/llvm-{major}/bin/wasm-ld");
        tried.push(path.clone());
        if path_exists(&path) {
            return Ok(path);
        }
    }

    for major in llvm_majors_newest_first() {
        let path = format!("/usr/local/llvm{major}/bin/wasm-ld");
        tried.push(path.clone());
        if path_exists(&path) {
            return Ok(path);
        }
    }

    // Both the Homebrew `lld` and `llvm` formulae ship `wasm-ld`
    // and both are keg-only, so neither reaches `PATH` on a default install.
    let formulae: Vec<String> = ["lld".to_owned(), "llvm".to_owned()]
        .into_iter()
        .chain(llvm_majors_newest_first().map(|major| format!("llvm@{major}")))
        .collect();
    for prefix in &["/opt/homebrew/opt", "/usr/local/opt"] {
        for formula in &formulae {
            let path = format!("{prefix}/{formula}/bin/wasm-ld");
            tried.push(path.clone());
            if path_exists(&path) {
                return Ok(path);
            }
        }
    }

    #[cfg(target_os = "windows")]
    {
        let path = "C:/Program Files/LLVM/bin/wasm-ld.exe";
        tried.push(path.to_string());
        if path_exists(path) {
            return Ok(path.to_string());
        }
    }

    Err(LinkerProbeError::NoSuitableTool {
        probe: "WASM linker probe",
        tool_kind: "WASM linker",
        tried,
    })
}

/// Query `xcrun` for the path to the current Xcode SDK.
///
/// Returns the SDK path on macOS and surfaces probe failures as actionable
/// linker diagnostics.
#[cfg(target_os = "macos")]
fn find_macos_sdk() -> Result<Option<String>, LinkerProbeError> {
    let path = probe_command_stdout("macOS SDK probe", "xcrun", &["--show-sdk-path"])?;
    Ok(Some(path))
}

fn probe_command_stdout(
    probe: &'static str,
    program: &str,
    args: &[&str],
) -> Result<String, LinkerProbeError> {
    run_probe_command(probe, program, args, |program, args| {
        std::process::Command::new(program).args(args).output()
    })
}

fn run_probe_command<F>(
    probe: &'static str,
    program: &str,
    args: &[&str],
    runner: F,
) -> Result<String, LinkerProbeError>
where
    F: FnOnce(&str, &[&str]) -> std::io::Result<std::process::Output>,
{
    let command = format_probe_command(program, args);
    let output = runner(program, args).map_err(|source| LinkerProbeError::CommandUnavailable {
        probe,
        command: command.clone(),
        source,
    })?;

    if !output.status.success() {
        return Err(LinkerProbeError::CommandFailed {
            probe,
            command,
            status: output.status,
            stderr: String::from_utf8_lossy(&output.stderr).trim().to_owned(),
        });
    }

    let stdout = String::from_utf8(output.stdout).map_err(|_| LinkerProbeError::NonUtf8Stdout {
        probe,
        command: command.clone(),
    })?;
    let stdout = stdout.trim();
    if stdout.is_empty() {
        return Err(LinkerProbeError::EmptyStdout { probe, command });
    }

    Ok(stdout.to_owned())
}

fn format_probe_command(program: &str, args: &[&str]) -> String {
    std::iter::once(program)
        .chain(args.iter().copied())
        .map(hew_pkg::cli::shell_word)
        .collect::<Vec<_>>()
        .join(" ")
}

fn has_tool(name: &str) -> bool {
    driver_version(name).is_some()
}

/// Probe a tool and return its version banner. A tool that answered is not
/// asked again, while one that is missing may be installed before the next
/// build of this process. A caller waits for a probe of the same tool that is
/// already running.
fn driver_version(name: &str) -> Option<String> {
    type Answer = Arc<Mutex<Option<String>>>;
    static ANSWERS: Mutex<BTreeMap<String, Answer>> = Mutex::new(BTreeMap::new());
    let answer = Arc::clone(
        ANSWERS
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .entry(name.to_owned())
            .or_default(),
    );
    let mut answer = answer.lock().unwrap_or_else(PoisonError::into_inner);
    if answer.is_none() {
        *answer = std::process::Command::new(name)
            .arg("--version")
            .stderr(std::process::Stdio::null())
            .output()
            .ok()
            .filter(|output| output.status.success())
            .map(|output| String::from_utf8_lossy(&output.stdout).into_owned());
    }
    answer.clone()
}

/// The files outside a program that decide how it is linked for `target`: the
/// runtimes beside this compiler and every tool that a link may choose.
pub(crate) fn toolchain_files(target: &TargetSpec) -> Vec<PathBuf> {
    let runtimes = [
        find_shared_hew_lib(target).ok(),
        find_hew_lib(
            target.hew_lib_name(),
            target.normalized_triple(),
            target.can_run_on_host(),
        )
        .ok(),
    ];
    let mut files = runtimes
        .into_iter()
        .flatten()
        .map(PathBuf::from)
        .collect::<Vec<_>>();
    let folders = std::env::var_os("PATH")
        .map(|path| std::env::split_paths(&path).collect::<Vec<_>>())
        .unwrap_or_default();
    let driver = std::env::var_os("HEW_CC").map(PathBuf::from);
    let names = ["clang", "cc", "ld"].into_iter().chain(FAST_LINKER);
    for name in names.map(PathBuf::from).chain(driver) {
        // A path with a folder in it is not looked up; joining keeps it.
        let direct = (name.components().count() > 1).then(|| name.clone());
        let found = direct.or_else(|| {
            folders
                .iter()
                .map(|folder| {
                    let path = folder.join(&name);
                    if cfg!(windows) && path.extension().is_none_or(|end| end != "exe") {
                        let mut path = path.into_os_string();
                        path.push(".exe");
                        return PathBuf::from(path);
                    }
                    path
                })
                .find(|path| path.is_file())
        });
        files.extend(found);
    }
    if cfg!(target_os = "macos") {
        // `/usr/bin/clang` only starts the one in the selected toolchain.
        let selected = std::fs::canonicalize("/var/db/xcode_select_link")
            .unwrap_or_else(|_| PathBuf::from("/Library/Developer/CommandLineTools"));
        for bin in ["usr/bin", "Toolchains/XcodeDefault.xctoolchain/usr/bin"] {
            files.extend(["clang", "ld"].map(|tool| selected.join(bin).join(tool)));
        }
    }
    files
}

/// Start probing the tools that a native link asks for, so that their answers
/// are ready when code generation ends. The link itself reports a missing one.
pub(crate) fn probe_native_tools() {
    let driver = std::env::var("HEW_CC").unwrap_or_else(|_| "clang".to_owned());
    for tool in std::iter::once(driver).chain(FAST_LINKER.map(str::to_owned)) {
        // Without a thread to spare, the link asks for itself.
        let _ = std::thread::Builder::new().spawn(move || driver_version(&tool));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[cfg(unix)]
    use std::os::unix::process::ExitStatusExt;
    #[cfg(windows)]
    use std::os::windows::process::ExitStatusExt;

    // ── --link=dynamic ────────────────────────────────────────────────

    fn spec(triple: &str) -> TargetSpec {
        TargetSpec::from_requested(Some(triple)).expect("target")
    }

    #[test]
    fn shared_runtime_name_carries_the_exact_release() {
        assert_eq!(
            spec("x86_64-unknown-linux-gnu")
                .shared_hew_lib_name("0.11.1")
                .as_deref(),
            Some("libhew.so.0.11.1")
        );
        assert_eq!(
            spec("x86_64-unknown-freebsd")
                .shared_hew_lib_name("0.12.0-rc1")
                .as_deref(),
            Some("libhew.so.0.12.0-rc1")
        );
        assert_eq!(
            spec("aarch64-apple-darwin")
                .shared_hew_lib_name("0.11.1")
                .as_deref(),
            Some("libhew.0.11.1.dylib")
        );
        for triple in [
            "x86_64-pc-windows-msvc",
            "x86_64-unknown-linux-musl",
            "wasm32-wasip1",
            "wasm32-unknown-unknown",
        ] {
            assert_eq!(spec(triple).shared_hew_lib_name("0.11.1"), None, "{triple}");
        }
    }

    #[test]
    fn dynamic_link_is_refused_where_no_shared_runtime_exists() {
        let dynamic = LinkOptions {
            runtime: RuntimeLink::Dynamic,
            ..LinkOptions::default()
        };
        for (triple, reason) in [
            ("x86_64-pc-windows-msvc", "Windows"),
            ("x86_64-unknown-linux-musl", "musl"),
            ("wasm32-unknown-unknown", "freestanding wasm"),
        ] {
            let error = validate_link_options(&spec(triple), &dynamic).unwrap_err();
            assert!(error.contains("--link=dynamic is not supported"), "{error}");
            assert!(error.contains(reason), "{error}");
            assert!(error.contains("--link=static"), "{error}");
        }
        assert!(validate_link_options(&spec("x86_64-unknown-linux-gnu"), &dynamic).is_ok());
        assert!(validate_link_options(&spec("aarch64-apple-darwin"), &dynamic).is_ok());
    }

    #[test]
    fn dynamic_wasi_link_is_a_side_module_without_rpath() {
        let dynamic = LinkOptions {
            runtime: RuntimeLink::Dynamic,
            ..LinkOptions::default()
        };
        assert!(validate_link_options(&spec("wasm32-wasip1"), &dynamic).is_ok());
        let with_rpath = LinkOptions {
            rpath: Some(vec!["lib".into()]),
            ..dynamic
        };
        let error = validate_link_options(&spec("wasm32-wasip1"), &with_rpath).unwrap_err();
        assert!(error.contains("--rpath does not apply to wasm"), "{error}");
    }

    #[test]
    fn rpath_requires_dynamic_linking() {
        let static_with_rpath = LinkOptions {
            runtime: RuntimeLink::Static,
            rpath: Some(vec!["/opt/app/lib".into()]),
            ..LinkOptions::default()
        };
        let error = validate_link_options(&spec("x86_64-unknown-linux-gnu"), &static_with_rpath)
            .unwrap_err();
        assert!(
            error.contains("--rpath applies only with --link=dynamic"),
            "{error}"
        );
        assert!(
            validate_link_options(&spec("x86_64-unknown-linux-gnu"), &LinkOptions::default())
                .is_ok()
        );
    }

    #[test]
    fn default_search_path_prefers_the_program_then_the_installed_runtime() {
        let linux = spec("x86_64-unknown-linux-gnu");
        assert_eq!(
            default_runtime_search_path(
                &linux,
                std::path::Path::new("/home/u/.hew/lib/libhew.so.0.11.1"),
                false
            ),
            ["$ORIGIN", "$ORIGIN/../lib", "/home/u/.hew/lib"]
        );
        // A distribution package's runtime in the multiarch libdir is found
        // by the loader itself; recording it would only pin the path.
        assert_eq!(
            default_runtime_search_path(
                &linux,
                std::path::Path::new("/usr/lib/x86_64-linux-gnu/libhew.so.0.11.1"),
                false
            ),
            ["$ORIGIN", "$ORIGIN/../lib"]
        );
        assert_eq!(
            default_runtime_search_path(
                &spec("aarch64-unknown-linux-gnu"),
                std::path::Path::new("/usr/lib64/libhew.so.0.11.1"),
                false
            ),
            ["$ORIGIN", "$ORIGIN/../lib"]
        );
        assert_eq!(
            default_runtime_search_path(
                &spec("x86_64-unknown-freebsd"),
                std::path::Path::new("/usr/local/lib/libhew.so.0.11.1"),
                false
            ),
            ["$ORIGIN", "$ORIGIN/../lib"]
        );
        assert_eq!(
            default_runtime_search_path(
                &spec("aarch64-apple-darwin"),
                std::path::Path::new("/opt/homebrew/opt/hew/lib/libhew.0.11.1.dylib"),
                false
            ),
            [
                "@executable_path",
                "@executable_path/../lib",
                "/opt/homebrew/opt/hew/lib"
            ]
        );
    }

    #[test]
    fn relocatable_search_path_records_no_build_machine_directory() {
        let runtime = std::path::Path::new("/home/u/.hew/lib/libhew.so.0.11.1");
        assert_eq!(
            default_runtime_search_path(&spec("x86_64-unknown-linux-gnu"), runtime, true),
            ["$ORIGIN", "$ORIGIN/../lib"]
        );
        assert_eq!(
            default_runtime_search_path(
                &spec("aarch64-apple-darwin"),
                std::path::Path::new("/Users/u/.hew/lib/libhew.0.11.1.dylib"),
                true
            ),
            ["@executable_path", "@executable_path/../lib"]
        );
    }

    #[test]
    fn search_path_flags_use_runpath_and_origin_where_needed() {
        let search = vec!["$ORIGIN".to_string(), "/opt/hew/lib".to_string()];
        assert_eq!(
            runtime_search_path_flags(&spec("x86_64-unknown-linux-gnu"), &search),
            [
                "-Wl,--enable-new-dtags",
                "-Xlinker",
                "-rpath",
                "-Xlinker",
                "$ORIGIN",
                "-Xlinker",
                "-rpath",
                "-Xlinker",
                "/opt/hew/lib"
            ]
        );
        assert_eq!(
            runtime_search_path_flags(&spec("x86_64-unknown-freebsd"), &search),
            [
                "-Wl,--enable-new-dtags",
                "-Wl,-z,origin",
                "-Xlinker",
                "-rpath",
                "-Xlinker",
                "$ORIGIN",
                "-Xlinker",
                "-rpath",
                "-Xlinker",
                "/opt/hew/lib"
            ]
        );
        assert_eq!(
            runtime_search_path_flags(
                &spec("aarch64-apple-darwin"),
                &["@executable_path".to_string()]
            ),
            ["-Xlinker", "-rpath", "-Xlinker", "@executable_path"]
        );
    }

    #[test]
    fn search_path_flags_preserve_commas_in_rpath() {
        let search = vec!["/tmp/a,b".to_string()];
        assert_eq!(
            runtime_search_path_flags(&spec("x86_64-unknown-linux-gnu"), &search),
            [
                "-Wl,--enable-new-dtags",
                "-Xlinker",
                "-rpath",
                "-Xlinker",
                "/tmp/a,b"
            ]
        );
    }

    // ── extract_undefined_hew_symbol ──────────────────────────────────

    #[test]
    fn extract_symbol_gnu_ld_format() {
        let line = "foo.o: undefined reference to `hew_json_parse'";
        assert_eq!(extract_undefined_hew_symbol(line), Some("hew_json_parse"));
    }

    #[test]
    fn extract_symbol_gnu_ld_with_section_info() {
        let line = "foo.o:(.text+0x1a): undefined reference to `hew_http_get'";
        assert_eq!(extract_undefined_hew_symbol(line), Some("hew_http_get"));
    }

    #[test]
    fn extract_symbol_macos_ld64_format() {
        let line = "\"_hew_http_get\", referenced from:";
        assert_eq!(extract_undefined_hew_symbol(line), Some("hew_http_get"));
    }

    #[test]
    fn extract_symbol_msvc_lld_link_format() {
        let line = "error: unresolved external symbol hew_redis_connect";
        assert_eq!(
            extract_undefined_hew_symbol(line),
            Some("hew_redis_connect")
        );
    }

    #[test]
    fn extract_symbol_msvc_with_trailing_punct() {
        // lld-link may add extra context after the symbol
        let line = "error: unresolved external symbol hew_tcp_bind, referenced in foo.obj";
        assert_eq!(extract_undefined_hew_symbol(line), Some("hew_tcp_bind"));
    }

    #[test]
    fn extract_symbol_no_match_non_hew_undefined() {
        assert_eq!(
            extract_undefined_hew_symbol("undefined reference to `foo_bar'"),
            None
        );
    }

    #[test]
    fn extract_symbol_no_match_empty_string() {
        assert_eq!(extract_undefined_hew_symbol(""), None);
    }

    // ── pdb_output_path ───────────────────────────────────────────────

    #[test]
    fn pdb_path_replaces_exe_suffix() {
        // The common case: a `.exe` output gets a sibling-stem `.pdb`.
        assert_eq!(pdb_output_path("app.exe"), "app.pdb");
        assert_eq!(
            pdb_output_path(r"C:\build\shadow.exe"),
            r"C:\build\shadow.pdb"
        );
    }

    #[test]
    fn pdb_path_appends_when_no_exe_suffix() {
        // A suffixless output (cross-link with no `.exe`) appends `.pdb` so the
        // PDB is still a distinct sibling file, never overwriting the binary.
        assert_eq!(pdb_output_path("app"), "app.pdb");
        assert_eq!(pdb_output_path("app.v2"), "app.v2.pdb");
    }

    #[test]
    fn pdb_path_matches_exe_suffix_in_any_case() {
        // Windows paths are case-insensitive: `APP.EXE` must not become
        // `APP.EXE.pdb`, which cdb would never look for.
        assert_eq!(pdb_output_path(r"C:\Build\APP.EXE"), r"C:\Build\APP.pdb");
        assert_eq!(pdb_output_path("app.Exe"), "app.pdb");
        assert_eq!(pdb_output_path(".exe"), ".pdb");
    }

    // ── binary identities ─────────────────────────────────────────────

    #[test]
    fn uuid_prints_in_dwarfdump_spelling() {
        let uuid = [
            0x8a, 0x1b, 0x2c, 0x3d, 0x4e, 0x5f, 0x60, 0x71, 0x82, 0x93, 0xa4, 0xb5, 0xc6, 0xd7,
            0xe8, 0xf9,
        ];
        assert_eq!(format_uuid(uuid), "8A1B2C3D-4E5F-6071-8293-A4B5C6D7E8F9");
    }

    #[test]
    fn pdb_guid_prints_its_little_endian_fields_in_display_order() {
        // GUID {00112233-4455-6677-8899-AABBCCDDEEFF} as stored in CodeView.
        let stored = [
            0x33, 0x22, 0x11, 0x00, 0x55, 0x44, 0x77, 0x66, 0x88, 0x99, 0xaa, 0xbb, 0xcc, 0xdd,
            0xee, 0xff,
        ];
        assert_eq!(format_guid(stored), "00112233-4455-6677-8899-AABBCCDDEEFF");
    }

    /// A real `-g` link split by the same objcopy steps `hew build
    /// --split-debug` runs: the DWARF leaves the binary, the debug file keeps
    /// it, and the two share the build-id the debuglink sits beside.
    #[cfg(target_os = "linux")]
    #[test]
    fn split_debug_moves_dwarf_behind_a_debuglink() {
        use object::{Object, ObjectSection, SectionKind};
        let dir = tempfile::tempdir().expect("tempdir");
        let source = dir.path().join("main.c");
        std::fs::write(&source, "int main(void) { return 0; }\n").expect("source");
        let binary = dir.path().join("app");
        let status = std::process::Command::new("cc")
            .args(["-g", "-Wl,--build-id"])
            .arg(&source)
            .arg("-o")
            .arg(&binary)
            .status()
            .expect("cc");
        assert!(status.success(), "cc -g failed");
        let target = TargetSpec::from_requested(None).expect("host target");

        let lines = finish_debug_output(&binary, &target, true).expect("split");

        let debug_file = dir.path().join("app.debug");
        assert_eq!(lines.len(), 1, "{lines:?}");
        assert!(lines[0].contains("app.debug"), "{lines:?}");
        let identity = binary_identity(&binary).expect("build-id");
        assert!(identity.starts_with("build-id "), "{identity}");
        assert!(lines[0].contains(&identity), "{lines:?}");
        assert_eq!(
            binary_identity(&debug_file).as_deref(),
            Some(identity.as_str())
        );

        let stripped = std::fs::read(&binary).expect("binary");
        let stripped = object::File::parse(&*stripped).expect("parse binary");
        assert!(stripped.section_by_name(".debug_info").is_none());
        assert!(stripped.section_by_name(".gnu_debuglink").is_some());
        let debug = std::fs::read(&debug_file).expect("debug file");
        let debug = object::File::parse(&*debug).expect("parse debug file");
        let info = debug.section_by_name(".debug_info").expect(".debug_info");
        assert_ne!(info.kind(), SectionKind::UninitializedData);
        assert!(info.size() > 0);
    }

    /// A `-g` link drops the DWARF of a function `--gc-sections` discarded,
    /// keeps the probe's line lookup, and stays a runnable executable.
    #[cfg(target_os = "linux")]
    #[test]
    fn dwarf_shrink_drops_discarded_code_and_keeps_line_lookup() {
        use object::{Object, ObjectSection};
        use std::os::unix::fs::PermissionsExt;
        if dwarf_rewrite_tools().is_none() {
            eprintln!("skipped: llvm-dwarfutil, llvm-objcopy or llvm-symbolizer not found");
            return;
        }
        let dir = tempfile::tempdir().expect("tempdir");
        let source = dir.path().join("main.c");
        std::fs::write(
            &source,
            "int hew_fault_drop(int x) { return x - 1; }\n\
             int discarded_by_the_link(int x) { return x * 7; }\n\
             int main(void) { return hew_fault_drop(1); }\n",
        )
        .expect("source");
        let binary = dir.path().join("app");
        let target = TargetSpec::from_requested(None).expect("host target");
        let compiler = select_native_compiler(&target).expect("C driver");
        let status = std::process::Command::new(&compiler.program)
            .args(["-g", "-ffunction-sections", "-Wl,--gc-sections"])
            .arg(&source)
            .arg("-o")
            .arg(&binary)
            .status()
            .expect("link");
        assert!(status.success(), "-g link failed");
        let debug_names = |path: &Path| {
            let bytes = std::fs::read(path).expect("binary");
            let file = object::File::parse(&*bytes).expect("parse");
            let strings = file.section_by_name(".debug_str").expect(".debug_str");
            String::from_utf8_lossy(&strings.uncompressed_data().expect("debug strings"))
                .into_owned()
        };
        assert!(debug_names(&binary).contains("discarded_by_the_link"));

        assert_eq!(
            shrink_elf_dwarf(&compiler, binary.to_str().expect("utf-8 path")),
            DwarfShrink::Shrunk
        );

        assert!(!debug_names(&binary).contains("discarded_by_the_link"));
        let tools = dwarf_rewrite_tools().expect("tools");
        assert!(resolves_probe_line(&tools.symbolizer, &binary));
        let mode = std::fs::metadata(&binary)
            .expect("metadata")
            .permissions()
            .mode();
        assert_eq!(mode & 0o111, 0o111, "the rewrite must stay executable");
        let status = std::process::Command::new(&binary).status().expect("run");
        assert_eq!(status.code(), Some(0));
    }

    /// A binary without the probe's line lookup has nothing to check a
    /// rewrite against, so it stays byte-for-byte as linked.
    #[cfg(target_os = "linux")]
    #[test]
    fn dwarf_shrink_leaves_a_binary_without_the_probe_untouched() {
        if dwarf_rewrite_tools().is_none() {
            eprintln!("skipped: llvm-dwarfutil, llvm-objcopy or llvm-symbolizer not found");
            return;
        }
        let dir = tempfile::tempdir().expect("tempdir");
        let source = dir.path().join("main.c");
        std::fs::write(
            &source,
            "int discarded_by_the_link(int x) { return x * 7; }\n\
             int main(void) { return 0; }\n",
        )
        .expect("source");
        let binary = dir.path().join("app");
        let target = TargetSpec::from_requested(None).expect("host target");
        let compiler = select_native_compiler(&target).expect("C driver");
        let status = std::process::Command::new(&compiler.program)
            .args(["-g", "-ffunction-sections", "-Wl,--gc-sections"])
            .arg(&source)
            .arg("-o")
            .arg(&binary)
            .status()
            .expect("link");
        assert!(status.success(), "-g link failed");
        let linked = std::fs::read(&binary).expect("binary");

        assert_eq!(
            shrink_elf_dwarf(&compiler, binary.to_str().expect("utf-8 path")),
            DwarfShrink::Skipped
        );
        assert_eq!(std::fs::read(&binary).expect("binary"), linked);
    }

    #[test]
    fn split_debug_is_refused_where_debug_info_is_already_separate() {
        for triple in ["aarch64-apple-darwin", "x86_64-pc-windows-msvc"] {
            let target = TargetSpec::from_requested(Some(triple)).expect("target");
            let error = validate_split_debug(&target).unwrap_err();
            assert_eq!(error.kind, Kind::Usage, "{triple}: {error}");
        }
    }

    // ── symbol_to_feature_hint ────────────────────────────────────────

    #[test]
    fn feature_hint_json() {
        assert_eq!(
            symbol_to_feature_hint("hew_json_parse"),
            Some(("json", "serialization"))
        );
    }

    #[test]
    fn feature_hint_data_value() {
        assert_eq!(
            symbol_to_feature_hint("hew_data_parse"),
            Some(("value", "serialization"))
        );
    }

    #[test]
    fn feature_hint_postgres() {
        assert_eq!(
            symbol_to_feature_hint("hew_postgres_connect"),
            Some(("postgres", "db"))
        );
    }

    #[test]
    fn feature_hint_mysql() {
        assert_eq!(
            symbol_to_feature_hint("hew_mysql_query"),
            Some(("mysql", "db"))
        );
    }

    #[test]
    fn feature_hint_redis() {
        assert_eq!(
            symbol_to_feature_hint("hew_redis_get"),
            Some(("redis", "db"))
        );
    }

    #[test]
    fn feature_hint_http() {
        assert_eq!(
            symbol_to_feature_hint("hew_http_get"),
            Some(("http", "http"))
        );
    }

    #[test]
    fn feature_hint_grpc() {
        assert_eq!(
            symbol_to_feature_hint("hew_grpc_call"),
            Some(("grpc", "http"))
        );
    }

    #[test]
    fn feature_hint_tcp() {
        assert_eq!(symbol_to_feature_hint("hew_tcp_bind"), Some(("tcp", "net")));
    }

    #[test]
    fn feature_hint_unknown_prefix() {
        assert_eq!(symbol_to_feature_hint("hew_unknown_func"), None);
    }

    #[test]
    fn feature_hint_non_hew_symbol() {
        assert_eq!(symbol_to_feature_hint("some_other_symbol"), None);
    }

    // ── linker_stderr_diagnostics ─────────────────────────────────────

    #[test]
    fn linker_stderr_suppressed_on_success_with_benign_warning() {
        // A successfully-linked program must not inherit the linker's benign,
        // platform-specific warnings in its runtime stderr.
        let stderr = "/usr/bin/ld: warning: foo.o: missing .note.GNU-stack section\n";
        assert!(linker_stderr_diagnostics(stderr, true).is_empty());
    }

    #[test]
    fn linker_stderr_suppressed_on_success_when_empty() {
        assert!(linker_stderr_diagnostics("", true).is_empty());
    }

    #[test]
    fn linker_stderr_surfaced_and_prefixed_on_failure() {
        // A real link error must stay visible, routed through hew's own channel.
        let stderr = "foo.o: undefined reference to `some_missing_sym'\n";
        let lines = linker_stderr_diagnostics(stderr, false);
        assert_eq!(
            lines[0],
            "hew: linker: foo.o: undefined reference to `some_missing_sym'"
        );
    }

    #[test]
    fn linker_stderr_failure_appends_feature_hints() {
        // Failure output carries both the raw (prefixed) linker line and the
        // parsed feature hint for a known Hew runtime symbol.
        let stderr = "foo.o: undefined reference to `hew_json_parse'\n";
        let lines = linker_stderr_diagnostics(stderr, false);
        assert!(lines[0].starts_with("hew: linker: "));
        assert!(lines.iter().any(|l| l.contains("serialization")));
    }

    #[test]
    fn linker_stderr_failure_skips_blank_lines() {
        let stderr = "real error line\n\n   \nsecond line\n";
        let lines = linker_stderr_diagnostics(stderr, false);
        assert_eq!(lines[0], "hew: linker: real error line");
        assert_eq!(lines[1], "hew: linker: second line");
    }

    // ── diagnose_linker_errors ────────────────────────────────────────

    #[test]
    fn diagnose_single_feature_hint() {
        let stderr = "foo.o: undefined reference to `hew_json_parse'\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("json"));
        assert!(hints[0].contains("serialization"));
    }

    #[test]
    fn diagnose_multiple_distinct_features() {
        let stderr = "\
            foo.o: undefined reference to `hew_json_parse'\n\
            foo.o: undefined reference to `hew_http_get'\n\
            foo.o: undefined reference to `hew_tcp_bind'\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 3);
    }

    #[test]
    fn diagnose_deduplicates_same_feature() {
        // Both symbols map to ("json", "serialization") — only one hint expected
        let stderr = "\
            foo.o: undefined reference to `hew_json_parse'\n\
            foo.o: undefined reference to `hew_json_serialize'\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
    }

    #[test]
    fn diagnose_empty_stderr() {
        let hints = diagnose_linker_errors("");
        assert!(hints.is_empty());
    }

    #[test]
    fn diagnose_no_hew_symbols() {
        let hints = diagnose_linker_errors("undefined reference to `some_lib_func'\n");
        assert!(hints.is_empty());
    }

    #[test]
    fn diagnose_mixed_linker_formats() {
        // GNU ld + macOS ld64 + MSVC in the same stderr (unlikely but exercises all paths)
        let stderr = "\
            foo.o: undefined reference to `hew_json_parse'\n\
            \"_hew_http_get\", referenced from:\n\
            error: unresolved external symbol hew_tcp_bind\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 3);
    }

    #[test]
    fn diagnose_hint_includes_rebuild_command() {
        let stderr = "foo.o: undefined reference to `hew_postgres_connect'\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("cargo build -p hew-runtime --features db"));
    }

    #[test]
    fn diagnose_unknown_hew_symbol_ignored() {
        // hew_foobar_ doesn't map to any known feature
        let stderr = "foo.o: undefined reference to `hew_foobar_something'\n";
        let hints = diagnose_linker_errors(stderr);
        assert!(hints.is_empty());
    }

    // ── diagnose_linker_errors: duplicate symbols ─────────────────────

    #[test]
    fn diagnose_duplicate_hew_symbol_lld() {
        // Exact format emitted by ld64.lld on this host.
        let stderr = "ld64.lld: error: duplicate symbol: hew_stream_last_error\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("hew_stream_last_error"));
        assert!(hints[0].contains("--link-lib"));
        assert!(hints[0].contains("hew-cabi"));
        assert!(hints[0].contains("panic = \"abort\""));
    }

    #[test]
    fn diagnose_duplicate_hew_symbol_apple_ld() {
        // Apple system ld: leading underscore + single quotes.
        let stderr = "duplicate symbol '_hew_stream_last_errno' in:\n    a.o\n    b.o\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("hew_stream_last_errno"));
        assert!(
            !hints[0].contains("'_hew"),
            "leading underscore must be normalized"
        );
    }

    #[test]
    fn diagnose_duplicate_hew_symbol_gnu_ld() {
        let stderr =
            "b.o: multiple definition of `hew_stream_last_error'; a.o: first defined here\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("hew_stream_last_error"));
        assert!(hints[0].contains("hew-cabi"));
    }

    #[test]
    fn diagnose_duplicate_generic_symbol_is_non_hew_note() {
        let stderr = "ld64.lld: error: duplicate symbol: _my_app_thing\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("duplicate symbol"));
        // Generic note, NOT the hew-specific recipe.
        assert!(!hints[0].contains("hew-cabi"));
    }

    #[test]
    fn diagnose_duplicate_rust_internal_symbol_names_toolchain_mismatch() {
        // Captured shape from linking a fat-LTO libhew.a against a package
        // archive whose verbatim libstd member could not dedupe: ld64.lld
        // demangles, so both raw and demangled std symbols appear.
        let stderr = "\
            ld64.lld: error: duplicate symbol: rust_eh_personality\n\
            >>> defined in /toolchain/libhew.a(hew-140483c00b278068.hew.deadbeef-cgu.0.rcgu.o)\n\
            >>> defined in /pkg/libhew_hew_queue_mqtt.a(std-9cc64aabf2d9c512.std.cafe-cgu.0.rcgu.o)\n\
            ld64.lld: error: duplicate symbol: std::panicking::EMPTY_PANIC::h0123456789abcdef\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("DIFFERENT Rust toolchain"));
        assert!(hints[0].contains("pinned rustc"));
        // The toolchain-mismatch hint, NOT the mis-shaped-package recipe.
        assert!(!hints[0].contains("hew-cabi"));
    }

    #[test]
    fn diagnose_duplicate_rust_internal_symbol_gnu_ld_mangled() {
        // GNU ld does not demangle: the libstd internals arrive as `_ZN3std…`.
        let stderr = "b.o: multiple definition of \
             `_ZN3std9panicking11EMPTY_PANIC17h0123456789abcdefE'; a.o: first defined here\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("DIFFERENT Rust toolchain"));
    }

    #[test]
    fn diagnose_duplicate_hew_takes_precedence_over_rust_internal() {
        // A mis-shaped package that bundles the runtime usually collides on
        // BOTH hew_* and libstd symbols; the actionable recipe is the hew one.
        let stderr = "\
            ld64.lld: error: duplicate symbol: hew_stream_last_error\n\
            ld64.lld: error: duplicate symbol: rust_eh_personality\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1);
        assert!(hints[0].contains("duplicate Hew runtime symbol"));
    }

    #[test]
    fn diagnose_duplicate_folds_multiple_hew_symbols_into_one_hint() {
        // lld prints one error per duplicate plus ">>> defined in" provenance
        // lines, which must be ignored. Two hew dups fold into one recipe hint.
        let stderr = "\
            ld64.lld: error: duplicate symbol: hew_stream_last_error\n\
            >>> defined in libhew.a\n\
            >>> defined in libmod.a\n\
            ld64.lld: error: duplicate symbol: hew_stream_last_errno\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 1, "both hew dups fold into one recipe hint");
        assert!(hints[0].contains("hew_stream_last_error"));
        assert!(hints[0].contains("hew_stream_last_errno"));
    }

    #[test]
    fn diagnose_duplicate_and_undefined_coexist() {
        // A feature hint and a duplicate hint can both be present.
        let stderr = "\
            foo.o: undefined reference to `hew_json_parse'\n\
            ld64.lld: error: duplicate symbol: hew_stream_last_error\n";
        let hints = diagnose_linker_errors(stderr);
        assert_eq!(hints.len(), 2);
        assert!(hints.iter().any(|h| h.contains("serialization")));
        assert!(hints
            .iter()
            .any(|h| h.contains("duplicate Hew runtime symbol")));
    }

    // ── has_tool ──────────────────────────────────────────────────────

    // `true` does not exist on Windows; the probe itself is Unix-only.
    #[cfg(unix)]
    #[test]
    fn has_tool_finds_true_command() {
        assert!(has_tool("true"));
    }

    #[test]
    fn has_tool_rejects_nonexistent_tool() {
        assert!(!has_tool("definitely_not_a_real_tool_abc123xyz"));
    }

    // ── coverage_instrument_enabled ───────────────────────────────────

    #[test]
    fn coverage_enabled_with_clang_and_env() {
        assert!(coverage_instrument_enabled("clang", true));
    }

    #[test]
    fn coverage_disabled_when_env_unset() {
        assert!(!coverage_instrument_enabled("clang", false));
    }

    #[test]
    fn coverage_disabled_for_cc_even_with_env() {
        // `-fprofile-instr-generate` is clang-only; a `cc`-only host must not
        // receive it, so coverage degrades to a normal build.
        assert!(!coverage_instrument_enabled("cc", true));
    }

    // ── HEW_COVERAGE env-var contract (value must be exactly "1") ────
    // These tests mutate the process environment; serialize them with ENV_LOCK.
    static ENV_LOCK: Mutex<()> = Mutex::new(());

    #[test]
    fn coverage_env_zero_is_not_enabled() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::set_var("HEW_COVERAGE", "0") };
        let enabled = coverage_instrument_enabled(
            "clang",
            std::env::var_os("HEW_COVERAGE").as_deref() == Some(std::ffi::OsStr::new("1")),
        );
        // SAFETY: same guard as above.
        unsafe { std::env::remove_var("HEW_COVERAGE") };
        assert!(!enabled, "HEW_COVERAGE=0 must not enable instrumentation");
    }

    #[test]
    fn coverage_env_empty_is_not_enabled() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::set_var("HEW_COVERAGE", "") };
        let enabled = coverage_instrument_enabled(
            "clang",
            std::env::var_os("HEW_COVERAGE").as_deref() == Some(std::ffi::OsStr::new("1")),
        );
        // SAFETY: same guard as above.
        unsafe { std::env::remove_var("HEW_COVERAGE") };
        assert!(!enabled, "HEW_COVERAGE='' must not enable instrumentation");
    }

    #[test]
    fn requested_address_sanitizer_rejects_a_non_clang_linker() {
        let compiler = NativeCompiler {
            program: "gcc".to_string(),
            accepts_target_flag: false,
        };
        assert!(validate_sanitizer_linker(&compiler, None).is_ok());
        let error = validate_sanitizer_linker(&compiler, Some(Sanitizer::Address)).unwrap_err();
        assert!(error.contains("AddressSanitizer requires a clang linker"));
    }

    #[test]
    fn requested_address_sanitizer_accepts_a_clang_driver_alias() {
        let compiler = NativeCompiler {
            program: "/opt/llvm/bin/clang-22".to_string(),
            accepts_target_flag: true,
        };
        assert!(validate_sanitizer_linker(&compiler, Some(Sanitizer::Address)).is_ok());
    }

    #[cfg(not(target_os = "windows"))]
    #[test]
    fn native_unix_without_clang_falls_back_to_cc_without_target_flag() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::remove_var("HEW_CC") };
        let target = TargetSpec::from_requested(None).expect("host target");
        let compiler = select_native_compiler_with(&target, |tool| {
            (tool != "clang").then(|| "cc (Ubuntu 15.2.0-16ubuntu1) 15.2.0".to_string())
        })
        .expect("cc fallback");

        assert_eq!(
            compiler,
            NativeCompiler {
                program: "cc".to_string(),
                accepts_target_flag: false
            }
        );
    }

    #[test]
    fn native_compiler_prefers_clang_with_target_flag() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::remove_var("HEW_CC") };
        let target = TargetSpec::from_requested(None).expect("host target");
        let compiler = select_native_compiler_with(&target, |tool| {
            (tool == "clang").then(|| CLANG_BANNER.to_string())
        })
        .expect("clang selected");

        assert_eq!(
            compiler,
            NativeCompiler {
                program: "clang".to_string(),
                accepts_target_flag: true
            }
        );
    }

    const CLANG_BANNER: &str = "Ubuntu clang version 20.1.8 (++20250918)";
    const GCC_BANNER: &str = "cc (Ubuntu 15.2.0-16ubuntu1) 15.2.0";

    #[test]
    fn hew_cc_selects_named_driver_when_present() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::set_var("HEW_CC", "/opt/my-cc") };
        let target = TargetSpec::from_requested(None).expect("host target");
        let compiler = select_native_compiler_with(&target, |tool| {
            (tool == "/opt/my-cc").then(|| CLANG_BANNER.to_string())
        })
        .expect("HEW_CC driver selected");
        // SAFETY: same guard as above.
        unsafe { std::env::remove_var("HEW_CC") };

        assert_eq!(
            compiler,
            NativeCompiler {
                program: "/opt/my-cc".to_string(),
                accepts_target_flag: true
            }
        );
    }

    #[test]
    fn hew_cc_missing_tool_names_value_and_package() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::set_var("HEW_CC", "/nonexistent/cc") };
        let target = TargetSpec::from_requested(None).expect("host target");
        let error = select_native_compiler_with(&target, |_| None).unwrap_err();
        // SAFETY: same guard as above.
        unsafe { std::env::remove_var("HEW_CC") };

        assert!(
            error.contains("/nonexistent/cc"),
            "must name the literal HEW_CC value: {error}"
        );
        assert!(
            error.contains(crate::toolchain_hint::HostFamily::host().c_toolchain_advice()),
            "must give this host's install command: {error}"
        );
    }

    #[test]
    fn hew_cc_unset_leaves_the_existing_probe_order_untouched() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::remove_var("HEW_CC") };
        let target = TargetSpec::from_requested(None).expect("host target");
        let compiler = select_native_compiler_with(&target, |tool| {
            (tool == "clang").then(|| CLANG_BANNER.to_string())
        })
        .expect("clang selected");

        assert_eq!(compiler.program, "clang");
    }

    #[test]
    fn hew_cc_naming_a_gcc_driver_withholds_the_target_flag() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::set_var("HEW_CC", "/usr/bin/cc") };
        let target = TargetSpec::from_requested(None).expect("host target");
        let compiler = select_native_compiler_with(&target, |tool| {
            (tool == "/usr/bin/cc").then(|| GCC_BANNER.to_string())
        })
        .expect("HEW_CC driver selected");
        // SAFETY: same guard as above.
        unsafe { std::env::remove_var("HEW_CC") };

        assert_eq!(
            compiler,
            NativeCompiler {
                program: "/usr/bin/cc".to_string(),
                accepts_target_flag: false
            }
        );
    }

    #[test]
    fn driver_version_banner_identifies_the_clang_family() {
        for clang in [
            CLANG_BANNER,
            "clang version 22.1.6",
            "Apple clang version 17.0.0 (clang-1700.0.13.3)",
        ] {
            assert!(
                driver_version_is_clang(clang),
                "must read as clang: {clang}"
            );
        }
        for gcc in [
            GCC_BANNER,
            "gcc (GCC) 15.2.0",
            "x86_64-linux-gnu-gcc-15 (Ubuntu 15.2.0-16ubuntu1) 15.2.0",
        ] {
            assert!(
                !driver_version_is_clang(gcc),
                "must not read as clang: {gcc}"
            );
        }
    }

    #[cfg(not(target_os = "windows"))]
    #[test]
    fn native_unix_neither_clang_nor_cc_names_both_in_error() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::remove_var("HEW_CC") };
        let target = TargetSpec::from_requested(None).expect("host target");
        let error = select_native_compiler_with(&target, |_| None).unwrap_err();

        assert!(error.contains("clang"), "must name clang: {error}");
        assert!(error.contains("cc"), "must name cc: {error}");
    }

    #[test]
    fn windows_missing_clang_message_names_required_tools_and_provisioning() {
        let error = windows_missing_clang_error();

        assert!(error.contains("clang.exe"));
        assert!(error.contains("lld-link"));
        assert!(error.contains("winget install LLVM.LLVM"));
        assert!(error.contains("PATH"));
        assert!(error.contains("vcvars64.bat"));
    }

    #[cfg(all(
        target_os = "linux",
        any(target_arch = "aarch64", target_arch = "x86_64")
    ))]
    #[test]
    fn linux_cross_arch_tuple_only_advertises_gnu_multiarch() {
        let gnu_triple = if cfg!(target_arch = "aarch64") {
            "x86_64-unknown-linux-gnu"
        } else {
            "aarch64-unknown-linux-gnu"
        };
        let musl_triple = if cfg!(target_arch = "aarch64") {
            "x86_64-unknown-linux-musl"
        } else {
            "aarch64-unknown-linux-musl"
        };
        let gnu_target = TargetSpec::from_requested(Some(gnu_triple)).expect("gnu target");
        let musl_target = TargetSpec::from_requested(Some(musl_triple)).expect("musl target");

        assert_eq!(
            linux_cross_arch_tuple(&gnu_target),
            Some(if cfg!(target_arch = "aarch64") {
                "x86_64-linux-gnu"
            } else {
                "aarch64-linux-gnu"
            })
        );
        assert_eq!(
            linux_cross_arch_tuple(&musl_target),
            None,
            "musl targets must not be mapped onto GNU Debian multiarch tuples"
        );
    }

    #[cfg(all(
        target_os = "linux",
        any(target_arch = "aarch64", target_arch = "x86_64")
    ))]
    #[test]
    fn linux_cross_target_without_clang_errors() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: single-threaded via ENV_LOCK; no other threads touch this var.
        unsafe { std::env::remove_var("HEW_CC") };
        let target_triple = if cfg!(target_arch = "aarch64") {
            "x86_64-unknown-linux-gnu"
        } else {
            "aarch64-unknown-linux-gnu"
        };
        let target = TargetSpec::from_requested(Some(target_triple)).expect("cross target");
        let error = select_native_compiler_with(&target, |_| None).unwrap_err();

        assert!(error.contains("clang not found"));
        assert!(error.contains(target_triple));
    }

    #[test]
    fn rustc_sysroot_probe_missing_tool_is_actionable() {
        let err = run_probe_command(
            "Rust sysroot probe",
            "rustc",
            &["--print", "sysroot"],
            |_program, _args| {
                Err(std::io::Error::new(
                    std::io::ErrorKind::NotFound,
                    "No such file or directory",
                ))
            },
        )
        .unwrap_err();

        let message = err.to_string();
        assert!(message.contains("Rust sysroot probe failed"));
        assert!(message.contains("rustc --print sysroot"));
        assert!(message.contains("No such file or directory"));
    }

    #[test]
    fn rustc_sysroot_probe_non_zero_exit_is_actionable() {
        let err = run_probe_command(
            "Rust sysroot probe",
            "rustc",
            &["--print", "sysroot"],
            |_program, _args| {
                Ok(mock_output(
                    exit_status(1),
                    Vec::new(),
                    b"toolchain missing",
                ))
            },
        )
        .unwrap_err();

        let message = err.to_string();
        assert!(message.contains("Rust sysroot probe failed"));
        assert!(message.contains("rustc --print sysroot"));
        assert!(message.contains("toolchain missing"));
    }

    #[test]
    fn rustc_sysroot_probe_non_utf8_stdout_is_actionable() {
        let err = run_probe_command(
            "Rust sysroot probe",
            "rustc",
            &["--print", "sysroot"],
            |_program, _args| {
                Ok(mock_output(
                    exit_status(0),
                    vec![0xf0, 0x28, 0x8c, 0x28],
                    b"",
                ))
            },
        )
        .unwrap_err();

        let message = err.to_string();
        assert!(message.contains("Rust sysroot probe failed"));
        assert!(message.contains("non-UTF-8 stdout"));
    }

    #[test]
    fn rustc_sysroot_probe_success_trims_stdout() {
        let stdout = run_probe_command(
            "Rust sysroot probe",
            "rustc",
            &["--print", "sysroot"],
            |_program, _args| {
                Ok(mock_output(
                    exit_status(0),
                    b"/toolchain/sysroot\n".to_vec(),
                    b"",
                ))
            },
        )
        .expect("probe succeeds");

        assert_eq!(stdout, "/toolchain/sysroot");
    }

    #[test]
    fn wasm_linker_probe_missing_linker_lists_candidates() {
        let err = find_wasm_ld_with(|_| false, |_| false).unwrap_err();
        let message = err.to_string();
        assert!(message.contains("WASM linker probe failed"));
        assert!(message.contains("usable WASM linker"));
        assert!(message.contains("PATH: wasm-ld"));
        let major = env!("HEW_LLVM_MAJOR");
        assert!(message.contains(&format!("PATH: wasm-ld-{major}")));
        assert!(message.contains(&format!("/usr/lib/llvm-{major}/bin/wasm-ld")));
        assert!(message.contains(&format!("/usr/local/llvm{major}/bin/wasm-ld")));
        assert!(message.contains(&format!("/opt/homebrew/opt/llvm@{major}/bin/wasm-ld")));
    }

    #[test]
    fn wasm_linker_probe_prefers_the_build_llvm_over_older_installs() {
        let major: u32 = env!("HEW_LLVM_MAJOR").parse().unwrap();
        let newest = format!("/usr/lib/llvm-{major}/bin/wasm-ld");
        let older = format!("/usr/lib/llvm-{}/bin/wasm-ld", major - 1);
        let linker = find_wasm_ld_with(|_| false, |path| path == newest || path == older)
            .expect("apt LLVM directory lookup succeeds");
        assert_eq!(linker, newest);
    }

    #[test]
    fn lld_major_reads_distribution_and_upstream_versions() {
        assert_eq!(lld_major("Debian LLD 14.0.6"), Some(14));
        assert_eq!(
            lld_major("LLD 19.1.7 (compatible with GNU linkers)"),
            Some(19)
        );
        assert_eq!(lld_major("mold 2.4.0"), None);
    }

    #[test]
    fn a_wasm_linker_without_import_dynamic_is_named_as_too_old() {
        let message = outdated_wasm_ld("/usr/bin/wasm-ld", "Debian LLD 14.0.6").unwrap();
        assert!(
            message.contains("`/usr/bin/wasm-ld` is LLD 14;"),
            "{message}"
        );
        assert!(message.contains("needs LLD 15 or later"), "{message}");
        assert_eq!(outdated_wasm_ld("wasm-ld", "LLD 15.0.0"), None);
    }

    #[test]
    fn wasm_linker_probe_success_still_prefers_path_lookup() {
        let linker = find_wasm_ld_with(|name| name == "wasm-ld-21", |_| true)
            .expect("versioned PATH lookup succeeds");
        assert_eq!(linker, "wasm-ld-21");
    }

    // ── find_hew_lib ──────────────────────────────────────────────────

    #[test]
    fn find_hew_lib_nonexistent_returns_error() {
        let result = find_hew_lib("nonexistent_lib_xyz.a", "aarch64-apple-darwin", true);
        assert!(result.is_err());
        let err = result.unwrap_err();
        assert!(err.contains("cannot find nonexistent_lib_xyz.a"));
        assert!(err.contains("make stdlib"));
    }

    #[test]
    fn hew_lib_candidates_prioritize_target_specific_installed_paths() {
        let exe_dir = std::path::Path::new("/opt/hew/bin");
        let candidates = hew_lib_candidates(exe_dir, "libhew.a", "aarch64-apple-darwin", true);
        let expected: Vec<_> = [
            "/opt/hew/bin/../lib/aarch64-apple-darwin/libhew.a",
            "/opt/hew/bin/../lib/hew/aarch64-apple-darwin/libhew.a",
            "/opt/hew/bin/../lib64/hew/aarch64-apple-darwin/libhew.a",
            "/opt/hew/bin/../lib/libhew.a",
            "/opt/hew/bin/../lib/hew/libhew.a",
            "/opt/hew/bin/../lib64/hew/libhew.a",
        ]
        .into_iter()
        .map(std::path::PathBuf::from)
        .collect();
        assert_eq!(&candidates[..expected.len()], expected.as_slice());
    }

    #[test]
    fn debug_candidates_unconditionally_prefer_the_matching_cargo_profile() {
        let exe_dir = std::path::Path::new("/repo/target/debug");
        let candidates = hew_lib_candidates(exe_dir, "libhew.a", "aarch64-apple-darwin", true);

        assert_eq!(
            candidates[0],
            std::path::PathBuf::from("/repo/target/aarch64-apple-darwin/debug/libhew_native.a")
        );
        assert_eq!(
            candidates[1],
            std::path::PathBuf::from("/repo/target/debug/libhew_native.a")
        );
        let release_lib = candidates
            .iter()
            .position(|candidate| candidate.ends_with("target/release-lib/libhew_native.a"))
            .expect("release-lib fallback remains available");
        assert!(
            release_lib > 1,
            "no debug link may let a stale release-lib shadow the matching debug archive"
        );
    }

    #[test]
    fn release_candidates_use_the_non_lto_release_lib_profile() {
        let exe_dir = std::path::Path::new("/repo/target/release");
        let candidates = hew_lib_candidates(exe_dir, "libhew.a", "aarch64-apple-darwin", true);

        assert_eq!(
            candidates[0],
            std::path::PathBuf::from(
                "/repo/target/aarch64-apple-darwin/release-lib/libhew_native.a"
            )
        );
        assert_eq!(
            candidates[1],
            std::path::PathBuf::from("/repo/target/release-lib/libhew_native.a")
        );
        let plain_release = candidates
            .iter()
            .position(|candidate| candidate.ends_with("target/release/libhew_native.a"))
            .expect("plain release fallback remains available");
        assert!(
            plain_release > 1,
            "a release compiler must prefer the consumer-linkable release-lib archive"
        );
    }

    #[test]
    fn custom_profile_candidates_prefer_the_paired_archive() {
        let exe_dir = std::path::Path::new("/repo/target/perf");
        let triple = "aarch64-apple-darwin";

        let host = hew_lib_candidates(exe_dir, "libhew.a", triple, true);
        assert_eq!(
            host[0],
            std::path::PathBuf::from("/repo/target/aarch64-apple-darwin/perf/libhew_native.a")
        );
        assert_eq!(
            host[1],
            std::path::PathBuf::from("/repo/target/perf/libhew_native.a")
        );
        let stale_release_lib = host
            .iter()
            .position(|candidate| candidate.ends_with("target/release-lib/libhew_native.a"))
            .expect("release-lib remains an installed/development fallback");
        assert!(
            stale_release_lib > 1,
            "a stale release-lib must not shadow the archive paired with a custom-profile compiler"
        );

        let cross = hew_lib_candidates(exe_dir, "libhew.a", triple, false);
        assert_eq!(
            cross[0],
            std::path::PathBuf::from("/repo/target/aarch64-apple-darwin/perf/libhew_native.a"),
            "cross compilation must preserve the custom profile below the target triple"
        );
        assert_ne!(
            cross.get(1),
            Some(&std::path::PathBuf::from(
                "/repo/target/perf/libhew_native.a"
            )),
            "a host custom-profile archive must not satisfy a cross-target link"
        );
    }

    #[test]
    fn hew_lib_candidates_prefer_release_lib_over_stale_release() {
        // The shipped archive builds under `[profile.release-lib]` (non-LTO).
        // A plain `cargo build --release` still leaves a fat-LTO archive in
        // `target/release/`, which cannot dedupe against external staticlibs —
        // when both exist, the linkable release-lib one must win. The ordering
        // must hold for both platform archive names; matching is component-wise
        // (`Path::ends_with`) so `Path::join`'s host separator cannot skew it.
        for (name, cargo_name, triple) in [
            ("libhew.a", "libhew_native.a", "aarch64-apple-darwin"),
            ("hew.lib", "hew_native.lib", "x86_64-pc-windows-msvc"),
        ] {
            let exe_dir = std::path::Path::new("/repo/target/release");
            let candidates = hew_lib_candidates(exe_dir, name, triple, true);
            let position = |suffix: String| {
                candidates
                    .iter()
                    .position(|path| path.ends_with(&suffix))
                    .unwrap_or_else(|| {
                        panic!("candidate ending `{suffix}` missing: {candidates:?}")
                    })
            };

            // Host fallback: release-lib before the plain release archive.
            assert!(
                position(format!("/repo/target/release-lib/{cargo_name}"))
                    < position(format!("/repo/target/release/{cargo_name}"))
            );
            assert!(
                position(format!("/repo/target/release-lib/{cargo_name}"))
                    < position(format!("../../target/release/{cargo_name}"))
            );

            // Cross-target block: <triple>/release-lib before <triple>/release.
            assert!(
                position(format!("{triple}/release-lib/{cargo_name}"))
                    < position(format!("{triple}/release/{cargo_name}"))
            );
        }
    }

    #[test]
    fn hew_lib_candidates_probe_cargo_target_triple_dirs_before_host_fallbacks() {
        let exe_dir = std::path::Path::new("/repo/target/debug");
        let candidates = hew_lib_candidates(exe_dir, "hew.lib", "x86_64-pc-windows-msvc", false);
        let cross_release = std::path::PathBuf::from(
            "/repo/target/debug/../../target/x86_64-pc-windows-msvc/release/hew_native.lib",
        );
        let cross_debug = std::path::PathBuf::from(
            "/repo/target/debug/../../target/x86_64-pc-windows-msvc/debug/hew_native.lib",
        );
        let host_same_dir = std::path::PathBuf::from("/repo/target/debug/hew_native.lib");
        let cross_release_index = candidates
            .iter()
            .position(|path| path == &cross_release)
            .expect("cross-target release candidate");
        let cross_debug_index = candidates
            .iter()
            .position(|path| path == &cross_debug)
            .expect("cross-target debug candidate");
        let host_same_dir_index = candidates
            .iter()
            .position(|path| path == &host_same_dir)
            .expect("same-dir host fallback candidate");
        assert!(cross_release_index < host_same_dir_index);
        assert!(cross_debug_index < host_same_dir_index);
    }

    #[test]
    fn hew_lib_candidates_follow_an_external_cargo_target_dir() {
        let exe_dir = std::path::Path::new("/scratch/cargo-out/debug");
        let triple = "aarch64-unknown-linux-gnu";
        let candidates = hew_lib_candidates(exe_dir, "libhew.a", triple, false);
        let cross_debug = std::path::PathBuf::from(
            "/scratch/cargo-out/aarch64-unknown-linux-gnu/debug/libhew_native.a",
        );
        let host_debug = std::path::PathBuf::from("/scratch/cargo-out/debug/libhew_native.a");
        let cross_debug_index = candidates
            .iter()
            .position(|path| path == &cross_debug)
            .expect("cross-target archive under external target root");
        let host_debug_index = candidates
            .iter()
            .position(|path| path == &host_debug)
            .expect("flat host archive");

        assert!(cross_debug_index < host_debug_index);
    }

    #[test]
    fn hew_lib_candidates_find_a_debug_archive_under_a_custom_target_dir() {
        // A release-built driver under a `CARGO_TARGET_DIR` not named
        // `target` must still find a debug-only sibling archive.
        let exe_dir = std::path::Path::new("/scratch/isolated-target/release");
        let triple = "aarch64-apple-darwin";
        let candidates = hew_lib_candidates(exe_dir, "libhew.a", triple, true);
        let flat_debug = std::path::PathBuf::from("/scratch/isolated-target/debug/libhew_native.a");
        let flat_debug_index = candidates
            .iter()
            .position(|path| path == &flat_debug)
            .expect("flat debug archive under the custom target dir must be a candidate");
        let flat_release_lib =
            std::path::PathBuf::from("/scratch/isolated-target/release-lib/libhew_native.a");
        let flat_release_lib_index = candidates
            .iter()
            .position(|path| path == &flat_release_lib)
            .expect("flat release-lib archive under the custom target dir must be a candidate");
        // Profile order (release-lib, release, debug) is preserved so a
        // release-lib sibling still shadows a debug one when both exist.
        assert!(
            flat_release_lib_index < flat_debug_index,
            "release-lib must be probed before debug under a custom target dir"
        );
    }

    #[test]
    fn find_hew_lib_error_lists_searched_candidates() {
        let result = find_hew_lib("nonexistent_lib_xyz.a", "aarch64-apple-darwin", true);
        let err = result.expect_err("a nonexistent archive name must fail");
        assert!(
            err.contains("Searched:"),
            "error must list the searched candidate paths: {err}"
        );
        assert!(
            err.contains("nonexistent_lib_xyz.a"),
            "searched paths must name the archive being looked up: {err}"
        );
    }

    // The fixture path is a POSIX absolute path; it does not exercise
    // Windows path semantics, so this test does not apply there.
    #[cfg(unix)]
    #[test]
    fn wasm_lib_candidates_reject_flat_host_fallbacks() {
        let exe_dir = std::path::Path::new("/repo/target/debug");
        let candidates = hew_wasm_lib_candidates(exe_dir, WASM_RUNTIME_ARCHIVE, "wasm32-wasip1");

        assert!(
            !candidates.contains(&std::path::PathBuf::from(
                "/repo/target/debug/libhew_runtime.a"
            )),
            "same-dir host runtime archive must not satisfy a WASM link"
        );
        assert!(
            !candidates.contains(&std::path::PathBuf::from(
                "/repo/target/debug/../../target/debug/libhew_runtime.a"
            )),
            "host target/debug runtime archive must not satisfy a WASM link"
        );
        assert!(
            candidates.iter().any(|path| path
                .display()
                .to_string()
                .contains("wasm32-wasip1/debug/libhew_runtime.a")),
            "WASM target-specific runtime archive candidate missing: {candidates:?}"
        );
    }

    #[test]
    fn wasm_link_uses_one_target_directory_in_dependency_order() {
        let root = tempfile::tempdir().expect("temp dir");
        let exe_dir = root.path().join("debug");
        std::fs::create_dir(&exe_dir).unwrap();
        let guest = root.path().join("wasm32-wasip1/debug");
        let runtime = guest.join(WASM_RUNTIME_ARCHIVE);
        let libc = guest.join("libwasi_libc.a");
        let stdlib = guest.join("libhew_std.a");
        std::fs::create_dir_all(&guest).unwrap();
        std::fs::write(&runtime, b"guest").unwrap();
        std::fs::write(&libc, b"guest libc").unwrap();

        // A runtime-only Cargo build must ignore unrelated installations.
        let other = root.path().join("lib/wasm32-wasip1");
        std::fs::create_dir_all(&other).unwrap();
        std::fs::write(other.join("libhew_std.a"), b"unrelated").unwrap();
        std::fs::write(other.join("libwasi_libc.a"), b"unrelated").unwrap();
        assert_eq!(
            find_wasm_link_libs(&exe_dir, "wasm32-wasip1").unwrap(),
            [runtime.clone(), libc.clone()]
        );

        std::fs::write(&stdlib, b"guest stdlib").unwrap();
        assert_eq!(
            find_wasm_link_libs(&exe_dir, "wasm32-wasi").unwrap(),
            [stdlib, runtime, libc]
        );
    }

    #[test]
    fn wasm_link_resolves_installed_target_directories() {
        for layout in ["lib", "lib/hew", "lib64/hew"] {
            let root = tempfile::tempdir().expect("temp dir");
            let bin = root.path().join("bin");
            std::fs::create_dir(&bin).unwrap();
            let guest = bin.join("..").join(layout).join("wasm32-wasip1");
            std::fs::create_dir_all(&guest).unwrap();
            let paths = ["libhew_std.a", WASM_RUNTIME_ARCHIVE, "libwasi_libc.a"]
                .map(|name| guest.join(name));
            for path in &paths {
                std::fs::write(path, b"archive").unwrap();
            }
            assert_eq!(find_wasm_link_libs(&bin, "wasm32-wasi").unwrap(), paths);
        }
    }

    #[test]
    fn missing_wasm_runtime_error_is_actionable() {
        let candidates = vec![std::path::PathBuf::from(
            "/repo/target/wasm32-wasip1/debug/libhew_runtime.a",
        )];
        let message = format_missing_wasm_runtime_error("wasm32-wasip1", &candidates);

        assert!(message.contains("cannot find libhew_runtime.a"));
        assert!(message.contains("make wasm-runtime"));
        assert!(message
            .contains("cargo build -p hew-runtime --target wasm32-wasip1 --no-default-features"));
        assert!(message.contains("/repo/target/wasm32-wasip1/debug/libhew_runtime.a"));
    }

    #[test]
    fn unresolved_hew_wasm_imports_reports_env_hew_symbols() {
        let wasm = wasm_with_func_imports(&[
            ("env", "hew_print_value"),
            ("env", "hew_coro_safepoint"),
            ("wasi_snapshot_preview1", "fd_write"),
        ]);
        let imports = unresolved_hew_wasm_imports(&wasm).expect("parse imports");

        assert_eq!(
            imports,
            vec![
                "env::hew_coro_safepoint".to_string(),
                "env::hew_print_value".to_string()
            ]
        );
    }

    #[test]
    fn unresolved_hew_wasm_imports_ignores_non_hew_imports() {
        let wasm = wasm_with_func_imports(&[
            ("env", "not_hew"),
            ("host", "hew_print_value"),
            ("wasi_snapshot_preview1", "proc_exit"),
        ]);
        let imports = unresolved_hew_wasm_imports(&wasm).expect("parse imports");

        assert!(imports.is_empty());
    }

    fn wasm_with_func_imports(imports: &[(&str, &str)]) -> Vec<u8> {
        let mut wasm = b"\0asm\x01\0\0\0".to_vec();
        let mut payload = Vec::new();
        push_leb_u32(
            &mut payload,
            u32::try_from(imports.len()).expect("test import count fits in u32"),
        );
        for (module, name) in imports {
            push_wasm_name(&mut payload, module);
            push_wasm_name(&mut payload, name);
            payload.push(0x00); // function import
            push_leb_u32(&mut payload, 0); // type index; parser does not validate it here
        }
        wasm.push(2); // import section
        push_leb_u32(
            &mut wasm,
            u32::try_from(payload.len()).expect("test import section fits in u32"),
        );
        wasm.extend(payload);
        wasm
    }

    fn push_wasm_name(bytes: &mut Vec<u8>, name: &str) {
        push_leb_u32(
            bytes,
            u32::try_from(name.len()).expect("test import name fits in u32"),
        );
        bytes.extend(name.as_bytes());
    }

    fn push_leb_u32(bytes: &mut Vec<u8>, mut value: u32) {
        loop {
            let mut byte = (value & 0x7f) as u8;
            value >>= 7;
            if value != 0 {
                byte |= 0x80;
            }
            bytes.push(byte);
            if value == 0 {
                break;
            }
        }
    }

    // ── output-path sanitization ──────────────────────────────────────

    #[test]
    fn output_path_dash_prefix_is_sanitised() {
        let output_path = "-evil";
        let safe = if output_path.starts_with('-') {
            format!("./{output_path}")
        } else {
            output_path.to_string()
        };
        assert_eq!(safe, "./-evil");
    }

    fn mock_output(
        status: std::process::ExitStatus,
        stdout: Vec<u8>,
        stderr: &[u8],
    ) -> std::process::Output {
        std::process::Output {
            status,
            stdout,
            stderr: stderr.to_vec(),
        }
    }

    #[cfg(unix)]
    fn exit_status(code: i32) -> std::process::ExitStatus {
        std::process::ExitStatus::from_raw(code << 8)
    }

    #[cfg(windows)]
    fn exit_status(code: i32) -> std::process::ExitStatus {
        std::process::ExitStatus::from_raw(code.cast_unsigned())
    }
}
