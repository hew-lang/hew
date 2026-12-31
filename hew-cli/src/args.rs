//! CLI argument definitions using `clap` derive macros.

use std::path::PathBuf;

use clap::{Args, Parser, Subcommand, ValueEnum};
use hew_pkg::cli::DependencyPolicy;

use crate::failure::{self, Kind};
use crate::members::MemberArgs;

const EVAL_AFTER_HELP: &str = "\
Without an expression or a file, `hew eval` opens a prompt. Definitions and
values stay for later lines, an expression prints its value, and `:help` lists
the prompt's commands.

A script is a file of declarations, statements and expressions with no `main`.
It runs as one program from top to bottom, and each expression on its own prints
its value.

Examples:
  hew eval '[3, 1, 2].len()'          Print a value
  hew eval report.hew                 Run a script
  hew eval - < report.hew             Run a script from standard input
  hew eval --lines 'line.len()'       Run once for each line of standard input
";

/// The Hew programming language compiler.
#[derive(Debug, Parser)]
#[command(
    name = "hew",
    version = hew_compile::VERSION,
    about,
    after_help = "Every coded error, such as `error[E_OWN_USE_AFTER_MOVE]`, has a reference page.\nRead one with `hew explain <CODE>`, or browse them all at https://docs.hew.sh/err",
    propagate_version = true
)]
pub struct Cli {
    /// Run as if started in DIR: input paths, output paths and the enclosing
    /// package are all found from there.
    #[arg(short = 'C', global = true, value_name = "DIR")]
    pub directory: Option<PathBuf>,
    #[command(subcommand)]
    pub command: Option<Command>,
}

#[derive(Debug, Subcommand)]
pub enum Command {
    /// Compile and run a .hew file.
    ///
    /// Use Ctrl-C or send SIGTERM to stop a run on macOS. Sending SIGKILL to
    /// the runner alone can leave the compiled program running and its
    /// temporary directory on disk.
    Run(RunArgs),
    /// Run a program and replace its code each time you save.
    ///
    /// Actors keep their state and connections stay open: each message a
    /// running actor takes next is handled by the new code. A change that does
    /// not compile leaves the program as it was. A change to an actor's fields
    /// or messages needs a restart, which `hew live` offers.
    Live(crate::reload::LiveArgs),
    /// Debug a program, attach to a process or symbolize addresses.
    Debug(DebugArgs),
    /// Check syntax, types, ownership and effects without building an executable.
    Check(CheckArgs),
    /// Apply the compiler's machine-checked fixes to the selected sources.
    Fix(FixArgs),
    /// Compile a .hew file to a native binary on disk (like `go build`).
    ///
    /// Builds are optimized. `-g` builds for a debugger, without optimization.
    Build(BuildArgs),
    /// Run declared source generators, or check their committed output.
    Generate(GenerateArgs),
    /// Generate documentation for the enclosing package or the given paths.
    Doc(DocArgs),
    /// Ask what a name is, where it is declared and who uses it.
    Query(crate::query::QueryArgs),
    /// Explain an error code, lint, keyword or standard library name.
    ///
    /// Every coded error (`error[E_...]`) has a reference page describing
    /// its cause and fixes. Without a code, list every code. The same pages
    /// are published at <https://docs.hew.sh/err/>.
    Explain(ExplainArgs),
    /// Print an expression's value, run a script, or open a prompt.
    Eval(EvalArgs),
    /// Run tests.
    Test(TestArgs),
    /// Run benchmarks with calibrated samples and saved baselines.
    Bench(BenchArgs),
    /// Wire schemas and service interfaces.
    Wire(WireCommand),
    /// Manage persistent node identities.
    Node(NodeCommand),
    /// State machine tools.
    Machine(MachineCommand),
    /// Format Hew source files or project directories in-place, or read stdin.
    Fmt(FmtArgs),
    /// Scaffold a manifest-first project (`hew.toml` + starter source + merged `.gitignore`).
    Init(InitArgs),
    /// Create a new manifest-first project directory and initialize it as a
    /// git repository.
    ///
    /// Like `cargo new`: creates `<name>/`, scaffolds it exactly as `hew
    /// init` would, and runs `git init` unless the new directory already
    /// sits inside a repository. Use `hew init` to scaffold the current
    /// directory in place without touching git.
    New(NewArgs),
    /// Remove what Hew built for a package or workspace.
    ///
    /// Removes the build outputs in `target/` and the caches in `.hew/`. Files
    /// that Cargo or you put beside them stay, and so do the installed
    /// packages unless `--deps` is given.
    Clean(crate::clean::CleanArgs),
    /// Check that this machine can build, run and debug Hew programs.
    ///
    /// Looks for the standard library, the linker, the runtime library, the
    /// optional WebAssembly tools and debugger, `HEW_HOME`, the registry and
    /// the state of the enclosing package. Exits 5 when building cannot work.
    Doctor(crate::doctor::DoctorArgs),
    /// Compiler-internal tools.
    #[command(hide = true)]
    Tool(ToolCommand),
    /// Print shell completion script.
    Completions(CompletionsArgs),
    /// Print version info.
    Version(VersionArgs),
    /// Print resolved package-manager environment (`HEW_HOME`,
    /// `HEW_REGISTRY`, `HEW_CC`), naming which are set and which fall back
    /// to their default.
    Env(EnvArgs),
    /// Inspect running actors, messages and crashes in the terminal.
    Observe(ObserveArgs),
    /// Serve the Language Server Protocol over stdin/stdout.
    Lsp(LspArgs),
    /// Print every command and flag for a coding agent, in one call.
    ///
    /// Without a subcommand, prints a Markdown guide: the work loop, the
    /// output conventions and every command with its flags. `hew agent
    /// schema` prints the same tree as JSON.
    Agent(AgentCommand),
    #[command(flatten)]
    Dependency(hew_pkg::cli::DependencyCommand),
    /// Install, publish and manage packages and registries.
    Pkg(PkgArgs),
}

#[derive(Debug, Args)]
pub struct PkgArgs {
    #[command(subcommand)]
    pub command: hew_pkg::cli::PkgCommand,
}

#[allow(
    clippy::struct_excessive_bools,
    reason = "clap maps independent compile switches directly to booleans; collapsing them would obscure the CLI contract"
)]
#[derive(Debug, Args)]
#[command(group(clap::ArgGroup::new("inspection").args([
    "dump_ast", "dump_hir", "dump_defs", "dump_sir", "dump_mir"
])))]
pub struct CompileArgs {
    /// Input .hew file.
    pub input: PathBuf,
    /// Directory to write `<name>.ll`, `<name>.o`, `<name>.wasm.o`, and
    /// `<name>.wasm` artefacts into. Default: `.tmp/compile-out`.
    #[arg(long = "emit-dir", value_name = "DIR")]
    pub emit_dir: Option<PathBuf>,
    /// Retain the textual LLVM IR used for object emission beside emitted artifacts.
    #[arg(long = "emit-llvm")]
    pub emit_llvm: bool,
    /// Dump the import-expanded AST before type checking, then exit.
    #[arg(long = "dump-ast")]
    pub dump_ast: bool,
    /// Dump verified typed HIR with declaration and source-site identities, then exit.
    #[arg(long = "dump-hir")]
    pub dump_hir: bool,
    /// Emit a textual MIR dump and exit (no LLVM emission).
    /// Accepts `physical` for the verified storage, layout and cleanup CFG.
    #[arg(long = "dump-mir", value_name = "STAGE", value_parser = ["physical"])]
    pub dump_mir: Option<String>,
    /// Emit the verified Semantic IR subset and exit. The subset is what the
    /// entry reaches: lowering is demand-driven, so a compilation unit with no
    /// entry emits no bodies at all, and a declaration the entry never calls is
    /// reported as unreached rather than lowered. Every body the entry demands
    /// but SIR cannot lower is reported explicitly with its reason. No MIR or
    /// LLVM artifacts are emitted.
    #[arg(long = "dump-sir")]
    pub dump_sir: bool,
    /// Emit the compilation's declaration table (every module and
    /// declaration row with its id, kind, owner and path), stopping after type checking.
    #[arg(long = "dump-defs")]
    pub dump_defs: bool,
    /// Compilation target. Omit for native; pass `wasm32-unknown-unknown` for WASM.
    #[arg(long, value_name = "TRIPLE")]
    pub target: Option<String>,
    /// Optimization level: `2` (default) or `0`, which compiles fastest.
    /// `0,2` checks the program once and writes the artefacts of each level
    /// into the `O0` and `O2` directories below the emit directory.
    #[arg(long = "opt-level", value_parser = ["0", "2"], value_delimiter = ',', default_value = "2", value_name = "LEVEL")]
    pub opt_level: Vec<String>,
    /// How to link the Hew runtime, as for `hew build`: `static` (default)
    /// or `dynamic`, which links many times faster.
    #[arg(long, value_enum, default_value_t = crate::link::RuntimeLink::Static, value_name = "MODE")]
    pub link: crate::link::RuntimeLink,
    /// Take objects compiled before from this directory, and keep new ones
    /// there. The program is still checked and linked. Its executable carries
    /// no build information.
    #[arg(
        long = "object-cache",
        value_name = "DIR",
        conflicts_with = "emit_llvm"
    )]
    pub object_cache: Option<PathBuf>,
    /// Refuse a program that reaches host operations the deterministic driver
    /// cannot schedule, as `hew run --deterministic` does.
    #[arg(long)]
    pub deterministic: bool,
    /// Diagnostic output format: `text` (default) or `json`.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

impl CompileArgs {
    pub fn to_compile_options(&self) -> crate::compile::CompileOptions {
        crate::compile::CompileOptions {
            host_admission: process_entry_admission(self.deterministic),
            ..Default::default()
        }
    }
}

/// What a program that starts at `main` may reach.
fn process_entry_admission(deterministic: bool) -> hew_compile::HostAdmission {
    if deterministic {
        hew_compile::HostAdmission::ProcessEntry
    } else {
        hew_compile::HostAdmission::Off
    }
}

/// `hew env`.
#[derive(Debug, Args, Clone, Copy, Default)]
pub struct EnvArgs {
    /// Print only the linker arguments that a C program needs beside an
    /// object from `hew build --emit-obj`: the runtime library and the system
    /// libraries it uses. Paste the output after `cc main.c lib.o`. In a Make
    /// recipe use `cc main.c lib.o $(shell hew env --link-args)`.
    #[arg(long)]
    pub link_args: bool,
}

/// `hew version` / `hew --version`.
#[derive(Debug, Args, Clone, Copy, Default)]
pub struct VersionArgs {
    /// Also print the build identity (ELF build-id, Mach-O UUID or PDB
    /// GUID) that matches this binary to its shipped debug symbols.
    #[arg(long)]
    pub verbose: bool,
}

// ---------------------------------------------------------------------------
// Output format
// ---------------------------------------------------------------------------

pub use hew_pkg::format::OutputFormat;

// ---------------------------------------------------------------------------
// Lint level flags
// ---------------------------------------------------------------------------

/// One `--allow` / `--warn` / `--deny` value: a specific lint name or the
/// `all` wildcard. Parsed and validated by [`parse_lint_selector`] so an
/// unknown lint fails closed at the CLI boundary rather than being ignored.
#[derive(Debug, Clone)]
pub enum LintSelector {
    /// Every known lint (`all`).
    All,
    /// A single named lint.
    One(hew_types::LintId),
}

impl LintSelector {
    fn is_all(&self) -> bool {
        matches!(self, LintSelector::All)
    }
}

/// Parse a `--allow`/`--warn`/`--deny` value into a [`LintSelector`].
///
/// Accepts any known [`hew_types::LintId`] name or `all`; an unknown name is a
/// hard CLI error listing the known lints (fail closed — a misspelled lint must
/// never be silently dropped).
fn parse_lint_selector(value: &str) -> Result<LintSelector, String> {
    if value == "all" {
        return Ok(LintSelector::All);
    }
    hew_types::LintId::from_name(value)
        .map(LintSelector::One)
        .ok_or_else(|| {
            let known = hew_types::LintId::ALL
                .iter()
                .map(|id| id.as_str())
                .collect::<Vec<_>>()
                .join(", ");
            format!("unknown lint `{value}` (known lints: {known}, all)")
        })
}

/// Resolve the CLI lint-level flags into a [`hew_types::LintLevels`].
///
/// Starts from every lint's default level, then applies the flags. clap
/// collects the three flags into independent lists, so their interleaved argv
/// order is not recoverable through the derive API; conflicts are therefore
/// resolved deterministically by *specificity then severity* rather than by
/// position: a specific lint name always overrides an `all` wildcard, and
/// within the same specificity a stronger level wins (`deny` > `warn` >
/// `allow`). Thus `--deny all --allow needless_range_loop` denies everything
/// except that one lint, and `--allow all --deny needless_range_loop` does the
/// reverse.
fn resolve_lint_levels(
    allow: &[LintSelector],
    warn: &[LintSelector],
    deny: &[LintSelector],
) -> hew_types::LintLevels {
    use hew_types::{LintId, LintLevel, LintLevels};
    let mut levels = LintLevels::from_defaults();
    // Ascending severity so deny overwrites warn overwrites allow when two
    // flags name the same target.
    let by_severity = [
        (LintLevel::Allow, allow),
        (LintLevel::Warn, warn),
        (LintLevel::Deny, deny),
    ];
    // Pass 1: `all` wildcards (broad); pass 2: specific names (narrow) win.
    for want_all in [true, false] {
        for (level, selectors) in &by_severity {
            for selector in selectors.iter().filter(|s| s.is_all() == want_all) {
                match selector {
                    LintSelector::All => {
                        for id in LintId::ALL.iter().copied() {
                            levels.set(id, *level);
                        }
                    }
                    LintSelector::One(id) => levels.set(*id, *level),
                }
            }
        }
    }
    levels
}

// ---------------------------------------------------------------------------
// Shared build options
// ---------------------------------------------------------------------------

/// A `--source-overlay VIRTUAL=FILE`, read when the command compiles.
#[derive(Debug, Clone)]
pub struct SourceOverlay {
    path: PathBuf,
    pub(crate) input: PathBuf,
}

fn parse_source_overlay(value: &str) -> Result<SourceOverlay, String> {
    let (path, input) = value.split_once('=').ok_or("expected VIRTUAL=FILE")?;
    if path.is_empty() || input.is_empty() {
        return Err("source overlay requires both VIRTUAL and FILE".into());
    }
    Ok(SourceOverlay {
        path: path.into(),
        input: input.into(),
    })
}

impl SourceOverlay {
    /// The compiler-visible path and the source it holds.
    fn load(&self) -> Result<(PathBuf, String), String> {
        let path = std::path::absolute(&self.path).map_err(|error| error.to_string())?;
        let source = std::fs::read_to_string(&self.input).map_err(|error| {
            format!(
                "cannot read source overlay {}: {error}",
                self.input.display()
            )
        })?;
        Ok((path, source))
    }
}

/// Native carriers selected for a process image.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum NodeSupport {
    #[default]
    Auto,
    Explicit(u8),
}

impl std::str::FromStr for NodeSupport {
    type Err = String;

    fn from_str(value: &str) -> Result<Self, String> {
        if value == "auto" {
            return Ok(Self::Auto);
        }
        hew_cabi::node::transports(value)
            .map(Self::Explicit)
            .ok_or_else(|| {
                "expected auto, none, all or a comma-separated subset of unix,tcp,quic".to_owned()
            })
    }
}

impl NodeSupport {
    pub fn validate(self, target: &crate::target::TargetSpec) -> Result<(), String> {
        if target.is_wasm() && !matches!(self, Self::Auto | Self::Explicit(0)) {
            return Err("wasm targets support only --transports=auto or none".into());
        }
        Ok(())
    }

    pub fn mask(self) -> Option<u8> {
        match self {
            Self::Auto => None,
            Self::Explicit(mask) => Some(mask),
        }
    }
}

/// How a native program links the Hew runtime.
#[derive(Debug, Args, Clone, Default)]
pub struct LinkArgs {
    /// Infer node transports (auto), disable them (none), or enable all
    /// or a comma-separated subset of unix,tcp,quic.
    #[arg(long = "transports", default_value = "auto", value_name = "SET")]
    pub node_support: NodeSupport,
    /// How to link the Hew runtime and standard library: `static` (default)
    /// copies them into the program, which then runs without Hew installed and
    /// is unaffected by upgrading or removing Hew. `dynamic` loads this
    /// release's shared runtime (`libhew.so.<version>` on Linux and FreeBSD,
    /// `libhew.<version>.dylib` on macOS) at run time: smaller programs that
    /// share one runtime, which must be installed wherever they run. System
    /// libraries are linked dynamically either way. For `wasm32-wasi`,
    /// `dynamic` builds a side module of a few kilobytes that imports the
    /// runtime from this release's `hew_runtime.wasm`, for hosts that load
    /// the two together.
    #[arg(long, value_enum, default_value_t = crate::link::RuntimeLink::Static, value_name = "MODE")]
    pub link: crate::link::RuntimeLink,
    /// With `--link=dynamic`: a directory the program searches for the shared
    /// runtime when it starts. Repeatable; replaces the default search path
    /// (the program's directory, `../lib` relative to it, then the
    /// directory of the runtime it was linked against, which a build that
    /// trims paths, such as `--release`, leaves out).
    #[arg(long, value_name = "DIR")]
    pub rpath: Vec<String>,
}

impl LinkArgs {
    pub fn options(&self) -> crate::link::LinkOptions {
        crate::link::LinkOptions {
            runtime: self.link,
            temporary: false,
            rpath: (!self.rpath.is_empty()).then(|| self.rpath.clone()),
            relocatable: false,
        }
    }
}

#[derive(Debug, Args, Clone, Default)]
pub struct CommonBuildArgs {
    /// Treat warnings as errors.
    #[arg(long = "Werror")]
    pub werror: bool,
    /// Print at most N errors and N warnings; 0 prints them all.
    #[arg(long, value_name = "N", default_value_t = crate::diagnostic::DEFAULT_ERROR_LIMIT)]
    pub error_limit: usize,
    /// Override package search directory (default: .hew/packages/). With it,
    /// missing dependencies are not installed.
    #[arg(long, value_name = "DIR")]
    pub pkg_path: Option<PathBuf>,
    #[command(flatten)]
    pub dependencies: DependencyPolicy,
    /// Supply generated source at a virtual path without changing project files.
    #[arg(long, value_name = "VIRTUAL=FILE", value_parser = parse_source_overlay)]
    pub source_overlay: Vec<SourceOverlay>,
    /// Downgrade a lint to `allow` (suppress it). Repeatable; accepts a lint
    /// name (e.g. `needless_range_loop`) or `all`.
    #[arg(long = "allow", short = 'A', value_name = "LINT", value_parser = parse_lint_selector)]
    pub allow: Vec<LintSelector>,
    /// Set a lint to `warn`. Repeatable; accepts a lint name or `all`.
    #[arg(long = "warn", short = 'W', value_name = "LINT", value_parser = parse_lint_selector)]
    pub warn: Vec<LintSelector>,
    /// Promote a lint to `deny` (a hard error). Repeatable; accepts a lint
    /// name or `all`.
    #[arg(long = "deny", short = 'D', value_name = "LINT", value_parser = parse_lint_selector)]
    pub deny: Vec<LintSelector>,
}

impl CommonBuildArgs {
    /// How a build with these flags obtains missing dependencies: `None`
    /// when `--pkg-path` names where the packages are.
    pub fn dependency_policy(&self) -> Option<DependencyPolicy> {
        self.pkg_path.is_none().then_some(self.dependencies)
    }

    /// Build a base [`crate::compile::CompileOptions`] from the common flags.
    ///
    /// Per-command fields such as `target` are left at their defaults; callers
    /// override with struct-update syntax:
    ///
    /// ```ignore
    /// crate::compile::CompileOptions { target: self.target.clone(), ..self.common.base_compile_options() }
    /// ```
    /// The sources that `--source-overlay` puts in place of files.
    pub(crate) fn overlaid_documents(&self) -> Result<hew_compile::SourceSet, String> {
        let mut documents = hew_compile::SourceSet::new();
        for overlay in &self.source_overlay {
            let (path, source) = overlay.load()?;
            documents.insert(path, source);
        }
        Ok(documents)
    }

    pub fn base_compile_options(&self) -> crate::compile::CompileOptions {
        crate::compile::CompileOptions {
            documents: self
                .overlaid_documents()
                .unwrap_or_else(|error| failure::exit(Kind::Usage, error)),
            ..self.options_before_overlays()
        }
    }

    /// [`Self::base_compile_options`] for a command that reads the overlaid
    /// sources before each compile.
    pub(crate) fn options_before_overlays(&self) -> crate::compile::CompileOptions {
        crate::diagnostic::set_error_limit(self.error_limit);
        crate::compile::CompileOptions {
            werror: self.werror,
            pkg_path: self.pkg_path.clone(),
            lint_levels: resolve_lint_levels(&self.allow, &self.warn, &self.deny),
            ..Default::default()
        }
    }
}

// ---------------------------------------------------------------------------
// Run
// ---------------------------------------------------------------------------

#[allow(
    clippy::struct_excessive_bools,
    reason = "clap maps independent run switches directly to booleans"
)]
#[derive(Debug, Args)]
pub struct RunArgs {
    /// Input .hew file, or a package directory. Omit it to run the package
    /// enclosing the current directory.
    pub input: Option<PathBuf>,
    /// Run again whenever a Hew source under the input changes, stopping the
    /// previous run first.
    #[arg(long)]
    pub watch: bool,
    /// Build with debug info and without stripping or, by default, optimization.
    #[arg(long, short = 'g')]
    pub debug: bool,
    /// Optimization level: `2` (default) or `0`, which compiles fastest. `-g`
    /// selects `0`.
    #[arg(
        long = "opt-level",
        value_parser = ["0", "2"],
        default_value = "2",
        default_value_if("debug", "true", "0"),
        value_name = "LEVEL"
    )]
    pub opt_level: String,
    /// Enable the built-in runtime profiler.
    /// On Unix sets `HEW_PPROF=auto` (per-user unix socket, auto-discovered by `hew observe`).
    /// On other platforms sets `HEW_PPROF=:6060` (TCP listener on port 6060).
    /// Has no effect if `HEW_PPROF` is already set in the environment.
    /// Override the address by setting `HEW_PPROF` directly instead of using this flag.
    #[arg(long)]
    pub profile: bool,
    /// Pass an extra library or linker argument to the native link step.
    /// Values may begin with a dash (e.g. `-lMagickWand-7.Q16`).
    #[arg(long = "link-lib", value_name = "PATH", allow_hyphen_values = true)]
    pub link_libs: Vec<String>,
    #[command(flatten)]
    pub linking: LinkArgs,
    /// Write a Makefile-format dependency file naming every Hew module,
    /// manifest and native source the program read; the file is its own target.
    #[arg(long = "emit-deps", value_name = "FILE")]
    pub emit_deps: Option<PathBuf>,
    /// Target triple.
    #[arg(long, value_name = "TRIPLE")]
    pub target: Option<String>,
    /// Execution timeout (`500ms`, `30s`, `1m`; bare integers mean seconds).
    #[arg(long, value_name = "DURATION")]
    pub timeout: Option<String>,
    /// Run on the single-thread driver with a virtual clock. Without the flag,
    /// a `HEW_DETERMINISTIC` environment variable selects the same driver and
    /// passes its configuration through unchanged.
    #[arg(long)]
    pub deterministic: bool,
    /// Choose how the deterministic driver picks ready work.
    #[arg(long, value_enum, requires = "deterministic")]
    pub schedule: Option<TestSchedule>,
    /// Seed for a random deterministic schedule (hex `0x..` or decimal).
    #[arg(long, value_name = "N", value_parser = parse_seed, requires = "deterministic")]
    pub seed: Option<u64>,
    /// Run this member of the enclosing workspace, by package name.
    #[arg(long, short = 'p', value_name = "NAME", conflicts_with = "input")]
    pub package: Option<String>,
    #[command(flatten)]
    pub common: CommonBuildArgs,
    /// Surface diagnostic-only stack-allocation hints from the type checker.
    ///
    /// When set, the checker's escape-analysis pass prints
    /// `info[HEW-PERF-001]` lines on stderr for each binding whose right-hand
    /// side resolves to a heap allocation class (`Vec`, `String`, `HashMap`,
    /// `HashSet`, `Rc`, closure environment). Hint accuracy is approximate in
    /// early phases; never affects exit code or program output.
    #[arg(long = "show-stack-hints")]
    pub show_stack_hints: bool,
    /// Diagnostic output format: `text` (default) or `json`.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
    /// Arguments to pass to the compiled program (after --).
    #[arg(last = true)]
    pub program_args: Vec<String>,
}

impl RunArgs {
    pub fn to_compile_options(&self) -> crate::compile::CompileOptions {
        crate::compile::CompileOptions {
            target: self.target.clone(),
            host_admission: process_entry_admission(self.deterministic_env().is_some()),
            link: self.linking.options(),
            node_support: self.linking.node_support,
            opt_level: hew_codegen_rs::OptLevel::from_cli_str(&self.opt_level),
            ..self.common.base_compile_options()
        }
    }

    /// Runtime driver configuration for this run: the `--deterministic`
    /// options when the flag is given, otherwise an inherited
    /// `HEW_DETERMINISTIC` value (empty selects the driver's defaults).
    pub fn deterministic_env(&self) -> Option<String> {
        if !self.deterministic {
            return std::env::var("HEW_DETERMINISTIC").ok();
        }
        let schedule = match self.schedule.unwrap_or(TestSchedule::Fifo) {
            TestSchedule::Fifo => "fifo",
            TestSchedule::Random => "random",
        };
        Some(format!(
            "schedule={schedule},seed={:#x}",
            self.seed.unwrap_or(0)
        ))
    }
}

// ---------------------------------------------------------------------------
// Debug
// ---------------------------------------------------------------------------

/// `hew debug FILE` builds and runs a program under the debugger; the
/// subcommands work on a process or binary that already exists.
#[derive(Debug, Args)]
#[command(args_conflicts_with_subcommands = true, subcommand_negates_reqs = true)]
pub struct DebugArgs {
    #[command(subcommand)]
    pub action: Option<DebugSubcommand>,
    /// Input .hew file to build and run under the debugger.
    #[arg(required = true)]
    pub input: Option<PathBuf>,
    /// Accepted for compatibility (debug info is always enabled).
    #[arg(long, short = 'g', hide = true)]
    pub debug: bool,
    /// Pass an extra library or linker argument to the native link step.
    /// Values may begin with a dash (e.g. `-lMagickWand-7.Q16`).
    #[arg(long = "link-lib", value_name = "PATH", allow_hyphen_values = true)]
    pub link_libs: Vec<String>,
    /// Target triple.
    #[arg(long, value_name = "TRIPLE")]
    pub target: Option<String>,
    /// Build a persistent executable and print an editor launch configuration as JSON.
    #[arg(long)]
    pub print_config: bool,
    #[command(flatten)]
    pub common: CommonBuildArgs,
    /// Arguments to pass to the debugger/program (after --).
    #[arg(last = true)]
    pub program_args: Vec<String>,
}

#[derive(Debug, Subcommand)]
pub enum DebugSubcommand {
    /// Attach a native debugger to a running process.
    Attach(DebugAttachArgs),
    /// Name the function and source line of addresses in a built binary.
    Symbolize(crate::symbolize::SymbolizeArgs),
}

#[derive(Debug, Args)]
pub struct DebugAttachArgs {
    /// Process ID to attach to.
    #[arg(value_parser = clap::value_parser!(u32).range(1..))]
    pub pid: u32,
}

impl DebugArgs {
    pub fn to_compile_options(&self) -> crate::compile::CompileOptions {
        crate::compile::CompileOptions {
            target: self.target.clone(),
            ..self.common.base_compile_options()
        }
    }
}

// ---------------------------------------------------------------------------
// Check
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, Args)]
#[allow(
    clippy::struct_excessive_bools,
    reason = "clap maps these independent command-line switches directly"
)]
pub struct CheckArgs {
    /// Set by `hew fix`: apply machine-checked fixes before reporting.
    #[arg(skip)]
    pub fix: bool,
    /// Set by `hew fix --dry-run`.
    #[arg(skip)]
    pub dry_run: bool,
    /// Check again whenever a Hew source under the input changes.
    #[arg(long)]
    pub watch: bool,
    /// Input .hew file, or a package directory. Omit it to check the package
    /// enclosing the current directory.
    pub input: Option<PathBuf>,
    /// Set by `hew query cow`: report ownership at sends and codec calls.
    #[arg(skip)]
    pub explain_cow: bool,
    /// Skip type checking for a syntax and import check.
    #[arg(long)]
    pub no_typecheck: bool,
    /// Show verified per-line waits, copies and closes chosen by the compiler.
    #[arg(long = "show-costs")]
    pub show_costs: bool,
    /// Target triple.
    #[arg(long, value_name = "TRIPLE")]
    pub target: Option<String>,
    #[command(flatten)]
    pub members: MemberArgs,
    #[command(flatten)]
    pub common: CommonBuildArgs,
    /// Surface diagnostic-only stack-allocation hints from the type checker.
    ///
    /// When set, the checker's escape-analysis pass prints
    /// `info[HEW-PERF-001]` lines on stderr for each binding whose right-hand
    /// side resolves to a heap allocation class. Never affects exit code.
    #[arg(long = "show-stack-hints")]
    pub show_stack_hints: bool,
    /// Diagnostic output format: `text` (default) or `json`.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

#[derive(Debug, Clone, Args)]
pub struct FixArgs {
    /// Input .hew file, or a package directory. Omit it to fix the package
    /// enclosing the current directory.
    pub input: Option<PathBuf>,
    /// Show the files that would change without writing them.
    #[arg(long)]
    pub dry_run: bool,
    /// Target triple.
    #[arg(long, value_name = "TRIPLE")]
    pub target: Option<String>,
    #[command(flatten)]
    pub members: MemberArgs,
    #[command(flatten)]
    pub common: CommonBuildArgs,
    /// Diagnostic output format: `text` (default) or `json`.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

impl FixArgs {
    /// The `hew check` run that applies the fixes and reports what remains.
    pub fn to_check_args(&self) -> CheckArgs {
        CheckArgs {
            fix: true,
            dry_run: self.dry_run,
            watch: false,
            input: self.input.clone(),
            explain_cow: false,
            no_typecheck: false,
            show_costs: false,
            target: self.target.clone(),
            members: self.members.clone(),
            common: self.common.clone(),
            show_stack_hints: false,
            format: self.format,
        }
    }
}

impl CheckArgs {
    pub fn to_compile_options(&self) -> crate::compile::CompileOptions {
        crate::compile::CompileOptions {
            no_typecheck: self.no_typecheck,
            target: self.target.clone(),
            ..self.common.base_compile_options()
        }
    }
}

// ---------------------------------------------------------------------------
// Build
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, Args)]
#[allow(
    clippy::struct_excessive_bools,
    reason = "clap maps these independent command-line switches directly"
)]
pub struct BuildArgs {
    /// Input .hew file, or a package directory. Omit it to build the package
    /// enclosing the current directory.
    pub input: Option<PathBuf>,
    /// Build again whenever a Hew source under the input changes.
    #[arg(long)]
    pub watch: bool,
    /// Output file for the linked binary or (with `--emit-obj`) the object.
    /// Hew creates missing parent directories. The default is
    /// `<package-root>/target/<debug|release>/<package-name>`
    /// for a package, `./<stem>` for an explicit file (no extension on Unix
    /// targets, `.exe` on Windows targets; `.o`/`.obj` with `--emit-obj`).
    #[arg(long, short = 'o', value_name = "PATH")]
    pub output: Option<PathBuf>,
    /// Target triple. Omit for host native; e.g. `arm64-apple-darwin`,
    /// `x86_64-unknown-linux-gnu`, `x86_64-pc-windows-gnu`,
    /// `wasm32-unknown-unknown`.
    #[arg(long, value_name = "TRIPLE")]
    pub target: Option<String>,
    /// Emit a relocatable object file instead of a linked binary, named the
    /// same way the linked binary would be (or `-o` verbatim). Required for
    /// foreign-OS targets that cannot be linked on this host.
    #[arg(long = "emit-obj")]
    pub emit_obj: bool,
    /// Experimental C export: select SOURCE and emit SYMBOL. May be repeated.
    /// Writes a matching .h beside the object; requires a library without main.
    #[arg(
        long = "export-c",
        value_name = "SOURCE=SYMBOL",
        requires = "emit_obj",
        conflicts_with = "debug"
    )]
    pub export_c: Vec<String>,
    /// Experimental wake-driven C export with a typed owned call handle.
    #[arg(
        long = "export-c-async",
        value_name = "SOURCE=SYMBOL",
        requires = "emit_obj",
        conflicts_with = "debug"
    )]
    pub export_c_async: Vec<String>,
    /// Retain the textual LLVM IR used for object emission beside the output.
    #[arg(long = "emit-llvm")]
    pub emit_llvm: bool,
    /// Build for distribution: optimized even with `-g`, with checkout paths
    /// trimmed, under `target/release`. Explicit `--opt-level` takes precedence.
    #[arg(long, short = 'r')]
    pub release: bool,
    /// Remove checkout prefixes from diagnostics and compiled source paths.
    /// Enabled by default with --release, unless -g is also given.
    #[arg(long, conflicts_with = "no_trim_paths")]
    pub trim_paths: bool,
    /// Retain original source paths, including in release builds.
    #[arg(long, conflicts_with = "trim_paths")]
    pub no_trim_paths: bool,
    /// Rewrite source paths under FROM to start with TO instead, in debug
    /// info and diagnostics. Repeatable; the longest matching FROM wins.
    #[arg(long = "remap-path-prefix", value_name = "FROM=TO", value_parser = parse_path_remap)]
    pub remap_path_prefix: Vec<PathRemap>,
    /// Keep symbols and source locations for debugging, without optimization.
    /// For an optimized profiling build, combine `-g` with `--opt-level 2`.
    ///
    /// Linux and FreeBSD: DWARF in the ELF binary, found by its build-id.
    /// macOS: DWARF gathered into `<out>.dSYM` beside the binary. Windows
    /// (`windows-msvc`): `CodeView` in `<out>.pdb` beside the `.exe`, read
    /// by cdb and `WinDbg`. Debugging on `windows-gnu` is not verified and
    /// is unsupported. Source paths in the debug info are absolute unless
    /// `--trim-paths` or `--remap-path-prefix` rewrites them.
    ///
    /// Rendering an enum local needs lldb 18 or newer, which is where lldb
    /// learned to read `DW_TAG_variant_part`; an older lldb prints the enum as
    /// an empty struct. gdb reads it at every version this project tests.
    #[arg(long, short = 'g')]
    pub debug: bool,
    /// Move an ELF binary's debug info into `<out>.debug`, linked back by
    /// `.gnu_debuglink` and the build-id, leaving a binary without DWARF.
    #[arg(long = "split-debug", requires = "debug")]
    pub split_debug: bool,
    /// Optimization level: `2` (default) or `0`, which compiles fastest. `-g`
    /// selects `0`; with `2` as well, a debugger sees inlined frames and
    /// optimized-out locals.
    #[arg(
        long = "opt-level",
        value_parser = ["0", "2"],
        default_value = "2",
        default_value_ifs([("release", "true", "2"), ("debug", "true", "0")]),
        value_name = "LEVEL"
    )]
    pub opt_level: String,
    /// Pass an extra library or linker argument to the native link step.
    /// Values may begin with a dash (e.g. `-lMagickWand-7.Q16`).
    #[arg(long = "link-lib", value_name = "PATH", allow_hyphen_values = true)]
    pub link_libs: Vec<String>,
    #[command(flatten)]
    pub linking: LinkArgs,
    /// Write a Makefile-format dependency file naming every Hew module,
    /// manifest and native source the build read, with the output as target.
    #[arg(long = "emit-deps", value_name = "FILE", conflicts_with_all = ["export_c", "export_c_async"])]
    pub emit_deps: Option<PathBuf>,
    #[command(flatten)]
    pub members: MemberArgs,
    #[command(flatten)]
    pub common: CommonBuildArgs,
    /// Diagnostic output format: `text` (default) or `json`.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

impl BuildArgs {
    /// The `hew check` run that stands in for building a library member,
    /// which has no program to link.
    pub fn to_check_args(&self) -> CheckArgs {
        CheckArgs {
            fix: false,
            dry_run: false,
            watch: false,
            input: self.input.clone(),
            explain_cow: false,
            no_typecheck: false,
            show_costs: false,
            target: self.target.clone(),
            members: MemberArgs::default(),
            common: self.common.clone(),
            show_stack_hints: false,
            format: self.format,
        }
    }

    pub fn to_compile_options(&self) -> crate::compile::CompileOptions {
        crate::compile::CompileOptions {
            target: self.target.clone(),
            link: crate::link::LinkOptions {
                relocatable: self.trims_paths(),
                ..self.linking.options()
            },
            node_support: self.linking.node_support,
            ..self.common.base_compile_options()
        }
    }

    /// Release builds trim checkout prefixes by default; a debug build keeps
    /// absolute paths so a debugger finds the sources from any directory.
    pub fn trims_paths(&self) -> bool {
        self.trim_paths || (self.release && !self.debug && !self.no_trim_paths)
    }

    /// The source-path presentation this build compiles and reports with:
    /// the trimmed prefixes, then each `--remap-path-prefix` on top.
    ///
    /// The image's file table always records trimmed paths, so a debug and
    /// a release build lay out the same read-only data.
    pub fn source_path_policy(&self) -> hew_compile::SourcePathPolicy {
        let policy = |trim| {
            let mut policy = crate::source_paths::build_policy(self.input.as_deref(), trim);
            for remap in &self.remap_path_prefix {
                policy.insert(&remap.from, &remap.to);
            }
            policy
        };
        if self.trims_paths() {
            policy(true)
        } else {
            policy(false).with_table(policy(true))
        }
    }
}

/// One `--remap-path-prefix FROM=TO` rule.
#[derive(Debug, Clone)]
pub struct PathRemap {
    from: PathBuf,
    to: PathBuf,
}

fn parse_path_remap(value: &str) -> Result<PathRemap, String> {
    let (from, to) = value.split_once('=').ok_or("expected FROM=TO")?;
    if from.is_empty() {
        return Err("--remap-path-prefix requires a FROM path".into());
    }
    Ok(PathRemap {
        from: PathBuf::from(from),
        to: PathBuf::from(to),
    })
}

// ---------------------------------------------------------------------------
// Doc
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum DocFormat {
    Html,
    Markdown,
}

#[derive(Debug, Args)]
pub struct ExplainArgs {
    /// An error code, lint, keyword or standard library name, such as
    /// `E_OWN_USE_AFTER_MOVE`, `dead_code`, `select`, `Vec.push` or
    /// `std.encoding.json`. Omit it to list the topics.
    pub topic: Option<String>,
    /// List the topics that mention every word of TEXT.
    #[arg(long, value_name = "TEXT", conflicts_with = "topic")]
    pub search: Option<String>,
    /// `json` prints the page, or the list, as one JSON document.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

#[derive(Debug, Args)]
pub struct DocArgs {
    /// Files or directory trees. Omit to document the enclosing package.
    /// A tree's test files (`*_test.hew`) are left out.
    pub input: Vec<PathBuf>,
    /// Output directory.
    #[arg(long, short = 'o', default_value = "./doc", value_name = "DIR")]
    pub output_dir: PathBuf,
    /// Output format.
    #[arg(long, value_enum, default_value = "html")]
    pub format: DocFormat,
    /// TOML presentation and collection settings for a published site.
    #[arg(long, value_name = "FILE")]
    pub site_config: Option<PathBuf>,
    /// Version shown in generated pages (defaults to the generator version).
    #[arg(long, value_name = "VERSION")]
    pub site_version: Option<String>,
    /// Open docs in browser after generation.
    #[arg(long)]
    pub open: bool,
}

// ---------------------------------------------------------------------------
// Eval
// ---------------------------------------------------------------------------

#[derive(Debug, Args)]
#[command(after_help = EVAL_AFTER_HELP)]
pub struct EvalArgs {
    /// Run a script (`-` reads it from standard input).
    #[arg(short = 'f', long, value_name = "FILE")]
    pub file: Option<PathBuf>,
    /// Compile once and run for each line of standard input, bound as `line`.
    #[arg(long)]
    pub lines: bool,
    /// Print the whole line-processing program on stderr first.
    #[arg(long, requires = "lines")]
    pub show_wrapper: bool,
    /// Stop a run after this long (`500ms`, `30s`, `1m`; bare integers mean
    /// seconds). At the prompt it applies to each line.
    #[arg(long, value_name = "DURATION")]
    pub timeout: Option<String>,
    /// Compilation target triple (e.g. `wasm32-wasi`).
    #[arg(long, value_name = "TRIPLE")]
    pub target: Option<String>,
    /// `json` prints a JSON run contract on stdout instead of raw program output.
    ///
    /// The JSON object always contains:
    ///   `status`   — `"ok"`, `"compile_error"`, or `"runtime_failure"`
    ///   `stdout`   — captured program output (empty string when none)
    ///   `stderr`   — captured runtime stderr (empty string unless runtime failed)
    ///   `exit_code`— integer exit code (0 for compile errors)
    ///
    /// On `"compile_error"` the object also contains:
    ///   `diagnostics` — rendered compiler diagnostic text
    ///
    /// Needs an expression or a file; the prompt prints text.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
    /// Open the prompt without its greeting.
    #[arg(long, short = 'q')]
    pub quiet: bool,
    /// An expression, statements, or a script file (`.hew`, or `-` for
    /// standard input).
    #[arg(value_name = "EXPR|FILE")]
    pub expr: Vec<String>,
}

// ---------------------------------------------------------------------------
// Test
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum TestFormat {
    Text,
    Json,
    Junit,
}

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum BenchFormat {
    Text,
    Json,
}

#[derive(Debug, Args)]
pub struct BenchArgs {
    #[command(flatten)]
    pub dependencies: DependencyPolicy,
    /// Files, directories or `path::function` selectors.
    pub paths: Vec<PathBuf>,
    /// Save the measured baseline under this name.
    #[arg(long)]
    pub save: Option<String>,
    /// Compare measurements against this saved baseline.
    #[arg(long)]
    pub compare: Option<String>,
    /// Output format.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value = "text")]
    pub format: BenchFormat,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum TestEngine {
    Native,
    Vm,
}

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum TestColour {
    Always,
    Never,
}

#[derive(Debug, Args)]
#[allow(
    clippy::struct_excessive_bools,
    reason = "clap maps these independent command-line switches directly"
)]
pub struct TestArgs {
    #[command(flatten)]
    pub dependencies: DependencyPolicy,
    #[command(flatten)]
    pub members: MemberArgs,
    /// Number of generated cases for each property test.
    #[arg(long, default_value = "100")]
    pub cases: std::num::NonZeroU32,
    /// Write native or VM source coverage to .hew/coverage/lcov.info.
    #[arg(long)]
    pub coverage: bool,
    /// Files or directories to test.
    pub paths: Vec<PathBuf>,
    /// Run executable Hew code fences in source comments or Markdown files.
    #[arg(long)]
    pub doc: bool,
    /// List discovered test identities without compiling or running them.
    #[arg(long)]
    pub list: bool,
    /// Run only tests matching pattern.
    #[arg(long)]
    pub filter: Option<String>,
    /// Run one stable hash partition (`hash:SHARD/TOTAL`, one-based).
    #[arg(long, value_name = "PARTITION")]
    pub partition: Option<String>,
    /// Output format.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value = "text")]
    pub format: TestFormat,
    /// Execute on the native runtime or the sandbox VM.
    #[arg(long, value_enum, default_value = "native")]
    pub engine: TestEngine,
    /// Optimization level of the native engine: `2` (default) or `0`.
    #[arg(long = "opt-level", value_parser = ["0", "2"], default_value = "2", value_name = "LEVEL")]
    pub opt_level: String,
    /// Per-test timeout (`500ms`, `30s`, `1m`; bare integers mean seconds).
    #[arg(long, default_value = "30", value_name = "DURATION")]
    pub timeout: String,
    /// Control terminal colour (automatic for a terminal by default).
    #[arg(long, value_enum)]
    pub color: Option<TestColour>,
    /// Show captured output from successful tests too.
    #[arg(long, conflicts_with = "no_capture")]
    pub show_output: bool,
    /// Stream child output directly to the terminal; runs one test at a time.
    #[arg(long, conflicts_with = "show_output")]
    pub no_capture: bool,
    /// Save traces from failing runs in this directory.
    #[arg(long, value_name = "DIR")]
    pub trace: Option<PathBuf>,
    /// Rerun the failures recorded by the previous `hew test` invocation.
    #[arg(long, conflicts_with_all = ["paths", "package", "workspace"])]
    pub rerun_failed: bool,
    /// Rerun tests in changed source files until interrupted.
    #[arg(long, conflicts_with = "rerun_failed")]
    pub watch: bool,
    /// Run ignored tests too.
    #[arg(long, conflicts_with = "ignored")]
    pub include_ignored: bool,
    /// Run only ignored tests.
    #[arg(long, conflicts_with = "include_ignored")]
    pub ignored: bool,
    /// Exit 0 when no test files or functions are discovered.
    #[arg(long)]
    pub allow_empty: bool,
    /// Maximum number of tests to compile or execute concurrently.
    ///
    /// Defaults to the host's physical core count, capped to avoid excessive
    /// memory pressure from concurrent compilation tasks.
    #[arg(long, short = 'j', value_name = "N")]
    pub jobs: Option<std::num::NonZeroUsize>,
    /// Schedule of each deterministic test's first run.
    #[arg(long, value_enum, default_value = "fifo")]
    pub schedule: TestSchedule,
    /// Seed of every deterministic test (hex `0x..` or decimal); defaults to a
    /// stable hash of each test's identity.
    #[arg(long, value_name = "N", value_parser = parse_seed)]
    pub seed: Option<u64>,
    /// Also run each deterministic test under N random schedules.
    #[arg(long, value_name = "N", default_value = "0")]
    pub schedules: u32,
    /// Maximum VM instructions or native driver steps per test.
    #[arg(long, value_name = "N", default_value = "10000000")]
    pub step_budget: u64,
}

/// How the deterministic driver orders a test's participants.
#[derive(Debug, Clone, Copy, PartialEq, Eq, clap::ValueEnum)]
pub enum TestSchedule {
    /// In the order they became ready.
    Fifo,
    /// A seeded uniform pick at every step.
    Random,
}

fn parse_seed(value: &str) -> Result<u64, String> {
    let parsed = match value
        .strip_prefix("0x")
        .or_else(|| value.strip_prefix("0X"))
    {
        Some(hex) => u64::from_str_radix(hex, 16),
        None => value.parse(),
    };
    parsed.map_err(|_| format!("`{value}` is not a decimal or 0x-prefixed hex seed"))
}

// ---------------------------------------------------------------------------
// Wire
// ---------------------------------------------------------------------------

#[derive(Debug, Args)]
pub struct WireCommand {
    #[command(subcommand)]
    pub command: WireSubcommand,
}

#[derive(Debug, Subcommand)]
pub enum WireSubcommand {
    /// Check wire schema compatibility.
    Check(WireCheckArgs),
    /// Write a public Hew interface and its wire data types to stdout.
    Emit(WireEmitArgs),
}

#[derive(Debug, Args)]
pub struct WireEmitArgs {
    /// Provider entry file.
    pub input: PathBuf,
    /// Actor name or canonical module-qualified declaration, such as original.Worker.
    #[arg(long)]
    pub actor: String,
    /// Create a new public library directory named for its package instead of printing the module.
    #[arg(long)]
    pub package: Option<PathBuf>,
}

#[derive(Debug, Args)]
pub struct WireCheckArgs {
    /// Input .hew file with current schema.
    pub input: PathBuf,
    /// Baseline schema to check against.
    #[arg(long)]
    pub against: PathBuf,
}

// ---------------------------------------------------------------------------
// Machine
// ---------------------------------------------------------------------------

#[derive(Debug, Args)]
pub struct MachineCommand {
    #[command(subcommand)]
    pub command: MachineSubcommand,
}

#[derive(Debug, Subcommand)]
pub enum MachineSubcommand {
    /// Draw state machines as Mermaid, Graphviz DOT or JSON.
    Diagram(MachineDiagramArgs),
    /// List state machines with their states, events and transitions.
    List(MachineListArgs),
}

/// Output format for `hew machine diagram`.
#[derive(Debug, Clone, PartialEq, ValueEnum)]
pub enum MachineFormat {
    /// Mermaid `stateDiagram-v2` (default).
    Mermaid,
    /// Graphviz DOT.
    Dot,
    /// Stable JSON schema for tooling.
    Json,
}

#[derive(Debug, Args)]
pub struct MachineDiagramArgs {
    /// Input .hew file, or a package directory. Omit it to draw the package
    /// enclosing the current directory.
    pub input: Option<PathBuf>,
    /// Output format.
    #[arg(long, value_enum, default_value = "mermaid")]
    pub format: MachineFormat,
    /// Only render the named machine (useful for multi-machine files).
    #[arg(long = "machine", value_name = "NAME")]
    pub machine_name: Option<String>,
    /// Draw the file as written, without checking that it compiles. Only the
    /// file's own machines are drawn.
    #[arg(long = "no-check", action = clap::ArgAction::SetFalse)]
    pub check: bool,
}

#[derive(Debug, Args)]
pub struct MachineListArgs {
    /// Input .hew file, or a package directory. Omit it to list the package
    /// enclosing the current directory.
    pub input: Option<PathBuf>,
    /// Output format: `text` (default) or `json`.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

// ---------------------------------------------------------------------------
// Fmt
// ---------------------------------------------------------------------------

#[derive(Debug, Args)]
pub struct FmtArgs {
    /// Hew source files or directories to format in place. Defaults to the
    /// package around the current directory.
    #[arg(value_name = "PATH")]
    pub files: Vec<PathBuf>,
    /// Read source from stdin and write formatted output to stdout (cannot be used with PATHS).
    #[arg(long, conflicts_with = "files")]
    pub stdin: bool,
    /// Check formatting without writing (paths or stdin; exit 1 if unformatted).
    #[arg(long)]
    pub check: bool,
}

// ---------------------------------------------------------------------------
// Init
// ---------------------------------------------------------------------------

#[derive(Debug, Args)]
pub struct InitArgs {
    /// Project name (creates the directory if needed; omit to init the current directory).
    pub name: Option<String>,
    /// Scaffold a library project (`<final-package-segment>.hew`).
    #[arg(long, conflicts_with = "actor")]
    pub lib: bool,
    /// Scaffold an actor project.
    #[arg(long)]
    pub actor: bool,
}

// ---------------------------------------------------------------------------
// New
// ---------------------------------------------------------------------------

#[derive(Debug, Args)]
pub struct NewArgs {
    /// Project name; the new directory is created with this name.
    pub name: String,
    /// Scaffold a library project (`<final-package-segment>.hew`).
    #[arg(long, conflicts_with = "actor")]
    pub lib: bool,
    /// Scaffold an actor project.
    #[arg(long)]
    pub actor: bool,
}

// ---------------------------------------------------------------------------
// Completions
// ---------------------------------------------------------------------------

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum ShellChoice {
    Bash,
    Zsh,
    Fish,
    #[value(name = "powershell")]
    PowerShell,
}

#[derive(Debug, Args)]
pub struct CompletionsArgs {
    /// Shell to generate completions for.
    pub shell: ShellChoice,
}

// ---------------------------------------------------------------------------
// Playground
// ---------------------------------------------------------------------------

#[derive(Debug, Args)]
pub struct PlaygroundVerifyArgs {
    /// Path to the playground manifest JSON.
    /// Defaults to `examples/playground/manifest.json` (relative to cwd).
    #[arg(long, value_name = "FILE")]
    pub manifest: Option<std::path::PathBuf>,
    /// Per-example execution timeout (`500ms`, `30s`, `1m`; bare integers mean seconds).
    #[arg(long, default_value = "30", value_name = "DURATION")]
    pub timeout: String,
}

// ---------------------------------------------------------------------------
// Tool
// ---------------------------------------------------------------------------

/// The compiler-internal surface: harnesses the compiler team drives, not
/// commands a Hew program's author reaches for. Keeping them behind one
/// namespace lets the public help stay about building and shipping code.
#[derive(Debug, Args)]
pub struct ToolCommand {
    #[command(subcommand)]
    pub command: ToolSubcommand,
}

#[derive(Debug, Subcommand)]
pub enum ToolSubcommand {
    /// Show macro-expanded source with hygiene context annotations.
    Expand(ExpandArgs),
    /// Inspect compiler stages or emit native and WebAssembly artefacts for a .hew file.
    Compile(CompileArgs),
    /// Run many `check`, `build` and `tool compile` commands in one process.
    ///
    /// Each line of standard input is a JSON request, `{"id": 1, "args":
    /// ["check", "a.hew"], "timeout_ms": 60000}`, and each gets one JSON line
    /// on standard output, in the order they finish. `args` is a `hew` command
    /// line. `id` may be any JSON value and `timeout_ms` may be left out. `cwd`
    /// names a directory to run the command in, instead of this one. Every
    /// command has the environment of this one.
    Batch(BatchArgs),
    /// Compile and run each runnable playground example and verify its stdout
    /// against the checked-in `.expected` file.
    #[command(name = "playground-verify")]
    PlaygroundVerify(PlaygroundVerifyArgs),
}

#[derive(Debug, Args)]
pub struct BatchArgs {
    /// Commands to run at once (default: one for each core).
    #[arg(long, short = 'j', value_name = "N")]
    pub jobs: Option<std::num::NonZeroUsize>,
    /// Run the commands for a parent `hew tool batch`.
    #[arg(long, hide = true)]
    pub worker: bool,
}

#[derive(Debug, Args)]
pub struct ExpandArgs {
    /// Hew source file to expand.
    pub input: String,
    /// Select the innermost expansion at this one-based LINE:COL.
    #[arg(long)]
    pub at: Option<String>,
    /// `json` adds original-file byte-span provenance to the inspection text.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

#[derive(Debug, Args)]
pub struct GenerateArgs {
    #[command(flatten)]
    pub dependencies: DependencyPolicy,
    /// Package directory (defaults to the enclosing package).
    pub input: Option<PathBuf>,
    /// Regenerate in scratch space and refuse changed output.
    #[arg(long)]
    pub check: bool,
}

// ---------------------------------------------------------------------------
// Agent
// ---------------------------------------------------------------------------

#[derive(Debug, Args)]
pub struct AgentCommand {
    #[command(subcommand)]
    pub command: Option<AgentSubcommand>,
}

#[derive(Debug, Subcommand)]
pub enum AgentSubcommand {
    /// Print the command tree, or one command's subtree, as JSON.
    Schema(AgentSchemaArgs),
    /// Print this project's packages, dependencies and source files as JSON.
    Context,
    /// Serve the commands as Model Context Protocol tools over stdin/stdout.
    Mcp,
    /// Add or refresh the Hew section of the project's AGENTS.md.
    Init(crate::agent::InitArgs),
}

#[derive(Debug, Args)]
pub struct AgentSchemaArgs {
    /// Command path to describe, such as `wire check`; omit for every command.
    #[arg(value_name = "COMMAND")]
    pub command: Vec<String>,
}

// Command libraries own their options so help and execution share one schema.
pub use hew_lsp::Options as LspArgs;

#[derive(Debug, Args)]
pub struct ObserveArgs {
    /// Program to build, start and follow: a .hew file or a package
    /// directory. A .json file that a program wrote for `HEW_OBSERVE_RECORD`
    /// opens as it ended. Omit it to attach to a running program or, inside a
    /// package, to start that. A started program reads no standard input.
    #[arg(conflicts_with_all = ["addr", "pid", "list", "node", "demo"])]
    pub program: Option<PathBuf>,
    /// Start this member of the enclosing workspace, by package name.
    #[arg(
        long,
        short = 'p',
        value_name = "NAME",
        conflicts_with_all = ["program", "addr", "pid", "list", "node", "demo"]
    )]
    pub package: Option<String>,
    #[command(flatten)]
    pub options: hew_observe::Options,
    /// Arguments to pass to the started program (after --).
    #[arg(last = true, conflicts_with_all = ["addr", "pid", "list", "node", "demo"])]
    pub program_args: Vec<String>,
}

// Node

#[derive(Debug, Args)]
pub struct NodeCommand {
    #[command(subcommand)]
    pub command: NodeSubcommand,
}

#[derive(Debug, Subcommand)]
pub enum NodeSubcommand {
    /// Load or create an owner-only node signing key and print its Ed25519 public key.
    Identity(NodeIdentityArgs),
    /// Load or create a private cluster authority and print its public key.
    Authority(NodeAuthorityArgs),
    /// Enrol a node's public signing key under a cluster authority.
    Admit(NodeAdmissionArgs),
}

#[derive(Debug, Args)]
pub struct NodeIdentityArgs {
    /// Persistent private identity file (created only when absent).
    #[arg(long)]
    pub key: PathBuf,
    /// `json` prints the public credential and its node ID as JSON.
    #[arg(long, value_enum, env = "HEW_FORMAT", default_value_t = OutputFormat::Text, value_name = "FORMAT")]
    pub format: OutputFormat,
}

#[derive(Debug, Args)]
pub struct NodeAuthorityArgs {
    /// Persistent private cluster authority file (created only when absent).
    #[arg(long)]
    pub key: PathBuf,
}

#[derive(Debug, Args)]
#[command(group(clap::ArgGroup::new("node").required(true).args(["credential", "key"])))]
pub struct NodeAdmissionArgs {
    /// Existing private cluster authority file.
    #[arg(long)]
    pub authority: PathBuf,
    /// Public Ed25519 signing key printed by `hew node identity`.
    #[arg(long)]
    pub credential: Option<String>,
    /// The node's private identity file, created when absent. Use instead of
    /// --credential when the node's key is on this machine.
    #[arg(long)]
    pub key: Option<PathBuf>,
    /// Cluster authority's region for this node, exposed as PeerInfo.region.
    #[arg(long)]
    pub region: Option<String>,
    /// Enrolment bundle installed as NodeConfig.cluster.
    #[arg(long)]
    pub output: PathBuf,
}
