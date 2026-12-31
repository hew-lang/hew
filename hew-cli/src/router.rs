use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

use clap::FromArgMatches;

use crate::args::{self, Cli, Command, ToolSubcommand};
use crate::failure::{Failure, Kind};

pub(crate) trait CommandDispatcher {
    fn compile(&mut self, args: &args::CompileArgs);
    fn expand(&mut self, args: &args::ExpandArgs);
    fn generate(&mut self, args: &args::GenerateArgs);
    fn run(&mut self, args: &args::RunArgs);
    fn live_program(&mut self, args: &crate::reload::LiveArgs);
    fn debug(&mut self, args: &args::DebugArgs);
    fn debug_attach(&mut self, pid: u32);
    fn check(&mut self, args: &args::CheckArgs);
    fn fix(&mut self, args: &args::FixArgs);
    fn build(&mut self, args: &args::BuildArgs);
    fn clean(&mut self, args: &crate::clean::CleanArgs);
    fn doctor(&mut self, args: &crate::doctor::DoctorArgs);
    fn doc(&mut self, args: &args::DocArgs);
    fn query(&mut self, args: &crate::query::QueryArgs);
    fn explain(&mut self, args: &args::ExplainArgs);
    fn eval(&mut self, args: &args::EvalArgs);
    fn test(&mut self, args: &args::TestArgs);
    fn bench(&mut self, args: &args::BenchArgs);
    fn node(&mut self, args: &args::NodeCommand);
    fn wire(&mut self, args: &args::WireCommand);
    fn machine(&mut self, args: &args::MachineCommand);
    fn fmt(&mut self, args: &args::FmtArgs);
    fn init(&mut self, args: &args::InitArgs);
    fn new_project(&mut self, args: &args::NewArgs);
    fn playground_verify(&mut self, args: &args::PlaygroundVerifyArgs);
    fn completions(&mut self, args: &args::CompletionsArgs);
    fn version(&mut self, args: args::VersionArgs);
    fn env(&mut self, args: args::EnvArgs);
    fn help(&mut self);
    fn observe(&mut self, args: &args::ObserveArgs);
    fn symbolize(&mut self, args: &crate::symbolize::SymbolizeArgs);
    fn lsp(&mut self, args: &args::LspArgs);
    fn agent(&mut self, args: &args::AgentCommand);
    fn dependency(&mut self, cmd: &hew_pkg::cli::DependencyCommand);
    fn pkg(&mut self, cmd: &hew_pkg::cli::PkgCommand);
}

pub(crate) struct MainCommandDispatcher;

impl CommandDispatcher for MainCommandDispatcher {
    fn generate(&mut self, args: &args::GenerateArgs) {
        crate::generate::cmd_generate(args);
    }

    fn expand(&mut self, args: &args::ExpandArgs) {
        crate::cmd_expand(args);
    }

    fn compile(&mut self, args: &args::CompileArgs) {
        crate::cmd_compile(args);
    }

    fn live_program(&mut self, args: &crate::reload::LiveArgs) {
        crate::cmd_live(args);
    }

    fn run(&mut self, args: &args::RunArgs) {
        crate::cmd_run(args);
    }

    fn debug(&mut self, args: &args::DebugArgs) {
        crate::cmd_debug(args);
    }

    fn debug_attach(&mut self, pid: u32) {
        crate::cmd_debug_attach(pid);
    }

    fn check(&mut self, args: &args::CheckArgs) {
        crate::cmd_check(args);
    }

    fn fix(&mut self, args: &args::FixArgs) {
        crate::cmd_check(&args.to_check_args());
    }

    fn build(&mut self, args: &args::BuildArgs) {
        crate::cmd_build(args);
    }

    fn clean(&mut self, args: &crate::clean::CleanArgs) {
        crate::clean::cmd_clean(args);
    }

    fn doctor(&mut self, args: &crate::doctor::DoctorArgs) {
        crate::doctor::cmd_doctor(args);
    }

    fn doc(&mut self, args: &args::DocArgs) {
        crate::doc::cmd_doc(args);
    }

    fn query(&mut self, args: &crate::query::QueryArgs) {
        crate::query::cmd_query(args);
    }

    fn explain(&mut self, args: &args::ExplainArgs) {
        crate::explain::cmd_explain(args);
    }

    fn eval(&mut self, args: &args::EvalArgs) {
        crate::eval::cmd_eval(args);
    }

    fn test(&mut self, args: &args::TestArgs) {
        crate::test_runner::cmd_test(args);
    }

    fn bench(&mut self, args: &args::BenchArgs) {
        crate::test_runner::bench::cmd_bench(args);
    }

    fn node(&mut self, args: &args::NodeCommand) {
        crate::node::cmd_node(args);
    }

    fn wire(&mut self, args: &args::WireCommand) {
        crate::wire::cmd_wire(args);
    }

    fn machine(&mut self, args: &args::MachineCommand) {
        crate::machine::cmd_machine(args);
    }

    fn fmt(&mut self, args: &args::FmtArgs) {
        crate::cmd_fmt(args);
    }

    fn init(&mut self, args: &args::InitArgs) {
        crate::cmd_init(args);
    }

    fn new_project(&mut self, args: &args::NewArgs) {
        crate::cmd_new(args);
    }

    fn playground_verify(&mut self, args: &args::PlaygroundVerifyArgs) {
        crate::playground::cmd_playground_verify(args);
    }

    fn completions(&mut self, args: &args::CompletionsArgs) {
        crate::cmd_completions(args);
    }

    fn agent(&mut self, args: &args::AgentCommand) {
        crate::agent::cmd_agent(args);
    }

    fn version(&mut self, args: args::VersionArgs) {
        crate::cmd_version(args);
    }

    fn env(&mut self, args: args::EnvArgs) {
        crate::cmd_env(args);
    }

    fn help(&mut self) {
        // No subcommand — shouldn't normally happen since clap shows help,
        // but handle gracefully.
        let _ = crate::help::hew_command().print_help();
        eprintln!();
        std::process::exit(1);
    }

    fn observe(&mut self, args: &args::ObserveArgs) {
        crate::cmd_observe(args);
    }

    fn symbolize(&mut self, args: &crate::symbolize::SymbolizeArgs) {
        match crate::symbolize::run(args) {
            Ok(text) => print!("{text}"),
            Err(error) => {
                crate::failure::exit(crate::failure::Kind::Command, error);
            }
        }
    }

    fn lsp(&mut self, args: &args::LspArgs) {
        crate::cmd_lsp(args);
    }

    fn dependency(&mut self, cmd: &hew_pkg::cli::DependencyCommand) {
        let host = crate::target::TargetSpec::from_requested(None).unwrap_or_else(|error| {
            crate::failure::exit(crate::failure::Kind::Toolchain, error);
        });
        hew_pkg::cli::dispatch_dependency(cmd, host.normalized_triple());
    }

    fn pkg(&mut self, cmd: &hew_pkg::cli::PkgCommand) {
        let requested = match cmd {
            hew_pkg::cli::PkgCommand::Native {
                action: hew_pkg::cli::NativeAction::Build { target, .. },
            } => target.as_deref(),
            _ => None,
        };
        let target = crate::target::TargetSpec::from_requested(requested).unwrap_or_else(|error| {
            crate::failure::exit(crate::failure::Kind::Usage, error);
        });
        if target.is_wasm()
            && matches!(
                cmd,
                hew_pkg::cli::PkgCommand::Native {
                    action: hew_pkg::cli::NativeAction::Build { .. }
                }
            )
        {
            crate::failure::exit(
                crate::failure::Kind::Usage,
                "native package archives require a native target",
            );
        }
        hew_pkg::cli::dispatch(
            cmd,
            target.normalized_triple(),
            crate::generate::check_package,
        );
    }
}

pub(crate) fn parse_cli_or_exit() -> Cli {
    let args: Vec<OsString> = std::env::args_os().collect();
    hew_pkg::failure::use_json(reports_json(&args));
    parse_or_exit(args)
}

/// Whether a command with these arguments reports its failures as JSON.
pub(crate) fn reports_json(args: &[OsString]) -> bool {
    wants_json(args, std::env::var_os("HEW_FORMAT"))
}

/// Parse a command line, program name included, or end the command.
pub(crate) fn parse_or_exit(args: Vec<OsString>) -> Cli {
    let moved = command_index(&args)
        .and_then(|index| args[index].to_str())
        .is_some_and(|name| moved_command(name).is_some());
    try_parse_cli(args).unwrap_or_else(|error| {
        // `--help` and `--version` are answers, not failures.
        if !error.use_stderr() || !hew_pkg::failure::json() {
            exit_with_usage(&error);
        }
        let kind = if moved { Kind::Moved } else { Kind::Usage };
        usage_failure(kind, &error).exit()
    })
}

/// Print what clap answers a command line with, and end the command.
fn exit_with_usage(error: &clap::Error) -> ! {
    if !hew_compile::command::contained() {
        error.exit();
    }
    if error.use_stderr() {
        hew_compile::err!("{}", error.render());
    } else {
        hew_compile::out!("{}", error.render());
    }
    hew_compile::command::exit(error.exit_code())
}

/// Whether the command line, or `HEW_FORMAT` without it, asks for JSON. Read
/// from the raw arguments, because the ones that do not parse fail too.
fn wants_json(args: &[OsString], variable: Option<OsString>) -> bool {
    let mut format = variable;
    let mut args = args.iter().take_while(|arg| *arg != "--");
    while let Some(arg) = args.next() {
        if arg == "--format" {
            format = args.next().cloned();
        } else if let Some(value) = arg.to_str().and_then(|arg| arg.strip_prefix("--format=")) {
            format = Some(value.into());
        }
    }
    format.is_some_and(|format| format == "json")
}

/// The JSON form of a command line clap refused: its message, then the tips
/// and usage as help.
fn usage_failure(kind: Kind, error: &clap::Error) -> Failure {
    let rendered = error.render().to_string();
    let mut parts = rendered.trim_end().split("\n\n").map(str::trim);
    let message = parts.next().unwrap_or_default();
    parts.fold(
        Failure::new(kind, message.strip_prefix("error: ").unwrap_or(message)),
        Failure::help,
    )
}

static STARTING_DIRECTORY: OnceLock<PathBuf> = OnceLock::new();

/// Carry out `-C DIR`.
pub(crate) fn enter_directory(directory: &Path) {
    let entered = std::env::current_dir().and_then(|start| {
        std::env::set_current_dir(directory)?;
        Ok(start)
    });
    match entered {
        Ok(start) => {
            let _ = STARTING_DIRECTORY.set(start);
        }
        Err(error) => crate::failure::exit(
            Kind::Usage,
            format!("cannot enter {}: {error}", directory.display()),
        ),
    }
}

/// Where the process started, when `-C` moved it.
pub(crate) fn starting_directory() -> Option<&'static Path> {
    STARTING_DIRECTORY.get().map(PathBuf::as_path)
}

/// Where the command's name is: after the program's, past any leading `-C DIR`.
fn command_index(args: &[OsString]) -> Option<usize> {
    let mut index = 1;
    loop {
        let arg = args.get(index)?.to_str();
        index += match arg {
            Some("-C") => 2,
            Some(arg) if arg.starts_with("-C") => 1,
            _ => return Some(index),
        };
    }
}

pub(crate) fn dispatch_command(command: Option<&Command>, dispatcher: &mut impl CommandDispatcher) {
    match command {
        Some(Command::Run(args)) => dispatcher.run(args),
        Some(Command::Live(args)) => dispatcher.live_program(args),
        Some(Command::Debug(args)) => match &args.action {
            Some(args::DebugSubcommand::Attach(attach)) => dispatcher.debug_attach(attach.pid),
            Some(args::DebugSubcommand::Symbolize(symbolize)) => dispatcher.symbolize(symbolize),
            None => dispatcher.debug(args),
        },
        Some(Command::Check(args)) => dispatcher.check(args),
        Some(Command::Fix(args)) => dispatcher.fix(args),
        Some(Command::Build(args)) => dispatcher.build(args),
        Some(Command::Clean(args)) => dispatcher.clean(args),
        Some(Command::Doctor(args)) => dispatcher.doctor(args),
        Some(Command::Generate(args)) => dispatcher.generate(args),
        Some(Command::Doc(args)) => dispatcher.doc(args),
        Some(Command::Query(args)) => dispatcher.query(args),
        Some(Command::Explain(args)) => dispatcher.explain(args),
        Some(Command::Eval(args)) => dispatcher.eval(args),
        Some(Command::Test(args)) => dispatcher.test(args),
        Some(Command::Bench(args)) => dispatcher.bench(args),
        Some(Command::Wire(args)) => dispatcher.wire(args),
        Some(Command::Node(args)) => dispatcher.node(args),
        Some(Command::Machine(args)) => dispatcher.machine(args),
        Some(Command::Fmt(args)) => dispatcher.fmt(args),
        Some(Command::Init(args)) => dispatcher.init(args),
        Some(Command::New(args)) => dispatcher.new_project(args),
        Some(Command::Tool(tool)) => match &tool.command {
            ToolSubcommand::Compile(args) => dispatcher.compile(args),
            ToolSubcommand::Batch(args) => crate::batch::cmd_batch(args),
            ToolSubcommand::Expand(args) => dispatcher.expand(args),
            ToolSubcommand::PlaygroundVerify(args) => dispatcher.playground_verify(args),
        },
        Some(Command::Completions(args)) => dispatcher.completions(args),
        Some(Command::Version(args)) => dispatcher.version(*args),
        Some(Command::Env(args)) => dispatcher.env(*args),
        Some(Command::Observe(args)) => dispatcher.observe(args),
        Some(Command::Lsp(args)) => dispatcher.lsp(args),
        Some(Command::Agent(args)) => dispatcher.agent(args),
        Some(Command::Dependency(cmd)) => dispatcher.dependency(cmd),
        Some(Command::Pkg(args)) => dispatcher.pkg(&args.command),
        None => dispatcher.help(),
    }
}

fn try_parse_cli<I>(args: I) -> Result<Cli, clap::Error>
where
    I: IntoIterator<Item = OsString>,
{
    let mut raw_args: Vec<OsString> = args.into_iter().collect();
    // `hew --version --verbose` is `hew version --verbose`; clap answers a
    // bare `--version` itself before it would see `--verbose`.
    if raw_args.len() == 3
        && raw_args[1..].contains(&OsString::from("--verbose"))
        && (raw_args[1..].contains(&OsString::from("--version"))
            || raw_args[1..].contains(&OsString::from("-V")))
    {
        raw_args.truncate(1);
        raw_args.extend([OsString::from("version"), OsString::from("--verbose")]);
    }
    let command = command_index(&raw_args);
    if let Some(index) = command.filter(|index| {
        Path::new(&raw_args[*index])
            .extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("hew"))
    }) {
        raw_args.splice(
            index..index,
            [OsString::from("tool"), OsString::from("compile")],
        );
    }

    if let Some((old, replacement)) = command.and_then(|index| {
        let old = raw_args[index].to_str()?;
        Some((old, moved_command(old)?))
    }) {
        let mut command = crate::help::hew_command();
        return Err(command.error(
            clap::error::ErrorKind::InvalidSubcommand,
            format!("`hew {old}` is now {replacement}"),
        ));
    }

    let matches = crate::help::hew_command()
        .try_get_matches_from(raw_args)
        .map_err(explain_check_only_flag)?;
    Cli::from_arg_matches(&matches)
}

/// Name `hew check` when another command is given a flag only it takes.
fn explain_check_only_flag(error: clap::Error) -> clap::Error {
    use clap::error::{ContextKind, ContextValue, ErrorKind};

    let check_only = error.kind() == ErrorKind::UnknownArgument
        && matches!(
            error.get(ContextKind::InvalidArg),
            Some(ContextValue::String(flag)) if flag == "--no-typecheck"
        );
    if !check_only {
        return error;
    }
    crate::help::hew_command().error(
        ErrorKind::UnknownArgument,
        "`--no-typecheck` belongs to `hew check`: a command that compiles a program needs its types",
    )
}

/// Where a command that used to sit at the top level lives now.
fn moved_command(name: &str) -> Option<String> {
    const UNDER_PKG: &[&str] = &[
        "install",
        "outdated",
        "search",
        "info",
        "list",
        "publish",
        "yank",
        "deprecate",
        "native",
        "index",
        "login",
        "logout",
        "key",
        "namespace",
    ];
    match name {
        "watch" => Some("`--watch` on `hew check`, `build`, `run` and `test`".to_string()),
        "symbolize" => Some("`hew debug symbolize`".to_string()),
        _ if UNDER_PKG.contains(&name) => Some(format!("`hew pkg {name}`")),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use std::ffi::OsString;
    use std::path::PathBuf;

    use crate::args::{
        CompileArgs, CompletionsArgs, ShellChoice, WireCheckArgs, WireCommand, WireSubcommand,
    };

    use super::{dispatch_command, try_parse_cli, CommandDispatcher};

    #[test]
    fn parse_cli_inserts_compile_for_top_level_hew_file() {
        let cli = try_parse_cli(
            ["hew", "sample.hew", "--emit-dir", "out"]
                .into_iter()
                .map(OsString::from),
        )
        .expect("fallback should parse as compile");

        let Some(crate::args::Command::Tool(tool)) = cli.command else {
            panic!("expected compiler tool");
        };
        let crate::args::ToolSubcommand::Compile(compile) = tool.command else {
            panic!("expected compile");
        };
        assert_eq!(compile.input, PathBuf::from("sample.hew"));
        assert_eq!(compile.emit_dir, Some(PathBuf::from("out")));
    }

    #[test]
    fn parse_cli_keeps_explicit_subcommand_intact() {
        let cli = try_parse_cli(["hew", "version"].into_iter().map(OsString::from))
            .expect("explicit subcommand should parse");

        assert!(matches!(
            cli.command,
            Some(crate::args::Command::Version(_))
        ));
    }

    #[test]
    fn version_flag_parses_as_the_version_command_with_its_verbosity() {
        for (argv, verbose) in [
            (&["hew", "version"][..], false),
            (&["hew", "--version", "--verbose"][..], true),
            (&["hew", "--verbose", "-V"][..], true),
            (&["hew", "version", "--verbose"][..], true),
        ] {
            let cli = try_parse_cli(argv.iter().map(OsString::from))
                .unwrap_or_else(|error| panic!("{argv:?}: {error}"));
            match cli.command {
                Some(crate::args::Command::Version(args)) => {
                    assert_eq!(args.verbose, verbose, "{argv:?}");
                }
                other => panic!("{argv:?}: expected version, got {other:?}"),
            }
        }
        assert!(
            try_parse_cli(["hew", "--verbose"].into_iter().map(OsString::from)).is_err(),
            "--verbose alone is not a command"
        );
        // Every subcommand still answers clap's own `--version`.
        let error =
            try_parse_cli(["hew", "lsp", "--version"].into_iter().map(OsString::from)).unwrap_err();
        assert_eq!(error.kind(), clap::error::ErrorKind::DisplayVersion);
    }

    #[test]
    fn parse_cli_returns_original_error_when_no_compile_fallback_applies() {
        assert!(try_parse_cli(
            ["hew", "missing-subcommand"]
                .into_iter()
                .map(OsString::from)
        )
        .is_err());
    }

    #[test]
    fn retired_entry_points_report_an_unknown_command() {
        for command in ["compile", "playground"] {
            let error = try_parse_cli(["hew", command].map(OsString::from)).unwrap_err();
            assert_eq!(error.kind(), clap::error::ErrorKind::InvalidSubcommand);
        }
    }

    #[test]
    fn moved_commands_name_their_new_home() {
        for (old, new) in [
            ("install", "hew pkg install"),
            ("publish", "hew pkg publish"),
            ("symbolize", "hew debug symbolize"),
            ("watch", "`--watch` on `hew check`"),
        ] {
            let error = try_parse_cli(["hew", old].map(OsString::from)).unwrap_err();
            assert_eq!(error.kind(), clap::error::ErrorKind::InvalidSubcommand);
            assert!(error.to_string().contains(new), "{old}: {error}");
        }
    }

    #[test]
    fn only_check_takes_no_typecheck() {
        let parse = |command: &str| {
            try_parse_cli(["hew", command, "a.hew", "--no-typecheck"].map(OsString::from))
        };
        assert!(parse("check").is_ok());
        for command in ["build", "run", "debug", "fix", "live"] {
            let error = parse(command).unwrap_err();
            assert_eq!(error.kind(), clap::error::ErrorKind::UnknownArgument);
            assert_eq!(error.exit_code(), 2);
            assert!(
                error
                    .to_string()
                    .contains("`--no-typecheck` belongs to `hew check`"),
                "{command}: {error}"
            );
        }
        // After `--` it is the program's own argument.
        assert!(
            try_parse_cli(["hew", "run", "a.hew", "--", "--no-typecheck"].map(OsString::from))
                .is_ok()
        );
    }

    #[test]
    fn package_commands_parse_under_pkg_and_dependencies_at_the_top() {
        for argv in [
            &["hew", "pkg", "install", "--locked"][..],
            &["hew", "pkg", "key", "generate"],
            &["hew", "add", "json", "--version", "1"],
            &["hew", "tree"],
        ] {
            try_parse_cli(argv.iter().map(OsString::from))
                .unwrap_or_else(|error| panic!("{argv:?}: {error}"));
        }
    }

    #[test]
    fn debug_subcommands_and_fix_parse() {
        for argv in [
            &["hew", "debug", "attach", "4242"][..],
            &["hew", "debug", "symbolize", "app", "0x10"],
            &["hew", "debug", "main.hew", "--", "x"],
            &["hew", "fix", "--dry-run", "main.hew"],
            &["hew", "run", "--watch", "main.hew"],
        ] {
            try_parse_cli(argv.iter().map(OsString::from))
                .unwrap_or_else(|error| panic!("{argv:?}: {error}"));
        }
    }

    #[test]
    fn builds_are_optimized_unless_they_are_for_a_debugger() {
        let cases: &[(&[&str], &str)] = &[
            (&["build", "a.hew"], "2"),
            (&["build", "a.hew", "--release"], "2"),
            (&["build", "a.hew", "-g"], "0"),
            (&["build", "a.hew", "--release", "-g"], "2"),
            (&["build", "a.hew", "-g", "--opt-level", "2"], "2"),
            (&["build", "a.hew", "--release", "--opt-level", "0"], "0"),
            (&["run", "a.hew"], "2"),
            (&["run", "a.hew", "-g"], "0"),
            (&["run", "a.hew", "--opt-level", "0"], "0"),
            (&["run", "a.hew", "-g", "--opt-level", "2"], "2"),
            (&["test", "a.hew"], "2"),
            (&["test", "a.hew", "--opt-level", "0"], "0"),
        ];
        for (words, expected) in cases {
            let command_line = std::iter::once(&"hew").chain(*words);
            let cli = try_parse_cli(command_line.map(OsString::from))
                .unwrap_or_else(|error| panic!("{words:?}: {error}"));
            let level = match cli.command {
                Some(crate::args::Command::Build(args)) => args.opt_level,
                Some(crate::args::Command::Run(args)) => args.opt_level,
                Some(crate::args::Command::Test(args)) => args.opt_level,
                other => panic!("unexpected command {other:?}"),
            };
            assert_eq!(level, *expected, "{words:?}");
        }
    }

    #[test]
    fn dispatch_command_routes_build_to_dispatcher() {
        let command = crate::args::Command::Build(crate::args::BuildArgs {
            input: Some(PathBuf::from("sample.hew")),
            watch: false,
            members: crate::members::MemberArgs::default(),
            output: None,
            target: None,
            emit_obj: false,
            export_c: Vec::new(),
            export_c_async: Vec::new(),
            emit_llvm: false,
            release: false,
            trim_paths: false,
            no_trim_paths: false,
            remap_path_prefix: Vec::new(),
            debug: false,
            split_debug: false,
            opt_level: "0".to_string(),
            link_libs: Vec::new(),
            linking: crate::args::LinkArgs::default(),
            emit_deps: None,
            common: crate::args::CommonBuildArgs::default(),
            format: crate::args::OutputFormat::Text,
        });
        let mut dispatcher = RecordingDispatcher::default();

        dispatch_command(Some(&command), &mut dispatcher);

        assert_eq!(dispatcher.calls, vec!["build:sample.hew"]);
    }

    #[test]
    fn dispatch_command_routes_nested_subcommands_to_dispatcher() {
        let wire = WireCommand {
            command: WireSubcommand::Check(WireCheckArgs {
                input: PathBuf::from("current.hew"),
                against: PathBuf::from("baseline.hew"),
            }),
        };
        let command = crate::args::Command::Wire(wire);
        let mut dispatcher = RecordingDispatcher::default();

        dispatch_command(Some(&command), &mut dispatcher);

        assert_eq!(dispatcher.calls, vec!["wire"]);
    }

    #[test]
    fn dispatch_command_routes_the_compiler_tool() {
        let command = crate::args::Command::Tool(crate::args::ToolCommand {
            command: crate::args::ToolSubcommand::Compile(CompileArgs {
                input: PathBuf::from("sample.hew"),
                emit_dir: None,
                emit_llvm: false,
                dump_ast: false,
                dump_hir: false,
                dump_mir: None,
                dump_sir: false,
                dump_defs: false,
                target: None,
                opt_level: vec!["0".to_string()],
                link: crate::link::RuntimeLink::Static,
                object_cache: None,
                deterministic: false,
                format: crate::args::OutputFormat::Text,
            }),
        });
        let mut dispatcher = RecordingDispatcher::default();

        dispatch_command(Some(&command), &mut dispatcher);

        assert_eq!(dispatcher.calls, vec!["compile:sample.hew"]);
    }

    #[test]
    fn dispatch_command_routes_zero_arg_subcommands_to_dispatcher() {
        let command = crate::args::Command::Version(crate::args::VersionArgs::default());
        let mut dispatcher = RecordingDispatcher::default();

        dispatch_command(Some(&command), &mut dispatcher);

        assert_eq!(dispatcher.calls, vec!["version"]);
    }

    #[test]
    fn dispatch_command_routes_missing_command_to_help() {
        let mut dispatcher = RecordingDispatcher::default();

        dispatch_command(None, &mut dispatcher);

        assert_eq!(dispatcher.calls, vec!["help"]);
    }

    #[derive(Default)]
    struct RecordingDispatcher {
        calls: Vec<String>,
    }

    impl CommandDispatcher for RecordingDispatcher {
        fn generate(&mut self, _args: &crate::args::GenerateArgs) {
            self.calls.push("generate".to_string());
        }

        fn compile(&mut self, args: &CompileArgs) {
            self.calls.push(format!("compile:{}", args.input.display()));
        }

        fn live_program(&mut self, _args: &crate::reload::LiveArgs) {
            panic!("live_program should not be called");
        }

        fn run(&mut self, _args: &crate::args::RunArgs) {
            self.calls.push("run".to_string());
        }

        fn debug(&mut self, _args: &crate::args::DebugArgs) {
            self.calls.push("debug".to_string());
        }

        fn debug_attach(&mut self, pid: u32) {
            self.calls.push(format!("debug_attach:{pid}"));
        }

        fn fix(&mut self, _args: &crate::args::FixArgs) {
            self.calls.push("fix".to_string());
        }

        fn check(&mut self, _args: &crate::args::CheckArgs) {
            self.calls.push("check".to_string());
        }

        fn build(&mut self, args: &crate::args::BuildArgs) {
            let input = args
                .input
                .as_deref()
                .map_or_else(|| "<none>".to_string(), |p| p.display().to_string());
            self.calls.push(format!("build:{input}"));
        }

        fn clean(&mut self, _args: &crate::clean::CleanArgs) {
            self.calls.push("clean".to_string());
        }

        fn doctor(&mut self, _args: &crate::doctor::DoctorArgs) {
            self.calls.push("doctor".to_string());
        }

        fn doc(&mut self, _args: &crate::args::DocArgs) {
            self.calls.push("doc".to_string());
        }

        fn query(&mut self, _args: &crate::query::QueryArgs) {
            self.calls.push("query".to_string());
        }

        fn explain(&mut self, args: &crate::args::ExplainArgs) {
            self.calls
                .push(format!("explain:{}", args.topic.as_deref().unwrap_or("")));
        }

        fn eval(&mut self, _args: &crate::args::EvalArgs) {
            self.calls.push("eval".to_string());
        }

        fn test(&mut self, _args: &crate::args::TestArgs) {
            self.calls.push("test".to_string());
        }

        fn bench(&mut self, _args: &crate::args::BenchArgs) {
            self.calls.push("bench".to_string());
        }

        fn node(&mut self, _args: &crate::args::NodeCommand) {
            self.calls.push("node".to_string());
        }

        fn wire(&mut self, _args: &WireCommand) {
            self.calls.push("wire".to_string());
        }

        fn machine(&mut self, _args: &crate::args::MachineCommand) {
            self.calls.push("machine".to_string());
        }

        fn fmt(&mut self, _args: &crate::args::FmtArgs) {
            self.calls.push("fmt".to_string());
        }

        fn init(&mut self, _args: &crate::args::InitArgs) {
            self.calls.push("init".to_string());
        }

        fn agent(&mut self, _args: &crate::args::AgentCommand) {
            self.calls.push("agent".to_string());
        }

        fn new_project(&mut self, _args: &crate::args::NewArgs) {
            self.calls.push("new".to_string());
        }

        fn expand(&mut self, _args: &crate::args::ExpandArgs) {
            self.calls.push("expand".to_string());
        }

        fn playground_verify(&mut self, _args: &crate::args::PlaygroundVerifyArgs) {
            self.calls.push("playground-verify".to_string());
        }

        fn completions(&mut self, args: &CompletionsArgs) {
            self.calls.push(
                match args.shell {
                    ShellChoice::Bash => "completions:bash",
                    ShellChoice::Zsh => "completions:zsh",
                    ShellChoice::Fish => "completions:fish",
                    ShellChoice::PowerShell => "completions:powershell",
                }
                .to_string(),
            );
        }

        fn version(&mut self, _args: crate::args::VersionArgs) {
            self.calls.push("version".to_string());
        }

        fn env(&mut self, _args: crate::args::EnvArgs) {
            self.calls.push("env".to_string());
        }

        fn help(&mut self) {
            self.calls.push("help".to_string());
        }

        fn observe(&mut self, _args: &crate::args::ObserveArgs) {
            self.calls.push("observe".to_string());
        }

        fn symbolize(&mut self, _args: &crate::symbolize::SymbolizeArgs) {
            self.calls.push("symbolize".to_string());
        }

        fn lsp(&mut self, _args: &crate::args::LspArgs) {
            self.calls.push("lsp".to_string());
        }

        fn dependency(&mut self, _cmd: &hew_pkg::cli::DependencyCommand) {
            self.calls.push("dependency".to_string());
        }

        fn pkg(&mut self, _cmd: &hew_pkg::cli::PkgCommand) {
            self.calls.push("pkg".to_string());
        }
    }
}
