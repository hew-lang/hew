use std::ffi::OsStr;
use std::fs;
use std::path::{Path, PathBuf};

use serde_json::Value;

mod changes;
mod command;
mod compiler_package;
mod core_acceptance;
mod diagnostic_codes;
mod diagnostics_docs;
mod lock_order;
mod node_protocol;
mod package_copy;
mod ratchet;
mod stdlib_targets;
mod syntax_data;
mod test_schedules;
mod wasm_runtime_module;

const SANDBOX_PROFILE: &str = "sandbox-vm-export";

type Result<T> = std::result::Result<T, String>;

#[derive(Debug, Clone, PartialEq, Eq)]
enum Mode {
    Update,
    Check,
    Probe,
    /// Regenerate bytecode and the golden trace by running the VM.
    Record,
}

#[derive(Debug, Clone)]
struct Options {
    mode: Mode,
    fixtures_dir: PathBuf,
}

#[derive(Debug)]
struct FixtureDir {
    name: String,
    path: PathBuf,
    has_main: bool,
    has_bytecode: bool,
}

fn main() {
    if let Err(err) = run() {
        eprintln!("error: {err}");
        std::process::exit(1);
    }
}

fn run() -> Result<()> {
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    match args.first().map(String::as_str) {
        Some("stdlib-targets") => stdlib_targets::check(&args[1..]),
        Some("sandbox-fixtures") => {
            let options = parse_options(&args)?;
            run_sandbox_fixtures(&options)
        }
        Some("live-sources") => {
            let [_, directory] = args.as_slice() else {
                return Err("live-sources requires an output directory".into());
            };
            hew_live::component::write_hew_sources(Path::new(directory)).map_err(|e| e.to_string())
        }
        Some("changes") => changes::run(&args[1..]),
        Some("ratchet") => ratchet::run(&args[1..]),
        Some("core-acceptance") => core_acceptance::run(&args[1..]),
        Some("lock-order") => lock_order::run(&args[1..]),
        Some("test-schedules") => test_schedules::run(&args[1..]),
        Some("stage-packages") => package_copy::run(&workspace_root()?, &args[1..]),
        Some("sandbox-bytecode") => sandbox_bytecode(&args[1..]),
        Some("node-protocol") => node_protocol::run(&args[1..]),
        Some("syntax-data") => syntax_data::run(&args[1..]),
        Some("diagnostics-docs") => diagnostics_docs::run(&args[1..]),
        Some("runtime-declarations") => runtime_declarations(&args[1..]),
        Some("wasm-runtime-module") => wasm_runtime_module::run(&args[1..]),
        Some("compiler-package") => compiler_package::run(&workspace_root()?, &args[1..]),
        Some("wasm-host-cases") => core_acceptance::wasm_host_cases(&args[1..]),
        Some("--help" | "-h") => {
            print_usage();
            Ok(())
        }
        Some(command) => Err(format!("unknown xtask command: {command}\n\n{}", usage())),
        None => Err(usage()),
    }
}

fn runtime_declarations(args: &[String]) -> Result<()> {
    let [mode] = args else {
        return Err("runtime-declarations requires --write or --check".to_string());
    };
    let path = workspace_root()?.join("scripts/generated-runtime-declarations.toml");
    let generated = hew_types::runtime_call::DECLARED_RUNTIME_EXPORTS_TOML;
    match mode.as_str() {
        "--write" => {
            fs::write(&path, generated).map_err(|error| format!("{}: {error}", path.display()))
        }
        "--check" => {
            let actual = fs::read_to_string(&path)
                .map_err(|error| format!("{}: {error}", path.display()))?;
            let actual: toml::Value =
                toml::from_str(&actual).map_err(|error| format!("{}: {error}", path.display()))?;
            let expected: toml::Value = toml::from_str(generated)
                .map_err(|error| format!("invalid generated runtime metadata: {error}"))?;
            if actual == expected {
                Ok(())
            } else {
                Err("runtime declaration metadata is stale; run make cabi-surface".to_string())
            }
        }
        _ => Err("runtime-declarations requires --write or --check".to_string()),
    }
}

fn usage() -> String {
    [
        "usage: cargo run -p xtask -- <command> [options]",
        "",
        "commands:",
        "  stdlib-targets    check the supplied std sources for both WASM targets and the sandbox VM",
        "  sandbox-fixtures  update or validate sandbox bytecode fixtures",
        "  sandbox-bytecode  write or check derived instruction bindings",
        "  live-sources      generate ordinary Hew modules from the live WIT contracts",
        "  changes           check the entries in changes/, or move them into CHANGELOG.md and BREAKING.md",
        "  ratchet           check|issues against the unified expected-failure ledger",
        "  core-acceptance   run audited native cases at O0 and O2",
        "  lock-order        look for locks taken in both orders in a directory of recordings",
        "  test-schedules    repeat nextest tests under seeded schedules",
        "  stage-packages    copy the packages enclosing sources, so checking them leaves the tree alone",
        "  runtime-declarations  write or check declaration-owned FFI metadata",
        "  syntax-data       write or check checker-owned primitive syntax metadata",
        "  diagnostics-docs  check the error code pages and write docs/diagnostics/README.md",
        "  node-protocol     write or check checked internal node data bindings",
        "  wasm-runtime-module  link the WASI runtime and std into hew_runtime.wasm",
        "  compiler-package  write the hew.compiler package so that it builds outside the checkout",
        "  wasm-host-cases   build the wasi acceptance cases as side modules for browser runs",
    ]
    .join("\n")
}

fn print_usage() {
    println!("{}", usage());
}

fn run_sandbox_fixtures(options: &Options) -> Result<()> {
    let repo_root = workspace_root()?;
    std::env::set_var("HEWPATH", &repo_root);

    let fixtures = discover_fixtures(&options.fixtures_dir)?;

    let mut failures = Vec::new();
    let mut compiled = 0usize;
    let mut diagnostics_only = 0usize;

    for fixture in fixtures {
        match process_fixture(&fixture, &options.mode) {
            Ok(status) => match status {
                FixtureStatus::Compiled => compiled += 1,
                FixtureStatus::DiagnosticsOnly => diagnostics_only += 1,
                FixtureStatus::Ignored => {}
            },
            Err(err) => failures.push(format!("{}: {err}", fixture.name)),
        }
    }

    println!("sandbox fixtures: {compiled} compiled, {diagnostics_only} diagnostics-only");

    if failures.is_empty() {
        Ok(())
    } else {
        Err(format!(
            "{} fixture error(s):\n{}",
            failures.len(),
            failures
                .iter()
                .map(|failure| format!("  - {failure}"))
                .collect::<Vec<_>>()
                .join("\n")
        ))
    }
}

fn parse_options(args: &[String]) -> Result<Options> {
    if args.first().map(String::as_str) != Some("sandbox-fixtures") {
        return Err("usage: cargo run -p xtask -- sandbox-fixtures [--check|--probe|--record] [--fixtures-dir <path>]".to_string());
    }

    let mut mode = Mode::Update;
    let mut fixtures_dir = std::env::var_os("HEW_SANDBOX_FIXTURES_DIR").map(PathBuf::from);
    let mut index = 1usize;
    while index < args.len() {
        match args[index].as_str() {
            "--check" => {
                mode = Mode::Check;
                index += 1;
            }
            "--probe" => {
                mode = Mode::Probe;
                index += 1;
            }
            "--record" => {
                mode = Mode::Record;
                index += 1;
            }
            "--fixtures-dir" => {
                let Some(path) = args.get(index + 1) else {
                    return Err("--fixtures-dir requires a path".to_string());
                };
                fixtures_dir = Some(PathBuf::from(path));
                index += 2;
            }
            "--help" | "-h" => {
                println!(
                    "usage: cargo run -p xtask -- sandbox-fixtures [--check|--probe|--record] [--fixtures-dir <path>]"
                );
                std::process::exit(0);
            }
            arg => return Err(format!("unknown sandbox-fixtures option: {arg}")),
        }
    }

    let fixtures_dir = fixtures_dir.unwrap_or(workspace_root()?.join("hew-sandbox-vm/fixtures"));
    Ok(Options { mode, fixtures_dir })
}

fn workspace_root() -> Result<PathBuf> {
    std::env::var_os("HEW_BUILD_SOURCE_ROOT")
        .map(PathBuf::from)
        .map_or_else(std::env::current_dir, Ok)
        .map_err(|err| format!("resolve invocation source root: {err}"))
}

fn discover_fixtures(fixtures_dir: &Path) -> Result<Vec<FixtureDir>> {
    let mut fixtures = Vec::new();
    for entry in fs::read_dir(fixtures_dir)
        .map_err(|err| format!("read fixtures dir {}: {err}", fixtures_dir.display()))?
    {
        let entry = entry.map_err(|err| format!("read fixtures dir entry: {err}"))?;
        let path = entry.path();
        if !path.is_dir() {
            continue;
        }
        let Some(name) = path.file_name().and_then(OsStr::to_str) else {
            continue;
        };
        fixtures.push(FixtureDir {
            name: name.to_string(),
            has_main: path.join("main.hew").is_file(),
            has_bytecode: path.join("bytecode.json").is_file(),
            path,
        });
    }
    fixtures.sort_by(|left, right| left.name.cmp(&right.name));
    Ok(fixtures)
}

#[derive(Debug, Clone, Copy)]
enum FixtureStatus {
    Compiled,
    DiagnosticsOnly,
    Ignored,
}

fn process_fixture(fixture: &FixtureDir, mode: &Mode) -> Result<FixtureStatus> {
    if !fixture.has_main {
        if fixture.has_bytecode {
            return Err("bytecode fixture has no main.hew".to_string());
        }
        return Ok(FixtureStatus::Ignored);
    }

    let source_path = fixture.path.join("main.hew");
    let source = fs::read_to_string(&source_path)
        .map_err(|err| format!("read {}: {err}", source_path.display()))?;
    let output = hew_wasm::sandbox::compile_to_sandbox_bytecode(&source, Some(SANDBOX_PROFILE))
        .map_err(|err| format!("compile threw: {err}"))?;

    if output
        .diagnostics
        .iter()
        .any(|diag| diag.severity == "error")
    {
        let diagnostics = output
            .diagnostics
            .iter()
            .filter(|diag| diag.severity == "error")
            .map(|diag| format!("{}:{}: {}", diag.phase, diag.kind, diag.message))
            .collect::<Vec<_>>()
            .join("; ");
        if *mode == Mode::Probe || (fixture.has_bytecode && *mode != Mode::Record) {
            return Err(format!("compiler produced diagnostics: {diagnostics}"));
        }
        if *mode == Mode::Record && fixture.has_bytecode {
            // A fixture that now refuses to compile is a diagnostics fixture;
            // its stale bytecode must not stay behind as a runnable artefact.
            fs::remove_file(fixture.path.join("bytecode.json"))
                .map_err(|err| format!("remove stale bytecode.json: {err}"))?;
            println!("DIAGNOSTIC {} (removed stale bytecode)", fixture.name);
            return Ok(FixtureStatus::DiagnosticsOnly);
        }
        println!("DIAGNOSTIC {} {diagnostics}", fixture.name);
        return Ok(FixtureStatus::DiagnosticsOnly);
    }

    let Some(bytecode) = output.bytecode else {
        if fixture.has_bytecode || *mode == Mode::Probe {
            return Err("compiler produced no diagnostics and no bytecode".to_string());
        }
        println!("DIAGNOSTIC {} compiler produced no bytecode", fixture.name);
        return Ok(FixtureStatus::DiagnosticsOnly);
    };

    let expected =
        serde_json::to_value(&bytecode).map_err(|err| format!("serialize bytecode: {err}"))?;
    let bytecode_path = fixture.path.join("bytecode.json");

    match mode {
        Mode::Probe => {
            println!("COMPILES {} {}", fixture.name, bytecode.compiler_version());
        }
        Mode::Check => {
            // Recorded packages remain independent v1 compatibility inputs.
            // Fresh compiler output is checked against their observable traces
            // by the real-Wasm VM suite, not against incidental lowering details.
            read_json(&bytecode_path)?;
            println!("OK {}", fixture.name);
        }
        Mode::Update => {
            if write_json_if_changed(&bytecode_path, &expected)? {
                println!("WROTE {}", fixture.name);
            } else {
                println!("OK {}", fixture.name);
            }
        }
        Mode::Record => {
            write_json_if_changed(&bytecode_path, &expected)?;
            record_trace(fixture, &bytecode_path)?;
            println!("RECORDED {}", fixture.name);
        }
    }

    Ok(FixtureStatus::Compiled)
}

/// Run a fixture's bytecode on the VM and write back its golden trace.
///
/// The replay configuration belongs to the fixture and is carried through from
/// the existing golden, so a recording changes only what the VM observed.
fn record_trace(fixture: &FixtureDir, bytecode_path: &Path) -> Result<()> {
    let trace_path = fixture.path.join("expected.trace.json");
    if !trace_path.is_file() {
        return Err(format!(
            "{} has no expected.trace.json to record against",
            fixture.name
        ));
    }
    let recorder = workspace_root()?.join("hew-sandbox-vm/scaffolding/scripts/record-trace.mjs");
    let output = std::process::Command::new("node")
        .arg(&recorder)
        .arg(bytecode_path)
        .arg(&trace_path)
        .output()
        .map_err(|err| format!("run the trace recorder: {err}"))?;
    if !output.status.success() {
        return Err(format!(
            "trace recorder failed: {}",
            String::from_utf8_lossy(&output.stderr).trim()
        ));
    }
    let trace: Value = serde_json::from_slice(&output.stdout)
        .map_err(|err| format!("parse the recorded trace: {err}"))?;
    write_json_if_changed(&trace_path, &trace)?;
    Ok(())
}

fn read_json(path: &Path) -> Result<Value> {
    let contents =
        fs::read_to_string(path).map_err(|err| format!("read {}: {err}", path.display()))?;
    serde_json::from_str(&contents).map_err(|err| format!("parse {}: {err}", path.display()))
}

fn write_json_if_changed(path: &Path, value: &Value) -> Result<bool> {
    let next = format!(
        "{}\n",
        serde_json::to_string_pretty(value)
            .map_err(|err| format!("serialize {}: {err}", path.display()))?
    );
    match fs::read_to_string(path) {
        Ok(current) if current == next => Ok(false),
        Ok(_) | Err(_) => {
            fs::write(path, next).map_err(|err| format!("write {}: {err}", path.display()))?;
            Ok(true)
        }
    }
}

fn sandbox_bytecode(args: &[String]) -> Result<()> {
    let [mode] = args else {
        return Err("sandbox-bytecode requires --write or --check".to_string());
    };
    if mode != "--write" && mode != "--check" {
        return Err("sandbox-bytecode requires --write or --check".to_string());
    }
    let root = workspace_root()?;
    let schema = hew_wasm::sandbox::bytecode::package_schema()?;
    let outputs = [
        (
            "hew-sandbox-vm/src/interpreter/v1/instructions.generated.ts",
            hew_wasm::sandbox::bytecode::typescript()?,
        ),
        (
            "hew-sandbox-vm/bytecode/sandbox-bytecode-v1.schema.json",
            format!(
                "{}\n",
                serde_json::to_string_pretty(&schema).map_err(|error| error.to_string())?
            ),
        ),
    ];
    let formatter_cli = root.join("hew-sandbox-vm/node_modules/prettier/bin/prettier.cjs");
    for (relative, generated) in outputs {
        let path = root.join(relative);
        let mut formatter = std::process::Command::new("node")
            .arg(&formatter_cli)
            .arg("--stdin-filepath")
            .arg(&path)
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .spawn()
            .map_err(|error| format!("prettier: {error}"))?;
        {
            use std::io::Write as _;
            formatter
                .stdin
                .take()
                .ok_or_else(|| "prettier stdin missing".to_string())?
                .write_all(generated.as_bytes())
                .map_err(|error| error.to_string())?;
        }
        let result = formatter
            .wait_with_output()
            .map_err(|error| error.to_string())?;
        if !result.status.success() {
            return Err("prettier failed for bytecode binding".to_string());
        }
        let generated = String::from_utf8(result.stdout).map_err(|error| error.to_string())?;
        if mode == "--write" {
            fs::write(&path, generated).map_err(|error| error.to_string())?;
        } else if fs::read_to_string(&path).map_err(|error| error.to_string())? != generated {
            return Err(format!("{relative} is stale; run make sandbox-bytecode"));
        }
    }
    Ok(())
}
