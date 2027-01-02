use std::fs;
use std::path::{Path, PathBuf};

mod changes;
mod command;
mod compiler_package;
mod core_acceptance;
mod diagnostic_codes;
mod diagnostics_docs;
mod layout;
mod lock_order;
mod node_protocol;
mod package_copy;
mod ratchet;
mod stdlib_targets;
mod syntax_data;
mod test_schedules;
mod wasm_runtime_module;

type Result<T> = std::result::Result<T, String>;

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
        Some("live-sources") => {
            let [_, directory] = args.as_slice() else {
                return Err("live-sources requires an output directory".into());
            };
            hew_live::component::write_hew_sources(Path::new(directory)).map_err(|e| e.to_string())
        }
        Some("changes") => changes::run(&args[1..]),
        Some("ratchet") => ratchet::run(&args[1..]),
        Some("core-acceptance") => core_acceptance::run(&args[1..]),
        Some("layout") => layout::run(&workspace_root()?, &args[1..]),
        Some("lock-order") => lock_order::run(&args[1..]),
        Some("test-schedules") => test_schedules::run(&args[1..]),
        Some("stage-packages") => package_copy::run(&workspace_root()?, &args[1..]),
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
        "  stdlib-targets    check the supplied std sources for both WASM targets",
        "  live-sources      generate ordinary Hew modules from the live WIT contracts",
        "  changes           check the entries in changes/, or move them into CHANGELOG.md and BREAKING.md",
        "  ratchet           check|issues against the unified expected-failure ledger",
        "  core-acceptance   run audited native cases at O0 and O2",
        "  layout apply      move the crates into their directories and correct what refers to them",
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

fn workspace_root() -> Result<PathBuf> {
    std::env::var_os("HEW_BUILD_SOURCE_ROOT")
        .map(PathBuf::from)
        .map_or_else(std::env::current_dir, Ok)
        .map_err(|err| format!("resolve invocation source root: {err}"))
}
