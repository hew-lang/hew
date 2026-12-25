//! `hew machine`: list a program's state machines and draw them.

use std::path::{Path, PathBuf};

use hew_compile::FrontendOptions;
use hew_hir::{lower_program, ResolutionCtx};
use hew_parser::ast::{Item, MachineDecl};

use crate::args::{MachineDiagramArgs, MachineFormat, MachineListArgs};

mod diagram;

struct MachineSource {
    declaration: MachineDecl,
    qualified_name: String,
    file: PathBuf,
}

pub fn cmd_machine(args: &crate::args::MachineCommand) {
    match &args.command {
        crate::args::MachineSubcommand::Diagram(a) => {
            cmd_diagram(&source_of(a.input.as_deref()), a);
        }
        crate::args::MachineSubcommand::List(a) => cmd_list(&source_of(a.input.as_deref()), a),
    }
}

/// The file to read: the one named, or a package's entry.
fn source_of(input: Option<&Path>) -> String {
    crate::package::resolve(input, None)
        .unwrap_or_else(|error| crate::failure::exit_with(&error))
        .source()
        .display()
        .to_string()
}

fn read_source(path: &str) -> String {
    std::fs::read_to_string(path).unwrap_or_else(|error| {
        crate::failure::exit(
            crate::failure::Kind::File,
            format!("cannot read {path}: {error}"),
        )
    })
}

/// Parse `source`, extracting the machine declarations of this file.
fn parse_machines(path: &str, source: &str) -> Vec<MachineSource> {
    let result = hew_parser::parse(source);
    crate::diagnostic::render_parse_diagnostics(source, path, &result.errors);
    if result
        .errors
        .iter()
        .any(|error| error.severity == hew_parser::Severity::Error)
    {
        std::process::exit(1);
    }
    root_machines(path, &result.program)
}

fn root_machines(path: &str, program: &hew_parser::ast::Program) -> Vec<MachineSource> {
    program
        .items
        .iter()
        .filter_map(|(item, _)| match item {
            Item::Machine(machine) => Some(MachineSource {
                declaration: machine.clone(),
                qualified_name: machine.name.to_string(),
                file: path.into(),
            }),
            _ => None,
        })
        .collect()
}

/// The directory of the package that owns `file`.
fn package_of(file: &Path) -> Option<PathBuf> {
    hew_pkg::project::find_package_root(file.canonicalize().ok()?.parent()?)
}

/// Validate through the ordinary frontend, then render authored declarations.
/// Machine syntax is presentation data; executable HIR contains ordinary enums
/// and methods after normalization.
fn check_and_lower(path: &str) -> Vec<MachineSource> {
    let state = match hew_compile::run_file_frontend_to_typecheck(path, &FrontendOptions::default())
    {
        Ok(state) => state,
        Err(failure) => {
            crate::compile::render_frontend_diagnostics(&failure.diagnostics);
            if failure.diagnostics.is_empty() {
                crate::failure::report_frontend(path, &failure.message);
            }
            std::process::exit(1);
        }
    };
    let Some(tco) = state.typecheck_result.tco.as_ref() else {
        crate::failure::exit(
            crate::failure::Kind::Command,
            format!("{path}: machine checks require a type-checked program"),
        );
    };
    let lowered = lower_program(
        &state.program,
        tco,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    );

    if !lowered.diagnostics.is_empty() {
        for diag in &lowered.diagnostics {
            eprintln!("{path}: error: {}", diag.note);
        }
        std::process::exit(1);
    }

    let mut machines = Vec::new();
    let mut seen = std::collections::HashSet::new();
    let package = package_of(Path::new(path));
    if let Some(graph) = &state.program.module_graph {
        for id in &graph.topo_order {
            let Some(module) = graph.modules.get(id) else {
                continue;
            };
            for (ordinal, (item, span)) in module.items.iter().enumerate() {
                let Item::Machine(machine) = item else {
                    continue;
                };
                let source = graph
                    .item_source(id, ordinal)
                    .or_else(|| module.source_paths.first());
                // Another package shows only what it offers.
                let own = *id == graph.root
                    || package.is_some() && source.and_then(|source| package_of(source)) == package;
                if !own && !machine.visibility.is_pub() {
                    continue;
                }
                if seen.insert((source.cloned(), span.clone())) {
                    machines.push(MachineSource {
                        declaration: machine.clone(),
                        qualified_name: if *id == graph.root {
                            machine.name.to_string()
                        } else {
                            format!("{}.{}", id.dotted(), machine.name)
                        },
                        file: source.cloned().unwrap_or_else(|| path.into()),
                    });
                }
            }
        }
    } else {
        machines = root_machines(path, &state.program);
    }
    machines
}

fn cmd_list(path: &str, args: &MachineListArgs) {
    let machines = check_and_lower(path);
    if args.format.is_json() {
        let machines: Vec<_> = machines
            .iter()
            .map(|machine| {
                let mut json =
                    diagram::Chart::new(&machine.declaration, &machine.qualified_name).json();
                json["file"] = display(&machine.file).into();
                json
            })
            .collect();
        println!(
            "{}",
            serde_json::json!({ "schema": "hew.machines/1", "machines": machines })
        );
        return;
    }
    if machines.is_empty() {
        crate::failure::exit(
            crate::failure::Kind::Command,
            format!("No machines found in {path}"),
        );
    }
    for (index, machine) in machines.iter().enumerate() {
        if index != 0 {
            println!();
        }
        println!("// {}", display(&machine.file));
        print!(
            "{}",
            diagram::Chart::new(&machine.declaration, &machine.qualified_name).list()
        );
    }
}

fn display(file: &Path) -> String {
    crate::display_relative_to_cwd(file).display().to_string()
}

fn cmd_diagram(path: &str, args: &MachineDiagramArgs) {
    let ast_machines = if args.check {
        check_and_lower(path)
    } else {
        parse_machines(path, &read_source(path))
    };

    if ast_machines.is_empty() {
        crate::failure::exit(
            crate::failure::Kind::Command,
            format!("No machines found in {path}"),
        );
    }

    let filtered: Vec<&MachineSource> = if let Some(name) = &args.machine_name {
        let mut matched: Vec<_> = ast_machines
            .iter()
            .filter(|machine| machine.qualified_name == *name)
            .collect();
        if matched.is_empty() {
            matched = ast_machines
                .iter()
                .filter(|machine| machine.declaration.name.name.as_str() == name)
                .collect();
        }
        if matched.is_empty() {
            crate::failure::exit(
                crate::failure::Kind::Command,
                format!("No machine named `{name}` found in {path}"),
            );
        }
        if matched.len() > 1 {
            crate::failure::exit(
                crate::failure::Kind::Usage,
                format!(
                    "Machine `{name}` is ambiguous; select one of: {}",
                    matched
                        .iter()
                        .map(|machine| machine.qualified_name.as_str())
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
            );
        }
        matched
    } else {
        ast_machines.iter().collect()
    };

    for source in filtered {
        let chart = diagram::Chart::new(&source.declaration, &source.qualified_name);
        match args.format {
            MachineFormat::Mermaid => print!("{}", chart.mermaid()),
            MachineFormat::Dot => print!("{}", chart.dot()),
            MachineFormat::Json => println!("{}", chart.json()),
        }
    }
}
