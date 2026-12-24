//! `hew agent context`: what an agent would otherwise run several commands to
//! learn about the project it is in.

use std::path::{Path, PathBuf};

use hew_parser::ast::Item;
use hew_pkg::cli::InstalledState;
use hew_pkg::manifest::{DepSpec, HewManifest};
use serde_json::{json, Value};

use crate::failure::{Failure, Kind};

/// Version of the document `hew agent context` prints.
const CONTEXT_SCHEMA: &str = "hew.context/1";

pub fn cmd_context() -> Result<(), Failure> {
    let directory = std::env::current_dir().map_err(|error| {
        Failure::new(
            Kind::File,
            format!("cannot read the current directory: {error}"),
        )
    })?;
    println!("{}", snapshot(&directory)?);
    Ok(())
}

fn snapshot(directory: &Path) -> Result<Value, Failure> {
    let root = hew_pkg::workspace::find_root(directory);
    let packages = match &root {
        Some(root) => {
            hew_pkg::workspace::load(root)
                .map_err(|error| Failure::new(Kind::Manifest, error))?
                .members
        }
        None => match hew_pkg::project::find_package_root(directory) {
            Some(package) => {
                hew_pkg::workspace::Workspace::single(&package)
                    .map_err(|error| Failure::new(Kind::Manifest, error))?
                    .members
            }
            None => Vec::new(),
        },
    };
    let top = root
        .clone()
        .or_else(|| packages.first().map(|package| package.dir.clone()))
        .unwrap_or_else(|| directory.to_path_buf());
    let packages: Vec<Value> = packages
        .iter()
        .map(|package| package_json(&package.dir, &package.manifest))
        .collect::<Result<_, _>>()?;
    let instructions = top.join(super::init::DEFAULT_FILE);
    Ok(json!({
        "schema": CONTEXT_SCHEMA,
        "hew": {
            "version": env!("CARGO_PKG_VERSION"),
            "std": hew_types::module_registry::stdlib_search_paths()
                .first()
                .map(|root| root.join("std")),
        },
        "directory": directory,
        "root": top,
        "workspace": root.is_some(),
        "packages": packages,
        // Loose files belong to no package, so list them only outside one.
        "files": if packages.is_empty() { files(directory, directory) } else { Vec::new() },
        "instructions": instructions.is_file().then_some(instructions),
    }))
}

fn package_json(root: &Path, manifest: &HewManifest) -> Result<Value, Failure> {
    let entry = hew_pkg::project::resolve_package(root)
        .ok()
        .map(|package| package.entry_path());
    let installed = match hew_pkg::cli::package_state(root)? {
        Some(InstalledState::Complete) => "complete",
        Some(InstalledState::Missing) => "missing",
        Some(InstalledState::Unlocked) => "unlocked",
        None => unreachable!("a workspace member is a package"),
    };
    let dependencies = |table: &std::collections::BTreeMap<String, DepSpec>| {
        table.keys().cloned().collect::<Vec<_>>()
    };
    Ok(json!({
        "name": manifest.package.name,
        "version": manifest.package.version,
        "description": manifest.package.description,
        "path": root,
        "entry": entry.as_deref().map(|entry| below(root, entry)),
        "library": crate::is_library(root),
        "dependencies": dependencies(&manifest.dependencies),
        "dev_dependencies": dependencies(&manifest.dev_dependencies),
        "installed": installed,
        "native": manifest.native.is_some(),
        "files": files(root, root),
    }))
}

/// The Hew sources below `directory`, with what each declares at the top
/// level.
fn files(directory: &Path, root: &Path) -> Vec<Value> {
    let mut paths = Vec::new();
    crate::doc::collect_hew_files(directory, &mut paths);
    paths
        .into_iter()
        .map(|path| {
            let source = std::fs::read_to_string(&path).unwrap_or_default();
            let parsed = hew_parser::parse(&source);
            let imports: Vec<String> = parsed
                .program
                .items
                .iter()
                .filter_map(|(item, _)| match item {
                    Item::Import(import) => Some(
                        import
                            .file_path
                            .clone()
                            .unwrap_or_else(|| import.path.to_string()),
                    ),
                    _ => None,
                })
                .collect();
            json!({
                "path": below(root, &path),
                "lines": source.lines().count(),
                "tests": hew_analysis::test_discovery::discover_tests(&parsed.program).len(),
                "imports": imports,
            })
        })
        .collect()
}

fn below(root: &Path, path: &Path) -> PathBuf {
    path.strip_prefix(root).unwrap_or(path).to_path_buf()
}
