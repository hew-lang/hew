//! Run a package fixture from a copy of itself.
//!
//! Checking or building a source inside a package installs the dependencies
//! the package is missing, which writes `hew.lock`, `.hew/` and `.gitignore`
//! beside `hew.toml`. Runners therefore stage such a source in a directory of
//! their own.

use std::collections::BTreeSet;
use std::fs;
use std::path::{Component, Path, PathBuf};

type Result<T> = std::result::Result<T, String>;

/// A package source copied out of the checkout.
pub(crate) struct Staged {
    /// The copy of the source.
    pub(crate) source: PathBuf,
    /// The directory the copy mirrors: replacing the destination with it in
    /// a reported path names the file in the checkout.
    pub(crate) base: PathBuf,
}

/// Copy the package enclosing `source`, and every path dependency it reaches,
/// into `destination`, keeping their positions relative to one another.
/// `None` when no directory from the source up to `root` holds a `hew.toml`.
pub(crate) fn stage(root: &Path, source: &Path, destination: &Path) -> Result<Option<Staged>> {
    let source = normalize(source);
    let root = normalize(root);
    let Some(package) = source
        .ancestors()
        .skip(1)
        .take_while(|directory| directory.starts_with(&root))
        .find(|directory| directory.join("hew.toml").is_file())
    else {
        return Ok(None);
    };

    let mut packages = BTreeSet::new();
    let mut pending = vec![package.to_path_buf()];
    while let Some(package) = pending.pop() {
        if packages.insert(package.clone()) {
            pending.extend(path_dependencies(&package)?);
        }
    }

    // One level above what the packages share, so the fixture's own directory
    // name stays in the paths a diagnostic reports.
    let mut base = package.to_path_buf();
    while !packages.iter().all(|member| member.starts_with(&base)) {
        base.pop();
    }
    base.pop();

    let relative = |path: &Path| {
        path.strip_prefix(&base)
            .map(Path::to_path_buf)
            .map_err(|error| format!("stage {}: {error}", path.display()))
    };
    // A package inside another is already part of the outer copy.
    for member in packages.iter().filter(|member| {
        !packages
            .iter()
            .any(|outer| outer != *member && member.starts_with(outer))
    }) {
        copy_tree(member, &destination.join(relative(member)?))?;
    }
    Ok(Some(Staged {
        source: destination.join(relative(&source)?),
        base,
    }))
}

/// `cargo xtask stage-packages <destination> <source>...`, for the shell
/// runners: copy each source that belongs to a package below a directory of
/// its own in `destination`, and print one
/// `source<TAB>copy<TAB>copy-base<TAB>source-base` line for it. Sources
/// outside a package run where they are and are not listed.
pub(crate) fn run(root: &Path, args: &[String]) -> Result<()> {
    let Some((destination, sources)) = args.split_first() else {
        return Err("stage-packages requires a destination directory".into());
    };
    for (index, name) in sources.iter().enumerate() {
        let destination = Path::new(destination).join(index.to_string());
        if let Some(staged) = stage(root, &root.join(name), &destination)? {
            println!(
                "{name}\t{}\t{}\t{}",
                staged.source.display(),
                destination.display(),
                staged.base.display()
            );
        }
    }
    Ok(())
}

fn path_dependencies(package: &Path) -> Result<Vec<PathBuf>> {
    let manifest = package.join("hew.toml");
    let text = fs::read_to_string(&manifest)
        .map_err(|error| format!("read {}: {error}", manifest.display()))?;
    let table = text
        .parse::<toml::Table>()
        .map_err(|error| format!("parse {}: {error}", manifest.display()))?;
    Ok(["dependencies", "dev-dependencies"]
        .iter()
        .filter_map(|section| table.get(*section)?.as_table())
        .flat_map(|dependencies| dependencies.values())
        .filter_map(|dependency| dependency.get("path")?.as_str())
        .map(|path| normalize(&package.join(path)))
        .collect())
}

/// Copy a package without the state an earlier command installed or built.
fn copy_tree(from: &Path, to: &Path) -> Result<()> {
    let failed =
        |path: &Path, error: std::io::Error| format!("copy package {}: {error}", path.display());
    fs::create_dir_all(to).map_err(|error| failed(to, error))?;
    for entry in fs::read_dir(from).map_err(|error| failed(from, error))? {
        let entry = entry.map_err(|error| failed(from, error))?;
        let path = entry.path();
        let name = entry.file_name();
        if path.is_dir() {
            if name != ".hew" && name != "target" {
                copy_tree(&path, &to.join(name))?;
            }
        } else {
            fs::copy(&path, to.join(name)).map_err(|error| failed(&path, error))?;
        }
    }
    Ok(())
}

/// Resolve `.` and `..` by name, leaving the path spelled as the caller's.
fn normalize(path: &Path) -> PathBuf {
    let mut normalized = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                normalized.pop();
            }
            other => normalized.push(other),
        }
    }
    normalized
}
