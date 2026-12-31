//! `hew clean`: remove what Hew built, and nothing it did not.

use std::path::{Path, PathBuf};

use hew_pkg::format::FormatArgs;
use serde_json::json;

use crate::failure::{self, Failure, Kind};
use crate::members::{self, MemberArgs};

#[derive(Debug, clap::Args)]
pub struct CleanArgs {
    /// Package or workspace directory. Omit to clean the enclosing package
    /// or, at a workspace root, all its members.
    #[arg(value_name = "DIR")]
    pub input: Option<PathBuf>,
    #[command(flatten)]
    pub members: MemberArgs,
    /// Also remove the installed packages in .hew/packages; the next build
    /// installs them again. They stay if Hew never installed there.
    #[arg(long)]
    pub deps: bool,
    /// Remove the programs and machine code that `hew run`, `hew build` and
    /// `hew test` keep for every package, instead of this package's files.
    /// With `--dry-run`, show where they are and how much space they take.
    #[arg(long, conflicts_with_all = ["input", "deps", "package", "workspace"])]
    pub cache: bool,
    /// List what would be removed without removing it.
    #[arg(long)]
    pub dry_run: bool,
    #[command(flatten)]
    pub format: FormatArgs,
}

/// Caches under a package's `.hew`. Benchmark baselines are saved on
/// purpose and stay.
const CACHES: &[&str] = &["generate", "coverage", "test-runs"];

pub(crate) fn cmd_clean(args: &CleanArgs) {
    let (removed, bytes) = clean(args).unwrap_or_else(|failure| failure::exit_with(&failure));
    if args.format.is_json() {
        let document = json!({
            "schema": "hew.clean/1",
            "dry_run": args.dry_run,
            "removed": removed,
            "bytes": bytes,
        });
        println!("{document}");
        return;
    }
    let verb = if args.dry_run {
        "Would remove"
    } else {
        "Removed"
    };
    for path in &removed {
        println!("{verb} {}", crate::display_relative_to_cwd(path).display());
    }
    if removed.is_empty() {
        println!("Nothing to clean.");
    } else {
        println!("{verb} {}", human_size(bytes));
    }
}

fn clean(args: &CleanArgs) -> Result<(Vec<PathBuf>, u64), Failure> {
    if args.cache {
        let kept = crate::program_cache::directory().filter(|path| path.exists());
        return remove(kept.into_iter().collect(), args.dry_run);
    }
    let roots = match args
        .members
        .select_in(args.input.as_deref(), members::Scope::Every)?
    {
        Some(roots) => roots,
        None => vec![package_root(args.input.as_deref())?],
    };
    let mut removed = Vec::new();
    let mut bytes = 0;
    for root in &roots {
        let (paths, size) = remove(outputs(root, args.deps), args.dry_run)?;
        removed.extend(paths);
        bytes += size;
        if !args.dry_run {
            // Only an emptied directory goes away.
            let _ = std::fs::remove_dir(root.join("target"));
        }
    }
    Ok((removed, bytes))
}

/// Remove `paths`, or only count them, and return them with their size.
fn remove(paths: Vec<PathBuf>, dry_run: bool) -> Result<(Vec<PathBuf>, u64), Failure> {
    let mut bytes = 0;
    for path in &paths {
        bytes += size(path);
        if !dry_run {
            hew_pkg::cli::remove_entry(path).map_err(|error| {
                Failure::new(
                    Kind::File,
                    format!("cannot remove {}: {error}", path.display()),
                )
            })?;
        }
    }
    Ok((paths, bytes))
}

/// Resolve links before walking up, just as starting in the directory would.
/// Cleaning needs neither a working entry point nor installed dependencies.
fn package_root(input: Option<&Path>) -> Result<PathBuf, Failure> {
    let dir = input.unwrap_or(Path::new("."));
    if !dir.is_dir() {
        return Err(Failure::new(
            Kind::Usage,
            format!("{} is not a directory", dir.display()),
        ));
    }
    let directory = dir
        .canonicalize()
        .map_err(|error| Failure::new(Kind::File, error))?;
    let root = hew_pkg::project::find_package_root(&directory).ok_or_else(|| {
        Failure::new(
            Kind::NoManifest,
            format!(
                "no hew.toml in {} or any parent directory",
                directory.display()
            ),
        )
    })?;
    // Keep bare `hew clean` usable while repairing a broken manifest.
    if input.is_some() {
        let manifest = root.join(hew_pkg::project::MANIFEST_FILE);
        hew_pkg::manifest::parse_manifest(&manifest).map_err(|error| {
            Failure::new(
                Kind::Manifest,
                format!("cannot load {}: {error}", manifest.display()),
            )
        })?;
    }
    Ok(root)
}

/// What Hew wrote below the package at `root` that exists now.
fn outputs(root: &Path, deps: bool) -> Vec<PathBuf> {
    let mut found = build_outputs(root);
    let state = root.join(".hew");
    // A symbolic link may lead to somebody else's files.
    if is_directory(&state) {
        found.extend(CACHES.iter().map(|cache| state.join(cache)));
        if deps && !hew_pkg::cli::packages_placed_by_hand(root) {
            found.push(state.join("packages"));
            found.push(root.join(hew_pkg::cli::INSTALLED_MARKER));
        }
    }
    found.retain(|path| path.symlink_metadata().is_ok());
    found
}

/// The package's build directories. Where Cargo builds into the same ones,
/// only the files Hew names after the package.
fn build_outputs(root: &Path) -> Vec<PathBuf> {
    let target = root.join("target");
    if !is_directory(&target) {
        return Vec::new();
    }
    if !root.join("Cargo.toml").exists() && !target.join(".rustc_info.json").exists() {
        return ["debug", "release", "hew-debug"]
            .map(|directory| target.join(directory))
            .into();
    }
    let mut found = vec![target.join("hew-debug")];
    let name = hew_pkg::manifest::parse_manifest(&root.join("hew.toml"))
        .map(|manifest| manifest.package.binary_name().to_string())
        .unwrap_or_default();
    if name.is_empty() {
        return found;
    }
    for profile in ["debug", "release"] {
        for suffix in [
            "", ".exe", ".wasm", ".o", ".obj", ".ll", ".debug", ".pdb", ".dSYM",
        ] {
            let path = target.join(profile).join(format!("{name}{suffix}"));
            // Cargo's own `deps` is not the output of a package named `deps`.
            if suffix == ".dSYM" || !is_directory(&path) {
                found.push(path);
            }
        }
    }
    found
}

fn is_directory(path: &Path) -> bool {
    path.symlink_metadata().is_ok_and(|meta| meta.is_dir())
}

/// Bytes below `path`, without following symbolic links.
fn size(path: &Path) -> u64 {
    let Ok(meta) = path.symlink_metadata() else {
        return 0;
    };
    if !meta.is_dir() {
        return meta.len();
    }
    std::fs::read_dir(path)
        .into_iter()
        .flatten()
        .flatten()
        .map(|entry| size(&entry.path()))
        .sum()
}

#[expect(
    clippy::cast_precision_loss,
    reason = "a size shown with one decimal place"
)]
fn human_size(bytes: u64) -> String {
    let mut value = bytes as f64;
    for unit in ["B", "KiB", "MiB"] {
        if value < 1024.0 {
            return if unit == "B" {
                format!("{bytes} B")
            } else {
                format!("{value:.1} {unit}")
            };
        }
        value /= 1024.0;
    }
    format!("{value:.1} GiB")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cargo_directories_named_like_the_package_stay() {
        let root = tempfile::tempdir().unwrap();
        let write = |path: &str, text: &str| {
            let path = root.path().join(path);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        };
        write("Cargo.toml", "");
        write(
            "hew.toml",
            "[package]\nname = \"acme.deps\"\nversion = \"0.1.0\"\nedition = \"2026\"\n",
        );
        write("target/debug/deps/library.rlib", "");
        write("target/debug/deps.o", "");
        assert_eq!(
            outputs(root.path(), false),
            [root.path().join("target/debug/deps.o")]
        );
    }
}
