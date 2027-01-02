//! Input resolution shared by `hew build`, `hew run`, and `hew check`.
//!
//! Each of those commands accepts three forms: an explicit `.hew` file, a
//! directory, or nothing at all. The last two are package forms — the manifest
//! names the entry point, so the CLI resolves them here, through the single
//! `hew-pkg` authority, before any path reaches the compiler. A directory is
//! therefore never read as source.

use std::path::{Path, PathBuf};

use hew_pkg::cli::DependencyPolicy;
use hew_pkg::project::{self, ResolveError, ResolvedPackage};

use crate::failure::{Failure, Kind};

/// What the command was pointed at.
#[derive(Debug)]
pub enum Input {
    /// An explicit `.hew` source file, used verbatim.
    File(PathBuf),
    /// A package — resolved from a directory argument or the current directory.
    Package(Box<ResolvedPackage>),
}

impl Input {
    /// The source file to compile.
    pub fn source(&self) -> PathBuf {
        match self {
            Self::File(path) => path.clone(),
            Self::Package(pkg) => pkg.entry_path(),
        }
    }

    /// The resolved package, when the input named one.
    pub fn package(&self) -> Option<&ResolvedPackage> {
        match self {
            Self::File(_) => None,
            Self::Package(pkg) => Some(pkg),
        }
    }
}

/// Resolve the command's input argument.
///
/// `None` means the package enclosing the current directory; a directory means
/// the package rooted at or above it; anything else is taken as a source file.
///
/// # Errors
///
/// Returns [`Failure`] when the current directory is unavailable or the package
/// cannot be resolved.
///
/// Before that, the enclosing package gets the dependencies it is missing,
/// as `dependencies` allows, and its generated sources; `None` leaves the
/// installed packages alone.
pub fn resolve(
    input: Option<&Path>,
    dependencies: Option<DependencyPolicy>,
) -> Result<Input, Failure> {
    prepare(input, dependencies)?;
    match input {
        Some(path) if !path.is_dir() => Ok(Input::File(path.to_path_buf())),
        Some(dir) => resolve_package(dir),
        None => {
            let cwd = std::env::current_dir().map_err(|e| {
                Failure::new(
                    Kind::File,
                    format!("cannot read the current directory: {e}"),
                )
            })?;
            resolve_package(&cwd)
        }
    }
}

/// Refuse an input that is not there, which is a mistake on the command line.
pub fn require(input: &Path) -> Result<(), Failure> {
    std::fs::metadata(input).map(drop).map_err(|error| {
        Failure::new(
            Kind::Usage,
            format!("cannot read {}: {error}", input.display()),
        )
        .file(input.display())
    })
}

/// Install the missing dependencies of the package enclosing `input`, then run
/// its source generators, which may import them.
pub fn prepare(
    input: Option<&Path>,
    dependencies: Option<DependencyPolicy>,
) -> Result<(), Failure> {
    if let Some(path) = input {
        require(path)?;
    }
    let Some(root) =
        crate::generate::package_root(input).map_err(|error| Failure::new(Kind::File, error))?
    else {
        return Ok(());
    };
    if let Some(policy) = dependencies {
        install_missing(&root, policy)?;
    }
    crate::generate::prepare(&root).map_err(|error| Failure::new(Kind::Command, error))
}

/// Install what the package at `root` declares and lacks. A workspace root
/// that is not itself a package has nothing to install.
pub fn install_missing(root: &Path, policy: DependencyPolicy) -> Result<(), Failure> {
    let manifest = std::fs::read_to_string(root.join(project::MANIFEST_FILE))
        .map_err(|error| Failure::new(Kind::File, error))?;
    let is_package = manifest
        .parse::<toml::Table>()
        .map_or(true, |table| table.contains_key("package"));
    if !is_package {
        return Ok(());
    }
    // Prebuilt native archives are for the machine that links, whatever the
    // program targets, exactly as `hew pkg install` selects them.
    let host = crate::target::TargetSpec::from_requested(None)
        .map_err(|error| Failure::new(Kind::Toolchain, error))?;
    hew_pkg::cli::ensure_installed(root, policy, host.normalized_triple())
}

fn resolve_package(dir: &Path) -> Result<Input, Failure> {
    project::resolve_package(dir)
        .map(|pkg| Input::Package(Box::new(pkg)))
        .map_err(|error| {
            let kind = match error {
                ResolveError::NotADirectory(_) => Kind::Usage,
                ResolveError::NoManifest(_) => Kind::NoManifest,
                ResolveError::CurrentDirectory(_) => Kind::File,
                ResolveError::Manifest { .. } | ResolveError::MissingEntry { .. } => Kind::Manifest,
            };
            Failure::new(kind, error)
        })
}
