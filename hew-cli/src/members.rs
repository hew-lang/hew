//! `-p/--package` and `--workspace`: which workspace members a command works on.

use std::path::{Path, PathBuf};

use hew_pkg::workspace::{self, Workspace, WorkspaceError};

use crate::failure::{Failure, Kind};

/// The members a command works on when it names none itself.
#[derive(Debug, Clone, Default, clap::Args)]
pub struct MemberArgs {
    /// Work on this member of the enclosing workspace, by package name.
    /// Repeatable.
    #[arg(long = "package", short = 'p', value_name = "NAME")]
    pub package: Vec<String>,
    /// Work on every member of the enclosing workspace.
    #[arg(long, conflicts_with = "package")]
    pub workspace: bool,
}

impl MemberArgs {
    pub fn is_empty(&self) -> bool {
        self.package.is_empty() && !self.workspace
    }

    /// The selected members' directories, sorted by package name, or `None`
    /// when neither flag is given. `input` is the path the command was
    /// pointed at, which a member selection replaces.
    pub fn select(&self, input: Option<&Path>) -> Result<Option<Vec<PathBuf>>, Failure> {
        if self.is_empty() {
            return Ok(None);
        }
        if let Some(input) = input {
            return Err(Failure::new(
                Kind::Usage,
                format!(
                    "`{}` cannot be combined with --package or --workspace",
                    input.display()
                ),
            ));
        }
        let workspace = enclosing()?;
        if self.workspace {
            return Ok(Some(workspace.members.into_iter().map(|m| m.dir).collect()));
        }
        let mut selected = Vec::new();
        for name in &self.package {
            let Some(member) = workspace.member(name) else {
                let names: Vec<_> = workspace
                    .members
                    .iter()
                    .map(hew_pkg::workspace::Member::name)
                    .collect();
                return Err(Failure::new(
                    Kind::PackageNotFound,
                    format!("no package `{name}` in {}", workspace.root.display()),
                )
                .help(format!("members: {}", names.join(", "))));
            };
            if !selected.contains(&member.dir) {
                selected.push(member.dir.clone());
            }
        }
        Ok(Some(selected))
    }
}

/// The workspace around the current directory. A package outside any
/// workspace is a workspace of its own.
pub(crate) fn enclosing() -> Result<Workspace, Failure> {
    let cwd = std::env::current_dir().map_err(|error| {
        Failure::new(
            Kind::File,
            format!("cannot read the current directory: {error}"),
        )
    })?;
    around(&cwd)?.ok_or_else(|| {
        Failure::new(
            Kind::NoManifest,
            format!("no hew.toml in {} or any parent directory", cwd.display()),
        )
    })
}

/// The workspace around `directory`, or `None` outside any package. A package
/// that an enclosing workspace does not list is a workspace of its own.
pub(crate) fn around(directory: &Path) -> Result<Option<Workspace>, Failure> {
    let Some(package) = hew_pkg::project::find_package_root(directory) else {
        return Ok(None);
    };
    let workspace = if workspace::find_root(directory).as_ref() == Some(&package) {
        workspace::load(&package)
    } else {
        workspace::find_enclosing(&package)
            .and_then(|found| found.map_or_else(|| Workspace::single(&package), Ok))
    };
    workspace.map(Some).map_err(|error| broken(&error))
}

fn broken(error: &WorkspaceError) -> Failure {
    Failure::new(Kind::Manifest, error)
}

/// Run `command` for each directory and return the most severe exit status,
/// so one failing member does not hide the others.
pub(crate) fn each(directories: &[PathBuf], mut command: impl FnMut(&Path) -> i32) -> i32 {
    directories
        .iter()
        .map(|dir| command(dir))
        .max()
        .unwrap_or(0)
}
