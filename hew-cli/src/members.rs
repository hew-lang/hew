//! `-p/--package` and `--workspace`: which workspace members a command works on.

use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::mpsc;

use hew_compile::command::{self, Console, Invocation};
use hew_pkg::workspace::{self, Workspace, WorkspaceError};

use crate::failure::{self, Failure, Kind};
use crate::{diagnostic, diagnostic_json};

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

/// Which packages a command without a member selection works on.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Scope {
    /// Every one, such as for `hew build`.
    Every,
    /// The one that is a program, such as for `hew run`.
    Program,
}

impl MemberArgs {
    /// Like [`select`](Self::select), but a workspace root stands for its
    /// members: `scope` says whether for each or for its only program.
    pub fn select_in(
        &self,
        input: Option<&Path>,
        scope: Scope,
    ) -> Result<Option<Vec<PathBuf>>, Failure> {
        if !self.is_empty() {
            return self.select(input);
        }
        let Some(workspace) = workspace_at(input)? else {
            return Ok(None);
        };
        let root = workspace.root;
        let mut members = workspace.members;
        // Below the root, a directory stands for the members it holds.
        if let Some(directory) = input.and_then(|input| input.canonicalize().ok()) {
            members.retain(|member| member.dir.starts_with(&directory));
        }
        if members.is_empty() {
            return Err(Failure::new(
                Kind::NoManifest,
                format!(
                    "no member of the workspace {} is in {}",
                    root.display(),
                    input.unwrap_or(&root).display()
                ),
            ));
        }
        if scope == Scope::Program {
            members.retain(|member| starts_program(&member.dir));
            if members.len() != 1 {
                return Err(ambiguous_program(&root, &members));
            }
        }
        Ok(Some(members.into_iter().map(|member| member.dir).collect()))
    }
}

/// The workspace whose root manifest is the nearest one to `input`, or to the
/// current directory.
fn workspace_at(input: Option<&Path>) -> Result<Option<Workspace>, Failure> {
    if input.is_some_and(|input| !input.is_dir()) {
        return Ok(None);
    }
    let directory = input
        .unwrap_or(Path::new("."))
        .canonicalize()
        .map_err(|error| Failure::new(Kind::File, error))?;
    let Some(root) = hew_pkg::project::find_package_root(&directory) else {
        return Ok(None);
    };
    if workspace::find_root(&root).as_ref() != Some(&root) {
        return Ok(None);
    }
    workspace::load(&root)
        .map(Some)
        .map_err(|error| broken(&error))
}

fn ambiguous_program(root: &Path, programs: &[workspace::Member]) -> Failure {
    if programs.is_empty() {
        return Failure::new(
            Kind::Usage,
            format!("no member of the workspace {} has a `main`", root.display()),
        );
    }
    let failure = Failure::new(
        Kind::Usage,
        format!(
            "the workspace {} has {} programs; choose one",
            root.display(),
            programs.len()
        ),
    );
    programs.iter().fold(failure, |failure, program| {
        failure.help(format!("`-p {}`", program.name()))
    })
}

/// Whether the package at `root` has an entry file with a `main`. `None` when
/// it has no entry file to look at.
pub(crate) fn has_main(root: &Path) -> Option<bool> {
    let package = hew_pkg::project::resolve_package(root).ok()?;
    let source = std::fs::read_to_string(package.entry_path()).ok()?;
    let items = hew_parser::parse(&source).program.items;
    Some(items.iter().any(|(item, _)| {
        matches!(item, hew_parser::ast::Item::Function(function) if function.name.name.as_str() == "main")
    }))
}

fn starts_program(root: &Path) -> bool {
    has_main(root) == Some(true)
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

/// Run `command` for each directory, several at once, and return the most
/// severe exit status, so one failing member does not hide the others. What
/// the members print appears in the order of `directories`.
pub(crate) fn each(directories: &[PathBuf], command: impl Fn(&Path) -> i32 + Sync) -> i32 {
    if let [directory] = directories {
        return command(directory);
    }
    // A command in a batch shares its cores with others and may not print yet.
    let contained = command::contained();
    let jobs = if contained {
        1
    } else {
        std::thread::available_parallelism().map_or(1, usize::from)
    };
    let format = diagnostic_json::output_format();
    let invocation = Invocation {
        args: command::args(),
        json: hew_pkg::failure::json(),
        colour: diagnostic::use_ansi_diagnostics(),
    };
    let run = |directory: &Path, console: &Console| {
        diagnostic_json::set_output_format(format);
        let ended = command::run_on(console, invocation.clone(), || command(directory));
        (ended, diagnostic_json::take_json_diagnostics_vec())
    };
    let next = AtomicUsize::new(0);
    let (members, results): (Vec<_>, Vec<_>) = directories
        .iter()
        .map(|directory| {
            let (ended, result) = mpsc::sync_channel(1);
            ((directory, Console::default(), ended), result)
        })
        .unzip();
    std::thread::scope(|scope| {
        for _ in 0..jobs.min(members.len()) {
            std::thread::Builder::new()
                .name("hew-member".into())
                .stack_size(crate::COMPILER_STACK_SIZE)
                .spawn_scoped(scope, || {
                    while let Some((directory, console, ended)) =
                        members.get(next.fetch_add(1, Ordering::Relaxed))
                    {
                        // The receivers outlive the threads.
                        let _ = ended.send(run(directory, console));
                    }
                })
                .unwrap_or_else(|error| {
                    failure::exit(
                        Kind::Command,
                        format!("cannot start a compiler thread: {error}"),
                    )
                });
        }
        let mut worst = 0;
        for ((_, console, _), result) in members.iter().zip(&results) {
            if !contained {
                console.go_live();
            }
            let (ended, diagnostics) = result.recv().expect("every member sends its result");
            let (stdout, stderr) = console.take();
            hew_compile::out!("{stdout}");
            hew_compile::err!("{stderr}");
            diagnostic_json::extend_json_diagnostics(diagnostics);
            worst = worst.max(ended.unwrap_or_else(|panic| std::panic::resume_unwind(panic)));
        }
        worst
    })
}
