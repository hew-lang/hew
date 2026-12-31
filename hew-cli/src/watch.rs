//! `--watch`: rerun a command whenever a Hew source it reads changes.

use std::collections::BTreeMap;
use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::sync::mpsc;
use std::time::{Duration, SystemTime};

use notify::{RecursiveMode, Watcher, WatcherKind};

use crate::diagnostic;
use crate::process::{ProgramEnd, WatchedRunner};

const DIM: &str = "\x1b[2m";
const RESET: &str = "\x1b[0m";

/// How long to wait for a burst of file events, such as an editor's save,
/// to finish before rerunning.
const SETTLE: Duration = Duration::from_millis(100);

struct WatchPalette {
    dim: &'static str,
    reset: &'static str,
}

fn watch_palette_for(use_ansi: bool) -> WatchPalette {
    if use_ansi {
        WatchPalette {
            dim: DIM,
            reset: RESET,
        }
    } else {
        WatchPalette { dim: "", reset: "" }
    }
}

fn watch_palette() -> WatchPalette {
    watch_palette_for(diagnostic::use_ansi_diagnostics())
}

/// This invocation's arguments without `--watch`, so each rerun is the
/// same command run once. Arguments after `--` belong to the program and
/// are kept as written.
fn arguments_without_watch() -> Vec<OsString> {
    without_watch(std::env::args_os().skip(1))
}

fn without_watch(arguments: impl IntoIterator<Item = OsString>) -> Vec<OsString> {
    let mut program_arguments = false;
    arguments
        .into_iter()
        .filter(|arg| {
            program_arguments |= arg == "--";
            program_arguments || arg != "--watch"
        })
        .collect()
}

/// The directories that hold what `input` compiles: its package, or the
/// directory of a loose file, and the local packages that it depends on.
pub fn roots(input: Option<&Path>) -> Vec<PathBuf> {
    let directory = match input {
        Some(path) if path.is_dir() => path,
        Some(path) => path
            .parent()
            .filter(|parent| !parent.as_os_str().is_empty())
            .unwrap_or_else(|| Path::new(".")),
        None => Path::new("."),
    };
    let package = std::path::absolute(directory)
        .ok()
        .and_then(|directory| hew_pkg::project::find_package_root(&directory));
    // A workspace root is a package root whose sources are its members'.
    with_local_dependencies(vec![package.unwrap_or_else(|| directory.to_path_buf())])
}

/// `directories` and the local packages that the packages there depend on.
pub fn with_local_dependencies(mut directories: Vec<PathBuf>) -> Vec<PathBuf> {
    for package in directories.clone() {
        for dependency in hew_pkg::workspace::local_dependencies(&package) {
            if !directories
                .iter()
                .any(|known| hew_compile::paths_name_same_file(known, &dependency))
            {
                directories.push(dependency);
            }
        }
    }
    directories
}

/// What tells one save of a file from the next.
#[derive(Debug, PartialEq, Eq)]
pub(crate) struct Stamp {
    pub(crate) modified: SystemTime,
    pub(crate) length: u64,
    /// Editors save by renaming another file over this one. Zero where the
    /// platform does not name files this way.
    pub(crate) inode: u64,
}

impl Stamp {
    pub(crate) fn of(metadata: &std::fs::Metadata) -> Option<Self> {
        Some(Self {
            modified: metadata.modified().ok()?,
            length: metadata.len(),
            #[cfg(unix)]
            inode: std::os::unix::fs::MetadataExt::ino(metadata),
            #[cfg(not(unix))]
            inode: 0,
        })
    }
}

/// The directories below the followed roots, and the sources in them. Only
/// sources have a stamp.
type Sources = BTreeMap<PathBuf, Option<Stamp>>;

/// Add `root` and the Hew sources and manifests below it to `sources`,
/// ignoring build output and VCS metadata. `include_markdown` also takes `.md`
/// files, which `hew test --doc` reads.
fn scan(root: &Path, recursive: bool, include_markdown: bool, sources: &mut Sources) {
    let entries = walkdir::WalkDir::new(root)
        .follow_links(false)
        .max_depth(if recursive { usize::MAX } else { 1 })
        .into_iter()
        // The root itself may be a directory called `target`.
        .filter_entry(|entry| {
            entry.depth() == 0 || !entry.file_type().is_dir() || !is_ignored(entry.file_name())
        });
    // An entry that goes away during the walk is simply not there.
    for entry in entries.flatten() {
        let path = entry.path();
        if entry.file_type().is_dir() {
            if recursive || entry.depth() == 0 {
                sources.entry(path.to_path_buf()).or_insert(None);
            }
        } else if entry.file_type().is_file() && is_source(path, include_markdown) {
            if let Some(stamp) = entry
                .metadata()
                .ok()
                .and_then(|metadata| Stamp::of(&metadata))
            {
                sources.insert(path.to_path_buf(), Some(stamp));
            }
        }
    }
}

/// The sources that were added, saved or removed between two scans.
fn differences(before: &Sources, after: &Sources) -> Vec<PathBuf> {
    let saved = after
        .iter()
        .filter(|(path, stamp)| stamp.is_some() && before.get(*path) != Some(*stamp));
    let gone = before
        .iter()
        .filter(|(path, stamp)| stamp.is_some() && !after.contains_key(*path));
    saved.chain(gone).map(|(path, _)| path.clone()).collect()
}

/// Whether notify's backend here is `kqueue`. Given a directory to watch, it
/// also watches what appears in it, `target` and everything below included, so
/// it is given only sources and the directories are looked at instead.
fn uses_kqueue() -> bool {
    notify::RecommendedWatcher::kind() == WatcherKind::Kqueue
}

/// Watches the Hew sources below some directories.
///
/// A file event only says to look again: what changed is read from the files.
/// Backends differ in what they report, and `kqueue` watches the file it
/// opened rather than the name, so a save that renames a new file over a source
/// leaves the new one unwatched. Each source and directory is therefore
/// watched by itself, never a whole tree, and watched afresh after a change.
struct SourceWatcher {
    events: mpsc::Sender<()>,
    received: mpsc::Receiver<()>,
    watcher: Option<notify::RecommendedWatcher>,
    roots: Vec<(PathBuf, bool)>,
    sources: Sources,
    /// The times of the directories in `sources` at the last scan, which only
    /// `kqueue` needs.
    directory_times: Vec<Option<SystemTime>>,
    include_markdown: bool,
    /// The files may differ from `sources`.
    stale: bool,
}

impl SourceWatcher {
    fn new(include_markdown: bool) -> Self {
        let (events, received) = mpsc::channel();
        Self {
            events,
            received,
            watcher: None,
            roots: Vec::new(),
            sources: Sources::new(),
            directory_times: Vec::new(),
            include_markdown,
            stale: false,
        }
    }

    /// Follow every directory in `roots`, with its subdirectories when
    /// `recursive`. One that cannot be read is reported and left out, unless
    /// there is no other.
    fn follow(&mut self, roots: &[PathBuf], recursive: bool) {
        for root in roots {
            let readable = root
                .canonicalize()
                .and_then(|root| std::fs::read_dir(&root).map(|_| root));
            match readable {
                Ok(root) => {
                    let root = (root, recursive);
                    if !self.roots.contains(&root) {
                        let mut found = Sources::new();
                        scan(&root.0, recursive, self.include_markdown, &mut found);
                        for (path, stamp) in found {
                            self.sources.entry(path).or_insert(stamp);
                        }
                        self.roots.push(root);
                    }
                }
                Err(error) => {
                    let problem = format!("cannot watch {}: {error}", root.display());
                    if self.roots.is_empty() {
                        crate::failure::exit(crate::failure::Kind::File, problem);
                    }
                    report_rerun(&problem);
                }
            }
        }
        self.arm();
    }

    /// Replace the watches with ones on what `sources` now names.
    fn arm(&mut self) {
        let events = self.events.clone();
        let mut watcher =
            notify::recommended_watcher(move |event: notify::Result<notify::Event>| {
                // Linux reports each open, those of the scan among them.
                if !event.is_ok_and(|event| event.kind.is_access()) {
                    let _ = events.send(());
                }
            })
            .unwrap_or_else(|error| {
                crate::failure::exit(
                    crate::failure::Kind::File,
                    format!("cannot create file watcher: {error}"),
                );
            });
        let mut paths = watcher.paths_mut();
        for (path, stamp) in &self.sources {
            if stamp.is_none() && uses_kqueue() {
                continue;
            }
            if let Err(error) = paths.add(path, RecursiveMode::NonRecursive) {
                // One that has gone since the scan shows in the next.
                if path.exists() {
                    report_rerun(&format!("cannot watch {}: {error}", path.display()));
                }
            }
        }
        if let Err(error) = paths.commit() {
            report_rerun(&format!("cannot watch for changes: {error}"));
        }
        self.watcher = Some(watcher);
        // A save made before the new watches took hold raised no event.
        self.stale = true;
    }

    fn times_of_directories(&self) -> Vec<Option<SystemTime>> {
        self.sources
            .iter()
            .filter(|(_, stamp)| stamp.is_none())
            .map(|(path, _)| path.metadata().and_then(|found| found.modified()).ok())
            .collect()
    }

    /// Whether a file may have come or gone in a directory since the last scan.
    /// A time less than a second old may not tell two changes apart.
    fn directories_moved(&self) -> bool {
        let times = self.times_of_directories();
        times != self.directory_times
            || times
                .iter()
                .flatten()
                .any(|time| time.elapsed().is_ok_and(|age| age < Duration::from_secs(1)))
    }

    /// Wait up to `SETTLE` for a file event. Once a burst of them is over,
    /// return the sources that changed, as canonical paths.
    fn changes(&mut self) -> Vec<PathBuf> {
        // `self.events` keeps the channel open, so an error is a timeout.
        if self.received.recv_timeout(SETTLE).is_ok() {
            self.stale = true;
            return Vec::new();
        }
        if !std::mem::take(&mut self.stale) {
            // Left to settle until the next call, as an event is.
            self.stale = uses_kqueue() && self.directories_moved();
            return Vec::new();
        }
        if uses_kqueue() {
            // Read before the scan, so a later change still shows.
            self.directory_times = self.times_of_directories();
        }
        let mut sources = Sources::new();
        for (root, recursive) in &self.roots {
            scan(root, *recursive, self.include_markdown, &mut sources);
        }
        let changed = differences(&self.sources, &sources);
        // A new directory is watched even before it holds a source.
        if !sources.keys().eq(self.sources.keys()) || !changed.is_empty() {
            self.sources = sources;
            self.arm();
        }
        changed.iter().map(real_path).collect()
    }
}

/// `hew check|build|run --watch`: run the command once, then again after
/// every change to a Hew source or manifest in the directories that `roots`
/// gives, which a changed manifest can add to. A program still running from
/// `hew run` is stopped before the next run starts. An interrupt is that
/// program's to answer, and the watch ends as it does.
pub fn rerun_on_change(roots: impl Fn() -> Vec<PathBuf>, runs_program: bool) {
    let arguments = arguments_without_watch();
    let mut watcher = SourceWatcher::new(false);
    watcher.follow(&roots(), true);

    let palette = watch_palette();
    let _interrupts = crate::process::BuildInterrupts::arm();
    let mut child = spawn_child(&arguments, runs_program);
    emit_watch_ready(&palette);
    loop {
        // Reap completed runs and release their markers even if the next
        // edit never arrives.
        child = child.and_then(still_running);
        if child.is_none() {
            if let Some(end) = crate::process::take_pending_interrupt() {
                crate::process::exit_as_program(end);
            }
        }
        let changed = watcher.changes();
        if let Some(path) = changed.first() {
            emit_changed_file(path, &palette);
            stop_child(child);
            if changed.iter().any(|path| is_manifest(path)) {
                watcher.follow(&roots(), true);
            }
            child = spawn_child(&arguments, runs_program);
            emit_watch_ready(&palette);
        }
    }
}

// A private marker leaves stdin available to interactive programs. Removing
// it asks the runner to reap its own program and drop its build directory,
// including on platforms without parent-death signals.
pub(crate) const RUN_MARKER: &str = "HEW_INTERNAL_WATCH_RUN";

struct WatchedChild {
    runner: WatchedRunner,
    marker: Option<tempfile::TempPath>,
    /// A request asked it to end.
    asked_to_end: bool,
}

/// `child`, unless it has ended. Pending requests are passed on to it. One
/// that asks it to end also ends the watch, once the child has ended its own
/// way; a program that carries on instead is still watched. A runner that a
/// request for a report ended was still compiling, and ends the watch too.
fn still_running(mut child: WatchedChild) -> Option<WatchedChild> {
    match child.runner.relay_requests() {
        Ok(asked) => child.asked_to_end |= asked,
        Err(error) => {
            stop_child(Some(child));
            crate::failure::exit(crate::failure::Kind::Command, error);
        }
    }
    let Ok(Some(status)) = child.runner.try_wait() else {
        return Some(child);
    };
    let ends_watch = child.asked_to_end || WatchedRunner::ended_by_report_request(status);
    drop(child);
    if ends_watch {
        crate::process::exit_as_program(ProgramEnd::of(status));
    }
    None
}

fn stop_child(child: Option<WatchedChild>) {
    let Some(WatchedChild {
        mut runner, marker, ..
    }) = child
    else {
        return;
    };
    // Without a marker, dropping the runner ends its process tree.
    let Some(marker) = marker else { return };
    if let Err(error) = marker.close().and_then(|()| runner.wait()) {
        crate::failure::exit(
            crate::failure::Kind::Command,
            format!("cannot stop watched command: {error}"),
        );
    }
}

fn spawn_child(arguments: &[OsString], runs_program: bool) -> Option<WatchedChild> {
    let spawn = || -> Result<WatchedChild, String> {
        let executable = std::env::current_exe().map_err(|error| error.to_string())?;
        let mut command = std::process::Command::new(executable);
        command.args(arguments);
        // The arguments still hold any `-C`, which starts from there.
        if let Some(directory) = crate::router::starting_directory() {
            command.current_dir(directory);
        }
        let marker = if runs_program {
            let marker = tempfile::NamedTempFile::new()
                .map_err(|error| error.to_string())?
                .into_temp_path();
            command.env(RUN_MARKER, &marker);
            Some(marker)
        } else {
            None
        };
        Ok(WatchedChild {
            runner: WatchedRunner::spawn(&mut command)?,
            marker,
            asked_to_end: false,
        })
    };
    spawn()
        .map_err(|error| report_rerun(&format!("cannot rerun: {error}")))
        .ok()
}

fn report_rerun(message: &str) {
    crate::failure::report(&crate::failure::Failure::new(
        crate::failure::Kind::Command,
        message,
    ));
}

fn is_manifest(path: &Path) -> bool {
    path.file_name()
        .is_some_and(|name| name == hew_pkg::project::MANIFEST_FILE)
}

/// Build output and VCS metadata, whose sources are not the project's.
fn is_ignored(directory: &std::ffi::OsStr) -> bool {
    matches!(directory.to_str(), Some("target" | ".git" | ".hew"))
}

/// Whether `path` names a Hew source or manifest. `include_markdown` also
/// takes `.md` files, which `hew test --doc` reads.
fn is_source(path: &Path, include_markdown: bool) -> bool {
    is_manifest(path)
        || path
            .extension()
            .is_some_and(|extension| extension == "hew" || (include_markdown && extension == "md"))
}

/// Whether `path` is a Hew source or manifest of the project in `roots`.
#[cfg(unix)]
pub(crate) fn is_project_source(path: &Path, roots: &[PathBuf]) -> bool {
    let path = real_path(path);
    // Only the part below a root says what the file is: the project itself
    // may live in a directory called `target`.
    let below_root = roots
        .iter()
        .filter_map(|root| path.strip_prefix(real_path(root)).ok())
        .min_by_key(|below| below.components().count())
        .unwrap_or(&path);
    is_source(&path, false)
        && !below_root
            .components()
            .any(|component| is_ignored(component.as_os_str()))
}

/// `path` without symbolic links. A local dependency is linked into
/// `.hew/packages`, and a change to it may be reported through that link.
/// The file itself may be gone, so its directory answers for it.
fn real_path(path: impl AsRef<Path>) -> PathBuf {
    let path = path.as_ref();
    path.canonicalize()
        .or_else(|error| match (path.parent(), path.file_name()) {
            (Some(directory), Some(name)) => directory.canonicalize().map(|dir| dir.join(name)),
            _ => Err(error),
        })
        .unwrap_or_else(|_| path.to_path_buf())
}

/// Reuse the watcher for isolated `hew test` child runs. A child may fail a
/// test without ending the watch loop; each changed file gets its own rerun.
#[allow(
    clippy::too_many_lines,
    reason = "one watch loop owns filesystem events, process replacement, and test selection"
)]
pub fn cmd_test_watch(args: &crate::args::TestArgs) {
    let members = args
        .members
        .select(args.paths.first().map(PathBuf::as_path))
        .unwrap_or_else(|failure| crate::failure::exit_with(&failure));
    let selections = match &members {
        Some(members) => members.clone(),
        None if args.paths.is_empty() => vec![PathBuf::from(".")],
        None => args.paths.clone(),
    };
    let selected = selections
        .iter()
        .map(|selection| {
            let spelling = selection.to_string_lossy();
            let file = spelling
                .rsplit_once("::")
                .map_or(spelling.as_ref(), |(file, _)| file);
            let path = Path::new(file)
                .canonicalize()
                .unwrap_or_else(|_| PathBuf::from(file));
            (path.clone(), path.is_dir(), selection.clone())
        })
        .collect::<Vec<_>>();
    let original = arguments_without_watch();
    // The sources are followed before the first run, so an edit made while it
    // runs is not lost.
    let mut watcher = SourceWatcher::new(args.doc);
    for (path, is_dir, _) in &selected {
        let directory = if *is_dir {
            path.as_path()
        } else {
            path.parent().unwrap_or_else(|| Path::new("."))
        };
        watcher.follow(&[directory.to_path_buf()], *is_dir);
    }

    let directories = selected
        .iter()
        .filter(|(_, is_dir, _)| *is_dir)
        .map(|(path, _, _)| path.clone())
        .collect::<Vec<_>>();
    let packages = selected
        .iter()
        .filter_map(|(path, _, _)| hew_pkg::project::find_package_root(path))
        .collect::<Vec<_>>();
    let mut dependencies = with_local_dependencies(packages.clone());
    dependencies.retain(|dependency| {
        !packages.contains(dependency)
            && !directories
                .iter()
                .any(|directory| dependency.starts_with(directory))
    });
    watcher.follow(&dependencies, true);

    let _interrupts = crate::process::BuildInterrupts::arm_for_tests();
    run_test_child(&original);
    emit_watch_ready(&watch_palette());
    loop {
        if let Some(end) = crate::process::take_pending_interrupt() {
            crate::process::exit_as_program(end);
        }
        let in_dependency = |path: &Path| dependencies.iter().any(|root| path.starts_with(root));
        let Some(changed) = watcher.changes().into_iter().find(|path| {
            in_dependency(path)
                || selected.iter().any(|(selection, is_dir, _)| {
                    if *is_dir {
                        path.starts_with(selection)
                    } else {
                        path.as_path() == selection.as_path() || path.parent() == selection.parent()
                    }
                })
        }) else {
            continue;
        };
        emit_changed_file(&changed, &watch_palette());
        let focused = members.is_none()
            && !in_dependency(&changed)
            && changed.is_file()
            && (changed
                .file_stem()
                .is_some_and(|stem| stem.to_string_lossy().ends_with("_test"))
                || (args.doc && changed.extension().is_some_and(|ext| ext == "md")))
            && selected
                .iter()
                .any(|(path, is_dir, _)| *is_dir || path == &changed);
        if !focused {
            // A helper, production peer, or deletion can affect any selected
            // test, so refresh discovery and rerun the full selection.
            run_test_child(&original);
            emit_watch_ready(&watch_palette());
            continue;
        }
        let mut invocation = original.clone();
        for selection in &args.paths {
            if let Some(position) = invocation
                .iter()
                .position(|argument| argument == selection.as_os_str())
            {
                invocation.remove(position);
            }
        }
        let exact = selected.iter().find_map(|(path, is_dir, spelling)| {
            (!*is_dir && path == &changed && spelling.to_string_lossy().contains("::"))
                .then(|| spelling.as_os_str().to_os_string())
        });
        invocation.push(exact.unwrap_or_else(|| changed.as_os_str().to_os_string()));
        run_test_child(&invocation);
        emit_watch_ready(&watch_palette());
    }
}

/// Run the tests once and wait for them. An interrupt ends them and the watch.
fn run_test_child(args: &[OsString]) {
    let mut child = spawn_child(args, false);
    while let Some(running) = child.and_then(still_running) {
        child = Some(running);
        std::thread::sleep(Duration::from_millis(10));
    }
}

fn emit_watch_ready(palette: &WatchPalette) {
    eprintln!(
        "{dim}\nWatching for changes...{reset}",
        dim = palette.dim,
        reset = palette.reset
    );
}

fn emit_changed_file(changed: &Path, palette: &WatchPalette) {
    eprintln!(
        "\n{dim}Changed: {changed}{reset}",
        changed = crate::display_relative_to_cwd(changed).display(),
        dim = palette.dim,
        reset = palette.reset
    );
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn plain_watch_palette_removes_escape_sequences() {
        let palette = watch_palette_for(false);
        let changed = format!("{}Changed: main.hew{}", palette.dim, palette.reset);
        assert_eq!(changed, "Changed: main.hew");
    }

    #[test]
    fn rerun_drops_watch_but_keeps_program_arguments() {
        let arguments = ["run", "--watch", "main.hew", "--", "--watch"].map(OsString::from);
        assert_eq!(
            without_watch(arguments),
            ["run", "main.hew", "--", "--watch"].map(OsString::from)
        );
    }

    #[test]
    fn only_hew_sources_outside_build_output_trigger_a_rerun() {
        let directory = tempfile::tempdir().unwrap();
        // The project itself may live in a directory called `target`.
        let root = directory.path().join("target");
        let changed = |recursive, markdown, names: &[&str]| {
            let mut before = Sources::new();
            scan(&root, recursive, markdown, &mut before);
            for name in names {
                let path = root.join(name);
                std::fs::create_dir_all(path.parent().unwrap()).unwrap();
                let text = std::fs::read_to_string(&path).unwrap_or_default();
                std::fs::write(path, text + "x").unwrap();
            }
            let mut after = Sources::new();
            scan(&root, recursive, markdown, &mut after);
            differences(&before, &after)
        };
        let below = |names: &[&str]| names.iter().map(|name| root.join(name)).collect::<Vec<_>>();
        std::fs::create_dir(&root).unwrap();
        let sources = ["hew.toml", "main.hew", "src/lib.hew"];
        assert_eq!(changed(true, false, &sources), below(&sources));
        let ignored = ["README.md", "target/x.hew", ".hew/packages/a/a.hew"];
        assert_eq!(changed(true, false, &ignored), below(&[]));
        assert_eq!(changed(true, true, &["README.md"]), below(&["README.md"]));
        assert_eq!(
            changed(false, false, &["main.hew", "src/lib.hew"]),
            below(&["main.hew"])
        );
    }

    #[cfg(unix)]
    #[test]
    fn symlinks_inside_watched_root_are_not_followed() {
        let directory = tempfile::tempdir().unwrap();
        let watched = directory.path().join("project");
        let outside = directory.path().join("outside");
        std::fs::create_dir_all(&watched).unwrap();
        std::fs::create_dir_all(&outside).unwrap();
        std::fs::write(watched.join("main.hew"), "fn main() {}\n").unwrap();
        std::fs::write(outside.join("secret.hew"), "fn secret() {}\n").unwrap();
        std::os::unix::fs::symlink(&outside, watched.join("escape_dir")).unwrap();
        std::os::unix::fs::symlink(outside.join("secret.hew"), watched.join("escape.hew")).unwrap();

        let mut sources = Sources::new();
        scan(&watched, true, false, &mut sources);
        assert!(sources.contains_key(&watched.join("main.hew")));
        assert!(!sources.contains_key(&watched.join("escape_dir")));
        assert!(!sources.contains_key(&watched.join("escape_dir/secret.hew")));
        assert!(!sources.contains_key(&watched.join("escape.hew")));
    }
}
