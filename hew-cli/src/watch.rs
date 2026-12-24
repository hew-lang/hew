//! `--watch`: rerun a command whenever a Hew source it reads changes.

use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::process::Child;
use std::sync::mpsc;
use std::time::Duration;

use notify::{EventKind, RecursiveMode, Watcher};

use crate::diagnostic;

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

/// `hew check|build|run --watch`: run the command once, then again after
/// every change to a `.hew` file under `input` (a file's directory, or the
/// current directory). A program still running from `hew run` is stopped
/// before the next run starts.
pub fn rerun_on_change(input: Option<&Path>, runs_program: bool) {
    let root = match input {
        Some(path) if path.is_file() => path
            .parent()
            .filter(|parent| !parent.as_os_str().is_empty())
            .map_or_else(|| PathBuf::from("."), Path::to_path_buf),
        Some(path) => path.to_path_buf(),
        None => PathBuf::from("."),
    };
    let arguments = arguments_without_watch();
    let (tx, rx) = mpsc::channel();
    let mut watcher = notify::recommended_watcher(move |result: notify::Result<notify::Event>| {
        if let Ok(event) = result {
            let _ = tx.send(event);
        }
    })
    .unwrap_or_else(|error| {
        crate::failure::exit(
            crate::failure::Kind::File,
            format!("cannot create file watcher: {error}"),
        );
    });
    watcher
        .watch(&root, RecursiveMode::Recursive)
        .unwrap_or_else(|error| {
            crate::failure::exit(
                crate::failure::Kind::File,
                format!("cannot watch {}: {error}", root.display()),
            );
        });

    let palette = watch_palette();
    let _interrupts = crate::process::BuildInterrupts::arm();
    let mut child = spawn_child(&arguments, runs_program);
    emit_watch_ready(&palette);
    let mut changed = None;
    loop {
        if let Some(end) = crate::process::take_pending_interrupt() {
            stop_child(child);
            crate::process::exit_as_program(end);
        }
        match rx.recv_timeout(SETTLE) {
            Ok(event) => {
                if changed.is_none() {
                    changed = relevant_change(&event, false);
                }
            }
            Err(mpsc::RecvTimeoutError::Disconnected) => break,
            Err(mpsc::RecvTimeoutError::Timeout) => {
                // Reap completed runs and release their markers even if the
                // next edit never arrives.
                if child
                    .as_mut()
                    .is_some_and(|running| matches!(running.runner.try_wait(), Ok(Some(_))))
                {
                    child = None;
                }
                if let Some(path) = changed.take() {
                    emit_changed_file(&path.display().to_string(), &palette);
                    stop_child(child);
                    child = spawn_child(&arguments, runs_program);
                    emit_watch_ready(&palette);
                }
            }
        }
    }
    stop_child(child);
}

// A private marker leaves stdin available to interactive programs. Removing
// it asks the runner to reap its own program and drop its build directory,
// including on platforms without parent-death signals.
pub(crate) const RUN_MARKER: &str = "HEW_INTERNAL_WATCH_RUN";

struct WatchedChild {
    runner: Child,
    marker: Option<tempfile::TempPath>,
}

fn stop_child(child: Option<WatchedChild>) {
    let Some(WatchedChild { mut runner, marker }) = child else {
        return;
    };
    let stop = match marker {
        Some(path) => path.close(),
        None => runner.kill(),
    };
    if let Err(error) = stop.and_then(|()| runner.wait()) {
        crate::failure::exit(
            crate::failure::Kind::Command,
            format!("cannot stop watched command: {error}"),
        );
    }
}

fn spawn_child(arguments: &[OsString], runs_program: bool) -> Option<WatchedChild> {
    let spawn = || -> std::io::Result<WatchedChild> {
        let mut command = std::process::Command::new(std::env::current_exe()?);
        command.args(arguments);
        // The arguments still hold any `-C`, which starts from there.
        if let Some(directory) = crate::router::starting_directory() {
            command.current_dir(directory);
        }
        let marker = if runs_program {
            let marker = tempfile::NamedTempFile::new()?.into_temp_path();
            command.env(RUN_MARKER, &marker);
            Some(marker)
        } else {
            None
        };
        Ok(WatchedChild {
            runner: command.spawn()?,
            marker,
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

/// The changed Hew source an event reports, ignoring build output and VCS
/// metadata. `include_markdown` also accepts `.md` files, which
/// `hew test --doc` reads.
pub(crate) fn relevant_change(event: &notify::Event, include_markdown: bool) -> Option<PathBuf> {
    if !matches!(
        event.kind,
        EventKind::Modify(_) | EventKind::Create(_) | EventKind::Remove(_)
    ) {
        return None;
    }
    event
        .paths
        .iter()
        .find(|path| {
            path.extension().is_some_and(|extension| {
                extension == "hew" || (include_markdown && extension == "md")
            }) && !path.components().any(|component| {
                matches!(
                    component.as_os_str().to_str(),
                    Some("target" | ".git" | ".hew")
                )
            })
        })
        .cloned()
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
    run_test_child(&original);
    emit_watch_ready(&watch_palette());

    let (tx, rx) = mpsc::channel();
    let mut watcher = notify::recommended_watcher(move |result: notify::Result<notify::Event>| {
        if let Ok(event) = result {
            let _ = tx.send(event);
        }
    })
    .unwrap_or_else(|error| {
        crate::failure::exit(
            crate::failure::Kind::File,
            format!("cannot create test watcher: {error}"),
        );
    });
    let mut watched_roots = std::collections::HashSet::new();
    for (path, is_dir, _) in &selected {
        let watch_path = if *is_dir {
            path.as_path()
        } else {
            path.parent().unwrap_or_else(|| Path::new("."))
        };
        if watched_roots.insert(watch_path.to_path_buf()) {
            watcher
                .watch(
                    watch_path,
                    if *is_dir {
                        RecursiveMode::Recursive
                    } else {
                        RecursiveMode::NonRecursive
                    },
                )
                .unwrap_or_else(|error| {
                    crate::failure::exit(
                        crate::failure::Kind::File,
                        format!("cannot watch {}: {error}", watch_path.display()),
                    );
                });
        }
    }

    while let Ok(event) = rx.recv() {
        let Some(changed) = relevant_change(&event, args.doc).filter(|path| {
            selected.iter().any(|(selection, is_dir, _)| {
                if *is_dir {
                    path.starts_with(selection)
                } else {
                    path.as_path() == selection.as_path() || path.parent() == selection.parent()
                }
            })
        }) else {
            continue;
        };
        while rx.recv_timeout(Duration::from_millis(100)).is_ok() {}
        emit_changed_file(&changed.display().to_string(), &watch_palette());
        let focused = members.is_none()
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

fn run_test_child(args: &[OsString]) {
    let executable = std::env::current_exe().unwrap_or_else(|error| {
        crate::failure::exit(
            crate::failure::Kind::File,
            format!("cannot locate hew for test watch: {error}"),
        );
    });
    let mut command = std::process::Command::new(executable);
    command.args(args);
    if let Some(directory) = crate::router::starting_directory() {
        command.current_dir(directory);
    }
    match command.status() {
        Ok(_) => {}
        Err(error) => report_rerun(&format!("cannot rerun tests: {error}")),
    }
}

fn emit_watch_ready(palette: &WatchPalette) {
    eprintln!(
        "{dim}\nWatching for changes...{reset}",
        dim = palette.dim,
        reset = palette.reset
    );
}

fn emit_changed_file(changed: &str, palette: &WatchPalette) {
    eprintln!(
        "\n{dim}Changed: {changed}{reset}",
        dim = palette.dim,
        reset = palette.reset
    );
}

#[cfg(test)]
mod tests {
    use super::*;

    fn event(kind: EventKind, path: &str) -> notify::Event {
        notify::Event::new(kind).add_path(PathBuf::from(path))
    }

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
        let modify = EventKind::Modify(notify::event::ModifyKind::Any);
        assert!(relevant_change(&event(modify, "src/main.hew"), false).is_some());
        assert!(relevant_change(&event(modify, "README.md"), false).is_none());
        assert!(relevant_change(&event(modify, "README.md"), true).is_some());
        assert!(relevant_change(&event(modify, "target/gen/x.hew"), false).is_none());
        assert!(relevant_change(&event(modify, ".hew/packages/a/a.hew"), false).is_none());
        let access = EventKind::Access(notify::event::AccessKind::Any);
        assert!(relevant_change(&event(access, "src/main.hew"), false).is_none());
    }
}
