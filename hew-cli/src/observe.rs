//! `hew observe <program>`: build a program, start it and follow it.

use std::cell::Cell;
use std::path::Path;
use std::process::Command;
use std::rc::Rc;

use hew_observe::engine::program::{Endpoint, Launch};
use hew_pkg::cli::DependencyPolicy;
use hew_pkg::project::{self, ResolveError};

use crate::{args, compile, members, package, process, resolve_run_target};

/// The name of the package around the current directory, if it has a program
/// to start. One whose manifest is broken counts, so that starting it says
/// what is wrong.
pub(crate) fn startable_package() -> Option<String> {
    let cwd = std::env::current_dir().ok()?;
    match project::resolve_package(&cwd) {
        Ok(package) => Some(package.manifest.package.name),
        Err(ResolveError::Manifest { path, .. }) => {
            Some(path.parent()?.file_name()?.to_string_lossy().into_owned())
        }
        Err(_) => None,
    }
}

/// Build and start `path`, or the selected or enclosing package as `hew run`
/// does, and show it until the person quits.
pub(crate) fn run(
    a: &args::ObserveArgs,
    path: Option<&Path>,
) -> Result<(), Box<dyn std::error::Error>> {
    // A build is no use to an observer that cannot draw.
    hew_observe::require_terminal()?;
    let selection = members::MemberArgs {
        package: a.package.iter().cloned().collect(),
        workspace: false,
    };
    let resolved = selection
        .select(path)
        .and_then(|members| {
            let member = members.and_then(|members| members.into_iter().next());
            package::resolve(
                member.as_deref().or(path),
                Some(DependencyPolicy::default()),
            )
        })
        .unwrap_or_else(|failure| crate::failure::exit_with(&failure));
    let name = match (resolved.package(), path) {
        (Some(package), _) => package.manifest.package.name.clone(),
        (None, Some(path)) => {
            let name = path.file_name().unwrap_or(path.as_os_str());
            name.to_string_lossy().into_owned()
        }
        (None, None) => String::new(),
    };
    eprintln!("   Building {name}");
    let input = resolved.source().display().to_string();
    let options = compile::CompileOptions::default();
    let target = resolve_run_target(None);
    let artifact = crate::compile_temp_run_artifact(&input, &options, &target, false, &[])
        .unwrap_or_else(|channel| std::process::exit(channel.exit_code()));
    let files = tempfile::Builder::new().prefix("hew-observe").tempdir()?;
    let recording = files.path().join("recording.json");

    let endpoint = endpoint()?;
    let mut command = Command::new(artifact.path());
    command
        .args(&a.program_args)
        .env(
            "HEW_PPROF",
            match &endpoint {
                Endpoint::Discovered => "auto",
                Endpoint::Tcp(address) => address,
            },
        )
        .env("HEW_OBSERVE_RECORD", &recording);
    for (name, value) in [("HEW_OBSERVE", "hot"), ("HEW_BACKTRACE", "1")] {
        if std::env::var_os(name).is_none() {
            command.env(name, value);
        }
    }
    let mut child = process::ObservedChild::spawn(&mut command)?;
    let (stdout, stderr) = child.take_output().ok_or("the program has no output")?;
    // The build's handlers stay installed: a request to end this process ends
    // the observer first, which restores the terminal.
    let request = Rc::new(Cell::new(None));
    let asked = Rc::clone(&request);
    let shown = hew_observe::run_launched(
        &a.options,
        Launch {
            name,
            pid: child.id(),
            endpoint,
            recording,
            stdout: Box::new(stdout),
            stderr: Box::new(stderr),
            poll: Box::new(move || child.try_wait()),
            stop: Box::new(move || {
                process::take_pending_interrupt().is_some_and(|end| {
                    asked.set(Some(end));
                    true
                })
            }),
        },
    );
    drop(artifact);
    drop(files);
    if let Some(end) = request.take() {
        process::exit_as_program(end);
    }
    shown
}

#[cfg(unix)]
#[expect(
    clippy::unnecessary_wraps,
    reason = "other platforms look for a free port"
)]
fn endpoint() -> std::io::Result<Endpoint> {
    Ok(Endpoint::Discovered)
}

/// A free loopback port, as there is no discovery here.
#[cfg(not(unix))]
fn endpoint() -> std::io::Result<Endpoint> {
    let address = std::net::TcpListener::bind("127.0.0.1:0")?.local_addr()?;
    Ok(Endpoint::Tcp(address.to_string()))
}
