//! `hew doctor`: whether this machine can build, run and debug Hew programs.

use std::path::Path;

use hew_pkg::cli::InstalledState;
use hew_pkg::format::FormatArgs;
use serde::Serialize;
use serde_json::json;

use hew_pkg::failure::ENVIRONMENT_EXIT;

#[derive(Debug, clap::Args)]
pub struct DoctorArgs {
    /// Skip the checks that need the network.
    #[arg(long)]
    pub offline: bool,
    #[command(flatten)]
    pub format: FormatArgs,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "lowercase")]
enum Status {
    Ok,
    /// Something optional is missing.
    Warning,
    /// Building and running programs does not work.
    Error,
}

#[derive(Debug, Serialize)]
struct Check {
    name: &'static str,
    status: Status,
    detail: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    help: Option<String>,
}

impl Check {
    fn new(name: &'static str, status: Status, detail: impl Into<String>) -> Self {
        Self {
            name,
            status,
            detail: without_verbatim_prefixes(&detail.into()),
            help: None,
        }
    }

    /// `found`, or what is missing at the given severity.
    fn found(
        name: &'static str,
        found: Result<impl Into<String>, impl Into<String>>,
        missing: Status,
    ) -> Self {
        match found {
            Ok(detail) => Self::new(name, Status::Ok, detail),
            Err(detail) => Self::new(name, missing, detail),
        }
    }

    fn help(mut self, help: &str) -> Self {
        if self.status != Status::Ok {
            self.help = Some(help.to_string());
        }
        self
    }
}

/// `detail`, whose paths may be anywhere in it, with each written as people
/// type it. Windows resolves `C:\Hew` to `\\?\C:\Hew`.
fn without_verbatim_prefixes(detail: &str) -> String {
    detail.replace(r"\\?\UNC\", r"\\").replace(r"\\?\", "")
}

pub(crate) fn cmd_doctor(args: &DoctorArgs) {
    let checks = checks(args.offline);
    let healthy = checks.iter().all(|check| check.status != Status::Error);
    if args.format.is_json() {
        println!(
            "{}",
            json!({"schema": "hew.doctor/1", "ok": healthy, "checks": checks})
        );
    } else {
        print_checks(&checks);
    }
    if !healthy {
        std::process::exit(ENVIRONMENT_EXIT);
    }
}

fn print_checks(checks: &[Check]) {
    let width = checks.iter().map(|c| c.name.len()).max().unwrap_or(0);
    for check in checks {
        let mark = match check.status {
            Status::Ok => "ok     ",
            Status::Warning => "warning",
            Status::Error => "error  ",
        };
        let mut lines = check.detail.lines();
        println!(
            "{mark}  {:<width$}  {}",
            check.name,
            lines.next().unwrap_or_default()
        );
        for line in lines.chain(check.help.as_deref()) {
            println!("{:indent$}{line}", "", indent = mark.len() + width + 4);
        }
    }
}

fn checks(offline: bool) -> Vec<Check> {
    let exe = std::env::current_exe().map_or_else(
        |error| format!("unknown location: {error}"),
        |path| path.display().to_string(),
    );
    let mut checks = vec![
        Check::new(
            "compiler",
            Status::Ok,
            format!("hew {} at {exe}", hew_compile::VERSION),
        ),
        standard_library(),
    ];
    checks.extend(native());
    checks.push(wasm());
    checks.push(debugger());
    checks.push(hew_home());
    if !offline {
        checks.push(
            Check::found(
                "registry",
                hew_pkg::cli::registry_reachable(),
                Status::Warning,
            )
            .help("packages already in the cache still install with --offline"),
        );
    }
    checks.extend(package());
    checks
}

fn standard_library() -> Check {
    let roots = hew_compile::FrontendOptions::default().std_roots();
    let found = roots
        .iter()
        .map(|root| root.join("std"))
        .find(|std| std.join("prelude.hew").is_file())
        .map(|std| std.display().to_string())
        .ok_or_else(|| {
            let searched: Vec<_> = roots.iter().map(|r| r.display().to_string()).collect();
            format!("no std directory in {}", searched.join(", "))
        });
    Check::found("standard library", found, Status::Error)
        .help("reinstall Hew, or set HEW_STD to the directory that holds `std`")
}

fn native() -> [Check; 2] {
    let (driver, runtime) = crate::link::native_requirements();
    [
        Check::found("linker", driver, Status::Error),
        Check::found("runtime library", runtime, Status::Error),
    ]
}

fn wasm() -> Check {
    let found = crate::link::wasm_requirements().and_then(|linker| {
        crate::wasmtime::find_wasmtime()
            .map(|wasmtime| format!("{linker}, {}", wasmtime.display()))
            .ok_or_else(|| format!("{linker}, but no wasmtime to run programs with"))
    });
    Check::found("wasm (optional)", found, Status::Warning)
        .help("needed only for --target wasm32-wasi")
}

fn debugger() -> Check {
    let names: &[&str] = if cfg!(windows) {
        &["cdb", "gdb", "lldb"]
    } else {
        &["gdb", "lldb"]
    };
    let found = names
        .iter()
        .find(|name| crate::which_exists(name))
        .copied()
        .ok_or("no gdb or lldb");
    Check::found("debugger (optional)", found, Status::Warning).help("needed only for `hew debug`")
}

/// `HEW_HOME`, or its nearest existing parent, must accept new files.
fn hew_home() -> Check {
    let home = hew_pkg::config::hew_home();
    let writable = home
        .ancestors()
        .find(|dir| dir.is_dir())
        .ok_or_else(|| "no such directory".to_string())
        .and_then(|dir| {
            tempfile::Builder::new()
                .prefix(".hew-doctor-")
                .tempfile_in(dir)
                .map_err(|error| error.to_string())
        });
    Check::found(
        "hew home",
        writable
            .map(|_| home.display().to_string())
            .map_err(|error| format!("{} cannot be written: {error}", home.display())),
        Status::Error,
    )
    .help("set HEW_HOME to a directory you can write")
}

/// The package around the current directory, when there is one.
fn package() -> Option<Check> {
    let cwd = std::env::current_dir().ok()?;
    let root = hew_pkg::project::find_package_root(&cwd)?;
    Some(package_at(&root))
}

fn package_at(root: &Path) -> Check {
    let check = |status, detail: String| {
        Check::new("package", status, format!("{}: {detail}", root.display()))
    };
    match hew_pkg::cli::package_state(root) {
        Ok(None) => check(Status::Ok, "a workspace root".into()),
        Ok(Some(InstalledState::Complete)) => {
            check(Status::Ok, "dependencies locked and installed".into())
        }
        Ok(Some(InstalledState::Missing)) => check(
            Status::Warning,
            "locked dependencies are not installed; the next build installs them".into(),
        ),
        Ok(Some(InstalledState::Unlocked)) => check(
            Status::Warning,
            "hew.lock is missing or out of date; the next build updates it".into(),
        ),
        Err(error) => check(Status::Error, error.message),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn details_show_paths_as_people_write_them() {
        let check = Check::new(
            "linker",
            Status::Ok,
            r"clang, \\?\C:\Hew\lib\hew.lib, \\?\UNC\host\share\hew.lib, C:\Hew",
        );
        assert_eq!(
            check.detail,
            r"clang, C:\Hew\lib\hew.lib, \\host\share\hew.lib, C:\Hew"
        );
    }
}
