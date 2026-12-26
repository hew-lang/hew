//! How a finished child process ended, for failure messages.
//!
//! `ExitStatus::code()` is `None` when a signal killed the child, which says
//! nothing about which signal or why. A failure message names the signal so
//! an outside kill (`SIGKILL`) reads differently from a fault (`SIGSEGV`,
//! `SIGBUS`, `SIGILL`), and points at the core or crash report a fault left.

use std::ffi::OsStr;
use std::process::ExitStatus;
use std::time::SystemTime;

/// Describe how `program`, started at `started`, ended: `exit 3`, or on Unix
/// the signal that killed it, whether it dumped core and, on macOS, the crash
/// report written for it since it started.
#[must_use]
pub fn describe(status: ExitStatus, program: &OsStr, started: SystemTime) -> String {
    if let Some(code) = status.code() {
        return format!("exit {code}");
    }
    describe_signal(status, program, started)
}

#[cfg(unix)]
fn describe_signal(status: ExitStatus, program: &OsStr, started: SystemTime) -> String {
    use std::os::unix::process::ExitStatusExt;

    let Some(signal) = status.signal() else {
        return format!("ended without an exit code or signal ({status})");
    };
    let mut text = match signal_name(signal) {
        Some(name) => format!("killed by signal {signal} ({name})"),
        None => format!("killed by signal {signal}"),
    };
    if status.core_dumped() {
        text.push_str(", core dumped");
    }
    if let Some(report) = crash_report(program, started) {
        text.push_str("; ");
        text.push_str(&report);
    }
    text
}

#[cfg(not(unix))]
fn describe_signal(status: ExitStatus, _program: &OsStr, _started: SystemTime) -> String {
    format!("ended without an exit code ({status})")
}

#[cfg(unix)]
fn signal_name(signal: i32) -> Option<&'static str> {
    Some(match signal {
        libc::SIGABRT => "SIGABRT",
        libc::SIGBUS => "SIGBUS",
        libc::SIGFPE => "SIGFPE",
        libc::SIGHUP => "SIGHUP",
        libc::SIGILL => "SIGILL",
        libc::SIGINT => "SIGINT",
        libc::SIGKILL => "SIGKILL",
        libc::SIGPIPE => "SIGPIPE",
        libc::SIGQUIT => "SIGQUIT",
        libc::SIGSEGV => "SIGSEGV",
        libc::SIGSYS => "SIGSYS",
        libc::SIGTERM => "SIGTERM",
        libc::SIGTRAP => "SIGTRAP",
        libc::SIGXCPU => "SIGXCPU",
        libc::SIGXFSZ => "SIGXFSZ",
        _ => return None,
    })
}

/// macOS's `ReportCrash` writes `<process>-<timestamp>.ips` under the user's
/// `DiagnosticReports` for a fault, but not for `SIGKILL`. It writes after the
/// process is gone, so a report may land after this looks.
#[cfg(target_os = "macos")]
fn crash_report(program: &OsStr, started: SystemTime) -> Option<String> {
    let name = std::path::Path::new(program).file_name()?.to_str()?;
    let dir =
        std::path::PathBuf::from(std::env::var_os("HOME")?).join("Library/Logs/DiagnosticReports");
    let prefix = format!("{name}-");
    let found = std::fs::read_dir(&dir).ok().and_then(|entries| {
        entries
            .filter_map(Result::ok)
            .filter(|entry| {
                let file = entry.file_name();
                let file = file.to_string_lossy();
                file.starts_with(&prefix) && file.ends_with(".ips")
            })
            .filter(|entry| {
                entry
                    .metadata()
                    .and_then(|metadata| metadata.modified())
                    .is_ok_and(|modified| modified >= started)
            })
            .map(|entry| entry.path())
            .max()
    });
    Some(match found {
        Some(path) => format!("crash report {}", path.display()),
        None => format!("no {prefix}*.ips crash report in {} yet", dir.display()),
    })
}

#[cfg(all(unix, not(target_os = "macos")))]
fn crash_report(_program: &OsStr, _started: SystemTime) -> Option<String> {
    None
}

#[cfg(all(test, unix))]
mod tests {
    use super::describe;
    use std::process::Command;
    use std::time::SystemTime;

    fn run_shell(script: &str) -> String {
        let started = SystemTime::now();
        let status = Command::new("/bin/sh")
            .args(["-c", script])
            .status()
            .expect("run /bin/sh");
        describe(status, "sh".as_ref(), started)
    }

    #[test]
    fn an_exit_code_is_reported_as_is() {
        assert_eq!(run_shell("exit 3"), "exit 3");
    }

    #[test]
    fn a_signal_death_names_the_signal() {
        let described = run_shell("kill -KILL $$");
        assert!(
            described.starts_with(&format!("killed by signal {} (SIGKILL)", libc::SIGKILL)),
            "{described}"
        );
        assert!(!described.contains("core dumped"), "{described}");
    }
}
