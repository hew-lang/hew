//! A request that ends the acceptance runner reaches the case it is running.

#![cfg(unix)]

use std::fs;
use std::io::{BufRead as _, BufReader};
use std::os::unix::fs::PermissionsExt as _;
use std::os::unix::process::{CommandExt as _, ExitStatusExt as _};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};

/// A compiler that "compiles" any case to the program in `$PROGRAM`.
const FAKE_HEW: &str = r#"#!/bin/sh
[ "$1" = "--version" ] && { echo fake; exit 0; }
while [ "$#" -ge 2 ]; do
    if [ "$1" = "--emit-dir" ]; then
        cp "$PROGRAM" "$2/probe" || exit 1
        exit 0
    fi
    shift
done
exit 1
"#;

const CASE: &str = r#"
[[case]]
id = "probe"
intent = "Waits for a request."
source = "cases/probe.hew"
suites = ["acceptance"]
timeout_seconds = 600

[case.expected]
stdout = ""
exit = 0
"#;

/// Set for the copy of this test binary that stands in for a case's program.
const ANSWERS: &str = "CASE_ANSWERS_REQUESTS";

struct Run {
    _root: tempfile::TempDir,
    runner: Child,
    /// What the case's program writes about itself.
    said: BufReader<fs::File>,
}

fn executable(path: &Path, text: &str) {
    fs::write(path, text).unwrap();
    fs::set_permissions(path, fs::Permissions::from_mode(0o700)).unwrap();
}

fn mkfifo(path: &Path) {
    let path = std::ffi::CString::new(path.to_str().unwrap()).unwrap();
    // SAFETY: the path is a valid NUL-terminated string.
    assert_eq!(unsafe { libc::mkfifo(path.as_ptr(), 0o600) }, 0);
}

impl Run {
    /// Start the runner on one case whose program is `body`, and wait until
    /// that program holds its end of the FIFO on descriptor 3.
    fn start(body: &str) -> Self {
        let root = tempfile::tempdir().unwrap();
        let path = |name: &str| -> PathBuf { root.path().join(name) };
        fs::create_dir_all(path("tests/core-acceptance/cases")).unwrap();
        fs::write(path("tests/core-acceptance/cases/probe.hew"), "").unwrap();
        fs::write(path("tests/core-acceptance/cases/probe.toml"), CASE).unwrap();
        fs::write(path("tests/expected-failures.tsv"), "").unwrap();
        executable(&path("hew"), FAKE_HEW);
        executable(
            &path("program"),
            &format!("#!/bin/sh\nexec 3>\"$SAID\"\n{body}\n"),
        );
        mkfifo(&path("said"));
        let mut runner = Command::new(env!("CARGO_BIN_EXE_xtask"));
        hew_testutil::die_with_parent(&mut runner);
        // SAFETY: `signal` is async-signal-safe. A job started in the
        // background ignores SIGINT, and what it starts would too.
        unsafe {
            runner.pre_exec(|| {
                libc::signal(libc::SIGINT, libc::SIG_DFL);
                Ok(())
            });
        }
        let runner = runner
            .args(["core-acceptance", "--alone", "--case", "probe", "--hew-bin"])
            .arg(path("hew"))
            .env("HEW_BUILD_SOURCE_ROOT", root.path())
            .env("PROGRAM", path("program"))
            .env("SAID", path("said"))
            .stdout(Stdio::null())
            .spawn()
            .unwrap();
        let said = BufReader::new(fs::File::open(path("said")).unwrap());
        let mut run = Self {
            _root: root,
            runner,
            said,
        };
        assert_eq!(run.line(), "ready\n");
        run
    }

    /// The next line the program says; empty once nothing holds the FIFO.
    fn line(&mut self) -> String {
        let mut line = String::new();
        self.said.read_line(&mut line).unwrap();
        line
    }

    /// Send `signal` to the runner alone and answer how it ended.
    fn request(&mut self, signal: i32) -> Option<i32> {
        // SAFETY: the unreaped runner reserves its process id.
        let sent = unsafe { libc::kill(self.runner.id().cast_signed(), signal) };
        assert_eq!(sent, 0);
        self.runner.wait().unwrap().signal()
    }
}

impl Drop for Run {
    fn drop(&mut self) {
        let _ = self.runner.kill();
        let _ = self.runner.wait();
    }
}

extern "C" fn answer(signal: libc::c_int) {
    let name: &[u8] = if signal == libc::SIGINT {
        b"INT\n"
    } else {
        b"TERM\n"
    };
    // SAFETY: both calls are async-signal-safe, and descriptor 3 is the FIFO
    // that the program's script opened.
    unsafe {
        libc::write(3, name.as_ptr().cast(), name.len());
        libc::_exit(0);
    }
}

/// The program of the case below. Its handler answers and exits, so a request
/// counts whenever it arrives after "ready" and the wait costs no CPU.
#[test]
fn case_that_answers_requests() {
    if std::env::var_os(ANSWERS).is_none() {
        return;
    }
    // SAFETY: the handler makes only async-signal-safe calls, and "ready" is
    // written to the FIFO on descriptor 3.
    unsafe {
        let handler = answer as *const () as libc::sighandler_t;
        libc::signal(libc::SIGINT, handler);
        libc::signal(libc::SIGTERM, handler);
        assert_eq!(libc::write(3, b"ready\n".as_ptr().cast(), 6), 6);
    }
    std::thread::sleep(std::time::Duration::from_mins(10));
}

#[test]
fn a_request_reaches_the_running_case_and_ends_the_run_by_its_signal() {
    let program = std::env::current_exe().unwrap();
    for (signal, name) in [(libc::SIGINT, "INT"), (libc::SIGTERM, "TERM")] {
        let mut run = Run::start(&format!(
            "{ANSWERS}=1 exec '{}' --exact case_that_answers_requests --nocapture",
            program.display()
        ));
        assert_eq!(run.request(signal), Some(signal), "{name}");
        assert_eq!(run.line(), format!("{name}\n"));
        assert_eq!(run.line(), "", "{name}: something still holds the FIFO");
    }
}

#[test]
fn a_case_that_ignores_the_request_is_ended_with_its_descendants() {
    let mut run = Run::start("trap '' INT\nsleep 600 &\necho ready >&3\nwait");
    assert_eq!(run.request(libc::SIGINT), Some(libc::SIGINT));
    assert_eq!(run.line(), "");
}

/// SIGKILL gives the runner no chance to end its case.
#[cfg(any(target_os = "linux", target_os = "freebsd"))]
#[test]
fn a_killed_runner_takes_its_case_with_it() {
    let mut run = Run::start("echo ready >&3\nexec sleep 600");
    assert_eq!(run.request(libc::SIGKILL), Some(libc::SIGKILL));
    assert_eq!(run.line(), "");
}
