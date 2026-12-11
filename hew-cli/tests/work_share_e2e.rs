//! Two-process proof of `std.work`: a hub node maps jobs through `work.map`
//! and a helper node joins with `work.serve`.
//!
//! Both nodes run `tests/fixtures/distributed/work_node.hew`, compiled once.
//! The hub starts its pool only after the helper has started, so the helper
//! always finds work. Each scenario asserts the hub's exact `PASS` line: every
//! job finished exactly once, and whether the helper shared the work.

mod support;

use std::io::{BufRead, BufReader, Read};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::OnceLock;
use std::time::{Duration, Instant};

use support::{hew_binary, repo_root, require_codegen};

/// A cold native compile of the fixture on a slow hosted runner.
const COMPILE_TIMEOUT: Duration = Duration::from_mins(2);
/// The hub alone finishes 300 jobs in about 3 s; a killed helper's jobs
/// return once membership buries it, about 5 s later.
const RUN_TIMEOUT: Duration = Duration::from_mins(1);

struct Compiled {
    _dir: tempfile::TempDir,
    path: PathBuf,
}

fn node_binary() -> &'static Path {
    static BINARY: OnceLock<Compiled> = OnceLock::new();
    &BINARY
        .get_or_init(|| {
            require_codegen();
            let source = repo_root()
                .join("hew-cli")
                .join("tests")
                .join("fixtures")
                .join("distributed")
                .join("work_node.hew");
            let dir = tempfile::tempdir().expect("create work_node compile dir");
            let mut command = Command::new(hew_binary());
            command
                .args(["tool", "compile", "--emit-dir"])
                .arg(dir.path())
                .arg(&source)
                .env("HEW_STD", repo_root().join("std"))
                .current_dir(repo_root());
            let output = support::try_run_bounded_command(
                command,
                format!("hew tool compile {}", source.display()),
                COMPILE_TIMEOUT,
            )
            .unwrap_or_else(|error| panic!("{error}"));
            assert!(
                output.status.success(),
                "compiling work_node.hew failed\n{}",
                support::describe_output(&output)
            );
            let path = hew_testutil::compiled_binary_path(dir.path(), "work_node");
            assert!(path.is_file(), "missing {}", path.display());
            Compiled { _dir: dir, path }
        })
        .path
}

/// A node process killed on drop, so a wedged node never outlives the test.
struct Node {
    child: Child,
    role: &'static str,
}

impl Node {
    fn spawn(kx: &Path, role: &'static str, scenario: &str) -> Self {
        let child = Command::new(node_binary())
            .env("HEW_DIST_ROLE", role)
            .env("HEW_DIST_SCENARIO", scenario)
            .env("HEW_DIST_KX_DIR", kx)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap_or_else(|error| panic!("spawn work_node {role}: {error}"));
        Self { child, role }
    }

    /// Wait for exit within the run deadline; return (exit code, stdout, stderr).
    fn finish(mut self) -> (Option<i32>, String, String) {
        let deadline = Instant::now() + RUN_TIMEOUT;
        let status = loop {
            if let Some(status) = self.child.try_wait().expect("poll node") {
                break status;
            }
            assert!(
                Instant::now() < deadline,
                "{} did not finish within {RUN_TIMEOUT:?}",
                self.role
            );
            std::thread::sleep(Duration::from_millis(50));
        };
        let mut stdout = String::new();
        let mut stderr = String::new();
        if let Some(mut out) = self.child.stdout.take() {
            let _ = out.read_to_string(&mut stdout);
        }
        if let Some(mut err) = self.child.stderr.take() {
            let _ = err.read_to_string(&mut stderr);
        }
        (status.code(), stdout, stderr)
    }
}

impl Drop for Node {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// Run the hub and one helper. `kill_helper` kills the helper with SIGKILL
/// once it reports that its workers hold jobs. Returns both outputs.
fn run(scenario: &str, kill_helper: bool) -> (String, String) {
    let kx = support::distributed::credentials(false, &["server", "client"]);
    let hub = Node::spawn(kx.path(), "server", scenario);
    let mut helper = Node::spawn(kx.path(), "client", scenario);
    let helper_out = if kill_helper {
        let stdout = helper.child.stdout.take().expect("helper stdout");
        let mut reader = BufReader::new(stdout);
        let mut seen = String::new();
        loop {
            let mut line = String::new();
            let read = reader.read_line(&mut line).expect("read helper stdout");
            assert_ne!(read, 0, "helper ended before holding jobs:\n{seen}");
            seen.push_str(&line);
            if line.trim() == "HOLDING" {
                break;
            }
        }
        helper.child.kill().expect("kill helper");
        helper.child.wait().expect("reap helper");
        seen
    } else {
        String::new()
    };
    let (code, hub_out, hub_err) = hub.finish();
    assert_eq!(
        code,
        Some(0),
        "hub failed\nstdout:\n{hub_out}\nstderr:\n{hub_err}"
    );
    let helper_out = if kill_helper {
        helper_out
    } else {
        let (code, out, err) = helper.finish();
        assert_eq!(
            code,
            Some(0),
            "helper failed\nstdout:\n{out}\nstderr:\n{err}"
        );
        out
    };
    (hub_out, helper_out)
}

#[test]
fn work_map_shares_jobs_with_a_helper_that_joins() {
    let (hub, helper) = run("late_helper", false);
    assert!(
        hub.contains("PASS work late_helper results=300 missing=0 duplicates=0 helper_shared=true"),
        "{hub}"
    );
    assert!(helper.contains("SERVED ok"), "{helper}");
}

#[test]
fn work_map_finishes_the_jobs_a_killed_helper_held() {
    let (hub, helper) = run("killed_helper", true);
    assert!(helper.contains("HOLDING"), "{helper}");
    assert!(
        hub.contains(
            "PASS work killed_helper results=300 missing=0 duplicates=0 helper_shared=true"
        ),
        "{hub}"
    );
}

#[test]
fn work_serve_refuses_a_pool_of_another_job_type() {
    let (hub, helper) = run("mismatched_helper", false);
    assert!(
        hub.contains(
            "PASS work mismatched_helper results=300 missing=0 duplicates=0 helper_shared=false"
        ),
        "{hub}"
    );
    assert!(
        helper.contains("SERVED the hub offered a different job or result type"),
        "{helper}"
    );
}
