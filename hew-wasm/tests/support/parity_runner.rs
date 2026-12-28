//! Select the Node entry point used by all native/VM parity harnesses.

use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::{Arc, Mutex, Weak};

use tempfile::TempDir;

struct Runner {
    entry: PathBuf,
    _scratch: Option<TempDir>,
}

/// Concurrent tests in this process share a build. Its last test releases the
/// temporary output. Prebuilt test gates only read the Make-provided files.
fn runner() -> Arc<Runner> {
    static CURRENT: Mutex<Weak<Runner>> = Mutex::new(Weak::new());
    let mut current = CURRENT.lock().unwrap();
    if let Some(runner) = current.upgrade() {
        return runner;
    }
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let vm = root.join("hew-sandbox-vm");
    let (dist, scratch) = if hew_testutil::test_run_no_build() {
        (vm.join("dist"), None)
    } else {
        let scratch = tempfile::Builder::new()
            .prefix("hew-sandbox-parity-")
            .tempdir()
            .unwrap();
        let package = scratch.path().join("hew-sandbox-vm");
        std::fs::create_dir(&package).unwrap();
        // Preserve Node's package, dependency and default WASM bridge resolution.
        for name in ["package.json", "node_modules"] {
            std::os::unix::fs::symlink(vm.join(name), package.join(name)).unwrap();
        }
        std::os::unix::fs::symlink(root.join("hew-wasm"), scratch.path().join("hew-wasm")).unwrap();
        let dist = package.join("dist");
        let compiler = vm.join("node_modules/.bin/tsc");
        let output = Command::new(&compiler)
            .arg("--project")
            .arg(vm.join("src/tsconfig.json"))
            .arg("--outDir")
            .arg(&dist)
            .output()
            .unwrap_or_else(|error| {
                panic!(
                    "could not run {}: {error}; run make sandbox-vm-deps",
                    compiler.display()
                )
            });
        assert!(
            output.status.success(),
            "sandbox TypeScript build failed:\n{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        (dist, Some(scratch))
    };
    let entry = dist.join("interpreter/parity-runner.js");
    for file in [
        &entry,
        &dist.join("interpreter/v1/package-validator.generated.js"),
    ] {
        assert!(
            file.is_file(),
            "missing {}; run make sandbox-parity to build the runner",
            file.display()
        );
    }
    let runner = Arc::new(Runner {
        entry,
        _scratch: scratch,
    });
    *current = Arc::downgrade(&runner);
    runner
}

/// A test thread holds its runner while it executes the entire fixture corpus.
pub(super) fn command() -> Command {
    thread_local! { static RUNNER: Arc<Runner> = runner(); }
    RUNNER.with(|runner| {
        let mut command = Command::new("node");
        // Node sizes its default heap from the machine's memory; fix it so a
        // row passes or fails the same on every host.
        command.arg("--max-old-space-size=3072").arg(&runner.entry);
        command
    })
}
