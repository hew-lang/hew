//! Compile the real language and execute failure paths on both backends.
use std::fs::{self, File};
use std::path::{Path, PathBuf};
use std::process::{Command, ExitStatus, Stdio};
use std::time::{Duration, Instant};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;
const WASI: &str = r"
const fs=require('node:fs');const{WASI}=require('node:wasi');
(async()=>{const wasi=new WASI({version:'preview1',args:[],env:{},preopens:{},returnOnExit:true});
const module=await WebAssembly.compile(fs.readFileSync(process.argv[1]));
const instance=await WebAssembly.instantiate(module,{wasi_snapshot_preview1:wasi.wasiImport});
process.exitCode=wasi.start(instance);})().catch(e=>{console.error(e);process.exitCode=125;});
";

fn run(
    command: &mut Command,
    folder: &Path,
    name: &str,
    timeout: u64,
) -> Result<(ExitStatus, String)> {
    let stdout = folder.join(format!("{name}.stdout.log"));
    let stderr = folder.join(format!("{name}.stderr.log"));
    let mut child = command
        .stdout(Stdio::from(File::create(&stdout)?))
        .stderr(Stdio::from(File::create(&stderr)?))
        .spawn()?;
    let deadline = Instant::now() + Duration::from_secs(timeout);
    loop {
        if let Some(status) = child.try_wait()? {
            let diagnostic = fs::read_to_string(&stderr)?;
            if [
                "AddressSanitizer",
                "LeakSanitizer",
                "UndefinedBehaviorSanitizer",
            ]
            .iter()
            .any(|finding| diagnostic.contains(finding))
            {
                return Err(format!("{name}: sanitizer finding; see {}", stderr.display()).into());
            }
            return Ok((status, fs::read_to_string(stdout)?));
        }
        if Instant::now() >= deadline {
            child.kill()?;
            child.wait()?;
            return Err(format!("{name}: timeout; see {}", stderr.display()).into());
        }
        std::thread::sleep(Duration::from_millis(10));
    }
}

/// Run one compiled program and require its output and its failure report.
fn check(
    command: &mut Command,
    logs: &Path,
    run_name: &str,
    case: &str,
    expected: &str,
    exit: i32,
) -> Result<()> {
    let (status, stdout) = run(command, logs, run_name, 30)?;
    if status.code() != Some(exit) || stdout != expected {
        return Err(
            format!("expected exit {exit}, stdout {expected:?}; got {status}, {stdout:?}").into(),
        );
    }
    if case == "failure-supervisor-wide-budget" {
        let stderr = fs::read_to_string(logs.join(format!("{run_name}.stderr.log")))?;
        let failures = stderr
            .lines()
            .filter(|line| line.starts_with("hew: failure: "));
        let requested = failures
            .clone()
            .filter(|line| {
                line.starts_with("hew: failure: UserPanic (")
                    && line.ends_with(": restart budget probe")
            })
            .count();
        let total = failures.count();
        let terminal = stderr
            .lines()
            .filter(|line| line.starts_with("hew: exiting 1:"))
            .collect::<Vec<_>>();
        if requested != 41
            || total != 41
            || terminal != ["hew: exiting 1: 1 unrecovered actor crash"]
        {
            return Err(format!(
                "expected 41 requested panics and one unrecovered crash, got {requested} of {total} failures and {terminal:?}"
            )
            .into());
        }
    }
    Ok(())
}

fn main() -> Result<()> {
    let compiler = PathBuf::from(
        std::env::args()
            .nth(1)
            .ok_or("usage: failure-corpus /absolute/path/to/hew")?,
    )
    .canonicalize()?;
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap();
    let logs = Path::new(env!("CARGO_MANIFEST_DIR")).join("target/proof-logs/failure-corpus");
    fs::create_dir_all(&logs)?;
    let mut verified = 0;
    let mut failures = Vec::new();
    for (case, expected, exit) in [
        ("failure-pipe-owned-cancellation", "FIRST\nSUCCESSOR\n", 0),
        ("failure-supervisor-wide-budget", "budget spent\n", 1),
    ] {
        let source = root
            .join("tests/core-acceptance/cases")
            .join(format!("{case}.hew"));
        for wasm in [false, true] {
            for level in [0, 2] {
                let name = format!("{case}-{}-O{level}", if wasm { "wasm32" } else { "native" });
                let executable = logs.join(format!("{name}{}", if wasm { ".wasm" } else { "" }));
                let mut build = Command::new(&compiler);
                build
                    .current_dir(root)
                    .args(["build"])
                    .arg(&source)
                    .args(["--opt-level", &level.to_string(), "-o"])
                    .arg(&executable);
                if wasm {
                    build.args(["--target", "wasm32-wasip1"]);
                }
                let built = run(&mut build, &logs, &format!("{name}-build"), 120);
                let built = built.and_then(|(status, _)| {
                    status
                        .success()
                        .then_some(())
                        .ok_or_else(|| "compiler failure".into())
                });
                if let Err(error) = built {
                    failures.push(format!("{name}: {error}; see {}", logs.display()));
                    println!("FAILED {}", failures[failures.len() - 1]);
                    continue;
                }
                for workers in if wasm { &[1][..] } else { &[1, 2, 4][..] } {
                    let run_name = format!("{name}-workers{workers}");
                    let mut command = if wasm {
                        let mut node = Command::new("node");
                        node.args(["--no-warnings", "-e", WASI]).arg(&executable);
                        node
                    } else {
                        Command::new(&executable)
                    };
                    command.env("HEW_WORKERS", workers.to_string());
                    match check(&mut command, &logs, &run_name, case, expected, exit) {
                        Ok(()) => {
                            verified += 1;
                            println!("Verified compiled failure {run_name}");
                        }
                        Err(error) => {
                            failures.push(format!("{run_name}: {error}; see {}", logs.display()));
                            println!("FAILED {}", failures[failures.len() - 1]);
                        }
                    }
                }
            }
        }
    }
    if !failures.is_empty() {
        return Err(format!("compiled failures differ:\n{}", failures.join("\n")).into());
    }
    if verified != 16 {
        return Err("failure corpus was incomplete".into());
    }
    println!("Verified compiled failure corpus: {verified} executions");
    Ok(())
}
