mod support;

use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use hew_testutil::compiler_batch::{CompilerBatch, Ended};
use hew_testutil::core_cases::{engine_cases, WASI_SHARDS as WASI_SHARD_COUNT, WASM_ENGINES};
use serde::Deserialize;
use support::{hew_binary, repo_root, require_codegen, require_wasi_runner, run_hew_in, tempdir};

#[derive(Debug, Deserialize)]
struct Capabilities {
    wasi: String,
}

#[derive(Debug, Deserialize)]
struct PlaygroundEntry {
    id: String,
    source_path: PathBuf,
    expected_path: PathBuf,
    capabilities: Capabilities,
}

fn playground_root() -> PathBuf {
    repo_root().join("examples").join("playground")
}

fn load_playground_manifest() -> Vec<PlaygroundEntry> {
    let manifest_path = playground_root().join("manifest.json");
    let manifest = fs::read_to_string(&manifest_path).expect("read playground manifest");
    serde_json::from_str(&manifest).expect("parse playground manifest")
}

fn run_wasi_example(source: &Path) -> Output {
    let source = source
        .to_str()
        .expect("wasi example path must be valid UTF-8");
    run_hew_in(repo_root(), &["run", source, "--target", "wasm32-wasi"])
}

#[test]
fn yaml_base64_value_runs_natively_and_under_wasi() {
    let dir = tempdir();
    let source = dir.path().join("yaml_base64_value.hew");
    fs::write(
        &source,
        r#"import std.encoding.utf8;
import std.encoding.value;
import std.encoding.base64;

fn main() {
    let document = value.parse("'aGV3'", .Yaml).expect("valid YAML");
    let encoded = document.get<string>().expect("string");
    let decoded = base64.decode(encoded).expect("valid base64");
    println(utf8.decode(decoded).expect("valid UTF-8"));
}
"#,
    )
    .expect("write YAML base64 value program");
    let source = source.to_str().expect("source path must be valid UTF-8");

    require_codegen();
    let native = run_hew_in(repo_root(), &["run", source]);
    assert!(
        native.status.success(),
        "native YAML base64 value program failed\nstdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&native.stdout),
        String::from_utf8_lossy(&native.stderr),
    );
    assert_eq!(native.stdout, b"hew\n");

    require_wasi_runner();
    let wasm = run_hew_in(repo_root(), &["run", source, "--target", "wasm32-wasi"]);
    assert!(
        wasm.status.success(),
        "Wasm YAML base64 value program failed\nstdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&wasm.stdout),
        String::from_utf8_lossy(&wasm.stderr),
    );
    assert_eq!(wasm.stdout, b"hew\n");
}

/// The runtime links into every program, so one call from a common path, such
/// as the program's exit, can bring supervision into programs without actors.
#[test]
fn only_a_program_with_a_supervisor_links_supervision() {
    require_codegen();
    require_wasi_runner();
    let dir = tempdir();
    let links_supervision = |name: &str, program: &str| {
        let source = dir.path().join(name).with_extension("hew");
        let module = source.with_extension("wasm");
        fs::write(&source, program).expect("write program");
        let build = support::hew_command()
            .args(["build", "--target", "wasm32-wasip1", "-o"])
            .args([&module, &source])
            .output()
            .expect("run hew build");
        assert!(
            build.status.success(),
            "{}",
            String::from_utf8_lossy(&build.stderr)
        );
        // The module's `name` section lists every function it contains.
        let decide = b"hew_supervision::Forest::apply";
        fs::read(&module)
            .expect("read module")
            .windows(decide.len())
            .any(|name| name == decide)
    };
    assert!(!links_supervision(
        "plain",
        "fn main() { println(\"ok\"); }"
    ));
    assert!(links_supervision(
        "supervised",
        r"actor Worker { receive fn ping() -> i64 { 1 } }

supervisor App {
    strategy: one_for_one;
    intensity: 1 within 60s;
    child worker: Worker;
}

fn main() {
    let app = spawn App;
    println(app.worker.ping() handle _ { 0 });
}
",
    ));
}

/// Nonblocking permits use the same count transitions and resource cleanup on
/// both targets.
#[test]
fn semaphore_nonblocking_operations_run_on_native_and_wasi() {
    require_codegen();
    require_wasi_runner();
    let source = repo_root().join("tests/vertical-slice/accept/semaphore_nonblocking.hew");
    for (target, output) in [
        ("native", support::run_bounded_hew_run(&source, repo_root())),
        ("WASI", run_wasi_example(&source)),
    ] {
        assert!(
            output.status.success(),
            "{target} semaphore failed\nstdout:\n{}\nstderr:\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr),
        );
        assert_eq!(output.stdout, b"semaphore ok\n");
        assert!(output.stderr.is_empty());
    }
}

#[test]
fn semaphore_owned_waits_match_on_native_and_wasi() {
    require_codegen();
    require_wasi_runner();
    let source = repo_root().join("tests/vertical-slice/accept/semaphore_owned_waits.hew");
    let source = source.to_str().expect("source path");
    for optimization in ["0", "2"] {
        for target in [None, Some("wasm32-wasi")] {
            let mut args = vec!["run", source, "--opt-level", optimization];
            if let Some(target) = target {
                args.extend(["--target", target]);
            }
            let mut command = support::hew_command();
            command.args(&args).current_dir(repo_root());
            let output = support::run_bounded_command(
                command,
                format!("semaphore {target:?} O{optimization}"),
            );
            assert!(
                output.status.success(),
                "{target:?} O{optimization}: {}",
                support::describe_output(&output)
            );
            assert_eq!(output.stdout, b"owned semaphore ok\n");
            assert!(
                output.stderr.is_empty(),
                "{}",
                support::describe_output(&output)
            );
        }
    }
}

const PLAYGROUND_SHARDS: usize = 5;

/// Compile and run every fifth runnable example of the curated playground,
/// starting from `shard`. One test for all of them can pass the 300-second
/// watchdog on a hosted Windows runner.
fn assert_playground_shard(shard: usize) {
    require_wasi_runner();

    let manifest = load_playground_manifest();
    // Tracks the curated playground manifest's entry count as a deliberate
    // tripwire: it forces a human to review the manifest-owned exclusions and
    // runnable loop whenever a fixture is added, rather than letting a new
    // entry silently fall into the wrong bucket. A dynamic count derived
    // from the manifest itself would be tautological against `manifest.len()`
    // and lose that review trigger, so the literal is intentional; bump it
    // alongside manifest.json.
    assert_eq!(
        manifest.len(),
        45,
        "expected the curated 45-snippet manifest"
    );

    // The unsupported set is generated from the typed WASM authority. Do not
    // duplicate it here. Pass remains non-declarative: every entry omitted
    // from that set is compiled, executed, and compared below.
    let runnable: Vec<_> = manifest
        .iter()
        .filter(|entry| entry.capabilities.wasi == "runnable")
        .collect();

    let modules = tempdir();
    let batch = CompilerBatch::start(&hew_binary(), repo_root(), 1).expect("start the compiler");
    for (index, entry) in runnable.into_iter().enumerate() {
        if index % PLAYGROUND_SHARDS != shard {
            continue;
        }
        let source = playground_root().join(&entry.source_path);
        let expected = fs::read_to_string(playground_root().join(&entry.expected_path))
            .expect("read expected output");
        let module = modules.path().join(format!("{index}.wasm"));
        build_in_batch(&batch, &wasi_build(&source, "2", &module), &entry.id);
        let mut run = fast_wasi_runner();
        run.arg(&module).current_dir(modules.path());
        let output = support::run_bounded_command(run, format!("run {}", entry.id));
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);

        assert!(
            output.status.success(),
            "{} failed under WASI\nstdout:\n{}\nstderr:\n{}",
            entry.id,
            stdout,
            stderr,
        );
        assert_eq!(
            stdout.as_ref(),
            expected.as_str(),
            "stdout mismatch for {}\nstderr:\n{}",
            entry.id,
            stderr,
        );
    }
}

mod curated_playground {
    use super::assert_playground_shard;

    #[test]
    fn examples_0_run_under_wasi() {
        assert_playground_shard(0);
    }

    #[test]
    fn examples_1_run_under_wasi() {
        assert_playground_shard(1);
    }

    #[test]
    fn examples_2_run_under_wasi() {
        assert_playground_shard(2);
    }

    #[test]
    fn examples_3_run_under_wasi() {
        assert_playground_shard(3);
    }

    #[test]
    fn examples_4_run_under_wasi() {
        assert_playground_shard(4);
    }
}

/// A handler `panic` is contained on both targets.
///
/// The physical path delivers it as a typed fault on the ask's failure edge,
/// so the awaiting caller sees `Err` and the program carries on; nothing
/// depends on unwinding, which the production `panic=abort` artefact does not
/// have. The oracle this replaces asserted the opposite, because the runtime
/// twin had no fault edge and let the panic reach the module boundary.
#[test]
fn actor_handler_panic_is_contained_on_native_and_wasi() {
    require_wasi_runner();
    support::require_codegen();

    let dir = support::tempdir();
    let source = dir.path().join("actor_handler_panic.hew");
    fs::write(
        &source,
        r#"actor Crasher {
    receive fn fail() -> i64 {
        panic("intentional actor panic")
    }
}

fn main() {
    let crasher = spawn Crasher;
    match crasher.fail() {
        .Ok(_) => panic("faulting handler returned a value"),
        .Err(_) => println("contained"),
    }
    println("survived");
}
"#,
    )
    .expect("write actor-panic parity probe");

    let native = support::run_bounded_hew_run(&source, dir.path());
    let wasi = run_wasi_example(&source);

    let native_stdout = String::from_utf8_lossy(&native.stdout);
    let wasi_stdout = String::from_utf8_lossy(&wasi.stdout);
    let wasi_stderr = String::from_utf8_lossy(&wasi.stderr);

    assert!(
        native_stdout.contains("contained") && native_stdout.contains("survived"),
        "native must contain the handler panic\nstdout:\n{native_stdout}"
    );
    assert_eq!(
        wasi_stdout, native_stdout,
        "WASI stdout must match native\nWASI stderr:\n{wasi_stderr}"
    );
    assert_eq!(
        wasi.status.code(),
        native.status.code(),
        "WASI exit status must match native\nWASI stderr:\n{wasi_stderr}"
    );
}

/// A supervised child's failure report names its role and, once it has been
/// restarted, the incarnation it replaced, the same on WASI as natively.
#[test]
fn supervised_failure_report_names_role_and_replaced_incarnation_on_native_and_wasi() {
    require_wasi_runner();
    support::require_codegen();

    let dir = support::tempdir();
    let source = dir.path().join("supervised_failure_report.hew");
    fs::write(
        &source,
        r#"actor Fragile {
    receive fn fail() -> i64 {
        panic("fragile failed")
    }
}

supervisor App {
    child fragile: Fragile restart: permanent;
}

fn main() {
    let app = spawn App;
    let fragile = app.fragile;
    let _ = fragile.fail();
    restarted(fragile);
    let _ = fragile.fail();
    restarted(fragile);
    stop(app);
    stopped(app);
    println("done");
}
"#,
    )
    .expect("write supervised failure report probe");

    let detail = |output: &Output| -> Vec<String> {
        String::from_utf8_lossy(&output.stderr)
            .lines()
            .filter(|line| {
                line.starts_with("hew:   supervised as ")
                    || line.starts_with("hew:   restarted from actor #")
            })
            .map(str::to_owned)
            .collect()
    };
    let native = support::run_bounded_hew_run(&source, dir.path());
    let wasi = run_wasi_example(&source);
    let native_detail = detail(&native);
    assert_eq!(
        native_detail.len(),
        3,
        "native must name the role twice and the replaced incarnation once\nstderr:\n{}",
        String::from_utf8_lossy(&native.stderr)
    );
    assert_eq!(
        detail(&wasi),
        native_detail,
        "WASI failure reports must name the role and the replaced incarnation\nWASI stderr:\n{}",
        String::from_utf8_lossy(&wasi.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&wasi.stdout), "done\n");
}

/// An actor that crashes because a linked actor did names that actor in its
/// report, the same on WASI as natively.
#[test]
fn linked_crash_report_names_the_failed_actor_on_native_and_wasi() {
    require_wasi_runner();
    support::require_codegen();

    let source = repo_root().join("tests/core-acceptance/cases/actor-linked-exit-plain.hew");
    let dir = support::tempdir();
    for output in [
        support::run_bounded_hew_run(&source, dir.path()),
        run_wasi_example(&source),
    ] {
        let stderr = String::from_utf8_lossy(&output.stderr);
        let links: Vec<_> = stderr
            .lines()
            .filter(|line| line.starts_with("hew:   while handling"))
            .collect();
        assert_eq!(
            links,
            ["hew:   while handling the crash of linked actor Peer#1"],
            "{stderr}"
        );
    }
}

/// An actor's `default`/`init`/`#[on(start)]`/`receive`/`#[on(stop)]` state
/// writes produce the same stdout and the same exit status on both targets.
#[test]
fn actor_lifecycle_state_writes_match_on_native_and_wasi() {
    require_wasi_runner();
    support::require_codegen();

    let source = repo_root()
        .join("tests")
        .join("vertical-slice")
        .join("accept")
        .join("actor_lifecycle_state_writes.hew");
    let native = support::run_bounded_hew_run(&source, repo_root());
    let wasi = run_wasi_example(&source);

    let native_stdout = String::from_utf8_lossy(&native.stdout);
    let wasi_stdout = String::from_utf8_lossy(&wasi.stdout);
    let wasi_stderr = String::from_utf8_lossy(&wasi.stderr);

    assert_eq!(
        wasi_stdout, native_stdout,
        "WASI lifecycle stdout must match native\nWASI stderr:\n{wasi_stderr}"
    );
    assert_eq!(
        wasi.status.code(),
        native.status.code(),
        "WASI lifecycle exit status must match native\nWASI stderr:\n{wasi_stderr}"
    );
}

/// Run one `tests/vertical-slice/accept` program on both targets and require
/// identical stdout and exit status.
fn assert_accept_fixture_parity(name: &str) {
    require_wasi_runner();
    support::require_codegen();

    let source = repo_root()
        .join("tests")
        .join("vertical-slice")
        .join("accept")
        .join(format!("{name}.hew"));
    let native = support::run_bounded_hew_run(&source, repo_root());
    let wasi = run_wasi_example(&source);

    let native_stdout = String::from_utf8_lossy(&native.stdout);
    let wasi_stdout = String::from_utf8_lossy(&wasi.stdout);
    let wasi_stderr = String::from_utf8_lossy(&wasi.stderr);

    assert_eq!(
        wasi_stdout, native_stdout,
        "{name}: WASI stdout must match native\nWASI stderr:\n{wasi_stderr}"
    );
    assert_eq!(
        wasi.status.code(),
        native.status.code(),
        "{name}: WASI exit status must match native\nWASI stderr:\n{wasi_stderr}"
    );
}

#[test]
fn vector_value_snapshots_survive_native_and_wasi_mutation() {
    require_codegen();
    require_wasi_runner();
    let source = repo_root().join("tests/core-acceptance/cases/vector-value-parameter.hew");
    for (target, output) in [
        ("native", support::run_bounded_hew_run(&source, repo_root())),
        ("WASI", run_wasi_example(&source)),
    ] {
        assert!(
            output.status.success(),
            "{target} vector snapshot mutation failed\nstdout:\n{}\nstderr:\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr),
        );
        assert_eq!(output.stdout, b"independent vector\n");
        assert!(output.stderr.is_empty());
    }
}

/// The read half waits on an empty pipe while an actor still holds the live
/// sink. On wasm32 the waiting stack is the process driver, so this is the case
/// that proves the driver runs the producer instead of parking forever.
#[test]
fn pipe_recv_waits_for_an_actor_send_on_native_and_wasi() {
    assert_accept_fixture_parity("pipe_recv_waits_for_an_actor_send");
}

/// Backpressure with the actor producing: its coroutine suspends on the full
/// ring and the root drains.
#[test]
fn pipe_backpressure_from_an_actor_matches_on_native_and_wasi() {
    assert_accept_fixture_parity("pipe_send_waits_for_a_full_ring_to_drain");
}

/// Backpressure the other way round: the root suspends on the full ring and the
/// actor drains. The two fixtures cover both owners of the suspension, which is
/// what the wasm32 driver has to resume from its run queue.
#[test]
fn pipe_backpressure_from_the_root_matches_on_native_and_wasi() {
    assert_accept_fixture_parity("pipe_root_send_waits_for_an_actor_to_drain");
}

/// A cloned sink adds a producer; end of data waits for the last finish.
#[test]
fn pipe_clone_and_finish_match_on_native_and_wasi() {
    assert_accept_fixture_parity("pipe_ends_when_the_last_sink_finishes");
}

/// `for item in stream` over a pipe drains and releases the read half.
#[test]
fn pipe_for_loop_matches_on_native_and_wasi() {
    assert_accept_fixture_parity("channel_for_loop_drains_receiver");
}

/// A sink released by a crashing handler faults the pipe, so the consumer
/// traps on its next read instead of reading a clean end. The handler panic is
/// contained on both targets (`actor-crash-containment`); the fault the
/// released sink publishes is what ends the process.
#[test]
fn pipe_faulted_by_a_crashed_producer_traps_the_consumer_on_native_and_wasi() {
    require_wasi_runner();
    support::require_codegen();

    let dir = tempdir();
    let source = dir.path().join("pipe_fault.hew");
    fs::write(
        &source,
        r#"import std.stream;

actor Producer {
    receive fn go(tx: stream.Sink<i64>) {
        tx.send(1).expect("send");
        panic("producer down");
    }
}

fn main() {
    let (tx, rx): (stream.Sink<i64>, stream.Stream<i64>) = match stream.pipe(4) {
        .Ok(pair) => pair,
        .Err(error) => panic(f"stream.pipe failed: {error}"),
    };
    let producer = spawn Producer;
    let _ = producer.go(tx);
    match rx.recv() {
        .Some(item) => println(f"first {item}"),
        .None => println("first closed"),
    }
    match rx.recv() {
        .Some(item) => println(f"second {item}"),
        .None => println("second closed"),
    }
    rx.close();
}
"#,
    )
    .expect("write pipe fault source");

    let native = support::run_bounded_hew_run(&source, repo_root());
    let wasi = run_wasi_example(&source);

    let native_stdout = String::from_utf8_lossy(&native.stdout);
    let wasi_stdout = String::from_utf8_lossy(&wasi.stdout);
    let wasi_stderr = String::from_utf8_lossy(&wasi.stderr);

    assert_eq!(
        wasi_stdout, native_stdout,
        "faulted pipe stdout must match native\nWASI stderr:\n{wasi_stderr}"
    );
    assert_eq!(
        wasi.status.code(),
        native.status.code(),
        "faulted pipe exit status must match native\nWASI stderr:\n{wasi_stderr}"
    );
    assert_eq!(
        wasi.status.code(),
        Some(1),
        "a faulted pipe must end the process\nWASI stderr:\n{wasi_stderr}"
    );
    assert!(
        native_stdout.contains("first 1"),
        "the item queued before the crash is still delivered; stdout:\n{native_stdout}"
    );
}

/// Signed division and remainder of the minimum by -1 trap with
/// `SignedMinDivNegOne` at every width, optimization level and target, while
/// the neighbouring operations stay representable.
#[test]
fn signed_min_div_neg_one_traps_on_native_and_wasi() {
    require_codegen();
    require_wasi_runner();
    let output_dir = tempdir();
    let source = repo_root().join("hew-cli/tests/fixtures/signed_min_div.hew");
    let mut expected = String::from(
        "-128 0 127 0 -64 0\n-32768 0 32767 0 -16384 0\n\
         -2147483648 0 2147483647 0 -1073741824 0\n\
         -9223372036854775808 0 9223372036854775807 0 -4611686018427387904 0\n",
    );
    let operations = [
        ("div_i8", "a / b"),
        ("div_i16", "a / b"),
        ("div_i32", "a / b"),
        ("div_i64", "a / b"),
        ("rem_i8", "a % b"),
        ("rem_i16", "a % b"),
        ("rem_i32", "a % b"),
        ("rem_i64", "a % b"),
        ("assign_div_i32", "a /= b"),
        ("assign_rem_i16", "a %= b"),
    ];
    let text = fs::read_to_string(&source).expect("read the source");
    let sites: Vec<_> = operations
        .iter()
        .map(|(name, operation)| {
            writeln!(expected, "{name} failed").expect("writing to a String cannot fail");
            let handler = text
                .find(&format!("receive fn {name}()"))
                .expect("a handler for the operation");
            let at = handler + text[handler..].find(operation).expect("the operation");
            1 + text[..at].matches('\n').count()
        })
        .collect();
    for level in ["0", "2"] {
        for target in ["native", "wasm32-wasi"] {
            let label = format!("{target} O{level}");
            let extension = if target == "native" {
                std::env::consts::EXE_SUFFIX
            } else {
                ".wasm"
            };
            let binary = output_dir
                .path()
                .join(format!("{target}-{level}{extension}"));
            let mut build = support::hew_command();
            build.current_dir(repo_root()).args([
                "build",
                source.to_str().expect("source path"),
                "--opt-level",
                level,
                "-o",
                binary.to_str().expect("binary path"),
            ]);
            if target != "native" {
                build.args(["--target", target]);
            }
            let compiled = support::run_bounded_command(build, format!("build {label}"));
            support::assert_success(&compiled, &format!("build {label}"));
            let run = if target == "native" {
                Command::new(&binary)
            } else {
                let mut command = support::wasmtime::run_command().expect("WASI runner");
                command.arg(&binary);
                command
            };
            let output = support::run_bounded_command(run, format!("run {label}"));
            assert_eq!(String::from_utf8_lossy(&output.stdout), expected, "{label}");
            let stderr = String::from_utf8_lossy(&output.stderr);
            let failures: Vec<_> = stderr
                .lines()
                .filter(|line| line.starts_with("hew: failure:"))
                .collect();
            assert_eq!(failures.len(), sites.len(), "{label}: {stderr}");
            for ((name, _), (line, failure)) in operations.iter().zip(sites.iter().zip(failures)) {
                assert!(
                    failure.starts_with("hew: failure: SignedMinDivNegOne (203) at ")
                        && failure.contains(&format!("signed_min_div.hew:{line}:")),
                    "{name} {label}: {failure}"
                );
            }
            assert_eq!(output.status.code(), Some(1), "{label}");
        }
    }
}

/// The path comes from the guest's environment. Opening the directory
/// remains a separate decision by the host.
#[test]
fn wasi_temporary_directory_needs_a_separate_grant() {
    require_wasi_runner();
    let dir = tempdir();
    let scratch = dir.path().join("scratch");
    fs::create_dir(&scratch).unwrap();
    fs::write(
        dir.path().join("temporary.hew"),
        r#"import std.os;
import std.fs;

fn main() {
    let tmp = os.temp_dir();
    println(tmp);
    if tmp == "/scratch" {
        match fs.write(tmp + "/message", "written") {
            .Ok(_) => println("granted"),
            .Err(_) => println("denied"),
        }
    }
    os.set_env("TMPDIR", "/").expect("guest root");
    assert(os.temp_dir() == "/");
}
"#,
    )
    .unwrap();
    for level in ["0", "2"] {
        let build = support::bounded_hew_command(
            [
                "build",
                "temporary.hew",
                "--target",
                "wasm32-wasi",
                "--opt-level",
                level,
                "-o",
                "temporary.wasm",
            ],
            dir.path(),
            "build guest temporary directory probe",
        );
        support::assert_success(&build, "compile guest temporary directory probe");
        for (configured, grant, expected) in [
            (false, false, "/tmp\n"),
            (true, false, "/scratch\ndenied\n"),
            (true, true, "/scratch\ngranted\n"),
        ] {
            let mut run = support::wasmtime::run_command().expect("WASI runner");
            run.current_dir(dir.path());
            if configured {
                run.args(["--env", "TMPDIR=/scratch/"]);
            }
            if grant {
                run.args(["--dir", "scratch::/scratch"]);
            }
            run.arg("temporary.wasm");
            let output = support::run_bounded_command(run, "temporary path and directory access");
            support::assert_success(&output, "temporary path and directory access");
            assert_eq!(output.stdout, expected.as_bytes());
            let message = scratch.join("message");
            if grant {
                assert_eq!(fs::read_to_string(&message).unwrap(), "written");
                fs::remove_file(message).unwrap();
            } else {
                assert!(!message.exists());
            }
        }
    }
}

/// An existing host file beside the program grants no access. Even a
/// preopened directory cannot override a generator's filesystem restrictions.
#[test]
fn wasi_file_paths_need_a_grant_and_respect_generator_policy() {
    require_wasi_runner();
    let dir = tempdir();
    fs::write(dir.path().join("input"), "héllo 🌲").unwrap();
    let source = dir.path().join("files.hew");
    fs::write(
        &source,
        r#"import std.fs;
import std.stream;
import std.path;

fn denied(error: fs.IoError) {
    match error {
        .NotFound(_) => println("missing"),
        .PermissionDenied(_) => println("denied"),
        _ => panic(f"unexpected error {error}"),
    }
}

fn main() {
    assert(!fs.exists("input") && !fs.is_file("input") && !fs.is_dir("."));
    if let .Ok(matches) = path.glob("inp*") {
        assert(matches.len() == 0);
        matches.close();
    }
    match fs.read("input") {
        .Err(error) => denied(error),
        .Ok(_) => panic("unexpected file access"),
    }
    match fs.open_read("input") {
        .Err(error) => denied(error),
        .Ok(_) => panic("unexpected read handle"),
    }
    match fs.open_write("output") {
        .Err(error) => denied(error),
        .Ok(_) => panic("unexpected write handle"),
    }
    let opened: Result<stream.Stream<Result<bytes, fs.IoError>>, fs.IoError> = stream.open("input");
    match opened {
        .Err(error) => denied(error),
        .Ok(_) => panic("unexpected stream"),
    }
}
"#,
    )
    .unwrap();
    let run = support::bounded_hew_command(
        ["run", "files.hew", "--target", "wasm32-wasi"],
        dir.path(),
        "run with no WASI preopens",
    );
    support::assert_success(&run, "ungranted guest file operations");
    let stdout = String::from_utf8_lossy(&run.stdout);
    assert_eq!(stdout, "missing\nmissing\nmissing\nmissing\n");
    assert!(!dir.path().join("output").exists());

    let build = support::bounded_hew_command(
        [
            "build",
            "files.hew",
            "--target",
            "wasm32-wasi",
            "-o",
            "files.wasm",
        ],
        dir.path(),
        "build guest file policy probe",
    );
    support::assert_success(&build, "compile guest file policy probe");
    let mut generator = support::wasmtime::run_command().expect("WASI runner");
    generator.current_dir(dir.path()).args([
        "--env",
        "HEW_GENERATE_POLICY=1",
        "--dir",
        ".",
        "files.wasm",
    ]);
    let run = support::run_bounded_command(generator, "run generator with a preopen");
    support::assert_success(&run, "generator file policy");
    assert_eq!(
        String::from_utf8_lossy(&run.stdout),
        "denied\ndenied\ndenied\ndenied\n"
    );
    assert!(!dir.path().join("output").exists());
}

/// Actual host files are visible only through an explicit WASI preopen. Unix
/// supplies the escape symlinks; the same WASI module also runs without grants.
#[test]
#[cfg(unix)]
fn supplied_directory_preopens_preserve_rooted_owners_under_wasi() {
    require_codegen();
    require_wasi_runner();
    let temporary = tempdir();
    let root = temporary.path().join("root");
    let outside = temporary.path().join("outside");
    fs::create_dir_all(root.join("child/nest")).unwrap();
    fs::create_dir(&outside).unwrap();
    let payload = vec![b'x'; 65536];
    fs::write(root.join("payload"), &payload).unwrap();
    fs::write(root.join("empty"), []).unwrap();
    fs::write(root.join("child/value"), b"inside").unwrap();
    fs::write(outside.join("value"), b"outside").unwrap();
    for (target, name) in [
        ("child/value", "contained"),
        ("contained", "safe-chain"),
        ("escape", "escape-chain"),
        ("../payload", "child/back"),
        ("../outside/value", "escape"),
        ("/outside/value", "absolute"),
        ("../outside", "escape-dir"),
    ] {
        std::os::unix::fs::symlink(target, root.join(name)).unwrap();
    }
    std::os::unix::fs::symlink(outside.join("value"), root.join("host-absolute")).unwrap();
    let source = repo_root().join("tests/vertical-slice/accept/wasi_directory_preopen.hew");
    for level in ["0", "2"] {
        for target in ["native", "wasm32-wasi"] {
            let extension = if target == "native" { "" } else { ".wasm" };
            let binary = temporary
                .path()
                .join(format!("directory-{target}-{level}{extension}"));
            let mut build = support::hew_command();
            build
                .current_dir(repo_root())
                .arg("build")
                .arg(&source)
                .args(["--opt-level", level, "-o"])
                .arg(&binary);
            if target != "native" {
                build.args(["--target", target]);
            }
            let compiled =
                support::run_bounded_command(build, format!("directory {target} O{level}"));
            support::assert_success(&compiled, "compile directory capability");
            let mut run = if target == "native" {
                Command::new(&binary)
            } else {
                let mut denied = support::wasmtime::run_command().expect("WASI runner");
                denied.arg(&binary);
                let denied = support::run_bounded_command(denied, "directory without preopens");
                assert!(
                    !denied.status.success(),
                    "missing grant must not acquire a directory"
                );
                assert!(denied.stdout.is_empty());
                let mut run = support::wasmtime::run_command().expect("WASI runner");
                run.arg("--dir")
                    .arg(format!("{}::root", root.display()))
                    .arg("--dir")
                    .arg(format!("{}::outside", outside.display()))
                    .arg(&binary);
                run
            };
            run.current_dir(temporary.path());
            let output =
                support::run_bounded_command(run, format!("supplied directory {target} O{level}"));
            support::assert_success(&output, "execute supplied directory capability");
            let expected = if target == "native" {
                "closed cancelled root\nsupplied directory remains rooted\n"
            } else {
                for name in ["new", "new-dir", "held"] {
                    assert!(!root.join(name).try_exists().unwrap());
                }
                "no numeric owner\nclosed cancelled root\nsupplied directory remains rooted\n"
            };
            assert_eq!(output.stdout, expected.as_bytes());
            assert_eq!(fs::read(root.join("copied")).unwrap(), payload);
            assert_eq!(fs::read(outside.join("value")).unwrap(), b"outside");
        }
    }
}

/// Wasmtime Preview 1 accepts the file sync and rename but cannot sync
/// a directory descriptor. Only the second run should make new bytes visible.
#[test]
fn atomic_write_distinguishes_a_missing_grant_from_an_unconfirmed_rename() {
    require_wasi_runner();
    let dir = tempdir();
    fs::write(
        dir.path().join("replace.hew"),
        r#"import std.fs;
fn main() {
    match fs.write_atomic("refused", b"never written", timeout: 0ns) {
        .Err(fs.CommitError.NotCommitted(fs.IoError.TimedOut(_))) => {}
        _ => panic("a refused replacement did not start"),
    }
    match fs.write_atomic("state", "next\0receipt") {
        .Err(fs.CommitError.NotCommitted(_)) => println("unchanged"),
        .Err(fs.CommitError.Uncertain(_)) => println("durability unknown"),
        .Err(_) => panic("unexpected commit error"),
        .Ok(()) => println("committed"),
    }
}
"#,
    )
    .unwrap();
    for level in ["0", "2"] {
        let build = support::bounded_hew_command(
            [
                "build",
                "replace.hew",
                "--target",
                "wasm32-wasi",
                "--opt-level",
                level,
                "-o",
                "replace.wasm",
            ],
            dir.path(),
            "compile atomic file replacement",
        );
        support::assert_success(&build, "build atomic file replacement");
        let root = tempdir();
        let path = root.path().join("state");
        fs::write(&path, b"before").unwrap();
        for (grant, status, expected) in [
            (false, "unchanged\n", b"before".as_slice()),
            (true, "durability unknown\n", b"next\0receipt".as_slice()),
        ] {
            let mut run = support::wasmtime::run_command().expect("WASI runner");
            run.current_dir(root.path());
            if grant {
                run.args(["--dir", "."]);
            }
            run.arg(dir.path().join("replace.wasm"));
            let result = support::run_bounded_command(run, "replace a guest file");
            support::assert_success(&result, "run atomic replacement");
            assert_eq!(result.stdout, status.as_bytes());
            assert_eq!(fs::read(&path).unwrap(), expected);
            assert_eq!(fs::read_dir(root.path()).unwrap().count(), 1);
        }
    }
}

/// Real failing filesystem operations classify to the same `IoError` variants
/// on a native directory and on a WASI preopen, whose raw errno spaces differ.
#[test]
#[cfg(unix)]
fn filesystem_errors_classify_identically_on_native_and_wasi() {
    use std::os::unix::fs::PermissionsExt;

    require_codegen();
    require_wasi_runner();
    let temporary = tempdir();
    let root = temporary.path().join("root");
    fs::create_dir_all(&root).unwrap();
    fs::write(root.join("present"), b"data").unwrap();
    let locked = root.join("locked");
    fs::write(&locked, b"secret").unwrap();
    fs::set_permissions(&locked, fs::Permissions::from_mode(0o000)).unwrap();
    // A process that bypasses file modes (such as root) cannot observe the
    // denial; drop the file so the case reports NotFound on both targets.
    let locked_line = if fs::read(&locked).is_ok() {
        fs::remove_file(&locked).unwrap();
        "locked: NotFound\n"
    } else {
        "locked: PermissionDenied\n"
    };
    let expected = format!(
        "present: ok 4\nmissing: NotFound\n{locked_line}not-a-directory: Message\nnested: NotFound\nabsent: NotFound\n"
    );
    let source = repo_root().join("tests/vertical-slice/accept/wasi_fs_error_classification.hew");
    for target in ["native", "wasm32-wasi"] {
        let extension = if target == "native" { "" } else { ".wasm" };
        let binary = temporary
            .path()
            .join(format!("classify-{target}{extension}"));
        let mut build = support::hew_command();
        build
            .current_dir(repo_root())
            .arg("build")
            .arg(&source)
            .arg("-o")
            .arg(&binary);
        if target != "native" {
            build.args(["--target", target]);
        }
        let compiled =
            support::run_bounded_command(build, format!("classification {target} build"));
        support::assert_success(&compiled, "compile filesystem error classification");
        let mut run = if target == "native" {
            Command::new(&binary)
        } else {
            let mut run = support::wasmtime::run_command().expect("WASI runner");
            run.arg("--dir")
                .arg(format!("{}::root", root.display()))
                .arg(&binary);
            run
        };
        run.current_dir(temporary.path());
        let output = support::run_bounded_command(run, format!("classification {target}"));
        support::assert_success(&output, "execute filesystem error classification");
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            expected,
            "{target} classification\nstderr:\n{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
    // Restore a mode the temporary directory can delete.
    let _ = fs::set_permissions(&locked, fs::Permissions::from_mode(0o600));
}

/// The raw-integer helpers read WASI preview1 codes under WASI, and do not
/// misread the POSIX or peer-platform codes that collide with them.
#[test]
fn raw_errno_helpers_use_the_wasi_errno_space() {
    require_wasi_runner();
    let source = repo_root().join("tests/vertical-slice/accept/wasi_errno_helpers.hew");
    let output = run_wasi_example(&source);
    support::assert_success(&output, "run WASI errno helpers");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "NotFound(44): No such file or directory\n\
         PermissionDenied(2): Permission denied\n\
         AlreadyExists(20): File exists\n\
         TimedOut(73): Operation timed out\n\
         Cancelled(11): Operation canceled\n\
         Message: OS error(17): Destination address required\n\
         Message: OS error(125): Success\n\
         NotFound(44): No such file or directory\n",
        "stderr:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn a_wasi_build_and_its_program_have_independent_deadlines() {
    let mut compiler = support::hew_command();
    compiler.args(["build", "--target", "wasm32-wasi"]);
    assert_eq!(
        support::command_timeout(&compiler),
        hew_testutil::DEFAULT_COMPILE_TIMEOUT
    );
    assert_eq!(
        support::command_timeout(support::hew_command().arg("run")),
        hew_testutil::DEFAULT_COMPILE_TIMEOUT + hew_testutil::DEFAULT_EXEC_TIMEOUT
    );
    assert_eq!(
        support::command_timeout(Command::new("guest").arg("build")),
        hew_testutil::DEFAULT_EXEC_TIMEOUT
    );
}

/// A core-acceptance case that runs as a wasm program: its source, the
/// environment and arguments it runs under, and what it must produce.
struct WasiCase {
    id: String,
    /// Its host supplies what plain WASI lacks.
    module_only: bool,
    timeout: std::time::Duration,
    source: PathBuf,
    fixtures: Option<PathBuf>,
    env: Vec<(String, String)>,
    argv: Vec<String>,
    stdout: String,
    exit: i64,
    reports: Option<String>,
}

fn wasi_cases() -> Vec<WasiCase> {
    let root = repo_root().join("tests/core-acceptance");
    let mut cases = Vec::new();
    for id in engine_cases(repo_root(), WASM_ENGINES) {
        let path = root.join("cases").join(id).with_extension("toml");
        let text = fs::read_to_string(&path).expect("read case manifest");
        let manifest: toml::Value = toml::from_str(&text).expect("valid case manifest");
        let case = &manifest["case"][0];
        let expected = &case["expected"];
        let stdout = match expected.get("stdout_file") {
            Some(file) => fs::read_to_string(root.join(file.as_str().expect("stdout_file path")))
                .expect("shared expected output"),
            None => expected["stdout"]
                .as_str()
                .expect("expected stdout")
                .to_owned(),
        };
        // A single-threaded engine runs the driver's virtual clock: the
        // schedule the case's driver row names, else first-in first-out.
        let schedule = case
            .get("deterministic")
            .and_then(toml::Value::as_str)
            .filter(|schedule| !schedule.is_empty())
            .unwrap_or("schedule=fifo");
        let module_only = case["engines"]
            .as_array()
            .is_some_and(|engines| engines.iter().any(|e| e.as_str() == Some("module")));
        // What only a module host supplies has no virtual clock.
        let mut env = Vec::new();
        if !module_only {
            env.push(("HEW_DETERMINISTIC".to_owned(), schedule.to_owned()));
        }
        if let Some(table) = case.get("env").and_then(toml::Value::as_table) {
            for (key, value) in table {
                env.push((
                    key.clone(),
                    value.as_str().expect("environment value").to_owned(),
                ));
            }
        }
        cases.push(WasiCase {
            timeout: std::time::Duration::from_secs(
                u64::try_from(
                    case["timeout_seconds"]
                        .as_integer()
                        .expect("execution timeout"),
                )
                .expect("nonnegative execution timeout"),
            ),
            id: case["id"].as_str().expect("case id").to_owned(),
            module_only,
            source: root.join(case["source"].as_str().expect("source path")),
            fixtures: case
                .get("fixtures")
                .map(|dir| root.join(dir.as_str().expect("fixture directory"))),
            env,
            argv: case
                .get("argv")
                .and_then(toml::Value::as_array)
                .map(|values| {
                    values
                        .iter()
                        .map(|value| value.as_str().expect("argument").to_owned())
                        .collect()
                })
                .unwrap_or_default(),
            stdout,
            exit: expected["exit"].as_integer().expect("expected exit"),
            reports: expected
                .get("reports")
                .and_then(toml::Value::as_str)
                .map(str::to_owned),
        });
    }
    cases
}

/// The cases this platform runs. A module and its result do not depend on the
/// host that compiled it, so Linux x86-64 runs every case. Elsewhere the cases
/// that read host files run, and a sample that covers building, linking and
/// starting modules there.
fn platform_cases() -> Vec<WasiCase> {
    let mut cases = wasi_cases();
    if !cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        let mut index = 0;
        cases.retain(|case| {
            index += 1;
            case.fixtures.is_some() || index % 16 == 0
        });
    }
    cases
}

/// How a shard runs its cases: a static module under wasmtime, or a side
/// module linked by the browser host against the shared runtime module.
#[derive(Clone, Copy, PartialEq)]
enum WasiEngine {
    Wasmtime,
    Host,
}

/// The shared runtime module `make wasm-runtime-debug` stages beside the
/// WASI runtime archive.
fn shared_runtime_module() -> PathBuf {
    let archive = hew_testutil::ensure_wasm_runtime_built().expect("WASI runtime archive");
    let module = archive.with_file_name("hew_runtime.wasm");
    assert!(
        module.is_file(),
        "{} is missing; run `make wasm-runtime-debug`",
        module.display()
    );
    module
}

fn host_command(runtime: &Path) -> Command {
    let mut command = Command::new("node");
    command
        .arg(repo_root().join("hew-wasm-host/bin/hew-wasm-run.mjs"))
        .arg("--runtime")
        .arg(runtime);
    command
}

/// The command that builds `source` as a static WASI module.
fn wasi_build(source: &Path, level: &str, module: &Path) -> Command {
    let mut build = support::hew_command();
    build.args([
        "build",
        source.to_str().expect("source path"),
        "--opt-level",
        level,
        "--target",
        "wasm32-wasi",
        "-o",
        module.to_str().expect("module path"),
    ]);
    build
}

/// wasmtime, starting a module as fast as this platform allows.
///
/// Each module links its own copy of the runtime, so the engine compiles
/// megabytes to run a few functions. Winch does that in about a quarter of
/// Cranelift's time. The other tests keep the default compiler that users get.
fn fast_wasi_runner() -> Command {
    if !cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        return support::wasmtime::run_command().expect("WASI runner");
    }
    // Winch's frames are larger, so deep recursion needs more engine stack to
    // reach Hew's own limit first.
    let mut command = support::wasmtime::run_command_with_stack(256 << 20).expect("WASI runner");
    command.args(["-C", "compiler=winch"]);
    command
}

/// Compile a case through `batch` as `hew build` would.
fn build_wasi_case(
    batch: &CompilerBatch,
    case: &WasiCase,
    level: &str,
    engine: WasiEngine,
    binary: &Path,
    label: &str,
) {
    let mut build = wasi_build(&case.source, level, binary);
    if engine == WasiEngine::Host {
        build.arg("--link=dynamic");
    }
    build_in_batch(batch, &build, label);
}

fn build_in_batch(batch: &CompilerBatch, build: &Command, label: &str) {
    let timeout = support::command_timeout(build);
    match batch.run(build, timeout).expect("answer from the compiler") {
        Ended::Completed(output) => {
            support::assert_success(&output, &format!("build {label}"));
        }
        Ended::TimedOut { stderr, .. } => panic!("build {label} timed out\n{stderr}"),
    }
}

/// Check stdout, exit status and program-end reports for one shard at one
/// optimization level. Report all mismatches together.
fn assert_wasi_shard(shard: usize, shards: usize, level: &str, engine: WasiEngine) {
    require_codegen();
    require_wasi_runner();
    let runtime = (engine == WasiEngine::Host).then(shared_runtime_module);
    let output_dir = tempdir();
    let batch = CompilerBatch::start(&hew_binary(), repo_root(), 1).expect("start the compiler");
    let mut failures = Vec::new();
    let mut ran = 0;
    // Deal the cases out in manifest order so every shard holds the same
    // number, give or take one; a hash of the id left some shards twice the
    // size of others.
    for (index, case) in platform_cases().into_iter().enumerate() {
        if index % shards != shard {
            continue;
        }
        ran += 1;
        if case.module_only && engine == WasiEngine::Wasmtime {
            continue;
        }
        let label = match engine {
            WasiEngine::Wasmtime => format!("{} wasm32-wasi O{level}", case.id),
            WasiEngine::Host => format!("{} wasm32-wasi side module O{level}", case.id),
        };
        let binary = output_dir.path().join(format!("{}-{level}.wasm", case.id));
        // CI builds each side module once for Node, Chromium and WebKit.
        // Keep the test-private path and guest argv[0] identical to a local build.
        if let (WasiEngine::Host, Some(dir)) = (engine, std::env::var_os("HEW_WASM_HOST_CASES")) {
            let module = PathBuf::from(dir).join(format!("{}-O{level}.wasm", case.id));
            if let Err(error) = fs::copy(&module, &binary) {
                failures.push(format!("{label}: copy {}: {error}", module.display()));
                continue;
            }
        } else {
            build_wasi_case(&batch, &case, level, engine, &binary, &label);
        }
        let mut run = match &runtime {
            Some(runtime) => host_command(runtime),
            None => fast_wasi_runner(),
        };
        for (key, value) in &case.env {
            run.args(["--env", &format!("{key}={value}")]);
        }
        // Match the native runner's fresh working directory for every
        // execution. Only fixture cases receive a guest filesystem grant.
        let inputs = tempdir();
        if let Some(source) = &case.fixtures {
            for entry in fs::read_dir(source).expect("read fixture directory") {
                let entry = entry.expect("read fixture entry");
                assert!(
                    entry.file_type().expect("inspect fixture").is_file(),
                    "expected a regular fixture file at {}",
                    entry.path().display()
                );
                fs::copy(entry.path(), inputs.path().join(entry.file_name()))
                    .expect("copy fixture into private working directory");
            }
            run.arg("--dir").arg(".");
        }
        run.arg(&binary).args(&case.argv).current_dir(inputs.path());
        let program = run.get_program().to_owned();
        let started = std::time::SystemTime::now();
        let output = support::try_run_bounded_command(run, format!("run {label}"), case.timeout)
            .unwrap_or_else(|error| panic!("{error}"));
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);
        if output.status.code().map(i64::from) != Some(case.exit) {
            failures.push(format!(
                "{label}: {}, expected exit {}\n{stderr}",
                hew_testutil::exit::describe(output.status, &program, started),
                case.exit
            ));
        } else if stdout != case.stdout {
            failures.push(format!(
                "{label}: stdout {stdout:?}, expected {:?}\n{stderr}",
                case.stdout
            ));
        } else if let Some(reports) = &case.reports {
            let actual = hew_testutil::program_end_reports(&stderr);
            if actual != *reports {
                failures.push(format!("{label}: reports {actual:?}, expected {reports:?}"));
            }
        }
    }
    assert!(ran > 0, "shard {shard} of {shards} selected no case");
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

macro_rules! wasi_shards {
    ($($name:ident),* $(,)?) => {
        const WASI_SHARDS: &[&str; WASI_SHARD_COUNT] =
            &[$(stringify!($name)),*];
        $(
            mod $name {
                use super::WasiEngine::{Host, Wasmtime};

                fn check(level: &str, engine: super::WasiEngine) {
                    let index = super::WASI_SHARDS.iter()
                        .position(|name| *name == stringify!($name))
                        .expect("registered WASI shard");
                    super::assert_wasi_shard(index, super::WASI_SHARDS.len(), level, engine);
                }

                #[test]
                fn o0() {
                    check("0", Wasmtime);
                }

                #[test]
                fn o2() {
                    check("2", Wasmtime);
                }

                #[test]
                fn host_o0() {
                    check("0", Host);
                }

                #[test]
                fn host_o2() {
                    check("2", Host);
                }
            }
        )*
    };
}

// Every level and engine uses the same case assignment. Give each its own
// nextest deadline: running them in sequence can exhaust the 300-second watchdog
// on a busy runner even when every program meets its own deadline.
wasi_shards!(
    wasi_manifest_shard_0,
    wasi_manifest_shard_1,
    wasi_manifest_shard_2,
    wasi_manifest_shard_3,
    wasi_manifest_shard_4,
    wasi_manifest_shard_5,
    wasi_manifest_shard_6,
    wasi_manifest_shard_7,
    wasi_manifest_shard_8,
    wasi_manifest_shard_9,
    wasi_manifest_shard_10,
    wasi_manifest_shard_11,
    wasi_manifest_shard_12,
    wasi_manifest_shard_13,
    wasi_manifest_shard_14,
    wasi_manifest_shard_15,
    wasi_manifest_shard_16,
    wasi_manifest_shard_17,
    wasi_manifest_shard_18,
    wasi_manifest_shard_19,
    wasi_manifest_shard_20,
    wasi_manifest_shard_21,
    wasi_manifest_shard_22,
    wasi_manifest_shard_23,
    wasi_manifest_shard_24,
    wasi_manifest_shard_25,
    wasi_manifest_shard_26,
    wasi_manifest_shard_27,
    wasi_manifest_shard_28,
    wasi_manifest_shard_29,
    wasi_manifest_shard_30,
    wasi_manifest_shard_31,
    wasi_manifest_shard_32,
    wasi_manifest_shard_33,
    wasi_manifest_shard_34,
    wasi_manifest_shard_35,
    wasi_manifest_shard_36,
    wasi_manifest_shard_37,
    wasi_manifest_shard_38,
    wasi_manifest_shard_39,
    wasi_manifest_shard_40,
    wasi_manifest_shard_41,
    wasi_manifest_shard_42,
    wasi_manifest_shard_43,
    wasi_manifest_shard_44,
    wasi_manifest_shard_45,
    wasi_manifest_shard_46,
    wasi_manifest_shard_47,
    wasi_manifest_shard_48,
    wasi_manifest_shard_49,
    wasi_manifest_shard_50,
    wasi_manifest_shard_51,
    wasi_manifest_shard_52,
    wasi_manifest_shard_53,
    wasi_manifest_shard_54,
    wasi_manifest_shard_55,
    wasi_manifest_shard_56,
    wasi_manifest_shard_57,
    wasi_manifest_shard_58,
    wasi_manifest_shard_59,
    wasi_manifest_shard_60,
    wasi_manifest_shard_61,
    wasi_manifest_shard_62,
    wasi_manifest_shard_63,
);

#[test]
fn toml_encoding_round_trips_under_wasi() {
    require_wasi_runner();

    let dir = support::tempdir();
    let source = dir.path().join("toml_wasi.hew");
    fs::write(
        &source,
        "import std.encoding.value;\n\
         \n\
         fn main() {\n\
         \x20   let doc = value.parse(\"[package]\\nname = \\\"hew\\\"\", .Toml).expect(\"valid TOML\");\n\
         \x20   let pkg = doc.get_field(\"package\").expect(\"table\").expect(\"present\");\n\
         \x20   let name = pkg.get_field(\"name\").expect(\"table\").expect(\"present\");\n\
         \x20   println(name.get<string>().expect(\"string\"));\n\
         }\n",
    )
    .expect("write TOML WASI parity source");

    let output = run_wasi_example(&source);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "hew run --target wasm32-wasi failed for TOML parity source\nstdout:\n{stdout}\nstderr:\n{stderr}",
    );
    assert_eq!(stdout.as_ref(), "hew\n", "stderr:\n{stderr}");
}

#[test]
fn json_value_implicit_close_runs_once_under_wasi() {
    require_wasi_runner();

    let dir = support::tempdir();
    let source = dir.path().join("json_implicit_close_wasi.hew");
    fs::write(
        &source,
        r#"import std.encoding.value;

fn main() {
    let nothing = value.null();
    println("json-implicit-close-ok");
}
"#,
    )
    .expect("write JSON implicit-close WASI source");

    let output = run_wasi_example(&source);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "JSON's implicit resource close must not recursively re-close its discharged FFI value\nstdout:\n{stdout}\nstderr:\n{stderr}",
    );
    assert_eq!(
        stdout.as_ref(),
        "json-implicit-close-ok\n",
        "stderr:\n{stderr}"
    );
}

// The layout-keyed `HashMap<Record, V>` / `HashSet<string>` runtime ABI
// (`hew_hashmap_*_layout` / `hew_hashset_*_layout`) is target-agnostic: the
// modules are not `cfg`-gated against wasm32 and codegen lowers their callees
// directly (no `WasmUnsupportedSubstrate` arm in `uses_wasm_excluded_symbol`).
// This pins the non-actor map/set surface end-to-end under the real WASI
// runtime with exact output, so a regression that re-gated the family or
// produced wrong-width descriptors would be caught here rather than slipping
// through as a documented-but-unproven claim.
//
// The same program is run natively below; the two stdouts must match
// byte-for-byte (native↔wasm parity).
const HASHMAP_HASHSET_LAYOUT_SOURCE: &str = r#"type Point {
    x: i64;
    y: i64;
}

fn main() {
    var m: HashMap<Point, i64> = HashMap.new();
    m.insert(Point { x: 1, y: 2 }, 10);
    m.insert(Point { x: 3, y: 4 }, 20);
    let n = m.len();
    println(f"len={n}");
    let hit = m.get(Point { x: 1, y: 2 });
    match hit {
        .Some(got) => println(f"get_present={got}"),
        .None => println("get_present=None"),
    }
    let miss = m.get(Point { x: 9, y: 9 });
    match miss {
        .Some(got) => println(f"get_absent={got}"),
        .None => println("get_absent=None"),
    }
    let has = m.contains_key(Point { x: 3, y: 4 });
    println(f"contains={has}");
    let rm = m.remove(Point { x: 1, y: 2 });
    match rm {
        .Some(v) => println(f"remove={v}"),
        .None => println("remove=None"),
    }
    let rm_again = m.remove(Point { x: 1, y: 2 });
    match rm_again {
        .Some(v) => println(f"remove_again={v}"),
        .None => println("remove_again=None"),
    }
    let n2 = m.len();
    println(f"len_after_remove={n2}");
    var s: HashSet<string> = HashSet.new();
    s.insert("alpha");
    s.insert("beta");
    s.insert("alpha");
    let sn = s.len();
    println(f"set_len={sn}");
    let shas = s.contains("alpha");
    println(f"set_contains={shas}");
    let srm = s.remove("beta");
    println(f"set_remove={srm}");
    let shas_missing = s.contains("beta");
    println(f"set_contains_removed={shas_missing}");
    let sn2 = s.len();
    println(f"set_len_after_remove={sn2}");
}
"#;

const HASHMAP_HASHSET_LAYOUT_EXPECTED: &str = "len=2\n\
     get_present=10\n\
     get_absent=None\n\
     contains=true\n\
     remove=10\n\
     remove_again=None\n\
     len_after_remove=1\n\
     set_len=2\n\
     set_contains=true\n\
     set_remove=true\n\
     set_contains_removed=false\n\
     set_len_after_remove=1\n";

#[test]
fn wasm_hashmap_hashset_layout_run_pass() {
    require_wasi_runner();

    let dir = support::tempdir();
    let source = dir.path().join("hashmap_hashset_layout_wasi.hew");
    fs::write(&source, HASHMAP_HASHSET_LAYOUT_SOURCE).expect("write map/set layout WASI source");

    let output = run_wasi_example(&source);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "hew run --target wasm32-wasi failed for HashMap/HashSet layout source\nstdout:\n{stdout}\nstderr:\n{stderr}",
    );
    assert_eq!(
        stdout.as_ref(),
        HASHMAP_HASHSET_LAYOUT_EXPECTED,
        "wasm32 HashMap/HashSet layout output mismatch\nstderr:\n{stderr}",
    );
}

// Native↔wasm parity: the same layout-keyed map/set program must produce
// byte-identical output on the native target.  This is the parity half of the
// run-pass above — it fails if the descriptor width or ABI diverges between
// targets rather than only when wasm regresses in isolation.
#[test]
fn native_hashmap_hashset_layout_matches_wasi_output() {
    support::require_codegen();

    let dir = support::tempdir();
    let source = dir.path().join("hashmap_hashset_layout_native.hew");
    fs::write(&source, HASHMAP_HASHSET_LAYOUT_SOURCE).expect("write map/set layout native source");

    let output = support::run_bounded_hew_run(&source, dir.path());
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "hew run (native) failed for HashMap/HashSet layout source\nstdout:\n{stdout}\nstderr:\n{stderr}",
    );
    assert_eq!(
        stdout.as_ref(),
        HASHMAP_HASHSET_LAYOUT_EXPECTED,
        "native HashMap/HashSet layout output mismatch\nstderr:\n{stderr}",
    );
}

// Ownership / drop-path parity for the string-keyed/valued layout surface.
//
// String elements carry header-aware reference counts, so the descriptor
// `drop_fn` (`hew_string_drop`) and clone thunk (`hew_string_clone`) MUST run
// correctly on each ownership transition:
//   * overwrite releases the OLD value buffer and stores the new one;
//   * remove releases the entry's key+value buffers;
//   * scope exit frees the remaining storage.
//
// The exact drop-count assertions for those transitions live at the FFI
// boundary (`hew-runtime/tests/hashmap_layout_string_refcount_ladder.rs`,
// which asserts the visible rc ladder `1→2→1→0` over the SAME ungated
// `hew_hashmap_clone_layout` / `hew_hashset_free_layout` symbols this WASI
// program links). Here the proof is behavioural and runs under wasmtime: the
// post-overwrite and post-remove reads must observe EXACTLY the surviving
// values. An inert drop thunk would leak (caught by the native rc ladder); a
// double-free / use-after-free of a released string buffer would trap under
// wasmtime and fail this run. Native and wasm stdout must match byte-for-byte.
const HASHMAP_HASHSET_OWNERSHIP_SOURCE: &str = r#"fn main() {
    var m: HashMap<string, string> = HashMap.new();
    m.insert("alpha", "first");
    m.insert("beta", "second");

    // Overwrite releases the old "first" buffer and stores "third".
    m.insert("alpha", "third");
    let a = m.get("alpha");
    match a {
        .Some(val) => println(f"alpha={val}"),
        .None => println("alpha=None"),
    }
    // The untouched entry must still read its original value.
    let bv = m.get("beta");
    match bv {
        .Some(val) => println(f"beta={val}"),
        .None => println("beta=None"),
    }

    // Remove releases beta's key+value buffers.
    let removed = m.remove("beta");
    match removed {
        .Some(val) => println(f"removed={val}"),
        .None => println("removed=None"),
    }
    let b = m.get("beta");
    match b {
        .Some(val) => println(f"beta_after={val}"),
        .None => println("beta_after=None"),
    }
    let n = m.len();
    println(f"map_len={n}");

    // String set: insert/remove exercise hew_string_drop on the element.
    var s: HashSet<string> = HashSet.new();
    s.insert("x");
    s.insert("y");
    s.insert("z");
    let srm = s.remove("y");
    println(f"set_remove={srm}");
    let has_y = s.contains("y");
    println(f"set_has_removed={has_y}");
    let has_x = s.contains("x");
    println(f"set_has_kept={has_x}");
    let sn = s.len();
    println(f"set_len={sn}");
}
"#;

const HASHMAP_HASHSET_OWNERSHIP_EXPECTED: &str = "alpha=third\n\
     beta=second\n\
     removed=second\n\
     beta_after=None\n\
     map_len=1\n\
     set_remove=true\n\
     set_has_removed=false\n\
     set_has_kept=true\n\
     set_len=2\n";

#[test]
fn wasm_hashmap_hashset_layout_ownership_run_pass() {
    require_wasi_runner();

    let dir = support::tempdir();
    let source = dir.path().join("hashmap_hashset_ownership_wasi.hew");
    fs::write(&source, HASHMAP_HASHSET_OWNERSHIP_SOURCE)
        .expect("write map/set ownership WASI source");

    let output = run_wasi_example(&source);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "hew run --target wasm32-wasi failed for HashMap/HashSet ownership source\nstdout:\n{stdout}\nstderr:\n{stderr}",
    );
    assert_eq!(
        stdout.as_ref(),
        HASHMAP_HASHSET_OWNERSHIP_EXPECTED,
        "wasm32 HashMap/HashSet ownership output mismatch\nstderr:\n{stderr}",
    );
}

#[test]
fn native_hashmap_hashset_ownership_matches_wasi_output() {
    support::require_codegen();

    let dir = support::tempdir();
    let source = dir.path().join("hashmap_hashset_ownership_native.hew");
    fs::write(&source, HASHMAP_HASHSET_OWNERSHIP_SOURCE)
        .expect("write map/set ownership native source");

    let output = support::run_bounded_hew_run(&source, dir.path());
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "hew run (native) failed for HashMap/HashSet ownership source\nstdout:\n{stdout}\nstderr:\n{stderr}",
    );
    assert_eq!(
        stdout.as_ref(),
        HASHMAP_HASHSET_OWNERSHIP_EXPECTED,
        "native HashMap/HashSet ownership output mismatch\nstderr:\n{stderr}",
    );
}

// Check elapsed time so a no-op sleep cannot pass by printing in order.
const COOPERATIVE_SLEEP_SOURCE: &str = r"fn main() {
    let start = instant.now();
    sleep(50ms);
    println(start.elapsed().millis() >= 50);
}
";

const COOPERATIVE_SLEEP_EXPECTED: &str = "true\n";

#[test]
fn wasm_cooperative_sleep_parks_and_resumes() {
    require_wasi_runner();

    let dir = support::tempdir();
    let source = dir.path().join("cooperative_sleep_wasi.hew");
    fs::write(&source, COOPERATIVE_SLEEP_SOURCE).expect("write cooperative sleep WASI source");

    let output = run_wasi_example(&source);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "hew run --target wasm32-wasi failed for the cooperative sleep source; a parked sleep \
         that never resumes hangs or traps here\nstdout:\n{stdout}\nstderr:\n{stderr}",
    );
    assert_eq!(
        stdout.as_ref(),
        COOPERATIVE_SLEEP_EXPECTED,
        "wasm32 cooperative sleep output mismatch\nstderr:\n{stderr}",
    );
}

// Native↔wasm parity half of the sleep probe: the same program must produce
// byte-identical stdout natively, so the cooperative wasm timer is pinned to
// real runtime semantics rather than to whatever wasm happens to emit.
#[test]
fn native_cooperative_sleep_matches_wasi_output() {
    support::require_codegen();

    let dir = support::tempdir();
    let source = dir.path().join("cooperative_sleep_native.hew");
    fs::write(&source, COOPERATIVE_SLEEP_SOURCE).expect("write cooperative sleep native source");

    let output = support::run_bounded_hew_run(&source, dir.path());
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert!(
        output.status.success(),
        "hew run (native) failed for the cooperative sleep source\nstdout:\n{stdout}\nstderr:\n{stderr}",
    );
    assert_eq!(
        stdout.as_ref(),
        COOPERATIVE_SLEEP_EXPECTED,
        "native cooperative sleep output mismatch\nstderr:\n{stderr}",
    );
}

// Wait for the first delivery on both targets. Later ticks must never
// block on a full pipe after the receiver has returned.
const PERIODIC_SOURCE: &str = r#"import std.stream;

actor Pulse {
    let ready: stream.Sink<i64>;
    var count: i64 = 0;

    #[every(20ms)]
    receive fn tick() {
        count += 1;
        println(f"tick {count}");
        if count == 1 {
            ready.send(count).expect("send");
        }
    }
}

fn main() {
    let (ready_tx, ready_rx): (stream.Sink<i64>, stream.Stream<i64>) = match stream.pipe(1) {
        .Ok(pair) => pair,
        .Err(error) => panic(to_string(error)),
    };
    println("starting");
    let _p = spawn Pulse { ready: ready_tx, count: 0 };
    let _ = ready_rx.recv();
    println("done");
}
"#;

/// Ticks must start at one and remain contiguous. Shutdown may race a later tick.
fn periodic_run_shape(stdout: &str) -> (usize, bool) {
    let mut ticks = 0usize;
    let mut saw_done = false;
    let mut lines = stdout.lines();
    assert_eq!(
        lines.next(),
        Some("starting"),
        "the start line comes first\nstdout:\n{stdout}"
    );
    for line in lines {
        if let Some(number) = line.strip_prefix("tick ") {
            ticks += 1;
            assert_eq!(
                number.parse::<usize>().ok(),
                Some(ticks),
                "periodic ticks must be contiguous from 1\nstdout:\n{stdout}"
            );
        } else if line == "done" {
            saw_done = true;
        } else {
            panic!("unexpected line {line:?}\nstdout:\n{stdout}");
        }
    }
    (ticks, saw_done)
}

/// Recurring ticks must not keep the process alive after the root returns.
#[test]
fn actor_periodic_timer_reaches_quiescence_on_native_and_wasi() {
    require_wasi_runner();
    support::require_codegen();

    let dir = support::tempdir();
    let source = dir.path().join("cooperative_periodic_parity.hew");
    fs::write(&source, PERIODIC_SOURCE).expect("write periodic parity source");

    let native = support::run_bounded_hew_run(&source, dir.path());
    let wasi = run_wasi_example(&source);

    let native_stdout = String::from_utf8_lossy(&native.stdout);
    let wasi_stdout = String::from_utf8_lossy(&wasi.stdout);
    let wasi_stderr = String::from_utf8_lossy(&wasi.stderr);

    let (native_ticks, native_done) = periodic_run_shape(&native_stdout);
    let (wasi_ticks, wasi_done) = periodic_run_shape(&wasi_stdout);

    assert!(
        native_ticks >= 1 && native_done,
        "the native periodic handler must fire and the run must finish\nstdout:\n{native_stdout}"
    );
    assert!(
        wasi_ticks >= 1 && wasi_done,
        "the WASI periodic handler must fire and the run must reach quiescence\nstdout:\n{wasi_stdout}\nstderr:\n{wasi_stderr}"
    );
    assert_eq!(
        wasi.status.code(),
        native.status.code(),
        "WASI periodic exit status must match native\nWASI stderr:\n{wasi_stderr}"
    );
    assert_eq!(
        wasi.status.code(),
        Some(0),
        "a periodic actor must not need a timeout to end\nWASI stderr:\n{wasi_stderr}"
    );
}

#[test]
fn wasi_run_timeout_terminates_a_non_terminating_program() {
    require_wasi_runner();

    let dir = support::tempdir();
    let source = dir.path().join("timeout_wasi.hew");
    fs::write(
        &source,
        "fn main() {\n    var i = 0;\n    loop {\n        i = i + 1;\n    }\n}\n",
    )
    .expect("write source");

    let output = Command::new(hew_binary())
        .args(["run", "--timeout", "1"])
        .arg(&source)
        .arg("--target")
        .arg("wasm32-wasi")
        .current_dir(dir.path())
        .output()
        .expect("run hew --target wasm32-wasi --timeout");
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert_eq!(
        output.status.code(),
        Some(1),
        "timeout should exit with code 1\nstderr:\n{stderr}",
    );
    assert!(
        stderr.contains("error[E_COMMAND_FAILED]: program timed out after 1s"),
        "expected explicit timeout diagnostic\nstderr:\n{stderr}",
    );
}

/// Standard input reads are waiting calls natively; under WASI the read
/// completes at submission. Both must hand out the same lines, keep an empty
/// line distinct from end of input, and return the unterminated tail.
#[test]
fn stdin_lines_and_read_all_match_on_native_and_wasi() {
    use std::io::Write;
    use std::process::Stdio;

    let dir = tempdir();
    let source = dir.path().join("stdin_lines.hew");
    fs::write(
        &source,
        r#"import std.io;

fn main() {
    let first = io.read_line().expect("standard I/O");
    let second = io.read_line().expect("standard I/O");
    println(f"first={first ?? "<none>"}");
    println(f"second={second ?? "<none>"}");
    let rest = io.read_all().expect("standard I/O");
    println(f"rest=[{rest}]");
    let after = io.read_line().expect("standard I/O");
    println(f"after={after ?? "<none>"}");
}
"#,
    )
    .expect("write stdin source");
    let source = source.to_str().expect("source path must be valid UTF-8");

    let run = |args: &[&str], input: &[u8]| {
        let mut child = support::hew_command()
            .args(args)
            .current_dir(repo_root())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("spawn hew");
        child
            .stdin
            .take()
            .expect("piped stdin")
            .write_all(input)
            .expect("write stdin");
        let output = child.wait_with_output().expect("wait for hew");
        assert!(
            output.status.success(),
            "{args:?} failed\n{}",
            support::describe_output(&output)
        );
        String::from_utf8(output.stdout).expect("UTF-8 stdout")
    };
    let cases: [(&[u8], &str); 2] = [
        (
            b"alpha\r\n\ngamma\ndelta",
            "first=alpha\nsecond=\nrest=[gamma\ndelta]\nafter=<none>\n",
        ),
        (b"", "first=<none>\nsecond=<none>\nrest=[]\nafter=<none>\n"),
    ];

    require_codegen();
    for (input, expected) in cases {
        assert_eq!(run(&["run", source], input), expected, "native");
    }
    require_wasi_runner();
    for (input, expected) in cases {
        assert_eq!(
            run(&["run", source, "--target", "wasm32-wasi"], input),
            expected,
            "wasm32-wasi"
        );
    }
}

/// Stack exhaustion fails with `StackOverflow` under WASI as natively: the
/// module's entry checks fire before wasmtime's own call-stack limit, so a
/// supervisor restarts the recursing actor and an unsupervised root exits 1.
#[test]
fn stack_overflow_is_a_supervisable_failure_under_wasi() {
    require_codegen();
    require_wasi_runner();
    let cases = repo_root().join("tests/core-acceptance/cases");
    let run = |name: &str| {
        let source = cases.join(name);
        let source = source.to_str().expect("case path must be valid UTF-8");
        run_hew_in(repo_root(), &["run", source, "--target", "wasm32-wasi"])
    };

    let supervised = run("stack-overflow-supervised-restart.hew");
    assert!(
        supervised.status.success(),
        "stderr:\n{}",
        String::from_utf8_lossy(&supervised.stderr)
    );
    assert_eq!(
        String::from_utf8_lossy(&supervised.stdout),
        "10000\n10000\nunbounded cleanup ran\nwalker overflowed\n0\n10000\n10000\nprocess continued\n"
    );

    let root = run("stack-overflow-unsupervised-root.hew");
    assert_eq!(root.status.code(), Some(1));
    assert_eq!(
        String::from_utf8_lossy(&root.stdout),
        "descending\nmain cleanup ran\n"
    );
    assert!(String::from_utf8_lossy(&root.stderr).contains("hew: failure: StackOverflow (215)"));
}

/// Pure-Hew `std.net.ipnet`, `std.uuid`, and WASI-enabled `std.net.url` produce
/// identical behaviour across native compilation and `wasmtime` (`wasm32-wasi`).
#[test]
fn ipnet_uuid_and_url_run_on_native_and_wasi() {
    require_wasi_runner();
    support::require_codegen();

    let dir = support::tempdir();
    let source = dir.path().join("ipnet_uuid_url_parity.hew");
    fs::write(
        &source,
        r#"import std.net.ipnet;
import std.net.url;
import std.uuid;

fn main() {
    // std.net.ipnet (pure Hew)
    println(ipnet.is_valid("192.168.1.1"));
    println(ipnet.is_valid("192.168.01.1"));
    println(ipnet.is_valid("fe80::1%eth0"));
    println(ipnet.is_v4("127.0.0.1"));
    println(ipnet.is_v6("2001:db8::1"));
    println(ipnet.is_loopback("::1"));
    println(ipnet.is_private("172.16.5.4"));
    println(ipnet.cidr_contains("10.0.0.0/8", "10.1.2.3").expect("v4 contains"));
    println(ipnet.cidr_contains("2001:db8:8000::/33", "2001:db8:ffff::1").expect("v6 contains"));
    println(ipnet.cidr_network("2001:db8:abcd:0012:ffff::1/64").expect("v6 network"));
    println(ipnet.cidr_network("::ffff:192.0.2.128/120").expect("v6 mapped network"));
    println(ipnet.cidr_broadcast("192.0.2.129/25").expect("v4 ok").expect("v4 bcast"));
    println(ipnet.cidr_hosts("192.168.0.0/31").expect("v4 /31 hosts"));

    // std.uuid (is_valid pure Hew + v4/v7 WASI/native FFI)
    println(uuid.is_valid("550e8400-e29b-41d4-a716-446655440000"));
    println(uuid.is_valid("550e8400e29b41d4a716446655440000"));
    println(uuid.is_valid("{550e8400-e29b-41d4-a716-446655440000}"));
    println(uuid.is_valid("urn:uuid:550e8400-e29b-41d4-a716-446655440000"));
    println(uuid.is_valid("{550e8400e29b41d4a716446655440000}"));

    let v4_a = uuid.v4();
    let v4_b = uuid.v4();
    println(uuid.is_valid(v4_a) && v4_a.len() == 36 && v4_a != v4_b && v4_a[14] == '4');
    let v7 = uuid.v7();
    println(uuid.is_valid(v7) && v7.len() == 36 && v7[14] == '7');

    // std.net.url (url = "2" FFI + pure-Hew percent-coding)
    let parsed = url.parse("https://example.test:8443/a/b?x=1#frag").expect("valid URL");
    let joined = parsed.resolve("../c?d=2").expect("resolved URL");
    println(
        parsed.scheme() + "|" + parsed.host() + "|" + parsed.path()
            + "|" + parsed.query() + "|" + parsed.fragment(),
    );
    println(parsed.port().expect("explicit port"));
    println(joined.to_string());
    joined.close();
    parsed.close();
    println(url.encode("a=1 b"));
    println(url.decode("a%3D1%20b").expect("decoded"));
}
"#,
    )
    .expect("write ipnet/uuid/url parity probe");

    let native = support::run_bounded_hew_run(&source, dir.path());
    let wasi = run_wasi_example(&source);

    let native_stdout = String::from_utf8_lossy(&native.stdout);
    let wasi_stdout = String::from_utf8_lossy(&wasi.stdout);
    let native_stderr = String::from_utf8_lossy(&native.stderr);
    let wasi_stderr = String::from_utf8_lossy(&wasi.stderr);

    assert!(
        native.status.success(),
        "native failed\nstdout:\n{native_stdout}\nstderr:\n{native_stderr}"
    );
    assert!(
        wasi.status.success(),
        "wasi failed\nstdout:\n{wasi_stdout}\nstderr:\n{wasi_stderr}"
    );
    assert_eq!(
        native_stdout,
        "true\nfalse\nfalse\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue\n2001:db8:abcd:12::\n::ffff:192.0.2.0\n192.0.2.255\n2\ntrue\ntrue\ntrue\ntrue\nfalse\ntrue\ntrue\nhttps|example.test|/a/b|x=1|frag\n8443\nhttps://example.test:8443/c?d=2\na%3D1%20b\na=1 b\n"
    );
    assert_eq!(
        wasi_stdout, native_stdout,
        "WASI stdout must match native\nWASI stderr:\n{wasi_stderr}"
    );
}

/// Pure-Rust `hew-std` codecs (`compress`, `markdown`, `msgpack`, `protobuf`,
/// `xml`) produce identical results on native and `wasmtime` (`wasm32-wasi`).
#[test]
fn pure_rust_codecs_run_on_native_and_wasi() {
    require_wasi_runner();
    support::require_codegen();

    let dir = support::tempdir();
    let source = dir.path().join("codecs_parity.hew");
    fs::write(
        &source,
        r##"import std.encoding.compress;
import std.encoding.markdown;
import std.encoding.msgpack;
import std.encoding.protobuf;
import std.encoding.xml;

type Packet {
    label: string;
    count: i64;
}

fn main() {
    // std.encoding.compress (gzip, deflate, zlib + cap check)
    let raw = "Hew pure-Rust codecs on WASI".to_bytes();
    let gz = compress.compress(raw, .Gzip).expect("gzip compress");
    let gz_out = compress.decompress(gz, .Gzip, 1024).expect("gzip decompress");
    let def = compress.compress(raw, .Deflate).expect("deflate compress");
    let def_out = compress.decompress(def, .Deflate, 1024).expect("deflate decompress");
    let zl = compress.compress(raw, .Zlib).expect("zlib compress");
    let zl_out = compress.decompress(zl, .Zlib, 1024).expect("zlib decompress");
    println(gz_out.len() == raw.len() && def_out.len() == raw.len() && zl_out.len() == raw.len());
    println(compress.decompress(gz, .Gzip, 4).is_err());
    // Every gzip member under one limit; bytes after the data are refused.
    var members = gz;
    members.append(gz);
    println(compress.decompress(members, .Gzip, 1024).expect("two members").len() == 2 * raw.len());
    println(compress.decompress(members, .Gzip, raw.len() + 1).is_err());
    var padded = members;
    padded.append(b"\x00\x00\x00\x00");
    println(compress.decompress(padded, .Gzip, 1024).expect("zero padding").len() == 2 * raw.len());
    var trailing = zl;
    trailing.append(b"junk");
    println(compress.decompress(trailing, .Zlib, 1024).is_err());

    // std.encoding.markdown (raw + sanitized XSS stripping)
    println(markdown.to_html("# Hi **WASI**", .Trusted).trim());
    println(markdown.to_html("[ok](https://example.test) [bad](javascript:alert(1))").trim());

    // std.encoding.msgpack (JSON bridge + typed wire encode/decode)
    let packed = msgpack.from_json("{\"n\":7}").expect("msgpack from_json");
    println(msgpack.to_json(packed).expect("msgpack to_json"));
    let typed_bytes = msgpack.encode(Packet { label: "wasi", count: 9 });
    let decoded = msgpack.decode<Packet>(typed_bytes).expect("msgpack decode");
    println(f"{decoded.label}:{decoded.count}");

    // std.encoding.protobuf (dynamic fields)
    let msg = protobuf.new();
    msg.set_varint(1, 42);
    msg.set_string(2, "hew");
    let text = msg.get_string(2).expect("string field");
    println(f"{msg.has_field(1)}:{msg.get_varint(1, 0)}:{text}");
    msg.close();

    // std.encoding.xml (parse, inspect, serialize, well-formedness)
    let doc = xml.parse("<root id=\"7\"><item>ok</item></root>").expect("xml parse");
    println(doc.get_attribute("id").expect("id attribute") + "|" + doc.to_string());
    println(xml.parse("<unclosed").is_ok());
    doc.close();
}
"##,
    )
    .expect("write codecs parity probe");

    let native = support::run_bounded_hew_run(&source, dir.path());
    let wasi = run_wasi_example(&source);

    let native_stdout = String::from_utf8_lossy(&native.stdout);
    let wasi_stdout = String::from_utf8_lossy(&wasi.stdout);
    let native_stderr = String::from_utf8_lossy(&native.stderr);
    let wasi_stderr = String::from_utf8_lossy(&wasi.stderr);

    assert!(
        native.status.success(),
        "native failed\nstdout:\n{native_stdout}\nstderr:\n{native_stderr}"
    );
    assert!(
        wasi.status.success(),
        "wasi failed\nstdout:\n{wasi_stdout}\nstderr:\n{wasi_stderr}"
    );
    assert_eq!(
        native_stdout,
        "true\ntrue\ntrue\ntrue\ntrue\ntrue\n<h1>Hi <strong>WASI</strong></h1>\n<p><a href=\"https://example.test\">ok</a> <a href=\"about:blank#refused\">bad</a></p>\n{\"n\":7}\nwasi:9\ntrue:42:hew\n7|<root id=\"7\"><item>ok</item></root>\nfalse\n"
    );
    assert_eq!(
        wasi_stdout, native_stdout,
        "WASI stdout must match native\nWASI stderr:\n{wasi_stderr}"
    );
}

fn build_side_module(dir: &Path, name: &str, source: &str) -> PathBuf {
    let path = dir.join(format!("{name}.hew"));
    fs::write(&path, source).expect("write host probe");
    let module = dir.join(format!("{name}.wasm"));
    let mut build = support::hew_command();
    build.current_dir(dir).args([
        "build",
        path.to_str().expect("source path"),
        "--target",
        "wasm32-wasi",
        "--link=dynamic",
        "-o",
        module.to_str().expect("module path"),
    ]);
    let output = support::run_bounded_command(build, format!("build {name}"));
    support::assert_success(&output, &format!("build {name}"));
    module
}

/// The browser host gives a program its stdin buffer, an in-memory copy of the
/// preopened directory, and a clock that sleeps by moving forward.
#[test]
fn host_supplies_stdin_files_and_virtual_time() {
    require_codegen();
    require_wasi_runner();
    let runtime = shared_runtime_module();
    let dir = tempdir();
    let module = build_side_module(
        dir.path(),
        "host_io",
        r#"import std.fs;
import std.io;

fn main() {
    var count = 0;
    loop {
        match io.read_line().expect("stdin") {
            .Some(line) => {
                count = count + 1;
                println(f"line {count}: {line}");
            },
            .None => break,
        }
    }
    println(fs.read("given.txt").expect("read fixture"));
    fs.write("made.txt", "written in memory").expect("write");
    println(fs.read("made.txt").expect("read back"));
    for name in fs.list_dir(".").expect("list") {
        println(name);
    }
    let start = instant.now();
    sleep(3600s);
    println(start.elapsed() >= 3600s);
}
"#,
    );
    let inputs = tempdir();
    fs::write(inputs.path().join("given.txt"), "from the host").expect("write fixture");
    let stdin = dir.path().join("stdin.txt");
    fs::write(&stdin, "first\nsecond").expect("write stdin");
    let mut run = host_command(&runtime);
    run.args(["--dir", "."])
        .arg("--stdin")
        .arg(&stdin)
        .arg(&module)
        .current_dir(inputs.path());
    let output = support::run_bounded_command(run, "host I/O probe".to_owned());
    support::assert_success(&output, "host I/O probe");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "line 1: first\nline 2: second\nfrom the host\nwritten in memory\n\
         given.txt\nmade.txt\ntrue\n"
    );
    assert!(
        !inputs.path().join("made.txt").exists(),
        "the program's writes stay in memory"
    );
}

/// A program that never yields is stopped by the time budget.
#[test]
fn host_stops_a_program_at_its_time_budget() {
    require_codegen();
    require_wasi_runner();
    let runtime = shared_runtime_module();
    let dir = tempdir();
    let module = build_side_module(
        dir.path(),
        "host_spin",
        "fn main() {\n    var n = 0;\n    loop {\n        n = n + 1;\n    }\n}\n",
    );
    let mut run = host_command(&runtime);
    run.args(["--time-limit-ms", "300"]).arg(&module);
    let output = support::run_bounded_command(run, "host budget probe".to_owned());
    assert_eq!(
        output.status.code(),
        Some(124),
        "{}",
        support::describe_output(&output)
    );
    assert_eq!(output.stderr, b"error: time budget exceeded\n");
}

/// Non-constant `std.math.powi` lowers to LLVM's `__powidf2` compiler-rt
/// helper at O2, which `hew_runtime.wasm` must export for dynamic side modules.
#[test]
fn side_module_links_and_runs_non_constant_powi() {
    require_codegen();
    require_wasi_runner();
    let runtime = shared_runtime_module();
    let dir = tempdir();
    let source_path = dir.path().join("host_powi.hew");
    fs::write(
        &source_path,
        r#"import std.io;
import std.math;

fn main() {
    let base_line = io.read_line().expect("stdin").expect("base");
    let exp_line = io.read_line().expect("stdin").expect("exponent");
    let base: f64 = base_line.len() as f64;
    let exp: i32 = exp_line.len() as i32;
    println(math.powi(base, exp) as i64);
}
"#,
    )
    .expect("write powi probe");
    let module = dir.path().join("host_powi.wasm");
    let mut build = support::hew_command();
    build.current_dir(dir.path()).args([
        "build",
        source_path.to_str().expect("source path"),
        "--target",
        "wasm32-wasi",
        "--link=dynamic",
        "--opt-level",
        "2",
        "-o",
        module.to_str().expect("module path"),
    ]);
    let build_output = support::run_bounded_command(build, "build host_powi O2".to_owned());
    support::assert_success(&build_output, "build host_powi O2");

    // Confirm O2 kept a real dynamic import of `env.__powidf2` instead of
    // constant-folding the call away.
    let side_bytes = fs::read(&module).expect("read linked side module");
    let mut imports_powidf2 = false;
    for payload in wasmparser::Parser::new(0).parse_all(&side_bytes) {
        if let wasmparser::Payload::ImportSection(reader) = payload.expect("valid wasm payload") {
            for import in reader.into_imports() {
                let import = import.expect("valid wasm import");
                if import.module == "env"
                    && import.name == "__powidf2"
                    && matches!(import.ty, wasmparser::TypeRef::Func(_))
                {
                    imports_powidf2 = true;
                }
            }
        }
    }
    assert!(
        imports_powidf2,
        "O2 side module must import env.__powidf2 for runtime std.math.powi"
    );

    let stdin = dir.path().join("powi.txt");
    fs::write(&stdin, "aaa\nbbbb\n").expect("write stdin");
    let mut run = host_command(&runtime);
    run.arg("--stdin").arg(&stdin).arg(&module);
    let output = support::run_bounded_command(run, "host powi probe".to_owned());
    support::assert_success(&output, "host powi probe");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "81\n");
}

#[test]
fn open_wire_enum_preserves_unknown_keys_and_rejects_encoding() {
    require_wasi_runner();
    let source = repo_root().join("tests/vertical-slice/accept/wire_cbor_open_enum.hew");
    let output = run_wasi_example(&source);
    support::assert_success(&output, "run WASI open wire enum");
    assert_eq!(
        output.stdout,
        b"unknown\nunknown\nunknown\nunknown\nknown\n42\n"
    );
}
