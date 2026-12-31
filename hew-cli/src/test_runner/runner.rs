//! Execute discovered test cases via the native compilation pipeline.

use super::discovery::{TestCase, TestClock};
pub use hew_test_runner::runner::*;
#[cfg(target_os = "linux")]
use rustc_hash::FxHashSet as HashSet;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;
use std::time::Duration;

const MAX_DEFAULT_JOBS: usize = 8;

/// Choose a conservative host-aware default for concurrent compilation tasks.
#[must_use]
pub fn default_jobs() -> usize {
    physical_core_count()
        .unwrap_or_else(|| {
            std::thread::available_parallelism().map_or(1, std::num::NonZeroUsize::get)
        })
        .clamp(1, MAX_DEFAULT_JOBS)
}

#[cfg(target_os = "macos")]
fn physical_core_count() -> Option<usize> {
    use std::ffi::CString;

    let name = CString::new("hw.physicalcpu").ok()?;
    let mut cores: libc::c_uint = 0;
    let mut size = std::mem::size_of_val(&cores);
    // SAFETY: `cores` and `size` point to writable storage of the advertised
    // length, and the remaining sysctl arguments are null for a read-only query.
    let status = unsafe {
        libc::sysctlbyname(
            name.as_ptr(),
            std::ptr::from_mut(&mut cores).cast(),
            &raw mut size,
            std::ptr::null_mut(),
            0,
        )
    };
    (status == 0 && cores > 0).then_some(cores as usize)
}

#[cfg(target_os = "linux")]
fn physical_core_count() -> Option<usize> {
    let cpuinfo = std::fs::read_to_string("/proc/cpuinfo").ok()?;
    let mut physical_id = None;
    let mut core_id = None;
    let mut cores = HashSet::default();
    for line in cpuinfo.lines().chain(std::iter::once("")) {
        if let Some((key, value)) = line.split_once(':') {
            match key.trim() {
                "physical id" => physical_id = value.trim().parse::<usize>().ok(),
                "core id" => core_id = value.trim().parse::<usize>().ok(),
                _ => {}
            }
        } else if line.is_empty() {
            if let (Some(package), Some(core)) = (physical_id.take(), core_id.take()) {
                cores.insert((package, core));
            }
        }
    }
    (!cores.is_empty()).then_some(cores.len())
}

#[cfg(not(any(target_os = "linux", target_os = "macos")))]
fn physical_core_count() -> Option<usize> {
    None
}

/// Filesystem inputs needed by the in-process native compiler.
#[derive(Debug)]
pub struct TestCompilePaths {
    paths: crate::NativeBuildPaths,
    target: crate::target::TargetSpec,
}

impl TestCompilePaths {
    /// Resolve the standard library and runtime archive before scheduling work.
    pub fn resolve() -> Result<Self, String> {
        let module_search_paths = hew_compile::FrontendOptions::default().std_roots();
        let target = crate::target::TargetSpec::from_requested(None)
            .map_err(|error| format!("cannot determine the host target: {error}"))?;
        let hew_lib = crate::link::find_hew_lib(
            target.hew_lib_name(),
            target.normalized_triple(),
            target.can_run_on_host(),
        )?;
        Self::from_explicit(module_search_paths, PathBuf::from(hew_lib))
    }

    fn from_explicit(module_search_paths: Vec<PathBuf>, hew_lib: PathBuf) -> Result<Self, String> {
        let has_stdlib = module_search_paths
            .iter()
            .any(|root| root.join("std/builtins.hew").is_file());
        if !has_stdlib {
            let tried = module_search_paths
                .iter()
                .map(|root| root.join("std/builtins.hew").display().to_string())
                .collect::<Vec<_>>()
                .join(", ");
            return Err(format!(
                "Hew standard library is missing; looked for std/builtins.hew at: {}",
                if tried.is_empty() {
                    "<no search roots>"
                } else {
                    &tried
                }
            ));
        }
        if !hew_lib.is_file() {
            return Err(format!(
                "Hew runtime archive is missing at `{}`",
                hew_lib.display()
            ));
        }
        let target = crate::target::TargetSpec::from_requested(None)
            .map_err(|error| format!("cannot determine the host target: {error}"))?;
        Ok(Self {
            paths: crate::NativeBuildPaths {
                module_search_paths,
                hew_lib,
            },
            target,
        })
    }
}

/// Execution policy and compiler inputs shared by every test in a run.
///
/// Keeping this as one value prevents test-runner entry points from gaining a
/// new positional argument every time the compiler pipeline gains a mode.
#[derive(Clone, Copy)]
pub struct TestRunOptions<'a> {
    pub opt_level: hew_codegen_rs::OptLevel,
    pub cases: u32,
    pub coverage: Option<&'a super::coverage::Coverage>,
    pub include_ignored: bool,
    pub compile_paths: Option<&'a TestCompilePaths>,
    /// Sources that finding the tests has parsed.
    pub sources: Option<&'a hew_compile::SharedSources>,
    pub engine: crate::args::TestEngine,
    pub vm_runner: Option<&'a Path>,
    pub step_budget: u64,
    pub capture: bool,
    pub trace_dir: Option<&'a Path>,
    pub timeout: Duration,
    pub jobs: usize,
    pub schedules: ScheduleOptions,
    /// Directory test identities (`path::name`) are relative to.
    pub root: &'a Path,
    pub on_event: Option<&'a (dyn Fn(TestEvent) + Sync)>,
}

fn emit(options: &TestRunOptions<'_>, event: TestEvent) {
    if let Some(sink) = options.on_event {
        sink(event);
    }
}

/// Run a set of test cases.
///
/// Each selected module is compiled once. Every test then runs in its own child
/// process using the same binary and an ordinal-selected entry.
#[must_use]
pub fn run_tests(tests: &[TestCase], options: TestRunOptions<'_>) -> TestSummary {
    run_tasks(tests, &options)
}

fn reported_file(test: &TestCase) -> String {
    test.doc
        .as_ref()
        .map_or_else(|| test.file.clone(), |doc| doc.origin.clone())
}

fn reported_test_names(tests: &[&TestCase]) -> Vec<String> {
    tests
        .iter()
        .map(|test| {
            test.doc
                .as_ref()
                .map_or_else(|| test.name.clone(), |doc| doc.identity.clone())
        })
        .collect()
}

fn compile_task(
    selected: &[&TestCase],
    options: &TestRunOptions<'_>,
    failures: &Mutex<Vec<FileCompileFailure>>,
) -> Option<CompiledTestArtifact> {
    selected.first()?;
    let start = std::time::Instant::now();
    let result = compile_test(selected, options);
    // Compilation is shared, but events and rerun selectors belong to the
    // files in which the tests were discovered.
    for group in selected.chunk_by(|left, right| left.file == right.file) {
        let file = reported_file(group[0]);
        let tests = reported_test_names(group);
        emit(
            options,
            TestEvent::FileCompiled {
                file: file.clone(),
                tests: tests.clone(),
                diagnostics: result.as_ref().err().cloned(),
            },
        );
        if let Err(message) = &result {
            failures
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .push(FileCompileFailure {
                    file,
                    tests,
                    message: message.clone(),
                    duration: start.elapsed(),
                });
        }
    }
    result.ok()
}

fn run_tasks(tests: &[TestCase], options: &TestRunOptions<'_>) -> TestSummary {
    let tasks = groups(tests);
    let result_slots = vec![None; tests.len()];
    let next_task = AtomicUsize::new(0);
    let result_slots = Mutex::new(result_slots);
    let compile_failures = Mutex::new(Vec::new());
    let serial_gate = Mutex::new(());
    let worker_count = options.jobs.max(1).min(tasks.len());

    std::thread::scope(|scope| {
        for worker_index in 0..worker_count {
            std::thread::Builder::new()
                .name(format!("hew-test-worker-{worker_index}"))
                .stack_size(crate::COMPILER_STACK_SIZE)
                .spawn_scoped(scope, || loop {
                    let task_index = next_task.fetch_add(1, Ordering::Relaxed);
                    let Some(task) = tasks.get(task_index) else {
                        break;
                    };
                    let skipped = |test: &TestCase| {
                        test.skipped(options.include_ignored)
                            || (options.engine == crate::args::TestEngine::Vm
                                && test.clock == TestClock::RealTime)
                    };
                    let selected: Vec<_> = task
                        .iter()
                        .map(|&(_, test)| test)
                        .filter(|test| !skipped(test))
                        .collect();
                    let artifact = compile_task(&selected, options, &compile_failures);
                    let mut ordinal = 0;
                    for &(result_index, test) in task {
                        let skipped = skipped(test);
                        if !skipped && artifact.is_none() {
                            continue;
                        }
                        emit(options, TestEvent::TestStarted(Box::new(test.clone())));
                        let result = if skipped {
                            if options.engine == crate::args::TestEngine::Vm
                                && test.clock == TestClock::RealTime
                            {
                                TestResult::new(
                                    test,
                                    TestOutcome::Ignored(
                                        "real_time requires the native engine".into(),
                                    ),
                                )
                            } else {
                                ignored(test)
                            }
                        } else {
                            let _guard = test.serial.then(|| {
                                serial_gate
                                    .lock()
                                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                            });
                            let result = run_compiled_test(
                                test,
                                ordinal,
                                artifact.as_ref().expect("compiled test"),
                                options,
                            );
                            ordinal += 1;
                            result
                        };
                        emit(options, TestEvent::TestFinished(Box::new(result.clone())));
                        result_slots
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner)[result_index] =
                            Some(result);
                    }
                })
                .expect("failed to spawn Hew test compiler worker");
        }
    });

    let mut compile_failures = compile_failures
        .into_inner()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    compile_failures.sort_unstable_by(|left, right| left.file.cmp(&right.file));
    summarize(
        result_slots
            .into_inner()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .into_iter()
            .flatten()
            .collect(),
        compile_failures,
        (options.engine == crate::args::TestEngine::Native).then_some(match options.opt_level {
            hew_codegen_rs::OptLevel::O0 => 0,
            hew_codegen_rs::OptLevel::O2 => 2,
        }),
    )
}

pub(super) enum CompiledTestArtifact {
    Native {
        _emit_dir: crate::owned_temp::OwnedTempDir,
        binary_path: PathBuf,
        coverage: Option<hew_compile::SourceCoverageMap>,
        properties: Vec<Vec<hew_codec::property::Shape>>,
    },
    Vm {
        _emit_dir: crate::owned_temp::OwnedTempDir,
        packages: Vec<PathBuf>,
        coverage: Option<hew_compile::SourceCoverageMap>,
        properties: Vec<Vec<hew_codec::property::Shape>>,
    },
}

impl CompiledTestArtifact {
    fn coverage(&self) -> Option<&hew_compile::SourceCoverageMap> {
        match self {
            Self::Native { coverage, .. } | Self::Vm { coverage, .. } => coverage.as_ref(),
        }
    }
}

fn compile_test(
    tests: &[&TestCase],
    options: &TestRunOptions<'_>,
) -> Result<CompiledTestArtifact, String> {
    let test = tests
        .first()
        .ok_or("cannot compile a file with no selected tests")?;
    if let Some(error) = test.doc.as_ref().and_then(|doc| doc.parse_error.as_ref()) {
        return Err(error.clone());
    }
    if options.engine == crate::args::TestEngine::Vm {
        let artifact = super::vm::compile_test(tests, options.coverage.is_some())?;
        if let (Some(collector), Some(map)) = (options.coverage, artifact.coverage()) {
            collector.include(map);
        }
        return Ok(artifact);
    }
    let compile_paths = options
        .compile_paths
        .ok_or("native test compilation has no compiler paths")?;
    let emit_dir = crate::owned_temp::OwnedTempDir::create("hew_test_emit_")
        .map_err(|e| format!("cannot create temp emit dir: {e}"))?;

    let source_path = Path::new(&test.file);
    let binary_name = source_path
        .file_stem()
        .and_then(std::ffi::OsStr::to_str)
        .ok_or_else(|| "test source path has no file stem".to_string())?;
    let binary_path = compile_paths
        .target
        .executable_path(emit_dir.path(), binary_name);
    let mut documents = test
        .doc
        .as_ref()
        .map(|doc| doc.documents.clone())
        .unwrap_or_default();
    if let Some(sources) = options.sources {
        documents.share(sources);
    }
    let (test_entry_selections, host_admission) = hew_test_runner::discovery::selections(tests);
    let compile_options = crate::compile::CompileOptions {
        documents,
        project_dir: test.doc.as_ref().map(|doc| doc.project_dir.clone()),
        opt_level: Some(options.opt_level),
        coverage_map: options
            .coverage
            .map(|_| emit_dir.path().join("coverage.json")),
        module_search_paths: Some(compile_paths.paths.module_search_paths.clone()),
        test_entry_selections,
        host_admission,
        ..crate::compile::CompileOptions::default()
    };

    crate::diagnostic::start_diagnostic_capture();
    let compile_result = crate::compile_native_binary_with_paths(
        source_path,
        &binary_path,
        &compile_options,
        Some(&compile_paths.paths),
    );
    let diagnostics = crate::diagnostic::finish_diagnostic_capture();
    if compile_result.is_err() {
        return Err(if diagnostics.is_empty() {
            "in-process compilation failed".to_string()
        } else {
            diagnostics.trim_end().to_string()
        });
    }

    let coverage = compile_options
        .coverage_map
        .as_ref()
        .map(|path| {
            let bytes = std::fs::read(path)
                .map_err(|error| format!("cannot read source coverage map: {error}"))?;
            serde_json::from_slice(&bytes)
                .map_err(|error| format!("invalid source coverage map: {error}"))
        })
        .transpose()?;
    if let (Some(collector), Some(map)) = (options.coverage, coverage.as_ref()) {
        collector.include(map);
    }
    Ok(CompiledTestArtifact::Native {
        properties: compile_result.expect("compilation succeeded above"),
        coverage,
        _emit_dir: emit_dir,
        binary_path,
    })
}

fn execute_test_run(
    artifact: &CompiledTestArtifact,
    attempt: &Attempt<'_>,
    ordinal: u32,
    options: &TestRunOptions<'_>,
    merge_output: bool,
) -> (
    Result<crate::process::BinaryRunOutcome, String>,
    Option<TestReport>,
    Option<crate::owned_temp::OwnedTempDir>,
) {
    let timeout = attempt.timeout;
    let execution = attempt.execution;
    let dir = match crate::owned_temp::OwnedTempDir::create("hew_test_run_") {
        Ok(dir) => dir,
        Err(error) => {
            return (
                Err(format!("cannot create test report directory: {error}")),
                None,
                None,
            );
        }
    };
    if let Some(values) = attempt.property {
        if let Err(error) = std::fs::write(dir.path().join("property.cbor"), property_bytes(values))
        {
            return (
                Err(format!("cannot write property arguments: {error}")),
                None,
                Some(dir),
            );
        }
    }
    let path = dir.path().join("report.json");
    let trace_path = options.trace_dir.map(|_| dir.path().join("trace.json"));
    let scratch = dir.path().join("tmp");
    let run = std::fs::create_dir(&scratch)
        .map_err(|error| format!("cannot create test scratch directory: {error}"))
        .and_then(|()| match artifact {
            CompiledTestArtifact::Native { binary_path, .. } => {
                crate::process::run_binary_with_driver(
                    binary_path,
                    timeout,
                    execution.environment(options.step_budget).as_deref(),
                    Some(ordinal),
                    &path,
                    trace_path.as_deref(),
                    &scratch,
                    options.capture,
                    merge_output,
                )
            }
            CompiledTestArtifact::Vm { packages, .. } => super::vm::execute_test(
                packages
                    .get(ordinal as usize)
                    .ok_or("VM test ordinal is missing")?,
                options.vm_runner.ok_or("VM runner is unavailable")?,
                execution
                    .driver
                    .ok_or("real-time test cannot run in the VM")?,
                options.step_budget,
                timeout,
                &path,
                trace_path.as_deref(),
                &scratch,
                options.capture,
                merge_output,
            ),
        });
    let report = std::fs::read(&path)
        .ok()
        .and_then(|bytes| serde_json::from_slice::<TestReport>(&bytes).ok());
    if let (Some(collector), Some(map), Some(report)) =
        (options.coverage, artifact.coverage(), report.as_ref())
    {
        collector.record(map, &report.coverage);
    }
    (run, report, Some(dir))
}

fn run_compiled_test(
    test: &TestCase,
    ordinal: usize,
    artifact: &CompiledTestArtifact,
    options: &TestRunOptions<'_>,
) -> TestResult {
    use std::future::Future;
    use std::task::{Context, Poll, Waker};
    let properties = match artifact {
        CompiledTestArtifact::Native { properties, .. }
        | CompiledTestArtifact::Vm { properties, .. } => properties,
    };
    let shapes = properties.get(ordinal).map_or(&[][..], Vec::as_slice);
    let policy = RunOptions {
        root: options.root,
        engine: match options.engine {
            crate::args::TestEngine::Native => "native",
            crate::args::TestEngine::Vm => "vm",
        },
        cases: options.cases,
        include_ignored: options.include_ignored,
        step_budget: options.step_budget,
        timeout: options.timeout,
        schedules: options.schedules,
    };
    let ordinal = u32::try_from(ordinal).expect("test dispatcher ordinal exceeds u32");
    // The native and VM process adapters block until the child exits.
    let run = run_case(test, shapes, &policy, async |attempt| {
        // An Output contract compares stdout exactly, so keep its stderr on
        // a separate pipe. Other tests retain write-ordered combined output.
        let merge_output = test
            .doc
            .as_ref()
            .is_none_or(|doc| doc.expected_stdout.is_none());
        let (run_result, report, report_dir) =
            execute_test_run(artifact, &attempt, ordinal, options, merge_output);
        let (mut outcome, output) = judge_run(test, run_result, attempt.timeout, report.as_ref());
        if matches!(outcome, TestOutcome::Passed) {
            if let Some(expected) = test
                .doc
                .as_ref()
                .and_then(|doc| doc.expected_stdout.as_ref())
            {
                if &output != expected {
                    outcome = TestOutcome::failed(
                        TestFailureKind::Runtime,
                        format!("doc output differs: expected {expected:?}, got {output:?}"),
                    );
                }
            }
        }

        if let (TestOutcome::Failed(failure), Some(dir)) = (
            &mut outcome,
            report_dir.filter(|_| attempt.preserve_failure),
        ) {
            preserve_failure(test, options, &attempt, dir, failure);
        }
        Ok::<_, std::convert::Infallible>((outcome, output, report))
    });
    let run = std::pin::pin!(run);
    match run.poll(&mut Context::from_waker(Waker::noop())) {
        Poll::Ready(Ok(result)) => result,
        Poll::Pending => unreachable!("synchronous test adapter yielded"),
    }
}

fn preserve_failure(
    test: &TestCase,
    options: &TestRunOptions<'_>,
    attempt: &Attempt<'_>,
    dir: crate::owned_temp::OwnedTempDir,
    failure: &mut TestFailure,
) {
    let first = attempt.first;
    let run_index = attempt.index;
    if let Some(trace_dir) = options.trace_dir {
        let source = dir.path().join("trace.json");
        let hash = hew_test_runner::stable_hash(&super::test_selector(test));
        let target = trace_dir.join(format!("test-{hash:016x}-{run_index}.trace.json"));
        if !source.is_file() {
            if let Err(error) =
                write_incomplete_trace(&source, &attempt.execution, options, failure)
            {
                let _ = write!(failure.message, "\ntrace unavailable: {error}");
            } else if first {
                failure
                    .message
                    .push_str("\ntrace incomplete: child emitted no trace");
            }
        }
        match std::fs::copy(&source, &target) {
            Ok(_) if first => {
                let _ = write!(failure.message, "\ntrace: {}", target.display());
            }
            Err(error) if first => {
                let _ = write!(failure.message, "\ntrace unavailable: {error}");
            }
            _ => {}
        }
    }

    if first
        && dir
            .path()
            .join("tmp")
            .read_dir()
            .is_ok_and(|mut entries| entries.next().is_some())
    {
        let scratch = dir.keep().join("tmp");
        let _ = write!(failure.message, "\ntest scratch: {}", scratch.display());
    }
}

fn write_incomplete_trace(
    path: &Path,
    execution: &Execution,
    options: &TestRunOptions<'_>,
    failure: &TestFailure,
) -> Result<(), String> {
    let seed = execution
        .driver
        .map_or_else(|| "0".to_string(), |(_, seed)| seed.to_string());
    let clock = serde_json::json!({"epoch_ms": 0, "tick_ms": 1, "current_ms": 0});
    let message = format!("{}; child emitted no trace", failure.message);
    let runtime_failure = serde_json::json!({
        "kind": "internal_error",
        "message": message,
        "span": null,
        "trap_kind": null,
    });
    let trace = serde_json::json!({
        "schema_version": "hew.sandbox.trace.v0",
        "trace_id": "trace:hew-test-incomplete",
        "fixture_id": "hew-test",
        "profile": "incomplete",
        "hew_version": env!("CARGO_PKG_VERSION"),
        "sandbox_version": "incomplete",
        "result": "runtime_failure",
        "replay": {"seed": seed, "step_budget": options.step_budget, "virtual_clock": clock, "inputs": []},
        "events": [
            {"seq": 0, "type": "trace.started", "phase": "run", "span": null},
            {"seq": 1, "type": "runtime.failure", "phase": "run", "span": null, "failure": runtime_failure},
            {"seq": 2, "type": "trace.ended", "phase": "run", "span": null, "message": "runtime_failure"},
        ],
        "final_state": {
            "status": "runtime_failure",
            "exit_code": null,
            "step_count": 0,
            "budget_remaining": options.step_budget,
            "virtual_clock": clock,
            "stdout": [],
            "stderr": [],
            "ids": {"actors": [], "channels": [], "tasks": [], "supervisors": [], "machines": []},
            "diagnostics": ["child emitted no trace"],
            "sandbox_rejections": [],
            "runtime_failures": [runtime_failure],
            "globals": [],
        },
    });
    std::fs::write(path, format!("{trace}\n"))
        .map_err(|error| format!("cannot write incomplete trace: {error}"))
}

#[cfg(test)]
mod tests {
    use super::super::discovery;
    use super::*;
    use std::sync::OnceLock;

    const FIFO_ONCE: ScheduleOptions = ScheduleOptions {
        schedule: Schedule::Fifo,
        seed: None,
        explore: 0,
    };

    fn require_codegen() -> bool {
        test_toolchain_lib().is_some()
    }

    /// Build the native test toolchain and resolve the `libhew.a` these tests
    /// link against, serialized across every concurrent test process.
    ///
    /// This MUST go through [`hew_testutil::ensure_hew_lib_built`] rather than
    /// shelling `make stdlib`. Under nextest each test is its own process, so a
    /// process-local `OnceLock` serializes nothing across the suite: an
    /// unlocked `cargo build -p hew-lib` here is simultaneously an unlocked
    /// WRITER (Cargo uplifts `libhew.a` non-atomically) and an unlocked READER
    /// (the link below `open()`s that same archive). Either role can land
    /// inside another participant's uplift window, and the link then fails with
    /// the `libhew.a`-absence signature -- which this module reports as a
    /// `compile error` and a 0-passed summary, i.e. a spurious failure of an
    /// `assert(true)` test. The shared file lock + `NEXTEST_RUN_ID` stamp is
    /// the project-wide authority for that window; see
    /// `hew-testutil/tests/libhew_link_race.rs` for the multi-process proof.
    ///
    /// Returning the archive path that was actually built (instead of
    /// re-deriving one from `OUT_DIR`) keeps "the archive we built" and "the
    /// archive we link" the same object by construction.
    fn test_toolchain_lib() -> Option<&'static PathBuf> {
        static HEW_LIB: OnceLock<Option<PathBuf>> = OnceLock::new();
        HEW_LIB
            .get_or_init(|| hew_testutil::ensure_hew_lib_built().ok())
            .as_ref()
    }

    fn cargo_test_compile_paths() -> &'static TestCompilePaths {
        static PATHS: OnceLock<TestCompilePaths> = OnceLock::new();
        PATHS.get_or_init(|| {
            let workspace_root = Path::new(env!("CARGO_MANIFEST_DIR"))
                .parent()
                .expect("hew-cli should have a workspace parent")
                .to_path_buf();
            let hew_lib = test_toolchain_lib()
                .expect("require_codegen must gate every caller of this helper")
                .clone();
            TestCompilePaths::from_explicit(vec![workspace_root], hew_lib)
                .expect("the serialized toolchain build should provide test compiler paths")
        })
    }

    #[test]
    fn explicit_compile_paths_name_missing_standard_library() {
        let dir = tempfile::tempdir().expect("create path fixture");
        let archive = dir.path().join("libhew.a");
        std::fs::write(&archive, []).expect("create archive fixture");

        let error = TestCompilePaths::from_explicit(vec![dir.path().to_path_buf()], archive)
            .expect_err("a root without std/builtins.hew must fail");

        assert!(error.contains("standard library"), "error: {error}");
        assert!(error.contains("std/builtins.hew"), "error: {error}");
    }

    #[test]
    fn explicit_compile_paths_name_missing_runtime_archive() {
        let dir = tempfile::tempdir().expect("create path fixture");
        std::fs::create_dir(dir.path().join("std")).expect("create std fixture");
        std::fs::write(dir.path().join("std/builtins.hew"), []).expect("create builtins fixture");
        let archive = dir.path().join("missing-libhew.a");

        let error =
            TestCompilePaths::from_explicit(vec![dir.path().to_path_buf()], archive.clone())
                .expect_err("a missing runtime archive must fail");

        assert!(error.contains("runtime archive"), "error: {error}");
        assert!(
            error.contains(&archive.display().to_string()),
            "error: {error}"
        );
    }

    /// Render every non-passing outcome so a count assertion reports WHY it
    /// failed, not just `left: 0, right: 1`.
    ///
    /// A toolchain-level fault (a link against a half-written `libhew.a`, a
    /// missing archive) surfaces here as a compile error on a test whose body
    /// is `assert(true)`. Without this the CI log carries the count and
    /// discards the cause, so the mechanism has to be re-derived by hand.
    fn describe(summary: &TestSummary) -> String {
        let detail = summary
            .results
            .iter()
            .filter_map(|result| match &result.outcome {
                TestOutcome::Failed(failure) => {
                    Some(format!("{} FAILED: {}", result.test.name, failure.message))
                }
                TestOutcome::Ignored(_) => Some(format!("{} ignored", result.test.name)),
                TestOutcome::Passed => None,
            })
            .chain(
                summary
                    .compile_failures
                    .iter()
                    .map(|failure| format!("{} COMPILE FAILED: {}", failure.file, failure.message)),
            )
            .collect::<Vec<_>>()
            .join("; ");
        format!(
            "passed={} failed={} ignored={}{}",
            summary.passed,
            summary.failed,
            summary.ignored,
            if detail.is_empty() {
                String::new()
            } else {
                format!(" [{detail}]")
            }
        )
    }

    fn run_inline(source: &str) -> TestSummary {
        run_inline_with_timeout(source, DEFAULT_TEST_TIMEOUT)
    }

    fn run_inline_with_timeout(source: &str, timeout: Duration) -> TestSummary {
        run_inline_with(source, timeout, FIFO_ONCE)
    }

    fn run_inline_with(source: &str, timeout: Duration, schedules: ScheduleOptions) -> TestSummary {
        // Keep each invocation's source isolated from concurrent test processes
        // and worktrees. The directory handle removes it after `run_tests`
        // finishes, while the stable `.hew` basename preserves source semantics.
        let source_dir = tempfile::Builder::new()
            .prefix("hew_test_inline_")
            .tempdir()
            .expect("create inline test source directory");
        let source_path = source_dir.path().join("inline.hew");
        std::fs::write(&source_path, source).expect("write inline test source");
        let tests = discovery::discover_tests_in_file(
            source_path.to_str().expect("inline test path is utf-8"),
        )
        .expect("discover inline test source")
        .tests;
        let summary = run_tests(
            &tests,
            TestRunOptions {
                coverage: None,
                sources: None,
                cases: 100,
                opt_level: hew_codegen_rs::OptLevel::O0,
                include_ignored: false,
                compile_paths: Some(cargo_test_compile_paths()),
                engine: crate::args::TestEngine::Native,
                vm_runner: None,
                step_budget: 10_000_000,
                timeout,
                jobs: 1,
                schedules,
                root: Path::new("/"),
                capture: true,
                trace_dir: None,
                on_event: None,
            },
        );
        drop(source_dir);
        summary
    }

    fn run_discovered_file(path: &Path) -> TestSummary {
        let discovered =
            discovery::discover_tests_in_file(path.to_str().expect("test fixture path is utf-8"))
                .expect("discover test fixture");
        run_tests(
            &discovered.tests,
            TestRunOptions {
                coverage: None,
                sources: None,
                cases: 100,
                opt_level: hew_codegen_rs::OptLevel::O0,
                include_ignored: false,
                compile_paths: Some(cargo_test_compile_paths()),
                engine: crate::args::TestEngine::Native,
                vm_runner: None,
                step_budget: 10_000_000,
                timeout: DEFAULT_TEST_TIMEOUT,
                jobs: 1,
                schedules: FIFO_ONCE,
                root: Path::new("/"),
                capture: true,
                trace_dir: None,
                on_event: None,
            },
        )
    }

    #[test]
    fn the_optimization_level_reaches_the_test_executable() {
        use object::{Object as _, ObjectSection as _};

        if !require_codegen() {
            return;
        }
        let dir = tempfile::tempdir().expect("create test source directory");
        let source = dir.path().join("levels.hew");
        std::fs::write(
            &source,
            "#[test]\nfn sums() {\n    var total = 0;\n    for i in 0..100 { total = total + i; }\n    assert(total == 4950);\n}\n",
        )
        .expect("write test source");
        let tests = discovery::discover_tests_in_file(source.to_str().expect("utf-8 path"))
            .expect("discover test source")
            .tests;
        let executable = |opt_level| {
            let options = TestRunOptions {
                coverage: None,
                sources: None,
                cases: 100,
                opt_level,
                include_ignored: false,
                compile_paths: Some(cargo_test_compile_paths()),
                engine: crate::args::TestEngine::Native,
                vm_runner: None,
                step_budget: 10_000_000,
                timeout: DEFAULT_TEST_TIMEOUT,
                jobs: 1,
                schedules: FIFO_ONCE,
                root: Path::new("/"),
                capture: true,
                trace_dir: None,
                on_event: None,
            };
            let artifact = compile_test(&tests.iter().collect::<Vec<_>>(), &options)
                .expect("compile test source");
            let CompiledTestArtifact::Native { binary_path, .. } = &artifact else {
                panic!("the native engine builds an executable");
            };
            let image = std::fs::read(binary_path).expect("read test executable");
            // A PE header holds the link time, so only the code is comparable.
            let code: Vec<u8> = object::File::parse(&*image)
                .expect("parse test executable")
                .sections()
                .filter(|section| section.kind() == object::SectionKind::Text)
                .flat_map(|section| section.data().expect("read executable code").to_vec())
                .collect();
            assert!(!code.is_empty(), "the test executable has code");
            code
        };
        let unoptimized = executable(hew_codegen_rs::OptLevel::O0);
        assert!(
            unoptimized == executable(hew_codegen_rs::OptLevel::O0),
            "one level emits the same code"
        );
        assert!(
            unoptimized != executable(hew_codegen_rs::OptLevel::O2),
            "O0 and O2 emitted the same code"
        );
    }

    #[test]
    fn selected_test_runs_instead_of_authored_main() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
fn main() {
    assert(false);
}

#[test]
fn selected_test() {
    assert(true);
}
",
        );
        assert_eq!(summary.passed, 1, "{}", describe(&summary));
    }

    #[test]
    fn selected_test_can_call_authored_main() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
fn main() -> i64 {
    7
}

#[test]
fn selected_test() {
    assert(main() == 7);
}
",
        );
        assert_eq!(summary.passed, 1, "{}", describe(&summary));
        assert_eq!(summary.failed, 0, "{}", describe(&summary));
    }

    #[test]
    fn matched_production_peer_supplies_test_symbols() {
        if !require_codegen() {
            return;
        }
        let dir = tempfile::tempdir().expect("create peer fixture directory");
        std::fs::write(
            dir.path().join("peer.hew"),
            "pub fn peer_value() -> bool { true }\n",
        )
        .expect("write production peer");
        let test_path = dir.path().join("peer_test.hew");
        std::fs::write(
            &test_path,
            "#[test]\nfn uses_peer() { assert(peer_value()); }\n",
        )
        .expect("write test peer");

        let summary = run_discovered_file(&test_path);

        assert_eq!(summary.passed, 1, "{}", describe(&summary));
    }

    #[test]
    fn directory_module_test_file_tests_the_whole_module() {
        if !require_codegen() {
            return;
        }
        let dir = tempfile::tempdir().expect("create module fixture directory");
        // A directory module belongs to a package (HEW-SPEC-2026 §3.5.1).
        std::fs::write(dir.path().join("hew.toml"), "[package]\nname = \"app\"\n")
            .expect("write manifest");
        let module = dir.path().join("greeting");
        std::fs::create_dir(&module).expect("create module directory");
        std::fs::write(
            module.join("greeting.hew"),
            "pub trait Greeter {\n    fn name(self) -> string;\n}\n\npub fn shout(g: Dog) -> string {\n    g.name() + \"!\"\n}\n",
        )
        .expect("write module entry");
        std::fs::write(
            module.join("dog.hew"),
            "pub type Dog {\n    label: string;\n}\n\nimpl Greeter for Dog {\n    fn name(self) -> string {\n        self.label\n    }\n}\n",
        )
        .expect("write module peer");
        let test_path = module.join("dog_test.hew");
        std::fs::write(
            &test_path,
            "#[test]\nfn shouts_the_label() {\n    assert(shout(Dog { label: \"rex\" }) == \"rex!\");\n}\n",
        )
        .expect("write module test");

        let summary = run_discovered_file(&test_path);

        assert_eq!(summary.passed, 1, "{}", describe(&summary));
    }

    #[test]
    fn unrelated_sibling_is_not_loaded() {
        if !require_codegen() {
            return;
        }
        let dir = tempfile::tempdir().expect("create sibling fixture directory");
        std::fs::write(
            dir.path().join("unrelated.hew"),
            "fn invalid_helper() { missing_symbol(); }\n",
        )
        .expect("write unrelated sibling");
        let test_path = dir.path().join("isolated_test.hew");
        std::fs::write(&test_path, "#[test]\nfn isolated() { assert(true); }\n")
            .expect("write isolated test");

        let summary = run_discovered_file(&test_path);

        assert_eq!(summary.passed, 1, "{}", describe(&summary));
    }

    #[test]
    fn failing_test() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
#[test]
fn test_fail() {
    assert(false);
}
",
        );
        assert_eq!(summary.passed, 0, "{}", describe(&summary));
        assert_eq!(summary.failed, 1, "{}", describe(&summary));
    }

    #[test]
    fn assert_eq_pass() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
fn add(a: i64, b: i64) -> i64 { a + b }

#[test]
fn test_add() {
    assert(add(1, 2) == 3);
}
",
        );
        assert_eq!(summary.passed, 1, "{}", describe(&summary));
        assert_eq!(summary.failed, 0, "{}", describe(&summary));
    }

    #[test]
    fn failed_comparison_reports_expression_and_operands() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
#[test]
fn test_bad_eq() {
    assert(1 == 2);
}
",
        );
        assert_eq!(summary.failed, 1, "{}", describe(&summary));
        if let TestOutcome::Failed(failure) = &summary.results[0].outcome {
            assert_eq!(failure.kind, TestFailureKind::Assertion);
            let operands = summary.results[0]
                .report
                .as_ref()
                .and_then(|report| report.assertion.as_ref())
                .expect("comparison operands travel in the typed test report");
            assert_eq!(
                (&*operands.operator, &*operands.left, &*operands.right),
                ("==", "1", "2")
            );
            // The desugar reports the condition's text and both rendered
            // operands, so a failure says what went wrong without a rerun.
            assert!(
                failure.message.contains("assertion failed: 1 == 2")
                    && failure.message.contains("  left: 1\n right: 2"),
                "error message: {}",
                failure.message
            );
        }
    }

    #[test]
    fn one_file_error_names_every_selected_test_once() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r#"
#[test]
fn first() { assert(true); }

#[test]
fn second() { let value: i64 = "wrong"; assert(value == 0); }
"#,
        );
        assert_eq!(summary.failed, 1, "{}", describe(&summary));
        assert!(summary.results.is_empty(), "{summary:?}");
        assert_eq!(summary.compile_failures.len(), 1);
        assert!(summary.compile_failures[0].message.contains("type"));
        assert_eq!(summary.compile_failures[0].tests, ["first", "second"]);
    }

    #[test]
    fn failure_kind_junit_values_are_stable() {
        assert_eq!(TestFailureKind::Runtime.as_str(), "runtime");
        assert_eq!(TestFailureKind::Timeout.as_str(), "timeout");
        assert_eq!(TestFailureKind::Launch.as_str(), "launch");
    }

    #[test]
    fn should_panic_pass() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
#[test]
#[should_panic]
fn test_expected_panic() {
    assert(false);
}
",
        );
        assert_eq!(summary.passed, 1, "{}", describe(&summary));
    }

    #[test]
    fn should_panic_fail_no_panic() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
#[test]
#[should_panic]
fn test_no_panic() {
    assert(true);
}
",
        );
        assert_eq!(summary.failed, 1, "{}", describe(&summary));
    }

    #[test]
    fn ignored_test() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
#[test]
#[ignore]
fn test_skip() {
    assert(false);
}
",
        );
        assert_eq!(summary.ignored, 1, "{}", describe(&summary));
        assert_eq!(summary.passed, 0, "{}", describe(&summary));
        assert_eq!(summary.failed, 0, "{}", describe(&summary));
    }

    #[test]
    fn timeout_test() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline_with_timeout(
            r#"
#[test]
fn test_timeout() {
    while true {
        println("spin");
    }
}
"#,
            Duration::from_millis(100),
        );
        assert_eq!(summary.failed, 1, "{}", describe(&summary));
        match &summary.results[0].outcome {
            TestOutcome::Failed(failure) => {
                assert_eq!(failure.kind, TestFailureKind::Timeout);
                assert!(failure.message.contains("timed out after 100ms"));
            }
            outcome => panic!("expected timeout failure, got {outcome:?}"),
        }
    }

    #[test]
    fn timeout_failure_carries_the_report_of_what_held_the_test_open() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline_with_timeout(
            r"
actor Sleeper {
    receive fn nap() {
        sleep(1h);
    }
}

#[test]
#[real_time]
fn held_open() {
    let sleeper = spawn Sleeper;
    let _ = mailbox(sleeper).nap();
    loop {
        sleep(10ms);
    }
}
",
            // Cold-exec of a newly linked binary on macOS takes ~180 ms under
            // dyld/syspolicyd; allow enough time for `Sleeper` to spawn before
            // the timeout fires.
            Duration::from_secs(1),
        );
        let result = &summary.results[0];
        assert!(
            matches!(&result.outcome, TestOutcome::Failed(failure) if failure.kind == TestFailureKind::Timeout),
            "{}",
            describe(&summary)
        );
        // The report's wording is the runtime's; it names the actor type.
        assert!(
            result
                .output
                .lines()
                .any(|line| line.starts_with("hew: ") && line.contains("Sleeper")),
            "timeout output lacks the runtime's report: {:?}",
            result.output
        );
    }

    #[test]
    fn preserves_discovery_order_across_files() {
        let tests = vec![
            TestCase {
                name: "alpha".into(),
                file: "alpha_test.hew".into(),
                module_entry: None,
                occurrence: hew_types::DeclarationOccurrence::new(
                    None,
                    &(0..0),
                    hew_types::DeclarationKind::Function,
                    0,
                ),
                ignored: true,
                ignore_reason: None,
                should_panic: false,
                should_panic_message: None,
                timeout_ns: None,
                serial: false,
                clock: crate::test_runner::discovery::TestClock::Deterministic,
                doc: None,
            },
            TestCase {
                name: "beta".into(),
                file: "nested/beta_test.hew".into(),
                module_entry: None,
                occurrence: hew_types::DeclarationOccurrence::new(
                    None,
                    &(0..0),
                    hew_types::DeclarationKind::Function,
                    0,
                ),
                ignored: true,
                ignore_reason: None,
                should_panic: false,
                should_panic_message: None,
                timeout_ns: None,
                serial: false,
                clock: crate::test_runner::discovery::TestClock::Deterministic,
                doc: None,
            },
            TestCase {
                name: "gamma".into(),
                file: "tests/gamma.hew".into(),
                module_entry: None,
                occurrence: hew_types::DeclarationOccurrence::new(
                    None,
                    &(0..0),
                    hew_types::DeclarationKind::Function,
                    0,
                ),
                ignored: true,
                ignore_reason: None,
                should_panic: false,
                should_panic_message: None,
                timeout_ns: None,
                serial: false,
                clock: crate::test_runner::discovery::TestClock::Deterministic,
                doc: None,
            },
        ];

        let unused_paths = TestCompilePaths {
            paths: crate::NativeBuildPaths {
                module_search_paths: Vec::new(),
                hew_lib: PathBuf::new(),
            },
            target: crate::target::TargetSpec::from_requested(None)
                .expect("the test host target should resolve"),
        };
        let summary = run_tests(
            &tests,
            TestRunOptions {
                coverage: None,
                sources: None,
                cases: 100,
                opt_level: hew_codegen_rs::OptLevel::O0,
                include_ignored: false,
                compile_paths: Some(&unused_paths),
                engine: crate::args::TestEngine::Native,
                vm_runner: None,
                step_budget: 10_000_000,
                timeout: DEFAULT_TEST_TIMEOUT,
                jobs: 2,
                schedules: FIFO_ONCE,
                root: Path::new("/"),
                capture: true,
                trace_dir: None,
                on_event: None,
            },
        );
        let names: Vec<_> = summary
            .results
            .iter()
            .map(|result| result.test.name.as_str())
            .collect();

        assert_eq!(names, vec!["alpha", "beta", "gamma"]);
    }

    const LEDGER: &str = r#"actor Account {
    var balance: i64 = 0;
    receive fn balance() -> i64 {
        balance
    }
    receive fn set(amount: i64) {
        balance = amount;
    }
    receive fn deposit(amount: i64) {
        balance = balance + amount;
    }
}

fn read_then_write(account: Account, amount: i64) fails string {
    let current = account.balance().map_err(|error| f"{error}")?;
    account.set(current + amount).map_err(|error| f"{error}")?;
}

fn one_turn(account: Account, amount: i64) fails string {
    account.deposit(amount).map_err(|error| f"{error}")?;
}

fn read(account: Account) -> i64 {
    match account.balance() {
        .Ok(value) => value,
        .Err(_) => -1,
    }
}
"#;

    fn ledger_test(deposit: &str) -> String {
        format!(
            "{LEDGER}
#[test]
fn concurrent_deposits_are_not_lost() {{
    let account = spawn Account {{ balance: 0 }};
    scope {{
        let first = fork {deposit}(account, 10);
        let second = fork {deposit}(account, 20);
        let _ = await first;
        let _ = await second;
    }}
    assert(read(account) == 30);
}}
"
        )
    }

    const EXPLORE: ScheduleOptions = ScheduleOptions {
        schedule: Schedule::Fifo,
        seed: None,
        explore: 64,
    };

    /// A read-then-write race loses an update on some schedules; exploring
    /// finds one and names a seed that reproduces it.
    #[test]
    fn exploration_finds_a_lost_update_and_names_its_seed() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline_with(
            &ledger_test("read_then_write"),
            DEFAULT_TEST_TIMEOUT,
            EXPLORE,
        );
        assert_eq!(summary.failed, 1, "{}", describe(&summary));
        let TestOutcome::Failed(failure) = &summary.results[0].outcome else {
            unreachable!("counted as failed");
        };
        assert!(
            failure.message.contains("of 65 schedules")
                && failure.message.contains("--seed 0x")
                && failure
                    .message
                    .contains("assertion failed: read(account) == 30"),
            "{}",
            failure.message
        );
    }

    /// The control: one turn per deposit passes every explored schedule.
    #[test]
    fn exploration_passes_a_race_free_ledger() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline_with(&ledger_test("one_turn"), DEFAULT_TEST_TIMEOUT, EXPLORE);
        assert_eq!(summary.passed, 1, "{}", describe(&summary));
    }

    /// A deterministic test sleeps on the virtual clock, so a minute-long
    /// sleep finishes inside a one-second hang guard; the same test on the
    /// host clock runs into the guard.
    #[test]
    fn deterministic_sleep_runs_on_the_virtual_clock() {
        if !require_codegen() {
            return;
        }
        let source = |attribute: &str| {
            format!("#[test]\n{attribute}fn waits() {{\n    sleep(60s);\n    assert(true);\n}}\n")
        };
        let guard = Duration::from_secs(1);
        let virtual_run = run_inline_with_timeout(&source(""), guard);
        assert_eq!(virtual_run.passed, 1, "{}", describe(&virtual_run));
        let host_run = run_inline_with_timeout(&source("#[real_time]\n"), guard);
        assert!(
            matches!(
                &host_run.results[0].outcome,
                TestOutcome::Failed(TestFailure {
                    kind: TestFailureKind::Timeout,
                    ..
                })
            ),
            "{}",
            describe(&host_run)
        );
    }

    #[test]
    fn operand_diff_marks_only_the_differing_field() {
        let report = "hew: failure: UserPanic (212): assertion failed: a == b\n  left: User { name: ada, age: 36, tags: [admin] }\n right: User { name: ada, age: 37, tags: [admin] }\n".to_string();
        let rendered = with_operand_diff(report);
        assert!(
            rendered.ends_with(
                "diff (-left +right):\n    User { name: ada,\n  - age: 36,\n  + age: 37,\n    tags: [admin] }\n"
            ),
            "{rendered}"
        );
    }

    #[test]
    fn short_operands_get_no_diff() {
        let report = "assertion failed: x == 2\n  left: 1\n right: 2\n".to_string();
        assert_eq!(with_operand_diff(report.clone()), report);
    }
}
