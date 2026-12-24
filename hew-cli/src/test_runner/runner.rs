//! Execute discovered test cases via the native compilation pipeline.

use super::discovery::{TestCase, TestClock};
use serde::{Deserialize, Serialize};
#[cfg(target_os = "linux")]
use std::collections::HashSet;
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
    let mut cores = HashSet::new();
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

/// Default per-test execution timeout.
#[cfg(test)]
const DEFAULT_TEST_TIMEOUT: Duration = Duration::from_secs(30);

/// Result of running a single test.
#[derive(Debug, Clone)]
pub enum TestOutcome {
    /// Test passed.
    Passed,
    /// Test failed with a semantic kind and diagnostic.
    Failed(TestFailure),
    /// Test was ignored (not run).
    Ignored(String),
}

impl TestOutcome {
    pub(crate) fn failed(kind: TestFailureKind, message: impl Into<String>) -> Self {
        Self::Failed(TestFailure {
            kind,
            message: message.into(),
        })
    }
}

/// Stable stage at which a compiled Hew test failed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TestFailureKind {
    /// The compiled program ran and reported failure.
    Runtime,
    Assertion,
    Panic,
    Trap,
    ErrorReturn,
    Deadlock,
    StepBudget,
    Crash,
    /// The compiled program exceeded its execution deadline.
    Timeout,
    /// The compiled program could not be started.
    Launch,
    /// The sandbox VM refused a native-only or unsupported capability.
    Refused,
}

impl TestFailureKind {
    /// Stable `JUnit` value consumed by the compiled-test ratchets.
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Runtime => "runtime",
            Self::Assertion => "assertion",
            Self::Panic => "panic",
            Self::Trap => "trap",
            Self::ErrorReturn => "error_return",
            Self::Deadlock => "deadlock",
            Self::StepBudget => "step_budget",
            Self::Crash => "crash",
            Self::Timeout => "timeout",
            Self::Launch => "launch",
            Self::Refused => "refused",
        }
    }
}

/// Diagnostic attached to a failed compiled Hew test.
#[derive(Debug, Clone)]
pub struct TestFailure {
    /// Semantic stage at which the test failed.
    pub kind: TestFailureKind,
    /// Human-readable diagnostic; not part of the ratchet identity.
    pub message: String,
}

/// Result of a single test execution.
#[derive(Debug, Clone)]
pub struct TestResult {
    /// The test case that was run.
    pub test: TestCase,
    /// Outcome of the test.
    pub outcome: TestOutcome,
    /// Captured program output.
    pub output: String,
    /// Wall-clock duration of the test (compile + run).
    pub duration: Duration,
    /// Structured runtime report, when the process wrote one.
    pub report: Option<TestReport>,
}

/// Summary of a full test run.
#[derive(Debug, Default)]
pub struct TestSummary {
    /// Individual test results.
    pub results: Vec<TestResult>,
    /// Number of tests that passed.
    pub passed: usize,
    /// Number of tests that failed.
    pub failed: usize,
    /// Number of tests that were ignored.
    pub ignored: usize,
    /// One compilation diagnostic per source file whose selected tests did not run.
    pub compile_failures: Vec<FileCompileFailure>,
    /// The level native tests were compiled at; the VM engine has none.
    pub opt_level: Option<hew_codegen_rs::OptLevel>,
}

/// A file-level compilation failure and the selected tests it prevented.
#[derive(Debug)]
pub struct FileCompileFailure {
    pub file: String,
    pub tests: Vec<String>,
    pub message: String,
    pub duration: Duration,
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
    pub filter: Option<&'a str>,
    pub include_ignored: bool,
    pub compile_paths: Option<&'a TestCompilePaths>,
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

/// Events emitted as compilation and isolated executions finish.
pub enum TestEvent {
    FileCompiled {
        file: String,
        tests: Vec<String>,
        diagnostics: Option<String>,
    },
    TestStarted(Box<TestCase>),
    TestFinished(Box<TestResult>),
}

fn emit(options: &TestRunOptions<'_>, event: TestEvent) {
    if let Some(sink) = options.on_event {
        sink(event);
    }
}

/// How the single-thread driver orders a deterministic test.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Schedule {
    /// Participants run in the order they became ready.
    Fifo,
    /// Each pick is a seeded uniform choice over the ready participants.
    Random,
}

impl Schedule {
    pub(super) const fn as_str(self) -> &'static str {
        match self {
            Self::Fifo => "fifo",
            Self::Random => "random",
        }
    }
}

/// Schedule selection for every deterministic test in a run.
#[derive(Debug, Clone, Copy)]
pub struct ScheduleOptions {
    /// The schedule of each test's first run.
    pub schedule: Schedule,
    /// Overrides the per-test seed (a stable hash of the test's identity).
    pub seed: Option<u64>,
    /// Additional `random` schedules explored after the first run.
    pub explore: u32,
}

/// One execution of a compiled test: a driver schedule and seed, or the
/// threaded runtime for a `#[real_time]` test.
#[derive(Debug, Clone, Copy)]
struct Execution {
    driver: Option<(Schedule, u64)>,
}

/// Where the terminal failure was raised, from the image's site table.
#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct TestSite {
    /// The source file as the compiler recorded it, project-relative.
    file: String,
    /// One-based line.
    line: u32,
    /// One-based Unicode scalar column.
    col: u32,
}

/// Private record written by the runtime after the selected test settles.
#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct TestReport {
    #[serde(default)]
    pub(super) benchmarks: Vec<(u64, u64)>,
    #[serde(default)]
    coverage: std::collections::BTreeMap<u32, u64>,
    #[serde(default)]
    version: Option<u32>,
    outcome: String,
    status: i32,
    fault_kind: Option<String>,
    #[serde(default)]
    fault_code: Option<i32>,
    #[serde(default)]
    message: Option<String>,
    #[serde(default)]
    site: Option<TestSite>,
    #[serde(default)]
    pub(crate) assertion: Option<AssertionOperands>,
    #[serde(default)]
    schedule: Option<String>,
    #[serde(default)]
    pub(crate) seed: Option<String>,
    #[serde(default)]
    steps: Option<u64>,
    #[serde(default)]
    virtual_time_ms: Option<u64>,
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct AssertionOperands {
    pub operator: String,
    pub left: String,
    pub right: String,
}

impl Execution {
    fn environment(self, step_budget: u64) -> Option<String> {
        self.driver.map(|(schedule, seed)| {
            format!(
                "schedule={},seed={seed:#x},budget={step_budget}",
                schedule.as_str()
            )
        })
    }
}

/// The seed of the `index`th explored schedule: a splitmix64 output over the
/// test's base seed, so the sequence is fixed per test and independent of the
/// other tests in the run.
fn explored_seed(base: u64, index: u32) -> u64 {
    let mut z = base.wrapping_add(u64::from(index + 1).wrapping_mul(0x9e37_79b9_7f4a_7c15));
    z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    z ^ (z >> 31)
}

/// Every execution one test gets: the first run under the selected schedule,
/// then the explored `random` schedules. A `#[real_time]` test runs once on
/// the threaded runtime.
fn executions(test: &TestCase, options: &TestRunOptions<'_>) -> Vec<Execution> {
    if test.clock == crate::test_runner::discovery::TestClock::RealTime {
        return vec![Execution { driver: None }];
    }
    let schedules = options.schedules;
    let base = schedules
        .seed
        .unwrap_or_else(|| super::stable_hash(&super::test_identity(test, options.root)));
    let mut runs = vec![Execution {
        driver: Some((schedules.schedule, base)),
    }];
    runs.extend((0..schedules.explore).map(|index| Execution {
        driver: Some((Schedule::Random, explored_seed(base, index))),
    }));
    runs
}

/// Run a set of test cases.
///
/// Each selected file is compiled once. Every test then runs in its own child
/// process using the same binary and an ordinal-selected entry.
#[must_use]
pub fn run_tests(tests: &[TestCase], options: TestRunOptions<'_>) -> TestSummary {
    if options.jobs <= 1 {
        return run_tests_serial(tests, &options);
    }

    run_tests_parallel(tests, &options)
}

fn skip_reason(test: &TestCase, engine: crate::args::TestEngine) -> String {
    if engine == crate::args::TestEngine::Vm && test.clock == TestClock::RealTime {
        "real_time requires the native engine".to_string()
    } else {
        test.ignore_reason
            .clone()
            .unwrap_or_else(|| "ignored".to_string())
    }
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

fn run_tests_serial(tests: &[TestCase], options: &TestRunOptions<'_>) -> TestSummary {
    let mut results = Vec::new();
    let mut compile_failures = Vec::new();

    // Group tests by file for efficiency while preserving discovery order.
    let mut by_file: Vec<(&str, Vec<&TestCase>)> = Vec::new();
    for test in tests {
        if let Some(pat) = options.filter {
            if !super::test_identity(test, options.root).contains(pat) {
                continue;
            }
        }
        if let Some((_, grouped_tests)) = by_file
            .iter_mut()
            .find(|(file, _)| *file == test.file.as_str())
        {
            grouped_tests.push(test);
        } else {
            by_file.push((test.file.as_str(), vec![test]));
        }
    }

    for (_, file_tests) in by_file {
        let selected: Vec<_> = file_tests
            .iter()
            .copied()
            .filter(|test| {
                (!test.ignored || options.include_ignored)
                    && !(options.engine == crate::args::TestEngine::Vm
                        && test.clock == TestClock::RealTime)
            })
            .collect();
        let compilation = if selected.is_empty() {
            None
        } else {
            let start = std::time::Instant::now();
            match compile_test(&selected, options) {
                Ok(artifact) => {
                    emit(
                        options,
                        TestEvent::FileCompiled {
                            file: reported_file(selected[0]),
                            tests: reported_test_names(&selected),
                            diagnostics: None,
                        },
                    );
                    Some(artifact)
                }
                Err(message) => {
                    emit(
                        options,
                        TestEvent::FileCompiled {
                            file: reported_file(selected[0]),
                            tests: reported_test_names(&selected),
                            diagnostics: Some(message.clone()),
                        },
                    );
                    compile_failures.push(FileCompileFailure {
                        file: reported_file(selected[0]),
                        tests: reported_test_names(&selected),
                        message,
                        duration: start.elapsed(),
                    });
                    None
                }
            }
        };
        for test in file_tests {
            if (test.ignored && !options.include_ignored)
                || (options.engine == crate::args::TestEngine::Vm
                    && test.clock == TestClock::RealTime)
            {
                let result = TestResult {
                    test: test.clone(),
                    outcome: TestOutcome::Ignored(skip_reason(test, options.engine)),
                    output: String::new(),
                    duration: Duration::ZERO,
                    report: None,
                };
                emit(options, TestEvent::TestStarted(Box::new(test.clone())));
                emit(options, TestEvent::TestFinished(Box::new(result.clone())));
                results.push(result);
                continue;
            }
            if let Some(artifact) = compilation.as_ref() {
                let ordinal = selected
                    .iter()
                    .position(|candidate| std::ptr::eq(*candidate, test))
                    .expect("selected test has a dispatcher ordinal");
                emit(options, TestEvent::TestStarted(Box::new(test.clone())));
                let result = run_compiled_test(test, ordinal, artifact, options);
                emit(options, TestEvent::TestFinished(Box::new(result.clone())));
                results.push(result);
            }
        }
    }
    summarize(results, compile_failures, options)
}

struct TestTask {
    tests: Vec<(usize, TestCase)>,
}

#[allow(
    clippy::too_many_lines,
    reason = "parallel scheduling, stable result placement, and serial-test exclusion form one cohesive execution policy"
)]
fn run_tests_parallel(tests: &[TestCase], options: &TestRunOptions<'_>) -> TestSummary {
    let mut by_file: Vec<(&str, Vec<&TestCase>)> = Vec::new();
    for test in tests {
        if options
            .filter
            .is_some_and(|pattern| !super::test_identity(test, options.root).contains(pattern))
        {
            continue;
        }
        if let Some((_, grouped_tests)) = by_file
            .iter_mut()
            .find(|(file, _)| *file == test.file.as_str())
        {
            grouped_tests.push(test);
        } else {
            by_file.push((test.file.as_str(), vec![test]));
        }
    }

    let result_count = by_file.iter().map(|(_, tests)| tests.len()).sum();
    let result_slots: Vec<Option<TestResult>> =
        std::iter::repeat_with(|| None).take(result_count).collect();
    let mut tasks = Vec::new();
    let mut result_index = 0;

    for (_, file_tests) in by_file {
        let mut file_task = Vec::new();
        for test in file_tests {
            file_task.push((result_index, test.clone()));
            result_index += 1;
        }
        tasks.push(TestTask { tests: file_task });
    }

    let next_task = AtomicUsize::new(0);
    let result_slots = Mutex::new(result_slots);
    let compile_failures = Mutex::new(Vec::new());
    let serial_gate = Mutex::new(());
    let worker_count = options.jobs.min(tasks.len().max(1));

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
                    let selected: Vec<_> = task
                        .tests
                        .iter()
                        .map(|(_, test)| test)
                        .filter(|test| {
                            (!test.ignored || options.include_ignored)
                                && !(options.engine == crate::args::TestEngine::Vm
                                    && test.clock == TestClock::RealTime)
                        })
                        .collect();
                    let start = std::time::Instant::now();
                    let artifact = if selected.is_empty() {
                        None
                    } else {
                        match compile_test(&selected, options) {
                            Ok(artifact) => {
                                emit(
                                    options,
                                    TestEvent::FileCompiled {
                                        file: reported_file(selected[0]),
                                        tests: reported_test_names(&selected),
                                        diagnostics: None,
                                    },
                                );
                                Some(artifact)
                            }
                            Err(message) => {
                                emit(
                                    options,
                                    TestEvent::FileCompiled {
                                        file: reported_file(selected[0]),
                                        tests: reported_test_names(&selected),
                                        diagnostics: Some(message.clone()),
                                    },
                                );
                                compile_failures
                                    .lock()
                                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                                    .push(FileCompileFailure {
                                        file: reported_file(selected[0]),
                                        tests: reported_test_names(&selected),
                                        message,
                                        duration: start.elapsed(),
                                    });
                                None
                            }
                        }
                    };
                    for (result_index, test) in &task.tests {
                        let skipped = (test.ignored && !options.include_ignored)
                            || (options.engine == crate::args::TestEngine::Vm
                                && test.clock == TestClock::RealTime);
                        if !skipped && artifact.is_none() {
                            continue;
                        }
                        emit(options, TestEvent::TestStarted(Box::new(test.clone())));
                        let result = if skipped {
                            TestResult {
                                test: test.clone(),
                                outcome: TestOutcome::Ignored(skip_reason(test, options.engine)),
                                output: String::new(),
                                duration: Duration::ZERO,
                                report: None,
                            }
                        } else if test.serial {
                            let ordinal = selected
                                .iter()
                                .position(|candidate| std::ptr::eq(*candidate, test))
                                .expect("selected test has a dispatcher ordinal");
                            let _serial_guard = serial_gate
                                .lock()
                                .unwrap_or_else(std::sync::PoisonError::into_inner);
                            run_compiled_test(
                                test,
                                ordinal,
                                artifact.as_ref().expect("compiled test"),
                                options,
                            )
                        } else {
                            let ordinal = selected
                                .iter()
                                .position(|candidate| std::ptr::eq(*candidate, test))
                                .expect("selected test has a dispatcher ordinal");
                            run_compiled_test(
                                test,
                                ordinal,
                                artifact.as_ref().expect("compiled test"),
                                options,
                            )
                        };
                        emit(options, TestEvent::TestFinished(Box::new(result.clone())));
                        result_slots
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner)[*result_index] =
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
        options,
    )
}

fn summarize(
    results: Vec<TestResult>,
    compile_failures: Vec<FileCompileFailure>,
    options: &TestRunOptions<'_>,
) -> TestSummary {
    let mut passed = 0;
    let mut failed = 0;
    let mut ignored = 0;
    for result in &results {
        match result.outcome {
            TestOutcome::Passed => passed += 1,
            TestOutcome::Failed(_) => failed += 1,
            TestOutcome::Ignored(_) => ignored += 1,
        }
    }
    TestSummary {
        results,
        passed,
        failed: failed + compile_failures.len(),
        ignored,
        compile_failures,
        opt_level: (options.engine == crate::args::TestEngine::Native).then_some(options.opt_level),
    }
}

pub(super) enum CompiledTestArtifact {
    Native {
        _emit_dir: tempfile::TempDir,
        binary_path: PathBuf,
        coverage: Option<hew_compile::SourceCoverageMap>,
        properties: Vec<Vec<hew_codec::property::Shape>>,
    },
    Vm {
        _emit_dir: tempfile::TempDir,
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
    if tests.iter().any(|candidate| candidate.file != test.file) {
        return Err("selected test entries span multiple source files".into());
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
    let emit_dir = tempfile::Builder::new()
        .prefix("hew_test_emit_")
        .tempdir_in(std::env::temp_dir())
        .map_err(|e| format!("cannot create temp emit dir: {e}"))?;

    let source_path = Path::new(&test.file);
    let binary_name = source_path
        .file_stem()
        .and_then(std::ffi::OsStr::to_str)
        .ok_or_else(|| "test source path has no file stem".to_string())?;
    let binary_path = compile_paths
        .target
        .executable_path(emit_dir.path(), binary_name);
    let compile_options = crate::compile::CompileOptions {
        project_dir: test.doc.as_ref().map(|doc| doc.project_dir.clone()),
        opt_level: Some(options.opt_level),
        coverage_map: options
            .coverage
            .map(|_| emit_dir.path().join("coverage.json")),
        module_search_paths: Some(compile_paths.paths.module_search_paths.clone()),
        test_entry_selections: tests.iter().map(|test| test.occurrence).collect(),
        host_admission: hew_compile::HostAdmission::Tests(
            tests
                .iter()
                .filter(|test| test.clock == TestClock::Deterministic)
                .map(|test| test.occurrence)
                .collect(),
        ),
        companion: test.companion.as_deref().map(PathBuf::from),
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
    timeout: Duration,
    execution: &Execution,
    ordinal: u32,
    options: &TestRunOptions<'_>,
    merge_output: bool,
    property: Option<&[hew_codec::Value]>,
) -> (
    Result<crate::process::BinaryRunOutcome, String>,
    Option<TestReport>,
    Option<tempfile::TempDir>,
) {
    let dir = match tempfile::Builder::new().prefix("hew_test_run_").tempdir() {
        Ok(dir) => dir,
        Err(error) => {
            return (
                Err(format!("cannot create test report directory: {error}")),
                None,
                None,
            );
        }
    };
    if let Some(values) = property {
        let mut sink = hew_codec::Sink::new(hew_codec::Format::Cbor);
        sink.value(&hew_codec::Value::Seq(values.to_vec()));
        if let Err(error) = std::fs::write(dir.path().join("property.cbor"), sink.finish()) {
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

fn property_infrastructure_failure(result: &TestResult) -> bool {
    let TestOutcome::Failed(failure) = &result.outcome else {
        return false;
    };
    matches!(
        failure.kind,
        TestFailureKind::Launch
            | TestFailureKind::Refused
            | TestFailureKind::Timeout
            | TestFailureKind::Crash
    ) || (failure.kind == TestFailureKind::Runtime
        && !result.report.as_ref().is_some_and(|report| {
            report.outcome == "exit" || (report.outcome == "passed" && report.status == 0)
        }))
}

#[expect(
    clippy::too_many_lines,
    reason = "property generation, shrinking and retained replay share one runner outcome"
)]
fn run_compiled_test(
    test: &TestCase,
    ordinal: usize,
    artifact: &CompiledTestArtifact,
    options: &TestRunOptions<'_>,
) -> TestResult {
    use proptest::prelude::*;
    use proptest::test_runner::{Config, RngSeed, TestError, TestRunner};

    let properties = match artifact {
        CompiledTestArtifact::Native { properties, .. }
        | CompiledTestArtifact::Vm { properties, .. } => properties,
    };
    let shapes = properties.get(ordinal).map_or(&[][..], Vec::as_slice);
    if shapes.is_empty() {
        return run_compiled_test_input(test, ordinal, artifact, options, None, true);
    }
    let start = std::time::Instant::now();
    let strategies = shapes
        .iter()
        .map(super::property::strategy)
        .collect::<Result<Vec<_>, _>>();
    let strategies = match strategies {
        Ok(strategies) => strategies,
        Err(error) => {
            return TestResult {
                test: test.clone(),
                outcome: TestOutcome::failed(TestFailureKind::Runtime, error),
                output: String::new(),
                duration: start.elapsed(),
                report: None,
            }
        }
    };
    let seed = options
        .schedules
        .seed
        .unwrap_or_else(|| super::stable_hash(&super::test_identity(test, options.root)));
    let mut runner = TestRunner::new(Config {
        cases: options.cases,
        rng_seed: RngSeed::Fixed(seed),
        failure_persistence: None,
        max_shrink_iters: 4096,
        max_global_rejects: 0,
        ..Config::default()
    });
    let last = std::cell::RefCell::new(None);
    let stopped = std::cell::RefCell::new(None);
    let outcome = runner.run(&strategies, |values| {
        if stopped.borrow().is_some() {
            return Err(TestCaseError::reject("property execution stopped"));
        }
        let result =
            run_compiled_test_input(test, ordinal, artifact, options, Some(&values), false);
        if property_infrastructure_failure(&result) {
            *stopped.borrow_mut() = Some(result);
            return Err(TestCaseError::reject("property execution stopped"));
        }
        let outcome = match &result.outcome {
            TestOutcome::Failed(failure) => Err(TestCaseError::fail(failure.message.clone())),
            _ => Ok(()),
        };
        *last.borrow_mut() = Some(result);
        outcome
    });
    if let Some(mut result) = stopped.into_inner() {
        result.duration = start.elapsed();
        return result;
    }
    let mut result = match outcome {
        Ok(()) => last
            .into_inner()
            .expect("a property runs at least one case"),
        Err(TestError::Fail(_, values)) => {
            let mut result =
                run_compiled_test_input(test, ordinal, artifact, options, Some(&values), true);
            if !matches!(result.outcome, TestOutcome::Failed(_)) {
                result.outcome = TestOutcome::failed(TestFailureKind::Runtime,
                    "property failed during generation or shrinking; the retained input passed on replay");
                result.duration = start.elapsed();
                return result;
            }
            if property_infrastructure_failure(&result) {
                result.duration = start.elapsed();
                return result;
            }
            if let TestOutcome::Failed(failure) = &mut result.outcome {
                let engine = match options.engine {
                    crate::args::TestEngine::Native => "native",
                    crate::args::TestEngine::Vm => "vm",
                };
                let _ = write!(failure.message, "\nminimal counterexample: {values:?}\nproperty seed: {seed:#x}\nreproduce: hew test {}{} --engine {engine} --seed {seed:#x} --cases {} --schedule {} --schedules {} --step-budget {} --timeout {}ms{}",
                    if test.doc.is_some() { "--doc " } else { "" },
                    super::test_selector(test), options.cases,
                    options.schedules.schedule.as_str(), options.schedules.explore,
                    options.step_budget, options.timeout.as_millis(),
                    if options.include_ignored { " --include-ignored" } else { "" });
            }
            result
        }
        Err(TestError::Abort(reason)) => TestResult {
            test: test.clone(),
            outcome: TestOutcome::failed(
                TestFailureKind::Runtime,
                format!("property generation stopped: {reason}"),
            ),
            output: String::new(),
            duration: start.elapsed(),
            report: None,
        },
    };
    result.duration = start.elapsed();
    result
}

#[allow(
    clippy::too_many_lines,
    reason = "one isolated execution owns its timeout, report, output, and outcome"
)]
fn run_compiled_test_input(
    test: &TestCase,
    ordinal: usize,
    artifact: &CompiledTestArtifact,
    options: &TestRunOptions<'_>,
    property: Option<&[hew_codec::Value]>,
    preserve_failure: bool,
) -> TestResult {
    let start = std::time::Instant::now();
    let timeout = test
        .timeout_ns
        .and_then(|nanos| u64::try_from(nanos).ok())
        .map_or(options.timeout, Duration::from_nanos);
    if test.doc.as_ref().is_some_and(|doc| doc.no_run) {
        return TestResult {
            test: test.clone(),
            outcome: TestOutcome::Passed,
            output: String::new(),
            duration: start.elapsed(),
            report: None,
        };
    }
    let ordinal = u32::try_from(ordinal).expect("test dispatcher ordinal exceeds u32");

    let runs = executions(test, options);
    let mut first_output = None;
    let mut first_report = None;
    let mut first_failure: Option<(Execution, TestFailure, String, Option<TestReport>)> = None;
    let mut failed_runs = 0usize;
    for (run_index, execution) in runs.iter().enumerate() {
        // An Output contract compares stdout exactly, so keep its stderr on
        // a separate pipe. Other tests retain write-ordered combined output.
        let merge_output = test
            .doc
            .as_ref()
            .is_none_or(|doc| doc.expected_stdout.is_none());
        let (run_result, report, report_dir) = execute_test_run(
            artifact,
            timeout,
            execution,
            ordinal,
            options,
            merge_output,
            property,
        );
        let (mut outcome, output) = judge_run(test, run_result, timeout, report.as_ref());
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
        match outcome {
            TestOutcome::Failed(mut failure) => {
                failed_runs += 1;
                if let (Some(trace_dir), Some(dir)) = (
                    options.trace_dir.filter(|_| preserve_failure),
                    report_dir.as_ref(),
                ) {
                    let source = dir.path().join("trace.json");
                    let hash = super::stable_hash(&super::test_selector(test));
                    let target = trace_dir.join(format!("test-{hash:016x}-{run_index}.trace.json"));
                    if !source.is_file() {
                        if let Err(error) =
                            write_incomplete_trace(&source, execution, options, &failure)
                        {
                            let _ = write!(failure.message, "\ntrace unavailable: {error}");
                        } else if first_failure.is_none() {
                            failure
                                .message
                                .push_str("\ntrace incomplete: child emitted no trace");
                        }
                    }
                    match std::fs::copy(&source, &target) {
                        Ok(_) if first_failure.is_none() => {
                            let _ = write!(failure.message, "\ntrace: {}", target.display());
                        }
                        Err(error) if first_failure.is_none() => {
                            let _ = write!(failure.message, "\ntrace unavailable: {error}");
                        }
                        _ => {}
                    }
                }
                if first_failure.is_none() {
                    if let Some(dir) = report_dir.filter(|_| preserve_failure) {
                        if dir.path().join("tmp").is_dir() {
                            let scratch = dir.keep().join("tmp");
                            let _ =
                                write!(failure.message, "\ntest scratch: {}", scratch.display());
                        }
                    }
                    first_failure = Some((*execution, failure, output, report));
                }
            }
            TestOutcome::Passed | TestOutcome::Ignored(_) => {
                first_output.get_or_insert(output);
                if first_report.is_none() {
                    first_report = report;
                }
            }
        }
    }

    let duration = start.elapsed();
    let Some((execution, failure, output, report)) = first_failure else {
        return TestResult {
            test: test.clone(),
            outcome: TestOutcome::Passed,
            output: first_output.unwrap_or_default(),
            duration,
            report: first_report,
        };
    };
    let message = match execution.driver {
        None => failure.message,
        Some((schedule, seed)) => {
            let mut message = failure.message.trim_end().to_string();
            if runs.len() > 1 {
                let _ = write!(
                    message,
                    "\nfailed on {failed_runs} of {} schedules",
                    runs.len()
                );
            }
            if property.is_some() {
                let _ = write!(message, "\nschedule {}, seed {seed:#x}", schedule.as_str());
            } else if test.doc.is_some() {
                let _ = write!(
                    message,
                    "\nschedule {}, seed {seed:#x}\nreproduce: hew test --doc {} --schedule {} --seed {seed:#x}",
                    schedule.as_str(),
                    super::test_selector(test),
                    schedule.as_str(),
                );
            } else {
                let _ = write!(
                    message,
                    "\nschedule {}, seed {seed:#x}\nreproduce: hew test {} --filter {} --schedule {} --seed {seed:#x}",
                    schedule.as_str(),
                    test.file,
                    test.name,
                    schedule.as_str(),
                );
            }
            message
        }
    };
    TestResult {
        test: test.clone(),
        outcome: TestOutcome::failed(failure.kind, message),
        output,
        duration,
        report,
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

/// Operands shorter than this that fit on one line are compared by eye.
const DIFF_THRESHOLD: usize = 40;

/// Append a line diff to a failed comparison's report when an operand is too
/// long or spans lines to compare by eye. A one-line value is split after each
/// `, ` so a record or collection diffs field by field.
fn with_operand_diff(report: String) -> String {
    let Some((head, right)) = report.rsplit_once("\n right: ") else {
        return report;
    };
    let Some((_, left)) = head.rsplit_once("\n  left: ") else {
        return report;
    };
    let right = right.trim_end_matches('\n');
    if left.len().max(right.len()) < DIFF_THRESHOLD && !left.contains('\n') && !right.contains('\n')
    {
        return report;
    }
    let pieces = |value: &str| -> Vec<String> {
        if value.contains('\n') {
            value.lines().map(str::to_string).collect()
        } else {
            value.split_inclusive(", ").map(str::to_string).collect()
        }
    };
    let (left, right) = (pieces(left), pieces(right));
    // Longest common subsequence table, then walk it into -/+ lines.
    let mut common = vec![vec![0usize; right.len() + 1]; left.len() + 1];
    for i in (0..left.len()).rev() {
        for j in (0..right.len()).rev() {
            common[i][j] = if left[i] == right[j] {
                common[i + 1][j + 1] + 1
            } else {
                common[i + 1][j].max(common[i][j + 1])
            };
        }
    }
    let mut diff = String::from("\ndiff (-left +right):");
    let (mut i, mut j) = (0, 0);
    while i < left.len() || j < right.len() {
        let line = if i < left.len() && j < right.len() && left[i] == right[j] {
            i += 1;
            j += 1;
            format!("\n    {}", left[i - 1])
        } else if i < left.len() && (j == right.len() || common[i + 1][j] >= common[i][j + 1]) {
            i += 1;
            format!("\n  - {}", left[i - 1])
        } else {
            j += 1;
            format!("\n  + {}", right[j - 1])
        };
        diff.push_str(line.trim_end());
    }
    format!("{}{diff}\n", report.trim_end_matches('\n'))
}

/// Decide one execution's outcome, returning it with the captured stdout.
#[allow(
    clippy::too_many_lines,
    reason = "the outcome classifier handles the complete runtime report and process exit contract"
)]
fn judge_run(
    test: &TestCase,
    run_result: Result<crate::process::BinaryRunOutcome, String>,
    timeout: Duration,
    report: Option<&TestReport>,
) -> (TestOutcome, String) {
    match run_result {
        Ok(crate::process::BinaryRunOutcome::Success { stdout }) => {
            if !report.is_some_and(|report| report.outcome == "passed" && report.status == 0) {
                (
                    TestOutcome::failed(
                        TestFailureKind::Runtime,
                        "test exited without a valid runtime report",
                    ),
                    stdout,
                )
            } else if test.should_panic {
                (
                    TestOutcome::failed(
                        TestFailureKind::Runtime,
                        "expected a Hew fault, but test completed successfully",
                    ),
                    stdout,
                )
            } else {
                (TestOutcome::Passed, stdout)
            }
        }
        Ok(crate::process::BinaryRunOutcome::Failed {
            stdout,
            stderr,
            exit_code,
            signal,
        }) => {
            let expected_fault = signal
                .is_none()
                .then_some(report)
                .flatten()
                .and_then(|report| {
                    (report.status == exit_code
                        && report.outcome == "fault"
                        && report.fault_code.is_some_and(|code| code > 0))
                    .then(|| {
                        let kind = report.fault_kind.as_deref().unwrap_or("HewFault");
                        match report.message.as_deref() {
                            Some(message) => format!("{kind}: {message}"),
                            None => kind.to_string(),
                        }
                    })
                });
            if test.should_panic
                && expected_fault.as_ref().is_some_and(|actual| {
                    test.should_panic_message
                        .as_ref()
                        .is_none_or(|fragment| actual.contains(fragment))
                })
            {
                (TestOutcome::Passed, stdout)
            } else {
                let mut msg = if stderr.is_empty() {
                    let mut message = report
                        .and_then(|report| report.message.clone())
                        .unwrap_or_else(|| {
                            if stdout.is_empty() {
                                "test exited with non-zero status".to_string()
                            } else {
                                stdout.clone()
                            }
                        });
                    if !message.contains("\n  left: ") {
                        if let Some(assertion) = report.and_then(|report| report.assertion.as_ref())
                        {
                            let _ = write!(
                                message,
                                "\n  left: {}\n right: {}",
                                assertion.left, assertion.right
                            );
                        }
                    }
                    with_operand_diff(message)
                } else {
                    with_operand_diff(stderr.clone())
                };
                if let Some(site) = report.and_then(|report| report.site.as_ref()) {
                    let _ = write!(msg, "\n  at {}:{}:{}", site.file, site.line, site.col);
                }
                if test.should_panic {
                    msg = match (&test.should_panic_message, expected_fault) {
                        (Some(fragment), Some(actual)) => {
                            format!("expected fault containing {fragment:?}, got {actual:?}\n{msg}")
                        }
                        _ => format!("expected a Hew fault, got another failure: {msg}"),
                    };
                }
                let kind = match report.map(|report| report.outcome.as_str()) {
                    Some("refused") => TestFailureKind::Refused,
                    Some("launch") => TestFailureKind::Launch,
                    Some("fault")
                        if report.is_some_and(|record| {
                            record.fault_kind.as_deref() == Some("UserPanic")
                        }) =>
                    {
                        if report.is_some_and(|record| record.assertion.is_some()) {
                            TestFailureKind::Assertion
                        } else {
                            TestFailureKind::Panic
                        }
                    }
                    Some("fault") => TestFailureKind::Trap,
                    Some("error_return") => TestFailureKind::ErrorReturn,
                    Some("exit") => TestFailureKind::Runtime,
                    _ if msg.contains("step budget") => TestFailureKind::StepBudget,
                    _ if msg.contains("deadlock") => TestFailureKind::Deadlock,
                    _ => TestFailureKind::Crash,
                };
                (TestOutcome::failed(kind, msg), stdout)
            }
        }
        Ok(crate::process::BinaryRunOutcome::Timeout { stdout, stderr }) => {
            // What the test wrote on stderr ends with its report of what held
            // it open; with merged output the report is in `stdout`.
            let mut message = format!(
                "test timed out after {}",
                crate::process::format_timeout(timeout)
            );
            if !stderr.trim().is_empty() {
                let _ = write!(message, "\n{}", stderr.trim_end());
            }
            (
                TestOutcome::failed(TestFailureKind::Timeout, message),
                stdout,
            )
        }
        Err(e) => (
            TestOutcome::failed(
                TestFailureKind::Launch,
                format!("cannot execute test binary: {e}"),
            ),
            String::new(),
        ),
    }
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
                cases: 100,
                opt_level: hew_codegen_rs::OptLevel::O0,
                filter: None,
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
                cases: 100,
                opt_level: hew_codegen_rs::OptLevel::O0,
                filter: None,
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
                cases: 100,
                opt_level,
                filter: None,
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
    fn a_debug_run_builds_a_different_executable() {
        if !require_codegen() {
            return;
        }
        let dir = tempfile::tempdir().expect("create source directory");
        let source = dir.path().join("greeter.hew");
        std::fs::write(&source, "fn main() {\n    println(1);\n}\n").expect("write source");
        let options = crate::compile::CompileOptions {
            opt_level: Some(hew_codegen_rs::OptLevel::O0),
            module_search_paths: Some(cargo_test_compile_paths().paths.module_search_paths.clone()),
            ..crate::compile::CompileOptions::default()
        };
        let target = crate::resolve_run_target(None);
        let executable = |debug| {
            let artifact = crate::compile_temp_run_artifact(
                source.to_str().expect("utf-8 path"),
                &options,
                &target,
                debug,
                &[],
            )
            .unwrap_or_else(|_| panic!("compile with debug={debug}"));
            std::fs::read(artifact.path()).expect("read executable")
        };
        assert!(
            executable(false) != executable(true),
            "-g added no debug information"
        );
    }

    #[test]
    fn passing_test() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r"
#[test]
fn test_pass() {
    assert(true);
}
",
        );
        assert_eq!(summary.passed, 1, "{}", describe(&summary));
        assert_eq!(summary.failed, 0, "{}", describe(&summary));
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
    fn compile_failure_has_compile_kind() {
        if !require_codegen() {
            return;
        }
        let summary = run_inline(
            r#"
#[test]
fn test_compile_failure() {
    let value: i64 = "not an integer";
    assert(value == 0);
}
"#,
        );
        assert_eq!(summary.failed, 1, "{}", describe(&summary));
        assert!(summary.results.is_empty(), "{summary:?}");
        assert_eq!(summary.compile_failures.len(), 1);
        assert!(summary.compile_failures[0].message.contains("type"));
        assert_eq!(summary.compile_failures[0].tests, ["test_compile_failure"]);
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
                occurrence: hew_types::DeclarationOccurrence::new(
                    None,
                    &(0..0),
                    hew_types::DeclarationKind::Function,
                    0,
                ),
                companion: None,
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
                occurrence: hew_types::DeclarationOccurrence::new(
                    None,
                    &(0..0),
                    hew_types::DeclarationKind::Function,
                    0,
                ),
                companion: None,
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
                occurrence: hew_types::DeclarationOccurrence::new(
                    None,
                    &(0..0),
                    hew_types::DeclarationKind::Function,
                    0,
                ),
                companion: None,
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
                cases: 100,
                opt_level: hew_codegen_rs::OptLevel::O0,
                filter: None,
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
