//! Each execution has its own guest or child process.
use super::discovery::{TestCase, TestClock};
use hew_compile::command::shell_word;
use serde::{Deserialize, Serialize};
use std::fmt::Write as _;
use std::path::Path;
use std::time::Duration;
use web_time::Instant;

pub const DEFAULT_TEST_TIMEOUT: Duration = Duration::from_secs(30);
pub const DEFAULT_CASES: std::num::NonZeroU32 = std::num::NonZeroU32::new(100).unwrap();
pub const DEFAULT_STEP_BUDGET: u64 = 10_000_000;

/// Result of running a native binary under a timeout.
#[derive(Debug)]
pub enum BinaryRunOutcome {
    /// The process exited successfully and produced stdout.
    Success { stdout: String },
    /// The process exited unsuccessfully and produced captured output.
    Failed {
        stdout: String,
        stderr: String,
        exit_code: i32,
        /// The terminating signal number when the child was killed by a
        /// signal (Unix), e.g. `8` for `SIGFPE`. `None` when the child exited
        /// normally with a non-zero code or on platforms without signals.
        signal: Option<i32>,
    },
    /// The process exceeded the timeout and was terminated. Holds what it
    /// wrote, including the report it gave when asked what held it open.
    Timeout { stdout: String, stderr: String },
}

/// Format a timeout duration using the existing CLI text style.
pub fn format_timeout(timeout: Duration) -> String {
    if timeout.as_millis() > 0 && timeout.as_millis() < 1_000 {
        format!("{}ms", timeout.as_millis())
    } else {
        format!("{}s", timeout.as_secs())
    }
}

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
    pub fn failed(kind: TestFailureKind, message: impl Into<String>) -> Self {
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
    pub opt_level: Option<u8>,
}

/// A file-level compilation failure and the selected tests it prevented.
#[derive(Debug)]
pub struct FileCompileFailure {
    pub file: String,
    pub tests: Vec<String>,
    pub message: String,
    pub duration: Duration,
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

/// A selector in a reproduction command is one shell argument, even for a
/// path containing spaces or a documentation identity containing parentheses.
fn replay_selector(test: &TestCase) -> String {
    let quoted = shell_word(&super::test_selector(test));
    if test.doc.is_some() {
        format!("--doc {quoted}")
    } else {
        quoted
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
    pub const fn as_str(self) -> &'static str {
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
pub struct Execution {
    pub driver: Option<(Schedule, u64)>,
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
    pub benchmarks: Vec<(u64, u64)>,
    #[serde(default)]
    pub coverage: std::collections::BTreeMap<u32, u64>,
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
    pub assertion: Option<AssertionOperands>,
    #[serde(default)]
    schedule: Option<String>,
    #[serde(default)]
    pub seed: Option<String>,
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
    pub fn environment(self, step_budget: u64) -> Option<String> {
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
fn executions(test: &TestCase, options: &RunOptions<'_>) -> Vec<Execution> {
    if test.clock == TestClock::RealTime {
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

pub fn summarize(
    results: Vec<TestResult>,
    compile_failures: Vec<FileCompileFailure>,
    opt_level: Option<u8>,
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
        opt_level,
    }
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

/// Operands shorter than this that fit on one line are compared by eye.
const DIFF_THRESHOLD: usize = 40;

/// Append a line diff to a failed comparison's report when an operand is too
/// long or spans lines to compare by eye. A one-line value is split after each
/// `, ` so a record or collection diffs field by field.
pub fn with_operand_diff(report: String) -> String {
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
pub fn judge_run(
    test: &TestCase,
    run_result: Result<BinaryRunOutcome, String>,
    timeout: Duration,
    report: Option<&TestReport>,
) -> (TestOutcome, String) {
    match run_result {
        Ok(BinaryRunOutcome::Success { stdout }) => {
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
        Ok(BinaryRunOutcome::Failed {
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
        Ok(BinaryRunOutcome::Timeout { stdout, stderr }) => {
            // What the test wrote on stderr ends with its report of what held
            // it open; with merged output the report is in `stdout`.
            let mut message = format!("test timed out after {}", format_timeout(timeout));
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

pub fn groups(tests: &[TestCase]) -> Vec<Vec<(usize, &TestCase)>> {
    let mut indices = rustc_hash::FxHashMap::default();
    let mut tasks = Vec::<Vec<(usize, &TestCase)>>::new();
    for (index, test) in tests.iter().enumerate() {
        let root = test
            .module_entry
            .as_deref()
            .unwrap_or_else(|| Path::new(&test.file));
        let task = indices
            .entry((root, test.doc.as_ref().map(|doc| &doc.selector)))
            .or_insert_with(|| {
                tasks.push(Vec::new());
                tasks.len() - 1
            });
        tasks[*task].push((index, test));
    }
    tasks
}
pub fn ignored(test: &TestCase) -> TestResult {
    TestResult::new(
        test,
        TestOutcome::Ignored(
            test.ignore_reason
                .clone()
                .unwrap_or_else(|| "ignored".into()),
        ),
    )
}

impl TestResult {
    pub fn new(test: &TestCase, outcome: TestOutcome) -> Self {
        Self {
            test: test.clone(),
            outcome,
            output: String::new(),
            duration: Duration::ZERO,
            report: None,
        }
    }
}

pub fn property_bytes(values: &[hew_codec::Value]) -> Vec<u8> {
    let mut sink = hew_codec::Sink::new(hew_codec::Format::Cbor);
    sink.value(&hew_codec::Value::Seq(values.to_vec()));
    sink.finish()
}

#[derive(Clone, Copy)]
pub struct RunOptions<'a> {
    pub root: &'a Path,
    pub engine: &'static str,
    pub cases: u32,
    pub include_ignored: bool,
    pub step_budget: u64,
    pub timeout: Duration,
    pub schedules: ScheduleOptions,
}

pub struct Attempt<'a> {
    pub execution: Execution,
    pub index: usize,
    pub timeout: Duration,
    pub property: Option<&'a [hew_codec::Value]>,
    pub preserve_failure: bool,
    pub first: bool,
}

pub type Evidence = (TestOutcome, String, Option<TestReport>);

pub async fn run_case<E>(
    test: &TestCase,
    shapes: &[hew_codec::property::Shape],
    options: &RunOptions<'_>,
    mut execute: impl AsyncFnMut(Attempt<'_>) -> Result<Evidence, E>,
) -> Result<TestResult, E> {
    let start = Instant::now();
    let mut result = if shapes.is_empty() {
        run_input(test, options, &mut execute, None, true).await?
    } else {
        run_property(test, shapes, options, &mut execute).await?
    };
    result.duration = start.elapsed();
    Ok(result)
}

async fn run_property<E>(
    test: &TestCase,
    shapes: &[hew_codec::property::Shape],
    options: &RunOptions<'_>,
    execute: &mut impl AsyncFnMut(Attempt<'_>) -> Result<Evidence, E>,
) -> Result<TestResult, E> {
    use proptest::strategy::{Strategy, ValueTree};
    use proptest::test_runner::{Config, RngSeed, TestRunner};
    let fail =
        |message| TestResult::new(test, TestOutcome::failed(TestFailureKind::Runtime, message));
    let strategies = match shapes
        .iter()
        .map(super::property::strategy)
        .collect::<Result<Vec<_>, _>>()
    {
        Ok(strategies) => strategies,
        Err(error) => return Ok(fail(error)),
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

    // TestRunner::run takes a synchronous callback. Advance its value trees
    // explicitly so each candidate can wait for a worker or a child process.
    for index in 0..options.cases {
        *runner.rng() = runner.new_rng();
        let mut tree = match strategies.new_tree(&mut runner) {
            Ok(tree) => tree,
            Err(reason) => return Ok(fail(format!("property generation stopped: {reason}"))),
        };
        let mut result = run_input(test, options, execute, Some(&tree.current()), false).await?;
        if !matches!(result.outcome, TestOutcome::Failed(_)) {
            if index + 1 == options.cases {
                return Ok(result);
            }
            continue;
        }
        if property_infrastructure_failure(&result) {
            return Ok(result);
        }
        let mut simpler = tree.simplify();
        for _ in 0..runner.config().max_shrink_iters {
            if !simpler {
                break;
            }
            result = run_input(test, options, execute, Some(&tree.current()), false).await?;
            if property_infrastructure_failure(&result) {
                return Ok(result);
            }
            simpler = if matches!(result.outcome, TestOutcome::Failed(_)) {
                tree.simplify()
            } else {
                tree.complicate()
            };
        }
        if simpler {
            while tree.complicate() {}
        }
        let values = tree.current();
        let mut result = run_input(test, options, execute, Some(&values), true).await?;
        if !matches!(result.outcome, TestOutcome::Failed(_)) {
            result.outcome = TestOutcome::failed(TestFailureKind::Runtime,
                    "property failed during generation or shrinking; the retained input passed on replay");
            return Ok(result);
        }
        if property_infrastructure_failure(&result) {
            return Ok(result);
        }
        if let TestOutcome::Failed(failure) = &mut result.outcome {
            let engine = options.engine;
            let _ = write!(failure.message, "\nminimal counterexample: {values:?}\nproperty seed: {seed:#x}\nreproduce: hew test {} --engine {engine} --seed {seed:#x} --cases {} --schedule {} --schedules {} --step-budget {} --timeout {}ms{}",
                    replay_selector(test), options.cases,
                    options.schedules.schedule.as_str(), options.schedules.explore,
                    options.step_budget, options.timeout.as_millis(),
                    if options.include_ignored { " --include-ignored" } else { "" });
        }

        return Ok(result);
    }
    unreachable!("property cases must be positive")
}

async fn run_input<E>(
    test: &TestCase,
    options: &RunOptions<'_>,
    execute: &mut impl AsyncFnMut(Attempt<'_>) -> Result<Evidence, E>,
    property: Option<&[hew_codec::Value]>,
    preserve_failure: bool,
) -> Result<TestResult, E> {
    let timeout = test
        .timeout_ns
        .and_then(|nanos| u64::try_from(nanos).ok())
        .map_or(options.timeout, Duration::from_nanos);

    if test.doc.as_ref().is_some_and(|doc| doc.no_run) {
        return Ok(TestResult::new(test, TestOutcome::Passed));
    }
    let runs = executions(test, options);
    let mut first_output = None;
    let mut first_report = None;
    let mut first_failure: Option<(Execution, TestFailure, String, Option<TestReport>)> = None;
    let mut failed_runs = 0usize;
    for (run_index, execution) in runs.iter().enumerate() {
        let (outcome, output, report) = execute(Attempt {
            execution: *execution,
            index: run_index,
            timeout,
            property,
            preserve_failure,
            first: first_failure.is_none(),
        })
        .await?;
        match outcome {
            TestOutcome::Failed(failure) => {
                failed_runs += 1;
                if first_failure.is_none() {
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

    let duration = Duration::ZERO;
    let Some((execution, failure, output, report)) = first_failure else {
        return Ok(TestResult {
            test: test.clone(),
            outcome: TestOutcome::Passed,
            output: first_output.unwrap_or_default(),
            duration,
            report: first_report,
        });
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
            } else {
                let engine = options.engine;
                let _ = write!(
                    message,
                    "\nschedule {}, seed {seed:#x}\nreproduce: hew test {} --engine {engine} --schedule {} --seed {seed:#x}",
                    schedule.as_str(), replay_selector(test), schedule.as_str(),
                );
            }
            message
        }
    };
    Ok(TestResult {
        test: test.clone(),
        outcome: TestOutcome::failed(failure.kind, message),
        output,
        duration,
        report,
    })
}
