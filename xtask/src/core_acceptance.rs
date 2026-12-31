use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::fs;
use std::hash::{DefaultHasher, Hash as _, Hasher as _};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::thread;
use std::time::{Duration, SystemTime};

use hew_testutil::compiler_batch::{CompilerBatch, Ended};
use hew_testutil::schedule;
use serde::Deserialize;

#[cfg(unix)]
mod interrupts;

#[cfg(unix)]
use crate::command::run_starved;
use crate::command::{requests, run_command, CommandResult};
use crate::lock_order;
use crate::package_copy;
use crate::workspace_root;

type Result<T> = std::result::Result<T, String>;

#[derive(Debug, Deserialize)]
struct Manifest {
    #[serde(rename = "case")]
    cases: Vec<Case>,
}

#[derive(Debug, Clone, Deserialize)]
struct Case {
    id: String,
    intent: String,
    /// The `.hew` the case observes, resolved against
    /// `tests/core-acceptance/`. A case may point outside that directory —
    /// `../vertical-slice/accept/x.hew`, `../../examples/y.hew` — so a case
    /// names an existing source instead of duplicating it.
    source: PathBuf,
    /// Flat input directory copied independently for each execution profile.
    fixtures: Option<PathBuf>,
    suites: Vec<String>,
    #[serde(default)]
    platforms: Vec<String>,
    /// Why the `races` suite leaves the program out: what `ThreadSanitizer`
    /// cannot do.
    not_races: Option<String>,
    /// Why the `starved` suite leaves the program out: a time limit of its own
    /// that no program can keep there.
    not_starved: Option<String>,
    timeout_seconds: u64,
    /// A case without a `kind` is `run`: compile and execute at O0 and O2.
    #[serde(default)]
    kind: CaseKind,
    /// `kind = "run"` only: environment the compiled binary runs under. The
    /// migrated vertical-slice fixtures carry `HEW_WORKERS` here because
    /// their observed output depends on the scheduler's worker count.
    #[serde(default)]
    env: BTreeMap<String, String>,
    /// `kind = "run"` only: arguments after the executable name, in input order.
    #[serde(default)]
    argv: Vec<String>,
    /// The engines that run the case. Absent, the case runs once, natively,
    /// under `[case.env]` as written. Present, the runner owns the scheduler
    /// environment: `threads` runs once per entry of `workers` and `driver`
    /// runs under `deterministic`, so `HEW_WORKERS` and `HEW_DETERMINISTIC`
    /// are refused in `[case.env]`. `wasi` and `vm` name the sandbox engines
    /// whose tests (`hew-cli/tests/wasi_run_e2e.rs`,
    /// `hew-wasm/tests/sandbox_parity.rs`) select the same case.
    #[serde(default)]
    engines: Vec<Engine>,
    /// A test-only instruction ceiling, independent of driver scheduling.
    vm_step_budget: Option<std::num::NonZeroU32>,
    /// Request live host services for a non-replayable VM run.
    #[serde(default)]
    vm_live: bool,
    /// Worker counts the `threads` engine runs; none means the default.
    #[serde(default)]
    workers: Vec<u32>,
    /// The `HEW_DETERMINISTIC` value of the `driver` engine; none means the
    /// driver's default schedule.
    #[serde(default)]
    deterministic: Option<String>,
    #[serde(default)]
    expected: ExpectedOutcome,
}

/// An engine that runs a case.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Engine {
    Threads,
    Driver,
    Wasi,
    /// A side module under the wasm host, for what plain WASI lacks.
    Module,
    Vm,
}

const WORKERS_VARIABLE: &str = "HEW_WORKERS";
const DETERMINISTIC_VARIABLE: &str = schedule::DETERMINISTIC_ENV;

/// One native execution of a case: the scheduler it runs under.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Row {
    driver: bool,
    workers: Option<String>,
    schedule: Option<String>,
    /// The number of the run, on worker threads. The std of the `races` build
    /// pauses before locks and atomic writes in an order this picks.
    noise: Option<u64>,
}

impl Row {
    fn label(&self) -> String {
        format!(
            "engine={} workers={} schedule={}",
            if self.driver { "driver" } else { "threads" },
            self.workers.as_deref().unwrap_or("default"),
            self.schedule.as_deref().unwrap_or("none"),
        )
    }
}

impl Case {
    /// The native executions of the case: the engines it names, or the one
    /// its `[case.env]` describes.
    fn rows(&self) -> Vec<Row> {
        if self.engines.is_empty() {
            let schedule = self.env.get(DETERMINISTIC_VARIABLE).cloned();
            return vec![Row {
                driver: schedule.is_some(),
                workers: self.env.get(WORKERS_VARIABLE).cloned(),
                schedule,
                noise: None,
            }];
        }
        let mut rows = Vec::new();
        if self.engines.contains(&Engine::Threads) {
            if self.workers.is_empty() {
                rows.push(Row {
                    driver: false,
                    workers: None,
                    schedule: None,
                    noise: None,
                });
            }
            rows.extend(self.workers.iter().map(|workers| Row {
                driver: false,
                workers: Some(workers.to_string()),
                schedule: None,
                noise: None,
            }));
        }
        if self.engines.contains(&Engine::Driver) {
            rows.push(Row {
                driver: true,
                workers: None,
                schedule: Some(self.deterministic.clone().unwrap_or_default()),
                noise: None,
            });
        }
        rows
    }
}

/// What the runs of one repeat have in common.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Plan {
    /// Every run takes the declared row.
    Row(Row),
    /// Run `n` takes the schedule of seed `first + n - 1`.
    Seeds { first: u64, clock: schedule::Clock },
}

impl Plan {
    /// How many of `repeat` runs can differ. A declared schedule gives the same
    /// run every time.
    fn runs(&self, repeat: usize) -> usize {
        match self {
            Self::Row(row) if row.driver => 1,
            _ => repeat,
        }
    }

    /// The row and the seed, when one drives it, of the `run`th run (from 1).
    /// The pauses of a worker-thread row in the races suite count up from
    /// `noise`.
    fn run(&self, run: usize, noise: Option<u64>) -> (Row, Option<u64>) {
        match self {
            Self::Row(row) => {
                let mut row = row.clone();
                row.noise = noise
                    .filter(|_| !row.driver)
                    .map(|first| first.wrapping_add(run as u64 - 1));
                let seed = row.noise;
                (row, seed)
            }
            Self::Seeds { first, clock } => {
                let seed = first.wrapping_add(run as u64 - 1);
                let row = Row {
                    driver: true,
                    workers: None,
                    schedule: Some(schedule::seeded(seed, *clock)),
                    noise: None,
                };
                (row, Some(seed))
            }
        }
    }
}

impl Case {
    /// The rows as declared, or their stand-ins under the seeds from `seed`.
    ///
    /// The threads rows share one stand-in, because a worker count means
    /// nothing to a schedule, and its clock may lag as a host's does. A driver
    /// row on the default schedule keeps its exact clock; one that names a
    /// schedule expects that schedule's output, so it stays as declared. So do
    /// the rows of a case that names only `threads`: it needs worker threads or
    /// the host clock. `needs_host` says the compiler found host operations the
    /// driver cannot schedule, which keeps the threads rows too.
    fn plans(&self, seed: Option<u64>, needs_host: bool) -> Vec<Plan> {
        let needs_threads = needs_host
            || !self.engines.is_empty()
                && !self
                    .engines
                    .iter()
                    .any(|engine| matches!(engine, Engine::Driver | Engine::Wasi));
        let mut plans = Vec::new();
        for row in self.rows() {
            let clock = match &row.schedule {
                None if !needs_threads => Some(schedule::Clock::Lagging),
                Some(schedule) if schedule.is_empty() => Some(schedule::Clock::Exact),
                _ => None,
            };
            let plan = match (seed, clock) {
                (Some(first), Some(clock)) => Plan::Seeds { first, clock },
                _ => Plan::Row(row),
            };
            if !plans.contains(&plan) {
                plans.push(plan);
            }
        }
        plans
    }
}

/// What compiling a case gave.
enum Compiled {
    Binary(PathBuf),
    /// The program reaches, or may reach, host operations the driver cannot
    /// schedule.
    NeedsHost,
    /// The log says why.
    Failed,
}

/// How one execution of a compiled case ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Outcome {
    Passed,
    Failed,
    /// The runner's own hang guard ended the program.
    TimedOut,
}

impl Outcome {
    fn of(passed: bool) -> Self {
        if passed {
            Self::Passed
        } else {
            Self::Failed
        }
    }
}

/// What a case proves.
///
/// - `Run` (the default) compiles and executes the source at O0 and O2
///   against an exact stdout/exit expectation.
/// - `Check` runs `hew check` once and asserts the *exact* set of
///   diagnostics it reports: nothing extra, nothing missing.
/// - `Reject` runs `hew check` once and asserts the compile was refused and
///   that the named diagnostics are among the ones reported. This is the
///   vertical-slice reject oracle: it pins the diagnostic that matters
///   without freezing every unrelated cascade line around it.
///
/// Safety (ASan/LSan) stays a suite selected by `suites`, not a case kind —
/// only a `run` case is ever sanitizer-compiled.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize, Default)]
#[serde(rename_all = "lowercase")]
enum CaseKind {
    #[default]
    Run,
    Check,
    Reject,
}

impl CaseKind {
    fn label(self) -> &'static str {
        match self {
            Self::Run => "run",
            Self::Check => "check",
            Self::Reject => "reject",
        }
    }

    fn parse(text: &str) -> Result<Self> {
        match text {
            "run" => Ok(Self::Run),
            "check" => Ok(Self::Check),
            "reject" => Ok(Self::Reject),
            other => Err(format!(
                "unknown core-acceptance kind {other:?}; expected run, check or reject"
            )),
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize)]
#[serde(deny_unknown_fields)]
struct ExpectedOutcome {
    /// `kind = "run"` only, and required there: the exact stdout the
    /// program must produce. `Option` (not a default-empty `String`) so a
    /// run case that forgets it is a validation error, not a silent pass
    /// against an empty expectation.
    ///
    /// A `run` case declares exactly one of `stdout` or `stdout_file`; both
    /// or neither is a validation error. `resolve_stdout_files` reads
    /// `stdout_file` into this field before `validate_manifest` runs, so
    /// every later reader (including `run_expectation`) sees one exact
    /// stdout string regardless of which form the case used.
    #[serde(default)]
    stdout: Option<String>,
    /// `kind = "run"` only: the exact stdout as a file, resolved against
    /// `tests/core-acceptance/` like `source`. Lets a case share its
    /// expectation with a published example's `.expected` file — one
    /// authority for what the example prints — instead of duplicating the
    /// text inline. Cleared once `resolve_stdout_files` folds its content
    /// into `stdout`.
    #[serde(default)]
    stdout_file: Option<PathBuf>,
    /// `kind = "run"` only, and required there: see `stdout` for why this is
    /// `Option` rather than default-zero.
    #[serde(default)]
    exit: Option<i32>,
    /// `kind = "check"` only: the exact diagnostics `hew check --format json`
    /// must report, matched as a set on code with optional source coordinates,
    /// severity and source provenance.
    #[serde(default)]
    diagnostics: Vec<ExpectedDiagnostic>,
    /// `kind = "run"` only: the program-end reports on stderr, normalized by
    /// `hew_testutil::program_end_reports`. Absent, stderr is not compared; an empty string
    /// says the program ends without a report. Every engine compares it.
    #[serde(default)]
    reports: Option<String>,
}

impl ExpectedOutcome {
    /// The `(stdout, exit)` a `run` case expects. `validate_manifest`
    /// requires both to be present before a `run` case ever reaches
    /// `execute`, so the `expect`s here document an already-checked
    /// invariant rather than a fallible lookup.
    fn run_expectation(&self) -> (&str, i32) {
        (
            self.stdout
                .as_deref()
                .expect("run case validated to have expected stdout"),
            self.exit
                .expect("run case validated to have an expected exit"),
        )
    }
}

/// One expected diagnostic for a `check` case.
///
/// `code` is the JSON diagnostic's `code` field verbatim — the stable `kind`
/// discriminant `hew check --format json` emits (see
/// `hew-cli/src/diagnostic_json.rs`). Human-readable messages are deliberately
/// outside the executable contract.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(deny_unknown_fields)]
struct ExpectedDiagnostic {
    code: String,
    #[serde(default)]
    reason: Option<serde_json::Value>,
    /// Constrain coordinates only when location is part of the case's purpose.
    #[serde(default)]
    line: Option<usize>,
    #[serde(default)]
    column: Option<usize>,
    /// `error`, `warning`, `note` or `info`, matched when named; an
    /// unspecified severity matches any.
    #[serde(default)]
    severity: Option<String>,
    /// The source file the diagnostic must be reported against, matched as a
    /// path suffix so a case never pins the checkout's absolute location. A
    /// multi-file case uses it to prove provenance: an imported file's spans
    /// are its own byte offsets, so an untagged diagnostic renders against the
    /// root source at whatever text shares the offset.
    #[serde(default)]
    file: Option<String>,
}

#[derive(Debug)]
struct Options {
    suite: String,
    cases: Vec<String>,
    /// Empty means every kind.
    kinds: Vec<CaseKind>,
    hew_bin: PathBuf,
    timeout_seconds: Option<u64>,
    compile_timeout_seconds: u64,
    jobs: usize,
    /// `Some((shard, total))` selects a stable 1-of-`total` slice of the
    /// selected cases, sorted by id. `shard` is 0-based.
    partition: Option<(usize, usize)>,
    /// Print each selected execution instead of running it.
    list: bool,
    /// Keep only cases whose id contains one of these; empty keeps all.
    matching: Vec<String>,
    /// Execute each run case this many times per profile, compiling once.
    repeat: usize,
    /// The first seed of the schedules explored, or none for the rows as
    /// declared.
    seed: Option<u64>,
    /// The first seed of the pauses in the [`RACES`] and [`STARVED`] suites and
    /// of the stops in [`INTERRUPTS`].
    noise: Option<u64>,
    /// Optimization profiles each run case compiles at.
    profiles: Vec<Profile>,
    /// Compile every case as a user does, and not only those that
    /// [`compiles_alone`] picks.
    alone: bool,
    /// Where compiles that share a process find and keep objects.
    object_cache: Option<PathBuf>,
    /// Where the [`RACES`] suite leaves its recordings for `lock-order` to
    /// check with those of other shards, instead of checking them itself.
    lock_order: Option<PathBuf>,
}

/// Whether a case compiles as a user's program does: one level at a time, in a
/// compiler process of its own, and with its own copy of the runtime. That
/// takes several times as long as sharing all three, so one case in 32 does.
/// The safety and races suites compile every case this way.
fn compiles_alone(case: &Case) -> bool {
    let mut hash = DefaultHasher::new();
    case.id.hash(&mut hash);
    hash.finish().is_multiple_of(32)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Profile {
    O0,
    O2,
}

impl Profile {
    const ALL: [Self; 2] = [Self::O0, Self::O2];

    fn parse(level: &str) -> Result<Self> {
        match level {
            "0" => Ok(Self::O0),
            "2" => Ok(Self::O2),
            _ => Err(format!("--opt-level must be 0 or 2, got {level:?}")),
        }
    }

    /// The requested levels in pipeline order, or both when none is named.
    fn selected(requested: &[Self]) -> Vec<Self> {
        Self::ALL
            .into_iter()
            .filter(|profile| requested.is_empty() || requested.contains(profile))
            .collect()
    }

    fn cli_level(self) -> &'static str {
        match self {
            Self::O0 => "0",
            Self::O2 => "2",
        }
    }

    fn label(self) -> &'static str {
        match self {
            Self::O0 => "O0",
            Self::O2 => "O2",
        }
    }
}

pub(crate) fn run(args: &[String]) -> Result<()> {
    if matches!(args, [flag] if flag == "--help" || flag == "-h") {
        println!("{}", usage());
        return Ok(());
    }
    let options = parse_options(args)?;
    let root = workspace_root()?;
    let run_dir = tempfile::tempdir()
        .map_err(|err| format!("create core acceptance temporary directory: {err}"))?;
    let mut manifest = load_manifest(&root, &options.cases)?;
    resolve_stdout_files(&mut manifest, &root)?;
    validate_manifest(&manifest, &root)?;
    let ratchet = load_expected_failures(&root, &manifest, current_platform(), &options.cases)?;
    let mut selected = if on_worker_threads(&options.suite) {
        select_threaded(&manifest, &options)?
    } else {
        select_cases(&manifest, &options.suite, &options.cases, &options.kinds)?
    };
    let platform = current_platform();
    selected.retain(|case| {
        let applicable =
            case.platforms.is_empty() || case.platforms.iter().any(|member| member == platform);
        if !applicable {
            println!(
                "EXCLUDED {} host={platform} platforms={:?}",
                case.id, case.platforms
            );
        }
        applicable
    });
    if !options.matching.is_empty() {
        selected.retain(|case| {
            options
                .matching
                .iter()
                .any(|part| case.id.contains(part.as_str()))
        });
    }
    if selected.is_empty() {
        return Err(format!(
            "no selected core acceptance cases apply to {platform}"
        ));
    }
    if let Some(partition) = options.partition {
        selected = partition_cases(selected, partition);
    }
    if options.list {
        list_rows(&selected, &options);
        return Ok(());
    }
    let fingerprint = compiler_fingerprint(&options.hew_bin)?;
    let instrumentation = Instrumentation::of_suite(&options.suite);
    instrumentation.require_host(&options.suite)?;

    println!(
        "core-acceptance compiler={} version={fingerprint:?} host={}-{} instrumentation-requested={}",
        options.hew_bin.display(),
        std::env::consts::OS,
        std::env::consts::ARCH,
        instrumentation.label(),
    );
    println!(
        "core-acceptance suite={} selected={} jobs={} repeat={} build=prebuilt",
        options.suite,
        selected.len(),
        options.jobs,
        options.repeat,
    );
    print_schedules(&selected, &options);

    let runner = Runner {
        options: &options,
        root: &root,
        run_dir: run_dir.path(),
        instrumentation,
        batch: (instrumentation == Instrumentation::None && !options.alone)
            .then(|| CompilerBatch::start(&options.hew_bin, &root, options.jobs))
            .transpose()?,
    };
    let locks = runner.locks();
    let records_locks = instrumentation == Instrumentation::Thread && cfg!(target_os = "linux");
    if records_locks {
        fs::create_dir_all(&locks).map_err(|err| format!("create {}: {err}", locks.display()))?;
    }
    requests::install()?;
    let verdicts = run_selected(&runner, &selected, options.jobs);
    if let Some(signal) = requests::latest() {
        println!("core-acceptance: ended by signal {signal}");
        drop(run_dir);
        requests::end_by(signal);
    }
    let ordered = if !records_locks {
        Ok(())
    } else if options.lock_order.is_none() {
        lock_order::check(&root, &locks)
    } else {
        lock_order::recorded(&locks)
    };
    report(&verdicts, &ratchet).and(ordered)
}

/// Say which schedules the run explores and which rows no seed drives.
fn print_schedules(selected: &[&Case], options: &Options) {
    if let Some(seed) = options.seed {
        println!(
            "core-acceptance schedules: seeds {seed:#x}..={:#x} on the deterministic driver; \
             threads cases let the clock run up to {} ms ahead of ready work",
            seed.wrapping_add(options.repeat as u64 - 1),
            schedule::HOST_LAG_MS,
        );
        for case in selected {
            if case.kind != CaseKind::Run {
                continue;
            }
            for plan in case.plans(options.seed, false) {
                if let Plan::Row(row) = plan {
                    println!("UNSEEDED {} {}", case.id, row.label());
                }
            }
        }
    } else if let Some(noise) = options.noise {
        println!(
            "core-acceptance schedules: worker threads, with random {} from seeds {noise:#x}..={:#x}",
            if options.suite == INTERRUPTS { "stops" } else { "pauses" },
            noise.wrapping_add(options.repeat as u64 - 1),
        );
    } else if options.repeat > 1 {
        println!("core-acceptance schedules: no seed applies; rows repeat as declared");
    }
}

/// Print one line per execution the selection would make, then the counts:
/// a run case executes each of its rows at each selected profile (O0 and O2
/// unless `--opt-level` narrows them), and a check case runs once.
fn list_rows(selected: &[&Case], options: &Options) {
    let mut executions = 0;
    for case in selected {
        if case.kind == CaseKind::Run {
            for plan in case.plans(options.seed, false) {
                let (row, _) = plan.run(1, options.noise);
                for &profile in &options.profiles {
                    println!(
                        "ROW {} profile={} {}",
                        case.id,
                        profile.label(),
                        row.label()
                    );
                    executions += plan.runs(options.repeat);
                }
            }
        } else {
            println!("ROW {} kind={}", case.id, case.kind.label());
            executions += 1;
        }
    }
    println!(
        "core-acceptance list: {} cases, {executions} executions",
        selected.len()
    );
}

/// Report the verdicts against the ledger: an unlisted failure is an error.
fn report(verdicts: &[(&str, bool)], ratchet: &BTreeMap<String, String>) -> Result<()> {
    let Ratchet {
        failed,
        known,
        now_passing,
    } = classify(verdicts, ratchet);

    println!(
        "core-acceptance results: {} passed, {} known-failing, {} failed",
        verdicts.len() - failed.len() - known.len(),
        known.len(),
        failed.len(),
    );
    for id in &known {
        println!("KNOWN {id}  # {}", ratchet[*id]);
    }

    if !now_passing.is_empty() {
        println!(
            "core-acceptance: these cases pass but are listed in {}:",
            crate::ratchet::LEDGER_PATH
        );
        for id in &now_passing {
            println!("  {id}");
        }
        println!("  Delete those rows in the change that recovered them.");
    }
    if !failed.is_empty() {
        println!("core-acceptance: unlisted failing cases:");
        for id in &failed {
            println!("  {id}");
        }
    }

    if failed.is_empty() {
        println!("core-acceptance: PASS");
        Ok(())
    } else {
        Err(format!(
            "core-acceptance: {} unlisted failure(s)",
            failed.len()
        ))
    }
}

/// Run the selected cases across `jobs` threads, reporting each as it
/// finishes, and return the verdicts.
///
/// Each case buffers its own report and prints it whole under a lock, so two
/// cases never interleave their lines and a long run says what it is doing
/// while it does it.
fn run_selected<'a>(
    runner: &Runner<'_>,
    selected: &[&'a Case],
    jobs: usize,
) -> Vec<(&'a str, bool)> {
    let next = AtomicUsize::new(0);
    let verdicts = std::sync::Mutex::new(Vec::with_capacity(selected.len()));
    let timings = std::env::var_os("HEW_ACCEPTANCE_TIMINGS").is_some();
    thread::scope(|scope| {
        for _ in 0..jobs.min(selected.len().max(1)) {
            scope.spawn(|| loop {
                let index = next.fetch_add(1, Ordering::Relaxed);
                let Some(case) = selected.get(index) else {
                    return;
                };
                let _slot = hew_testutil::slots::acquire();
                let mut log = String::new();
                let start = std::time::Instant::now();
                let passed = runner.run_case(case, &mut log);
                if timings {
                    let _ = writeln!(
                        log,
                        "TIME {} {} {:.3}s",
                        case.id,
                        case.kind.label(),
                        start.elapsed().as_secs_f64()
                    );
                }
                // A request that ended the run reached this case too.
                if requests::latest().is_some() {
                    return;
                }
                let mut reported = verdicts.lock().expect("verdict lock");
                print!("{log}");
                reported.push((case.id.as_str(), passed));
            });
        }
    });
    let mut reported = verdicts.into_inner().expect("verdict lock");
    reported.sort_unstable();
    reported
}

/// How a run's verdicts land against the expected-failure ledger.
#[derive(Debug, Default, PartialEq, Eq)]
struct Ratchet<'a> {
    /// Failed with no row: red.
    failed: Vec<&'a str>,
    /// Failed with a row: reported, not red.
    known: Vec<&'a str>,
    /// Passed with a row: reported for cleanup without failing this run.
    now_passing: Vec<&'a str>,
}

fn classify<'a>(verdicts: &[(&'a str, bool)], ratchet: &BTreeMap<String, String>) -> Ratchet<'a> {
    let mut out = Ratchet::default();
    for (id, passed) in verdicts {
        match (passed, ratchet.contains_key(*id)) {
            (true, false) => {}
            (true, true) => out.now_passing.push(id),
            (false, true) => out.known.push(id),
            (false, false) => out.failed.push(id),
        }
    }
    out
}

/// The platform names the ledger and the runner both spell, matching
/// `std::env::consts::OS` on every supported host.
const PLATFORMS: [&str; 4] = ["linux", "macos", "windows", "freebsd"];

/// The host this run is measuring, in ledger spelling.
fn current_platform() -> &'static str {
    let os = std::env::consts::OS;
    PLATFORMS
        .iter()
        .find(|&&name| name == os)
        .copied()
        .unwrap_or_else(|| panic!("unsupported core-acceptance host platform {os:?}"))
}

/// Reads `tests/expected-failures.tsv` through the shared ratchet parser
/// (`suite = "acceptance"`; `safety` runs the same manifest's cases under
/// the same rows) and refuses a row naming a case that no longer exists —
/// a renamed or deleted case must take its row with it, otherwise the
/// ledger accumulates rows that can never be retired.
fn load_expected_failures(
    root: &Path,
    manifest: &Manifest,
    platform: &str,
    selected: &[String],
) -> Result<BTreeMap<String, String>> {
    let ids: std::collections::BTreeSet<&str> =
        manifest.cases.iter().map(|case| case.id.as_str()).collect();
    let rows = crate::ratchet::rows_for(root, "acceptance", platform)?;
    let mut out = BTreeMap::new();
    for (id, row) in rows {
        if !selected.is_empty() && !selected.iter().any(|selected| selected == &id) {
            continue;
        }
        if !ids.contains(id.as_str()) {
            return Err(format!(
                "{}: {id} is not a core-acceptance case; delete the row with the case",
                crate::ratchet::LEDGER_PATH
            ));
        }
        out.insert(id, row.reason);
    }
    Ok(out)
}

#[expect(clippy::too_many_lines, reason = "one arm for each option")]
fn parse_options(args: &[String]) -> Result<Options> {
    let root = workspace_root()?;
    let mut suite = "acceptance".to_string();
    let mut cases = Vec::new();
    let mut hew_bin = root.join("target/debug/hew");
    let mut timeout_seconds = None;
    let mut compile_timeout_seconds = hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs();
    let mut kinds = Vec::new();
    let mut jobs = None;
    let mut partition = None;
    let mut list = false;
    let mut matching = Vec::new();
    let mut repeat = 1;
    let mut seed = None;
    let mut profiles = Vec::new();
    let mut alone = false;
    let mut object_cache = None;
    let mut lock_order = None;
    let mut index = 0;

    while index < args.len() {
        let value = &args[index];
        match value.as_str() {
            "--suite" => {
                suite = required_value(args, &mut index, "--suite")?.to_string();
            }
            "--case" => {
                cases.push(required_value(args, &mut index, "--case")?.to_string());
            }
            "--hew-bin" => {
                hew_bin = PathBuf::from(required_value(args, &mut index, "--hew-bin")?);
            }
            "--lock-order" => {
                let directory = required_value(args, &mut index, "--lock-order")?;
                // Each program runs in a directory of its own.
                lock_order = Some(
                    std::path::absolute(directory)
                        .map_err(|error| format!("--lock-order {directory}: {error}"))?,
                );
            }
            "--kind" => {
                for name in required_value(args, &mut index, "--kind")?.split(',') {
                    let kind = CaseKind::parse(name.trim())?;
                    if !kinds.contains(&kind) {
                        kinds.push(kind);
                    }
                }
            }
            "--alone" => alone = true,
            "--object-cache" => {
                let directory = required_value(args, &mut index, "--object-cache")?;
                object_cache =
                    Some(std::path::absolute(directory).map_err(|error| error.to_string())?);
            }
            "--jobs" => jobs = Some(positive_value(args, &mut index, "--jobs")?),
            "--timeout-seconds" => {
                timeout_seconds = Some(positive_value(args, &mut index, "--timeout-seconds")?);
            }
            "--compile-timeout-seconds" => {
                compile_timeout_seconds =
                    positive_value(args, &mut index, "--compile-timeout-seconds")?;
            }
            "--partition" => {
                let value = required_value(args, &mut index, "--partition")?;
                partition = Some(parse_partition(value)?);
            }
            "--list" => list = true,
            "--match" => {
                matching.push(required_value(args, &mut index, "--match")?.to_string());
            }
            "--repeat" => repeat = positive_value(args, &mut index, "--repeat")?,
            "--seed" => {
                let value = required_value(args, &mut index, "--seed")?;
                seed = Some(schedule::parse_seed(value).ok_or_else(|| {
                    format!("--seed must be a decimal or 0x hexadecimal integer, got {value:?}")
                })?);
            }
            "--opt-level" => {
                profiles.push(Profile::parse(required_value(
                    args,
                    &mut index,
                    "--opt-level",
                )?)?);
            }
            "--help" | "-h" => return Err("--help must be used on its own".to_string()),
            _ => {
                return Err(format!(
                    "unknown core-acceptance option: {value}\n\n{}",
                    usage()
                ));
            }
        }
        index += 1;
    }

    if !matches!(
        suite.as_str(),
        "acceptance" | "safety" | RACES | INTERRUPTS | STARVED
    ) {
        return Err(format!(
            "unknown core-acceptance suite {suite:?}; expected acceptance, safety, races, interrupts or starved"
        ));
    }
    let jobs = jobs.unwrap_or_else(default_jobs);
    // Repeating the safety suite looks for unsynchronized memory accesses
    // between worker threads, which a single-thread schedule cannot reach.
    if repeat > 1 && suite == "acceptance" {
        seed = seed.or(Some(1));
    }
    // These suites stay on worker threads, where a seed picks the pauses or the
    // moment of the signal.
    let noise = on_worker_threads(&suite).then(|| seed.take().unwrap_or(1));
    if suite != RACES && lock_order.is_some() {
        return Err("--lock-order applies to the races suite".into());
    }
    Ok(Options {
        suite,
        cases,
        kinds,
        hew_bin,
        timeout_seconds,
        compile_timeout_seconds,
        jobs,
        partition,
        list,
        matching,
        repeat,
        seed,
        noise,
        profiles: Profile::selected(&profiles),
        alone,
        object_cache,
        lock_order,
    })
}

/// The value after `flag`, which must be a positive integer.
fn positive_value<T: std::str::FromStr + Default + PartialEq>(
    args: &[String],
    index: &mut usize,
    flag: &str,
) -> Result<T> {
    let value = required_value(args, index, flag)?;
    value
        .parse()
        .ok()
        .filter(|count| *count != T::default())
        .ok_or_else(|| format!("{flag} must be a positive integer, got {value:?}"))
}

/// Parse `k/n`: a 0-based shard index and a positive total shard count.
fn parse_partition(value: &str) -> Result<(usize, usize)> {
    let (shard, total) = value
        .split_once('/')
        .ok_or_else(|| format!("--partition must be 'k/n', got {value:?}"))?;
    let shard: usize = shard
        .parse()
        .map_err(|_| format!("--partition shard must be a non-negative integer, got {shard:?}"))?;
    let total: usize = total
        .parse()
        .map_err(|_| format!("--partition total must be a positive integer, got {total:?}"))?;
    if total == 0 {
        return Err("--partition total must be positive".to_string());
    }
    if shard >= total {
        return Err(format!(
            "--partition shard {shard} must be less than total {total}"
        ));
    }
    Ok((shard, total))
}

/// A stable 1-of-`total` slice of `selected`, ordered by id so a shard's
/// contents do not depend on manifest iteration order.
fn partition_cases(selected: Vec<&Case>, partition: (usize, usize)) -> Vec<&Case> {
    let (shard, total) = partition;
    let mut sorted = selected;
    sorted.sort_unstable_by(|left, right| left.id.cmp(&right.id));
    sorted
        .into_iter()
        .enumerate()
        .filter(|(index, _)| index % total == shard)
        .map(|(_, case)| case)
        .collect()
}

/// The suite that runs the programs of `acceptance` on worker threads under
/// `ThreadSanitizer`. It has no manifest entries of its own: any program can
/// reach a race in the runtime.
const RACES: &str = "races";

/// The suite that stops the same programs with a signal at a random moment.
const INTERRUPTS: &str = "interrupts";

/// The suite that gives the same programs almost no processor time. Between any
/// two steps every timer may then have run out, and the program must still do
/// what its case says.
const STARVED: &str = "starved";

/// How long a program of [`STARVED`] is held back before it may run freely.
#[cfg(unix)]
const STARVED_FOR: Duration = Duration::from_secs(10);

fn on_worker_threads(suite: &str) -> bool {
    matches!(suite, RACES | INTERRUPTS | STARVED)
}

/// Every `run` case with a row on worker threads, without those whose manifest
/// says why they can't run in this suite.
fn select_threaded<'a>(manifest: &'a Manifest, options: &Options) -> Result<Vec<&'a Case>> {
    let mut selected = select_cases(manifest, "acceptance", &options.cases, &[CaseKind::Run])?;
    selected.retain(|case| case.rows().iter().any(|row| !row.driver));
    selected.retain(|case| {
        let excluded = match options.suite.as_str() {
            RACES => &case.not_races,
            STARVED => &case.not_starved,
            _ => &None,
        };
        if let Some(reason) = excluded {
            println!("EXCLUDED {} suite={}: {reason}", case.id, options.suite);
        }
        excluded.is_none()
    });
    Ok(selected)
}

/// Where in the run's directory each program of [`RACES`] writes its locks,
/// unless `--lock-order` names a place.
const LOCK_ORDER: &str = "lock-order";

/// One case at a time per core, capped. Every case shells out to the compiler
/// and then to the compiled program, so the runner is almost entirely waiting
/// on child processes and the migrated suite is unusable serially — but each
/// compile is an LLVM pass and a link against a multi-hundred-MB archive, and
/// past a point more of those at once only produces timeouts on a shared box.
const MAX_DEFAULT_JOBS: usize = 16;

/// Failed runs of one row a `--repeat` run details before it only counts.
const MAX_DETAILED_REPEAT_FAILURES: usize = 3;

/// Runs of one row a `--repeat` run ends at the deadline before it gives up.
const MAX_REPEAT_TIMEOUTS: usize = 3;

fn default_jobs() -> usize {
    thread::available_parallelism()
        .map_or(1, std::num::NonZero::get)
        .min(MAX_DEFAULT_JOBS)
}

fn required_value<'a>(args: &'a [String], index: &mut usize, flag: &str) -> Result<&'a str> {
    *index += 1;
    args.get(*index)
        .map(String::as_str)
        .ok_or_else(|| format!("{flag} requires a value"))
}

fn usage() -> String {
    [
        "usage: cargo run -p xtask -- core-acceptance [options]",
        "",
        "options:",
        "  --suite acceptance|safety|races|interrupts|starved  select a manifest suite (default: acceptance)",
        "  --case ID                             run one named manifest case",
        "  --hew-bin PATH                        use a prebuilt compiler binary",
        "  --kind run,check,reject               run only cases of these kinds",
        "  --jobs N                              cases to run concurrently (default: min(cores, 16))",
        "  --timeout-seconds N                   override each runtime or check timeout",
        &format!("  --compile-timeout-seconds N           compiler process deadline (default: {})", hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs()),
        "  --partition K/N                       run only shard K of N (0-based, stable by id)",
        "  --list                                print the selected executions and their count, run nothing",
        "  --match TEXT                          keep only cases whose id contains TEXT (repeatable)",
        "  --repeat N                            run each case under N seeded schedules, compiling once; safety, races and starved repeat their worker-thread rows, and interrupts stops each program N times",
        "  --seed S                              run each case under the schedule of seed S, or of N seeds from S with --repeat N; in the races and starved suites, S picks the pauses, and in interrupts the moments",
        "  --opt-level 0|2                       compile run cases only at this level (repeatable; default: 0 and 2)",
        "  --alone                               compile every case in its own process with its own runtime (default: one in 32)",
        "  --object-cache DIR                    reuse objects of modules compiled before, except for cases that compile alone",
        "  --lock-order DIR                      races: leave each program's lock order in DIR for `xtask lock-order`",
    ]
    .join("\n")
}

fn load_manifest(root: &Path, selected: &[String]) -> Result<Manifest> {
    let cases_dir = root.join("tests/core-acceptance/cases");
    let mut paths: Vec<PathBuf> = fs::read_dir(&cases_dir)
        .map_err(|err| format!("read core acceptance cases {}: {err}", cases_dir.display()))?
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<std::result::Result<_, _>>()
        .map_err(|err| format!("read core acceptance case entry: {err}"))?;
    paths.retain(|path| path.extension().is_some_and(|ext| ext == "toml"));
    if !selected.is_empty() {
        for id in selected {
            if !paths
                .iter()
                .any(|path| path.file_stem().is_some_and(|stem| stem == id.as_str()))
            {
                return Err(format!("unknown core acceptance case: {id:?}"));
            }
        }
        paths.retain(|path| {
            path.file_stem()
                .is_some_and(|stem| selected.iter().any(|id| stem == id.as_str()))
        });
    }
    paths.sort();

    let mut cases = Vec::with_capacity(paths.len());
    for path in paths {
        let contents = fs::read_to_string(&path)
            .map_err(|err| format!("read core acceptance case {}: {err}", path.display()))?;
        let mut parsed: Manifest = toml::from_str(&contents)
            .map_err(|err| format!("parse core acceptance case {}: {err}", path.display()))?;
        if parsed.cases.len() != 1 {
            return Err(format!(
                "core acceptance case file must contain exactly one [[case]]: {}",
                path.display()
            ));
        }
        let case = parsed.cases.remove(0);
        let file_stem = path
            .file_stem()
            .map(|stem| stem.to_string_lossy().into_owned());
        if file_stem.as_deref() != Some(case.id.as_str()) {
            return Err(format!(
                "core acceptance case id {:?} does not match its file name {}",
                case.id,
                path.display()
            ));
        }
        cases.push(case);
    }
    Ok(Manifest { cases })
}

fn validate_manifest(manifest: &Manifest, root: &Path) -> Result<()> {
    if manifest.cases.is_empty() {
        return Err("core acceptance manifest has no cases".to_string());
    }
    let mut ids = std::collections::BTreeSet::new();
    for case in &manifest.cases {
        if case.id.is_empty() {
            return Err("core acceptance case id must not be empty".to_string());
        }
        if case.intent.is_empty() {
            return Err(format!("{} must state its semantic intent", case.id));
        }
        if !ids.insert(&case.id) {
            return Err(format!("duplicate core acceptance case id: {}", case.id));
        }
        if case.timeout_seconds == 0 {
            return Err(format!("{} has a zero timeout", case.id));
        }
        let mut platforms = std::collections::BTreeSet::new();
        for platform in &case.platforms {
            if !PLATFORMS.contains(&platform.as_str()) || !platforms.insert(platform) {
                return Err(format!("{} has invalid platform membership", case.id));
            }
        }
        if case.suites.is_empty()
            || case
                .suites
                .iter()
                .any(|suite| !matches!(suite.as_str(), "acceptance" | "safety"))
        {
            return Err(format!("{} has invalid suite membership", case.id));
        }
        validate_case(case, root)?;
    }
    Ok(())
}

/// The checks that belong to one case: what its kind requires of its
/// expectation, and that its source exists.
fn validate_case(case: &Case, root: &Path) -> Result<()> {
    match case.kind {
        CaseKind::Run => {
            // A run case may also pin the exact diagnostics (warnings, notes)
            // its build reports; the runner checks them before it builds.
            if case.expected.stdout.is_none() || case.expected.exit.is_none() {
                return Err(format!(
                    "{} has kind run and must declare both expected stdout and exit",
                    case.id
                ));
            }
        }
        CaseKind::Check | CaseKind::Reject => {
            // A `check` case may list no diagnostics: it is then the exact
            // negative control, a check that must stay silent. `reject`
            // proves a refusal, so it must name at least one diagnostic.
            if case.expected.diagnostics.is_empty() && case.kind == CaseKind::Reject {
                return Err(format!(
                    "{} has kind reject but declares no expected diagnostics",
                    case.id
                ));
            }
            if case.suites.iter().any(|suite| suite == "safety") {
                return Err(format!(
                    "{} has kind {} but belongs to the safety suite; safety stays a suite, not a kind",
                    case.id,
                    case.kind.label()
                ));
            }
            if case.expected.stdout.is_some() || case.expected.exit.is_some() {
                return Err(format!(
                    "{} has kind {} but declares run-only expected stdout/exit",
                    case.id,
                    case.kind.label()
                ));
            }
        }
    }
    if !case.env.is_empty() && case.kind != CaseKind::Run {
        return Err(format!(
            "{} has kind {} but declares run-only environment",
            case.id,
            case.kind.label()
        ));
    }
    if !case.argv.is_empty() && case.kind != CaseKind::Run {
        return Err(format!(
            "{} has kind {} but declares run-only arguments",
            case.id,
            case.kind.label()
        ));
    }
    validate_engines(case)?;
    let source = case_source(root, case);
    if !source.is_file() {
        return Err(format!(
            "{} source does not exist: {}",
            case.id,
            source.display()
        ));
    }
    Ok(())
}

/// What a case's `engines`, `workers` and `deterministic` require of each
/// other and of its environment and expectation.
fn validate_engines(case: &Case) -> Result<()> {
    let id = &case.id;
    let reports_expected = case.expected.reports.is_some();
    if case.vm_live
        && (!case.engines.contains(&Engine::Vm) || case.engines.contains(&Engine::Driver))
    {
        return Err(format!("{id} requires vm without driver for vm_live"));
    }
    if case.vm_step_budget.is_some() && !case.engines.contains(&Engine::Vm) {
        return Err(format!(
            "{id} declares vm_step_budget without the vm engine"
        ));
    }
    if case.engines.is_empty() {
        if !case.workers.is_empty() || case.deterministic.is_some() || reports_expected {
            return Err(format!(
                "{id} declares workers, deterministic or reports without engines"
            ));
        }
        return Ok(());
    }
    if case.kind != CaseKind::Run {
        return Err(format!(
            "{id} has kind {} but declares engines",
            case.kind.label()
        ));
    }
    for (index, engine) in case.engines.iter().enumerate() {
        if case.engines[..index].contains(engine) {
            return Err(format!("{id} names an engine twice"));
        }
    }
    if case.engines.contains(&Engine::Wasi) && case.engines.contains(&Engine::Module) {
        return Err(format!("{id} names module, which wasi already includes"));
    }
    if !case.engines.contains(&Engine::Threads) && !case.engines.contains(&Engine::Driver) {
        return Err(format!("{id} must run on the threads or the driver engine"));
    }
    for name in [WORKERS_VARIABLE, DETERMINISTIC_VARIABLE] {
        if case.env.contains_key(name) {
            return Err(format!(
                "{id} declares engines, so the runner owns {name}; use workers or deterministic"
            ));
        }
    }
    if !case.workers.is_empty() && !case.engines.contains(&Engine::Threads) {
        return Err(format!("{id} declares workers without the threads engine"));
    }
    if case.workers.contains(&0)
        || case
            .workers
            .iter()
            .enumerate()
            .any(|(index, count)| case.workers[..index].contains(count))
    {
        return Err(format!("{id} declares an invalid worker count list"));
    }
    if case.deterministic.is_some() && !case.engines.contains(&Engine::Driver) {
        return Err(format!(
            "{id} declares deterministic without the driver engine"
        ));
    }
    Ok(())
}

/// Resolve a case's `source` against `tests/core-acceptance/`; a case may
/// point at a fixture elsewhere instead of carrying a second copy.
fn case_source(root: &Path, case: &Case) -> PathBuf {
    root.join("tests/core-acceptance").join(&case.source)
}

/// The source to hand to `hew`: a case inside a package runs from a fresh
/// copy of it in `destination`, any other case where it is.
fn staged_case_source(root: &Path, case: &Case, destination: &Path) -> Result<PathBuf> {
    match fs::remove_dir_all(destination) {
        Ok(()) => {}
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
        Err(error) => return Err(format!("clear package directory: {error}")),
    }
    let source = case_source(root, case);
    Ok(package_copy::stage(root, &source, destination)?.map_or(source, |staged| staged.source))
}

/// Fold every case's `expected.stdout_file` into `expected.stdout` before
/// validation, so the rest of the runner only ever sees one exact stdout
/// string. Exclusivity (`stdout` xor `stdout_file`) is enforced here rather
/// than in `validate_case`, because `validate_case` runs after this pass and
/// would otherwise only ever see the resolved `stdout`.
fn resolve_stdout_files(manifest: &mut Manifest, root: &Path) -> Result<()> {
    for case in &mut manifest.cases {
        let Some(path) = case.expected.stdout_file.take() else {
            continue;
        };
        if case.expected.stdout.is_some() {
            return Err(format!(
                "{} declares both expected stdout and stdout_file",
                case.id
            ));
        }
        let resolved = root.join("tests/core-acceptance").join(&path);
        let contents = fs::read_to_string(&resolved)
            .map_err(|err| format!("{} stdout_file {}: {err}", case.id, resolved.display()))?;
        case.expected.stdout = Some(contents);
    }
    Ok(())
}

fn select_cases<'a>(
    manifest: &'a Manifest,
    suite: &str,
    selected_ids: &[String],
    kinds: &[CaseKind],
) -> Result<Vec<&'a Case>> {
    if !selected_ids.is_empty() {
        let mut selected = Vec::with_capacity(selected_ids.len());
        for selected_id in selected_ids {
            let case = manifest
                .cases
                .iter()
                .find(|case| case.id == *selected_id)
                .ok_or_else(|| format!("unknown core acceptance case: {selected_id}"))?;
            if !case.suites.iter().any(|member| member == suite) {
                return Err(format!(
                    "core acceptance case {selected_id:?} does not belong to suite {suite:?}"
                ));
            }
            selected.push(case);
        }
        return Ok(selected);
    }
    let selected = manifest
        .cases
        .iter()
        .filter(|case| case.suites.iter().any(|member| member == suite))
        .filter(|case| kinds.is_empty() || kinds.contains(&case.kind))
        .collect::<Vec<_>>();
    if selected.is_empty() {
        return Err(format!(
            "core acceptance suite {suite:?} has no cases{}",
            if kinds.is_empty() {
                String::new()
            } else {
                format!(
                    " of kind {:?}",
                    kinds.iter().map(|kind| kind.label()).collect::<Vec<_>>()
                )
            }
        ));
    }
    Ok(selected)
}

fn compiler_fingerprint(hew_bin: &Path) -> Result<String> {
    if !hew_bin.is_file() {
        return Err(format!(
            "environment failure: compiler binary not found: {}",
            hew_bin.display()
        ));
    }
    match run_command(
        Command::new(hew_bin).arg("--version"),
        Duration::from_secs(10),
    )? {
        CommandResult::Completed { status, stdout, .. } if status.success() => {
            Ok(stdout.trim().to_string())
        }
        CommandResult::Completed {
            ended,
            stdout,
            stderr,
            ..
        } => Err(format!(
            "environment failure: compiler fingerprint {ended}: {}{}",
            summarise(&stdout),
            summarise(&stderr)
        )),
        CommandResult::TimedOut { stdout, stderr } => Err(format!(
            "environment failure: compiler fingerprint timed out: {}{}",
            summarise(&stdout),
            summarise(&stderr)
        )),
    }
}

struct Runner<'a> {
    options: &'a Options,
    root: &'a Path,
    run_dir: &'a Path,
    instrumentation: Instrumentation,
    /// Where cases compile, unless each has a process of its own.
    batch: Option<CompilerBatch>,
}

impl Runner<'_> {
    /// Where each program of [`RACES`] writes its locks.
    fn locks(&self) -> PathBuf {
        self.options
            .lock_order
            .clone()
            .unwrap_or_else(|| self.run_dir.join(LOCK_ORDER))
    }

    fn run_case(&self, case: &Case, log: &mut String) -> bool {
        let passed = match case.kind {
            CaseKind::Run => {
                if !case.expected.diagnostics.is_empty() && !self.run_check(case, log) {
                    return false;
                }
                let mut passed = true;
                let together = self.compile_together(case);
                for &profile in &self.options.profiles {
                    if !self.run_profile(case, profile, together.as_deref(), log) {
                        passed = false;
                    }
                }
                passed
            }
            CaseKind::Check | CaseKind::Reject => self.run_check(case, log),
        };
        if case.kind != CaseKind::Run {
            return passed;
        }
        let case_dir = self.run_dir.join(&case.id);
        match fs::remove_dir_all(&case_dir) {
            Ok(()) => passed,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => passed,
            Err(error) => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile=cleanup class=environment-failure detail=remove case artefacts: {error}",
                    case.id
                );
                false
            }
        }
    }

    /// Run one `hew check --format json` against the case's source: no
    /// build, no execution.
    ///
    /// The check's diagnostics are compared against the case:
    /// `check` demands the exact set, `reject` demands the named ones are
    /// present and says nothing about the rest.
    fn run_check(&self, case: &Case, log: &mut String) -> bool {
        let staging = self.run_dir.join(&case.id).join("check-package");
        let source = match staged_case_source(self.root, case, &staging) {
            Ok(source) => source,
            Err(err) => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=environment-failure detail={err}",
                    case.id,
                    case.kind.label()
                );
                return false;
            }
        };
        let mut command = Command::new(&self.options.hew_bin);
        command
            .arg("check")
            .arg(&source)
            .arg("--format")
            .arg("json")
            .current_dir(self.root);
        let result = match self.run_compiler(case, &mut command, self.timeout(case)) {
            Ok(result) => result,
            Err(err) => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=environment-failure detail={err}",
                    case.id,
                    case.kind.label()
                );
                return false;
            }
        };
        match result {
            CommandResult::TimedOut { stdout, stderr } => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=timeout timeout_seconds={}{}{}",
                    case.id,
                    case.kind.label(),
                    self.timeout(case).as_secs(),
                    summarise(&stdout),
                    summarise(&stderr)
                );
                false
            }
            CommandResult::Completed {
                status,
                ended,
                stdout,
                stderr,
            } => {
                let Some(actual_exit) = status.code() else {
                    let _ = writeln!(
                        log,
                        "FAIL {} profile={} class=compiler-crash ended=\"{ended}\"{}{}",
                        case.id,
                        case.kind.label(),
                        summarise(&stdout),
                        summarise(&stderr)
                    );
                    return false;
                };
                Self::check_reported(case, actual_exit, &stdout, &stderr, log)
            }
        }
    }

    /// Compare one finished `hew check` against the case.
    fn check_reported(
        case: &Case,
        actual_exit: i32,
        stdout: &str,
        stderr: &str,
        log: &mut String,
    ) -> bool {
        // A clean check exits 0 and a refused one does not: that is
        // the contract the kind verifies, not a per-case expectation.
        // `check` pins the exact diagnostic set, warnings and notes included,
        // and the exit follows from it: 3 when a compiler limitation is
        // among the errors, 1 when only the program's are, 0 when the
        // program is accepted with only advisory diagnostics or none.
        // `reject` only proves the compile was refused.
        let actual: Vec<ActualDiagnostic> = match serde_json::from_str(stdout) {
            Ok(diagnostics) => diagnostics,
            Err(err) => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=environment-failure detail=parse diagnostics json: {err}{}",
                    case.id,
                    case.kind.label(),
                    summarise(stdout)
                );
                return false;
            }
        };
        let errors = actual.iter().filter(|got| got.severity == "error");
        let error_exit = errors
            .map(|got| if got.channel == "limitation" { 3 } else { 1 })
            .max();
        let wrong_exit = match (case.kind, error_exit) {
            (CaseKind::Reject, _) => actual_exit == 0,
            (CaseKind::Check, Some(exit)) => actual_exit != exit,
            (CaseKind::Check, None) | (CaseKind::Run, _) => actual_exit != 0,
        };
        if wrong_exit {
            let expected_exit = match (case.kind, error_exit) {
                (CaseKind::Reject, _) => "non-zero".to_string(),
                (CaseKind::Check, Some(exit)) => exit.to_string(),
                _ => "0".to_string(),
            };
            let _ = writeln!(
                log,
                "FAIL {} profile={} class=wrong-exit expected={expected_exit} actual={actual_exit}{}{}",
                case.id,
                case.kind.label(),
                summarise(stdout),
                summarise(stderr)
            );
            return false;
        }
        let exact = matches!(case.kind, CaseKind::Check | CaseKind::Run);
        if let Err(detail) = diagnostics_match(&case.expected.diagnostics, &actual, exact) {
            let _ = writeln!(
                log,
                "FAIL {} profile={} class=wrong-diagnostics detail={detail}{}",
                case.id,
                case.kind.label(),
                summarise(stderr)
            );
            return false;
        }
        let _ = writeln!(
            log,
            "PASS {} profile={} exit={actual_exit}",
            case.id,
            case.kind.label()
        );
        true
    }

    /// Compile `case` at `profile`, unless `together` names the source both
    /// profiles were compiled from, and run its rows.
    fn run_profile(
        &self,
        case: &Case,
        profile: Profile,
        together: Option<&Path>,
        log: &mut String,
    ) -> bool {
        let case_dir = self.run_dir.join(&case.id);
        let emit_dir = case_dir.join(profile.label());
        let (compiled, needs_host) = if let Some(source) = together {
            (self.compiled(case, profile, source, &emit_dir, log), false)
        } else {
            let staging = case_dir.join(format!("{}-package", profile.label()));
            let source = match staged_case_source(self.root, case, &staging) {
                Ok(source) => source,
                Err(err) => {
                    let _ = writeln!(
                        log,
                        "FAIL {} profile={} class=environment-failure detail={err}",
                        case.id,
                        profile.label()
                    );
                    return false;
                }
            };
            match self.compile(case, profile, &source, &emit_dir, self.stands_in(case), log) {
                Compiled::NeedsHost => (
                    self.compile(case, profile, &source, &emit_dir, false, log),
                    true,
                ),
                compiled => (compiled, false),
            }
        };
        let Compiled::Binary(binary) = compiled else {
            return false;
        };
        let mut plans = case.plans(self.options.seed, needs_host);
        if on_worker_threads(&self.options.suite) {
            // The driver runs a program on one thread, which cannot race, and
            // ends it between two turns.
            plans.retain(|plan| !matches!(plan, Plan::Row(row) if row.driver));
        }
        if needs_host {
            for plan in &plans {
                if let Plan::Row(row @ Row { driver: false, .. }) = plan {
                    let _ = writeln!(
                        log,
                        "UNSEEDED {} {} may reach host operations",
                        case.id,
                        row.label()
                    );
                }
            }
        }
        let mut passed = true;
        for plan in plans.iter().enumerate() {
            #[cfg(unix)]
            if let (INTERRUPTS, (index, Plan::Row(row))) = (self.options.suite.as_str(), plan) {
                passed &= self.interrupt(case, profile, &binary, (index, row), log);
                continue;
            }
            passed &= self.execute_repeated(case, profile, &binary, plan, log);
        }
        passed
    }

    /// Execute one plan `--repeat` times and pass only if every run passes.
    fn execute_repeated(
        &self,
        case: &Case,
        profile: Profile,
        binary: &Path,
        (index, plan): (usize, &Plan),
        log: &mut String,
    ) -> bool {
        let repeat = plan.runs(self.options.repeat);
        let mut done = 0;
        let mut failed = 0;
        let mut timed_out = 0;
        let mut detailed = 0;
        for run in 1..=repeat {
            // Each run that never ends costs the whole deadline, and the first
            // few already say so.
            if timed_out == MAX_REPEAT_TIMEOUTS {
                break;
            }
            done = run;
            let (row, seed) = plan.run(run, self.options.noise);
            let label = if repeat == 1 {
                row.label()
            } else {
                format!("{} run={run}/{repeat}", row.label())
            };
            let mut detail = String::new();
            match self.execute(case, profile, binary, (index, &row), &label, &mut detail) {
                Outcome::Passed if repeat > 1 => continue,
                Outcome::Passed => {}
                Outcome::Failed => failed += 1,
                Outcome::TimedOut => timed_out += 1,
            }
            // A failure that recurs on every run would otherwise
            // bury the report: detail the first few, count the rest.
            if detailed < MAX_DETAILED_REPEAT_FAILURES {
                detailed += 1;
                log.push_str(&detail);
                let seed = seed.filter(|_| failed + timed_out > 0);
                if let Some(seed) = seed.filter(|_| self.options.suite == RACES) {
                    // Its compiler, std and time limit come from the Makefile.
                    let _ = writeln!(
                        log,
                        "REPLAY make core-races CORE_RACES_SEED={seed:#x} CORE_ACCEPTANCE_ARGS='--case {}'",
                        case.id,
                    );
                } else if let Some(seed) = seed {
                    let _ = writeln!(
                        log,
                        "REPLAY cargo xtask core-acceptance --suite {} --hew-bin {} --case {} --opt-level {} --seed {seed:#x}",
                        self.options.suite,
                        self.options.hew_bin.display(),
                        case.id,
                        profile.cli_level(),
                    );
                }
            }
        }
        if repeat > 1 && failed + timed_out > 0 {
            let engine = match plan {
                Plan::Row(row) => row.label(),
                Plan::Seeds { first, clock } => {
                    format!(
                        "engine=driver seeds from {first:#x}, clock {}",
                        clock.label()
                    )
                }
            };
            let _ = writeln!(
                log,
                "STRESS {} profile={} {engine} failed={failed}/{done} timed-out={timed_out}/{done} runs={done}/{repeat}",
                case.id,
                profile.label(),
            );
        }
        failed + timed_out == 0
    }

    /// `ThreadSanitizer` slows every program, so there a limit for the run can
    /// only raise a case's own.
    fn timeout(&self, case: &Case) -> Duration {
        let own = case.timeout_seconds;
        Duration::from_secs(match self.options.timeout_seconds {
            Some(limit) if self.options.suite == RACES => limit.max(own),
            limit => limit.unwrap_or(own),
        })
    }

    /// Whether `case` compiles in the process that cases share.
    fn shares(&self, case: &Case) -> bool {
        self.batch.is_some() && !compiles_alone(case)
    }

    /// Run a compiler command, in the process that cases share unless this one
    /// compiles alone.
    fn run_compiler(
        &self,
        case: &Case,
        command: &mut Command,
        timeout: Duration,
    ) -> Result<CommandResult> {
        let Some(batch) = self.batch.as_ref().filter(|_| self.shares(case)) else {
            return run_command(command, timeout);
        };
        let started = SystemTime::now();
        Ok(match batch.run(command, timeout)? {
            Ended::Completed(output) => CommandResult::Completed {
                status: output.status,
                ended: hew_testutil::exit::describe(output.status, command.get_program(), started),
                stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
                stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
            },
            Ended::TimedOut { stdout, stderr } => CommandResult::TimedOut { stdout, stderr },
        })
    }

    /// Windows has no shared runtime.
    fn link(&self, case: &Case) -> &'static str {
        if self.shares(case) && !cfg!(windows) {
            "dynamic"
        } else {
            "static"
        }
    }

    /// Compile both profiles of `case` in one command, which checks the
    /// program once, and answer the source it compiled. `None` leaves each
    /// profile to compile by itself, also after a failure, so that the report
    /// names the profile at fault.
    fn compile_together(&self, case: &Case) -> Option<PathBuf> {
        if !self.shares(case) || self.options.profiles != Profile::ALL || self.stands_in(case) {
            return None;
        }
        let case_dir = self.run_dir.join(&case.id);
        let source = staged_case_source(self.root, case, &case_dir.join("package")).ok()?;
        let mut command = self.compile_command(case, "0,2", &source, &case_dir, false);
        let timeout = Duration::from_secs(self.options.compile_timeout_seconds);
        match self.run_compiler(case, &mut command, timeout) {
            Ok(CommandResult::Completed { status, .. }) if status.success() => Some(source),
            _ => None,
        }
    }

    /// Whether `case` runs on the deterministic driver only as a stand-in for
    /// worker threads, where its own rows never ran it.
    fn stands_in(&self, case: &Case) -> bool {
        case.plans(self.options.seed, false) != case.plans(self.options.seed, true)
    }

    fn compile_command(
        &self,
        case: &Case,
        levels: &str,
        source: &Path,
        emit_dir: &Path,
        deterministic: bool,
    ) -> Command {
        let mut command = Command::new(&self.options.hew_bin);
        command
            .args(["tool", "compile"])
            .arg("--emit-dir")
            .arg(emit_dir)
            .arg("--opt-level")
            .arg(levels)
            .arg(source)
            .current_dir(self.root);
        if deterministic {
            command.arg("--deterministic");
        }
        command
            .env_remove("HEW_SANITIZE_ADDRESS")
            .env_remove("HEW_SANITIZE_THREAD");
        if let Some(variable) = self.instrumentation.compiler_variable() {
            command.arg("--emit-llvm").env(variable, "1");
        } else {
            command.args(["--link", self.link(case)]);
            if let Some(directory) = self
                .options
                .object_cache
                .as_ref()
                .filter(|_| self.shares(case))
            {
                command.arg("--object-cache").arg(directory);
            }
        }
        self.instrumentation.configure(self.root, &mut command);
        command
    }

    fn compile(
        &self,
        case: &Case,
        profile: Profile,
        source: &Path,
        emit_dir: &Path,
        deterministic: bool,
        log: &mut String,
    ) -> Compiled {
        if let Err(err) = fs::create_dir_all(emit_dir) {
            let _ = writeln!(
                log,
                "FAIL {} profile={} class=environment-failure detail=create emit directory: {err}",
                case.id,
                profile.label()
            );
            return Compiled::Failed;
        }
        let mut command =
            self.compile_command(case, profile.cli_level(), source, emit_dir, deterministic);
        // Compilation includes LLVM optimization and linking under concurrent
        // runner load; a fixture's execution deadline does not bound that work.
        let timeout = Duration::from_secs(self.options.compile_timeout_seconds);
        let result = match self.run_compiler(case, &mut command, timeout) {
            Ok(result) => result,
            Err(err) => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=environment-failure detail={err}",
                    case.id,
                    profile.label()
                );
                return Compiled::Failed;
            }
        };
        match result {
            CommandResult::TimedOut { stdout, stderr } => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=timeout phase=compile timeout_seconds={}{}{}",
                    case.id,
                    profile.label(),
                    timeout.as_secs(),
                    summarise(&stdout),
                    summarise(&stderr)
                );
                Compiled::Failed
            }
            CommandResult::Completed {
                status,
                ended,
                stdout,
                stderr,
            } if !status.success() => {
                if deterministic && schedule::refused(&stderr) {
                    return Compiled::NeedsHost;
                }
                let class = if status.code().is_some() {
                    "source-diagnostic"
                } else {
                    "compiler-crash"
                };
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class={} ended=\"{ended}\"{}{}",
                    case.id,
                    profile.label(),
                    class,
                    summarise(&stdout),
                    summarise(&stderr)
                );
                Compiled::Failed
            }
            CommandResult::Completed { .. } => self.compiled(case, profile, source, emit_dir, log),
        }
    }

    /// The program a successful compile left in `emit_dir`.
    fn compiled(
        &self,
        case: &Case,
        profile: Profile,
        source: &Path,
        emit_dir: &Path,
        log: &mut String,
    ) -> Compiled {
        let binary = executable_path(emit_dir, source);
        let detail = match self.instrumentation.verify_ir(&binary.with_extension("ll")) {
            Ok(()) if binary.is_file() => return Compiled::Binary(binary),
            Ok(()) => format!("compiler returned success without {}", binary.display()),
            Err(error) => error,
        };
        let _ = writeln!(
            log,
            "FAIL {} profile={} class=environment-failure detail={detail}",
            case.id,
            profile.label()
        );
        Compiled::Failed
    }

    /// Every execution starts in a directory of its own, so a program that
    /// writes files, or crashes before deleting them, never touches the
    /// checkout. A case with fixtures starts with a copy of them.
    fn prepare_inputs(&self, case: &Case, profile: Profile, row: usize) -> Result<PathBuf> {
        let destination = self
            .run_dir
            .join(&case.id)
            .join(profile.label())
            .join(format!("inputs-{row}"));
        // A repeated run starts from the fixtures, not from what the run
        // before it wrote.
        match fs::remove_dir_all(&destination) {
            Ok(()) => {}
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => return Err(format!("clear fixture directory: {error}")),
        }
        fs::create_dir_all(&destination)
            .map_err(|err| format!("create fixture directory: {err}"))?;
        let Some(fixtures) = &case.fixtures else {
            return Ok(destination);
        };
        let source = self.root.join("tests/core-acceptance").join(fixtures);
        for entry in fs::read_dir(&source)
            .map_err(|err| format!("read fixture directory {}: {err}", source.display()))?
        {
            let entry = entry.map_err(|err| format!("read fixture entry: {err}"))?;
            if !entry
                .file_type()
                .map_err(|err| format!("inspect fixture: {err}"))?
                .is_file()
            {
                return Err(format!(
                    "fixture must be a regular file: {}",
                    entry.path().display()
                ));
            }
            fs::copy(entry.path(), destination.join(entry.file_name()))
                .map_err(|err| format!("copy fixture {}: {err}", entry.path().display()))?;
        }
        Ok(destination)
    }

    /// The command that runs `row`, in a fresh copy of its inputs.
    fn run_command_for(
        &self,
        case: &Case,
        profile: Profile,
        binary: &Path,
        (index, row): (usize, &Row),
    ) -> Result<Command> {
        let mut command = Command::new(binary);
        command.args(&case.argv);
        for (name, value) in &case.env {
            command.env(name, value);
        }
        if let Some(workers) = &row.workers {
            command.env(WORKERS_VARIABLE, workers);
        }
        if let Some(schedule) = &row.schedule {
            command.env(DETERMINISTIC_VARIABLE, schedule);
        }
        command.current_dir(self.prepare_inputs(case, profile, index)?);
        self.instrumentation.configure(self.root, &mut command);
        if self.instrumentation == Instrumentation::Thread {
            let program = format!("{} {}", case.id, profile.label());
            command.env("HEW_LOCK_ORDER", self.locks().join(program));
        }
        if let Some(seed) = row.noise.filter(|_| self.options.suite == RACES) {
            command.env("HEW_SCHEDULE_NOISE", seed.to_string());
        }
        Ok(command)
    }

    fn run_row(&self, case: &Case, row: &Row, command: &mut Command) -> Result<CommandResult> {
        let timeout = self.timeout(case);
        #[cfg(unix)]
        if let (STARVED, Some(seed)) = (self.options.suite.as_str(), row.noise) {
            let mut random = interrupts::Random::new(seed, &case.id);
            return run_starved(command, || random.fraction(), STARVED_FOR, timeout);
        }
        #[cfg(not(unix))]
        let _ = row;
        run_command(command, timeout)
    }

    fn execute(
        &self,
        case: &Case,
        profile: Profile,
        binary: &Path,
        row: (usize, &Row),
        row_label: &str,
        log: &mut String,
    ) -> Outcome {
        let profile_label = format!("{} {row_label}", profile.label());
        let executed = match self
            .run_command_for(case, profile, binary, row)
            .and_then(|mut command| self.run_row(case, row.1, &mut command))
        {
            Ok(result) => result,
            Err(err) => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=environment-failure detail={err}",
                    case.id, profile_label
                );
                return Outcome::Failed;
            }
        };
        match executed {
            CommandResult::TimedOut { stdout, stderr } => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=timeout phase=run timeout_seconds={}{}{}",
                    case.id,
                    profile_label,
                    self.timeout(case).as_secs(),
                    summarise(&stdout),
                    summarise(&stderr)
                );
                Outcome::TimedOut
            }
            CommandResult::Completed {
                status,
                ended,
                stdout,
                stderr,
            } if status.code().is_none() => {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=program-crash ended=\"{ended}\"{}{}",
                    case.id,
                    profile_label,
                    summarise(&stdout),
                    summarise(&stderr)
                );
                Outcome::Failed
            }
            CommandResult::Completed {
                status,
                stdout,
                stderr,
                ..
            } => {
                let actual_exit = status.code().expect("checked above");
                Outcome::of(self.report_run(
                    case,
                    &profile_label,
                    actual_exit,
                    &stdout,
                    &stderr,
                    log,
                ))
            }
        }
    }

    /// Compare one finished fixture run against the case.
    fn report_run(
        &self,
        case: &Case,
        profile_label: &str,
        actual_exit: i32,
        stdout: &str,
        stderr: &str,
        log: &mut String,
    ) -> bool {
        // These are the enabled external tools' report headers, not compiler
        // diagnostic wording. A sanitizer finding must fail even if its exit
        // happens to match the program's expected application status.
        if self.instrumentation.reported(stderr) {
            let _ = writeln!(
                log,
                "FAIL {} profile={} class=sanitizer{}{}",
                case.id,
                profile_label,
                summarise(stdout),
                summarise(stderr)
            );
            return false;
        }
        let (expected_stdout, expected_exit) = case.expected.run_expectation();
        if actual_exit != expected_exit {
            let _ = writeln!(
                log,
                "FAIL {} profile={} class=wrong-exit expected={} actual={}{}{}",
                case.id,
                profile_label,
                expected_exit,
                actual_exit,
                summarise(stdout),
                summarise(stderr)
            );
            return false;
        }
        if stdout != expected_stdout {
            let _ = writeln!(
                log,
                "FAIL {} profile={} class=wrong-output expected={:?} actual={:?}{}",
                case.id,
                profile_label,
                expected_stdout,
                stdout,
                summarise(stderr)
            );
            return false;
        }
        if let Some(expected) = &case.expected.reports {
            let actual = hew_testutil::program_end_reports(stderr);
            if actual != *expected {
                let _ = writeln!(
                    log,
                    "FAIL {} profile={} class=wrong-reports expected={:?} actual={:?}",
                    case.id, profile_label, expected, actual
                );
                return false;
            }
        }
        let _ = writeln!(
            log,
            "PASS {} profile={} exit={} instrumentation-requested={}",
            case.id,
            profile_label,
            actual_exit,
            self.instrumentation.label()
        );
        true
    }
}

fn executable_path(emit_dir: &Path, source: &Path) -> PathBuf {
    let stem = source
        .file_stem()
        .expect("manifest source has a filename")
        .to_string_lossy();
    let name = if cfg!(windows) {
        format!("{stem}.exe")
    } else {
        stem.into_owned()
    };
    emit_dir.join(name)
}

/// The sanitizer a suite compiles its programs and their runtime with.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Instrumentation {
    None,
    /// `safety`: `AddressSanitizer` and `LeakSanitizer`.
    Address,
    /// `races`: `ThreadSanitizer`.
    Thread,
}

impl Instrumentation {
    fn of_suite(suite: &str) -> Self {
        match suite {
            "safety" => Self::Address,
            // Windows has no ThreadSanitizer. The pauses alone still show a
            // program that hangs or answers wrongly.
            RACES if !cfg!(windows) => Self::Thread,
            _ => Self::None,
        }
    }

    fn label(self) -> &'static str {
        match self {
            Self::None => "none",
            Self::Address => "address",
            Self::Thread => "thread",
        }
    }

    fn require_host(self, suite: &str) -> Result<()> {
        let runs = match self {
            // Windows has no signal to send.
            Self::None => !matches!(suite, INTERRUPTS | STARVED) || cfg!(unix),
            Self::Address => cfg!(target_os = "linux"),
            Self::Thread => cfg!(unix),
        };
        if runs {
            return Ok(());
        }
        Err(format!(
            "environment failure: the {suite} suite does not run on {}",
            std::env::consts::OS
        ))
    }

    /// The variable that asks the compiler for this sanitizer.
    fn compiler_variable(self) -> Option<&'static str> {
        match self {
            Self::None => None,
            Self::Address => Some("HEW_SANITIZE_ADDRESS"),
            Self::Thread => Some("HEW_SANITIZE_THREAD"),
        }
    }

    /// An uninstrumented program would pass without having been checked.
    fn verify_ir(self, path: &Path) -> Result<()> {
        let (attribute, start, name) = match self {
            Self::None => return Ok(()),
            Self::Address => (
                "sanitize_address",
                "call void @__asan_init()",
                "AddressSanitizer",
            ),
            Self::Thread => (
                "sanitize_thread",
                "call void @__tsan_init()",
                "ThreadSanitizer",
            ),
        };
        let ir = fs::read_to_string(path).map_err(|error| {
            format!(
                "environment failure: cannot read generated IR {}: {error}",
                path.display()
            )
        })?;
        if !ir.contains(attribute) || !ir.contains(start) {
            return Err(format!(
                "environment failure: generated IR has no {name} instrumentation: {}",
                path.display()
            ));
        }
        Ok(())
    }

    fn configure(self, root: &Path, command: &mut Command) {
        match self {
            Self::None => {}
            Self::Address => {
                command
                    .env(
                        "ASAN_OPTIONS",
                        "detect_leaks=1:use_sigaltstack=0:halt_on_error=1:exitcode=99",
                    )
                    .env("LSAN_OPTIONS", "exitcode=99");
            }
            Self::Thread => {
                command.env(
                    "TSAN_OPTIONS",
                    format!(
                        "suppressions='{}' halt_on_error=1 exitcode=66 history_size=4",
                        root.join("hew-runtime/tsan.supp").display()
                    ),
                );
            }
        }
    }

    /// Whether `stderr` holds a report of the sanitizer's own, by its header.
    fn reported(self, stderr: &str) -> bool {
        let headers: &[&str] = match self {
            Self::None => &[],
            Self::Address => &["ERROR: AddressSanitizer:", "ERROR: LeakSanitizer:"],
            Self::Thread => &["ThreadSanitizer:"],
        };
        stderr
            .lines()
            .any(|line| headers.iter().any(|header| line.contains(header)))
    }
}

/// The slice of `hew check --format json`'s `JsonDiagnostic` this runner
/// needs. Serde ignores the rest of the object (message, source,
/// notes, fixes) — the JSON diagnostics array is the one authority, read
/// directly, never re-derived from the text renderer.
#[derive(Debug, Deserialize)]
struct ActualDiagnostic {
    code: String,
    #[serde(default)]
    reason: Option<serde_json::Value>,
    #[serde(default = "default_severity")]
    severity: String,
    /// `limitation` for what the compiler does not support yet.
    #[serde(default)]
    channel: String,
    span: ActualSpan,
    #[serde(default)]
    file: Option<String>,
}

fn default_severity() -> String {
    "error".to_string()
}

#[derive(Debug, Deserialize)]
struct ActualSpan {
    start_line: usize,
    start_col: usize,
}

/// Match a case's expected diagnostics against what `hew check` actually
/// reported, as a set keyed on `(code, line, column)` with optional severity
/// and source provenance.
///
/// A missing diagnostic always fails. `exact` decides what an unnamed extra
/// diagnostic means: a `check` case proves the exact set and fails on one, a
/// `reject` case proves only that the named diagnostics are reported and
/// ignores the rest.
/// Expected provenance is written with `/`, and a manifest's path suffix must
/// match the same file on Windows, where the compiler reports `\\`.
fn with_forward_slashes(path: &str) -> String {
    path.replace('\\', "/")
}

fn diagnostics_match(
    expected: &[ExpectedDiagnostic],
    actual: &[ActualDiagnostic],
    exact: bool,
) -> Result<()> {
    let mut remaining: Vec<&ActualDiagnostic> = actual.iter().collect();
    let mut missing = Vec::new();
    for want in expected {
        let position = remaining.iter().position(|got| {
            got.code == want.code
                && want
                    .reason
                    .as_ref()
                    .is_none_or(|reason| got.reason.as_ref() == Some(reason))
                && want
                    .severity
                    .as_deref()
                    .is_none_or(|severity| got.severity == severity)
                && want.line.is_none_or(|line| got.span.start_line == line)
                && want
                    .column
                    .is_none_or(|column| got.span.start_col == column)
                && match &want.file {
                    Some(suffix) => got.file.as_deref().is_some_and(|file| {
                        with_forward_slashes(file).ends_with(&with_forward_slashes(suffix))
                    }),
                    None => true,
                }
        });
        match position {
            Some(index) => {
                remaining.remove(index);
            }
            None => missing.push(format!(
                "{}{}@{}{}:{}",
                want.code,
                want.reason
                    .as_ref()
                    .map(ToString::to_string)
                    .unwrap_or_default(),
                want.file
                    .as_deref()
                    .map(|f| format!("{f}:"))
                    .unwrap_or_default(),
                want.line
                    .map_or_else(|| "*".to_string(), |line| line.to_string()),
                want.column
                    .map_or_else(|| "*".to_string(), |column| column.to_string())
            )),
        }
    }
    if missing.is_empty() && (!exact || remaining.is_empty()) {
        return Ok(());
    }
    if !exact {
        return Err(format!("missing={missing:?}"));
    }
    let extra: Vec<String> = remaining
        .iter()
        .map(|got| {
            format!(
                "{}{}@{}{}:{}",
                got.code,
                got.reason
                    .as_ref()
                    .map(ToString::to_string)
                    .unwrap_or_default(),
                got.file
                    .as_deref()
                    .map(|f| format!("{f}:"))
                    .unwrap_or_default(),
                got.span.start_line,
                got.span.start_col
            )
        })
        .collect();
    Err(format!("missing={missing:?} extra={extra:?}"))
}

/// Long enough for a sanitizer report with its allocation stacks.
const OUTPUT_LIMIT: usize = 16_000;

fn summarise(text: &str) -> String {
    if text.is_empty() {
        String::new()
    } else {
        let mut end = text.len().min(OUTPUT_LIMIT);
        while !text.is_char_boundary(end) {
            end -= 1;
        }
        let truncated = &text[..end];
        format!(" output={truncated:?}")
    }
}

/// Build every case that names the `wasi` engine as a side module at O0 and
/// O2, and write the case list `hew-wasm-host/test/browser.mjs` runs.
pub(crate) fn wasm_host_cases(args: &[String]) -> Result<()> {
    const USAGE: &str = "usage: xtask wasm-host-cases --hew HEW --out DIR [--partition K/N]";
    let [hew_flag, hew, out_flag, out, rest @ ..] = args else {
        return Err(USAGE.into());
    };
    if hew_flag != "--hew" || out_flag != "--out" {
        return Err(USAGE.into());
    }
    let root = workspace_root()?;
    let out = Path::new(out);
    fs::create_dir_all(out).map_err(|e| format!("create {}: {e}", out.display()))?;
    let mut manifest = load_manifest(&root, &[])?;
    resolve_stdout_files(&mut manifest, &root)?;
    validate_manifest(&manifest, &root)?;
    let cases = manifest
        .cases
        .iter()
        .filter(|case| {
            case.engines
                .iter()
                .any(|engine| matches!(engine, Engine::Wasi | Engine::Module))
        })
        .collect();
    let cases = match rest {
        [] => cases,
        [flag, value] if flag == "--partition" => partition_cases(cases, parse_partition(value)?),
        _ => return Err(USAGE.into()),
    };
    let jobs: Vec<(&Case, &str)> = ["0", "2"]
        .into_iter()
        .flat_map(|level| cases.iter().map(move |&case| (case, level)))
        .collect();

    let batch = CompilerBatch::start(Path::new(hew), &root, default_jobs())?;
    let next = AtomicUsize::new(0);
    let results: Vec<Result<serde_json::Value>> = thread::scope(|scope| {
        let workers: Vec<_> = (0..default_jobs())
            .map(|_| {
                scope.spawn(|| {
                    let mut done = Vec::new();
                    while let Some(&(case, level)) = jobs.get(next.fetch_add(1, Ordering::Relaxed))
                    {
                        done.push(host_case(&root, &batch, out, case, level));
                    }
                    done
                })
            })
            .collect();
        workers
            .into_iter()
            .flat_map(|worker| worker.join().expect("case builder panicked"))
            .collect()
    });
    let mut entries = Vec::new();
    let mut errors = Vec::new();
    for result in results {
        match result {
            Ok(entry) => entries.push(entry),
            Err(error) => errors.push(error),
        }
    }
    entries.sort_by(|a, b| a["id"].as_str().cmp(&b["id"].as_str()));
    let list = out.join("cases.json");
    fs::write(&list, serde_json::Value::Array(entries.clone()).to_string())
        .map_err(|e| format!("write {}: {e}", list.display()))?;
    println!("{} side modules in {}", entries.len(), out.display());
    if errors.is_empty() {
        Ok(())
    } else {
        Err(errors.join("\n"))
    }
}

fn host_case(
    root: &Path,
    batch: &CompilerBatch,
    out: &Path,
    case: &Case,
    level: &str,
) -> Result<serde_json::Value> {
    let name = format!("{}-O{level}.wasm", case.id);
    let module = out.join(&name);
    // Node looks up modules by name. A failed rebuild must leave neither
    // the previous result nor a partial linker output at that path.
    if let Err(error) = fs::remove_file(&module) {
        if error.kind() != std::io::ErrorKind::NotFound {
            return Err(format!("remove {}: {error}", module.display()));
        }
    }
    let staging = tempfile::tempdir_in(out).map_err(|e| format!("stage {name}: {e}"))?;
    let staged = staging.path().join(&name);
    let package = tempfile::tempdir().map_err(|e| format!("stage {name}: {e}"))?;
    let mut command = Command::new("hew");
    command
        .arg("build")
        .arg(staged_case_source(
            root,
            case,
            &package.path().join("package"),
        )?)
        .args([
            "--opt-level",
            level,
            "--target",
            "wasm32-wasi",
            "--link=dynamic",
            "-o",
        ])
        .arg(&staged);
    let built = match batch.run(&command, hew_testutil::DEFAULT_COMPILE_TIMEOUT)? {
        Ended::Completed(output) => output,
        Ended::TimedOut { stderr, .. } => {
            return Err(format!("build {} O{level}: timed out\n{stderr}", case.id));
        }
    };
    if !built.status.success() {
        return Err(format!(
            "{} O{level}: build failed\n{}",
            case.id,
            String::from_utf8_lossy(&built.stderr)
        ));
    }
    let (stdout, exit) = case.expected.run_expectation();
    // A single-threaded engine runs the driver's virtual clock: the schedule
    // the case names, else first-in first-out. What only a module host supplies
    // has no virtual clock.
    let mut env = serde_json::Map::new();
    if !case.engines.contains(&Engine::Module) {
        env.insert(
            DETERMINISTIC_VARIABLE.into(),
            case.deterministic
                .as_deref()
                .unwrap_or("schedule=fifo")
                .into(),
        );
    }
    for (key, value) in &case.env {
        env.insert(key.clone(), value.clone().into());
    }
    let mut args = vec![serde_json::Value::from(name.as_str())];
    args.extend(
        case.argv
            .iter()
            .map(|arg| serde_json::Value::from(arg.as_str())),
    );
    let mut entry = serde_json::json!({
        "id": format!("{} O{level}", case.id),
        "module": module,
        "args": args,
        "env": env,
        "stdout": stdout,
        "exit": exit,
        "timeLimitMs": case.timeout_seconds * 1000,
    });
    if let Some(fixtures) = &case.fixtures {
        let dir = root.join("tests/core-acceptance").join(fixtures);
        let mut files = serde_json::Map::new();
        for item in fs::read_dir(&dir).map_err(|e| format!("read {}: {e}", dir.display()))? {
            let path = item
                .map_err(|e| format!("read {}: {e}", dir.display()))?
                .path();
            let name = path
                .file_name()
                .expect("fixture name")
                .to_string_lossy()
                .into_owned();
            files.insert(name, path.to_string_lossy().into_owned().into());
        }
        entry["files"] = files.into();
    }
    fs::rename(staged, &module).map_err(|e| format!("publish {name}: {e}"))?;
    Ok(entry)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn manifest() -> Manifest {
        toml::from_str(
            r#"
            [[case]]
            id = "acceptance-case"
            intent = "selection test"
            source = "cases/acceptance-case.hew"
            suites = ["acceptance"]
            timeout_seconds = 1
            [case.expected]
            stdout = ""
            exit = 0
            [[case]]
            id = "safety-case"
            intent = "selection test"
            source = "cases/safety-case.hew"
            suites = ["safety"]
            timeout_seconds = 1
            [case.expected]
            stdout = ""
            exit = 0
            "#,
        )
        .expect("test manifest parses")
    }

    #[test]
    fn repeated_case_flags_select_each_case_in_order() {
        let mut manifest = manifest();
        manifest.cases[1].suites = vec!["acceptance".into()];
        let selected = select_cases(
            &manifest,
            "acceptance",
            &["safety-case".to_string(), "acceptance-case".to_string()],
            &[],
        )
        .expect("both cases belong to the acceptance suite");
        let selected_ids: Vec<&str> = selected.iter().map(|case| case.id.as_str()).collect();
        assert_eq!(selected_ids, ["safety-case", "acceptance-case"]);
    }

    #[test]
    fn selected_case_must_exist() {
        let _ = select_cases(&manifest(), "acceptance", &["missing".to_string()], &[])
            .expect_err("unknown focused case must fail rather than silently running a suite");
    }

    #[test]
    fn a_stable_share_of_the_cases_compiles_alone() {
        let mut case = manifest().cases.remove(0);
        let alone = (0..3200)
            .filter(|index| {
                case.id = format!("case-{index}");
                compiles_alone(&case)
            })
            .count();
        assert!((50..=150).contains(&alone), "{alone} of 3200");
    }

    #[test]
    fn profile_inputs_are_isolated_and_missing_inputs_fail() {
        let directory = tempfile::tempdir().unwrap();
        let fixture = directory.path().join("tests/core-acceptance/fixtures");
        fs::create_dir_all(&fixture).unwrap();
        let bytes = b"a\0b\xff";
        fs::write(fixture.join("input.txt"), bytes).unwrap();
        let mut case = manifest().cases.remove(0);
        case.fixtures = Some("fixtures".into());
        let options = Options {
            suite: "acceptance".into(),
            cases: Vec::new(),
            kinds: Vec::new(),
            jobs: 1,
            partition: None,
            list: false,
            matching: Vec::new(),
            repeat: 1,
            seed: None,
            noise: None,
            profiles: Profile::ALL.to_vec(),
            alone: false,
            object_cache: None,
            lock_order: None,
            hew_bin: directory.path().join("hew"),
            timeout_seconds: None,
            compile_timeout_seconds: hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs(),
        };
        let runner = Runner {
            options: &options,
            root: directory.path(),
            run_dir: directory.path(),
            instrumentation: Instrumentation::None,
            batch: None,
        };
        let first = runner.prepare_inputs(&case, Profile::O0, 0).unwrap();
        assert_eq!(fs::read(first.join("input.txt")).unwrap(), bytes);
        fs::write(first.join("input.txt"), "changed by program").unwrap();
        let second = runner.prepare_inputs(&case, Profile::O2, 0).unwrap();
        assert_eq!(fs::read(second.join("input.txt")).unwrap(), bytes);
        assert_eq!(fs::read(fixture.join("input.txt")).unwrap(), bytes);
        case.fixtures = Some("missing".into());
        assert!(runner.prepare_inputs(&case, Profile::O0, 0).is_err());
        // A case without fixtures still runs in a fresh directory of its own,
        // never in the checkout.
        case.fixtures = None;
        let empty = runner.prepare_inputs(&case, Profile::O0, 1).unwrap();
        assert_ne!(empty, directory.path());
        fs::write(empty.join("orders.txt"), "left behind").unwrap();
        let again = runner.prepare_inputs(&case, Profile::O0, 1).unwrap();
        assert_eq!(fs::read_dir(again).unwrap().count(), 0);
    }

    #[test]
    fn safety_requires_instrumented_ir_not_just_an_executable() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("program.ll");
        assert!(Instrumentation::Address.verify_ir(&path).is_err());
        fs::write(&path, "define i32 @main() { ret i32 0 }").unwrap();
        assert!(Instrumentation::Address.verify_ir(&path).is_err());
        fs::write(
            &path,
            "define void @body() sanitize_address { ret void }\n\
             declare void @__asan_init()\n\
             define void @asan.module_ctor() { call void @__asan_init()\nret void }",
        )
        .unwrap();
        Instrumentation::Address.verify_ir(&path).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn repeat_reports_which_runs_of_a_row_failed() {
        use std::os::unix::fs::PermissionsExt;
        let directory = tempfile::tempdir().unwrap();
        let binary = directory.path().join("flaky");
        let counter = directory.path().join("runs");
        // Every third run exits 1: runs 3 and 6 of 7 fail.
        fs::write(
            &binary,
            format!(
                "#!/bin/sh\necho x >> '{}'\n[ $(($(wc -l < '{}') % 3)) -ne 0 ]\n",
                counter.display(),
                counter.display()
            ),
        )
        .unwrap();
        fs::set_permissions(&binary, fs::Permissions::from_mode(0o700)).unwrap();
        let case = manifest().cases.remove(0);
        let options = Options {
            suite: "acceptance".to_string(),
            cases: Vec::new(),
            kinds: Vec::new(),
            jobs: 1,
            partition: None,
            list: false,
            matching: Vec::new(),
            repeat: 7,
            seed: None,
            noise: None,
            profiles: Profile::ALL.to_vec(),
            alone: false,
            object_cache: None,
            lock_order: None,
            hew_bin: binary.clone(),
            timeout_seconds: None,
            compile_timeout_seconds: hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs(),
        };
        let runner = Runner {
            options: &options,
            root: directory.path(),
            run_dir: directory.path(),
            instrumentation: Instrumentation::None,
            batch: None,
        };
        let mut log = String::new();
        let passed = runner.execute_repeated(
            &case,
            Profile::O0,
            &binary,
            (0, &case.plans(None, false)[0]),
            &mut log,
        );
        assert!(!passed);
        let failed_runs: Vec<&str> = log
            .lines()
            .filter(|line| line.starts_with("FAIL "))
            .filter_map(|line| {
                line.split_whitespace()
                    .find(|word| word.starts_with("run="))
            })
            .collect();
        assert_eq!(failed_runs, ["run=3/7", "run=6/7"]);
        assert!(log.contains("failed=2/7"), "{log}");
        assert_eq!(fs::read_to_string(&counter).unwrap().lines().count(), 7);
    }

    /// Seed 3 fails, seeds 5 to 7 hang, every other seed passes.
    #[cfg(unix)]
    #[test]
    fn a_seeded_repeat_names_the_seed_that_replays_a_failure() {
        use std::os::unix::fs::PermissionsExt;
        let directory = tempfile::tempdir().unwrap();
        let binary = directory.path().join("ordered");
        fs::write(
            &binary,
            "#!/bin/sh\n\
             case \"$HEW_DETERMINISTIC,\" in\n\
             *seed=0x3,*) exit 1 ;;\n\
             *seed=0x[567],*) exec sleep 60 ;;\n\
             esac\n\
             [ \"$HEW_SCHEDULE_NOISE\" != 9 ]\n",
        )
        .unwrap();
        fs::set_permissions(&binary, fs::Permissions::from_mode(0o700)).unwrap();
        let mut case = manifest().cases.remove(0);
        case.workers = vec![1, 4];
        case.engines = vec![Engine::Threads, Engine::Driver];
        let run = |timeout_seconds: u64, arguments: &[&str]| {
            let arguments: Vec<String> = arguments.iter().map(ToString::to_string).collect();
            let mut options = parse_options(&arguments).unwrap();
            options.timeout_seconds = Some(timeout_seconds);
            let runner = Runner {
                options: &options,
                root: directory.path(),
                run_dir: directory.path(),
                instrumentation: Instrumentation::None,
                batch: None,
            };
            let plans = case.plans(options.seed, false);
            if options.seed.is_some() {
                assert_eq!(
                    plans.len(),
                    2,
                    "one for the threads rows, one for the driver"
                );
            }
            let mut log = String::new();
            let passed =
                runner.execute_repeated(&case, Profile::O0, &binary, (0, &plans[0]), &mut log);
            (passed, log)
        };

        let (passed, log) = run(30, &["--repeat", "4"]);
        assert!(!passed);
        assert!(log.contains("failed=1/4 timed-out=0/4"), "{log}");
        let replay = log
            .lines()
            .find(|line| line.starts_with("REPLAY "))
            .and_then(|line| line.rsplit_once("--seed "))
            .map(|(_, seed)| seed)
            .expect("the failure names its seed");
        assert!(
            !run(30, &["--seed", replay]).0,
            "the seed replays the failure"
        );
        assert!(run(30, &["--seed", "2"]).0);

        let (passed, log) = run(30, &["--suite", "races", "--repeat", "2", "--seed", "8"]);
        assert!(!passed);
        assert!(
            log.contains("REPLAY make core-races CORE_RACES_SEED=0x9 "),
            "{log}"
        );

        let (passed, log) = run(1, &["--repeat", "5", "--seed", "5"]);
        assert!(!passed);
        assert!(log.contains("failed=0/3 timed-out=3/3 runs=3/5"), "{log}");
    }

    #[test]
    fn a_seed_of_the_races_suite_picks_the_pauses() {
        let options = |args: &[&str]| {
            let args: Vec<_> = args.iter().map(ToString::to_string).collect();
            parse_options(&args).unwrap()
        };
        let races = options(&["--suite", "races", "--repeat", "2", "--seed", "7"]);
        assert_eq!((races.seed, races.noise), (None, Some(7)));
        assert_eq!(options(&["--suite", "races"]).noise, Some(1));
        assert_eq!(options(&["--suite", "safety"]).noise, None);
        let recordings = options(&["--suite", "races", "--lock-order", "locks"]).lock_order;
        assert!(recordings.unwrap().is_absolute());

        let row = |driver| {
            Plan::Row(Row {
                driver,
                workers: Some("2".into()),
                schedule: None,
                noise: None,
            })
        };
        let (paused, seed) = row(false).run(2, races.noise);
        assert_eq!((paused.noise, seed), (Some(8), Some(8)));
        assert_eq!(row(true).run(2, races.noise).1, None);
    }

    /// The compiler refuses to schedule the program, which itself fails if it
    /// is ever put on the driver.
    #[cfg(unix)]
    #[test]
    fn a_program_that_needs_its_host_repeats_there() {
        use std::os::unix::fs::PermissionsExt;
        let directory = manifest_root_with_source("cases/probe.hew");
        let fake_hew = directory.path().join("fake-hew");
        fs::write(
            &fake_hew,
            r#"#!/bin/sh
for argument in "$@"; do
    if [ "$argument" = "--deterministic" ]; then
        echo 'probe.hew:1:1: error[E_DETERMINISTIC_HOST_OPERATION]: reads a socket' >&2
        exit 1
    fi
done
while [ "$#" -ge 2 ]; do
    if [ "$1" = "--emit-dir" ]; then
        printf '#!/bin/sh\n[ -z "${HEW_DETERMINISTIC+set}" ]\n' > "$2/probe" || exit 1
        exec chmod +x "$2/probe"
    fi
    shift
done
exit 1
"#,
        )
        .unwrap();
        fs::set_permissions(&fake_hew, fs::Permissions::from_mode(0o700)).unwrap();
        let mut options = parse_options(&["--repeat".into(), "3".into()]).unwrap();
        options.hew_bin = fake_hew;
        let mut case = make_case(
            CaseKind::Run,
            Vec::new(),
            &["acceptance"],
            "cases/probe.hew",
        );
        case.expected.stdout = Some(String::new());
        case.expected.exit = Some(0);
        let runner = Runner {
            options: &options,
            root: directory.path(),
            run_dir: directory.path(),
            instrumentation: Instrumentation::None,
            batch: None,
        };
        let mut log = String::new();
        assert!(
            runner.run_profile(&case, Profile::O0, None, &mut log),
            "{log}"
        );
        assert!(log.contains("UNSEEDED"), "{log}");
    }

    #[test]
    fn repeating_keeps_the_rows_no_seed_can_stand_in_for() {
        let mut case = manifest().cases.remove(0);
        case.engines = vec![Engine::Threads, Engine::Vm];
        case.workers = vec![1, 4];
        assert_eq!(case.plans(Some(1), false).len(), 2);
        assert!(case.plans(Some(1), false).iter().all(|plan| {
            let (row, seed) = plan.run(1, None);
            !row.driver && seed.is_none()
        }));
        case.engines = Vec::new();
        assert!(case
            .plans(Some(1), true)
            .iter()
            .all(|plan| plan.run(1, None).1.is_none()));
        case.engines = vec![Engine::Driver];
        case.workers = Vec::new();
        case.deterministic = Some("schedule=random,seed=7".to_string());
        assert_eq!(case.plans(Some(1), false), case.plans(None, false));

        let safety = ["--suite", "safety", "--repeat", "10"].map(str::to_string);
        assert_eq!(parse_options(&safety).unwrap().seed, None);
    }

    #[cfg(unix)]
    #[test]
    fn sanitizer_report_fails_even_when_exit_matches_the_program() {
        use std::os::unix::fs::PermissionsExt;
        let directory = tempfile::tempdir().unwrap();
        let binary = directory.path().join("report");
        fs::write(&binary, "").unwrap();
        fs::set_permissions(&binary, fs::Permissions::from_mode(0o700)).unwrap();
        let mut case = manifest().cases.remove(0);
        case.expected.exit = Some(23);
        let options = Options {
            suite: "safety".to_string(),
            cases: Vec::new(),
            kinds: Vec::new(),
            jobs: 1,
            partition: None,
            list: false,
            matching: Vec::new(),
            repeat: 1,
            seed: None,
            noise: None,
            profiles: Profile::ALL.to_vec(),
            alone: false,
            object_cache: None,
            lock_order: None,
            hew_bin: binary.clone(),
            timeout_seconds: None,
            compile_timeout_seconds: hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs(),
        };
        let runner = Runner {
            options: &options,
            root: directory.path(),
            run_dir: directory.path(),
            instrumentation: Instrumentation::Address,
            batch: None,
        };
        for (report, accepted) in [
            ("ERROR: LeakSanitizer: fixture finding", false),
            ("ERROR: AddressSanitizer: fixture finding", false),
            ("application diagnostic", true),
        ] {
            fs::write(
                &binary,
                format!("#!/bin/sh\nprintf '%s\\n' '{report}' >&2\nexit 23\n"),
            )
            .unwrap();
            assert_eq!(
                runner.execute(
                    &case,
                    Profile::O0,
                    &binary,
                    (0, &case.rows()[0]),
                    &case.rows()[0].label(),
                    &mut String::new()
                ),
                Outcome::of(accepted)
            );
        }
    }

    #[test]
    fn a_case_can_require_both_native_acceptance_and_safety() {
        let manifest: Manifest = toml::from_str(
            r#"[[case]]
            id = "owned"
            intent = "independent value copy"
            source = "owned.hew"
            suites = ["acceptance", "safety"]
            timeout_seconds = 1
            [case.expected]
            stdout = ""
            exit = 0
            "#,
        )
        .unwrap();
        for suite in ["acceptance", "safety"] {
            assert_eq!(
                select_cases(&manifest, suite, &[], &[]).unwrap()[0].id,
                "owned"
            );
        }
    }

    #[test]
    fn focused_case_cannot_replace_the_requested_suite() {
        let manifest = manifest();
        let _ = select_cases(&manifest, "safety", &["acceptance-case".to_string()], &[])
            .expect_err("ordinary execution cannot substitute for safety validation");

        let selected = select_cases(&manifest, "safety", &["safety-case".to_string()], &[])
            .expect("a focused case within its suite remains selectable");
        assert_eq!(selected[0].id, "safety-case");
    }

    #[test]
    fn unicode_output_summary_never_slices_a_character() {
        let kept = "x".repeat(OUTPUT_LIMIT - 1);
        assert_eq!(
            summarise(&format!("{kept}étail")),
            format!(" output={kept:?}")
        );
    }

    fn write_case(dir: &Path, file_name: &str, id: &str) {
        let cases_dir = dir.join("tests/core-acceptance/cases");
        fs::create_dir_all(&cases_dir).unwrap();
        fs::write(
            cases_dir.join(file_name),
            format!(
                r#"[[case]]
                id = "{id}"
                intent = "selection test"
                source = "cases/{id}.hew"
                suites = ["acceptance"]
                timeout_seconds = 1
                [case.expected]
                stdout = ""
                exit = 0
                "#
            ),
        )
        .unwrap();
    }

    #[test]
    fn case_id_must_match_its_file_name() {
        let directory = tempfile::tempdir().unwrap();
        write_case(directory.path(), "wrong-name.toml", "actual-id");
        let _ = load_manifest(directory.path(), &[])
            .expect_err("mismatched id and file name must fail");
    }

    #[test]
    fn cases_load_in_sorted_file_order() {
        let directory = tempfile::tempdir().unwrap();
        write_case(directory.path(), "b-case.toml", "b-case");
        write_case(directory.path(), "a-case.toml", "a-case");
        let manifest = load_manifest(directory.path(), &[]).expect("both cases load");
        let ids: Vec<&str> = manifest.cases.iter().map(|case| case.id.as_str()).collect();
        assert_eq!(ids, ["a-case", "b-case"]);
    }

    #[test]
    fn repository_manifests_match_runner_contract() {
        // Cargo runs this test in the package directory, not the repository root.
        let root = Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("xtask sits in the repository root");
        let mut manifest = load_manifest(root, &[]).expect("checked-in case schema");
        resolve_stdout_files(&mut manifest, root).expect("authored output files");
        validate_manifest(&manifest, root).expect("checked-in case contracts");
    }

    fn ledger(rows: &[(&str, &str)]) -> BTreeMap<String, String> {
        rows.iter()
            .map(|(id, reason)| (id.to_string(), reason.to_string()))
            .collect()
    }

    #[test]
    fn parse_partition_refuses_a_shard_out_of_range() {
        assert!(parse_partition("2/2").is_err());
        assert!(parse_partition("0/0").is_err());
        assert!(parse_partition("not-a-fraction").is_err());
        assert_eq!(parse_partition("1/4").unwrap(), (1, 4));
    }

    #[test]
    fn partition_cases_splits_by_id_and_covers_every_case_exactly_once() {
        let manifest = manifest();
        let all: Vec<&Case> = manifest.cases.iter().collect();
        let mut seen = std::collections::BTreeSet::new();
        for shard in 0..3 {
            for case in partition_cases(all.clone(), (shard, 3)) {
                assert!(
                    seen.insert(case.id.clone()),
                    "case assigned to more than one shard"
                );
            }
        }
        assert_eq!(seen.len(), all.len());
    }

    #[test]
    fn a_listed_case_that_now_passes_is_red_because_ratchets_only_shrink() {
        let ledger = ledger(&[("listed", "issue #1")]);
        let verdicts = [("listed", true), ("unlisted", true)];
        let result = classify(&verdicts, &ledger);
        assert_eq!(result.now_passing, ["listed"]);
        assert!(result.failed.is_empty() && result.known.is_empty());
    }

    #[test]
    fn an_unlisted_failure_is_red_and_a_listed_one_is_known() {
        let ledger = ledger(&[("listed", "issue #1")]);
        let verdicts = [("listed", false), ("unlisted", false)];
        let result = classify(&verdicts, &ledger);
        assert_eq!(result.failed, ["unlisted"]);
        assert_eq!(result.known, ["listed"]);
        assert!(result.now_passing.is_empty());
    }

    fn row(platforms: &str, id: &str, expect: &str, issue: &str, reason: &str) -> String {
        format!("acceptance\t{platforms}\t{id}\t{expect}\t{issue}\t{reason}\n")
    }

    fn ledger_root(body: &str) -> tempfile::TempDir {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join(crate::ratchet::LEDGER_PATH);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, body).unwrap();
        directory
    }

    #[test]
    fn a_row_naming_no_case_is_refused_rather_than_ignored() {
        let body = row(
            "linux,macos,windows,freebsd",
            "ghost",
            "compile",
            "#1",
            "gone",
        );
        let directory = ledger_root(&body);
        let _ = load_expected_failures(directory.path(), &manifest(), "linux", &[])
            .expect_err("a row for a case that no longer exists must be refused");
    }

    #[test]
    fn a_row_with_an_unknown_platform_is_refused() {
        let body = row("solaris", "acceptance-case", "compile", "#1", "reason");
        let directory = ledger_root(&body);
        let _ = load_expected_failures(directory.path(), &manifest(), "linux", &[])
            .expect_err("an unknown platform must be refused");
    }

    #[test]
    fn a_wildcard_platform_applies_on_every_host() {
        let body = row("*", "acceptance-case", "compile", "#3001", "reason");
        let directory = ledger_root(&body);
        let rows = load_expected_failures(directory.path(), &manifest(), "windows", &[]).unwrap();
        assert_eq!(rows["acceptance-case"], "reason");
    }

    #[test]
    fn a_ledger_row_is_read_with_its_reason() {
        let body = row(
            "linux,macos,windows,freebsd",
            "acceptance-case",
            "compile",
            "#3001",
            "reason",
        );
        let directory = ledger_root(&body);
        let rows = load_expected_failures(directory.path(), &manifest(), "linux", &[]).unwrap();
        assert_eq!(rows["acceptance-case"], "reason");
    }

    #[test]
    fn a_row_applies_only_on_its_named_platforms() {
        let body = row("windows", "acceptance-case", "compile", "#3436", "reason");
        let directory = ledger_root(&body);
        let windows =
            load_expected_failures(directory.path(), &manifest(), "windows", &[]).unwrap();
        assert_eq!(windows["acceptance-case"], "reason");
        let linux = load_expected_failures(directory.path(), &manifest(), "linux", &[]).unwrap();
        assert!(
            linux.is_empty(),
            "row must not apply on an unnamed platform"
        );
    }

    #[test]
    fn two_rows_selecting_the_same_case_and_platform_are_refused_as_overlap() {
        let body = row(
            "windows,freebsd",
            "acceptance-case",
            "compile",
            "#1",
            "reason",
        ) + &row("freebsd", "acceptance-case", "compile", "#2", "reason");
        let directory = ledger_root(&body);
        let _ = load_expected_failures(directory.path(), &manifest(), "freebsd", &[])
            .expect_err("overlapping platform selection for one case must be refused");
    }

    #[test]
    fn an_out_of_order_row_is_refused() {
        let body = row(
            "linux,macos,windows,freebsd",
            "safety-case",
            "compile",
            "#1",
            "reason",
        ) + &row(
            "linux,macos,windows,freebsd",
            "acceptance-case",
            "compile",
            "#2",
            "reason",
        );
        let directory = ledger_root(&body);
        let _ = load_expected_failures(directory.path(), &manifest(), "linux", &[])
            .expect_err("a row out of id order must be refused");
    }

    #[test]
    fn two_rows_selecting_the_same_case_on_disjoint_platforms_are_both_kept() {
        let body = row("windows", "acceptance-case", "compile", "#1", "reason-a")
            + &row("freebsd", "acceptance-case", "compile", "#2", "reason-b");
        let directory = ledger_root(&body);
        let windows =
            load_expected_failures(directory.path(), &manifest(), "windows", &[]).unwrap();
        assert_eq!(windows["acceptance-case"], "reason-a");
        let freebsd =
            load_expected_failures(directory.path(), &manifest(), "freebsd", &[]).unwrap();
        assert_eq!(freebsd["acceptance-case"], "reason-b");
    }

    // -----------------------------------------------------------------
    // Expectation kind: `check`
    // -----------------------------------------------------------------

    fn make_case(
        kind: CaseKind,
        diagnostics: Vec<ExpectedDiagnostic>,
        suites: &[&str],
        source_rel: &str,
    ) -> Case {
        Case {
            id: "case-under-test".to_string(),
            intent: "unit test".to_string(),
            source: PathBuf::from(source_rel),
            fixtures: None,
            suites: suites.iter().map(ToString::to_string).collect(),
            platforms: Vec::new(),
            not_races: None,
            not_starved: None,
            // These cases run a stub compiler that returns at once. The budget
            // is generous so a loaded host cannot turn an expectation-matching
            // test into a stopwatch.
            timeout_seconds: 30,
            kind,
            env: BTreeMap::new(),
            argv: Vec::new(),
            engines: Vec::new(),
            vm_step_budget: None,
            vm_live: false,
            workers: Vec::new(),
            deterministic: None,
            expected: ExpectedOutcome {
                stdout: None,
                stdout_file: None,

                exit: None,
                diagnostics,
                reports: None,
            },
        }
    }

    fn manifest_root_with_source(source_rel: &str) -> tempfile::TempDir {
        let directory = tempfile::tempdir().expect("temporary directory");
        let source = directory
            .path()
            .join("tests/core-acceptance")
            .join(source_rel);
        fs::create_dir_all(source.parent().expect("source has a parent")).unwrap();
        fs::write(&source, "fn main() {}\n").unwrap();
        directory
    }

    #[test]
    fn case_without_kind_defaults_to_run() {
        assert_eq!(manifest().cases[0].kind, CaseKind::Run);
    }

    #[test]
    fn run_case_may_pin_build_diagnostics() {
        let directory = manifest_root_with_source("cases/case.hew");
        let mut case = make_case(
            CaseKind::Run,
            vec![ExpectedDiagnostic {
                reason: None,
                code: "E_SELECT_ARM".to_string(),
                line: Some(1),
                column: Some(1),
                severity: None,

                file: None,
            }],
            &["acceptance"],
            "cases/case.hew",
        );
        case.expected.stdout = Some(String::new());
        case.expected.exit = Some(0);
        let manifest = Manifest { cases: vec![case] };
        validate_manifest(&manifest, directory.path())
            .expect("a run case may pin the diagnostics its build reports");
    }

    #[test]
    fn run_case_requires_expected_stdout_and_exit() {
        // `stdout`/`exit` are `Option`, so a run case that forgets one fails
        // validation instead of matching "" / 0 by coincidence.
        let directory = manifest_root_with_source("cases/case.hew");
        let case = make_case(CaseKind::Run, Vec::new(), &["acceptance"], "cases/case.hew");
        let manifest = Manifest { cases: vec![case] };
        let _ = validate_manifest(&manifest, directory.path())
            .expect_err("a run case missing stdout/exit must fail validation");
    }

    #[test]
    fn stdout_file_is_folded_into_stdout() {
        let directory = manifest_root_with_source("cases/case.hew");
        let expected_path = directory
            .path()
            .join("tests/core-acceptance/expected/case.expected");
        fs::create_dir_all(expected_path.parent().expect("has a parent")).unwrap();
        fs::write(&expected_path, "hello\n").unwrap();

        let mut case = make_case(CaseKind::Run, Vec::new(), &["acceptance"], "cases/case.hew");
        case.expected.stdout_file = Some(PathBuf::from("expected/case.expected"));
        case.expected.exit = Some(0);
        let mut manifest = Manifest { cases: vec![case] };

        resolve_stdout_files(&mut manifest, directory.path())
            .expect("stdout_file must resolve against tests/core-acceptance/");
        assert_eq!(
            manifest.cases[0].expected.stdout.as_deref(),
            Some("hello\n")
        );
        assert!(manifest.cases[0].expected.stdout_file.is_none());
        validate_manifest(&manifest, directory.path())
            .expect("a case with a resolved stdout_file validates like inline stdout");
    }

    #[test]
    fn stdout_file_and_stdout_together_is_rejected() {
        // Negative control: exactly one of `stdout`/`stdout_file` is valid;
        // declaring both must fail before either is compared, not silently
        // prefer one.
        let directory = manifest_root_with_source("cases/case.hew");
        let expected_path = directory
            .path()
            .join("tests/core-acceptance/expected/case.expected");
        fs::create_dir_all(expected_path.parent().expect("has a parent")).unwrap();
        fs::write(&expected_path, "hello\n").unwrap();

        let mut case = make_case(CaseKind::Run, Vec::new(), &["acceptance"], "cases/case.hew");
        case.expected.stdout = Some("hello\n".to_string());
        case.expected.stdout_file = Some(PathBuf::from("expected/case.expected"));
        case.expected.exit = Some(0);
        let mut manifest = Manifest { cases: vec![case] };

        let _ = resolve_stdout_files(&mut manifest, directory.path())
            .expect_err("declaring both stdout and stdout_file must fail");
    }

    #[test]
    fn stdout_file_missing_is_a_load_error() {
        let directory = manifest_root_with_source("cases/case.hew");
        let mut case = make_case(CaseKind::Run, Vec::new(), &["acceptance"], "cases/case.hew");
        case.expected.stdout_file = Some(PathBuf::from("expected/missing.expected"));
        case.expected.exit = Some(0);
        let mut manifest = Manifest { cases: vec![case] };

        let _ = resolve_stdout_files(&mut manifest, directory.path())
            .expect_err("a stdout_file that does not exist must fail before validation");
    }

    #[test]
    fn reject_case_requires_expected_diagnostics() {
        let directory = manifest_root_with_source("cases/case.hew");
        let case = make_case(
            CaseKind::Reject,
            Vec::new(),
            &["acceptance"],
            "cases/case.hew",
        );
        let manifest = Manifest { cases: vec![case] };
        let _ = validate_manifest(&manifest, directory.path())
            .expect_err("a reject case with no expected diagnostics must fail validation");
    }

    #[test]
    fn check_case_cannot_join_the_safety_suite() {
        let directory = manifest_root_with_source("cases/case.hew");
        let case = make_case(
            CaseKind::Check,
            vec![ExpectedDiagnostic {
                reason: None,
                code: "E_SELECT_ARM".to_string(),
                line: Some(1),
                column: Some(1),
                severity: None,

                file: None,
            }],
            &["acceptance", "safety"],
            "cases/case.hew",
        );
        let manifest = Manifest { cases: vec![case] };
        let _ = validate_manifest(&manifest, directory.path())
            .expect_err("safety stays a suite, not a case kind");
    }

    #[test]
    fn diagnostics_match_accepts_an_exact_set() {
        let actual = vec![ActualDiagnostic {
            reason: Some(serde_json::json!({"kind": "sent"})),
            code: "E_ACTOR_METHOD_OUTSIDE".to_string(),
            severity: "error".to_string(),
            channel: "user".to_string(),
            span: ActualSpan {
                start_line: 10,
                start_col: 9,
            },

            file: Some("cases/probe.hew".to_string()),
        }];
        let mut expected = vec![ExpectedDiagnostic {
            reason: Some(serde_json::json!({"kind": "sent"})),
            code: "E_ACTOR_METHOD_OUTSIDE".to_string(),
            line: Some(10),
            column: Some(9),
            severity: Some("error".to_string()),
            file: Some("probe.hew".to_string()),
        }];
        assert!(diagnostics_match(&expected, &actual, true).is_ok());
        expected[0].reason = Some(serde_json::json!({"kind": "returned"}));
        assert!(diagnostics_match(&expected, &actual, true).is_err());
        expected[0].reason = None;
        expected[0].severity = Some("warning".to_string());
        assert!(diagnostics_match(&expected, &actual, true).is_err());
    }

    #[test]
    fn diagnostics_match_respects_requested_identity_and_position() {
        let actual = vec![ActualDiagnostic {
            reason: None,
            code: "E_SELECT_ARM".to_string(),
            severity: "error".to_string(),
            channel: "user".to_string(),
            span: ActualSpan {
                start_line: 10,
                start_col: 9,
            },

            file: None,
        }];
        let mut wrong_line = vec![ExpectedDiagnostic {
            reason: None,
            code: "E_SELECT_ARM".to_string(),
            line: Some(11),
            column: Some(9),
            severity: None,

            file: None,
        }];
        let _ = diagnostics_match(&wrong_line, &actual, true)
            .expect_err("naming the wrong line must fail rather than silently pass");
        wrong_line[0].line = None;
        wrong_line[0].column = None;
        assert!(diagnostics_match(&wrong_line, &actual, true).is_ok());
        wrong_line[0].code = "OtherDiagnostic".to_string();
        assert!(diagnostics_match(&wrong_line, &actual, true).is_err());
    }

    /// A multi-file case pins provenance, so naming the wrong file must fail
    /// even when the code, line and column all match.
    #[test]
    fn diagnostics_match_rejects_the_wrong_file() {
        let actual = vec![ActualDiagnostic {
            reason: None,
            code: "E_BOUNDARY_RESOURCE_MUST_CONSUME".to_string(),
            severity: "error".to_string(),
            channel: "user".to_string(),
            span: ActualSpan {
                start_line: 13,
                start_col: 5,
            },

            file: Some("/checkout/cases/main.hew".to_string()),
        }];
        let expected = vec![ExpectedDiagnostic {
            reason: None,
            code: "E_BOUNDARY_RESOURCE_MUST_CONSUME".to_string(),
            line: Some(13),
            column: Some(5),
            severity: None,

            file: Some("cases/token.hew".to_string()),
        }];
        let _ = diagnostics_match(&expected, &actual, true)
            .expect_err("a diagnostic reported against another file must fail the case");
    }

    /// Windows reports provenance as an extended-length path with `\`
    /// separators; the manifest's `/` suffix names the same file.
    #[test]
    fn diagnostics_match_accepts_a_windows_reported_path() {
        let actual = vec![ActualDiagnostic {
            reason: None,
            code: "E_BOUNDARY_RESOURCE_MUST_CONSUME".to_string(),
            severity: "error".to_string(),
            channel: "user".to_string(),
            span: ActualSpan {
                start_line: 13,
                start_col: 5,
            },

            file: Some(r"\\?\D:\checkout\fixtures\provenance\token.hew".to_string()),
        }];
        let expected = vec![ExpectedDiagnostic {
            reason: None,
            code: "E_BOUNDARY_RESOURCE_MUST_CONSUME".to_string(),
            line: Some(13),
            column: Some(5),
            severity: None,

            file: Some("provenance/token.hew".to_string()),
        }];
        assert!(diagnostics_match(&expected, &actual, true).is_ok());

        let other_file = vec![ExpectedDiagnostic {
            file: Some("provenance/handle.hew".to_string()),
            ..expected[0].clone()
        }];
        diagnostics_match(&other_file, &actual, true)
            .expect_err("another file under the same directory must still fail");
    }

    #[test]
    fn diagnostics_match_rejects_an_unexpected_extra_diagnostic() {
        let actual = vec![ActualDiagnostic {
            reason: None,
            code: "UnusedVariable".to_string(),
            severity: "error".to_string(),
            channel: "user".to_string(),
            span: ActualSpan {
                start_line: 4,
                start_col: 13,
            },

            file: None,
        }];
        let _ = diagnostics_match(&[], &actual, true)
            .expect_err("an undeclared extra diagnostic must fail the case");
    }

    #[cfg(unix)]
    #[test]
    fn compile_and_execution_deadlines_are_independent() {
        use std::os::unix::fs::PermissionsExt;

        let directory = manifest_root_with_source("cases/probe.hew");
        let fake_hew = directory.path().join("fake-hew");
        fs::write(
            &fake_hew,
            r#"#!/bin/sh
while [ "$#" -ge 2 ]; do
    if [ "$1" = "--emit-dir" ]; then
        sleep 2
        printf '#!/bin/sh\nsleep 2\n' > "$2/probe" || exit 1
        exec chmod +x "$2/probe"
    fi
    shift
done
exit 1
"#,
        )
        .unwrap();
        fs::set_permissions(&fake_hew, fs::Permissions::from_mode(0o700)).unwrap();
        let mut options = Options {
            suite: "acceptance".into(),
            cases: Vec::new(),
            kinds: Vec::new(),
            jobs: 1,
            partition: None,
            list: false,
            matching: Vec::new(),
            repeat: 1,
            seed: None,
            noise: None,
            profiles: Profile::ALL.to_vec(),
            alone: false,
            object_cache: None,
            lock_order: None,
            hew_bin: fake_hew,
            timeout_seconds: None,
            compile_timeout_seconds: 30,
        };
        let mut case = make_case(
            CaseKind::Run,
            Vec::new(),
            &["acceptance"],
            "cases/probe.hew",
        );
        case.timeout_seconds = 1;
        case.expected.stdout = Some(String::new());
        case.expected.exit = Some(0);
        let run = |options: &Options| {
            let runner = Runner {
                options,
                root: directory.path(),
                run_dir: directory.path(),
                instrumentation: Instrumentation::None,
                batch: None,
            };
            let mut log = String::new();
            assert!(!runner.run_profile(&case, Profile::O0, None, &mut log));
            log
        };
        let log = run(&options);
        assert!(log.contains("phase=run timeout_seconds=1"), "{log}");
        options.compile_timeout_seconds = 1;
        let log = run(&options);
        assert!(log.contains("phase=compile timeout_seconds=1"), "{log}");
    }

    #[test]
    fn opt_level_narrows_profiles_in_pipeline_order() {
        let default = parse_options(&[]).expect("no options");
        assert_eq!(default.profiles, [Profile::O0, Profile::O2]);
        let narrowed = parse_options(&["--opt-level".into(), "0".into()]).expect("O0 only");
        assert_eq!(narrowed.profiles, [Profile::O0]);
        let both = parse_options(&[
            "--opt-level".into(),
            "2".into(),
            "--opt-level".into(),
            "0".into(),
        ])
        .expect("both levels");
        assert_eq!(both.profiles, [Profile::O0, Profile::O2]);
        let _ = parse_options(&["--opt-level".into(), "3".into()])
            .expect_err("an unsupported level must be refused");
    }

    #[test]
    fn compile_deadline_must_be_positive() {
        let _ = parse_options(&["--compile-timeout-seconds".into(), "0".into()])
            .expect_err("a zero compiler deadline must be refused");
    }

    #[cfg(unix)]
    #[test]
    fn check_case_refused_by_a_limitation_expects_its_exit() {
        use std::os::unix::fs::PermissionsExt;
        let directory = manifest_root_with_source("cases/probe.hew");
        let check = |exit: i32| {
            let fake_hew = directory.path().join(format!("fake-hew-{exit}"));
            let script = format!(
                "#!/bin/sh\ncat <<'JSON'\n[{{{}{}{}}}]\nJSON\nexit {exit}\n",
                r#""code":"E_LIMIT_SPECIALIZATION","severity":"error","channel":"limitation","#,
                r#""source":"hew-types","file":"probe.hew","#,
                r#""span":{"start_line":3,"start_col":5,"end_line":3,"end_col":9,"start_byte":0,"end_byte":0},"message":"cap exceeded","notes":[],"fixes":[]"#,
            );
            fs::write(&fake_hew, script).unwrap();
            fs::set_permissions(&fake_hew, fs::Permissions::from_mode(0o700)).unwrap();
            let options = Options {
                suite: "acceptance".to_string(),
                cases: Vec::new(),
                kinds: Vec::new(),
                jobs: 1,
                partition: None,
                list: false,
                matching: Vec::new(),
                repeat: 1,
                seed: None,
                noise: None,
                profiles: Profile::ALL.to_vec(),
                alone: false,
                object_cache: None,
                lock_order: None,
                hew_bin: fake_hew,
                timeout_seconds: None,
                compile_timeout_seconds: hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs(),
            };
            let runner = Runner {
                options: &options,
                root: directory.path(),
                run_dir: directory.path(),
                instrumentation: Instrumentation::None,
                batch: None,
            };
            let case = make_case(
                CaseKind::Check,
                vec![ExpectedDiagnostic {
                    reason: None,
                    code: "E_LIMIT_SPECIALIZATION".to_string(),
                    line: Some(3),
                    column: Some(5),
                    severity: None,
                    file: None,
                }],
                &["acceptance"],
                "cases/probe.hew",
            );
            let mut log = String::new();
            (runner.run_check(&case, &mut log), log)
        };
        let (passed, log) = check(3);
        assert!(
            passed,
            "a limitation refuses the program with exit 3: {log}"
        );
        let (passed, log) = check(1);
        assert!(!passed, "exit 1 is wrong for a limitation");
        assert!(log.contains("class=wrong-exit expected=3"), "{log}");
    }

    #[cfg(unix)]
    #[test]
    fn check_case_with_a_wrong_position_fails_the_runner() {
        use std::os::unix::fs::PermissionsExt;
        let directory = manifest_root_with_source("cases/probe.hew");
        let fake_hew = directory.path().join("fake-hew");
        let script = concat!(
            "#!/bin/sh\n",
            "cat <<'JSON'\n",
            "[{",
            r#""code":"E_SELECT_ARM","severity":"error","channel":"user","#,
            r#""source":"hew-types","file":"probe.hew","#,
            r#""span":{"start_line":10,"start_col":9,"end_line":10,"end_col":18,"start_byte":0,"end_byte":0},"#,
            r#""message":"a select needs at least one arm","notes":[],"fixes":[]"#,
            "}]\n",
            "JSON\n",
            "exit 1\n",
        );
        fs::write(&fake_hew, script).unwrap();
        fs::set_permissions(&fake_hew, fs::Permissions::from_mode(0o700)).unwrap();

        let options = Options {
            suite: "acceptance".to_string(),
            cases: Vec::new(),
            kinds: Vec::new(),
            jobs: 1,
            partition: None,
            list: false,
            matching: Vec::new(),
            repeat: 1,
            seed: None,
            noise: None,
            profiles: Profile::ALL.to_vec(),
            alone: false,
            object_cache: None,
            lock_order: None,
            hew_bin: fake_hew,
            timeout_seconds: None,
            compile_timeout_seconds: hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs(),
        };
        let runner = Runner {
            options: &options,
            root: directory.path(),
            run_dir: directory.path(),
            instrumentation: Instrumentation::None,
            batch: None,
        };

        let correct_case = make_case(
            CaseKind::Check,
            vec![ExpectedDiagnostic {
                reason: None,
                code: "E_SELECT_ARM".to_string(),
                line: Some(10),
                column: Some(9),
                severity: None,

                file: None,
            }],
            &["acceptance"],
            "cases/probe.hew",
        );
        assert!(
            runner.run_check(&correct_case, &mut String::new()),
            "a check case whose expectation matches the real diagnostic position must pass"
        );

        let wrong_position_case = make_case(
            CaseKind::Check,
            vec![ExpectedDiagnostic {
                reason: None,
                code: "E_SELECT_ARM".to_string(),
                line: Some(99),
                column: Some(9),
                severity: None,

                file: None,
            }],
            &["acceptance"],
            "cases/probe.hew",
        );
        assert!(
            !runner.run_check(&wrong_position_case, &mut String::new()),
            "a check case naming the wrong position must fail the runner, not pass it"
        );
    }

    #[test]
    fn a_package_case_leaves_its_source_directory_unchanged() {
        let directory = manifest_root_with_source("fixtures/app/main.hew");
        let fixtures = directory.path().join("tests/core-acceptance/fixtures/app");
        fs::write(
            fixtures.join("hew.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\ncards = { path = \"../cards\" }\n",
        )
        .unwrap();
        let dependency = fixtures.with_file_name("cards");
        fs::create_dir_all(&dependency).unwrap();
        fs::write(
            dependency.join("hew.toml"),
            "[package]\nname = \"cards\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        fs::write(dependency.join("cards.hew"), "pub fn one() -> i64 { 1 }\n").unwrap();
        fs::write(
            fixtures.join("main.hew"),
            "import cards;\n\nfn main() {\n    println(cards.one());\n}\n",
        )
        .unwrap();
        let before = tree(directory.path());

        let options = Options {
            suite: "acceptance".to_string(),
            cases: Vec::new(),
            kinds: Vec::new(),
            jobs: 1,
            partition: None,
            list: false,
            matching: Vec::new(),
            repeat: 1,
            seed: None,
            noise: None,
            profiles: Profile::ALL.to_vec(),
            alone: false,
            object_cache: None,
            lock_order: None,
            hew_bin: hew_testutil::ensure_hew_bin_built().unwrap(),
            timeout_seconds: None,
            compile_timeout_seconds: hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs(),
        };
        let run_dir = tempfile::tempdir().unwrap();
        let runner = Runner {
            options: &options,
            root: directory.path(),
            run_dir: run_dir.path(),
            instrumentation: Instrumentation::None,
            batch: None,
        };
        let case = make_case(
            CaseKind::Check,
            Vec::new(),
            &["acceptance"],
            "fixtures/app/main.hew",
        );
        let mut log = String::new();

        assert!(runner.run_case(&case, &mut log), "{log}");
        assert_eq!(tree(directory.path()), before);
    }

    /// Every path under `root`, with the contents of each file.
    fn tree(root: &Path) -> BTreeMap<PathBuf, Option<Vec<u8>>> {
        let mut entries = BTreeMap::new();
        let mut pending = vec![root.to_path_buf()];
        while let Some(directory) = pending.pop() {
            for entry in fs::read_dir(directory).unwrap() {
                let path = entry.unwrap().path();
                if path.is_dir() {
                    pending.push(path.clone());
                    entries.insert(path, None);
                } else {
                    let contents = fs::read(&path).unwrap();
                    entries.insert(path, Some(contents));
                }
            }
        }
        entries
    }

    // -----------------------------------------------------------------
    // Engines, workers and reports
    // -----------------------------------------------------------------

    fn engine_case(extra: &str) -> Case {
        let text = format!(
            "[[case]]\nid = \"engine-case\"\nintent = \"engines\"\nsource = \"cases/case.hew\"\n\
             suites = [\"acceptance\"]\ntimeout_seconds = 5\n{extra}\n"
        );
        let mut manifest: Manifest = toml::from_str(&text).expect("engine case parses");
        manifest.cases.remove(0)
    }

    fn run_expectation() -> &'static str {
        "[case.expected]\nstdout = \"\"\nexit = 0\n"
    }

    #[test]
    fn a_case_without_engines_runs_once_under_its_environment() {
        let case = engine_case(&format!(
            "[case.env]\nHEW_WORKERS = \"4\"\n{}",
            "[case.expected]\nstdout = \"\"\nexit = 0"
        ));
        assert_eq!(
            case.rows(),
            vec![Row {
                driver: false,
                workers: Some("4".into()),
                schedule: None,
                noise: None,
            }]
        );
        let driver = engine_case(&format!(
            "[case.env]\nHEW_DETERMINISTIC = \"schedule=fifo\"\n{}",
            "[case.expected]\nstdout = \"\"\nexit = 0"
        ));
        assert_eq!(driver.rows().len(), 1);
        assert!(driver.rows()[0].driver);
    }

    #[test]
    fn engines_expand_to_one_row_per_worker_count_and_one_driver_row() {
        let case = engine_case(&format!(
            "engines = [\"driver\", \"threads\", \"wasi\", \"vm\"]\nworkers = [1, 2]\n\
             deterministic = \"schedule=random,seed=1\"\n{}",
            run_expectation()
        ));
        assert_eq!(
            case.rows(),
            vec![
                Row {
                    driver: false,
                    workers: Some("1".into()),
                    schedule: None,
                    noise: None,
                },
                Row {
                    driver: false,
                    workers: Some("2".into()),
                    schedule: None,
                    noise: None,
                },
                Row {
                    driver: true,
                    workers: None,
                    schedule: Some("schedule=random,seed=1".into()),
                    noise: None,
                },
            ]
        );
        validate_engines(&case).unwrap();
        let default = engine_case(&format!("engines = [\"threads\"]\n{}", run_expectation()));
        assert_eq!(default.rows().len(), 1);
        assert_eq!(default.rows()[0].workers, None);
    }

    #[test]
    fn engines_refuse_what_the_runner_owns_or_cannot_run() {
        for (extra, refusal) in [
            (
                "engines = [\"threads\", \"vm\", \"driver\"]\nvm_live = true\n",
                "requires vm without driver for vm_live",
            ),
            (
                "engines = [\"threads\"]\nvm_step_budget = 64\n",
                "vm_step_budget without the vm engine",
            ),
            (
                "engines = [\"threads\"]\n[case.env]\nHEW_WORKERS = \"1\"\n",
                "HEW_WORKERS",
            ),
            (
                "engines = [\"driver\"]\n[case.env]\nHEW_DETERMINISTIC = \"\"\n",
                "HEW_DETERMINISTIC",
            ),
            (
                "engines = [\"driver\"]\nworkers = [1]\n",
                "workers without the threads",
            ),
            (
                "engines = [\"threads\"]\ndeterministic = \"x\"\n",
                "deterministic without the driver",
            ),
            ("engines = [\"wasi\", \"vm\"]\n", "threads or the driver"),
            ("engines = [\"threads\", \"threads\"]\n", "twice"),
            (
                "engines = [\"threads\"]\nworkers = [2, 2]\n",
                "worker count",
            ),
            ("workers = [1]\n", "without engines"),
            ("[case.expected]\nreports = \"\"\n", "without engines"),
        ] {
            let case = engine_case(extra);
            let error = validate_engines(&case).expect_err(extra);
            assert!(error.contains(refusal), "{extra}: {error}");
        }
    }

    #[test]
    fn a_run_compares_the_one_report() {
        let directory = tempfile::tempdir().unwrap();
        let options = Options {
            suite: "acceptance".into(),
            cases: Vec::new(),
            kinds: Vec::new(),
            jobs: 1,
            partition: None,
            list: false,
            matching: Vec::new(),
            repeat: 1,
            seed: None,
            noise: None,
            profiles: Profile::ALL.to_vec(),
            alone: false,
            object_cache: None,
            lock_order: None,
            hew_bin: directory.path().join("hew"),
            timeout_seconds: None,
            compile_timeout_seconds: hew_testutil::DEFAULT_COMPILE_TIMEOUT.as_secs(),
        };
        let runner = Runner {
            options: &options,
            root: directory.path(),
            run_dir: directory.path(),
            instrumentation: Instrumentation::None,
            batch: None,
        };
        let mut case = engine_case(&format!(
            "engines = [\"threads\", \"driver\"]\n{}",
            run_expectation()
        ));
        case.expected.reports = Some("hew: main \n".to_string());
        let check =
            |stderr: &str| runner.report_run(&case, "label", 0, "", stderr, &mut String::new());
        assert!(check("hew: main \n"));
        assert!(!check("hew: main  threaded\n"));
        assert!(!check(""));
    }
}
