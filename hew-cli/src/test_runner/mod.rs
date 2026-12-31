//! Test runner for the Hew programming language.
//!
//! Discovers `#[test]` functions in `.hew` source files, compiles each as an
//! isolated program via the native compilation pipeline, and reports results
//! with coloured output.

pub mod bench;
mod coverage;
pub mod discovery;
mod doc_examples;
pub use hew_test_runner::output;
pub mod runner;
pub mod vm;

use rustc_hash::FxHashSet as HashSet;
use std::path::{Path, PathBuf};

use hew_test_runner::{test_identity, test_selector, TestPartition};

fn parse_partition_argument(value: Option<&str>) -> Option<TestPartition> {
    value
        .map(TestPartition::parse)
        .transpose()
        .unwrap_or_else(|error| {
            crate::failure::exit(crate::failure::Kind::Usage, error);
        })
}

fn output_test_list(tests: &[discovery::TestCase], root: &Path, format: output::OutputFormat) {
    let mut identities: Vec<_> = tests
        .iter()
        .map(|test| {
            (
                test_identity(test, root),
                test_selector(test),
                test.ignored,
                test.ignore_reason.clone(),
            )
        })
        .collect();
    identities.sort();
    for (identity, selector, ignored, ignore_reason) in identities {
        if format == output::OutputFormat::Json {
            println!(
                "{}",
                output::discovered(&identity, &selector, ignored, ignore_reason.as_deref())
            );
        } else {
            match ignore_reason {
                Some(reason) => println!("{identity} (ignored: {reason})"),
                None if ignored => println!("{identity} (ignored)"),
                None => println!("{identity}"),
            }
        }
    }
}

fn requested_test_paths(
    args: &crate::args::TestArgs,
    format: output::OutputFormat,
) -> (Vec<String>, Vec<Option<String>>) {
    let paths = if args.rerun_failed {
        let path = Path::new(".hew/test-runs/last.json");
        let bytes = std::fs::read(path).unwrap_or_else(|error| {
            crate::failure::exit(
                crate::failure::Kind::File,
                format!("cannot read {}: {error}", path.display()),
            );
        });
        let failures: Vec<String> = serde_json::from_slice(&bytes).unwrap_or_else(|error| {
            crate::failure::exit(
                crate::failure::Kind::File,
                format!("invalid {}: {error}", path.display()),
            );
        });
        if failures.is_empty() {
            if format == output::OutputFormat::Text {
                println!("No failed tests to rerun.");
            } else {
                output::output_results(
                    &runner::TestSummary::default(),
                    false,
                    format,
                    Path::new("."),
                );
            }
            std::process::exit(0);
        }
        failures.into_iter().map(PathBuf::from).collect()
    } else {
        let members = args
            .members
            .select(args.paths.first().map(PathBuf::as_path))
            .unwrap_or_else(|failure| crate::failure::exit_with(&failure));
        match members {
            Some(members) => members,
            None if args.paths.is_empty() => vec![PathBuf::from(".")],
            None => args.paths.clone(),
        }
    };
    let (paths, names): (Vec<_>, Vec<_>) = paths
        .into_iter()
        .map(|path| hew_test_runner::split_selector(path, args.doc || args.rerun_failed))
        .unzip();
    let paths = canonicalize_test_paths(&paths).unwrap_or_else(|error| {
        crate::failure::exit(crate::failure::Kind::Usage, error);
    });
    (paths, names)
}

/// Install what the tests at or below `path` need: the dependencies of the
/// package around it and of every workspace member below it.
fn prepare_tests(
    path: &Path,
    dependencies: hew_pkg::cli::DependencyPolicy,
) -> Result<(), crate::failure::Failure> {
    crate::package::prepare(Some(path), Some(dependencies))?;
    if !path.is_dir() {
        return Ok(());
    }
    let Some(root) = hew_pkg::workspace::find_root(path) else {
        return Ok(());
    };
    let members = match hew_pkg::workspace::load(&root) {
        Ok(workspace) => workspace.members,
        // Tests elsewhere in a tree do not depend on a workspace above them.
        Err(_) if !root.starts_with(path) => return Ok(()),
        Err(error) => {
            return Err(crate::failure::Failure::new(
                crate::failure::Kind::Manifest,
                error,
            ))
        }
    };
    let path = path.canonicalize().unwrap_or_else(|_| path.to_path_buf());
    for member in members {
        if member.dir != path && member.dir.starts_with(&path) {
            crate::package::prepare(Some(&member.dir), Some(dependencies))?;
        }
    }
    Ok(())
}

pub fn cmd_test(args: &crate::args::TestArgs) {
    cmd_entries(args, None);
}

#[allow(
    clippy::too_many_lines,
    reason = "test discovery, parse-failure handling, partitioning, and stable output form one fail-closed CLI transaction"
)]
fn cmd_entries(args: &crate::args::TestArgs, benchmark: Option<&crate::args::BenchArgs>) {
    use std::io::IsTerminal as _;
    if args.watch {
        crate::watch::cmd_test_watch(args);
        return;
    }
    let filter = args.filter.as_deref();
    let partition = parse_partition_argument(args.partition.as_deref());
    let use_color = match args.color {
        Some(crate::args::TestColour::Always) => true,
        Some(crate::args::TestColour::Never) => false,
        None => std::io::stdout().is_terminal() && std::env::var_os("NO_COLOR").is_none(),
    };
    let include_ignored = args.include_ignored || args.ignored;
    let format = match args.format {
        crate::args::TestFormat::Text => output::OutputFormat::Text,
        crate::args::TestFormat::Json => output::OutputFormat::Json,
        crate::args::TestFormat::Junit => output::OutputFormat::Junit,
    };
    if args.no_capture && format != output::OutputFormat::Text {
        crate::failure::exit(
            crate::failure::Kind::Usage,
            "--no-capture requires --format text",
        );
    }
    let timeout = crate::util::parse_timeout(&args.timeout).unwrap_or_else(|e| {
        crate::failure::exit(crate::failure::Kind::Usage, e);
    });
    if let Some(directory) = &args.trace {
        std::fs::create_dir_all(directory).unwrap_or_else(|error| {
            crate::failure::exit(
                crate::failure::Kind::File,
                format!(
                    "cannot create trace directory {}: {error}",
                    directory.display()
                ),
            );
        });
    }
    let (paths, selected_names) = requested_test_paths(args, format);
    for path in &paths {
        prepare_tests(Path::new(path), args.dependencies)
            .unwrap_or_else(|error| crate::failure::exit_with(&error));
    }

    // Before the first temporary directory, so none outlives an interrupt.
    let interrupts = crate::process::BuildInterrupts::arm_for_tests().watch_owned();
    let rerun_docs = args.rerun_failed
        && selected_names
            .iter()
            .flatten()
            .any(|name| name.starts_with("doc("));
    let doc_sources = (args.doc || rerun_docs).then(|| {
        doc_examples::prepare(&paths).unwrap_or_else(|error| {
            crate::failure::exit(crate::failure::Kind::Command, error);
        })
    });

    let mut all_tests = Vec::new();
    let mut discovered_files = 0usize;
    let mut had_parse_errors = false;
    let mut seen_files = HashSet::default();
    let discovery = discovery::Discovery::default();
    let mut files = Vec::new();
    for path in &paths {
        if Path::new(path).extension().is_some_and(|ext| ext == "md") {
            continue;
        }
        let found = if Path::new(path).is_file() {
            vec![path.clone()]
        } else {
            discovery::discover_test_files(path)
                .unwrap_or_else(|error| crate::failure::exit(crate::failure::Kind::Command, error))
        };
        files.extend(
            found
                .into_iter()
                .filter(|file| seen_files.insert(file.clone())),
        );
    }
    for discovered in discovery.files(&files, benchmark.is_some(), requested_jobs(args.jobs)) {
        match discovered {
            Ok(discovered) => {
                discovered_files += 1;
                had_parse_errors |= handle_discovered_file(&discovered);
                all_tests.extend(discovered.tests);
            }
            Err(error) => {
                had_parse_errors = true;
                report_undiscovered(error);
            }
        }
    }

    if let Some(doc_sources) = &doc_sources {
        discovered_files += doc_sources.tests.len();
        all_tests.extend(doc_sources.tests.iter().cloned());
    }

    if had_parse_errors {
        finish(1);
    }

    if discovered_files == 0 {
        eprintln!("No test files found.");
        finish(i32::from(!args.allow_empty));
    }

    if all_tests.is_empty() {
        eprintln!("No test functions found.");
        finish(i32::from(!args.allow_empty));
    }

    let root = std::env::current_dir()
        .and_then(|path| path.canonicalize())
        .unwrap_or_else(|_| PathBuf::from("."));
    if let Err(message) = hew_test_runner::select(
        &mut all_tests,
        &root,
        &paths,
        &selected_names,
        args.ignored,
        partition,
        filter,
    ) {
        eprintln!("{message}");
        finish(i32::from(!args.allow_empty));
    }

    if args.no_capture
        && all_tests.iter().any(|test| {
            test.doc
                .as_ref()
                .is_some_and(|doc| doc.expected_stdout.is_some())
        })
    {
        crate::failure::exit(
            crate::failure::Kind::Usage,
            "--no-capture cannot verify a documentation Output block",
        );
    }

    if args.list {
        output_test_list(&all_tests, &root, format);
        return;
    }

    let cwd = root.clone();
    let project_dir = find_project_dir(&cwd).unwrap_or_else(|| cwd.clone());
    let compile_paths =
        (args.engine == crate::args::TestEngine::Native).then(resolve_compile_paths);
    let vm_runner = (args.engine == crate::args::TestEngine::Vm).then(|| {
        vm::resolve_runner(&project_dir).unwrap_or_else(|error| {
            crate::failure::exit(crate::failure::Kind::Toolchain, error);
        })
    });

    if benchmark.is_none() {
        output::run_started(all_tests.len(), format);
    }
    let output_gate = std::sync::Mutex::new(());
    let emit = |event| {
        let _guard = output_gate
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // An interrupt is ending the run: what it cut short did not fail.
        if crate::process::pending_build_interrupt().is_some() {
            return;
        }
        output::output_event(event, format, &root, use_color, args.show_output);
    };
    let coverage = args.coverage.then(coverage::Coverage::default);
    let summary = runner::run_tests(
        &all_tests,
        runner::TestRunOptions {
            include_ignored,
            compile_paths: compile_paths.as_ref(),
            sources: Some(&discovery.sources),
            engine: args.engine,
            vm_runner: vm_runner.as_deref(),
            step_budget: args.step_budget,
            capture: !args.no_capture,
            trace_dir: args.trace.as_deref(),
            timeout,
            jobs: if args.no_capture {
                1
            } else {
                requested_jobs(args.jobs)
            },
            schedules: runner::ScheduleOptions {
                schedule: match args.schedule {
                    crate::args::TestSchedule::Fifo => runner::Schedule::Fifo,
                    crate::args::TestSchedule::Random => runner::Schedule::Random,
                },
                seed: args.seed,
                explore: args.schedules,
            },
            root: &root,
            on_event: if benchmark.is_none() {
                Some(&emit)
            } else {
                None
            },
            coverage: coverage.as_ref(),
            cases: args.cases.get(),
            opt_level: hew_codegen_rs::OptLevel::from_cli_str(&args.opt_level)
                .expect("the argument parser admits only known levels"),
        },
    );
    drop(interrupts);
    if let Some(coverage) = coverage {
        let path = root.join(".hew/coverage/lcov.info");
        if let Err(error) = coverage.write(&path) {
            crate::failure::exit(
                crate::failure::Kind::File,
                format!("cannot write source coverage: {error}"),
            );
        }
        if format == output::OutputFormat::Json {
            println!("{}", serde_json::json!({"event": "coverage", "path": path}));
        } else {
            eprintln!("Coverage: {}", path.display());
        }
    }
    if let Some(benchmark) = benchmark {
        if let Err(error) = bench::report(&summary, benchmark, &root) {
            crate::failure::exit(crate::failure::Kind::File, error);
        }
        if summary.failed > 0 {
            finish(1);
        }
        return;
    }
    if let Err(error) = save_failed_tests(&summary, &all_tests, &root) {
        eprintln!("Warning: cannot save failed test identities: {error}");
    }
    output::output_results(&summary, use_color, format, &root);

    if summary.failed > 0 {
        finish(1);
    }
}

/// End the command with `code`, removing the temporary directories that a
/// plain exit would leave behind.
fn finish(code: i32) -> ! {
    crate::owned_temp::remove_for_exit();
    std::process::exit(code)
}

fn save_failed_tests(
    summary: &runner::TestSummary,
    tests: &[discovery::TestCase],
    root: &Path,
) -> Result<(), String> {
    let mut failures = summary
        .results
        .iter()
        .filter(|result| matches!(result.outcome, runner::TestOutcome::Failed(_)))
        .map(|result| test_identity(&result.test, root))
        .collect::<Vec<_>>();
    for failure in &summary.compile_failures {
        let doc_failures = tests
            .iter()
            .filter(|test| {
                test.doc.as_ref().is_some_and(|doc| {
                    doc.origin == failure.file && failure.tests.contains(&doc.identity)
                })
            })
            .collect::<Vec<_>>();
        if !doc_failures.is_empty() {
            failures.extend(doc_failures.into_iter().map(test_selector));
            continue;
        }
        let relative = Path::new(&failure.file)
            .strip_prefix(root)
            .unwrap_or_else(|_| Path::new(&failure.file));
        failures.extend(
            failure
                .tests
                .iter()
                .map(|name| format!("{}::{name}", relative.display())),
        );
    }
    let dir = root.join(".hew/test-runs");
    std::fs::create_dir_all(&dir).map_err(|error| error.to_string())?;
    let bytes = serde_json::to_vec(&failures).map_err(|error| error.to_string())?;
    std::fs::write(dir.join("last.json"), bytes).map_err(|error| error.to_string())
}

fn requested_jobs(jobs: Option<std::num::NonZeroUsize>) -> usize {
    jobs.map_or_else(runner::default_jobs, std::num::NonZeroUsize::get)
}

fn find_project_dir(start_dir: &Path) -> Option<PathBuf> {
    start_dir
        .ancestors()
        .find(|dir| dir.join("hew.toml").is_file())
        .map(Path::to_path_buf)
}

fn resolve_compile_paths() -> runner::TestCompilePaths {
    runner::TestCompilePaths::resolve().unwrap_or_else(|error| {
        crate::failure::exit(
            crate::failure::Kind::Toolchain,
            format!("cannot prepare in-process test compilation: {error}"),
        );
    })
}

fn canonicalize_test_paths(paths: &[PathBuf]) -> Result<Vec<String>, String> {
    paths
        .iter()
        .map(|path| {
            if !path.exists() {
                return Err(format!("path not found: {}", path.display()));
            }
            path.canonicalize()
                .map_err(|error| format!("cannot canonicalize {}: {error}", path.display()))
                .map(|path| path.display().to_string())
        })
        .collect()
}

fn report_undiscovered(error: discovery::DiscoveryError) {
    if error.diagnostics.is_empty() {
        crate::failure::report(&crate::failure::Failure::new(
            crate::failure::Kind::Command,
            error.message,
        ));
    } else {
        crate::compile::render_frontend_diagnostics(&error.diagnostics);
    }
}

fn handle_discovered_file(file: &discovery::DiscoveredTestFile) -> bool {
    let mut had_errors = false;
    for error in &file.parse_errors {
        let hints: Vec<String> = error.hint.iter().cloned().collect();
        match error.severity {
            hew_parser::Severity::Warning => crate::diagnostic::render_warning(
                &file.source,
                &file.path,
                &error.span,
                &error.message,
                &[],
                &hints,
            ),
            hew_parser::Severity::Error => {
                had_errors = true;
                crate::diagnostic::render_diagnostic(
                    &file.source,
                    &file.path,
                    &error.span,
                    &error.message,
                    &[],
                    &hints,
                );
            }
        }
    }
    had_errors
}
