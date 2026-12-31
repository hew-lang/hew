//! Discover `#[test]` functions in Hew source files.

use hew_parser::ast::Program;
use hew_types::{DeclarationKind, DeclarationOccurrence};
use rustc_hash::FxHashMap as HashMap;
use std::path::{Path, PathBuf};

/// A discovered test case.
#[derive(Debug, Clone)]
pub struct TestCase {
    /// Test function name.
    pub name: String,
    /// Source file path.
    pub file: String,
    /// Entry shared by tests compiled in one directory module.
    pub module_entry: Option<PathBuf>,
    /// Exact source declaration selected for process entry.
    pub occurrence: DeclarationOccurrence,
    /// Whether the test has `#[ignore]`.
    pub ignored: bool,
    /// Optional reason attached to `#[ignore]`.
    pub ignore_reason: Option<String>,
    /// Whether the test has `#[should_panic]`.
    pub should_panic: bool,
    /// Optional text that the expected fault must contain.
    pub should_panic_message: Option<String>,
    /// Per-test timeout override from `#[timeout(D)]`.
    pub timeout_ns: Option<i64>,
    /// Whether the test must run exclusively with other serial tests.
    pub serial: bool,
    /// Where the test runs: the deterministic driver, or host threads and the
    /// host clock for a `#[real_time]` test.
    pub clock: TestClock,
    /// Original source identity and output contract for an executable doc fence.
    pub doc: Option<DocTest>,
}

/// The authored document and execution contract of one documentation fence.
#[derive(Debug, Clone)]
pub struct DocTest {
    pub identity: String,
    pub selector: String,
    pub origin: String,
    pub documents: hew_compile::SourceSet,
    pub project_dir: std::path::PathBuf,
    pub expected_stdout: Option<String>,
    pub no_run: bool,
    pub parse_error: Option<String>,
}

/// The runtime a test executes on.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TestClock {
    /// The single-thread driver with a seeded schedule and a virtual clock.
    Deterministic,
    /// The threaded scheduler and the host clock (`#[real_time]`).
    RealTime,
}

pub fn discover_entries(program: &Program, file: &str, benchmark: bool) -> Vec<TestCase> {
    discover_module_entries(program, file, benchmark, None)
}

fn discover_module_entries(
    program: &Program,
    file: &str,
    benchmark: bool,
    owner: Option<&hew_parser::module::Module>,
) -> Vec<TestCase> {
    let mut tests = Vec::new();
    let declarations = if benchmark {
        hew_analysis::test_discovery::discover_benchmarks(program)
    } else {
        hew_analysis::test_discovery::discover_tests(program)
    };
    for declaration in declarations {
        let source = owner.and_then(|module| {
            program
                .module_graph
                .as_ref()?
                .item_source(&module.id, declaration.item_ordinal)
        });
        let module_entry = owner
            .filter(|module| module.source_paths.len() > 1)
            .and_then(|module| module.source_paths.first())
            .cloned();
        tests.push(TestCase {
            name: declaration.name,
            file: source.map_or_else(|| file.to_string(), |path| path.display().to_string()),
            occurrence: if module_entry.is_some() {
                DeclarationOccurrence::test_item(&declaration.span, declaration.item_ordinal)
            } else {
                DeclarationOccurrence::new_with_synthetic_ordinal(
                    None,
                    &declaration.span,
                    declaration.item_ordinal,
                    DeclarationKind::Function,
                    0,
                )
            },
            module_entry,
            ignored: declaration.ignored,
            ignore_reason: declaration.ignore_reason,
            should_panic: declaration.should_panic,
            should_panic_message: declaration.should_panic_message,
            timeout_ns: declaration.timeout_ns,
            serial: declaration.serial,
            clock: if declaration.real_time {
                TestClock::RealTime
            } else {
                TestClock::Deterministic
            },
            doc: None,
        });
    }
    tests
}

pub fn entries(
    program: &mut Program,
    path: &str,
    file: &Path,
    benchmark: bool,
    options: &hew_compile::FrontendOptions,
) -> HashMap<PathBuf, Vec<TestCase>> {
    let owner = hew_compile::test_module(program, file, options).map(|module| module.id.clone());
    if let Some(owner) = owner {
        let mut module = program
            .module_graph
            .as_mut()
            .expect("resolved module graph")
            .modules
            .remove(&owner)
            .expect("resolved test module");
        program.items = std::sync::Arc::unwrap_or_clone(std::mem::take(&mut module.items));
        let mut found = module
            .source_paths
            .iter()
            .map(|path| (path.clone(), Vec::new()))
            .collect::<HashMap<_, _>>();
        for test in discover_module_entries(program, path, benchmark, Some(&module)) {
            found
                .entry(PathBuf::from(&test.file))
                .or_default()
                .push(test);
        }
        found
    } else {
        HashMap::from_iter([(file.to_owned(), discover_entries(program, path, benchmark))])
    }
}

/// A real-time entry still needs a dispatcher slot, but admits host operations.
pub fn selections(tests: &[&TestCase]) -> (Vec<DeclarationOccurrence>, hew_compile::HostAdmission) {
    let entries = tests.iter().map(|t| t.occurrence).collect();
    let scheduled = tests
        .iter()
        .filter(|t| t.clock == TestClock::Deterministic)
        .map(|t| t.occurrence)
        .collect();
    (entries, hew_compile::HostAdmission::Tests(scheduled))
}

impl TestCase {
    pub fn skipped(&self, include_ignored: bool) -> bool {
        self.ignored && !include_ignored
    }
}
