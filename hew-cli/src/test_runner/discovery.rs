//! Discover `#[test]` functions in Hew source files.

use hew_parser::ast::Program;
use hew_parser::ParseError;
#[cfg(test)]
use hew_parser::Severity;
use hew_types::{DeclarationKind, DeclarationOccurrence};
use rustc_hash::FxHashMap as HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Mutex, PoisonError};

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

/// The result of inspecting a single source file for tests.
#[derive(Debug)]
pub struct DiscoveredTestFile {
    /// Source file path.
    pub path: String,
    /// Source contents.
    pub source: String,
    /// Discovered `#[test]` functions.
    pub tests: Vec<TestCase>,
    /// Parser diagnostics found while reading the file.
    pub parse_errors: Vec<ParseError>,
}

impl DiscoveredTestFile {
    /// Whether the file has any parser errors that should fail the test run.
    #[must_use]
    #[cfg(test)]
    pub fn has_parse_errors(&self) -> bool {
        self.parse_errors
            .iter()
            .any(|error| error.severity == Severity::Error)
    }
}

pub(super) fn discover_entries(program: &Program, file: &str, benchmark: bool) -> Vec<TestCase> {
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

/// Why the tests of one file are unknown.
#[derive(Debug)]
pub struct DiscoveryError {
    pub message: String,
    /// What the compiler found, which says more than the message.
    pub diagnostics: Vec<hew_compile::FrontendDiagnostic>,
}

impl From<String> for DiscoveryError {
    fn from(message: String) -> Self {
        Self {
            message,
            diagnostics: Vec::new(),
        }
    }
}

/// Parse a source file and discover tests.
///
/// # Errors
///
/// Returns an error if the file cannot be read or its imports fail.
#[cfg(test)]
pub fn discover_tests_in_file(path: &str) -> Result<DiscoveredTestFile, DiscoveryError> {
    Discovery::default().file(path, false)
}

/// What the files of one request share. Files that belong to one module find
/// each other's tests.
#[derive(Default)]
pub(super) struct Discovery {
    peers: Mutex<HashMap<PathBuf, Vec<TestCase>>>,
    pub(super) sources: hew_compile::SharedSources,
}

impl Discovery {
    /// The tests of each file, in the order of `files`.
    pub(super) fn files(
        &self,
        files: &[String],
        benchmark: bool,
        jobs: usize,
    ) -> Vec<Result<DiscoveredTestFile, DiscoveryError>> {
        let next = AtomicUsize::new(0);
        let work = || {
            let mut found = Vec::new();
            loop {
                let index = next.fetch_add(1, Ordering::Relaxed);
                let Some(file) = files.get(index) else {
                    return found;
                };
                found.push((index, self.file(file, benchmark)));
            }
        };
        let mut found = std::thread::scope(|scope| {
            let workers = (0..jobs.min(files.len()))
                .map(|index| {
                    std::thread::Builder::new()
                        .name(format!("hew-test-discovery-{index}"))
                        .stack_size(crate::COMPILER_STACK_SIZE)
                        .spawn_scoped(scope, work)
                        .expect("start a test discovery thread")
                })
                .collect::<Vec<_>>();
            workers
                .into_iter()
                .flat_map(|worker| {
                    worker
                        .join()
                        .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
                })
                .collect::<Vec<_>>()
        });
        found.sort_unstable_by_key(|(index, _)| *index);
        found.into_iter().map(|(_, found)| found).collect()
    }

    pub(super) fn file(
        &self,
        path: &str,
        benchmark: bool,
    ) -> Result<DiscoveredTestFile, DiscoveryError> {
        let source =
            std::fs::read_to_string(path).map_err(|e| format!("cannot read {path}: {e}"))?;
        let mut options = hew_compile::FrontendOptions::default();
        options.documents.insert(path, source.clone());
        self.source(path, source, benchmark, options)
    }

    pub(super) fn source(
        &self,
        path: &str,
        source: String,
        benchmark: bool,
        mut options: hew_compile::FrontendOptions,
    ) -> Result<DiscoveredTestFile, DiscoveryError> {
        let file = Path::new(path)
            .canonicalize()
            .map_err(|err| err.to_string())?;
        let known = self
            .peers
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(&file)
            .cloned();
        if let Some(tests) = known {
            return Ok(DiscoveredTestFile {
                path: path.to_string(),
                tests,
                source,
                parse_errors: Vec::new(),
            });
        }
        options.no_typecheck = true;
        options.documents.share(&self.sources);
        options.share_std();
        let state = hew_compile::run_document_frontend(path, &options);
        let (mut program, parse_errors) = match state.stopped {
            None => (state.program, Vec::new()),
            Some(failure) => {
                let parsed = hew_parser::parse(&source);
                if parsed.errors.is_empty() {
                    return Err(DiscoveryError {
                        message: failure.message,
                        diagnostics: failure.diagnostics,
                    });
                }
                (parsed.program, parsed.errors)
            }
        };
        let tests = self.entries(&mut program, path, &file, benchmark, &options);
        Ok(DiscoveredTestFile {
            path: path.to_string(),
            tests,
            source,
            parse_errors,
        })
    }

    /// The entry of a documentation example. An example that stops before
    /// its declarations are known has none. Running it reports the error.
    pub(super) fn example(
        &self,
        path: &str,
        mut options: hew_compile::FrontendOptions,
    ) -> Vec<TestCase> {
        let Ok(file) = Path::new(path).canonicalize() else {
            return Vec::new();
        };
        options.no_typecheck = true;
        options.share_std();
        let mut state = hew_compile::run_document_frontend(path, &options);
        if state.stopped.is_some() {
            return Vec::new();
        }
        self.entries(&mut state.program, path, &file, false, &options)
    }

    fn entries(
        &self,
        program: &mut Program,
        path: &str,
        file: &Path,
        benchmark: bool,
        options: &hew_compile::FrontendOptions,
    ) -> Vec<TestCase> {
        let owner =
            hew_compile::test_module(program, file, options).map(|module| module.id.clone());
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
            let own = found.get(file).cloned().unwrap_or_default();
            self.peers
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .extend(found);
            own
        } else {
            discover_entries(program, path, benchmark)
        }
    }
}

/// Recursively discover Hew sources so inline tests are never missed. A
/// package nested in another has its own dependencies and tests, so its files
/// count only from its own directory or from a workspace that lists it.
///
/// # Errors
///
/// Returns an error string if directory traversal fails.
pub fn discover_test_files(dir: &str) -> Result<Vec<String>, String> {
    let directory = Path::new(dir);
    let packages = hew_pkg::project::packages_at(directory).map_err(|error| error.to_string())?;
    let belongs = |file: &Path| {
        packages.is_empty()
            || file
                .parent()
                .and_then(|parent| parent.canonicalize().ok())
                .and_then(|parent| hew_pkg::project::find_package_root(&parent))
                .is_some_and(|package| packages.contains(&package))
    };
    hew_analysis::test_discovery::source_files(directory)
        .map(|files| {
            files
                .iter()
                .filter(|file| belongs(file))
                .map(|path| path.display().to_string())
                .collect()
        })
        .map_err(|error| format!("cannot scan {dir}: {error}"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use tempfile::tempdir;

    #[test]
    fn discover_test_functions() {
        let source = r"
fn helper() -> i32 { 42 }

#[test]
fn test_basic() {
    assert(true);
}

#[test]
#[ignore]
fn test_ignored() {
    assert(false);
}

#[test]
#[should_panic]
fn test_panic() {
    assert(false);
}
";
        let result = hew_parser::parse(source);
        let tests = discover_entries(&result.program, "test.hew", false);
        assert_eq!(tests.len(), 3);

        assert_eq!(tests[0].name, "test_basic");
        assert!(!tests[0].ignored);
        assert!(!tests[0].should_panic);
        assert!(!tests[0].serial);

        assert_eq!(tests[1].name, "test_ignored");
        assert!(tests[1].ignored);

        assert_eq!(tests[2].name, "test_panic");
        assert!(tests[2].should_panic);
    }

    #[test]
    fn discover_serial_test() {
        let source = "#[test]\n#[serial]\nfn touches_shared_state() {}\n";
        let result = hew_parser::parse(source);
        let tests = discover_entries(&result.program, "test.hew", false);

        assert_eq!(tests.len(), 1);
        assert!(tests[0].serial);
    }

    #[test]
    fn no_tests_in_plain_program() {
        let source = "fn main() -> i32 { 0 }";
        let result = hew_parser::parse(source);
        let tests = discover_entries(&result.program, "main.hew", false);
        assert!(tests.is_empty());
    }

    #[test]
    fn discover_test_files_finds_inline_tests_in_all_sources() {
        let dir = tempdir().unwrap();
        std::fs::write(
            dir.path().join("alpha_test.hew"),
            "#[test]\nfn alpha() { assert(true); }\n",
        )
        .unwrap();
        std::fs::create_dir_all(dir.path().join("nested")).unwrap();
        std::fs::write(
            dir.path().join("nested").join("beta_test.hew"),
            "#[test]\nfn beta() { assert(true); }\n",
        )
        .unwrap();
        std::fs::create_dir_all(dir.path().join("tests")).unwrap();
        std::fs::write(
            dir.path().join("tests").join("gamma.hew"),
            "#[test]\nfn gamma() { assert(true); }\n",
        )
        .unwrap();
        std::fs::write(
            dir.path().join("tests").join("helper.hew"),
            "fn helper() {}\n",
        )
        .unwrap();
        std::fs::write(dir.path().join("plain.hew"), "fn helper() {}\n").unwrap();

        let mut files = discover_test_files(dir.path().to_str().unwrap()).unwrap();
        files.sort();

        assert_eq!(
            files,
            vec![
                dir.path().join("alpha_test.hew").display().to_string(),
                dir.path()
                    .join("nested")
                    .join("beta_test.hew")
                    .display()
                    .to_string(),
                dir.path().join("plain.hew").display().to_string(),
                dir.path()
                    .join("tests")
                    .join("gamma.hew")
                    .display()
                    .to_string(),
                dir.path()
                    .join("tests")
                    .join("helper.hew")
                    .display()
                    .to_string(),
            ]
        );
    }

    #[test]
    fn discover_tests_in_file_preserves_parse_errors() {
        let dir = tempdir().unwrap();
        let file = dir.path().join("broken_test.hew");
        std::fs::write(&file, "#[test]\nfn broken( {\n    assert(true);\n}\n").unwrap();

        let discovered = discover_tests_in_file(file.to_str().unwrap()).unwrap();

        assert!(discovered.tests.is_empty());
        assert!(discovered.has_parse_errors());
        assert!(!discovered.parse_errors.is_empty());
    }
}
