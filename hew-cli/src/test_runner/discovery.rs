//! Discover `#[test]` functions in Hew source files.

use hew_parser::ast::Program;
use hew_parser::ParseError;
#[cfg(test)]
use hew_parser::Severity;
use hew_types::{DeclarationKind, DeclarationOccurrence};
use std::path::Path;

/// A discovered test case.
#[derive(Debug, Clone)]
pub struct TestCase {
    /// Test function name.
    pub name: String,
    /// Source file path.
    pub file: String,
    /// Exact source declaration selected for process entry.
    pub occurrence: DeclarationOccurrence,
    /// Canonical production peer matched to this test root.
    pub companion: Option<String>,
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

/// Metadata retained while a doc fence runs from a generated source file.
#[derive(Debug, Clone)]
pub struct DocTest {
    pub identity: String,
    pub selector: String,
    pub origin: String,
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

fn test_companion(path: &std::path::Path) -> Option<std::path::PathBuf> {
    hew_compile::module_membership(path, &hew_compile::FrontendOptions::default()).and_then(
        |membership| {
            membership
                .test_companion(&path.canonicalize().ok()?)
                .map(std::path::Path::to_path_buf)
        },
    )
}

fn discover_entries(program: &Program, file: &str, benchmark: bool) -> Vec<TestCase> {
    let mut tests = Vec::new();
    let companion =
        test_companion(std::path::Path::new(file)).map(|companion| companion.display().to_string());
    let declarations = if benchmark {
        hew_analysis::test_discovery::discover_benchmarks(program)
    } else {
        hew_analysis::test_discovery::discover_tests(program)
    };
    for declaration in declarations {
        tests.push(TestCase {
            name: declaration.name,
            file: file.to_string(),
            occurrence: DeclarationOccurrence::new_with_synthetic_ordinal(
                None,
                &declaration.span,
                declaration.item_ordinal,
                DeclarationKind::Function,
                0,
            ),
            companion: companion.clone(),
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
    /// The compiler's diagnostics have already said so.
    pub reported: bool,
}

impl From<String> for DiscoveryError {
    fn from(message: String) -> Self {
        Self {
            message,
            reported: false,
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
    discover_entries_in_file(path, false, None)
}

pub(super) fn discover_entries_in_file(
    path: &str,
    benchmark: bool,
    project_dir: Option<&std::path::Path>,
) -> Result<DiscoveredTestFile, DiscoveryError> {
    let source = std::fs::read_to_string(path).map_err(|e| format!("cannot read {path}: {e}"))?;
    let mut options = hew_compile::FrontendOptions {
        companion: test_companion(std::path::Path::new(path)),
        project_dir: project_dir.map(std::path::Path::to_path_buf),
        ..hew_compile::FrontendOptions::default()
    };
    options.documents.insert(path, source.clone());
    let (mut program, parse_errors) =
        match hew_compile::run_file_frontend_to_expansion(path, &options) {
            Ok(state) => (state.program, Vec::new()),
            Err(failure) => {
                let parsed = hew_parser::parse(&source);
                if parsed.errors.is_empty() {
                    crate::compile::render_frontend_diagnostics(&failure.diagnostics);
                    return Err(DiscoveryError {
                        message: failure.message,
                        reported: !failure.diagnostics.is_empty(),
                    });
                }
                (parsed.program, parsed.errors)
            }
        };
    // A direct standard library input has a synthetic root. Select the
    // expanded declarations of its actual owner, keeping module ordinals
    // intact even when a directory module spans several source files.
    let file = std::path::Path::new(path);
    let owner =
        hew_types::module_registry::canonical_stdlib_module_for_source(file, &options.std_roots());
    let tests = if let (Some(mut graph), Some(owner)) = (program.module_graph.take(), owner) {
        let module = graph
            .modules
            .remove(&owner)
            .ok_or_else(|| format!("missing module {owner} for {path}"))?;
        program.items = module.items;
        let source_file = file.canonicalize().map_err(|err| err.to_string())?;
        let mut entries = discover_entries(&program, path, benchmark);
        entries.retain(|entry| {
            graph
                .item_source(&owner, entry.occurrence.ordinal() as usize)
                .is_none_or(|source| source == &source_file)
        });
        entries
    } else {
        discover_entries(&program, path, benchmark)
    };
    Ok(DiscoveredTestFile {
        path: path.to_string(),
        tests,
        source,
        parse_errors,
    })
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
