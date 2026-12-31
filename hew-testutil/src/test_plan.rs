//! Which tests a change needs before it can merge.
//!
//! Pull requests and `make test-affected` run the plan for the files they
//! change: the tests of the changed crate and of every crate that depends on
//! it, and the programs that they compile or run, in the sandbox VM too. Left
//! to `main`, unless the change is to them: the same programs in the browser
//! hosts, and the groups of tests named below, each with its reason.
//!
//! Pushes to `main` and release branches and manual runs use [`Plan::full`].
//! Merges that land while a run on `main` is going share the next one. A path
//! without a rule selects the full plan.

use std::collections::BTreeSet;
use std::fmt::{self, Write as _};
use std::path::{Component, Path, PathBuf};

use crate::core_cases;
use crate::unused_crates::unused_crates;

/// A group of CI jobs that a change can select.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Lane {
    /// `make core-acceptance` with the package, C ABI and MQTT integrations.
    Acceptance,
    /// `tests/hew` through `hew test` at O0 and O2.
    Suites,
    /// `hew check` over every Hew source in the repository.
    Corpus,
    /// Documentation examples and the generated API reference.
    Docs,
    /// WASI side modules under Node and in browsers.
    WasmHost,
    /// Pooled stacks under `ASan`.
    Asan,
    /// The shared runtime on arm64 Linux.
    Arm64,
    /// The browser compiler and its tests.
    Playground,
    /// Native programs against the sandbox VM, and the VM's own tests.
    SandboxParity,
    /// C ABI, guest runtime and Observe tests outside the workspace run.
    RuntimeChecks,
}

impl Lane {
    pub const ALL: [Self; 10] = [
        Self::Acceptance,
        Self::Suites,
        Self::Corpus,
        Self::Docs,
        Self::WasmHost,
        Self::Asan,
        Self::Arm64,
        Self::Playground,
        Self::SandboxParity,
        Self::RuntimeChecks,
    ];

    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Self::Acceptance => "acceptance",
            Self::Suites => "suites",
            Self::Corpus => "corpus",
            Self::Docs => "docs",
            Self::WasmHost => "wasm_host",
            Self::Asan => "asan",
            Self::Arm64 => "arm64",
            Self::Playground => "playground",
            Self::SandboxParity => "sandbox_parity",
            Self::RuntimeChecks => "runtime_checks",
        }
    }

    /// Whether the lane runs programs with the shared Linux compiler build.
    const fn needs_compiler(self) -> bool {
        !matches!(self, Self::Arm64 | Self::Playground)
    }
}

/// What a changed path selects.
struct Rule {
    /// A path prefix. The first matching rule wins.
    prefix: &'static str,
    lanes: &'static [Lane],
    tests: Tests,
}

enum Tests {
    None,
    /// The crate that owns the path and every crate that depends on it.
    Owner,
    /// [`Tests::Owner`] without these filtersets. Hew sources count as part of
    /// the type checker, the first crate whose tests read them.
    OwnerExcept(&'static [Group]),
    /// A nextest filterset.
    Filter(&'static str),
    /// A filterset, and a pattern for the files of `hew-cli/tests/suite/`.
    FilterAndSuite(&'static str, &'static str),
}

use Lane::{
    Acceptance, Arm64, Asan, Corpus, Docs, Playground, RuntimeChecks, SandboxParity, Suites,
    WasmHost,
};

/// The frontend decides which programs compile and what they mean. The sandbox
/// VM runs what it produces without code generation or the runtime.
const FRONTEND: &[Lane] = &[Acceptance, Suites, Corpus, Docs, SandboxParity];
/// Code generation and the runtime decide how a compiled program behaves.
const BACKEND: &[Lane] = &[Acceptance, Suites, Asan, Arm64, RuntimeChecks];
/// Crates linked into both the compiler and compiled programs.
const SHARED: &[Lane] = &[
    Acceptance,
    Suites,
    Corpus,
    Docs,
    SandboxParity,
    Asan,
    Arm64,
    RuntimeChecks,
];
/// The planner's own tests.
const PLANNER: Tests = Tests::Filter("package(hew-testutil)");
/// Crates that build from the lists of runtime exports.
const EXPORT_READERS: Tests = Tests::Filter("package(hew-types) | package(hew-mir)");

/// Tests that a change can leave out together.
#[derive(Clone, Copy)]
struct Group {
    /// A filterset of whole test programs.
    programs: &'static str,
    /// Pattern for the files of `hew-cli/tests/suite/`, which are modules of
    /// one program.
    modules: &'static str,
}

/// Tests of the commands and the editor support around the compiler. They link
/// the runtime, but do not depend on how it behaves.
const TOOLS: Group = Group {
    programs: "package(hew-lsp) | package(hew-pkg) \
     | package(hew-cli) & (kind(lib) | kind(bin) | binary(lsp_protocol) | binary(eval_prompt))",
    modules: "eval_e2e|eval_lines|pkg_\\w+|cli_contract_e2e",
};
/// Long-running programs that test the runtime's transports, reloads and
/// shutdown. A compiler change reaches them through the acceptance programs.
const SERVICES: Group = Group {
    programs: "package(hew-live) | binary(live_reload) | binary(wasi_run_e2e)",
    modules: "distributed_two_process_e2e|cluster_scale_e2e|work_share_e2e|transport_reads\
     |server_end_e2e|shutdown_drain_e2e|closed_worker|native_tcp_e2e|stdin_wait_e2e|watch_saves",
};
/// Tests of what the compiler accepts, reports and lowers to.
const COMPILER_STAGES: Group = Group {
    programs: "package(hew-types) | package(hew-hir) | package(hew-sir) \
     | package(hew-mir) | package(hew-compile) | package(hew-analysis)",
    modules: "error_pages_e2e",
};

const COMPILER_TESTS: Tests = Tests::OwnerExcept(&[SERVICES]);

const fn rule(prefix: &'static str, lanes: &'static [Lane], tests: Tests) -> Rule {
    Rule {
        prefix,
        lanes,
        tests,
    }
}

const RULES: &[Rule] = &[
    // Compiler, in pipeline order.
    rule("hew-lexer/", FRONTEND, COMPILER_TESTS),
    rule("hew-parser/fuzz/", &[], Tests::None),
    rule("hew-parser/", FRONTEND, COMPILER_TESTS),
    rule("hew-expand/", FRONTEND, COMPILER_TESTS),
    rule("hew-types/", FRONTEND, COMPILER_TESTS),
    rule("hew-hir/", FRONTEND, COMPILER_TESTS),
    rule("hew-sir/", FRONTEND, COMPILER_TESTS),
    rule("hew-mir/", FRONTEND, COMPILER_TESTS),
    rule("hew-compile/", FRONTEND, COMPILER_TESTS),
    rule("hew-codegen-rs/", BACKEND, Tests::Owner),
    rule("hew-codegen-wasm/", &[WasmHost], Tests::Owner),
    rule("hew-wasm-ir/", &[WasmHost], Tests::Owner),
    rule("hew-test-runner/", &[WasmHost, Suites, Docs], Tests::Owner),
    rule("hew-browser-compiler/", &[WasmHost], Tests::Owner),
    rule("packages/hew/compiler/", &[WasmHost], Tests::Owner),
    rule("hew-debug-abi/", BACKEND, Tests::Owner),
    rule("hew-cli/", &[Acceptance, Suites, Docs], Tests::Owner),
    // Runtime and libraries.
    rule("hew-runtime/fuzz/", &[], Tests::None),
    rule(
        "hew-runtime/",
        BACKEND,
        Tests::OwnerExcept(&[TOOLS, COMPILER_STAGES]),
    ),
    rule("hew-std/fuzz/", &[], Tests::None),
    rule("hew-std/", BACKEND, Tests::Owner),
    rule("hew-lib/", BACKEND, Tests::Filter("rdeps(hew-cli)")),
    rule("hew-native/", BACKEND, Tests::Filter("rdeps(hew-cli)")),
    rule("std/", FRONTEND, Tests::Owner),
    rule("hew-cabi/", SHARED, Tests::Owner),
    rule("hew-codec/fuzz/", &[], Tests::None),
    rule("hew-codec/", SHARED, Tests::Owner),
    rule("hew-calendar/", SHARED, Tests::Owner),
    rule("hew-auth/", SHARED, Tests::Owner),
    rule("hew-signature/", SHARED, Tests::Owner),
    // Tools. The CLI links each one; select the CLI tests that use it.
    rule(
        "hew-analysis/",
        &[Playground],
        Tests::FilterAndSuite(
            "package(hew-analysis) | package(hew-lsp) \
             | package(hew-cli) & (kind(lib) | binary(lsp_protocol))",
            "\\w*diagnostic\\w*",
        ),
    ),
    rule(
        "hew-lsp/",
        &[],
        Tests::Filter("package(hew-lsp) | package(hew-cli) & (kind(lib) | binary(lsp_protocol))"),
    ),
    rule(
        "hew-live/",
        &[],
        Tests::Filter(
            "rdeps(hew-live) - package(hew-cli) | package(hew-cli) & binary(eval_prompt)",
        ),
    ),
    rule(
        "hew-observe-protocol/",
        &[RuntimeChecks],
        Tests::Filter(
            "rdeps(hew-observe-protocol) - package(hew-cli) | package(hew-cli) & kind(lib)",
        ),
    ),
    rule(
        "hew-observe/",
        &[RuntimeChecks],
        Tests::Filter("package(hew-observe) | package(hew-cli) & kind(lib)"),
    ),
    rule(
        "hew-symbolize/",
        &[],
        Tests::FilterAndSuite(
            "package(hew-symbolize) | package(hew-cli) & kind(lib)",
            "symbolize_e2e|compile_links_runtime",
        ),
    ),
    rule("hew-pkg/fuzz/", &[], Tests::None),
    rule(
        "hew-pkg/",
        &[Acceptance],
        Tests::FilterAndSuite(
            "package(hew-pkg) | package(hew-lsp) \
             | package(hew-cli) & (kind(lib) | binary(lsp_protocol))",
            "\\w*pkg\\w*|\\w*package\\w*|\\w*manifest\\w*|\\w*wire\\w*|test_runner_e2e",
        ),
    ),
    // Every crate's tests link the rest of this one, but not the planner.
    rule("hew-testutil/src/bin/", &[], PLANNER),
    rule("hew-testutil/src/push_plan.rs", &[], PLANNER),
    rule("hew-testutil/src/test_plan.rs", &[], PLANNER),
    rule("hew-testutil/src/unused_crates.rs", &[], PLANNER),
    rule("hew-testutil/", &[Acceptance], Tests::Owner),
    rule("xtask/", &[Acceptance, Playground], Tests::Owner),
    rule("hew-capability-gen/", &[], Tests::Owner),
    rule("hew-parity-gen/", &[WasmHost], Tests::Owner),
    rule("scripts/fuzz/run-parity.py", &[WasmHost], Tests::None),
    rule("scripts/fuzz/run-oracle.py", &[WasmHost], Tests::None),
    rule(
        "scripts/fuzz/acceptance_programs.py",
        &[WasmHost],
        Tests::None,
    ),
    rule("scripts/fuzz/parity-", &[WasmHost], Tests::None),
    rule(
        "hew-wasm/Cargo.toml",
        &[Playground, SandboxParity, WasmHost],
        Tests::None,
    ),
    rule(
        "hew-wasm/src/lib.rs",
        &[Playground, SandboxParity, WasmHost],
        Tests::None,
    ),
    rule(
        "hew-wasm/src/inputs.rs",
        &[Playground, SandboxParity, WasmHost],
        Tests::None,
    ),
    rule(
        "hew-wasm/src/diagnostics.rs",
        &[Playground, SandboxParity, WasmHost],
        Tests::None,
    ),
    rule(
        "hew-wasm/build.rs",
        &[Playground, SandboxParity, WasmHost],
        Tests::None,
    ),
    rule("hew-wasm/tests/", &[Playground], Tests::None),
    rule("hew-wasm/", &[Playground, SandboxParity], Tests::None),
    // Recordings that a compiler change regenerates.
    rule("hew-sandbox-vm/fixtures/", &[Playground], Tests::None),
    rule("hew-sandbox-vm/", &[Playground, SandboxParity], Tests::None),
    rule("hew-wasm-host/", &[WasmHost], Tests::None),
    // Hew sources used as test inputs.
    rule(
        "tests/hew/",
        &[Suites, Corpus],
        Tests::FilterAndSuite(
            "binary_id(hew-types::ladder_class_facts)",
            "test_runner_e2e",
        ),
    ),
    rule(
        "tests/core-acceptance/",
        &[Acceptance, Corpus, SandboxParity],
        // Most changes here add a case. The compiler stages below reuse a few.
        Tests::Filter("package(hew-hir) | package(hew-sir) | package(hew-mir) | package(xtask)"),
    ),
    rule(
        "tests/host/",
        &[Acceptance],
        Tests::Filter("rdeps(hew-cli)"),
    ),
    rule("tests/extern-bytes/", &[Acceptance], Tests::None),
    rule("tests/package-install/", &[Acceptance], Tests::None),
    rule("tests/pkg-import/", &[Acceptance, Corpus], COMPILER_TESTS),
    rule("tests/vertical-slice/", &[Corpus], COMPILER_TESTS),
    rule("tests/perf/", &[Corpus], Tests::None),
    rule(
        "examples/",
        &[Corpus, Docs, Playground],
        Tests::Filter("rdeps(hew-types) | rdeps(hew-observe) | package(hew-live)"),
    ),
    // Runtime tests share the proofs' models.
    rule("proofs/", &[], Tests::Filter("package(hew-runtime)")),
    // `hew explain` embeds these pages and a test runs their examples.
    rule(
        "docs/diagnostics/",
        &[Docs],
        Tests::FilterAndSuite("package(xtask)", "error_pages_e2e"),
    ),
    rule("docs/", &[Docs], Tests::None),
    // `Clippy & format` and `Build tooling and checker tests` always run and
    // own the checks on everything below.
    rule("editors/", &[], Tests::None),
    rule("rules/", &[], Tests::None),
    rule("licenses/", &[], Tests::None),
    rule("installers/", &[], Tests::None),
    rule("tools/downstream/", &[], Tests::None),
    // The nightly race run builds from these.
    rule("tools/race-std/", &[], Tests::None),
    rule(".devcontainer/", &[], Tests::None),
    rule(".dockerignore", &[], Tests::None),
    rule(".gitattributes", &[], Tests::None),
    rule(".gitignore", &[], Tests::None),
    rule(".prettierignore", &[], Tests::None),
    rule(".secretsignore", &[], Tests::None),
    rule(".taplo.toml", &[], Tests::None),
    rule("THIRD-PARTY-LICENSES", &[], Tests::None),
    rule("about.", &[], Tests::None),
    rule("deny.toml", &[], Tests::None),
    rule("scripts/bump-version.sh", &[], Tests::None),
    rule("scripts/tests/", &[], Tests::None),
    rule("scripts/coverage-runtime-e2e.sh", &[], Tests::None),
    rule("scripts/dev-setup.sh", &[], Tests::None),
    rule("scripts/fuzz/build-programs.sh", &[], Tests::None),
    rule("scripts/release-", &[], Tests::None),
    rule("scripts/miri-tests.sh", &[], Tests::None),
    rule("scripts/pre-commit-fmt.sh", &[], Tests::None),
    rule("scripts/pre-push-ci-preflight.sh", &[], Tests::None),
    rule("scripts/check-reference-links.py", &[Docs], Tests::None),
    rule("scripts/check-", &[], Tests::None),
    // The lint job checks what these generate.
    rule("scripts/gen-", &[], Tests::None),
    rule("scripts/lib/codegen_cabi.py", &[], Tests::None),
    // Lists of the runtime's exports that the compiler reads.
    rule("scripts/cabi-surface.json", &[Acceptance], EXPORT_READERS),
    rule(
        "scripts/runtime-export-classification.toml",
        &[Acceptance],
        EXPORT_READERS,
    ),
    rule(
        "wasm-capability-manifest.toml",
        &[],
        Tests::FilterAndSuite(
            "package(hew-capability-gen) | package(hew-types)",
            "artifact_platform_neutrality_selftest",
        ),
    ),
    rule(
        "scripts/debug/",
        &[],
        Tests::FilterAndSuite(
            "package(hew-codegen-rs) | package(hew-cli) \
             & (kind(lib) | binary(dwarf_debugger_locals_e2e) | binary(debugger_stepping_e2e) \
             | binary(debugger_helper_e2e))",
            "lldb_paths_e2e",
        ),
    ),
    rule(
        "protocol/",
        &[RuntimeChecks],
        Tests::Filter(
            "rdeps(hew-observe-protocol) - package(hew-cli) | package(hew-cli) & kind(lib)",
        ),
    ),
    // Every job calls Make. The short ones show that its targets still work.
    rule(
        "Makefile",
        &[Suites, Corpus, Docs, RuntimeChecks],
        Tests::Filter("package(hew-testutil) | package(xtask)"),
    ),
    rule("scripts/corpus-ratchet.sh", &[Suites, Corpus], Tests::None),
    // The FreeBSD guests and the other platforms' suites use these alone.
    rule(".github/actions/freebsd-guest/", &[], Tests::None),
    rule(".github/actions/setup-native-suites/", &[], Tests::None),
    rule(".github/scripts/cross-build-freebsd", &[], Tests::None),
    rule(".github/scripts/freebsd-suites.sh", &[], Tests::None),
    rule(".github/scripts/pack-compiler.sh", &[], Tests::None),
    rule(".github/ISSUE_TEMPLATE/", &[], Tests::None),
    rule(".github/workflows/advisories.yml", &[], Tests::None),
    rule(".github/workflows/ci-upkeep.yml", &[], Tests::None),
    rule(".github/workflows/coverage.yml", &[], Tests::None),
    rule(".github/workflows/formal-", &[], Tests::None),
    rule(".github/workflows/runtime-proofs.yml", &[], Tests::None),
    rule(".github/workflows/freebsd", &[], Tests::None),
    rule(".github/workflows/fuzz-programs.yml", &[], Tests::None),
    rule(".github/workflows/native-suites.yml", &[], Tests::None),
    rule(".github/workflows/nightly-", &[], Tests::None),
    rule(
        ".github/workflows/observe-desktop-mac.yml",
        &[],
        Tests::None,
    ),
    rule(".github/workflows/package-mirror.yml", &[], Tests::None),
    rule(".github/workflows/registry-key.yml", &[], Tests::None),
    rule(".github/workflows/release", &[], Tests::None),
];

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Selection {
    /// A filterset of whole test programs.
    programs: String,
    /// The rest of the filterset, which chooses among their tests.
    tests: String,
}

impl From<String> for Selection {
    fn from(programs: String) -> Self {
        Self {
            programs,
            tests: String::new(),
        }
    }
}

/// The tests to run for one change.
#[derive(Debug, PartialEq, Eq)]
pub struct Plan {
    full: bool,
    lanes: BTreeSet<Lane>,
    filters: BTreeSet<Selection>,
    /// The shards that run the changed acceptance cases under WASI.
    wasi_shards: BTreeSet<usize>,
    /// Paths that selected the full plan because no rule names them.
    unknown: Vec<String>,
    /// The change touches code that a runtime proof verifies. The full plan
    /// leaves the proofs to the nightly run.
    runtime_proofs: bool,
}

impl Plan {
    /// Every lane and every test.
    #[must_use]
    pub fn full() -> Self {
        Self {
            full: true,
            lanes: Lane::ALL.into(),
            filters: BTreeSet::new(),
            wasi_shards: BTreeSet::new(),
            unknown: Vec::new(),
            runtime_proofs: false,
        }
    }

    /// The plan for a change to these repository-relative paths.
    pub fn for_paths<'a>(paths: impl IntoIterator<Item = &'a str>) -> Self {
        let mut plan = Self {
            full: false,
            lanes: BTreeSet::new(),
            filters: BTreeSet::new(),
            wasi_shards: BTreeSet::new(),
            unknown: Vec::new(),
            runtime_proofs: false,
        };
        let proven = proven_sources();
        for path in paths {
            plan.runtime_proofs |= is_proven(path, &proven);
            plan.add(path);
        }
        if !plan.unknown.is_empty() {
            plan = Self {
                unknown: plan.unknown,
                runtime_proofs: plan.runtime_proofs,
                ..Self::full()
            };
        }
        plan
    }

    fn add(&mut self, path: &str) {
        if path.ends_with("/Cargo.toml") {
            // Holds the check that build scripts share the CLI's crates.
            self.filters
                .insert("package(hew-testutil)".to_owned().into());
        }
        // The browser integration tests need both the runtime and a native CLI.
        if path.starts_with("hew-browser-compiler/tests/") {
            self.lanes.insert(WasmHost);
        }
        if let Some(shard) = path
            .strip_prefix("tests/core-acceptance/cases/")
            .and_then(|case| case.rsplit_once('.'))
            .and_then(|(id, _)| core_cases::wasi_shard(repo_root(), id))
        {
            self.wasi_shards.insert(shard);
        }
        // `tests/suite.rs` only declares the files of `tests/suite/`, and one
        // of those files selects its own tests.
        if let Some((package, file)) = path
            .split_once("/tests/suite")
            .filter(|(_, file)| *file == ".rs" || file.starts_with('/'))
        {
            self.filters.insert(Selection {
                programs: "package(hew-testutil)".to_owned(),
                tests: " & test(every_file_of_a_test_group_is_declared)".to_owned(),
            });
            if let Some(module) = file.strip_prefix('/').and_then(|f| f.strip_suffix(".rs")) {
                self.filters.insert(Selection {
                    programs: format!("binary_id({package}::suite)"),
                    tests: format!(" & test(/^{module}::/)"),
                });
            }
            return;
        }
        // Changing one integration test file selects that binary alone.
        if let Some((package, binary)) = integration_test(path) {
            if package != "hew-wasm" {
                self.filters
                    .insert(format!("binary_id({package}::{binary})").into());
                return;
            }
        }
        // Fixtures and helpers beside a crate's tests serve that crate.
        if let Some((package, _)) = path.split_once("/tests/") {
            if package.starts_with("hew-") && !package.contains('/') && package != "hew-wasm" {
                self.filters.insert(format!("package({package})").into());
                return;
            }
        }
        // `mod tests` is compiled only for its own crate's tests.
        if let Some((package, module)) = path.split_once("/src/") {
            let test_module = module.contains("/tests/")
                || module.starts_with("tests/")
                || module.rsplit('/').next() == Some("tests.rs");
            if test_module && !package.contains('/') && package != "hew-wasm" {
                self.filters.insert(format!("package({package})").into());
                return;
            }
        }
        let Some(rule) = RULES.iter().find(|rule| path.starts_with(rule.prefix)) else {
            // Prose outside docs/ is checked by the lint job.
            if Path::new(path).extension().is_none_or(|ext| ext != "md") {
                self.unknown.push(path.to_owned());
            }
            return;
        };
        self.lanes.extend(rule.lanes);
        match rule.tests {
            Tests::None => {}
            Tests::Owner => {
                self.filters
                    .insert(format!("rdeps({})", owner(path)).into());
            }
            Tests::OwnerExcept(groups) => {
                let programs: Vec<_> = groups.iter().map(|group| group.programs).collect();
                let modules: Vec<_> = groups.iter().map(|group| group.modules).collect();
                let modules = modules.join("|");
                self.filters.insert(Selection {
                    programs: format!("rdeps({}) - ({})", owner(path), programs.join(" | ")),
                    tests: format!(" - (binary_id(hew-cli::suite) & test(/^({modules})::/))"),
                });
            }
            Tests::Filter(filter) => {
                self.filters.insert(filter.to_owned().into());
            }
            Tests::FilterAndSuite(filter, modules) => {
                self.filters.insert(filter.to_owned().into());
                self.filters.insert(Selection {
                    programs: "binary_id(hew-cli::suite)".to_owned(),
                    tests: format!(" & test(/^({modules})::/)"),
                });
            }
        }
    }

    /// Paths without a rule, which made this a full plan.
    #[must_use]
    pub fn unknown(&self) -> &[String] {
        &self.unknown
    }

    #[must_use]
    pub fn is_full(&self) -> bool {
        self.full
    }

    #[must_use]
    pub fn runs(&self, lane: Lane) -> bool {
        self.lanes.contains(&lane)
    }

    /// Whether to run the runtime proofs and their mutation controls.
    #[must_use]
    pub fn runs_runtime_proofs(&self) -> bool {
        self.runtime_proofs
    }

    /// The nextest filterset, `None` when no workspace test is needed.
    #[must_use]
    pub fn nextest(&self) -> Option<String> {
        if self.full {
            // The Node host runs every WASI program at both levels with the
            // same checks, so a few shards cover static linking and wasmtime.
            return Some(format!(
                "all() - {NODE_HOST} - test(/^wasi_manifest_shard_\\d*[1-9]::o[02]/)"
            ));
        }
        if self.filters.is_empty() {
            return None;
        }
        // A change to the runtime or to code generation can break any WASI
        // program, at either level alike, so it runs them all at O2. A few
        // shards cover the other changes, besides those of the cases that the
        // change touches; main runs everything.
        let backend = BACKEND.iter().all(|&lane| self.runs(lane));
        let level = if backend { "0" } else { "[02]" };
        let mut tests = format!(
            "({}) - {NODE_HOST} - test(/^wasi_manifest_shard_\\d*[1-9]::o{level}/)",
            self.selected(|filter| format!("({}{})", filter.programs, filter.tests))
        );
        for shard in &self.wasi_shards {
            let _ = write!(tests, " | test(=wasi_manifest_shard_{shard}::o2)");
        }
        Some(tests)
    }

    fn selected(&self, filter: impl Fn(&Selection) -> String) -> String {
        let filters: Vec<_> = self.filters.iter().map(filter).collect();
        filters.join(" | ")
    }

    /// The test programs to hand to the test jobs. The programs that they start
    /// come with the compiler, or with the tests of their own crate. Nextest cannot choose what
    /// it archives by test name, so this leaves out the exclusions by test.
    /// The integration tests of hew-wasm need Node, and have jobs of their own.
    #[must_use]
    pub fn archive(&self) -> String {
        let mut programs = if self.full {
            "all()".to_owned()
        } else if self.filters.is_empty() {
            "none()".to_owned()
        } else {
            self.selected(|filter| format!("({})", filter.programs))
        };
        if self.runs(WasmHost) || !self.wasi_shards.is_empty() {
            programs.push_str(" | binary_id(hew-cli::wasi_run_e2e)");
        }
        format!("({programs}) - (package(hew-wasm) - kind(lib))")
    }
}

/// The crate whose dependents a path selects.
fn owner(path: &str) -> &str {
    match path.split_once('/') {
        Some(("std" | "tests", _)) | None => "hew-types",
        Some(("packages", _)) => "hew-program-compiler",
        Some((package, _)) => package,
    }
}

/// The side modules under Node, which [`Lane::WasmHost`] runs. No filterset
/// here may contain `$`, because Make would expand it.
const NODE_HOST: &str = r"test(/^wasi_manifest_shard_\d+::host_/)";

/// Everything `proofs/runtime_protocols/run_shard.py` checks, apart from the
/// runtime files that the proofs include by path.
const PROOF_INPUTS: &[&str] = &[
    "proofs/runtime_protocols/",
    "proofs/ready_gate/",
    "proofs/request_deadline/",
    "proofs/linear_cleanup/",
    "hew-cabi/src/",
    ".github/workflows/runtime-proofs.yml",
];

fn is_proven(path: &str, proven: &BTreeSet<PathBuf>) -> bool {
    let prose = Path::new(path).extension().is_some_and(|ext| ext == "md");
    !prose
        && (PROOF_INPUTS.iter().any(|prefix| path.starts_with(prefix))
            || proven.contains(Path::new(path)))
}

pub(crate) fn repo_root() -> &'static Path {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .expect("workspace root")
}

/// The runtime files that the proofs verify: those the proof hosts name in a
/// `#[path]`, with every module those files declare.
fn proven_sources() -> BTreeSet<PathBuf> {
    let root = repo_root();
    let mut proven = BTreeSet::new();
    let mut pending: Vec<_> = std::fs::read_dir(root.join("proofs/runtime_protocols/src"))
        .expect("read the proof hosts")
        .map(|entry| entry.expect("read a proof host").path())
        .filter(|path| path.is_file())
        .map(|path| path.strip_prefix(root).expect("below the root").to_owned())
        .collect();
    while let Some(file) = pending.pop() {
        let Ok(source) = std::fs::read_to_string(root.join(&file)) else {
            continue;
        };
        let directory = file.parent().expect("a file has a directory");
        let children = file.with_extension("");
        for line in source.lines().map(str::trim) {
            let quoted = line
                .strip_prefix("#[path = \"")
                .and_then(|rest| rest.strip_suffix("\"]"));
            let declared = line
                .strip_suffix(';')
                .and_then(|line| line.rsplit_once("mod "))
                .map(|(_, name)| name);
            let named = quoted.map(|path| normalize(&directory.join(path)));
            let nested = declared.into_iter().flat_map(|name| {
                [
                    children.join(format!("{name}.rs")),
                    children.join(name).join("mod.rs"),
                ]
            });
            for path in named.into_iter().chain(nested) {
                if path.starts_with("hew-runtime")
                    && root.join(&path).is_file()
                    && proven.insert(path.clone())
                {
                    pending.push(path);
                }
            }
        }
    }
    proven
}

/// Resolve each `..` in a repository-relative path.
fn normalize(path: &Path) -> PathBuf {
    let mut resolved = PathBuf::new();
    for part in path.components() {
        if part == Component::ParentDir {
            resolved.pop();
        } else {
            resolved.push(part);
        }
    }
    resolved
}

/// `CRATE/tests/NAME.rs` as `(CRATE, NAME)`.
fn integration_test(path: &str) -> Option<(&str, &str)> {
    let mut parts = path.split('/');
    let package = parts.next()?;
    if parts.next()? != "tests" {
        return None;
    }
    let binary = parts.next()?.strip_suffix(".rs")?;
    parts.next().is_none().then_some((package, binary))
}

/// `KEY=VALUE` lines for `$GITHUB_OUTPUT` and `make test-affected`.
impl fmt::Display for Plan {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "full={}", self.full)?;
        for lane in Lane::ALL {
            writeln!(f, "{}={}", lane.name(), self.runs(lane))?;
        }
        let nextest = self.nextest();
        let test_programs = nextest.is_some() || self.runs(WasmHost);
        // Exercise the shared lowering whenever compiled programs are affected.
        // A change to the loader alone also needs the real web producer.
        let browser_compiler = self.runs(Acceptance) || self.runs(WasmHost);
        writeln!(f, "browser_compiler={browser_compiler}")?;
        let browser_package = self.runs(Playground) || self.runs(SandboxParity);
        writeln!(f, "browser_package={browser_package}")?;
        let compiler = test_programs || self.lanes.iter().any(|lane| lane.needs_compiler());
        writeln!(f, "test_programs={test_programs}")?;
        let archive = self.archive();
        writeln!(f, "archive={archive}")?;
        writeln!(f, "unused_crates={}", unused_crates(&archive).join(" "))?;
        writeln!(f, "compiler={compiler}")?;
        writeln!(f, "runtime_proofs={}", self.runtime_proofs)?;
        writeln!(f, "nextest={}", nextest.unwrap_or_default())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_change_to_proven_code_runs_the_runtime_proofs() {
        for path in [
            // Included by a proof host, and declared by a file that is.
            "hew-runtime/src/read_slot.rs",
            "hew-runtime/src/vec/bounds.rs",
            "hew-runtime/src/timer_index.rs",
            "hew-cabi/src/mem.rs",
            "proofs/runtime_protocols/src/vector.rs",
        ] {
            assert!(Plan::for_paths([path]).runs_runtime_proofs(), "{path}");
        }
        for path in [
            "hew-runtime/src/string.rs",
            "hew-sir/src/lower.rs",
            "proofs/runtime_protocols/README.md",
            "proofs/role_calls/RoleSend.tla",
        ] {
            assert!(!Plan::for_paths([path]).runs_runtime_proofs(), "{path}");
        }
    }

    #[test]
    fn the_runtime_proofs_survive_a_path_that_runs_everything_else() {
        let plan = Plan::for_paths(["a/path/nothing/names", "hew-runtime/src/semaphore.rs"]);
        assert!(plan.is_full() && plan.runs_runtime_proofs());
        assert!(!Plan::full().runs_runtime_proofs());
    }

    #[test]
    fn a_compiler_change_runs_the_programs_and_its_dependents() {
        let plan = Plan::for_paths(["hew-sir/src/lower.rs"]);
        assert!(plan.runs(Lane::Acceptance) && plan.runs(Lane::Suites));
        assert!(!plan.runs(Lane::Arm64) && !plan.is_full());
        assert!(plan.nextest().unwrap().contains("rdeps(hew-sir)"));
    }

    #[test]
    fn a_change_runs_the_tests_of_every_crate_that_depends_on_it() {
        let tests = |path| Plan::for_paths([path]).nextest().unwrap();
        for path in [
            "hew-hir/src/lib.rs",
            "hew-sir/src/lower.rs",
            "std/string.hew",
        ] {
            assert!(!tests(path).contains(TOOLS.programs), "{path}");
        }
        assert!(tests("hew-sir/src/lower.rs").contains("(rdeps(hew-sir) - ("));
        assert!(tests("std/string.hew").contains("rdeps(hew-types)"));
        let runtime = tests("hew-runtime/src/actor.rs");
        assert!(runtime.contains(TOOLS.programs) && !runtime.contains(SERVICES.programs));
        assert!(tests("hew-cli/src/main.rs").starts_with("((rdeps(hew-cli)))"));
        assert!(tests("hew-lsp/src/server.rs").contains("package(hew-lsp)"));
        assert!(tests("packages/hew/compiler/src/lib.rs").contains("rdeps(hew-program-compiler)"));
    }

    #[test]
    fn a_checker_change_runs_the_browser_package_s_own_tests() {
        let plan = Plan::for_paths(["hew-types/src/check/mod.rs"]);
        // They read the checker's results, and hew-wasm depends on hew-types.
        assert!(plan.nextest().unwrap().contains("rdeps(hew-types)"));
        assert!(plan
            .archive()
            .ends_with(" - (package(hew-wasm) - kind(lib))"));
        assert!(!plan.runs(Playground));
    }

    #[test]
    fn the_archive_holds_every_selected_program() {
        assert_eq!(
            Plan::for_paths(["hew-cli/tests/live_reload.rs"]).archive(),
            "((binary_id(hew-cli::live_reload))) - (package(hew-wasm) - kind(lib))"
        );
        assert_eq!(
            Plan::for_paths(["hew-wasm-host/index.js"]).archive(),
            "(none() | binary_id(hew-cli::wasi_run_e2e)) - (package(hew-wasm) - kind(lib))"
        );
    }

    #[test]
    fn browser_compiler_runs_with_the_frontend_lowering_and_runtime() {
        for path in [
            "hew-codegen-rs/src/physical/function.rs",
            "hew-mir/src/lib.rs",
            "hew-runtime/src/actor.rs",
            "std/string.hew",
            "hew-wasm-ir/src/builder.rs",
            "hew-codegen-wasm/build.rs",
            "hew-wasm/Cargo.toml",
            "hew-wasm/src/lib.rs",
            "hew-wasm/src/inputs.rs",
            "hew-wasm/build.rs",
            "hew-wasm/src/diagnostics.rs",
            "hew-browser-compiler/src/lib.rs",
            "hew-parity-gen/programs/cleanup.hew",
            "scripts/fuzz/run-parity.py",
            "scripts/fuzz/acceptance_programs.py",
            "scripts/fuzz/parity-browser-host.mjs",
            "hew-test-runner/src/runner.rs",
        ] {
            let plan = Plan::for_paths([path]);
            let jobs = plan.to_string();
            assert!(
                !plan.is_full() && jobs.lines().any(|s| s == "browser_compiler=true"),
                "{path}"
            );
            assert!(jobs.lines().any(|s| s == "compiler=true"), "{path}");
        }
    }

    #[test]
    fn a_change_to_what_programs_mean_runs_them_in_the_sandbox_vm() {
        for path in [
            "hew-types/src/check/mod.rs",
            "hew-mir/src/lib.rs",
            "std/string.hew",
            "tests/core-acceptance/cases/first-ok-payloads.toml",
        ] {
            assert!(Plan::for_paths([path]).runs(SandboxParity), "{path}");
        }
        for path in ["hew-runtime/src/actor.rs", "hew-codegen-rs/src/lib.rs"] {
            assert!(!Plan::for_paths([path]).runs(SandboxParity), "{path}");
        }
        assert!(Plan::for_paths(["hew-sandbox-vm/src/vm.ts"]).runs(SandboxParity));
    }

    #[test]
    fn only_changes_to_the_browser_hosts_run_them_before_a_merge() {
        for path in ["hew-types/src/check/mod.rs", "hew-runtime/src/actor.rs"] {
            assert!(!Plan::for_paths([path]).runs(WasmHost), "{path}");
        }
        assert!(Plan::for_paths(["hew-wasm-host/index.js"]).runs(WasmHost));
    }

    #[test]
    fn a_changed_case_runs_under_wasi() {
        let ids = core_cases::engine_cases(repo_root(), "wasi");
        assert!(ids.len() > core_cases::WASI_SHARDS);
        let path = |id: &str| format!("tests/core-acceptance/cases/{id}.hew");
        let plan = Plan::for_paths([path(&ids[core_cases::WASI_SHARDS + 7]).as_str()]);
        let tests = plan.nextest().unwrap();
        assert!(
            tests.ends_with(" | test(=wasi_manifest_shard_7::o2)"),
            "{tests}"
        );
        assert!(plan.archive().contains("binary_id(hew-cli::wasi_run_e2e)"));
        let unknown = Plan::for_paths([path("no-such-case").as_str()]);
        assert!(!unknown.nextest().unwrap().contains("::o2)"));
    }

    #[test]
    fn runtime_changes_run_every_wasi_program_once() {
        let sample = "test(/^wasi_manifest_shard_\\d*[1-9]::o[02]/)";
        let one_level = "test(/^wasi_manifest_shard_\\d*[1-9]::o0/)";
        for path in [
            "hew-runtime/src/actor.rs",
            "hew-codegen-rs/src/lib.rs",
            "hew-codec/src/lib.rs",
        ] {
            let tests = Plan::for_paths([path]).nextest().unwrap();
            assert!(tests.ends_with(one_level), "{path}: {tests}");
        }
        let tests = Plan::for_paths(["hew-types/src/check/mod.rs"])
            .nextest()
            .unwrap();
        assert!(tests.ends_with(sample), "{tests}");
    }

    #[test]
    fn a_complete_run_leaves_most_wasi_programs_to_the_node_host() {
        let plan = Plan::full();
        assert!(plan.runs(WasmHost));
        let tests = plan.nextest().unwrap();
        assert!(
            tests.ends_with("- test(/^wasi_manifest_shard_\\d*[1-9]::o[02]/)"),
            "{tests}"
        );
    }

    #[test]
    fn a_unit_test_module_selects_only_its_crate() {
        for path in [
            "hew-runtime/src/hew_node/tests/api.rs",
            "hew-runtime/src/supervisor/tests.rs",
        ] {
            let plan = Plan::for_paths([path]);
            assert!(Lane::ALL.iter().all(|&lane| !plan.runs(lane)), "{path}");
            assert!(plan
                .nextest()
                .unwrap()
                .starts_with("((package(hew-runtime)))"));
        }
    }

    #[test]
    fn a_test_file_selects_only_its_tests() {
        let plan = Plan::for_paths(["hew-cli/tests/live_reload.rs"]);
        assert!(Lane::ALL.iter().all(|&lane| !plan.runs(lane)));
        assert!(plan
            .nextest()
            .unwrap()
            .starts_with("((binary_id(hew-cli::live_reload)))"));
        let plan = Plan::for_paths(["hew-cli/tests/suite/await_e2e.rs", "hew-cli/tests/suite.rs"]);
        assert!(Lane::ALL.iter().all(|&lane| !plan.runs(lane)));
        assert!(plan.nextest().unwrap().starts_with(
            "((binary_id(hew-cli::suite) & test(/^await_e2e::/)) | (package(hew-testutil) & "
        ));
        assert!(plan
            .archive()
            .starts_with("((binary_id(hew-cli::suite)) | "));
    }

    #[test]
    fn reference_inputs_build_the_api_reference() {
        for path in [
            "std/net/http/codec/codec.hew",
            "hew-cli/src/doc/render.rs",
            "docs/docs-site.toml",
            "docs/language/basics.hew",
            "scripts/check-reference-links.py",
        ] {
            let plan = Plan::for_paths([path]);
            assert!(plan.runs(Lane::Docs) && !plan.is_full(), "{path}");
        }
    }

    #[test]
    fn prose_selects_no_tests_but_an_unknown_path_selects_all() {
        let prose = Plan::for_paths(["CHANGELOG.md", "proofs-notes.md"]);
        assert_eq!(prose.nextest(), None);
        assert!(Lane::ALL.iter().all(|&lane| !prose.runs(lane)));
        for path in [
            "Cargo.lock",
            ".github/workflows/ci.yml",
            "new-directory/file",
        ] {
            let plan = Plan::for_paths(["CHANGELOG.md", path]);
            assert!(plan.is_full(), "{path}");
            assert_eq!(plan.unknown(), [path]);
            assert!(Lane::ALL.iter().all(|&lane| plan.runs(lane)));
        }
    }

    #[test]
    fn every_rule_names_an_existing_path_and_can_match() {
        for (index, rule) in RULES.iter().enumerate() {
            let path = repo_root().join(rule.prefix);
            let (directory, name) = if rule.prefix.ends_with('/') {
                (path.as_path(), "")
            } else {
                (
                    path.parent().expect("parent"),
                    path.file_name().and_then(|n| n.to_str()).expect("name"),
                )
            };
            assert!(
                std::fs::read_dir(directory).is_ok_and(|mut entries| entries.any(|entry| entry
                    .is_ok_and(|entry| entry.file_name().to_string_lossy().starts_with(name)))),
                "rule for {} matches nothing",
                rule.prefix
            );
            assert!(
                !RULES[..index]
                    .iter()
                    .any(|earlier| rule.prefix.starts_with(earlier.prefix)),
                "an earlier rule hides {}",
                rule.prefix
            );
        }
    }

    /// Nextest refuses a filterset that names a program it cannot find.
    #[test]
    fn every_named_test_program_exists() {
        let groups = [TOOLS, SERVICES, COMPILER_STAGES];
        let filters = groups.iter().map(|group| group.programs);
        let filters = filters.chain(RULES.iter().filter_map(|rule| match rule.tests {
            Tests::Filter(filter) | Tests::FilterAndSuite(filter, _) => Some(filter),
            _ => None,
        }));
        for filter in filters {
            for name in filter.split("binary(").skip(1) {
                let name = name.split(')').next().expect("name");
                let file = format!("tests/{name}.rs");
                assert!(
                    std::fs::read_dir(repo_root())
                        .expect("workspace root")
                        .any(|entry| entry.expect("entry").path().join(&file).is_file()),
                    "no crate has {file}, which a filterset names: {filter}"
                );
            }
        }
        let suite = repo_root().join("hew-cli/tests/suite");
        let patterns = groups.iter().map(|group| group.modules);
        let patterns = patterns.chain(RULES.iter().filter_map(|rule| match rule.tests {
            Tests::FilterAndSuite(_, modules) => Some(modules),
            _ => None,
        }));
        for module in patterns.flat_map(|pattern| pattern.split('|')) {
            if module
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || c == '_')
            {
                assert!(suite.join(format!("{module}.rs")).is_file(), "{module}");
            }
        }
    }

    #[test]
    fn filtersets_pass_through_make_and_the_shell() {
        let everything = Plan::for_paths(RULES.iter().map(|rule| rule.prefix));
        for plan in [everything, Plan::full()] {
            for filter in [plan.nextest().expect("tests"), plan.archive()] {
                assert!(!filter.contains(['$', '\'', '"', '`', '\n']), "{filter}");
            }
        }
    }

    #[test]
    fn a_runtime_change_builds_no_type_checker_tests() {
        let unused = |plan: &Plan| {
            let plan = plan.to_string();
            let line = plan.lines().find_map(|l| l.strip_prefix("unused_crates="));
            line.expect("a line for the crates").to_owned()
        };
        let runtime = unused(&Plan::for_paths(["hew-runtime/src/actor.rs"]));
        assert!(runtime.contains("hew-types") && runtime.contains("hew-parser"));
        let checker = unused(&Plan::for_paths(["hew-types/src/check/mod.rs"]));
        assert!(!checker.contains("hew-types") && checker.contains("hew-parser"));
        assert_eq!(unused(&Plan::full()), "");
    }

    #[test]
    fn a_lane_that_runs_programs_builds_the_compiler() {
        let fields = |path| Plan::for_paths([path]).to_string();
        assert!(fields("docs/guide.md").contains("compiler=true"));
        assert!(fields("hew-wasm-host/index.js").contains("test_programs=true"));
        assert!(fields("editors/theme.json").contains("compiler=false"));
    }

    #[test]
    fn every_workspace_crate_has_a_rule() {
        for entry in std::fs::read_dir(repo_root()).expect("workspace root") {
            let name = entry.expect("entry").file_name();
            let name = name.to_str().expect("UTF-8 name");
            if repo_root().join(name).join("Cargo.toml").is_file() {
                assert!(
                    Plan::for_paths([format!("{name}/src/lib.rs").as_str()])
                        .unknown()
                        .is_empty(),
                    "{name} has no test-plan rule"
                );
            }
        }
    }
    /// Cargo builds `tests/GROUP.rs` alone, so a file in `tests/GROUP/` that it
    /// doesn't declare would never run.
    #[test]
    fn every_file_of_a_test_group_is_declared() {
        let mut undeclared = Vec::new();
        for entry in std::fs::read_dir(repo_root()).expect("workspace root") {
            let Ok(tests) = std::fs::read_dir(entry.expect("entry").path().join("tests")) else {
                continue;
            };
            for group in tests.map(|entry| entry.expect("entry").path()) {
                let Ok(root) = std::fs::read_to_string(group.with_extension("rs")) else {
                    continue;
                };
                for file in std::fs::read_dir(&group).into_iter().flatten() {
                    let file = file.expect("entry").path();
                    if file.extension().is_none_or(|extension| extension != "rs") {
                        continue;
                    }
                    let name = file.file_stem().and_then(|n| n.to_str()).expect("name");
                    if !root.contains(&format!("mod {name};")) {
                        undeclared.push(file);
                    }
                }
            }
        }
        assert!(undeclared.is_empty(), "{undeclared:#?}");
    }
}
