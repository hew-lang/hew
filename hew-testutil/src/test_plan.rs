//! Which tests a change needs before it can merge.
//!
//! Pull requests and `make test-affected` run the plan for the files they
//! change. Pushes to `main`, release branches and manual runs use
//! [`Plan::full`], so every merged revision still gets the complete suite.
//! A path without a rule selects the full plan.

use std::collections::BTreeSet;
use std::fmt;
use std::path::Path;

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
    /// Native programs against the sandbox VM.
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
        !matches!(self, Self::Asan | Self::Arm64 | Self::Playground)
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
    /// A nextest filterset.
    Filter(&'static str),
}

use Lane::{
    Acceptance, Arm64, Asan, Corpus, Docs, Playground, RuntimeChecks, SandboxParity, Suites,
    WasmHost,
};

/// The frontend decides which programs compile and what they mean.
const FRONTEND: &[Lane] = &[
    Acceptance,
    Suites,
    Corpus,
    Docs,
    WasmHost,
    Playground,
    SandboxParity,
];
/// Code generation and the runtime decide how a compiled program behaves.
const BACKEND: &[Lane] = &[
    Acceptance,
    Suites,
    Docs,
    WasmHost,
    Asan,
    Arm64,
    SandboxParity,
    RuntimeChecks,
];
/// Crates linked into both the compiler and compiled programs.
const SHARED: &[Lane] = &[
    Acceptance,
    Suites,
    Corpus,
    Docs,
    WasmHost,
    Asan,
    Arm64,
    Playground,
    SandboxParity,
    RuntimeChecks,
];
/// Crates whose tests read the shared Hew sources.
const SOURCE_READERS: Tests = Tests::Filter("rdeps(hew-types)");

const fn rule(prefix: &'static str, lanes: &'static [Lane], tests: Tests) -> Rule {
    Rule {
        prefix,
        lanes,
        tests,
    }
}

const RULES: &[Rule] = &[
    // Compiler, in pipeline order.
    rule("hew-lexer/", FRONTEND, Tests::Owner),
    rule("hew-parser/fuzz/", &[], Tests::None),
    rule("hew-parser/", FRONTEND, Tests::Owner),
    rule("hew-expand/", FRONTEND, Tests::Owner),
    rule("hew-types/", FRONTEND, Tests::Owner),
    rule("hew-hir/", FRONTEND, Tests::Owner),
    rule("hew-sir/", FRONTEND, Tests::Owner),
    rule("hew-mir/", FRONTEND, Tests::Owner),
    rule("hew-compile/", FRONTEND, Tests::Owner),
    rule("hew-codegen-rs/", BACKEND, Tests::Owner),
    rule("hew-debug-abi/", BACKEND, Tests::Owner),
    rule(
        "hew-cli/",
        &[Acceptance, Suites, Docs, WasmHost],
        Tests::Owner,
    ),
    // Runtime and libraries.
    rule("hew-runtime/fuzz/", &[], Tests::None),
    rule("hew-runtime/", BACKEND, Tests::Owner),
    rule("hew-std/fuzz/", &[], Tests::None),
    rule("hew-std/", BACKEND, Tests::Owner),
    rule("hew-lib/", BACKEND, Tests::Filter("rdeps(hew-cli)")),
    rule("hew-native/", BACKEND, Tests::Filter("rdeps(hew-cli)")),
    rule("std/", FRONTEND, SOURCE_READERS),
    rule("hew-cabi/", SHARED, Tests::Owner),
    rule("hew-codec/fuzz/", &[], Tests::None),
    rule("hew-codec/", SHARED, Tests::Owner),
    rule("hew-calendar/", SHARED, Tests::Owner),
    rule("hew-auth/", SHARED, Tests::Owner),
    // Tools. The CLI links each one; select the CLI tests that use it.
    rule(
        "hew-analysis/",
        &[Playground],
        Tests::Filter(
            "package(hew-analysis) | package(hew-lsp) \
             | package(hew-cli) & (kind(lib) | binary(lsp_protocol) | binary(~diagnostic))",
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
        Tests::Filter("rdeps(hew-live) - package(hew-cli) | package(hew-cli) & binary(eval_prompt)"),
    ),
    rule(
        "hew-observe-protocol/",
        &[RuntimeChecks],
        Tests::Filter("rdeps(hew-observe-protocol) - package(hew-cli) | package(hew-cli) & kind(lib)"),
    ),
    rule(
        "hew-observe/",
        &[RuntimeChecks],
        Tests::Filter("package(hew-observe) | package(hew-cli) & kind(lib)"),
    ),
    rule(
        "hew-symbolize/",
        &[],
        Tests::Filter("package(hew-symbolize) | package(hew-cli) & (kind(lib) | binary(symbolize_e2e) | binary(compile_links_runtime))"),
    ),
    rule(
        "hew-pkg/",
        &[Acceptance],
        Tests::Filter(
            "package(hew-pkg) | package(hew-lsp) | package(hew-cli) \
             & (kind(lib) | binary(~pkg) | binary(~package) | binary(~manifest) \
             | binary(~wire) | binary(test_runner_e2e) | binary(lsp_protocol))",
        ),
    ),
    rule("hew-testutil/", &[Acceptance, WasmHost], Tests::Owner),
    rule("xtask/", &[Acceptance, WasmHost, Playground], Tests::Owner),
    rule("hew-capability-gen/", &[], Tests::Owner),
    rule("hew-parity-gen/", &[], Tests::Owner),
    rule("hew-wasm/", &[Playground, SandboxParity], Tests::None),
    rule("hew-sandbox-vm/", &[Playground, SandboxParity], Tests::None),
    rule("hew-wasm-host/", &[WasmHost], Tests::None),
    // Hew sources used as test inputs.
    rule(
        "tests/hew/",
        &[Suites, Corpus],
        Tests::Filter("package(hew-cli)"),
    ),
    rule(
        "tests/core-acceptance/",
        &[Acceptance, Corpus, WasmHost, Playground],
        SOURCE_READERS,
    ),
    rule("tests/host/", &[Acceptance], Tests::Filter("rdeps(hew-cli)")),
    rule("tests/extern-bytes/", &[Acceptance], Tests::None),
    rule("tests/package-install/", &[Acceptance], Tests::None),
    rule("tests/pkg-import/", &[Acceptance, Corpus], SOURCE_READERS),
    rule("tests/vertical-slice/", &[Corpus], SOURCE_READERS),
    rule("tests/perf/", &[Corpus], Tests::None),
    rule(
        "examples/",
        &[Corpus, Docs, Playground],
        Tests::Filter("rdeps(hew-types) | rdeps(hew-observe) | package(hew-live)"),
    ),
    // Proofs run in formal-verification.yml. Runtime tests share its models.
    rule("proofs/", &[], Tests::Filter("package(hew-runtime)")),
    // `hew explain` embeds these pages and a test runs their examples.
    rule(
        "docs/diagnostics/",
        &[Docs],
        Tests::Filter("package(hew-cli) & binary(error_pages_e2e) | package(xtask)"),
    ),
    rule("docs/", &[Docs], Tests::None),
    // `Clippy & format` and `Build tooling and checker tests` always run and
    // own the checks on everything below.
    rule("editors/", &[], Tests::None),
    rule("rules/", &[], Tests::None),
    rule("licenses/", &[], Tests::None),
    rule("installers/", &[], Tests::None),
    rule("tools/downstream/", &[], Tests::None),
    rule("scripts/tests/", &[], Tests::None),
    rule("scripts/miri-tests.sh", &[], Tests::None),
    rule("scripts/check-reference-links.py", &[Docs], Tests::None),
    rule("scripts/check-", &[], Tests::None),
    rule(".github/ISSUE_TEMPLATE/", &[], Tests::None),
    rule(".github/workflows/advisories.yml", &[], Tests::None),
    rule(".github/workflows/coverage.yml", &[], Tests::None),
    rule(".github/workflows/formal-", &[], Tests::None),
    rule(".github/workflows/freebsd", &[], Tests::None),
    rule(".github/workflows/nightly-", &[], Tests::None),
    rule(".github/workflows/observe-desktop-mac.yml", &[], Tests::None),
];

/// Which Kani features and mutation controls a verified runtime or proof path needs.
struct KaniRule {
    /// A path prefix. The first matching rule wins.
    prefix: &'static str,
    /// `proofs/runtime_protocols/run.py` features to verify.
    features: &'static [&'static str],
    /// `proofs/runtime_protocols/check_mutations.py --feature` controls to run.
    mutations: &'static [&'static str],
}

const fn kani_rule(
    prefix: &'static str,
    features: &'static [&'static str],
    mutations: &'static [&'static str],
) -> KaniRule {
    KaniRule {
        prefix,
        features,
        mutations,
    }
}

/// Cross-cutting fast Kani/Loom features run on PRs that edit shared proof
/// harness infrastructure (`lib.rs`, `environment.rs`, `run.py`, etc.), keeping
/// the PR check within its 15-minute time budget while nightly runs everything.
const PROOF_SHARED_FEATURES: &[&str] = &[
    "waker",
    "cancellation",
    "await",
    "read_slot",
    "supervisor",
    "managed_budget",
    "root_driver",
    "one_shot",
    "deadline",
    "heap",
    "executor",
    "reactor",
    "restart",
    "pipeline",
    "channel",
    "periodic",
    "wait_slot",
    "worker_wake",
];

const PROOF_SHARED_MUTATIONS: &[&str] = &[
    "waker",
    "cancellation",
    "await",
    "read_slot",
    "supervisor",
    "managed_budget",
    "root_driver",
    "one_shot",
    "heap",
    "executor",
    "executor_loom",
    "reactor_loom",
    "restart",
    "failure_properties",
    "periodic_loom",
    "wait_slot_loom",
    "worker_wake_loom",
];

const KANI_RULES: &[KaniRule] = &[
    // Timer family (`timer*`).
    kani_rule("hew-runtime/src/timer_actor", &["one_shot"], &["one_shot"]),
    kani_rule(
        "hew-runtime/src/timer_periodic",
        &["periodic"],
        &["periodic_loom"],
    ),
    kani_rule(
        "hew-runtime/src/timer_deadline.rs",
        &["deadline", "restart"],
        &["failure_properties"],
    ),
    kani_rule(
        "hew-runtime/src/timer_wheel.rs",
        &["timer", "reactor", "pipeline"],
        &["timer", "reactor_loom", "await_race", "sleep_teardown"],
    ),
    kani_rule("hew-runtime/src/timer", &["timer", "pipeline"], &["timer"]),
    // Vector family (`vec*`) and sized-block C-ABI allocator.
    kani_rule(
        "hew-runtime/src/vec/managed.rs",
        &["vector"],
        &["vector_width"],
    ),
    kani_rule(
        "hew-runtime/src/vec",
        &["vector"],
        &["vector", "vector_width"],
    ),
    kani_rule(
        "hew-cabi/src/mem.rs",
        &["heap", "vector"],
        &["heap", "vector"],
    ),
    // Mailbox family (`mailbox*`).
    kani_rule(
        "hew-runtime/src/mailbox",
        &["read_slot", "waker"],
        &["read_slot", "waker"],
    ),
    // Supervisor family (`supervisor/*`).
    kani_rule(
        "hew-runtime/src/supervisor/restart_policy.rs",
        &["restart", "supervisor"],
        &["failure_properties", "supervisor"],
    ),
    kani_rule(
        "hew-runtime/src/supervisor/",
        &["supervisor", "restart"],
        &["supervisor", "restart", "failure_properties"],
    ),
    // Waker family (`wake*`).
    kani_rule("hew-runtime/src/waker_target.rs", &["waker"], &["waker"]),
    kani_rule(
        "hew-runtime/src/wake",
        &["waker", "worker_wake"],
        &["waker", "worker_wake_loom"],
    ),
    // Cancellation family (`cancel_token*`).
    kani_rule(
        "hew-runtime/src/cancel_token",
        &["cancellation"],
        &["cancellation", "cancellation_delivery"],
    ),
    // Channel core (`channel_core.rs` and `channel_core/*`).
    kani_rule(
        "hew-runtime/src/channel_core",
        &["channel"],
        &["channel_loom"],
    ),
    // Specific proof harnesses and hosts under `proofs/runtime_protocols/`.
    kani_rule(
        "proofs/runtime_protocols/src/vector",
        &["vector"],
        &["vector", "vector_width"],
    ),
    kani_rule(
        "proofs/runtime_protocols/check_vector_widths.py",
        &["vector"],
        &["vector_width"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/wake.rs",
        &["waker"],
        &["waker"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/worker_wake",
        &["worker_wake"],
        &["worker_wake_loom"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/one_shot.rs",
        &["one_shot"],
        &["one_shot"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/periodic",
        &["periodic"],
        &["periodic_loom"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/reactor",
        &["reactor"],
        &["reactor_loom"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/executor",
        &["executor"],
        &["executor", "executor_loom"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/fault",
        &["fault_records"],
        &["fault_records", "fault_loom"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/restart",
        &["restart"],
        &["restart", "failure_properties"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/timer_deadline",
        &["deadline", "restart"],
        &["failure_properties"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/wheel_registration.rs",
        &["timer"],
        &["timer"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/channel",
        &["channel"],
        &["channel_loom"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/root_driver.rs",
        &["root_driver"],
        &["root_driver"],
    ),
    kani_rule("proofs/runtime_protocols/src/heap.rs", &["heap"], &["heap"]),
    kani_rule(
        "proofs/runtime_protocols/src/pin_release.rs",
        &["supervisor"],
        &["supervisor"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/wait_slot.rs",
        &["wait_slot"],
        &["wait_slot_loom"],
    ),
    kani_rule("proofs/runtime_protocols/src/pipeline", &["pipeline"], &[]),
    kani_rule(
        "proofs/runtime_protocols/src/concurrent.rs",
        &["cancellation", "await", "timer"],
        &["cancellation_delivery", "await_race", "sleep_teardown"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/lifecycle.rs",
        &["semaphore", "read_slot", "supervisor", "managed_budget"],
        &["semaphore", "read_slot", "supervisor", "managed_budget"],
    ),
    kani_rule(
        "proofs/runtime_protocols/src/checks.rs",
        &[
            "waker",
            "cancellation",
            "await",
            "timer",
            "read_slot",
            "supervisor",
            "managed_budget",
        ],
        &[
            "waker",
            "cancellation",
            "await",
            "timer",
            "read_slot",
            "supervisor",
            "managed_budget",
        ],
    ),
    // Shared harness infrastructure under `proofs/runtime_protocols/`.
    kani_rule(
        "proofs/runtime_protocols/",
        PROOF_SHARED_FEATURES,
        PROOF_SHARED_MUTATIONS,
    ),
];

/// The tests to run for one change.
#[derive(Debug, PartialEq, Eq)]
pub struct Plan {
    full: bool,
    lanes: BTreeSet<Lane>,
    filters: BTreeSet<String>,
    /// Paths that selected the full plan because no rule names them.
    unknown: Vec<String>,
    /// Targeted `proofs/runtime_protocols/run.py` features selected for PR verification.
    kani_features: BTreeSet<&'static str>,
    /// Targeted `proofs/runtime_protocols/check_mutations.py` features selected for PR verification.
    kani_mutations: BTreeSet<&'static str>,
}

impl Plan {
    /// Every lane and every test.
    #[must_use]
    pub fn full() -> Self {
        Self {
            full: true,
            lanes: Lane::ALL.into(),
            filters: BTreeSet::new(),
            unknown: Vec::new(),
            kani_features: BTreeSet::new(),
            kani_mutations: BTreeSet::new(),
        }
    }

    /// The plan for a change to these repository-relative paths.
    pub fn for_paths<'a>(paths: impl IntoIterator<Item = &'a str>) -> Self {
        let mut plan = Self {
            full: false,
            lanes: BTreeSet::new(),
            filters: BTreeSet::new(),
            unknown: Vec::new(),
            kani_features: BTreeSet::new(),
            kani_mutations: BTreeSet::new(),
        };
        for path in paths {
            plan.add(path);
        }
        if !plan.unknown.is_empty() {
            plan = Self {
                unknown: plan.unknown,
                kani_features: plan.kani_features,
                kani_mutations: plan.kani_mutations,
                ..Self::full()
            };
        }
        plan
    }

    fn add_kani(&mut self, path: &str) {
        if Path::new(path).extension().is_some_and(|ext| ext == "md") {
            return;
        }
        if let Some(rule) = KANI_RULES.iter().find(|rule| path.starts_with(rule.prefix)) {
            self.kani_features.extend(rule.features);
            self.kani_mutations.extend(rule.mutations);
        }
    }

    fn add(&mut self, path: &str) {
        self.add_kani(path);
        if path.ends_with("/Cargo.toml") {
            // Holds the check that build scripts share the CLI's crates.
            self.filters.insert("package(hew-testutil)".to_owned());
        }
        // Changing one integration test file selects that binary alone.
        if let Some((package, binary)) = integration_test(path) {
            if package != "hew-wasm" {
                self.filters
                    .insert(format!("binary_id({package}::{binary})"));
                return;
            }
        }
        // Fixtures and helpers beside a crate's tests serve that crate.
        if let Some((package, _)) = path.split_once("/tests/") {
            if package.starts_with("hew-") && !package.contains('/') && package != "hew-wasm" {
                self.filters.insert(format!("package({package})"));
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
                let package = path.split('/').next().expect("rule prefix names a crate");
                self.filters.insert(format!("rdeps({package})"));
            }
            Tests::Filter(filter) => {
                self.filters.insert(filter.to_owned());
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

    /// Targeted `proofs/runtime_protocols/run.py` features selected for this change.
    #[must_use]
    pub fn kani_features(&self) -> &BTreeSet<&'static str> {
        &self.kani_features
    }

    /// Targeted `proofs/runtime_protocols/check_mutations.py` features selected for this change.
    #[must_use]
    pub fn kani_mutations(&self) -> &BTreeSet<&'static str> {
        &self.kani_mutations
    }

    /// The nextest filterset, `None` when no workspace test is needed.
    #[must_use]
    pub fn nextest(&self) -> Option<String> {
        if self.full {
            return Some(format!("all() - {NODE_HOST}"));
        }
        if self.filters.is_empty() {
            return None;
        }
        let selected: Vec<_> = self
            .filters
            .iter()
            .map(|filter| format!("({filter})"))
            .collect();
        // Statically linked WASI modules repeat, at both levels, the cases
        // that the browser host runs as side modules. A few shards keep
        // static linking and wasmtime covered; main runs all of them.
        Some(format!(
            "({}) - {NODE_HOST} - test(/^wasi_manifest_shard_\\d*[1-9]::o[02]/)",
            selected.join(" | ")
        ))
    }
}

/// The side modules under Node, which [`Lane::WasmHost`] runs. No filterset
/// here may contain `$`, because Make would expand it.
const NODE_HOST: &str = r"test(/^wasi_manifest_shard_\d+::host_/)";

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
        let browser_package = self.runs(Playground) || self.runs(SandboxParity);
        writeln!(f, "browser_package={browser_package}")?;
        let compiler = test_programs || self.lanes.iter().any(|lane| lane.needs_compiler());
        writeln!(f, "test_programs={test_programs}")?;
        writeln!(f, "compiler={compiler}")?;
        writeln!(f, "nextest={}", nextest.unwrap_or_default())?;
        let kani_features: Vec<_> = self.kani_features.iter().copied().collect();
        let kani_mutations: Vec<_> = self.kani_mutations.iter().copied().collect();
        writeln!(f, "kani_features={}", kani_features.join(" "))?;
        writeln!(f, "kani_mutations={}", kani_mutations.join(" "))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn root() -> &'static Path {
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .expect("workspace root")
    }

    #[test]
    fn a_compiler_change_runs_the_programs_and_its_dependents() {
        let plan = Plan::for_paths(["hew-sir/src/lower.rs"]);
        assert!(plan.runs(Lane::Acceptance) && plan.runs(Lane::Suites));
        assert!(!plan.runs(Lane::Arm64) && !plan.is_full());
        assert!(plan.nextest().unwrap().contains("rdeps(hew-sir)"));
    }

    #[test]
    fn a_test_file_selects_only_its_binary() {
        let plan = Plan::for_paths(["hew-cli/tests/await_e2e.rs"]);
        assert!(Lane::ALL.iter().all(|&lane| !plan.runs(lane)));
        assert!(plan
            .nextest()
            .unwrap()
            .starts_with("((binary_id(hew-cli::await_e2e)))"));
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
            let path = root().join(rule.prefix);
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

    #[test]
    fn filtersets_pass_through_make_and_the_shell() {
        let everything = Plan::for_paths(RULES.iter().map(|rule| rule.prefix));
        for plan in [everything, Plan::full()] {
            let filter = plan.nextest().expect("tests");
            assert!(!filter.contains(['$', '\'', '"', '`', '\n']), "{filter}");
        }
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
        for entry in std::fs::read_dir(root()).expect("workspace root") {
            let name = entry.expect("entry").file_name();
            let name = name.to_str().expect("UTF-8 name");
            if root().join(name).join("Cargo.toml").is_file() {
                assert!(
                    Plan::for_paths([format!("{name}/src/lib.rs").as_str()])
                        .unknown()
                        .is_empty(),
                    "{name} has no test-plan rule"
                );
            }
        }
    }

    #[test]
    fn verified_runtime_modules_select_only_their_kani_features_and_mutants() {
        let cases: &[(&str, &[&str], &[&str])] = &[
            (
                "hew-runtime/src/timer_actor/protocol.rs",
                &["one_shot"],
                &["one_shot"],
            ),
            (
                "hew-runtime/src/timer_periodic/entry.rs",
                &["periodic"],
                &["periodic_loom"],
            ),
            (
                "hew-runtime/src/timer_deadline.rs",
                &["deadline", "restart"],
                &["failure_properties"],
            ),
            (
                "hew-runtime/src/timer_wheel.rs",
                &["pipeline", "reactor", "timer"],
                &["await_race", "reactor_loom", "sleep_teardown", "timer"],
            ),
            (
                "hew-runtime/src/timer_index.rs",
                &["pipeline", "timer"],
                &["timer"],
            ),
            (
                "hew-runtime/src/vec.rs",
                &["vector"],
                &["vector", "vector_width"],
            ),
            (
                "hew-runtime/src/vec/bounds.rs",
                &["vector"],
                &["vector", "vector_width"],
            ),
            (
                "hew-runtime/src/vec/managed.rs",
                &["vector"],
                &["vector_width"],
            ),
            (
                "hew-runtime/src/mailbox.rs",
                &["read_slot", "waker"],
                &["read_slot", "waker"],
            ),
            (
                "hew-runtime/src/supervisor/restart_history.rs",
                &["restart", "supervisor"],
                &["failure_properties", "restart", "supervisor"],
            ),
            (
                "hew-runtime/src/supervisor/restart_policy.rs",
                &["restart", "supervisor"],
                &["failure_properties", "supervisor"],
            ),
            ("hew-runtime/src/waker_target.rs", &["waker"], &["waker"]),
            (
                "hew-runtime/src/wake.rs",
                &["waker", "worker_wake"],
                &["waker", "worker_wake_loom"],
            ),
            (
                "hew-runtime/src/cancel_token.rs",
                &["cancellation"],
                &["cancellation", "cancellation_delivery"],
            ),
            (
                "hew-runtime/src/channel_core/typed.rs",
                &["channel"],
                &["channel_loom"],
            ),
            (
                "proofs/runtime_protocols/src/vector.rs",
                &["vector"],
                &["vector", "vector_width"],
            ),
            (
                "proofs/runtime_protocols/src/one_shot.rs",
                &["one_shot"],
                &["one_shot"],
            ),
        ];

        for &(path, expected_features, expected_mutations) in cases {
            let plan = Plan::for_paths([path]);
            let features: Vec<_> = plan.kani_features().iter().copied().collect();
            let mutations: Vec<_> = plan.kani_mutations().iter().copied().collect();
            assert_eq!(features, expected_features, "kani_features for {path}");
            assert_eq!(mutations, expected_mutations, "kani_mutations for {path}");
        }
    }

    #[test]
    fn unverified_paths_docs_and_full_plan_select_no_kani_checks() {
        for path in [
            "hew-cli/src/main.rs",
            "hew-runtime/src/string.rs",
            "proofs/runtime_protocols/README.md",
            "CHANGELOG.md",
        ] {
            let plan = Plan::for_paths([path]);
            assert!(
                plan.kani_features().is_empty(),
                "{path} should not select Kani features"
            );
            assert!(
                plan.kani_mutations().is_empty(),
                "{path} should not select Kani mutations"
            );
        }

        let full = Plan::full();
        assert!(full.kani_features().is_empty());
        assert!(full.kani_mutations().is_empty());
    }

    #[test]
    fn kani_selection_unions_multiple_files_and_survives_full_lane_fallback() {
        let plan = Plan::for_paths([
            ".github/workflows/ci.yml",
            "hew-runtime/src/waker_target.rs",
            "hew-runtime/src/cancel_token.rs",
        ]);
        assert!(plan.is_full(), "ci.yml promotes normal lanes to full");
        let features: Vec<_> = plan.kani_features().iter().copied().collect();
        let mutations: Vec<_> = plan.kani_mutations().iter().copied().collect();
        assert_eq!(features, ["cancellation", "waker"]);
        assert_eq!(
            mutations,
            ["cancellation", "cancellation_delivery", "waker"]
        );

        let rendered = plan.to_string();
        assert!(rendered.contains("kani_features=cancellation waker\n"));
        assert!(rendered.contains("kani_mutations=cancellation cancellation_delivery waker\n"));
    }

    #[test]
    fn every_kani_rule_names_an_existing_path_and_can_match() {
        for (index, rule) in KANI_RULES.iter().enumerate() {
            let path = root().join(rule.prefix);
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
                "Kani rule for {} matches nothing",
                rule.prefix
            );
            assert!(
                !KANI_RULES[..index]
                    .iter()
                    .any(|earlier| rule.prefix.starts_with(earlier.prefix)),
                "an earlier Kani rule hides {}",
                rule.prefix
            );
            for token in rule.features.iter().chain(rule.mutations.iter()) {
                assert!(
                    !token.is_empty()
                        && token
                            .bytes()
                            .all(|b| b.is_ascii_alphanumeric() || b == b'_'),
                    "invalid Kani feature token {token:?} in rule {}",
                    rule.prefix
                );
            }
        }
    }
}
