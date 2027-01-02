# Contributing to Hew

Thank you for your interest in contributing to Hew! This document covers how to get started.

## Getting Started

1. Fork and clone the repository
2. Install the [prerequisites](README.md#prerequisites), including Python 3.12 or newer.
   On Ubuntu 24.04, `scripts/dev-setup.sh` installs all of them; the
   `.devcontainer/` image has them preinstalled. [AGENTS.md](AGENTS.md) is a
   short guide to the repository and its inner loop.
3. Build from source: `make`
4. Run the tests your changes can affect: `make test-affected`

See the [Building from Source](README.md#building-from-source) section of the README for detailed setup instructions.
Makefile targets fail fast if `python3` resolves to an older interpreter; point them at
the installed interpreter with `make PYTHON=/path/to/python3.12 <target>` if necessary.

## Development Workflow

1. Create a branch for your work
2. Make your changes
3. Run the focused checks for the changed behaviour, then the relevant integration suites
4. Run `make lint` to check for warnings
5. Submit a pull request

PR titles, PR bodies, and commit messages are part of the permanent project history.
Keep them free of model names, AI session links and ids, "Requested by" lines, orchestration jargon, and internal-only path references such as `.claude/`.

### Engineering invariants

[`docs/internal/engineering-invariants.md`](docs/internal/engineering-invariants.md)
records durable principles for design and review. Language and runtime
semantics belong in the specifications; contribution process belongs here and
in the applicable skills.

Key boundary checks most contributors encounter:

- **`serializer-fail-closed` (P0):** FFI and wire boundaries must reject unsupported shapes rather than silently omit values.
- **`checker-output-boundary` (P0):** Reject unresolved `Ty::Var` and missing checker metadata at `check_program` output. Serialize/codegen should consume checker-authoritative types instead of reconstructing them from AST fallbacks.
- **`native-wasm-parity` (P1):** New runtime behaviour (channels, timers, actors) needs native and WASM execution coverage wherever the target supports it. An intentional target limitation belongs in the typed feature disposition in `wasm-capability-manifest.toml` and needs a focused negative compile/runtime test; source comments are not a substitute for behavior. See [`docs/wasm-capability-matrix.md`](docs/wasm-capability-matrix.md) for the generated Tier 1 / Tier 2 feature table.
- **`test-runner-trust` (P1):** Changes to discovery, reporting, or timeout in `hew test` must keep the runner fail-closed on parse errors and preserve stable ordering.

## What to Work On

- The [roadmap](docs/roadmap.md) says what each coming release is for
- Check [open issues](https://github.com/hew-lang/hew/issues) for current work. Beginner-friendly tasks are not always available; ask in [GitHub Discussions](https://github.com/orgs/hew-lang/discussions) if you need help choosing a first contribution.
- Bug reports and fixes are always welcome
- For larger features or design changes, please open an issue first to discuss the approach

## Code Style

- **Rust:** Follow standard `rustfmt` conventions. Use `make lint-rust` for formatting checks and Clippy.
- **Commit messages:** Use imperative mood ("Add feature" not "Added feature"). Keep the first line under 72 characters.
- **Commit style:** Follow [COMMIT_STYLE.md](COMMIT_STYLE.md) for the required Conventional Commit header shape, imperative subject voice, and rationale-first body style.
- **Stdlib integer surface:** Every `pub fn` parameter and return type in `std/**/*.hew` uses an explicit-width integer (`i64`, `u64`, `isize`, etc.). The removed aliases `int`/`uint` are not valid type names. See [`docs/stdlib-style-contract.md`](docs/stdlib-style-contract.md) for the full contract and examples.

## Formatting

All code should pass the project's formatters (`rustfmt`, `clang-format`,
`taplo`, `shfmt`, `prettier`). Hooks are managed by the development environment;
linked worktrees share that configuration. Do not install replacement hooks or
set a repository-local `core.hooksPath`. Project formatting behaviour belongs
in the existing formatting scripts. The pre-commit hook uses only the prettier
version that `web/hew-wasm-host/package.json` pins
(`npm --prefix web/hew-wasm-host ci --ignore-scripts` installs it) and the
clang-format of the LLVM release in `llvm-version.env`. Without them it says so
and leaves the files as they are.

#### Pre-push gate

The pre-push hook, which `make pre-push` also runs, checks what a push can
rule out in a minute or two:

- the message of every commit since `origin/main`, and the title of an open
  pull request;
- `cargo fmt`, the shell-script lint and `actionlint`;
- Clippy on the crates whose Rust code changed, with their tests;
- the runtime fuzz seeds, when the code that encodes them changed.

It then names the other hew-lang repositories that use what the change
touches. Run `make preflight` in each before you push the change. The crate
and repository rules are in `dev/hew-testutil/src/push_plan.rs`.

`scripts/dev-setup.sh` installs the hooks; elsewhere run `make install-hooks`
once per clone. It works beside a global `core.hooksPath` dispatcher and
leaves that setting alone. The hook does not run tests or lint the crates that
depend on a changed one: `make test-affected` does the first and `make lint`
the second.

Use `make preflight` at a broad integration boundary. During implementation,
run checks that exercise the changed behaviour and `make lint` before pushing
code. Report the revision, failures and skips actually observed; a passing
subset does not establish that the full compiler or CI is green.

If formatting fails, run `cargo fmt --all`; if a script or workflow check
fails, run `make shell-script-lint` or `make actionlint` for the focused
diagnostic. If the seeds are stale after an intended wire change, run
`HEW_FUZZ_WRITE_SEEDS=1 make fuzz-seeds-check` and commit them. There is no environment-based exemption and no `--no-verify`
bypass.

## Build System

Cargo is authoritative for compiling individual Rust crates. The Makefile is
authoritative for complete Hew artifacts and verification gates; use its
targets instead of reconstructing package/profile combinations by hand.
`xtask` is intentionally limited to automation that consumes Hew's Rust APIs
directly and does not define a competing build graph. Run `make help` for the
available targets; each documented target carries a `## Section: purpose`
annotation on its rule line, and an annotation without a known section fails
`make help`.

`scripts/` holds the helpers that Make targets, CI workflows and the release
process call, with their self-tests in `scripts/tests/` and shared shell and
Python code in `scripts/lib/`. `tools/` holds the pinned structural-lint
configuration and downstream syntax synchronization utilities. Prefer a
Makefile target for a public workflow and keep its implementation in a helper
only when it needs more than a simple command. Delete a helper once no target,
workflow or documented developer workflow calls it.

## Testing

### Test suite overview

| Suite             | Command                       | Scope                                                                                            | Speed  |
| ----------------- | ----------------------------- | ------------------------------------------------------------------------------------------------ | ------ |
| Affected tests    | `make test-affected`          | Rust tests that this branch's changes can affect                                                 | medium |
| Seeded repeats    | `make test-schedules`         | One hew-cli test under many schedules: `FILTER='test(name)' SCHEDULES=50`; `SEED=` replays one   | short  |
| Rust ratchet      | `make test`                   | Rust tests compared with the known-failure set                                                   | medium |
| Strict Rust       | `make test-strict`            | Selected Rust tests with no known-failure allowance                                              | medium |
| Native acceptance | `make core-acceptance`        | Retained source/ABI cases with their specified outcomes at O0 and O2                             | medium |
| Native safety     | `make core-safety`            | Instrumented ownership and lifecycle cases                                                       | medium |
| Runtime races     | `make runtime-races`          | The runtime's unit tests under TSan, in rounds with random pauses                                | long   |
| Races             | `make core-races`             | Acceptance programs on worker threads: TSan (not Windows), random pauses, one lock order (Linux) | long   |
| Interrupts        | `make core-interrupts`        | Acceptance programs stopped by a signal at random moments: each must end, and not by a crash     | long   |
| Starved programs  | `make core-starved`           | Acceptance programs given less than a millisecond at a time: each must do what its case says     | long   |
| Memory accounts   | `make core-accounts`          | Acceptance programs where every actor and `main` has a memory account: no wrong or lost charge   | medium |
| Compiler pipeline | `make test-compiler-pipeline` | Lexer through CLI and package consumers                                                          | medium |
| Runtime (no-net)  | `make test-runtime-unit`      | `hew-runtime` unit + integration tests, without QUIC/TLS/profiler stack (~3× faster compile)     | fast   |
| Hew test files    | `make test-hew-ratchet`       | `tests/hew/` via `hew test`, ratcheted against `tests/expected-failures.tsv` (suite `hew-suite`) | medium |

Use `test-runtime-unit` for no-network runtime iteration and `test-compiler-pipeline` for compiler iteration. Run `make test-affected` before opening a PR.

`make test-affected` and pull-request CI choose tests from the changed files
with the rules in `dev/hew-testutil/src/test_plan.rs`. A path without a rule runs
everything. Main runs the whole suite on its newest commit, and reports a
failure in the issue "CI is failing on main". A pull request doesn't need the
whole suite to merge. To run it on a branch anyway, start the CI workflow by
hand there, or give its pull request the `full-ci` label before the next push;
CI takes the label off once that run has started.

### Changing Hew syntax

`hew-lexer`/`hew-parser` are the grammar authority; `tree-sitter-hew` (a
sibling repo used by editor tooling) is a mirror pinned in
`tools/downstream/tree-sitter.lock`. A PR that adds or changes syntax:

1. Updates `tree-sitter-hew/grammar.js` to match (a separate repo; see
   ["Downstream grammar sync"](docs/release-runbook.md#downstream-grammar-sync)
   for the full sibling chain: tree-sitter-hew, vscode-hew, vim-hew, hew.sh,
   hew.run), pushes that change, and bumps `tools/downstream/tree-sitter.lock`'s
   `commit` (and `npm` once a new package version is published) to match —
   in the same PR, not a follow-up.
2. Runs `make downstream-check` (`scripts/sync-downstream.sh --check`),
   which reports drift against `docs/syntax-data.json` for whichever
   sibling repos are checked out next to this one.

`make test-runtime-unit` runs runtime tests with `--no-default-features` for
work that does not require QUIC, TLS or profiler features. To exercise the
default runtime features, use
`make test-strict NEXTEST_WORKSPACE_SELECTION_ARGS='-p hew-runtime'`.
Neither selection substitutes for source-level native execution when changing
compiler/runtime interactions.

Use `make test-debugger` for live Hew and runtime debugging. Its `debugger`
profile includes full debug information in the binaries, so moving a fixture
does not leave references to cached split-DWARF files. Ordinary development
builds retain their smaller line-table-only profile. Narrow the selection with
`DEBUGGER_TEST_ARGS='-E test(debugger_names_suspended_actor_handler_frame_at_runtime_boundary)'`.

`make preflight` runs the lint graph, `wasm-host-test` and the same Make-owned
test groups as Linux CI. Use it for changes across the compiler and runtime.
Real-browser side-module execution (`make wasm-host-browser-test`, which CI
runs on Chromium and WebKit in its `wasm-host` job) is opt-in locally because
Playwright browsers are not installed by `scripts/dev-setup.sh` — install them
with `npx --prefix web/hew-wasm-host playwright install --with-deps chromium webkit`
before running that target.

### E2E test workflow

When adding new language features, add an end-to-end test:

1. Create a `.hew` source file under `tests/hew/`.
2. Run it via `make test-hew-ratchet` (`hew test tests/hew/`, compared against the tracked expected-failure set).
3. **WASM parity** (see the parity principle in [`docs/internal/engineering-invariants.md`](docs/internal/engineering-invariants.md)): run the same `.hew` behaviour through native and `wasi_run_e2e` coverage wherever the target supports it. If a capability is intentionally unavailable on WASM, classify it in `wasm-capability-manifest.toml` and add a focused test proving the compiler rejects or diagnoses it before link/runtime failure.
4. Add focused type-checker tests under `compiler/hew-types/src/check/tests/` for new type rules.

For the native core, put focused executable contracts in
`tests/core-acceptance/cases/` and run them through `make core-acceptance`.
Use `make test-doc-examples` when changing guide examples or standard-library
docblocks. Do not turn an obsolete spelling or diagnostic expectation into a
permanent language restriction to satisfy an old fixture.

### WASM / native parity

New runtime behaviour — channels, ask/reply, timers, schedulers, bounded execution — must ship with native and WASM behaviour coverage wherever the target supports it. Apply the parity principle in [`docs/internal/engineering-invariants.md`](docs/internal/engineering-invariants.md):

- Exercise supported behaviour through shared source corpora and WASI E2E tests. For an intentional platform limitation, add or update the typed feature disposition in `wasm-capability-manifest.toml` and prove its diagnostic with a focused negative test.
- Classify new runtime exports in `scripts/runtime-export-classification.toml`
  and record their target disposition. Source-declarable exports and compiler-private
  entry points have different contracts. Use the Make-owned ABI checks and
  describe ownership from the actual boundary, not from a symbol count.
- Add contract tests for timeout, cancel, and budget edges.
- Document intentional divergence where parity cannot land yet.
- Consult [`docs/wasm-capability-matrix.md`](docs/wasm-capability-matrix.md) for the canonical Tier 1 / Tier 2 split and the current disposition (pass / warn / reject) for each feature. The checker enforces these dispositions automatically when `--target=wasm32-wasi` is used.

## License

By contributing, you agree that your contributions will be licensed under the same terms as the project: MIT OR Apache-2.0.
