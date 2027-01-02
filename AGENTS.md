# Hew — Agent Instructions

The Hew compiler, runtime, standard library, package manager and language
server, in one Cargo workspace driven by a Makefile. Mechanical rules live in
`make lint` (`make structural-lint`, `make architecture-contracts`,
`scripts/check-commit-msg.py`); this file holds the judgment, authority and
facts those checks cannot enforce, and the short path to a working change.
[CONTRIBUTING.md](CONTRIBUTING.md) has the full contribution rules and
`make help` lists every target.

## Judgment

- **Decision split & posture:** The user owns language feel, surface design,
  and tradeoffs (bring complete examples, an alternative, and a recommendation;
  silence is not approval). You own implementation and validation within
  approved scope. Pre-1.0: prefer compiler inference/automatic cleanup over
  manual bookkeeping; fix in-scope defects you locate rather than deferring
  them; delete superseded code in the same change.
- **Validation & parity:** Language-behaviour changes require execution proof.
  Browser parity means successful compilation and matching execution, not
  matching refusals or skips. Report exact revision, scope, and platform tested;
  never call CI green from a subset.
- **Multi-agent & host safety:** Never run `git checkout --`, `git restore`,
  `git reset --hard`, `git clean`, or `git stash drop` on files you did not
  modify; never `git add -f`. Never set repo-local `core.hooksPath` (hooks are
  managed externally).
- **Conventions:** Use Canadian Press English (`colour`, `behaviour`,
  `neighbour`, `centre`, `-ize`) in commits, PRs, docs, comments, and tests.
- **References:** `docs/specs/HEW-SPEC-2026.md` (§1.1 Tenets, §1.3 Budgets, Appendix A), `docs/diagrams.md`,
  `docs/internal/engineering-invariants.md`, `docs/roadmap.md` (what each
  release is for).

## Environment

On Ubuntu 24.04 (x86_64 or arm64), `scripts/dev-setup.sh` installs the whole
toolchain from the repository's pins: LLVM (`llvm-version.env`), Rust
(`rust-toolchain.toml`), and wasm-pack, Binaryen, wasmtime, cargo-nextest,
ShellCheck, actionlint and Node.js (`tools/toolchain.env`). It takes about
five minutes, verifies every download, and skips whatever is already
installed. Open a new shell afterwards, or `. /etc/profile.d/hew-dev.sh`.
`scripts/dev-setup.sh --check` reports what is missing.

The same setup is published as the `ghcr.io/hew-lang/hew-dev` image and used
by `.devcontainer/`:

```sh
docker run --rm -it -v "$PWD:/work" -w /work ghcr.io/hew-lang/hew-dev make all
```

Debugger tests need ptrace: give a container `--cap-add=SYS_PTRACE`.

## Map

Crates live in `compiler/`, `runtime/`, `tools/`, `web/` (what runs in a
browser), `dev/` (what only this repository uses) and `extras/`, each in a
directory with its package's name. The compiler pipeline, in order:

| Crate                     | Role                                                                 |
| ------------------------- | -------------------------------------------------------------------- |
| `hew-lexer`, `hew-parser` | Tokens and AST. The grammar authority; `tree-sitter-hew` mirrors it. |
| `hew-expand`              | Declarative macro expansion                                          |
| `hew-types`               | Type checker; most user-facing diagnostics come from here            |
| `hew-hir`                 | Resolved HIR                                                         |
| `hew-sir`                 | Value-oriented semantic SSA; ownership and resource effects          |
| `hew-mir`                 | Verified physical MIR                                                |
| `hew-codegen`             | Shared physical lowering and default LLVM object emission            |
| `hew-wasm-ir`             | Rust SSA builder, coroutine splitting and WASI side-module emission  |
| `hew-codegen-wasm`        | Shared physical lowering compiled against the Rust builder           |
| `hew-browser-compiler`    | Opt-in source-to-WASI compiler for Rust hosts and browsers           |
| `hew-compile`             | Runs the frontend pipeline                                           |
| `hew-cli`                 | The `hew` binary: build, run, test, fmt, eval, pkg, lsp              |

Runtime and libraries: `hew-runtime` (actor runtime, also built for WASI),
`hew-supervision` (decides restarts, stops and give-ups for the runtime),
`hew-std` and `std/` (standard library: `.hew` sources plus Rust FFI),
`hew-native` (runtime and std as one native archive, `libhew.a`), `hew-cabi`
(C ABI), `hew-codec` (serialization formats). Tooling: `hew-pkg`, `hew-lsp`,
`hew-analysis`, `hew-observe`, `hew-live`, `hew-wasm` (editor
analysis in a page), `hew-browser-compiler` (the compiler in a page),
`hew-wasm-host` (runs compiled side modules in browsers and Node), `xtask`.

Specifications live in `docs/specs/` (the core language is
`HEW-SPEC-2026.md`, the standard library `HEW-STD-SPEC.md` and the cluster mesh
`HEW-DIST-SPEC.md`), the guide in `docs/hew-language-guide.md`, and
generated diagnostics documentation in `docs/diagnostics/`.

## Inner loop

Cargo builds individual crates; the Makefile owns complete artifacts and
gates. Start narrow and widen:

```sh
cargo nextest run -p hew-types              # one crate
cargo nextest run -p hew-types -E 'test(name_fragment)'
make hew-native                             # debug compiler, runtime and std
target/debug/hew check file.hew             # type-check only; needs no libhew.a
target/debug/hew run file.hew
make test-compiler-pipeline                 # lexer through CLI
make test-runtime-unit                      # runtime without QUIC/TLS (fast)
make core-acceptance                        # native acceptance cases, O0 and O2
make test-hew-ratchet                       # tests/hew/ through `hew test`
make lint                                   # rustfmt, Clippy, source contracts, hew fmt
make test-affected                          # the workspace tests this branch can affect
make test                                   # whole workspace, ratcheted
make preflight                              # the local equivalent of Linux CI
```

Before every push, `make pre-push` checks commit messages, formatting, Clippy
on the changed crates and the fuzz seeds, and names the sibling repositories
the change affects; run `make preflight` in each of those. The pre-push hook
runs the same script (`make install-hooks`, which `scripts/dev-setup.sh` does
for you).

Before a pull request, run the focused tests, `make lint` and
`make test-affected`. Leave the whole suite to CI, which runs it on main;
run `make test` or `make preflight` for changes that reach across crates in
ways the plan cannot see.

`make test` and the other ratcheted suites compare against
`tests/expected-failures.tsv`, one ledger for nextest, core-acceptance,
hew-suite and corpus. An unlisted failure fails the run. A listed test that
now passes is reported for cleanup: delete its row. Do not add a row to make
a new failure pass.

Regenerate checked-in outputs with their Make targets rather than by hand:
`make baselines`, `make diagnostics-docs`, `make observe-protocol-generate`,
`make node-protocol`. Each has a `-check` counterpart that CI runs.

## Waiting

Wait for the event, not in a `sleep` loop: a loop reads the same state again
and again, and it notices late. Start one command that ends when the work does,
in the background if your tools report its exit:

```sh
gh run watch RUN_ID --exit-status           # a workflow run
gh pr checks NUMBER --watch --fail-fast     # a pull request's checks
tail --pid=PID -f /dev/null                 # a process someone else started
```

To test a fix for one macOS or Windows failure, run that test alone, on the
branch, instead of the whole nightly:

```sh
gh workflow run nightly-macos-windows.yml --ref BRANCH \
  -f platform=windows -f tests='test(=name)'   # or -f acceptance-case=ID
```

## Changes that carry obligations

- **Syntax:** update `tree-sitter-hew` in the same PR and bump
  `tools/downstream/tree-sitter.lock`; see CONTRIBUTING's "Changing Hew
  syntax".
- **Runtime behaviour:** native and WASI coverage, or a typed disposition in
  `wasm-capability-manifest.toml` with a negative test
  ([engineering invariants](docs/internal/engineering-invariants.md)).
- **New runtime exports:** classify them in
  `scripts/runtime-export-classification.toml`.
- **Breaking changes:** anything that can stop an existing program, package,
  build, C embedder or peer from working gets a migration entry in
  `changes/<topic>.breaking.md` (Source, Behaviour, or Native/ABI/wire) and a
  line under `### Changed (breaking)` in `changes/<topic>.md`.
  Adding a variant to a public enum counts.
- **Changelog:** a change a Hew user can see gets an entry in
  `changes/<topic>.md`, not in CHANGELOG.md or BREAKING.md directly, except
  on a release's fix branch. See [changes/README.md](changes/README.md).
- **Diagnostics:** wording is user-facing; update the spec and guide where
  they quote it, and keep `make spec-tables-check` passing.
- **Toolchain pins:** edit `llvm-version.env`, `rust-toolchain.toml` or
  `tools/toolchain.env`; `make llvm-version-check` and
  `scripts/check-toolchain-pins.py` catch restatements that disagree.

## Commits and pull requests

Commit messages and PR titles follow [COMMIT_STYLE.md](COMMIT_STYLE.md):
`type(scope): imperative summary`, at most 72 characters, a rationale-first
body. `scripts/check-commit-msg.py` enforces it in CI on every PR commit and
the PR title (the squash-merge header). Claude may author
commits and be mentioned. The check rejects other AI authors and
`Co-Authored-By` lines, model names, `claude.ai` links, session ids and
trailers, "Requested by" lines, `.claude/` references and personal paths. Check a branch before pushing:

```sh
python3 scripts/check-commit-msg.py --range origin/main..HEAD
```

PR bodies follow `.github/pull_request_template.md` (Why, What, Test) and the
same hygiene. `main` requires a pull request, signed commits and passing
checks; PRs are squash-merged.

## CI

`ci.yml` gates every pull request. The required checks are `Clippy & format`
and `Build & test (Linux)`, the aggregate of the Linux build, nextest,
acceptance, documentation-example, corpus and browser jobs.

A pull request runs the tests of the crates it changes and of every crate that
depends on them, and the programs that code compiles or runs, and merges on
those. A few groups of tests stay on main, each for a reason the rules state.
The rules are in
`dev/hew-testutil/src/test_plan.rs`, `make test-affected` shares them, and a path
without a rule runs everything. A new crate or top-level directory needs a
rule. Leave the `full-ci` label for a change whose effect the rules can't see;
the next push then runs everything, once.

Main runs everything on its newest commit, so merges that land close together
share a run. A failure there opens or updates the issue "CI is failing on
main" with the failed jobs and the merges since main last passed; fix it or
revert its cause. `release/` and `release-` branches also run everything,
because a release needs a passing run on the exact commit it tags.

Scheduled workflows (sanitizers, macOS and Windows tests and Clippy, formal
verification every night; FreeBSD and coverage weekly) run on main only;
for a release from a fix branch, they are dispatched on the candidate's
release branch (see the runbook's "Fix branches"). `dev-image.yml` rebuilds
the dev image when a pin changes.
Each opens one issue when it fails on main, "<workflow> is failing on main", and
closes it when it next passes.

## Releases

[docs/release-runbook.md](docs/release-runbook.md) is the procedure. At a
release, `## Unreleased` in BREAKING.md becomes `## Hew X.Y.Z` (or says there
is nothing to migrate) and `docs/releases/vX.Y.Z.md` is written; the release
workflow refuses a tag without them.
