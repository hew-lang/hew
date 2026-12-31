# Native core acceptance

Each case is a supported native program with an exact observable outcome, held
as one `.toml` file in `cases/` next to its `.hew` source; the file name must
match the case's `id`. `make core-acceptance` builds the native compiler,
loads every `cases/*.toml` in sorted order and checks each case's expected
outcome. A new case is one `.hew` file plus one `.toml` file, so adding a case
never conflicts with another case's file.

`timeout_seconds` bounds execution of a run case, or the frontend command for
a check/reject case. Compilation and linking of run cases have a separate
120-second process deadline, allowing concurrent compiler work without extending
the program's execution budget. `--compile-timeout-seconds N` overrides that
compiler deadline; `--timeout-seconds N` overrides the execution/check deadline.

A case may name `platforms = ["linux", "macos", "freebsd"]` when its inputs
require those operating systems, such as POSIX signals or FIFOs. Omitting
`platforms` selects every host. The runner reports non-applicable cases as
`EXCLUDED`, separately from passes and failures, and refuses an empty selection.
These exclusions describe fixture requirements, not execution parity.

`[case.env]` supplies the program's execution environment, overriding inherited
values only for the named variables. Unconfigured variables retain the caller's
environment and harness defaults.

## Engines

`engines = ["threads", "driver", "wasi", "module", "vm"]` names every engine that runs the
case; one manifest is the only list of them. Without `engines` a case runs once,
natively, under `[case.env]` as written.

- `threads` runs the native binary on worker threads, once for each count in
  `workers` (one run at the default count when `workers` is absent).
- `driver` runs it under the deterministic driver with `HEW_DETERMINISTIC` set
  to `deterministic` (the driver's default schedule when absent).
- `module` runs a case as a side module under `hew-wasm-host` only, in Node and
  in browsers. It is for programs whose host supplies what plain WASI lacks,
  such as HTTP; `wasi` already includes this run.
- `wasi` and `vm` name the engines that `hew-cli/tests/wasi_run_e2e.rs` and
  `hew-wasm/tests/sandbox_parity.rs` select from the manifests: they run the
  case under `wasmtime` and in the sandbox VM and compare the manifest's stdout,
  exit and `reports`. The VM test also compares the sandbox with a native run
  under the driver row's schedule, or the first threads row's.
  A browser VM case that requires an OPFS handle can declare
  `capability = "directoryRoots.read"` or `"directoryRoots.write"` instead of
  the Node `vm` engine. The parity check requires a matching browser directory run.
  A long-running case can supply a positive `vm_step_budget` for the parity
  runner. This bounds VM instructions separately from scheduler picks.
  The value stays outside the guest environment and the playground settings.
  Each WASI run gets a fresh working directory. Only a case declaring
  `fixtures` receives a preopen for that directory, populated with private
  copies of the fixture files.

`make core-races` runs every `run` case that has a row on worker threads under
ThreadSanitizer. `not_races = "reason"` leaves out one that ThreadSanitizer
itself cannot run, never one that it finds a race in. The runtime pauses at
random before its locks: `CORE_RACES_SEED` picks the pauses, and a failure prints
a `REPLAY` command with its seed.

`make core-starved` runs the same programs with less than a millisecond at a time
and then up to 150 ms without any, for ten seconds. A program that sleeps for a
fixed time while another actor gets somewhere fails there: wait for the event
instead. `not_starved = "reason"` leaves out a program that must keep a time
limit of its own. `CORE_STARVED_SEED` picks the pauses.

A case that names `engines` must run on `threads` or `driver`, and the runner
owns the scheduler: `HEW_WORKERS` and `HEW_DETERMINISTIC` are refused in
`[case.env]`. Each native row runs at O0 and O2 (`--opt-level 0` or `2`
selects one); `make core-acceptance` prints `engine=`, `workers=` and
`schedule=` on every result line, and
`cargo xtask core-acceptance --list` prints every execution a selection would
make without running it.

The runner compiles the cases in one `hew tool batch` process with the shared
runtime. One case in 32 compiles as a user does instead, in a process of its own
with the runtime inside the program; `--alone` does that for all of them.
`--object-cache DIR` keeps the objects of the others by the LLVM module, options
and code generator that made them, and reuses them in the next run. Every program
is still linked and run. CI reuses main's objects for pull requests only.

`cargo xtask core-acceptance --case ID --repeat N` compiles once and runs the
case under `N` seeds of the deterministic driver instead of its rows. A
`threads` row also lets the clock run up to 100 ms ahead of ready work, as a
loaded host does; a `driver` row on the default schedule keeps the exact clock.
A failure prints a `REPLAY` command with its seed. If such a failure shows only
that work started later than a short `sleep` or deadline assumed, the case needs
the `driver` engine instead of `threads`. Rows that name a schedule, and cases
that run only on `threads`, stay as declared and are listed as `UNSEEDED`. A
program the runner had to end counts as `timed-out`, apart from `failed`.
`--suite safety --repeat N` repeats the rows on worker threads.

`[case.expected]` may carry `reports`, the program-end lines of stderr (the
shutdown cut, the stall and the stop-order notices) with a worker's number
written `N`. An empty string says the program ends without a report; absent,
stderr is not compared. Every engine compares it, so a case has one expected
output. A program whose report differs by engine has one manifest per output, each
naming the engines whose output it holds.

## Expectation kinds

A case's `kind` says what it proves. Omitting `kind` is `kind = "run"`, so
every existing case is unaffected.

- `kind = "run"` (the default): the runner compiles the source with
  `hew tool compile` at O0 and at O2 and runs each binary with empty standard
  input in a fresh directory. When the case names `fixtures`, the runner
  copies those files into that directory before each run. `[case.expected]`
  holds the exact `exit` and stdout, byte for byte, inline as `stdout` or as
  `stdout_file`, a path resolved like `source`. The `example-*` cases use
  `stdout_file` to share a published example's `.expected` file. Runtime
  stderr is captured for failure reports and sanitizer checks, rather than
  compared with a diagnostic transcript. Assert failure kinds through typed
  source results and cleanup or event order through authored output.
- `kind = "check"`: the runner runs `hew check --format json` against the
  source once — no build, no execution — and asserts exactly the expected
  diagnostics, nothing extra and nothing missing, warnings and notes
  included. The exit follows from the set: 1 when an `error` is among them,
  0 when the program is accepted with only advisory diagnostics or with
  none (an empty list is the silent negative control). A `run` case may
  carry the same list to pin the diagnostics its build reports before it
  executes. `[[case.expected.diagnostics]]` is a list of tables, each with:
  - `severity` (optional) — `error`, `warning`, `note` or `info`, matched
    against the JSON diagnostic's `severity` when named; unspecified matches
    any severity. The exit the runner expects follows from what the compiler
    actually reported: 1 when any reported diagnostic is an error, else 0.
  - `code` — the JSON diagnostic's `code` field, verbatim: the code the
    terminal header prints, as in `error[E_OWN_USE_AFTER_MOVE]`. A diagnostic
    without an `E_*` code reports the checker's `kind` discriminant instead,
    such as `Mismatch` (see `hew-cli/src/diagnostic_json.rs`).
  - `line`, `column` — the diagnostic's 1-based `span.start_line` and
    `span.start_col` from the JSON output, not a text-rendered position.
  - `file` (optional) — the source path suffix, using `/` separators. Use it
    to distinguish diagnostics from imported sources with the same position.

  Human diagnostic wording is reviewed as prose; it is not an expectation
  field. Codes, severity and source provenance remain executable contracts.

  A `check` case cannot join the `safety` suite — safety (ASan/LSan) stays a
  suite selected by `suites`, never a case kind, since a `check` case is
  never sanitizer-compiled.

Ground the exact `code`/`line`/`column` for a new `check` case by
running `hew check <source> --format json` against the built debug compiler
and reading the JSON array it prints on stdout, rather than guessing from the
text renderer or from the source-level `E_*` name.

`make core-safety` builds the runtime with nightly Rust AddressSanitizer, then
runs the safety cases with generated LLVM instrumentation and leak detection.
The compiler itself is an ordinary optimized build. This target requires Linux and a compatible clang toolchain;
missing tools or instrumentation fail the run. No leak suppressions are used.
The safety cases include bounds faults and nested-call failure with live owners;
their expected failure exits do not excuse leaks or post-failure execution.
A memory-ownership regression is a `run` case in both suites: the acceptance
run pins its output, and the safety run fails it on any leak, double free or
use after free. Its outcome never depends on a sleep: a handler that must stay
parked waits on a pipe that only the program releases.

Use `CORE_ACCEPTANCE_ARGS='--case bytes-copy-mutate --case string-trim-values'` to focus either
command on one or more cases.
A case must belong to the requested suite. A passing focused run does not prove
the rest of the suite. `CORE_SAFETY_TARGET_DIR` selects the sanitizer build cache.

The cases describe the implemented language, not the entire language. Expand
them as aggregate, resource and actor semantics become executable. Runner
self-tests live alongside the runner as ordinary `#[test]`s in `xtask`,
covered by `make test`.
