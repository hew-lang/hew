# hew-cli

The Hew programming language compiler driver.

## Usage

```sh
hew run file.hew [-- args...]     # Compile and run
hew build file.hew -o app         # Build a native program (runtime linked in)
hew build --link=dynamic file.hew # Load the shared runtime libhew.so.<version> instead
hew run file.hew --profile        # Compile, run, and enable the built-in profiler
hew debug file.hew [-- args...]   # Build with debug info + launch gdb/lldb
hew check file.hew                # Parse + typecheck only
hew check --watch file.hew        # Re-check on every save
hew run --watch file.hew          # Rebuild and restart on every save
hew fix file.hew                  # Apply the machine-checked fixes
hew clean                         # Remove build outputs and caches
hew clean myapp --dry-run         # List what cleaning myapp would remove
hew doc                           # Document the enclosing package
hew doc file.hew                  # Generate documentation
hew eval "expr"                   # Evaluate an expression
hew eval -f file.hew              # Evaluate a file in REPL context
hew eval --format json "expr"     # Evaluate and emit a machine-readable JSON run contract
hew test file.hew                 # Run tests
hew wire check file.hew --against baseline.hew
                                  # Validate wire compatibility
hew machine list file.hew         # List machines with states/events/transition counts
hew machine diagram file.hew      # Emit Mermaid state diagram to stdout
hew machine diagram file.hew --format dot
                                  # Emit Graphviz DOT to stdout
hew fmt                           # Format every source in the package
hew fmt file.hew                  # Format source file in-place
hew fmt --stdin < file.hew       # Format source from stdin to stdout
hew fmt --check file.hew         # Check formatting (CI mode)
hew check file.hew --format json  # Structured JSON diagnostics (for tooling/CI)
hew build file.hew --format json  # Structured build diagnostics
hew tool compile file.hew --dump-sir # Inspect verified ownership IR
hew observe                       # Launch the built-in actor observer TUI
hew lsp                           # Serve the built-in language server
hew new <name>                    # Create a package in a new directory
hew init                          # Create a package in the current directory
hew completions <shell>           # Generate shell completions
hew version                       # Print version info
```

`hew file.hew` is shorthand for `hew tool compile file.hew`. It writes compiler artefacts under
`.tmp/compile-out/` by default. Use `hew build -o app file.hew` to choose the executable path.
Hew creates missing parent directories. If it cannot write the output, it
names the path and explains why. Ctrl-C interrupts the build even while
Cargo is compiling a package's native Rust crate.

### Cleaning a package

`hew clean [DIR]` removes build outputs in `target/` and caches in `.hew/`.
It finds the package enclosing `DIR` or the current directory. A workspace
root selects all its members. To select members of the current workspace
with `-p NAME` or `--workspace`, omit `DIR`.

Use `--dry-run` to preview the files. Installed dependencies stay unless
you pass `--deps`. Hew leaves manually installed packages, Cargo artefacts
and benchmark baselines in place.

### WASI runner prototype

`hew run --target wasm32-wasi file.hew` now uses the existing WASI build path
to produce a `.wasm` module, then runs it with `wasmtime`. Compile failures
still exit through the compile path (including the existing WASM unsupported
diagnostics for supervision trees and similar features), while runtime failures
come from the `wasmtime` execution step. This prototype requires `wasmtime`
plus a `hew-runtime` build for `wasm32-wasip1` (for example via `make
wasm-runtime`).

## Formatting

```sh
hew fmt                                       # Rewrite the sources of the enclosing package
hew fmt myapp                                 # Rewrite project sources recursively
hew fmt myapp/main.hew                        # Rewrite a file in-place
hew fmt --stdin < myapp/main.hew              # Read stdin, write formatted source to stdout
hew fmt --check myapp/main.hew                # Exit non-zero if a file needs formatting
hew fmt --check a.hew b.hew c.hew             # Check multiple files (batch)
hew fmt --check --stdin < myapp/main.hew      # Verify piped input without writing
```

Without flags, `hew fmt` rewrites each named file in-place and leaves
already-formatted files untouched. A directory input recursively discovers
`.hew` files in deterministic path order, excluding package metadata and build
directories (`.git`, `.hew`, and `target`). Explicit file inputs are always
formatted, including files below those directories. When a file is rewritten,
`hew fmt` prints `Formatted <file>` on stderr; already-formatted files produce
no output.

Use `--stdin` for editor integrations or shell pipelines. It reads from stdin,
writes the formatted result to stdout, and cannot be combined with file
arguments.

Use `--check` when you want formatting verification without rewriting files.
For files, `hew fmt --check` prints `<file>: needs formatting` to stderr and
exits non-zero when any input needs changes, which makes it suitable for CI.
Combined with `--stdin`, it performs the same verification on piped input,
prints `<stdin>: needs formatting` on failure, and stays silent on success.

When multiple files are passed to `--check`, each file that needs formatting
gets its own `<file>: needs formatting` line on stderr. Files that are already
correctly formatted produce no output. The process exits 1 if **any** file
needs formatting (aggregate exit), and exits 0 only if all files pass. There
is no final summary count line.

For common import-resolution, type-checking, and build failures, see
[`../../docs/troubleshooting.md`](../../docs/troubleshooting.md).

## Eval

`hew eval` compiles and runs Hew code interactively via a compile-per-input
session model. Each evaluation builds a complete synthetic Hew program from
accumulated session state (prior top-level definitions and bindings) plus the
new input, then runs the native compilation pipeline against it. No persistent
JIT or interpreter state is maintained between evaluations — the output you
see is always the result of a fresh compile-and-run.

```sh
hew eval "1 + 2"            # Evaluate an inline expression; exits when done
hew eval -f script.hew      # Run a .hew file in REPL context
hew eval                    # Start the interactive REPL
hew eval --timeout 10       # Per-evaluation timeout of 10 seconds (default: 30)
```

### Session model

In REPL mode (interactive or piped) top-level items (`fn`, `type`, `enum`,
`actor`, `trait`, `impl`) and bindings (`let`, `var`) accumulate across
evaluations and are re-emitted into each subsequent compile. Bare expressions
are wrapped in `println()` and auto-printed.

`--timeout <seconds>` applies **per evaluation** — it is the wall-clock limit
for a single compile-and-run, not for the whole session or file. The minimum
accepted value is 1 second.

### REPL commands

| Command             | Description                                                        |
| ------------------- | ------------------------------------------------------------------ |
| `:help`, `:h`       | Show available commands                                            |
| `:session`, `:show` | Summarize remembered session state                                 |
| `:items`            | List remembered top-level items                                    |
| `:bindings`         | List persistent `let`/`var` bindings                               |
| `:quit`, `:q`       | Exit the REPL                                                      |
| `:clear`, `:reset`  | Reset the session — drops all accumulated definitions and bindings |
| `:type <expr>`      | Show the inferred type of an expression without running it         |
| `:load <file>`      | Load a `.hew` file's top-level items into the session              |

`:clear` / `:reset` is a hard session reset: every item and binding
accumulated since the REPL started (or since the last `:clear` / `:reset`) is
discarded. Names that were defined before `:clear` / `:reset` are no longer in
scope and can be safely redefined after it. The REPL prints `Session cleared.`
to confirm the reset.

### JSON run contract (`--json`)

`hew eval --json` emits a single JSON object on stdout (exit 0 for `ok`, non-zero otherwise)
suitable for downstream tooling, playground workers, and CI scripts that need
to inspect the outcome programmatically.

```sh
hew eval --json "1 + 2"          # inline expression
hew eval --json -f script.hew    # file
```

The JSON object always contains these fields:

| Field         | Type    | Description                                                                           |
| ------------- | ------- | ------------------------------------------------------------------------------------- |
| `status`      | string  | `"ok"`, `"compile_error"`, or `"runtime_failure"`                                     |
| `stdout`      | string  | Output the program wrote to stdout (may be empty)                                     |
| `stderr`      | string  | Runtime stderr captured from the program (empty unless `status == "runtime_failure"`) |
| `exit_code`   | integer | Child process exit code; `0` on success or compile error                              |
| `diagnostics` | string  | Compiler diagnostic text; non-empty only when `status == "compile_error"`             |

**Examples:**

```json
{"status":"ok","stdout":"3\n","stderr":"","exit_code":0,"diagnostics":""}

{"status":"compile_error","stdout":"","stderr":"","exit_code":0,"diagnostics":"<eval>:1:1: error: unknown name ..."}

{"status":"runtime_failure","stdout":"partial output\n","stderr":"panic text\n","exit_code":101,"diagnostics":""}
```

Key properties:

- The process exits 0 only when `status == "ok"`; compile errors and runtime
  failures still emit the full JSON object before exiting non-zero.
- `stdout` is preserved even on `runtime_failure` (matches the non-JSON
  behaviour that surfaces pre-failure output).
- `stderr` is captured into the JSON contract on `runtime_failure` and is not
  also mirrored to the parent stderr stream.
- `diagnostics` contains the full rendered compiler diagnostic text,
  including source underlines.
- `--format json` requires `-f <file>` or an inline expression; it is rejected for
  interactive REPL mode.

## Watch mode

`hew check`, `hew build`, `hew run` and `hew test` take `--watch`. The command
runs once, then runs again whenever a `.hew` source changes under the watched
file's directory (or the watched directory, or the current directory when no
input is given), skipping `target/`, `.git/` and `.hew/`. A rerun stops a
program that is still running first. Exit with `Ctrl-C`.

```sh
hew check --watch myapp.hew       # Re-check on every save
hew run --watch myapp.hew         # Rebuild and restart on every save
hew test --watch                  # Rerun the tests on every save
```

## Documentation

`hew doc` extracts doc comments from `.hew` source files and renders them as
static HTML pages or Markdown files. With no paths, it starts at the nearest
`hew.toml` in the current directory or its parents. Outside a package, name
one or more files or directories.

```sh
hew doc                                     # document the enclosing package
hew doc mylib.hew                           # document a single file → doc/
hew doc src/                                # document all .hew files under src/
hew doc src/ --output-dir site/docs         # custom output directory
hew doc src/ --format markdown              # render Markdown instead of HTML
hew doc src/ --site-config docs-site.toml   # apply explicit site presentation settings
hew doc src/ --site-version 1.2.3           # label a maintenance build for its documented release
hew doc src/ --open                         # open index.html in the browser after generation
```

**File input** generates docs for that single module. **Directory input**
recursively collects every `.hew` file under the tree, derives fully-qualified
module names (e.g. `std.encoding.json`), and writes one page per module plus
an index.

**Output directory** defaults to `./doc` and is created automatically if it
does not exist. HTML output writes `index.html` and one `<module>.html` per
module. Markdown output writes `README.md` and one `<module>.md` per module.

**`--format html|markdown`** (default: `html`). `md` is accepted as a short
alias for `markdown`. `--open` opens `index.html` in the default browser after
HTML generation; it is a no-op when `--format markdown` is set.

**`--site-config FILE`** loads TOML presentation settings such as the site
title, navigation links, guide order, and modules excluded from a published
collection. Without it, `hew doc` uses project-neutral labels, includes every
input module, and adds no external navigation. Publishing metadata such as
canonical URLs, sitemaps, and crawler files belongs to the hosting pipeline;
[`../../docs/docs-site.toml`](../../docs/docs-site.toml) configures this repository's
reference site without changing the generator defaults.

**`--site-version VERSION`** replaces `{version}` in the configured brand and
footer text. It defaults to the generator's own version; set it explicitly
when a newer generator rebuilds documentation for an older stable release.

**Parse-error behaviour**: if one or more input files fail to parse, their
errors are printed to stderr and those files are skipped. Documentation for
the remaining valid files is still written, and `hew doc` exits 1 after
generation completes. Fix parse errors (run `hew check <file.hew>` first) to
ensure all modules appear in the output.

For `hew doc` failure modes and troubleshooting steps, see
[`../../docs/troubleshooting.md`](../../docs/troubleshooting.md).

## Machine tools

`hew machine` inspects `machine` declarations in a `.hew` file without building
or running the program.

```sh
hew machine list state_machine.hew         # List each machine, its states/events, and transition count
hew machine diagram state_machine.hew      # Emit a Mermaid `stateDiagram-v2` diagram to stdout
hew machine diagram state_machine.hew --format dot
                                           # Emit Graphviz DOT to stdout instead
```

`hew machine list` prints one summary block per machine, including state names,
event names, the transition count, and whether a default wildcard transition
keeps unhandled events in the current state.

`hew machine diagram` emits a diagram for every machine in the file. Mermaid is
the default output. `--dot` switches the output to Graphviz DOT. When a
transition has a `when` guard, the diagram label is annotated with `[guard]`.
If the file has no machine declarations, `hew machine diagram` exits non-zero.

## Scaffolding a new project

```sh
hew new myapp             # a program: main.hew and main_test.hew
hew new mylib --lib       # a library: mylib.hew and mylib_test.hew
hew new myactor --actor   # a program built around an actor
```

Each also gets a `hew.toml` and a `.gitignore`, and a git repository unless it
already sits inside one. The package takes the directory's name in lower case,
with `-` and spaces as `_`. A name that no `import` could spell is refused.

`hew init` creates the same files in the current directory and leaves git
alone. It keeps source files that are already there, adds its entries to an
existing `.gitignore`, and refuses a directory that has a `hew.toml`.

### After scaffolding

```sh
hew run                 # compile and run main.hew
hew test                # run the tests
hew check               # typecheck without building
hew add <package>       # add a dependency to hew.toml
```

## Multi-file projects

Run `hew check`, `hew build` or `hew run` in a package to use the entry
point from `hew.toml`. These commands also accept a package directory or
one entry-point file. When inspecting a file with `hew tool compile`, give
its entry file explicitly. The compiler follows imports from the entry point.

Given a project with this layout:

```
myapp/
├── hew.toml
├── main.hew
└── greeting/
    ├── greeting.hew
    └── greeting_helpers.hew
```

All three commands below operate on the whole project through `main.hew`:

```sh
hew check myapp/main.hew
hew build myapp/main.hew -o myapp-bin
hew run   myapp/main.hew
```

The `greeting/` directory is a **directory-form module**: `greeting/greeting.hew`
is the entry file (its stem matches the directory name) and
`greeting/greeting_helpers.hew` is merged in automatically as a peer file.
Directory modules belong to a package, so the project needs its `hew.toml`
(`hew init` writes one); outside a package every file is a module of its own.
See [§ 3.5.1 of HEW-SPEC-2026.md](../../docs/specs/HEW-SPEC-2026.md) for the full rules.

For the current wildcard-import warning caveat, see the
[troubleshooting guide](../../docs/troubleshooting.md).

## Testing

`hew test` discovers and runs test functions declared with `#[test]` in one or
more `.hew` files or directories. Each test is compiled to a native binary via
the native compiler pipeline and executed in a child process for
isolation. A per-test timeout prevents hung tests from blocking the suite.

```sh
hew test tests/                          # run all tests under tests/
hew test mylib.hew                       # run tests in a single file
hew test tests/ --filter auth            # run only tests whose name contains "auth"
hew test tests/ --list                   # list stable file::test identities
hew test tests/ --partition hash:1/4     # run one stable one-based hash shard
hew test tests/ --format junit           # emit JUnit XML to stdout (CI mode)
hew test tests/ --timeout 60            # per-test timeout in seconds (default: 30)
hew test tests/ --include-ignored        # also run #[ignore]-annotated tests
hew test tests/ --no-color               # disable coloured output
```

| Flag                               | Default | Description                                                       |
| ---------------------------------- | ------- | ----------------------------------------------------------------- |
| `--filter <pattern>`               | —       | Run only tests whose name contains `pattern`                      |
| `--list`                           | off     | List discovered `file::test` identities without compiling them    |
| `--partition hash:<shard>/<total>` | —       | Run one stable, one-based hash partition                          |
| `--format text\|junit`             | `text`  | Human-readable output or JUnit XML                                |
| `--timeout <seconds>`              | `30`    | Wall-clock limit for test execution (run phase only, not compile) |
| `--include-ignored`                | off     | Also execute tests annotated with `#[ignore]`                     |
| `--no-color`                       | off     | Suppress ANSI colour codes                                        |

Exit code is **0** when all executed tests pass, **1** when any test fails or
times out. Discovery parse errors are reported as failures (the runner is
fail-closed on discovery errors).

## Debugging

`hew debug` compiles the program with full debug information (no optimisation,
no stripping) and immediately launches it under the system debugger (`gdb` on
Linux, `lldb` on macOS). If a Hew helper script (`hew-gdb.py` / `hew_lldb.py`)
is found in the installation's `share/hew` directory it is loaded automatically
to display Hew values, including those retained across suspension.

```sh
hew debug myapp.hew -- arg1 arg2   # debug myapp, passing args to the program
```

The helper stops a failure on the Hew line that failed and adds these commands
to gdb and lldb:

| Command                             | What it does                                                       |
| ----------------------------------- | ------------------------------------------------------------------ |
| `hew-break NAME`                    | Break on a function, method or handler, and every generic form     |
| `hew-break-receive ACTOR [HANDLER]` | Break on one of an actor's functions, or on all of them            |
| `hew-actors`                        | List the actors: state, handler, what each waits on, mailbox depth |
| `hew-actor ID [COMMAND]`            | Show a waiting actor's stack, or run a debugger command there      |
| `hew-bt`                            | Show the current stack with its variables, without runtime frames  |

In gdb, `bt` leaves the runtime's frames out too; `bt -no-filters` shows them.
A step that leaves Hew code, out of a handler or into a closure, goes on to the
next line of the program that runs. `stepi` still goes into the runtime.

## Profiling and observability

`hew run --profile` enables the built-in runtime profiler on the compiled
program. The value injected into `HEW_PPROF` is platform-dependent:

| Platform            | `HEW_PPROF` value set | How to attach                              |
| ------------------- | --------------------- | ------------------------------------------ |
| Unix (Linux, macOS) | `auto`                | `hew observe` (auto-discovers unix socket) |
| Other (Windows, …)  | `:6060`               | `hew observe --addr localhost:6060`        |

If `HEW_PPROF` is already set in your environment, `--profile` is a no-op and
your value is used as-is.

```sh
# Unix — hew observe auto-discovers the unix socket
# Terminal 1
hew run myapp.hew --profile

# Terminal 2
hew observe

# Non-Unix — profiler binds TCP on :6060
# Terminal 1
hew run myapp.hew --profile

# Terminal 2
hew observe --addr localhost:6060
```

You can also set `HEW_PPROF` directly on an already-compiled binary to choose
a specific TCP address:

```sh
HEW_PPROF=:6060 ./myapp          # bind profiler on 0.0.0.0:6060
hew observe --addr localhost:6060
```

To write a profile file on exit, set `HEW_PROF_OUTPUT` to `pprof`, `flat`, or
`both`:

```sh
HEW_PPROF=auto HEW_PROF_OUTPUT=pprof ./myapp
# writes hew-profile.pb.gz
```

## Observability (`hew observe`)

`hew observe` runs the linked actor observer in the current process. The installed
`hew` executable includes it; no additional executable is required.

```sh
hew observe                    # auto-discover unix socket (Unix)
hew observe --addr localhost:6060  # connect to TCP address
hew observe --demo             # run with synthetic demo data
hew observe --list             # list running Hew processes
```

For full flag documentation see [`../hew-observe/README.md`](../hew-observe/README.md).

## Language Server (`hew lsp`)

`hew lsp` runs the linked language server over stdin/stdout in the current
process. Editors launch `hew` with the `lsp` argument.

```sh
hew lsp           # start the language server on stdio (for editor integrations)
hew lsp --version # print the language server version
```

For full documentation see [`../hew-lsp/README.md`](../hew-lsp/README.md).

## Structured JSON diagnostics (`--format json`)

`hew check`, `hew build`, `hew run`, and `hew tool compile` accept `--format json` to emit
diagnostics as a machine-readable JSON array on stdout instead of the default
human-readable text.

```sh
hew check   myapp.hew --format json
hew build   myapp.hew --format json
hew run     myapp.hew --format json
```

Each element of the JSON array is a diagnostic object with the following stable
fields: `code`, `severity`, `file`, `span`, `message`, `notes`, and
`fixes`. The shape mirrors the LSP diagnostic substrate, making it suitable for
editor extensions, CI scripts, and agentic tooling that needs to apply fixes
without re-parsing prose output.
