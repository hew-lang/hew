<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/brand/hew-bluejay-dark.svg">
    <img src="assets/brand/hew-bluejay.svg" width="180" alt="Hew's front-facing blue jay, with swept wings">
  </picture>
</p>

# Hew

A statically-typed, actor-oriented programming language for concurrent and distributed systems.

**[Website](https://hew.sh)** | **[Documentation](https://hew.sh/docs)** | **[Playground](https://hew.sh/playground)** | **[Tutorial](https://hew.sh/learn)**

## Install

```bash
curl -fsSL https://hew.sh/install | bash
```

Pre-built binaries for Linux (x86_64, ARM64), macOS (ARM64), FreeBSD 15.1 or newer (x86_64), and Windows (x86_64) — plus `.deb`, `.rpm`, and Arch packages — are published on the [Releases](https://github.com/hew-lang/hew/releases) page. See the [Getting Started Guide](https://hew.sh/docs/getting-started/) for installation options, editor setup, and troubleshooting.

Linux users can also install Hew through their package manager and receive
stable updates alongside system updates. Add the [signed Hew repository](https://dist.hewpkg.com/)
and verify its signing fingerprint, then install `hew` with APT, DNF or Zypper on x86_64 or ARM64.
On x86_64 Arch Linux, install `hew-bin` with pacman.

See the [release notes](https://github.com/hew-lang/hew/releases) for the
SDK you install and its matching language specification. Changes on `main`
after the latest release are [unreleased](docs/releases/UNRELEASED.md).

Native builds also need a system C compiler driver and C development files.
Linux distribution packages install these dependencies. For the shell installer
or tarballs, install your platform's [native build prerequisites](installers/README.md#native-build-prerequisites)
before running the examples below. The prebuilt SDK does not require a Rust or
LLVM development installation.

To build a WASI command, install `wasm-ld` (part of LLD) and run
`hew build --target wasm32-wasi main.hew -o main.wasm`. The SDK supplies
the target libraries. Run the result with `wasmtime main.wasm`.

## Quick Start

```bash
# Hello world
echo 'fn main() { println("Hello from Hew!"); }' > hello.hew
hew run hello.hew

# Start a new project
hew new my_project
cd my_project
hew run      # run main.hew
hew test     # run the tests in main_test.hew
hew fmt      # format every source in the project
hew build    # write target/debug/my_project

# Interactive prompt
hew eval
```

`hew debug` runs a program under gdb or LLDB, and `hew doc` and `hew explain`
look up a library function, a keyword or an error code.
[Set up your editor](editors/README.md) for diagnostics, completion and
formatting as you type.

### Serve something

```hew,no_run
import std.net;
import std.net.http.server as http;

fn main() fails net.NetError {
    let server = http.listen("127.0.0.1:8080")?;
    println("listening on http://127.0.0.1:8080");
    for req in server.incoming() {
        let _ = req.respond(200, f"hello from {req.path()}");
    }
}
```

Ctrl-C finishes the requests already accepted and ends the program. The guide
shows how to [ship a service in a container](docs/hew-language-guide.md#ship-a-service-in-a-container).

### Trying things out

`hew eval` runs an expression, a script or an interactive prompt:

```bash
hew eval '[3, 1, 2].len()'             # print an expression's value
hew eval script.hew                    # statements and definitions, no main needed
hew eval --lines 'line.to_upper()' < names.txt   # once per input line
hew eval                               # the prompt
```

The prompt keeps definitions and values, including running actors, from one
line to the next. A failing line, even a crash, does not end it:

```text
hew> let words = "to be or not to be".split(" ");
hew> words.len()
6
hew> words[9]
hew: failure: IndexOutOfBounds (205): vector index 9 out of bounds for length 6
hew> words[3]
not
```

Ctrl-C stops the line that is running and drops the values the prompt held.
The next line starts fresh with the same definitions. A line that waits on
`os.shutdown_signal()` is stopped too, so try signal handling with `hew run`.

Inside a package, a line can import what the package's `main` can. An imported
file keeps the text it had when it was first imported; after you edit it, the
prompt says so and `:clear` picks up the change. `:help` lists the prompt's
commands. On Windows the prompt keeps definitions but not yet values.

`hew new` creates a directory with `hew.toml`, a starter `main.hew`, its test
`main_test.hew` and a `.gitignore`, and starts a git repository. `hew init` does
the same in a directory you already have, and leaves git alone.

For a reusable package, `hew new --lib local_dep` creates
`local_dep/local_dep.hew`. The filename matches the package name, so after a
consumer adds and installs the dependency, its root is imported directly with
`import local_dep;`.

Package names are module paths. A dotted library such as `hew.selfqualtype`
uses every segment for its installed directory and the final segment for its
root file: `hew/selfqualtype/selfqualtype.hew`, imported with
`import hew.selfqualtype;`. The generated manifest records
`main = "selfqualtype.hew"`.

See the [Getting Started Guide](https://hew.sh/docs/getting-started) for more.

### Learning Paths

Run [the first lesson](examples/progressive/01_hello.hew) with `hew run examples/progressive/01_hello.hew`, then try these paths.

- [12 progressive lessons](examples/progressive/) introduce values, functions, collections and actors. Each has a matching output file.
- [15 quick examples](examples/ux/) answer focused questions, from printing a value to handling a missing map entry.
- [Playground examples](examples/playground/) show expressions, pattern matching and concurrency.

To see what sets Hew apart in five minutes, run
`hew live examples/live_counter.hew`, open the page it prints, and edit the file
while it runs: [the running server takes each change](docs/hew-language-guide.md#edit-a-running-program)
and its counter carries on.

See [`examples/README.md`](examples/README.md) for the complete directory guide.
If you're looking specifically for multi-file/module layouts, start with
[`examples/directory_module_demo/README.md`](examples/directory_module_demo/README.md)
and then [`examples/multifile/README.md`](examples/multifile/README.md).

When you move from language lessons to library APIs, use [`std/README.md`](std/README.md), the canonical index of shipped stdlib modules.

### Language Basics

**`println` and `print` are plain function calls, not macros.** Coming from Rust, you might reach for `println!` — in Hew these are ordinary built-in functions written without a `!` suffix, auto-imported into every file:

```hew
fn main() {
    print("hello ");     // no trailing newline
    println("world");    // appends newline
    println(42);         // works with any type that implements Display
}
```

To use modules beyond the builtins, add an `import` statement at the top of your file:

```hew
import std.fs;
import std.encoding.value;

fn main() {
    let data = fs.read("config.json") handle error {
        println(f"cannot read config: {error}");
        return;
    };
    let obj = value.parse(data, .Json) handle error {
        println(f"invalid config: {error}");
        return;
    };
    match obj.stringify(.Json) {
        .Ok(text) => println(text),
        .Err(error) => println(f"cannot encode config: {error}"),
    }
}
```

`value.Value` has no `Display` impl, so print it through `stringify()` rather
than passing the value straight to `println`.

See [`std/README.md`](std/README.md) for the canonical index of shipped stdlib modules.

### Multi-file programs & modules

`hew check`, `hew build` and `hew run` use the entry point from `hew.toml`
when run in a package. You can also pass a package directory or one entry
file such as `main.hew`. The compiler follows its imports and directory-form
modules. In a package, `hew check` also checks the modules that nothing
imports yet.

`hew doc` documents every `.hew` file in the enclosing package tree except test
files (`*_test.hew`). You can also name files or directories to document, even
outside a package.

- `import foo;` resolves to `foo.hew` beside the importer or, inside a package
  (a directory with `hew.toml`, made by `hew init`), to the directory-form
  module at `foo/foo.hew` — whichever exists. If **both** exist the import is
  a hard error (``import `foo` is ambiguous: both ... exist``); rename or
  remove one.
- Other top-level `.hew` files inside a package's `foo/` merge into the same
  module automatically. Outside a package every file is a module of its own.
- Imports never depend on the working directory or on the name of the
  directory a project was checked out into.
- Child directories stay separate submodules, so import them explicitly — for
  example `import foo.bar;`.
- Start with
  [`examples/directory_module_demo/README.md`](examples/directory_module_demo/README.md)
  for the smallest working layout, then
  [`examples/multifile/README.md`](examples/multifile/README.md) for selective
  imports and nested module hierarchies.

### Module search paths & stdlib discovery

Every `std.*` module, including the implicit prelude, resolves from one
standard-library root: `HEW_STD` (the path to the `std/` directory itself)
when it is set, and otherwise the std shipped with the running binary:
`<exe_dir>/../share/hew/std` (FHS packages, Homebrew, Docker), then
`<exe_dir>/../std` (release tarball, Windows zip), then the checkout a
development binary was built from while it is still in that build's output.
No shipped layout needs `HEW_STD`. A `std/` beside the source file or in the
current directory is never the standard library.

`hew.toml` does not configure the std root. Use `HEW_STD` when you need a
different standard library, for example to run one checkout's std with a
binary built from another.

To browse shipped stdlib modules, generate docs for the stdlib tree:

```bash
hew doc std/ --output-dir doc/std
```

This writes a browsable index page for the modules under `std/`. The canonical
module list also lives in [`std/README.md`](std/README.md).

For import-resolution problems, see
[`docs/troubleshooting.md`](docs/troubleshooting.md).

### Wire Types

Wire types define versioned serialization schemas for use with actors and distributed protocols. Each field carries an explicit numeric tag (`@1`, `@2`, …) that is the field's stable identity across schema versions. You can safely add new tagged fields or rename existing ones; decoders that encounter an unknown tag skip it. **Never reuse a tag number for a different field.**

```hew
#[wire]
type UserMessage {
    name: string @1;
    age: i32 @2;
    // Adding a new @3 field later is backwards-compatible; reusing @1 is not.
}
```

See [`examples/playground/types/wire_types.hew`](examples/playground/types/wire_types.hew) for a runnable example.

### Actor calls and concurrency

An actor call waits for its handler to finish, including a handler with no
return value. Handle the completion outcome with `match`, `?` or `handle`.
`fork` creates a task; `await` joins a task or a vector of tasks. Ordinary
calls can suspend without an `await` prefix.

```hew
actor Counter {
    var count: i64 = 0;
    receive fn add(n: i64) { count = count + n; }
    receive fn total() -> i64 { count }
}
fn main() {
    let counter = spawn Counter;
    counter.add(42) handle error {
        println(f"update failed: {error}");
        return;
    };
    match counter.total() {
        .Ok(value) => println(value),
        .Err(error) => println(f"query failed: {error}"),
    }
    stop(counter);
}
```

Use `mailbox(target)` to submit under the destination's overflow policy.
Call the handle directly to wait for admission and completion. To refuse a
capacity wait, use `mailbox(target, on_full: .Reject)` for a submission or
`policy(target, on_full: .Reject)` for a completion call. Apply `shed` to a
submission result to count a full mailbox as a successful discard.
A bare call returns `ActorError.Full` when no waiter place remains.
Rejected policy calls and mailbox submissions return
`ActorError.Rejected(SendFailure { reason, message })`, carrying a sealed
request that can be resubmitted with `.retry()` or redirected with
`.to(target)`.

Distributed actors share the call contract, with transport and liveness errors
visible to callers. The native cutover still needs distributed acceptance and
unified remote-handle integration; do not infer network parity from a local example.
See the [actor guide](docs/hew-language-guide.md#actors) and
[cluster mesh specification](docs/specs/HEW-DIST-SPEC.md).

## Sandbox VM

The sandbox VM runs admitted Hew programs in a deterministic browser-hosted runtime with a virtual clock, seeded randomness, logical heap accounting, and page-owned streams. See the public [sandbox VM divergence catalog](docs/sandbox-vm-divergences.md) for the accepted differences from native execution and the native-only APIs rejected by the sandbox profile.

## Architecture

The compiler is a Rust pipeline: **frontend** → **HIR → SIR → MIR** →
**codegen-rs LLVM emission**. `hew-codegen-rs` is the sole backend and is
linked into the `hew` binary as a normal Cargo dependency.

```
source.hew → Lexer → Parser → Macro expansion → Type Checker → HIR → SIR → MIR
            (hew-lexer) (hew-parser) (hew-expand) (hew-types) (hew-hir/hew-sir/hew-mir)
                                                                      │
                                                                      ▼
                                          hew-codegen-rs (Rust/Inkwell) → LLVM IR/object
                                                                      │
                                                                      ▼
                                          hew links object + libhew.a → executable
```

> **Detailed diagrams:** See [`docs/diagrams.md`](docs/diagrams.md) for Mermaid diagrams of the compilation pipeline, actor/supervisor state machines, runtime architecture, and wire format.

## Repository Structure

### Compiler

- **hew-cli/** — Compiler driver (`hew` binary)
- **hew-lexer/** — Tokenizer
- **hew-parser/** — Recursive-descent + Pratt precedence parser
- **hew-types/** — Bidirectional type checker with Hindley-Milner inference; warnings carry source-module attribution so diagnostics in multi-module programs identify which module triggered each warning
- **hew-expand/** — Declarative macro expansion
- **hew-hir/** — Resolved high-level IR of the typed program
- **hew-sir/** — Value-oriented semantic SSA with ownership and resource-effect verification
- **hew-mir/** — Verified physical MIR
- **hew-compile/** — Runs the frontend pipeline
- **hew-codegen-rs/** — LLVM-backed code generation via inkwell (the compiler backend, embedded in the `hew` binary)
- **hew-runtime/** — Pure Rust actor runtime (`libhew_runtime.a`) with node mesh networking, QUIC transport, SWIM cluster membership, and cross-node actor registry; also compiles for WASM targets
- **hew-cabi/** — C ABI bridge for stdlib FFI bindings

### Package Manager & Tooling

- **hew-pkg/** — Package-manager library behind the `hew` subcommands (init, add, install, publish, search)
- **hew-lsp/** — Language server (tower-lsp)
- **hew-observe/** — Runtime observability TUI (`hew observe`)
- **hew-wasm/** — Analysis frontend compiled to WASM for in-browser diagnostics; browser execution uses the shared compiler and **hew-sandbox-vm/** runtime

### Standard Library & Build Support

- **std/** — Standard library modules (`.hew` source files + Rust FFI crates)

### Distribution

- **editors/** — Editor support (Emacs, Nano, Sublime)
- **installers/** — Installation scripts, Linux packaging templates and Docker release image
- **examples/** — Example programs and benchmarks
- **scripts/** — Development scripts
- **docs/** — Language, [standard library](docs/specs/HEW-STD-SPEC.md) and cluster specifications, guides and API references

## Documentation

Full documentation at **[hew.sh/docs](https://hew.sh/docs)**

- Observability guide: [`docs/observe.md`](docs/observe.md)
- Local troubleshooting guide: [`docs/troubleshooting.md`](docs/troubleshooting.md)
- Questions and documentation feedback: **[GitHub Discussions](https://github.com/orgs/hew-lang/discussions)**

## Building from Source

### Prerequisites

| Dependency     | Version                                                  | Purpose                                              |
| -------------- | -------------------------------------------------------- | ---------------------------------------------------- |
| Rust and Cargo | `rust-toolchain.toml` pin (including Clippy and rustfmt) | Compiler, runtime and package manager                |
| LLVM           | `LLVM_SERIES` in [`llvm-version.env`](llvm-version.env)  | Native/WASM object emission through inkwell/llvm-sys |
| C compiler     | GCC or Clang; MSVC environment on Windows                | Native linking and C header checks                   |
| GNU Make       | GNU implementation                                       | Build and test entry points                          |
| Python         | 3.12+                                                    | Makefile gates and repository scripts                |
| Git and Bash   | Available on `PATH`                                      | Source checkout and shell helpers                    |

**Install on Ubuntu/Debian:**

```bash
# Rust
curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh

# LLVM development libraries (LLVM_MAJOR in llvm-version.env; 23 shown)
sudo mkdir -p /etc/apt/keyrings
wget -qO- https://apt.llvm.org/llvm-snapshot.gpg.key \
  | sudo tee /etc/apt/keyrings/llvm.asc >/dev/null
echo "deb [signed-by=/etc/apt/keyrings/llvm.asc] http://apt.llvm.org/noble/ llvm-toolchain-noble-23 main" \
  | sudo tee /etc/apt/sources.list.d/llvm.list >/dev/null
sudo apt-get update
sudo apt-get install -y llvm-23-dev libpolly-23-dev clang-23 lld-23 make gcc git python3
```

**Install on macOS:**

```bash
# Rust
curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh

# LLVM development libraries (LLVM_MAJOR in llvm-version.env; 23 shown).
# The formula is keg-only: put it first on PATH so llvm-sys finds it.
brew install llvm@23 lld@23
export PATH="$(brew --prefix llvm@23)/bin:$(brew --prefix lld@23)/bin:$PATH"

# Repository scripts and Makefile gates
brew install python@3.12
```

### Build

```bash
make          # Build the usable developer toolchain
make release  # Build the optimized install/package toolchain
make preflight     # Unconditional, fail-fast pre-PR gate
make test     # Run Rust workspace tests against the known-failure ratchet
make lint     # Run Rust lint, source contracts and Hew formatting
```

Plain `make` (or `make all`) builds the native compiler and its linkable
`libhew` archive with the optimized `release-lib` profile, staged with the
standard library in `build/`. Add `build/bin` to your `PATH` to use it.
`make help` lists the available targets.

For FreeBSD, Windows and other LLVM installs, see the
[cross-platform build guide](docs/cross-platform-build-guide.md).

Use `make hew-debug` for a debug compiler. `make assemble` additionally builds
debug support binaries, WASI and supported native cross-architecture archives. On Linux,
the opposite architecture is included when its multiarch sysroot is installed;
macOS uses its ARM64 host archive. The same non-LTO
cross archive is reused by tests, assembly, installation, and packaging.

Run `make help` to list every documented target.

The standard pre-PR gate, `make preflight`, runs the same Make-owned lint and
test groups as Linux CI and fails fast after the first failed command.

### Browser / Playground Validation

The browser runtime provides deterministic execution within its documented
[sandbox boundaries](docs/sandbox-vm-divergences.md). Its loader checks a
program's declared operations before execution and reports unsupported host or
runtime capabilities.

This repo carries the browser compiler (`hew-wasm`, which provides analysis and sandbox bytecode compilation) and the TypeScript sandbox runtime ([`hew-sandbox-vm/`](hew-sandbox-vm/)). Try them in the [browser playground](https://hew.sh/playground/).

```bash
make baselines                  # regenerate deterministic generated metadata
make playground-manifest-check  # cheap freshness check for manifest.json only
make playground-check           # repo-local preflight: manifest freshness + curated analyze smoke + build hew-wasm
make playground-wasi-check      # focused manifest-driven WASI runtime preflight
make sandbox-parity             # full Node VM plus Rust native/sandbox parity suite
```

Use `make playground-manifest-check` to confirm the checked-in manifest is current. Use `make playground-check` for curated `hew-wasm` analysis smoke and the browser diagnostics build. In codegen-capable environments, `make playground-wasi-check` compiles and executes every curated WASI example. `make sandbox-parity` runs the native and browser-sandbox programs side by side. For browser runtime changes, start with [`hew-sandbox-vm/`](hew-sandbox-vm/) and the [sandbox boundaries](docs/sandbox-vm-divergences.md).

### Development tools

Install these when developing Hew, in addition to the build prerequisites:

| Dependency   | Version / install                                                                            | Purpose                                                         |
| ------------ | -------------------------------------------------------------------------------------------- | --------------------------------------------------------------- |
| ShellCheck   | [0.11.0 release](https://github.com/koalaman/shellcheck/releases/tag/v0.11.0)                | Shell-script lint; CI installs the version selected in `ci.yml` |
| actionlint   | [Release binaries](https://github.com/rhysd/actionlint/releases) or platform package manager | Validate GitHub Actions workflows before pushing                |
| clang-format | LLVM installation or platform package manager                                                | Check generated C headers                                       |

After setting up or changing your environment, run:

```bash
make check-requirements
```

This checks tool availability and the required Rust, LLVM, Python and ShellCheck
versions. It is an explicit diagnostic, not a prerequisite of builds, lint or
tests. Normal commands trust the configured environment. Structural lint
provisions its pinned ast-grep and Hew grammar through the existing Make targets.

### Workflow-specific test tools

These are needed for the indicated workflows; they are outside
`make check-requirements`:

| Dependency                    | Version / install                                                                    | Purpose                                                                 |
| ----------------------------- | ------------------------------------------------------------------------------------ | ----------------------------------------------------------------------- |
| cargo-nextest                 | `cargo install cargo-nextest --locked --version 0.9.120`                             | Rust test execution (`make test`)                                       |
| wasmtime                      | [v47.0.2 release](https://github.com/bytecodealliance/wasmtime/releases/tag/v47.0.2) | WASI tests (`make playground-wasi-check` and WASI cases in `make test`) |
| wasm32-wasip1 target          | `rustup target add wasm32-wasip1`                                                    | WASI runtime archives                                                   |
| wasm32-unknown-unknown target | `rustup target add wasm32-unknown-unknown`                                           | Browser/sandbox modules                                                 |
| wasm-pack                     | `cargo install wasm-pack --locked --version 0.13.1`                                  | Browser and sandbox bindings                                            |
| Node.js and npm               | Node.js 24                                                                           | Browser, sandbox and grammar checks                                     |
| Mosquitto clients             | Platform package manager (`mosquitto-clients` on Ubuntu)                             | MQTT broker end-to-end checks                                           |
| cargo-fuzz                    | `cargo install cargo-fuzz`                                                           | Parser fuzzing (`hew-parser/fuzz/`)                                     |

## License

Hew is distributed under the terms of both the MIT license and the Apache License (Version 2.0).

See [LICENSE-MIT](LICENSE-MIT) and [LICENSE-APACHE](LICENSE-APACHE) for details.
