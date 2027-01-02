# Troubleshooting

This guide is a short checklist for common `hew` compiler, CLI, and source-build failures.

Start with the smallest command that still reproduces the problem:

```sh
hew check path/to/main.hew
hew build path/to/main.hew
```

For a multi-file program, `hew check` and `hew build` follow imports from
the package entry point. Run them in the package, pass the package directory,
or give an explicit entry file such as `main.hew`.

When an error header carries a code, as in `error[E_NO_MAIN]`, run
`hew explain E_NO_MAIN` for its cause and fix, or open
`https://docs.hew.sh/err/E_NO_MAIN`.

For the standard bootstrap flow, start with `hew init <name>` so you get
`hew.toml`, `main.hew`, and a merged `.gitignore`, then begin with
`hew check main.hew` / `hew build main.hew`.

## Build & linking

The `hew` binary embeds LLVM, so compiling needs no LLVM installation. Linking
a native program runs the system C compiler driver (`clang` or `cc`), which
supplies the C runtime start files and the C library. Running an
already-built program needs neither.

Common signs:

- `error[E_TOOLCHAIN]: no C compiler found (tried clang, cc). Hew links native programs
with the system C compiler driver; install one with ...`
- `hint: the C compiler driver ran, but the C library's development files are
missing; ...` (the linker reported `cannot find crt1.o`, `crti.o` or `-lc`)
- `error[E_TOOLCHAIN]: clang not found. Linking for target <triple> from this host needs
clang; ...` (cross-target builds)
- `error[E_TOOLCHAIN]: clang.exe not found on PATH.` (Windows)
- `error[E_TOOLCHAIN]: cannot find libhew.a. Build with: make stdlib`
- raw linker output after `hew build <file.hew>`
- `hew check <file.hew>` succeeds, but `hew build ...` fails

What to check:

- The missing-compiler errors name the install command for the machine you
  are on. On Linux, install the compiler _and_ the C library development
  files (`gcc libc6-dev` on Debian/Ubuntu, `gcc glibc-devel` on Fedora/RHEL).
  On macOS, run `xcode-select --install`. FreeBSD's base system already
  provides `cc`. On Windows, install LLVM (`winget install LLVM.LLVM`) for
  `clang.exe` and `lld-link.exe`, plus Visual Studio Build Tools with the
  "Desktop development with C++" workload and a Windows SDK.
- `HEW_CC=<path>` selects a specific C compiler driver instead of probing for
  `clang` and then `cc`.
- Cross-target links (`--target` for another architecture or OS) need clang,
  because GCC's `cc` cannot take a target triple.
- Use `hew check <file.hew>` first to separate frontend failures from
  link/toolchain failures.
- For `E_FILE_ACCESS` on build output, give `-o` a filename in a writable
  directory. Hew creates missing directories, but a file blocking part of
  the path prevents it from doing so.
- Hew forwards raw linker output. Fix missing libraries, bad `--link-lib`
  flags, or target mismatches before chasing compiler internals.

### Building Hew from source

- `error[E_TOOLCHAIN]: cannot find libhew.a. Build with: make stdlib` only happens on a
  **source checkout**: `cargo build -p hew-cli --bin hew` builds the driver
  alone, but `hew run` and `hew build` also need the combined runtime +
  stdlib staticlib (`libhew_native.a` on Unix, `hew_native.lib` on Windows) in
  the Cargo output. Run
  `make stdlib` (equivalent to `cargo build -p hew-native`) once, or use
  `make hew-native` to build the driver and the staticlib together in one
  step. This does not affect an installed release binary — the release
  artifacts already bundle `libhew.a`, so a downloaded or packaged `hew` works
  without any extra build step.
- For this repo, use `make`, `make release`, `make test`, and other Makefile
  targets instead of calling Cargo directly.
- Use the toolchain from the root README: the pinned Rust toolchain and the
  LLVM series in `llvm-version.env`. A build script that reports a different
  LLVM major found an older or newer LLVM first on `PATH`.
- On macOS, put the versioned Homebrew LLVM first on `PATH`
  (`$(brew --prefix llvm@<major>)/bin`) so `llvm-sys` can locate the static
  libraries.
- After switching LLVM installs or `CC` / `CXX`, run
  `make clean` before rebuilding.
- If the program builds but you need a debugger, use
  `hew debug <file.hew> [-- args...]`.

## Debugging a program

Run a program under the available native debugger:

```sh
hew debug main.hew -- arg1 arg2
```

`hew debug` builds with debug information. To attach to a running program,
use `hew debug attach PID`. Your operating system's usual permissions apply.

If Hew reports **no debug information**, it still starts the debugger. You can
inspect registers and disassemble instructions. When the executable or shared
runtime still names `hew_fault_raise`, the debugger can also stop on a Hew
failure before the stack unwinds. Hew skips that breakpoint if the symbol is
missing.

For source lines and local variables, stop the program and rebuild it from
the source directory. For example, to rebuild `app` from `main.hew`, run

```sh
hew build -g main.hew -o app
```

Restart the rebuilt program and attach to its new PID. Keep any matching
`.debug` file, macOS `.dSYM` bundle or Windows `.pdb` beside the executable.
If macOS still refers to the original object files, keep them in place.

`-g` turns optimization off because optimized code can inline functions and
remove local variables. Add `--opt-level 2` to debug or profile optimized code.

In CDB, one source line can map to several instructions. If a source-line
breakpoint reports an ambiguous symbol, enable resolution for that debugger
session (CDB 10.0.25310.1001 or newer):

```text
dx @$debuggerRootNamespace.Debugger.Settings.EngineInitialization.ResolveAmbiguousBreakpoints = true
bp `main.hew:7`
```

Keep the backquotes: without them CDB defers the breakpoint and never sets it.

`dx NAME` shows the text of a string and the elements of a `Vec`.

For an editor using a GDB, LLDB or Windows debugger adapter, run
`hew debug --print-config main.hew` and use the JSON it prints as a launch
configuration. The command builds an executable under `target/hew-debug` in
the current directory; rerun it after changing the program.

A native debug build shows Hew stack frames on failure. The first line
points to the failure site. The other lines name the functions on the stack
and show where they were declared. Optimization can inline a call, and a
suspended function can have several native frames with the same Hew name.

Set `HEW_BACKTRACE=0` to suppress frames, `1` to request Hew frames even
without `-g`, or `full` to include runtime frames and addresses. To find
the call site, use the debug build that failed, the base from the build
line and the return address from the frame. For example, run
`hew debug symbolize ./app --base 0x100000000 --return-addresses 0x100002144`.
For the faulting instruction of a signal, omit `--return-addresses`.

A failed actor call returns `ActorError.Trapped(info)`; a crash hook receives
the same failure facts. Inspect `info.message`, `info.trap` and `info.site`,
or call `failure.backtrace(info)` for the captured frames. A missing site or
trace is represented by `None`. A bounded actor may also omit diagnostic detail
when it cannot retain it within its budget.

### A program keeps running after force-quitting `hew run` on macOS

Press Ctrl-C in the terminal, or send SIGTERM to the `hew run` process and
wait for it to exit. This lets the runner stop the compiled program and
remove its temporary directory.

Sending SIGKILL (`kill -9`) to the runner PID alone can leave the compiled
program running. To find it, list processes whose command contains the
temporary build path.

```sh
ps -ax -o pid=,command= | grep '[h]ew-run-'
```

Identify your program by its executable name and directory, then send SIGTERM
to that PID. If the program remains unresponsive, force-quit that same PID.
Once it has exited, you can remove that run's directory under
`$TMPDIR`. Other active runs use their own directories.

## Type errors & type inference

Common signs:

- a `type mismatch` error such as `expected i64, found string`
- `cannot infer type`
- `return type mismatch: expected ..., found ...`

What to check:

- Start with `hew check <file.hew>`.
- While iterating on the same file or directory, `hew check --watch
<file_or_dir>` reruns the check on every save; see
  [Watch mode](#watch-mode) below.
- Add explicit types to function parameters, return values, locals flowing into
  generic code, and any `_` placeholders.
- `type Foo = _;` currently fails closed with `cannot infer type for type alias`
  and a help suggestion to add a type annotation.
- `fn ... -> _` and trait default methods with bodies and `-> _` fail closed
  too: if the checker cannot resolve a concrete return type, Hew reports an
  inference error at the checker/output boundary instead of guessing later in
  serialization or codegen.
- When you hit a mismatch, fix the earliest ambiguous binding or return value,
  not only the final call site.

## Module & import resolution

Common signs:

- a module-not-found error for a local or package module
- a `cannot resolve import ...` diagnostic
- an `unused import: ...` warning while reorganizing imports

What to check:

- Run `hew check <file.hew>` or `hew build <file.hew>` against the real
  entry file, not a peer file inside a module directory.
- For `import greeting;`, Hew looks for `greeting.hew` beside the importer or,
  inside a package, `greeting/greeting.hew` in a directory-form module. The
  entry file stem must match the directory name. If both spellings exist, the
  import fails with ``import `greeting` is ambiguous: both ... exist`` —
  remove or rename one.
- Directory-form modules belong to a package. Without a `hew.toml` the import
  is not found, and the error says `greeting/greeting.hew forms a directory
module, and directory modules belong to a package`: run `hew init` in the
  project directory.
- Other top-level `.hew` files in that directory merge into the same module
  automatically. Subdirectories do not; import child modules explicitly, for
  example `import text_stats.words;`.
- Imports use paths relative to the importing file or its package root, never
  the working directory. A test in `tests/` can use the package's name
  (`import acme.http;`) or a path from its root (`import client;`). When a local
  path and a package-root path name distinct files, the import is ambiguous.
- Standard library imports are available under the last path segment:
  `import std.fs;` gives `fs`, and `import std.encoding.json;` gives `json`.
- Every `std.*` module resolves from one root: `HEW_STD` (the path to
  `std/` itself) when set, and otherwise the std shipped with the running
  binary — `<exe_dir>/../share/hew/std`, then `<exe_dir>/../std`, then the
  checkout a development binary was built from while it is still in that
  build's output. A `std/` beside your source or in the current directory is
  never used. "std not found" lists the directories tried; set `HEW_STD` or
  reinstall so the binary sits in its shipped layout.
- `hew.toml` does not configure the std root. Use `HEW_STD` when you need a
  different standard library.
- If the missing module is a package dependency, run `hew pkg install`. If it is
  undeclared in project metadata, add it with `hew add ...` first.
- Use the candidate-path list in the module-not-found error to confirm where Hew
  actually looked.
- Glob imports are rejected. Use a bare import (`import mod;`) for namespace
  access or a selective import (`import mod.{Name}`) for explicitly named
  symbols.
- To browse the shipped stdlib, generate docs for it directly:

  ```sh
  hew doc std/ --output-dir doc/std
  ```

  There is no `hew doc --list`; browse the generated pages instead.

See also:
[`../examples/directory_module_demo/README.md`](../examples/directory_module_demo/README.md),
[`../examples/multifile/README.md`](../examples/multifile/README.md), and
[`specs/HEW-SPEC-2026.md`](specs/HEW-SPEC-2026.md).

## Pattern matching & exhaustiveness

Common signs:

- `non-exhaustive match: missing Blue`
- the same kind of error when a `match` on `Option<T>` skips `None`
- the same kind of error when a `match` on `Result<T, E>` skips `Ok` or `Err`

What to check:

- Matches over enums, `Option<T>`, `Result<T, E>`, machine states, and `bool`
  are fail-closed: cover every case or add `_ => ...`.
- Scalar or open-ended values such as `i64` are fail-closed too: a `match` on
  an integer without a catch-all is a hard error
  (`non-exhaustive match: missing _`), not a warning. Add `_ => ...`.
- When a new variant or state lands, update old match sites before chasing
  downstream type errors.
- For machine-specific transition and exhaustiveness rules, see
  [`specs/MACHINE-SPEC.md`](specs/MACHINE-SPEC.md).

## Mutability & variable bindings

Common signs:

- a `cannot assign to immutable variable` error
- a `variable ... is already defined in this scope` error
- a warning that a variable shadows a binding in an outer scope

What to check:

- `let` bindings are immutable. Change a binding to `var` only when
  reassignment is actually intended.
- Same-scope rebinding is an error. Rename the second binding instead of
  treating it like reassignment.
- Nested-scope shadowing is a warning for locals, but it can be a hard error
  when it would shadow synthetic bindings such as actor fields.
- Prefix intentionally unused or intentionally shadowed names with `_` to
  suppress noise.

## Function calls & arity

Common signs:

- an `undefined function` error
- `cannot find value ... in this scope` / `cannot find type ... in this scope`
- `this function takes N argument(s) but M were supplied`

What to check:

- Fix spelling first. Hew can suggest close matches for values, functions,
  types, and fields.
- Re-check whether the call should stay qualified under a module
  (`utils.helper()`) or be brought into scope by a selective import.
- Recount arguments after refactors, especially when constructors or helper
  signatures changed.

## Wire type validation

Common signs:

- an `error: removed required field ...` compatibility failure
- `wire check: 1 error(s), 0 warning(s)`

What to check:

- Compare the current schema against a baseline with
  `hew wire check <file.hew> --against baseline.hew`.
- Treat field tags as stable IDs. Do not renumber or reuse them.
- An `added required field` error means older writers cannot supply the field.
  Use an `optional` field of type `Option<T>` with a fresh tag.
- Reserve the tag when deleting an optional field. Adding or removing required
  fields, changing field presence and extending a closed enum all fail
  compatibility checks.
- For `ActorError.Refused("incompatible service contract")` or
  `ServiceError.Incompatible`, check the operation and member named by the
  diagnostic, including any nested variant payload. Both nodes must support
  structural service contracts.
- Use the last released or otherwise agreed baseline schema, not another
  in-progress branch snapshot.

## Watch mode

`hew check`, `hew build`, `hew run` and `hew test` take `--watch`: they run
once, then run again whenever a `.hew` source under the watched file's
directory changes. A rerun stops a program that is still running first.

```sh
hew check --watch myapp.hew       # Re-check on every save
hew run --watch myapp.hew         # Rebuild and restart on every save
hew test --watch                  # Rerun the tests on every save
```

This is the recommended inner loop for type-error hunts and refactors. Exit
with `Ctrl-C`.

To keep a program running across edits, with its actors' state, use
[`hew live`](hew-language-guide.md#edit-a-running-program).

## Documentation generation

Common signs:

- `Error: <file>: <message>` on stderr and one or more modules missing from
  the output directory
- `No .hew files found` followed by exit 1
- `No modules to document` followed by exit 1
- `invalid documentation site config` followed by a TOML location
- `--open` has no visible effect

What to check:

- Files that fail to parse are **skipped**: their errors are printed to stderr,
  but documentation for any valid files in the same run is still written.
  `hew doc` exits 1 after generation if any file had parse errors. Run
  `hew check <file.hew>` on each source file first to identify and fix parse
  errors so all modules appear in the output.
- Parse **warnings** are also printed to stderr, but they do not block
  generation or force a non-zero exit on their own.
- With no input paths, `hew doc` looks for `hew.toml` in the current directory
  and its parents. If you see `E_NO_MANIFEST`, pass a file or directory
  explicitly, such as `hew doc .` to document the current tree.
- To browse the stdlib, point `hew doc` at the shipped stdlib tree itself
  (`hew doc std/` from a repo checkout or install tree root).
- `--site-config` is optional. If supplied, its TOML must use the documented
  field names; unknown fields are rejected so a publishing typo does not
  silently change the generated collection.
- `--open` only opens `index.html` after HTML generation. It is silently
  ignored when `--format markdown` is set.
- The output directory (default `./doc`) is created automatically. If creation
  fails (e.g. a permissions issue), the error is printed to stderr and
  `hew doc` exits 1.

## Related docs

- [`../tools/hew-cli/README.md`](../tools/hew-cli/README.md) — CLI command reference
- [`../examples/README.md`](../examples/README.md) — runnable example entry
  points
- [`../examples/directory_module_demo/README.md`](../examples/directory_module_demo/README.md)
  — directory-form modules
- [`../examples/multifile/README.md`](../examples/multifile/README.md) —
  multi-file module patterns
- [`cross-platform-build-guide.md`](cross-platform-build-guide.md) — native
  toolchain setup
- [`specs/HEW-SPEC-2026.md`](specs/HEW-SPEC-2026.md) — language and module-system rules
- [`specs/MACHINE-SPEC.md`](specs/MACHINE-SPEC.md) — machine semantics
- [`diagrams.md`](diagrams.md) — compiler pipeline and runtime diagrams

If you still need help, include the exact `hew` command, the entry-point file
path, the full diagnostic output, `hew version`, and your OS/toolchain details.
