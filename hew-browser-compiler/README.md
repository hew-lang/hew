# Compile Hew in a browser

**Experimental.** The interface can change in any release. The compiler
does few optimizations: in four benchmarks, programs took 1.2 to 2.1 times as
long as the module LLVM makes at `--opt-level 2`. Sockets, HTTP, processes, distributed nodes and C code are
refused with a diagnostic.

**Deep recursion.** Browsers give WebAssembly about 1 MB of native stack, and a
page cannot raise it. A program that recurses past that ends with status
`trapped` and the browser's own message, `Maximum call stack size exceeded` in
Chromium. Hew's `StackOverflow` check does not get to run, so no supervisor
restarts the failed actor. It never hangs or prints a wrong result. The same
module runs normally in Node through `hew-wasm-run`, which gives it a larger
stack. [`browser-stack-limited.txt`](https://github.com/hew-lang/hew/blob/main/hew-wasm-host/test/browser-stack-limited.txt)
lists the 15 acceptance cases that reach the limit.

Build from the repository root with wasm-pack and the Rust target
`wasm32-unknown-unknown`. In managed environments, put the wasm-bindgen CLI
matching `Cargo.lock` on `PATH` and set `WASM_PACK_MODE=no-install`.

```sh
make browser-compiler wasm-runtime-release
```

## One worker for the editor and compiler

Import the default initializer and named editor functions from
`@hew-lang/browser-compiler` in place of `@hew-lang/wasm`. The editor uses the
same inputs, UTF-8 byte offsets and JSON results, including optional input
files for `analyze`, `type_check` and `semantic_tokens`. Pages that use the
sandbox bytecode VM and its host bridges still need `@hew-lang/wasm`.

Without a bundler, serve the contents of `target/browser-compiler/` together
with `target/wasm32-wasip1/release/hew_runtime.wasm` and the JavaScript files
from `hew-wasm-host/src/`. Serve WebAssembly with MIME type `application/wasm`
so the initializer can compile the download as it arrives. Compilation and
execution stay in the browser.

Load this module worker when the page opens. Initialization and runtime
download overlap. Keep the compiler alive so later edits reuse the checked
standard library. Each compile gets fresh project files and diagnostics.

```js
import init, { Compiler, hover } from "./hew_browser_compiler.js";
import { runInWorker } from "./index.js";

const [bytes] = await Promise.all([
  fetch("./hew_runtime.wasm").then((response) => response.arrayBuffer()),
  init(),
]);
const runtime = await WebAssembly.compile(bytes);
const compiler = new Compiler(new Uint8Array(bytes));
compiler.warm_up();
self.postMessage({ ready: true });

self.onmessage = async ({ data: { source, offset } }) => {
  if (offset !== undefined) {
    self.postMessage({ hover: JSON.parse(hover(source, offset)) });
    return;
  }
  const { bytes: program, diagnostics } = compiler.compile(source);
  self.postMessage({ diagnostics });
  if (!program) return;

  const worker = new Worker("./worker.js", { type: "module" });
  try {
    const { result } = runInWorker(
      worker,
      { runtime, program, timeLimitMs: 5000 },
      { stdout: (chunk) => self.postMessage({ chunk }) },
    );
    self.postMessage({ result: await result });
  } finally {
    worker.terminate();
  }
};
```

Wait for `{ ready: true }` before enabling Run. The optional `warm_up()`
compiles an empty `main` to prepare the implicit standard library and the
code generator. It discards the module without running it. Editor calls
reuse their own checked library because they check 64-bit sandbox programs
and the compiler targets 32-bit WASI.

Post `{ source }` to run or `{ source, offset }` for a hover. Decode the
output chunks with a streaming `TextDecoder`. The runtime module can be
shared with each execution worker. The host creates fresh instances for
every run. Call `compiler.free()` if you discard it while keeping its
worker alive.

Both synchronous compile methods return a `CompileResult`. Its `diagnostics`
array has the same fields as the checker in `@hew-lang/wasm`, including
warnings, fixes, notes and suggestions. A back-end refusal has phase
`codegen` and carries the call site when known. Only successful results
include `bytes`, a `Uint8Array`.
The constructor throws for an invalid runtime. For a project, pass
`compile_project(entry, paths, contents)` the entry path and two parallel arrays
of relative paths and source strings. Include the entry and its text at the same
index. The compiler checks imports against the runtime and writes its build ID
into the side module. The host checks the ID again before running the program.

Use `hew_browser_compiler::Compiler` for a Rust host. The corresponding result
holds `Option<Vec<u8>>` and a vector of diagnostics. The `compile` example
accepts a runtime path followed by pairs of source and destination paths.

## Implementation

The default `hew-codegen-rs` feature selects LLVM. Its `browser` feature exposes
a separate compilation of the same physical lowering through `hew-codegen-wasm`.
Cargo can unify the two features without changing the native backend. Building
both compiles the lowering twice. A build script reads ABI constants from the
host runtime so the web compiler can use them without linking the runtime into
the compiler.

`hew-wasm-ir` implements the builder API, wasm32 layout and indexed SSA. The
emitter groups single-entry cycles into wasm loops. Multi-entry cycles and
coroutine re-entry use a dispatcher. Each edge transfers phi values in parallel.
Scalar storage with no escaping address can become a local. Coroutines keep
addressable storage and values that may survive suspension in their heap frame.
The first two words hold resume and destroy table indices. Each callback
re-enters the body at the corresponding successor of the last suspension.

## Tests

Install the host package's development dependencies and Playwright Chromium. On
Linux, run the following with GNU timeout available.

```sh
npm --prefix hew-wasm-host ci --ignore-scripts
timeout -k 10 1200 make browser-compiler-test
timeout -k 10 2400 make browser-compiler-cases
```

The first target compares host Rust compilation and Node execution with
`hew run`, then compiles and runs the examples in Chromium. The second target
compiles each WASI acceptance case once in Chromium and checks validation,
stdout and exit status. For the existing browser stack limit cases, the harness
reports a browser trap separately and checks the same module in Node with the
host's larger worker stack. Only an expected stack trap with matching Node
output and exit status is accepted.

`make fuzz-parity` runs the same compiler bundle in Node as the `browser`
engine, alongside native O0 and O2, Wasmtime and the sandbox VM. Set
`FUZZ_PARITY_SEEDS=0..100` to compare 100 generated programs.

## Measure the wait

After building the compiler and release runtime, run from the repository root.

```sh
timeout -k 10 2500 node hew-browser-compiler/test/measure.mjs target/wasm32-wasip1/release/hew_runtime.wasm
```

The optional second argument is a regular expression over manifest IDs and
`milestone`. Set `TRIALS` for independent cold starts per example, `RATES`
for a comma-separated list of CPU rates (default 1,4,6), or `STREAM=1` for
streaming compilation. The harness serves Brotli files on loopback with
caching disabled. It checks the full output and records milliseconds to the
first chunk in the page, along with per-stage timings, asset sizes and load.
Fetches and module compilation overlap. With streaming the compilation
columns measure the remaining wait after download.

The cold click starts with a new page. A separate page loads both modules
and calls `warm_up()` before its first click. The harness
reports that preparation separately. The first click, a repeated click and
two edits share that page's worker, compiler and runtime module. Group medians
give each program equal weight. Chromium applies DevTools CPU throttling
to the page and may leave the dedicated worker at full speed. Use `PAGE=1`
as a control to run the same code on the throttled page thread.

The harness drives Playwright's Chromium over the DevTools pipe. It leaves
network recording off because capturing response bodies skews the timings
for modules of different sizes. Set `CHROMIUM_EXECUTABLE_PATH` to select
another local Chromium executable.
