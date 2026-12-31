# Compile Hew in a browser

**Experimental.** The interface can change in any release. The compiler
does a few optimizations, including keeping comparisons on the WebAssembly
stack for branches. For compute-heavy loops, LLVM at `--opt-level 2` is
still faster. Sockets, HTTP, processes, distributed nodes and C code are
refused with a diagnostic.

## Run a program in a page

Install the compiler and the host that runs what it compiles, from the same
release. For a release candidate, add `@next` to both names.

```sh
npm install @hew-lang/browser-compiler @hew-lang/wasm-host
```

The compiler package contains `hew_runtime.wasm`, the runtime and standard
library that compiled programs link against. Save this as `index.html` next to
`node_modules`:

```html
<!doctype html>
<pre id="output"></pre>
<script type="importmap">
  {
    "imports": {
      "@hew-lang/browser-compiler": "./node_modules/@hew-lang/browser-compiler/hew_browser_compiler.js",
      "@hew-lang/browser-compiler/": "./node_modules/@hew-lang/browser-compiler/",
      "@hew-lang/wasm-host": "./node_modules/@hew-lang/wasm-host/src/index.js",
      "@hew-lang/wasm-host/worker": "./node_modules/@hew-lang/wasm-host/src/worker.js"
    }
  }
</script>
<script type="module">
  import init, { Compiler } from "@hew-lang/browser-compiler";
  import { runInWorker } from "@hew-lang/wasm-host";

  const source = `
actor Counter {
    var count: i64;

    receive fn increment(n: i64) -> i64 {
        count = count + n;
        count
    }
}

fn main() {
    let counter = spawn Counter { count: 0 };
    println(counter.increment(5).expect("the counter replies"));
    println(counter.increment(3).expect("the counter replies"));
}
`;

  const output = document.querySelector("#output");
  const url = import.meta
    .resolve("@hew-lang/browser-compiler/hew_runtime.wasm");
  const [bytes] = await Promise.all([
    fetch(url).then((response) => response.arrayBuffer()),
    init(),
  ]);
  const runtime = await WebAssembly.compile(bytes);
  const compiler = new Compiler(new Uint8Array(bytes));

  const { bytes: program, diagnostics } = compiler.compile(source);
  for (const { severity, message } of diagnostics) {
    output.append(`${severity}: ${message}\n`);
  }
  if (program) {
    const worker = new Worker(
      import.meta.resolve("@hew-lang/wasm-host/worker"),
      {
        type: "module",
      },
    );
    const text = new TextDecoder();
    const show = (chunk) => output.append(text.decode(chunk, { stream: true }));
    const { result } = runInWorker(
      worker,
      { runtime, program, timeLimitMs: 5000 },
      { stdout: show, stderr: show },
    );
    const { status, exitCode } = await result;
    output.append(`${status} ${exitCode}\n`);
    worker.terminate();
  }
</script>
```

Serve the folder over HTTP, for example with `python3 -m http.server`, and open
the page. It prints `5`, `8` and `exited 0`. Nothing is sent to a server: the
page downloads these files once, then compiles and runs in the browser.

With Vite, drop the import map and let it find the three files:

```js
import compilerUrl from "@hew-lang/browser-compiler/compiler.wasm?url";
import runtimeUrl from "@hew-lang/browser-compiler/hew_runtime.wasm?url";
import HewWorker from "@hew-lang/wasm-host/worker?worker";
```

Pass `{ module_or_path: compilerUrl }` to `init`, fetch `runtimeUrl`, and start
the worker with `new HewWorker()`. The worker is an ES module, so set
`worker: { format: "es" }` in the Vite configuration.

## Run tests in a page

Keep the compiler and the compiled suite in a module worker. A second worker
runs the tests, each in a fresh WASI instance with its own copy of the
submitted files. The compiler worker can stop a loop even if the guest never
calls the runtime.

Serve the compiler package at `/compiler/` and the host's `src/` at `/host/`.
Save this as `tests.js`.

```js
import init, { Compiler } from "/compiler/hew_browser_compiler.js";
import { runInWorker } from "/host/index.js";

const ready = Promise.all([
  fetch("/compiler/hew_runtime.wasm").then((r) => r.arrayBuffer()),
  init(),
]).then(async ([bytes]) => ({
  compiler: new Compiler(new Uint8Array(bytes)),
  runtime: await WebAssembly.compile(bytes),
}));
const createWorker = () => new Worker("/host/worker.js", { type: "module" });
const onEvent = (event) => postMessage(event);
let suite, controller;

self.onmessage = async ({ data }) => {
  if (data.stop) return controller?.abort();
  if (controller) return;
  const { compiler, runtime } = await ready;
  if (data.files) {
    suite?.free();
    suite = undefined;
    suite = compiler.compile_tests(
      Object.keys(data.files),
      Object.values(data.files),
      { ...data.options, onEvent },
    );
    postMessage({ tests: suite.tests, diagnostics: suite.diagnostics });
    return;
  }
  controller = new AbortController();
  try {
    const summary = await suite.run({
      runtime,
      createWorker,
      runInWorker,
      onEvent,
      signal: controller.signal,
      only: data.only,
      seed: data.seed,
    });
    postMessage({ summary });
  } finally {
    controller = undefined;
  }
};
```

From the page, send the project once and run it when discovery completes.

```js
const worker = new Worker("/tests.js", { type: "module" });
worker.onmessage = ({ data }) => {
  if (data.tests?.length && data.diagnostics instanceof Array)
    worker.postMessage({});
  if (data.event === "test_finished") console.log(data.identity, data.outcome);
  if (data.summary) console.log(data.summary.text);
};
worker.postMessage({
  files: {
    "lesson.hew": `fn twice(x: i64) -> i64 { x + x }
#[test] fn doubles() { assert(twice(3) == 6); }
#[test] fn zero() { assert(twice(0) == 0); }`,
  },
});
```

Send `{ only: "lesson.hew::doubles", seed: "42" }` to replay one test without
compiling again. Use the string in `report.seed` to preserve all 64 bits.
Send `{ stop: true }` to cancel. Completed events stand and the summary counts
only finished tests. To interrupt compilation, terminate the compiler worker.

Compilation emits `test_discovered` and `file_compiled`. Read compiler messages
from `suite.diagnostics`. A file that fails to compile has no test verdicts.
An empty project returns an empty list. A run emits `run_started`,
`test_started`, `test_finished` and `run_finished`. Invalid requests such as
an unknown identity emit `error` and reject the call. Identities and selectors
use project-relative paths. Positions are UTF-8 byte ranges. Each result has
`text` and the same JSON fields as `hew test`, including the captured output,
assertion operands and schedule. The summary's `text` contains the whole run.

Use `options.paths` to select files, directories or `file.hew::name`. The
default selects all project sources. Imports alone do not select more tests.
`filter` matches part of the identity. Other options include `partition`,
`ignored`, `include_ignored`, `show_output`, `cases`, `schedule`, `schedules`,
`seed`, `step_budget` and `timeout_ms`. A test's `#[timeout]` takes precedence.
`#[real_time]` uses the host clock. Doc examples require `hew test --doc`.

The checker checks a whole module before selecting reachable code. If one
test calls `net.connect`, even selecting a sibling that only checks arithmetic
produces the TCP diagnostic. Put tests that require native capabilities in
their own module. Other modules still run.

## Deep recursion

A browser sets the worker's stack size. With the current host, a function
that finds too little room at entry raises `StackOverflow`. Its callers
unwind normally, and a supervisor can restart a crashed actor. Very deep
finite calls can still fail before reaching their base case, including
some programs that make 10,000 calls. The Node runner gives the same
module a larger stack.

Copy the entire host `src/` directory, including `stack.js`. See the
[browser comparison](https://github.com/hew-lang/hew/blob/main/docs/browser-compiler-parity.md) for measured
depths and the distinction between a guest fault and a host stop.

## One worker for the editor and compiler

Import the default initializer and named editor functions from
`@hew-lang/browser-compiler` in place of `@hew-lang/wasm`. The editor uses the
same inputs, UTF-8 byte offsets and JSON results, including optional input
files for `analyze`, `type_check` and `semantic_tokens`. Pages that use the
sandbox bytecode VM and its host bridges still need `@hew-lang/wasm`.

A worker does not use the page's import map. Without a bundler, copy
`hew_browser_compiler.js`, `hew_browser_compiler_bg.wasm` and
`hew_runtime.wasm` from the compiler package and the files in `src/` from the
host package into one folder, and put this worker beside them. Serve
WebAssembly with MIME type `application/wasm` so the initializer can compile
the download as it arrives.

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

## Use the compiler

Reuse the compiler across edits. Compilation is synchronous. Both methods return
a `CompileResult`. Its `diagnostics` array has the same fields as the checker in
`@hew-lang/wasm`, including warnings, fixes, notes and suggestions. Positions
are UTF-8 byte offsets. A back-end refusal has phase `codegen` and carries the
call site when known. Only successful results include `bytes`, a `Uint8Array`.
The constructor throws for an invalid runtime. For a responsive editor, load the
compiler in its own worker. For a project, pass
`compile_project(entry, paths, contents)` the entry path and two parallel arrays
of relative paths and source strings. Include the entry and its text at the same
index. The result's `used_files` names the files a compiled program imports.
The compiler checks imports against the runtime and writes its build ID
into the side module. The host checks the ID again before running the program.

A program needs a `main`; a file with only tests or a library is refused with
`E_NO_MAIN`.

Use `hew_browser_compiler::Compiler` for a Rust host. The corresponding result
holds `Option<Vec<u8>>` and a vector of diagnostics. The `compile` example
accepts a runtime path followed by pairs of source and destination paths.

## Build from source

Build from the repository root with wasm-pack and the Rust target
`wasm32-unknown-unknown`. In managed environments, put the wasm-bindgen CLI
matching `Cargo.lock` on `PATH` and set `WASM_PACK_MODE=no-install`.

```sh
make browser-compiler wasm-runtime-release
```

The compiler is in `target/browser-compiler/` and the runtime in
`target/wasm32-wasip1/release/`. `make npm-packages` stages the npm packages
under `target/npm/`. The compiler embeds the Hew standard library sources.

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
`hew run`, then runs the examples and compares test events in Chromium. The second target
compiles each WASI acceptance case once in Chromium and checks validation,
stdout and exit status. For the existing browser stack limit cases, the harness
reports a browser trap separately and checks the same module in Node with the
host's larger worker stack. Only an expected stack trap with matching Node
output and exit status is accepted.

`make fuzz-parity` runs the same compiler bundle in Node as the `browser`
engine, alongside native O0 and O2, Wasmtime and the sandbox VM. Set
`FUZZ_PARITY_SEEDS=0..100` to compare 100 generated programs.

For the full [browser parity comparison](https://github.com/hew-lang/hew/blob/main/docs/browser-compiler-parity.md),
use the same prerequisites, Wasmtime and the standard Hew development setup.

```sh
make browser-parity
```

This runs the generated programs, fixed boundary probes, acceptance cases,
additional tests and examples. It saves each engine’s observations in
`target/browser-parity.json` and replays matching acceptance cases in Chromium
with LLVM’s stderr from `target/browser-parity-cases.json`. Both files follow `CARGO_TARGET_DIR`. The summary separates
matching executions from documented differences, native services, checker
refusals and negative examples. An unexpected result fails the command.

To isolate one case, set the selection and engines explicitly. The `side`
engine loads LLVM’s dynamic WASI output into the same host as `browser`.

```sh
make fuzz-parity FUZZ_PARITY_SOURCE='--acceptance ^defer-checked-fault$' \
  FUZZ_PARITY_ENGINES=side,browser,native-O0,native-O2
```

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
