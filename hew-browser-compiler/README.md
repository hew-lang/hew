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

The npm package will be `@hew-lang/browser-compiler`; it is not published yet. Import its default
initializer and named `Compiler` export. For a page without a bundler, serve the
contents of `target/browser-compiler/` together with
`target/wasm32-wasip1/release/hew_runtime.wasm` and the JavaScript files from
`hew-wasm-host/src/`. Once these assets load, compilation and execution stay in
the browser. The compiler embeds the Hew standard library sources.

```js
import init, { Compiler } from "./hew_browser_compiler.js";
import { runInWorker } from "./index.js";

await init();
const bytes = new Uint8Array(
  await (await fetch("./hew_runtime.wasm")).arrayBuffer(),
);
const runtime = await WebAssembly.compile(bytes);
const compiler = new Compiler(bytes);
const worker = new Worker("./worker.js", { type: "module" });
const output = new TextDecoder();
try {
  const { bytes: program, diagnostics } = compiler.compile(
    'fn main() { println("hello"); }',
  );
  for (const item of diagnostics) console.log(item.severity, item.message);
  if (!program) throw new Error("Hew compilation failed");
  const { result } = runInWorker(
    worker,
    { runtime, program, timeLimitMs: 5000 },
    {
      stdout: (chunk) => console.log(output.decode(chunk, { stream: true })),
    },
  );
  console.log(await result);
} finally {
  worker.terminate();
  compiler.free();
}
```

Reuse the compiler across edits. Compilation is synchronous. Both methods return
a `CompileResult`. Its `diagnostics` array has the same fields as the checker in
`@hew-lang/wasm`, including warnings, fixes, notes and suggestions. Positions
are UTF-8 byte offsets. A back-end refusal has phase `codegen` and carries the
call site when known. Only successful results include `bytes`, a `Uint8Array`.
The constructor throws for an invalid runtime. For a responsive editor, load the
compiler in its own worker. For a project, pass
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
