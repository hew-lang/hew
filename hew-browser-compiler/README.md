# Compile Hew in a browser

Build from the repository root with wasm-pack and the Rust target
`wasm32-unknown-unknown`. In managed environments, put the wasm-bindgen
CLI matching `Cargo.lock` on `PATH` and set `WASM_PACK_MODE=no-install`.

```sh
make browser-compiler wasm-runtime-release
```

Serve the contents of `target/browser-compiler/` together with
`target/wasm32-wasip1/release/hew_runtime.wasm` and the JavaScript files from
`hew-wasm-host/src/`. Once these assets load, compilation and execution stay
in the browser. The compiler embeds the Hew standard library sources.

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
  const program = compiler.compile('fn main() { println("hello"); }');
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

Reuse the compiler across edits. Compilation is synchronous and throws a
diagnostic string on failure. For a responsive editor, load the compiler in
its own worker. For a project, pass `compile_project(entry, paths, contents)`
the entry path and two parallel arrays of relative paths and source strings.
Include the entry in both arrays. The compiler checks imports against the
runtime and writes its build ID into the side module. The host checks the ID
again before running the program.

## Implementation

The default `hew-codegen-rs` feature selects LLVM. Its `browser` feature
exposes a separate compilation of the same physical lowering through
`hew-codegen-wasm`. Cargo can unify the two features without changing the
native backend. Building both compiles the lowering twice. A build script
reads ABI constants from the host runtime so the web compiler can use them
without linking the runtime into the compiler.

`hew-wasm-ir` implements the builder API, wasm32 layout and indexed SSA.
Its emitter uses a block dispatcher with parallel phi transfers. A coroutine
keeps addressable storage and values used across blocks in its heap frame.
The first two words hold resume and destroy table indices. Each callback
re-enters the body at the corresponding successor of the last suspension.

## Tests

Install the host package's development dependencies and Playwright Chromium.
On Linux, run the following with GNU timeout available.

```sh
npm --prefix hew-wasm-host ci --ignore-scripts
timeout -k 10 1200 make browser-compiler-test
timeout -k 10 2400 make browser-compiler-cases
```

The first target compares host Rust compilation and Node execution with
`hew run`, then compiles and runs the examples in Chromium. The second
target compiles each WASI acceptance case once in Chromium and checks
validation, stdout and exit status. For the existing browser stack limit
cases, the harness reports a browser trap separately and checks the same
module in Node with the host's larger worker stack. Only an expected stack
trap with matching Node output and exit status is accepted.
