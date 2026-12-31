# Compile Hew in a browser

**Experimental.** The interface can change in any release. The generated code is
not optimized: a program that spends its time in tight loops can take several
times as long as the module `hew build --target wasm32-wasi` produces, and some
take far longer. Sockets, HTTP, processes, distributed nodes and C code are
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
index. The compiler checks imports against the runtime and writes its build ID
into the side module. The host checks the ID again before running the program.

**Deep recursion.** Browsers give WebAssembly about 1 MB of native stack, and a
page cannot raise it. A program that recurses past that ends with status
`trapped` and the browser's own message, `Maximum call stack size exceeded` in
Chromium. Hew's `StackOverflow` check does not get to run, so no supervisor
restarts the failed actor. It never hangs or prints a wrong result. The same
module runs normally in Node through `hew-wasm-run`, which gives it a larger
stack. [`browser-stack-limited.txt`](https://github.com/hew-lang/hew/blob/main/hew-wasm-host/test/browser-stack-limited.txt)
lists the 15 acceptance cases that reach the limit.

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

`hew-wasm-ir` implements the builder API, wasm32 layout and indexed SSA. Its
emitter uses a block dispatcher with parallel phi transfers. A coroutine keeps
addressable storage and values used across blocks in its heap frame. The first
two words hold resume and destroy table indices. Each callback re-enters the
body at the corresponding successor of the last suspension.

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
