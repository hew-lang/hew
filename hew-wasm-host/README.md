# hew-wasm-host

Runs compiled Hew programs in a browser, a WebView or Node.

A program built with

```sh
hew build main.hew --target wasm32-wasi --link=dynamic -o main.wasm
```

is a side module of a few kilobytes. It imports the runtime and standard
library from `hew_runtime.wasm`, which ships in the WASI SDK of the same
release (`lib/wasm32-wasip1/`) and in `@hew-lang/browser-compiler`. A page downloads and compiles the runtime
once; each program then loads in milliseconds. Both modules carry a
`hew.runtime` identity, and the host refuses a program built against a
different runtime.

For a browser using native modules, serve the package’s `src/` directory
at `/hew-host/` and add this import map before the example’s module script.

```html
<script type="importmap">
  {
    "imports": {
      "@hew-lang/wasm-host": "/hew-host/index.js",
      "@hew-lang/wasm-host/worker": "/hew-host/worker.js"
    }
  }
</script>
```

```js
import { runInWorker } from "@hew-lang/wasm-host";

const runtime = await WebAssembly.compileStreaming(fetch("/hew_runtime.wasm"));
const program = await WebAssembly.compileStreaming(fetch("/main.wasm"));
const worker = new Worker(import.meta.resolve("@hew-lang/wasm-host/worker"), {
  type: "module",
});
const { result, cancel } = runInWorker(
  worker,
  {
    runtime,
    program,
    stdin: "first line\n",
    files: { "data.txt": "hello" },
    timeLimitMs: 5000,
  },
  { stdout: (bytes) => console.log(new TextDecoder().decode(bytes)) },
);
const { status, exitCode, files } = await result;
```

`run(options)` does the same on the calling thread.

Runs on one thread or worker take turns, and each run's `timeLimitMs` starts
when its turn does.

What a program sees:

- **stdin**: the bytes given, then end of input.
- **Files**: `files` becomes the working directory `.`, held in memory.
  The result returns the directory as the program left it.
- **Time**: monotonic time is virtual — a sleep returns at once with the clock
  moved to its deadline, so timers order as they would natively without
  waiting. Wall-clock (`CLOCKID_REALTIME`) time uses a fixed deterministic epoch
  by default, or the host wall clock when `live: true`.
- **Randomness**: seeded by `seed` by default (`replayable: true`), so a run
  repeats exactly. Pass `live: true` to draw real host entropy from Web Crypto
  (`crypto.getRandomValues`) and mark the result `replayable: false`.
- **Budgets**: `timeLimitMs` stops the program at its next WASI host call; on a
  worker, the worker is terminated if no call comes. Cancelling a run or
  terminating its worker for a budget or output error cancels all other
  runs queued on that worker. `maxOutputBytes` limits
  stdout plus stderr.

A worker can exhaust its native stack before Hew's own stack check fires.
In that case the host writes `hew: failure: StackOverflow (215)` to stderr
and returns `{ status: "exited", exitCode: 1, error: "StackOverflow (215)", … }`.
The `error` field distinguishes this from a program that exits with code 1.
The engine has already unwound the guest, so the host cannot run deferred
cleanup or restart a supervised actor. The diagnostic counts toward
`maxOutputBytes`. See `test/browser-stack-limited.txt` for affected cases.

## Testing

```sh
make wasm-host-test            # unit tests
make wasm-host-browser-test    # every wasi acceptance case, in Chromium
make wasm-host-browser-test WASM_HOST_BROWSERS="chromium webkit"
```

`bin/hew-wasm-run.mjs` runs a side module under Node the way `wasmtime run`
runs a static one; the `wasi_run_e2e` acceptance shards use it to run every
case through this host at O0 and O2.
