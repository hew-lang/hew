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

## HTTP

A program that uses `std.net.http.server` or `std.net.http.client` runs on a
network that exists only inside its page. The page is told when the program
listens, and sends it requests:

```js
const { request } = runInWorker(
  worker,
  { runtime, program },
  { onListen: (port, open) => console.log(port, open) },
);
const { status, headers, body } = await request({
  port: 8080,
  method: "POST",
  target: "/items?page=2",
  headers: [["content-type", "text/plain"]],
  body: "hello",
});
```

A second argument takes `onHead` and `onChunk`, which report a streamed
response as it arrives, and an `AbortSignal`. Show HTML from a program in an
`<iframe sandbox>`, so that it cannot act as your page.

- `localhost`, `127.0.0.0/8`, `[::1]` and `*.localhost` are the program itself.
- Requests to other sites fail unless you pass `outside: true`. They then go
  through the browser's `fetch`, so the site must allow requests from your page
  (CORS), and an `https` page cannot reach `http` sites. They carry no cookies
  and no referrer. Private network addresses are always refused.
- A request arrives with its whole body. The server's limits on connections and
  slow clients are checked but have nothing to act on.
- Once a program uses HTTP, its delays take real time, and `timeLimitMs` does
  not count the time it spends waiting. Give people a way to stop a server.

The host pauses the program while it waits, which needs WebAssembly JavaScript
Promise Integration: Chrome or Edge 137, Firefox 153, Safari 27, or Node 24.
`supportsHttp` says whether the engine has it. Without it, a program that uses
HTTP is refused before it starts, and every other program runs.

Runs on one thread or worker take turns, and each run's `timeLimitMs` starts
when its turn does.

What a program sees:

- **stdin**: the bytes given, then end of input.
- **Files**: `files` becomes the working directory `.`, held in memory.
  The result returns the directory as the program left it.
- **Time**: unless it uses HTTP, monotonic time is virtual — a sleep returns at once with the clock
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

## Stack exhaustion

Serve `stack.js` with the other files in `src/`. Both compilers write a
`hew.stack` section in new side modules. A host that understands it wraps
the existing `hew_stack_check` import. Old modules and other hosts keep
the linear stack check.

The first check sets a mark below the top of the linear stack. Above the
mark, calls stay in WebAssembly. Below it the host periodically makes a
short chain of calls to check for room on the engine stack. A wider
function in the module brings the mark closer to the top and shortens the
interval. The mark stays in place across returns and suspensions. The
counter measures calls until the next probe, so it needs no adjustment
when an actor parks or a function returns.

If the probe runs out of space, the guest fails at function entry. Cleanup
can use part of the reserve. Each call during that unwind checks for room
to return a fault. A successful full probe restores the ordinary interval.
The runtime's linear stack limit still applies.

In Chromium and Firefox, a program that uses HTTP runs on a stack of its own
so that it can pause for a request. The probe can't measure that stack. The
browser compiler therefore makes each function of such a program reserve its
likely share of it on the linear stack as well, where the entry check counts
it. Modules from `hew build --link=dynamic` don't, so there a deep recursion
can still end without cleanup. Safari's engine has one stack for both.

An engine can still exhaust its stack outside a check. In that case the
guest has already unwound. The host writes `hew: failure: StackOverflow (215)`
to stderr within `maxOutputBytes` and exits 1 with an extra
`error: "StackOverflow (215)"` field. Only this fallback loses guest cleanup.
See the [browser comparison](https://github.com/hew-lang/hew/blob/main/docs/browser-compiler-parity.md).

## Testing

```sh
make wasm-host-test            # unit tests
make wasm-host-browser-test    # every wasi acceptance case, in Chromium
make wasm-host-browser-test WASM_HOST_BROWSERS="chromium webkit"
```

`bin/hew-wasm-run.mjs` runs a side module under Node the way `wasmtime run`
runs a static one; the `wasi_run_e2e` acceptance shards use it to run every
case through this host at O0 and O2.
