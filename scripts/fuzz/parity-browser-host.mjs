// Compile with the web package, or read a side module that LLVM built, and run
// it with the package's loader. The parity driver kills this process if a
// compile or a guest runs past its per-program deadline.
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { createInterface } from "node:readline";
import { pathToFileURL } from "node:url";
import { Worker } from "node:worker_threads";
import { runInWorker } from "../../web/hew-wasm-host/src/index.js";

const target = process.env.CARGO_TARGET_DIR ?? "target";
const directory = resolve(target, "browser-compiler");
const { default: init, Compiler } = await import(
  pathToFileURL(resolve(directory, "hew_browser_compiler.js")).href
);
await init({
  module_or_path: readFileSync(
    resolve(directory, "hew_browser_compiler_bg.wasm"),
  ),
});
const raw = readFileSync(
  resolve(target, "wasm32-wasip1/debug/hew_runtime.wasm"),
);
const runtime = await WebAssembly.compile(raw);
const compiler = new Compiler(raw);

let program, worker;
async function handle({
  repeat,
  module,
  source,
  entry,
  project,
  args = ["main"],
  env,
  files = {},
  stdin = "",
  cap,
  timeout,
}) {
  let bytes;
  if (repeat) {
    if (!program) throw Error("No compiled test module");
  } else if (module) {
    bytes = readFileSync(module);
  } else {
    const result = project
      ? compiler.compile_project(
          entry,
          Object.keys(project),
          Object.values(project),
        )
      : compiler.compile(source);
    if (!result.bytes)
      return { phase: "compile", diagnostics: result.diagnostics };
    bytes = result.bytes;
  }
  if (!repeat) program = await WebAssembly.compile(bytes);
  const stdout = [],
    stderr = [];
  // Match hew-wasm-run's native stack so recursive guests reach Hew's own
  // stack check before V8's. Each run instantiates fresh guest and runtime state.
  worker ??= new Worker(
    new URL("../../web/hew-wasm-host/src/worker.js", import.meta.url),
    { resourceLimits: { stackSizeMb: 256 } },
  );
  let result, limit;
  try {
    const run = runInWorker(
      worker,
      {
        runtime,
        program,
        args,
        env,
        stdin: Buffer.from(stdin),
        files: Object.fromEntries(
          Object.entries(files).map(([name, path]) => [
            name,
            readFileSync(path),
          ]),
        ),
        maxOutputBytes: cap,
        timeLimitMs: timeout,
      },
      {
        stdout: (chunk) => stdout.push(Buffer.from(chunk)),
        stderr: (chunk) => stderr.push(Buffer.from(chunk)),
      },
    );
    // The program's own limit leaves out the time a server waits for requests.
    limit = setTimeout(() => run.cancel(), timeout + 1000);
    result = await run.result;
  } finally {
    clearTimeout(limit);
    if (result?.status !== "exited" || result.error) {
      await worker.terminate();
      worker = undefined;
    }
  }
  if (result.status !== "exited" || result.error) {
    return { phase: "host", error: result.error ?? result.status };
  }
  return {
    phase: "run",
    status: result.status,
    exit_code: result.exitCode,
    stdout: decode(stdout),
    stderr: decode(stderr),
  };
}

console.log(JSON.stringify({ ready: true }));
for await (const line of createInterface({ input: process.stdin })) {
  try {
    console.log(JSON.stringify(await handle(JSON.parse(line))));
  } catch (error) {
    console.log(JSON.stringify({ phase: "host", error: String(error) }));
  }
}
await worker?.terminate();

function decode(chunks) {
  return new TextDecoder("utf-8", { fatal: true, ignoreBOM: true }).decode(
    Buffer.concat(chunks),
  );
}
