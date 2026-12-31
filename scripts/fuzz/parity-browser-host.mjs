// Use the actual web package and side-module loader. The parity driver kills
// this process if a compile or a guest runs past its per-program deadline.
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { createInterface } from "node:readline";
import { pathToFileURL } from "node:url";
import { Worker } from "node:worker_threads";
import { runInWorker } from "../../hew-wasm-host/src/index.js";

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

async function handle({ source, cap, timeout }) {
  const { bytes, diagnostics } = compiler.compile(source);
  if (!bytes) return { phase: "compile", diagnostics };
  const program = await WebAssembly.compile(bytes);
  const stdout = [],
    stderr = [];
  // Match hew-wasm-run's native stack so recursive guests reach Hew's own
  // stack check before V8's. A fresh worker also isolates timed-out guests.
  const worker = new Worker(
    new URL("../../hew-wasm-host/src/worker.js", import.meta.url),
    { resourceLimits: { stackSizeMb: 256 } },
  );
  let result;
  try {
    result = await runInWorker(
      worker,
      {
        runtime,
        program,
        args: ["main"],
        env: {
          HEW_SEED: process.env.HEW_SEED,
          HEW_DETERMINISTIC: "schedule=fifo",
        },
        maxOutputBytes: cap,
        timeLimitMs: timeout,
      },
      {
        stdout: (chunk) => stdout.push(Buffer.from(chunk)),
        stderr: (chunk) => stderr.push(Buffer.from(chunk)),
      },
    ).result;
  } finally {
    await worker.terminate();
  }
  if (result.status !== "exited") {
    return { phase: "host", error: result.error ?? result.status };
  }
  return {
    phase: "run",
    status: result.status,
    exit_code: result.exitCode,
    stdout: Buffer.concat(stdout).toString(),
    stderr: Buffer.concat(stderr).toString(),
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
