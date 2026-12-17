// Runs a Hew program compiled with `hew build --target wasm32-wasi
// --link=dynamic`: a side module of a few KB, linked at load time against the
// release's shared runtime module (`hew_runtime.wasm`, runtime plus std).

import { BudgetExceeded, createWasi, Exit } from "./wasi.js";

export { BudgetExceeded, createWasi, Exit };

const IDENTITY_SECTION = "hew.runtime";

export class RuntimeMismatch extends Error {}

const compile = (source) =>
  source instanceof WebAssembly.Module ? source : WebAssembly.compile(source);

/** The `hew.runtime` identity a module carries, or null. */
export function identity(module) {
  const [section] = WebAssembly.Module.customSections(module, IDENTITY_SECTION);
  return section ? new TextDecoder().decode(section) : null;
}

/** Memory and table the side module asks for, from its `dylink.0` section. */
function dylinkNeeds(module) {
  const [section] = WebAssembly.Module.customSections(module, "dylink.0");
  const needs = { memSize: 0, memAlign: 0, tableSize: 0 };
  if (!section) return needs;
  const b = new Uint8Array(section);
  let i = 0;
  const leb = () => {
    let result = 0;
    let shift = 0;
    let byte;
    do {
      byte = b[i++];
      result |= (byte & 0x7f) << shift;
      shift += 7;
    } while (byte & 0x80);
    return result >>> 0;
  };
  while (i < b.length) {
    const kind = b[i++];
    const size = leb();
    const end = i + size;
    if (kind === 1) {
      needs.memSize = leb();
      needs.memAlign = leb();
      needs.tableSize = leb();
      break;
    }
    i = end;
  }
  return needs;
}

async function link(runtime, program) {
  const ex = runtime.exports;
  const needs = dylinkNeeds(program);
  const align = 2 ** needs.memAlign;
  const memoryBase = needs.memSize
    ? (ex.malloc(needs.memSize + align) + align - 1) & -align
    : 0;
  const table = ex.__indirect_function_table;
  const tableBase = table.length;
  if (needs.tableSize) table.grow(needs.tableSize);

  const fixed = (value) =>
    new WebAssembly.Global({ value: "i32", mutable: false }, value);
  const env = {
    memory: ex.memory,
    __indirect_function_table: table,
    __memory_base: fixed(memoryBase),
    __table_base: fixed(tableBase),
    __stack_pointer: ex.__stack_pointer,
  };
  const got = { "GOT.mem": {}, "GOT.func": {} };
  for (const { module, name, kind } of WebAssembly.Module.imports(program)) {
    if (module === "env" && !(name in env)) {
      if (typeof ex[name] !== "function")
        throw new RuntimeMismatch(`the runtime does not provide ${name}`);
      env[name] = ex[name];
    } else if (module in got && kind === "global") {
      got[module][name] = new WebAssembly.Global(
        { value: "i32", mutable: true },
        0,
      );
    }
  }

  const instance = await WebAssembly.instantiate(program, { env, ...got });
  const own = instance.exports;
  for (const [name, slot] of Object.entries(got["GOT.mem"])) {
    if (own[name] instanceof WebAssembly.Global)
      slot.value = memoryBase + own[name].value;
    else if (ex[name] instanceof WebAssembly.Global)
      slot.value = ex[name].value;
    else throw new RuntimeMismatch(`no data symbol ${name}`);
  }
  for (const [name, slot] of Object.entries(got["GOT.func"])) {
    const fn = typeof own[name] === "function" ? own[name] : ex[name];
    if (typeof fn !== "function")
      throw new RuntimeMismatch(`no function ${name}`);
    slot.value = table.grow(1, fn);
  }
  own.__wasm_apply_data_relocs?.();
  own.__wasm_call_ctors?.();
  return instance;
}

/**
 * Run one program to completion. The runtime keeps global state, so each run
 * gets a fresh runtime instance; pass compiled modules to pay compilation once.
 *
 * @param {object} options
 * @param {WebAssembly.Module|BufferSource} options.runtime `hew_runtime.wasm`
 * @param {WebAssembly.Module|BufferSource} options.program the side module
 * @param {number} [options.timeLimitMs] stop at the first WASI call after this long
 * @returns {Promise<{status: 'exited'|'trapped'|'budget', exitCode: number|null, error?: string, files: object|null}>}
 *
 * Other options (args, env, stdin, files, seed, stdout, stderr,
 * maxOutputBytes) are passed to createWasi.
 */
export async function run(options) {
  const [runtimeModule, programModule] = await Promise.all([
    compile(options.runtime),
    compile(options.program),
  ]);
  const wanted = identity(programModule);
  const have = identity(runtimeModule);
  if (!wanted || wanted !== have) {
    throw new RuntimeMismatch(
      `program needs ${wanted ?? "an unknown runtime"}, runtime is ${have ?? "unidentified"}`,
    );
  }

  const deadline =
    options.timeLimitMs === undefined
      ? Infinity
      : performance.now() + options.timeLimitMs;
  const wasi = createWasi({ ...options, deadline });
  const files = () => wasi.files();
  try {
    const runtime = await WebAssembly.instantiate(runtimeModule, {
      wasi_snapshot_preview1: wasi.imports,
    });
    wasi.bind(runtime.exports.memory);
    runtime.exports.__wasm_call_ctors?.();
    const program = await link(runtime, programModule);
    program.exports._start();
    return { status: "exited", exitCode: 0, files: files() };
  } catch (error) {
    if (error instanceof Exit)
      return { status: "exited", exitCode: error.code, files: files() };
    if (error instanceof BudgetExceeded)
      return {
        status: "budget",
        exitCode: null,
        error: error.message,
        files: files(),
      };
    if (
      error instanceof WebAssembly.RuntimeError ||
      error instanceof RangeError
    ) {
      return {
        status: "trapped",
        exitCode: null,
        error: error.message,
        files: files(),
      };
    }
    throw error;
  }
}

/**
 * Run a program on a worker started from `worker.js`, so the caller can stop
 * it at any point, including in a loop that never calls into WASI.
 *
 * @param {Worker|import('node:worker_threads').Worker} worker
 * @param {object} options as for run, without stdout and stderr
 * @param {{stdout?: (bytes: Uint8Array) => void, stderr?: (bytes: Uint8Array) => void}} [sinks]
 * @returns {{result: Promise<object>, cancel: () => void}} result settles with
 * status 'cancelled' after cancel(), and 'budget' when timeLimitMs passes
 */
export function runInWorker(worker, options, sinks = {}) {
  const on = worker.on
    ? (type, handler) => worker.on(type, handler)
    : (type, handler) =>
        worker.addEventListener(type, (event) => handler(event.data ?? event));
  let settle;
  let timer;
  const result = new Promise((resolve, reject) => {
    settle = (outcome, failed) => {
      clearTimeout(timer);
      settle = () => {};
      (failed ? reject : resolve)(outcome);
    };
  });
  const stop = (status) => {
    worker.terminate();
    settle({
      status,
      exitCode: null,
      error: status === "budget" ? "time budget exceeded" : "cancelled",
      files: null,
    });
  };
  on("message", (message) => {
    if (message.stdout) sinks.stdout?.(message.stdout);
    else if (message.stderr) sinks.stderr?.(message.stderr);
    else if (message.result) settle(message.result);
    else if (message.failure) settle(new Error(message.failure), true);
  });
  on("error", (error) =>
    settle(
      error instanceof Error
        ? error
        : new Error(String(error.message ?? error)),
      true,
    ),
  );
  // The worker checks the budget itself at each host call; this catches a
  // loop that makes none.
  if (options.timeLimitMs !== undefined)
    timer = setTimeout(() => stop("budget"), options.timeLimitMs + 50);
  worker.postMessage(options);
  return { result, cancel: () => stop("cancelled") };
}
