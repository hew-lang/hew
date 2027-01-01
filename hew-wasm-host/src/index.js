// Runs a Hew program compiled with `hew build --target wasm32-wasi
// --link=dynamic`: a side module of a few KB, linked at load time against the
// release's shared runtime module (`hew_runtime.wasm`, runtime plus std).

import { createNet, noNet, supportsHttp } from "./net.js";
import { stackCheck } from "./stack.js";
import { BudgetExceeded, createWasi, Exit } from "./wasi.js";

export { BudgetExceeded, createWasi, Exit, supportsHttp };

const IDENTITY_SECTION = "hew.runtime";
const MAX_TIMEOUT_MS = 0x7fffffff;
const utf8Fatal = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });

export class RuntimeMismatch extends Error {}

const compile = (source) =>
  source instanceof WebAssembly.Module ? source : WebAssembly.compile(source);

const validateTimeLimit = (ms) => {
  if (
    ms !== undefined &&
    (typeof ms !== "number" || Number.isNaN(ms) || ms < 0)
  ) {
    throw new RangeError("timeLimitMs must be a non-negative number");
  }
};

/** The unique non-empty `hew.runtime` identity a module carries, or null. */
export function identity(module) {
  const sections = WebAssembly.Module.customSections(module, IDENTITY_SECTION);
  if (sections.length !== 1) return null;
  try {
    const value = utf8Fatal.decode(sections[0]);
    return value.length ? value : null;
  } catch {
    return null;
  }
}

/** Memory and table the side module asks for, from its `dylink.0` section. */
function dylinkNeeds(module) {
  const [section] = WebAssembly.Module.customSections(module, "dylink.0");
  const needs = { memSize: 0, memAlign: 0, tableSize: 0, tableAlign: 0 };
  if (!section) return needs;
  const b = new Uint8Array(section);
  let i = 0;
  const leb = (limit) => {
    let result = 0;
    let shift = 0;
    let byte;
    do {
      if (i >= limit || shift >= 35) {
        throw new RuntimeMismatch("malformed dylink.0 section");
      }
      byte = b[i++];
      if (shift === 28 && byte >= 0x10) {
        throw new RuntimeMismatch("dylink.0 integer overflow");
      }
      result |= (byte & 0x7f) << shift;
      shift += 7;
    } while (byte & 0x80);
    return result >>> 0;
  };
  while (i < b.length) {
    const kind = b[i++];
    const size = leb(b.length);
    const end = i + size;
    if (end > b.length) throw new RuntimeMismatch("truncated dylink.0 section");
    if (kind === 1) {
      needs.memSize = leb(end);
      needs.memAlign = leb(end);
      needs.tableSize = leb(end);
      needs.tableAlign = leb(end);
      break;
    }
    i = end;
  }
  return needs;
}

async function link(runtime, program, runGuest) {
  const ex = runtime.exports;
  const needs = dylinkNeeds(program);
  if (needs.memAlign > 30 || needs.tableAlign > 30) {
    throw new RuntimeMismatch("invalid side-module alignment");
  }
  const align = 2 ** needs.memAlign;
  let memoryBase = 0;
  if (needs.memSize) {
    const allocBytes = needs.memSize + align;
    if (allocBytes > 0x7fffffff) {
      throw new RuntimeMismatch("side-module static memory size overflow");
    }
    const raw = ex.malloc(allocBytes) >>> 0;
    if (raw === 0) throw new Error("side-module memory allocation failed");
    memoryBase = ((raw + align - 1) & ~(align - 1)) >>> 0;
    new Uint8Array(ex.memory.buffer, memoryBase, needs.memSize).fill(0);
  }
  const table = ex.__indirect_function_table;
  const tAlign = 2 ** needs.tableAlign;
  const tPad = (tAlign - (table.length % tAlign)) % tAlign;
  if (tPad) table.grow(tPad);
  const tableBase = table.length;
  if (needs.tableSize) table.grow(needs.tableSize);

  const fixed = (value) =>
    new WebAssembly.Global({ value: "i32", mutable: false }, value);
  const env = Object.assign(Object.create(null), {
    memory: ex.memory,
    __indirect_function_table: table,
    __memory_base: fixed(memoryBase),
    __table_base: fixed(tableBase),
    __stack_pointer: ex.__stack_pointer,
  });
  const got = {
    "GOT.mem": Object.create(null),
    "GOT.func": Object.create(null),
  };
  for (const { module, name, kind } of WebAssembly.Module.imports(program)) {
    if (module === "env" && !Object.hasOwn(env, name)) {
      if (!Object.hasOwn(ex, name) || typeof ex[name] !== "function") {
        throw new RuntimeMismatch(`the runtime does not provide ${name}`);
      }
      env[name] =
        name === "hew_stack_check"
          ? stackCheck(ex, program, isStackOverflow)
          : ex[name];
    } else if (Object.hasOwn(got, module) && kind === "global") {
      got[module][name] = new WebAssembly.Global(
        { value: "i32", mutable: true },
        0,
      );
    }
  }

  const instance = await WebAssembly.instantiate(program, { env, ...got });
  const own = instance.exports;
  for (const [name, slot] of Object.entries(got["GOT.mem"])) {
    if (Object.hasOwn(own, name) && own[name] instanceof WebAssembly.Global) {
      slot.value = (memoryBase + own[name].value) >>> 0;
    } else if (
      Object.hasOwn(ex, name) &&
      ex[name] instanceof WebAssembly.Global
    ) {
      slot.value = ex[name].value;
    } else {
      throw new RuntimeMismatch(`no data symbol ${name}`);
    }
  }
  const funcSlots = new Map();
  for (const [name, slot] of Object.entries(got["GOT.func"])) {
    const fn =
      Object.hasOwn(own, name) && typeof own[name] === "function"
        ? own[name]
        : Object.hasOwn(ex, name)
          ? ex[name]
          : undefined;
    if (typeof fn !== "function") {
      throw new RuntimeMismatch(`no function ${name}`);
    }
    let idx = funcSlots.get(fn);
    if (idx === undefined) {
      idx = table.grow(1, fn);
      funcSlots.set(fn, idx);
    }
    slot.value = idx;
  }
  runGuest(() => {
    own.__wasm_apply_data_relocs?.();
    own.__wasm_call_ctors?.();
  });
  return instance;
}

const isGuestTrap = (error) =>
  error instanceof WebAssembly.RuntimeError ||
  error instanceof RangeError ||
  (Boolean(error) &&
    typeof error === "object" &&
    error.name === "InternalError");

// Only translate engine exhaustion. Output sinks can throw the same error.
const isStackOverflow = (error) =>
  (error instanceof RangeError &&
    /^Maximum call stack size exceeded\.?$/i.test(error.message)) ||
  (error?.name === "InternalError" && error.message === "too much recursion") ||
  (error instanceof WebAssembly.RuntimeError &&
    error.message === "call stack exhausted");

// A guest holds its thread until it returns, so runs sharing a thread take turns:
// a run that overlapped another would spend its time budget waiting for it.
let lastTurn = Promise.resolve();
const takeTurn = (fn) => {
  const turn = lastTurn.then(fn);
  lastTurn = turn.then(
    () => {},
    () => {},
  );
  return turn;
};

/** Runs a program. */
export function run(options) {
  return runWithStart(options);
}

/**
 * `run` for the worker: `onStart` is called when this run's time budget
 * begins. Not part of the public API.
 */
export async function runWithStart(options, onStart) {
  validateTimeLimit(options.timeLimitMs);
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

  if (usesNet(programModule) && !supportsHttp) {
    throw new Error(
      "this browser is too old to run programs that use HTTP; they need Chrome or Edge 137, Firefox 153, or Safari 27",
    );
  }

  return takeTurn(() => {
    onStart?.();
    return execute(options, runtimeModule, programModule);
  });
}

/** Whether a program can wait for the network, which has to pause it. */
const usesNet = (module) =>
  WebAssembly.Module.imports(module).some(
    ({ name }) =>
      name.startsWith("hew_http_server_new") || name === "hew_async_http_send",
  );

async function execute(options, runtimeModule, programModule) {
  let sinkError = null;
  const wrapSink = (sink) =>
    sink
      ? (bytes) => {
          try {
            sink(bytes);
          } catch (error) {
            sinkError = error;
            throw error;
          }
        }
      : undefined;

  const deadline =
    options.timeLimitMs === undefined
      ? Infinity
      : performance.now() + options.timeLimitMs;
  const wasi = createWasi({
    ...options,
    stdout: wrapSink(options.stdout),
    stderr: wrapSink(options.stderr),
    deadline,
  });
  const net = usesNet(programModule)
    ? createNet({
        outside: options.outside === true,
        fetch: globalThis.fetch?.bind(globalThis),
        onListen: options.onListen,
        onWait: options.onWait,
        elapse: wasi.elapse,
      })
    : null;
  if (net) options.onNet?.(net);
  const replayable = wasi.replayable;
  const files = () => wasi.files();
  let inGuest = false;
  let failure;
  const guestFailed = (error) => {
    if (error === sinkError || !isStackOverflow(error)) throw error;
    // The engine already unwound the guest. Never re-enter it.
    failure = "StackOverflow (215)";
    wasi.writeStderr(`hew: failure: ${failure}\n`);
    throw new Exit(1);
  };
  const runGuest = (fn) => {
    inGuest = true;
    try {
      fn();
    } catch (error) {
      guestFailed(error);
    }
    inGuest = false;
  };
  try {
    const runtime = await WebAssembly.instantiate(runtimeModule, {
      wasi_snapshot_preview1: wasi.imports,
      hew_net: net?.imports ?? noNet,
    });
    wasi.bind(runtime.exports.memory);
    net?.bind(runtime.exports.memory);
    runGuest(() => runtime.exports.__wasm_call_ctors?.());
    const program = await link(runtime, programModule, runGuest);
    if (typeof program.exports._start !== "function") {
      throw new RuntimeMismatch("side module has no _start export");
    }
    if (net) {
      inGuest = true;
      await WebAssembly.promising(program.exports._start)().catch(guestFailed);
      inGuest = false;
    } else {
      runGuest(() => program.exports._start());
    }
    return { status: "exited", exitCode: 0, files: files(), replayable };
  } catch (error) {
    if (error === sinkError) throw error;
    if (error instanceof Exit) {
      return {
        status: "exited",
        exitCode: error.code,
        ...(failure && { error: failure }),
        files: files(),
        replayable,
      };
    }
    if (error instanceof BudgetExceeded) {
      return {
        status: "budget",
        exitCode: null,
        error: error.message,
        files: files(),
        replayable,
      };
    }
    if (inGuest && isGuestTrap(error)) {
      return {
        status: "trapped",
        exitCode: null,
        error: error.message,
        files: files(),
        replayable,
      };
    }
    throw error;
  } finally {
    net?.end();
  }
}

let nextRunId = 1;
const terminatedWorkers = new WeakSet();
const pendingRuns = new WeakMap();

export function runInWorker(worker, options, sinks = {}) {
  const replayable = options.live !== true;
  const refuse = (error) => ({
    result: Promise.reject(error),
    request: () => Promise.reject(new Error("the program is not running")),
    cancel: () => {},
  });
  if (terminatedWorkers.has(worker)) {
    return refuse(new Error("worker has been terminated"));
  }
  try {
    validateTimeLimit(options.timeLimitMs);
  } catch (error) {
    return refuse(error);
  }

  const pending = pendingRuns.get(worker) ?? new Set();
  pendingRuns.set(worker, pending);
  const runId = nextRunId++;
  const isNode = typeof worker.on === "function";
  const listeners = [];
  const add = (type, handler) => {
    if (isNode) {
      worker.on(type, handler);
      listeners.push(() => worker.off(type, handler));
    } else {
      const wrapped = (event) => handler(event.data ?? event);
      worker.addEventListener(type, wrapped);
      listeners.push(() => worker.removeEventListener(type, wrapped));
    }
  };
  const cleanup = () => {
    pending.delete(cancelled);
    clearTimeout(timer);
    for (const off of listeners) off();
    listeners.length = 0;
  };

  const asked = new Map();
  let nextAsk = 1;
  let settled = false;
  let settle;
  let timer;
  let timerFrom;
  const result = new Promise((resolve, reject) => {
    settle = (outcome, failed) => {
      if (settled) return;
      settled = true;
      cleanup();
      for (const { reject } of asked.values()) {
        reject(new Error("the program ended before it answered"));
      }
      asked.clear();
      (failed ? reject : resolve)(outcome);
    };
  });
  const kill = () => {
    terminatedWorkers.add(worker);
    // Browser workers have no exit event. Settle even runs that have
    // not received their startup acknowledgement yet.
    for (const cancel of pending) cancel();
    worker.terminate();
  };
  const finish = (status) => {
    settle({
      status,
      exitCode: null,
      error: status === "budget" ? "time budget exceeded" : "cancelled",
      files: null,
      replayable,
    });
  };
  const cancelled = () => finish("cancelled");
  pending.add(cancelled);
  const stop = (status) => {
    if (settled) return;
    finish(status);
    kill();
  };
  const deliver = (sink, bytes) => {
    if (!sink) return;
    try {
      sink(bytes);
    } catch (error) {
      if (settled) return;
      settle(error instanceof Error ? error : new Error(String(error)), true);
      kill();
    }
  };
  // The time budget, which stands still while the program waits for HTTP.
  // The WASI deadline reports first if the guest makes a host call.
  let budgetMs = (options.timeLimitMs ?? Infinity) + 50;
  const resume = () => {
    if (budgetMs > MAX_TIMEOUT_MS) return;
    timerFrom = performance.now();
    timer = setTimeout(() => stop("budget"), budgetMs);
  };
  const pause = () => {
    clearTimeout(timer);
    if (timerFrom !== undefined) budgetMs -= performance.now() - timerFrom;
    timerFrom = undefined;
  };
  add("message", (message) => {
    if (!message || message.runId !== runId) return;
    if (message.listen) return sinks.onListen?.(...message.listen);
    if ("waiting" in message) return message.waiting ? pause() : resume();
    if (message.head) return asked.get(message.ask)?.onHead?.(message.head);
    if (message.chunk) return asked.get(message.ask)?.onChunk?.(message.chunk);
    if (message.answer || message.refused) {
      const ask = asked.get(message.ask);
      asked.delete(message.ask);
      if (message.answer) ask?.resolve(message.answer);
      else ask?.reject(new Error(message.refused));
      return;
    }
    // Worker startup, loading and earlier runs on this worker precede the
    // guest's time budget.
    if (message.started) resume();
    else if (message.stdout) deliver(sinks.stdout, message.stdout);
    else if (message.stderr) deliver(sinks.stderr, message.stderr);
    else if (message.result) settle(message.result);
    else if (message.failure) {
      const err =
        message.errorKind === "RuntimeMismatch"
          ? new RuntimeMismatch(message.failure)
          : new Error(message.failure);
      settle(err, true);
    }
  });
  add("error", (error) => {
    if (error instanceof Error) return settle(error, true);
    // A browser reports a worker script that fails to load with a plain Event,
    // which carries no message.
    const message = isNode
      ? String(error?.message ?? error)
      : error.message || "the Hew worker could not load";
    settle(new Error(message), true);
  });
  if (isNode) {
    add("exit", (code) => {
      terminatedWorkers.add(worker);
      settle(new Error(`worker exited unexpectedly (${code})`), true);
    });
  } else {
    add("messageerror", () =>
      settle(new Error("worker message deserialization failed"), true),
    );
  }
  try {
    worker.postMessage({ runId, options });
  } catch (error) {
    settle(error instanceof Error ? error : new Error(String(error)), true);
  }
  /** Send an HTTP request to a port the program listens on. */
  const request = (message, { onHead, onChunk, signal } = {}) =>
    new Promise((resolve, reject) => {
      if (settled) return reject(new Error("the program is not running"));
      const ask = nextAsk++;
      const leave = () => {
        if (!asked.delete(ask)) return;
        worker.postMessage({ runId, ask, leave: true });
        reject(new Error("the request was cancelled"));
      };
      asked.set(ask, { resolve, reject, onHead, onChunk });
      if (signal?.aborted) return leave();
      signal?.addEventListener("abort", leave, { once: true });
      worker.postMessage({ runId, ask, request: message, stream: !!onChunk });
    });
  return { result, request, cancel: () => stop("cancelled") };
}
