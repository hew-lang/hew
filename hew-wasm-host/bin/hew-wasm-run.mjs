#!/usr/bin/env node
// Runs a side module the way `wasmtime run` runs a static one, for tests and
// for checking a program outside a browser.
//
//   hew-wasm-run --runtime hew_runtime.wasm [--env K=V]... [--dir .]
//                [--stdin FILE|-] [--time-limit-ms N] [--] program.wasm [args...]
//
// The program reads an empty standard input unless --stdin names a file, or
// is `-` for this command's own, read to its end first.
//
// Exit status: the program's own, 2 for a usage error, 134 when it traps, 124
// when it runs out of time or output budget.

import { readdirSync, readFileSync, realpathSync, writeSync } from 'node:fs';
import { basename, join, relative, sep } from 'node:path';
import { fileURLToPath } from 'node:url';
import { Worker } from 'node:worker_threads';
import { runInWorker } from '../src/index.js';

const usage = 'usage: hew-wasm-run --runtime FILE [--env K=V] [--dir .] [--stdin FILE|-] [--time-limit-ms N] [--] program.wasm [args...]';
function refuse(message) {
  writeSync(2, `${message}\n`);
  process.exit(2);
}
function readInput(path) {
  try {
    return readFileSync(path);
  } catch (error) {
    refuse(`cannot read ${path}: ${error.code ?? error.message}`);
  }
}
async function compile(path) {
  const bytes = readInput(path);
  try {
    return await WebAssembly.compile(bytes);
  } catch (error) {
    refuse(`${path} is not a WebAssembly module: ${error.message}`);
  }
}
const isMain = Boolean(
  process.argv[1] &&
  realpathSync(process.argv[1]) === realpathSync(fileURLToPath(import.meta.url)),
);
if (isMain) {
  const argv = process.argv.slice(2);
  const options = { env: {} };
  let runtimePath;
  while (argv.length && argv[0].startsWith('--')) {
    const flag = argv.shift();
    if (flag === '--help') {
      writeSync(1, `${usage}\n`);
      process.exit(0);
    }
    if (flag === '--') break;
    const value = argv.shift();
    if (value === undefined) refuse(usage);
    if (flag === '--runtime') runtimePath = value;
    else if (flag === '--env') {
      const at = value.indexOf('=');
      if (at <= 0) refuse(`invalid --env value (expected K=V): ${value}\n${usage}`);
      options.env[value.slice(0, at)] = value.slice(at + 1);
    } else if (flag === '--dir') {
      if (value !== '.') refuse('only --dir . is supported');
      options.files = readTree(process.cwd());
    } else if (flag === '--stdin') options.stdin = value === '-' ? readFileSync(0) : readInput(value);
    else if (flag === '--time-limit-ms') {
      const limit = Number(value);
      if (!Number.isFinite(limit) || limit < 0) {
        refuse(`invalid --time-limit-ms value: ${value}\n${usage}`);
      }
      options.timeLimitMs = limit;
    } else refuse(`unknown option ${flag}\n${usage}`);
  }
  const programPath = argv.shift();
  if (!runtimePath || !programPath) refuse(usage);

  const [runtime, program] = await Promise.all([
    compile(runtimePath),
    compile(programPath),
  ]);

  // A worker can be given the deep native stack that wasmtime gets from the
  // hew CLI, so deep recursion reaches the runtime's own StackOverflow check
  // (which guards the 1 MiB linear-memory stack) before the engine's limit.
  const worker = new Worker(new URL('../src/worker.js', import.meta.url), { resourceLimits: { stackSizeMb: 256 } });
  let outcome;
  try {
    const { result } = runInWorker(
      worker,
      {
        ...options,
        runtime,
        program,
        args: [basename(programPath), ...argv],
      },
      { stdout: (bytes) => writeSync(1, bytes), stderr: (bytes) => writeSync(2, bytes) },
    );
    outcome = await result;
  } finally {
    await worker.terminate();
  }
  if (outcome.status === 'trapped') {
    writeSync(2, `error: wasm trap: ${outcome.error}\n`);
    process.exitCode = 134;
  } else if (outcome.status === 'budget') {
    writeSync(2, `error: ${outcome.error}\n`);
    process.exitCode = 124;
  } else {
    process.exitCode = outcome.exitCode;
  }
}

export function readTree(root, dir = root, out = Object.create(null)) {
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const path = join(dir, entry.name);
    if (entry.isDirectory()) readTree(root, path, out);
    else if (entry.isFile()) {
      const rel = relative(root, path);
      out[sep === '/' ? rel : rel.split(sep).join('/')] = readFileSync(path);
    }
  }
  return out;
}
