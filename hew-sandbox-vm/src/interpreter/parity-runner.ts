import fs from "node:fs";
import process from "node:process";
import { runForResult } from "./interpreter.js";
import { loadNodeWasm } from "./node-wasm.js";
import { processExitCode } from "./trace.js";
import {
  bridgesFromWasmModule,
  packageNeedsWasmBridges,
  type WasmBridgeOptions,
} from "./wasm-bridges.js";

interface CliArgs {
  bytecodePath: string;
  seed: number;
  live: boolean;
  stepBudget: number;
  /// A file whose contents are the program's standard input.
  stdinPath: string | undefined;
  contextPath: string | undefined;
}

const DEFAULT_SEED = 42;
// Start the test clock one second after the Unix epoch. Clock reads must
// be distinguishable from a stub returning zero, including at whole seconds.
const START_MS = 1_000;
// The acceptance corpus includes long-running CPU loops and actor churn.
// This limit is local to the test runner. Published hosts set their own.
const INSTRUCTION_LIMIT = 10_000_000;

function parseArgs(argv: string[]): CliArgs {
  let bytecodePath: string | undefined;
  let seed = DEFAULT_SEED;
  let live = false;
  let stepBudget = INSTRUCTION_LIMIT;
  let stdinPath: string | undefined;
  let contextPath: string | undefined;

  for (let index = 0; index < argv.length; index += 1) {
    const arg = argv[index];
    if (arg === "--live") {
      live = true;
      continue;
    }
    if (arg === "--step-budget") {
      stepBudget = Number(argv[++index]);
      if (!Number.isSafeInteger(stepBudget) || stepBudget <= 0) {
        throw new Error("--step-budget requires a positive integer");
      }
      continue;
    }
    if (arg === "--seed") {
      const value = argv[index + 1];
      if (!value) {
        throw new Error("--seed requires an integer value");
      }
      seed = Number.parseInt(value, 10);
      if (!Number.isSafeInteger(seed)) {
        throw new Error(`invalid --seed value: ${value}`);
      }
      index += 1;
      continue;
    }
    if (arg === "--stdin" || arg === "--context") {
      const path = argv[++index];
      if (!path) throw new Error(`${arg} requires a file path`);
      if (arg === "--stdin") stdinPath = path;
      else contextPath = path;
      continue;
    }
    if (arg.startsWith("-")) {
      throw new Error(`unknown argument: ${arg}`);
    }
    if (bytecodePath) {
      throw new Error(`unexpected extra argument: ${arg}`);
    }
    bytecodePath = arg;
  }

  if (!bytecodePath) {
    throw new Error(
      "usage: parity-runner <bytecode.json> [--live] [--seed <integer>] [--step-budget <integer>] [--stdin <file>] [--context <file>]",
    );
  }

  return { bytecodePath, live, seed, stepBudget, stdinPath, contextPath };
}

try {
  const args = parseArgs(process.argv.slice(2));
  const bytecode = JSON.parse(
    fs.readFileSync(args.bytecodePath, "utf8"),
  ) as unknown;
  let wasmBridges: WasmBridgeOptions = {};
  if (packageNeedsWasmBridges(bytecode)) {
    wasmBridges = bridgesFromWasmModule(await loadNodeWasm());
  }
  // Only the fixture's declared inputs cross into the guest. Never forward
  // the test runner's environment or treat the fixture as VM host options.
  const context = args.contextPath
    ? JSON.parse(fs.readFileSync(args.contextPath, "utf8"))
    : {};
  // The driver counts scheduler picks separately from the instruction
  // limit that stops a single frame from monopolizing the host.
  const driver: string[] = context.env?.HEW_DETERMINISTIC?.split(",") ?? [];
  const random = driver.includes("schedule=random");
  const seed = driver.find((option) => option.startsWith("seed="));
  const budget = driver.find((option) => option.startsWith("budget="));
  const picks = budget === undefined ? undefined : Number(budget.slice(7));
  if (picks !== undefined && (!Number.isSafeInteger(picks) || picks < 0)) {
    throw new Error("invalid scheduler budget");
  }
  if (args.live && args.stdinPath && fs.statSync(args.stdinPath).size)
    throw new Error("Live parity cases cannot supply replay input");
  const trace = await runForResult(
    bytecode,
    {
      ...wasmBridges,
      argv: context.argv,
      env: context.env,
      schedulerPolicy: random ? "chaos" : "round_robin",
      live: args.live,
      stepBudget: args.stepBudget,
      replay: args.live
        ? undefined
        : {
            seed: driver.length
              ? BigInt(seed?.slice(5) ?? "0").toString()
              : args.seed,

            virtual_clock: {
              epoch_ms: START_MS,
              tick_ms: 1,
              current_ms: START_MS,
            },
            inputs:
              args.stdinPath === undefined
                ? []
                : [
                    {
                      kind: "stdin",
                      data: fs.readFileSync(args.stdinPath, "utf8"),
                    },
                  ],
          },
    },
    picks,
  );

  process.stdout.write(trace.final_state.stdout.join(""));
  process.stderr.write(trace.final_state.stderr.join(""));
  if (
    trace.final_state.exit_code === null &&
    trace.final_state.stderr.length === 0
  ) {
    process.stderr.write(
      `parity-runner: ${JSON.stringify({
        status: trace.result,
        diagnostics: trace.final_state.diagnostics,
        rejections: trace.final_state.sandbox_rejections,
        failures: trace.final_state.runtime_failures,
      })}\n`,
    );
  }
  process.exitCode = processExitCode(trace);
} catch (error) {
  const message = error instanceof Error ? error.message : String(error);
  process.stderr.write(`parity-runner: ${message}\n`);
  process.exitCode = 1;
}
