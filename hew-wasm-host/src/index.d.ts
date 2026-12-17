export class Exit extends Error {
  code: number;
}
export class BudgetExceeded extends Error {
  what: "time" | "output";
}
export class RuntimeMismatch extends Error {}

export type ModuleSource = WebAssembly.Module | BufferSource;
export type Files = Record<string, Uint8Array | string>;

export interface WasiOptions {
  /** argv, with the program name first. */
  args?: string[];
  env?: Record<string, string>;
  /** Everything the program can read from stdin; it sees end of input after it. */
  stdin?: Uint8Array | string;
  /** Files preopened as the program's working directory ".". */
  files?: Files;
  /** Seed for the program's random source. */
  seed?: number;
  stdout?: (bytes: Uint8Array) => void;
  stderr?: (bytes: Uint8Array) => void;
  /** Limit on stdout plus stderr. */
  maxOutputBytes?: number;
}

export interface RunOptions extends WasiOptions {
  /** The release's hew_runtime.wasm. */
  runtime: ModuleSource;
  /** A module from `hew build --target wasm32-wasi --link=dynamic`. */
  program: ModuleSource;
  /** Stop the program this long after it starts. */
  timeLimitMs?: number;
}

export interface RunResult {
  status: "exited" | "trapped" | "budget" | "cancelled";
  exitCode: number | null;
  error?: string;
  /** The working directory's files after the run, when files were given. */
  files: Record<string, Uint8Array> | null;
}

/** The runtime identity a module was built against, or null. */
export function identity(module: WebAssembly.Module): string | null;

/** Run on the calling thread; the time budget is checked at each host call. */
export function run(options: RunOptions): Promise<RunResult>;

/** Run on a worker started from `@hew-lang/wasm-host/worker`, which cancel() terminates. */
export function runInWorker(
  worker: Worker | import("node:worker_threads").Worker,
  options: Omit<RunOptions, "stdout" | "stderr">,
  sinks?: {
    stdout?: (bytes: Uint8Array) => void;
    stderr?: (bytes: Uint8Array) => void;
  },
): { result: Promise<RunResult>; cancel: () => void };

export function createWasi(options?: WasiOptions & { deadline?: number }): {
  imports: WebAssembly.ModuleImports;
  bind(memory: WebAssembly.Memory): void;
  files(): Record<string, Uint8Array> | null;
};
