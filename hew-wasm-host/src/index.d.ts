export class Exit extends Error {
  code: number;
  constructor(code: number);
}
export class BudgetExceeded extends Error {
  what: "time" | "output";
  constructor(what: "time" | "output");
}
export class RuntimeMismatch extends Error {}

export type ModuleSource = WebAssembly.Module | BufferSource;
export type Files = Record<string, Uint8Array | string>;

/** Structural worker interface compatible with DOM Worker and Node worker_threads. */
export interface WorkerLike {
  postMessage(message: unknown, transfer?: readonly any[]): void;
  terminate(): unknown;
  addEventListener?(type: string, listener: (event: any) => void): void;
  removeEventListener?(type: string, listener: (event: any) => void): void;
  on?(event: string, listener: (...args: any[]) => void): unknown;
  off?(event: string, listener: (...args: any[]) => void): unknown;
}

export interface WasiOptions {
  /** argv, with the program name first. */
  args?: string[];
  env?: Record<string, string>;
  /** Everything the program can read from stdin; it sees end of input after it. */
  stdin?: Uint8Array | string;
  /** Files preopened as the program's working directory ".". */
  files?: Files;
  /** Seed for the program's deterministic random source (incompatible with `live: true`). */
  seed?: number;
  /** Read host wall clock and Web Crypto CSPRNG; marks the run non-replayable. */
  live?: boolean;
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
  /** Stop the program this long after it starts, not counting time queued behind other runs. */
  timeLimitMs?: number;
  /**
   * Let the program send HTTP requests to other sites, through `fetch` and
   * under the page's own rules (CORS, content security policy). No cookies
   * are sent. Off by default; `localhost` always means the program itself.
   */
  outside?: boolean;
  /** The program began (`open`) or stopped listening on a port. */
  onListen?: (port: number, open: boolean) => void;
}

/** Whether this engine can run programs that use HTTP. */
export const supportsHttp: boolean;

export interface HttpRequest {
  /** A port the program listens on. */
  port: number;
  method?: string;
  /** Path and query. */
  target?: string;
  headers?: [name: string, value: string][];
  body?: Uint8Array | string;
}

export interface HttpHead {
  status: number;
  headers: [name: string, value: string][];
}

export interface HttpRequestOptions {
  onHead?: (head: HttpHead) => void;
  /** Receives the body as it arrives; the answer's `body` is then empty. */
  onChunk?: (bytes: Uint8Array) => void;
  signal?: AbortSignal;
}

export interface RunResult {
  status: "exited" | "trapped" | "budget" | "cancelled";
  exitCode: number | null;
  /** Includes "StackOverflow (215)" on exit 1 if the engine exhausted its stack. */
  error?: string;
  /** The working directory's files after the run, when files were given. */
  files: Record<string, Uint8Array> | null;
  /** True for deterministic seeded runs; false when `live: true`. */
  replayable: boolean;
}

/** The runtime identity a module was built against, or null. */
export function identity(module: WebAssembly.Module): string | null;

/** Run on the calling thread; the time budget is checked at every WASI host call. */
export function run(options: RunOptions): Promise<RunResult>;

/** Run on a worker started from `@hew-lang/wasm-host/worker`, which cancel() terminates. */
export function runInWorker(
  worker: WorkerLike,
  options: Omit<RunOptions, "stdout" | "stderr" | "onListen">,
  sinks?: {
    stdout?: (bytes: Uint8Array) => void;
    stderr?: (bytes: Uint8Array) => void;
    onListen?: (port: number, open: boolean) => void;
  },
): {
  result: Promise<RunResult>;
  /** Send an HTTP request to the running program. */
  request: (
    request: HttpRequest,
    options?: HttpRequestOptions,
  ) => Promise<HttpHead & { body: Uint8Array }>;
  cancel: () => void;
};

export function createWasi(options?: WasiOptions & { deadline?: number }): {
  imports: WebAssembly.ModuleImports;
  bind(memory: WebAssembly.Memory): void;
  /** Write a host diagnostic against the same output budget as the guest. */
  writeStderr(message: string): void;
  readonly replayable: boolean;
  files(): Record<string, Uint8Array> | null;
};
