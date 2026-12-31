export type JsonValue =
  | null
  | boolean
  | number
  | string
  | JsonValue[]
  | { [key: string]: JsonValue };

export type SandboxBytecodePackage = import("./v1/package.js").PackageV1;

/// A runtime failure's kind: every trap the package names, plus the VM's own
/// faults that have no package edge.
export type TrapKind =
  | import("./v1/package.js").TrapName
  | "invalid_local"
  | "invalid_block"
  | "invalid_call"
  | "invalid_enum_tag"
  | "invalid_record_field"
  | "string_bounds"
  | "regex_compile"
  | "capability_missing"
  | "budget_exhausted"
  | "panic"
  | "unsupported_instruction"
  | "internal_error";

export type RuntimeStatus =
  | "ok"
  | "compile_error"
  | "sandbox_rejected"
  | "runtime_failure"
  | "budget_exhausted"
  | "panic"
  | "trap";

export interface RuntimeFailure {
  kind:
    | "panic"
    | "trap"
    | "budget_exhausted"
    | "unsupported"
    | "internal_error";
  message: string;
  span: TraceSpan | null;
  trap_kind: TrapKind | null;
  hew_fault?: { code: number; kind: string };
  assertion?: { operator: string; left: string; right: string };
  unsupported?: UnsupportedDiagnostic;
}

/// A load-time admission refusal. `capability` names the runtime family or
/// extern symbol the VM has no shim for.
export interface SandboxRejection {
  category: "native_only" | "not_implemented" | "invalid_package";
  code: string;
  capability: string | null;
  message: string;
  span: TraceSpan | null;
}

export interface UnsupportedDiagnostic {
  kind:
    | "Unsupported::SANDBOX_OUT_OF_SCOPE"
    | "Unsupported::M7_DEFERRED"
    | "Unsupported::NATIVE_ONLY";
  symbol: string;
  status:
    | "unsupported_out_of_scope"
    | "unsupported_m7_deferred_to_post_v05"
    | "unsupported_native_only";
  reason: string;
}

export interface TraceEvent {
  seq: number;
  type:
    | "trace.started"
    | "trace.ended"
    | "compile.diagnostic"
    | "sandbox.rejected"
    | "runtime.failure"
    | "budget.exhausted"
    | "io.stdout"
    | "io.stderr"
    | "replay.input"
    | "clock.virtual_advance"
    | "runtime.id_allocated"
    | "state.snapshot"
    | "step.committed";
  phase: "compile" | "profile" | "run" | "replay";
  span: TraceSpan | null;
  message?: string;
  text?: string;
  failure?: RuntimeFailure;
  rejection?: SandboxRejection;
  replay_input?: { kind: string; data: JsonValue };
  id_kind?: "actor" | "channel" | "task" | "supervisor" | "machine";
  id?: string;
  parent_id?: string | null;
  step_count?: number;
  budget_remaining?: number;
  trap_kind?: TrapKind;
  clock?: VirtualClock;
  amount_ms?: number;
}

export interface ReplayConfig {
  /** Live results cannot be replayed from a scheduler seed. */
  replayable?: false;
  // Decimal strings preserve the full u64 seed used by `hew test`.
  seed: number | string;
  step_budget: number;
  virtual_clock: VirtualClock;
  inputs: Array<{ kind: string; data: JsonValue }>;
}

export interface VirtualClock {
  // Unix coordinate chosen for the start of the run.
  epoch_ms: number;
  tick_ms: number;
  // Current Unix coordinate, already including epoch_ms.
  current_ms: number;
}

export interface SourcePosition {
  line: number;
  column: number;
  byte_offset: number;
}

export interface TraceSpan {
  source_id: string;
  path: string;
  start: SourcePosition;
  end: SourcePosition;
}

export interface SandboxTrace {
  schema_version: "hew.sandbox.trace.v0";
  trace_id: string;
  fixture_id: string;
  profile: string;
  hew_version: string;
  sandbox_version: string;
  result: RuntimeStatus;
  replay: ReplayConfig;
  events: TraceEvent[];
  final_state: {
    coverage?: Record<string, number>;
    status: RuntimeStatus;
    exit_code: number | null;
    step_count: number;
    budget_remaining: number;
    virtual_clock: VirtualClock;
    stdout: string[];
    stderr: string[];
    ids: {
      actors: string[];
      channels: string[];
      tasks: string[];
      supervisors: string[];
      machines: string[];
    };
    diagnostics: unknown[];
    sandbox_rejections: SandboxRejection[];
    runtime_failures: RuntimeFailure[];
    globals: Array<{ name: string; type: string; value: JsonValue }>;
  };
}

export interface CompiledRegex {
  isValid(): boolean;
  cloneHandle(): CompiledRegex;
  isMatch(text: string): boolean;
  find(text: string): string | undefined;
  findAll(text: string): string[];
  capture(text: string, group: bigint): string | undefined;
  captureNamed(text: string, group: string): string | undefined;
  captures(text: string): string[];
  captureWidth(): number;
  replace(text: string, replacement: string): string;
  captureSpans(text: string): BigInt64Array;
  free(): void;
}

export interface UnicodeBridge {
  charProperties(codepoint: number): number;
  charToUpper(codepoint: number): number;
  charToLower(codepoint: number): number;
  charToTitle(codepoint: number): number;
  stringToUpper(value: string): string;
  stringToLower(value: string): string;
  stringTrim(value: string): string;
}

export interface WasmBridgeOptions {
  globBridge?: (pattern: string) => {
    matches(name: string): boolean;
    free(): void;
  };
  codecBridge?: (request: string) => string;
  regexBridge?: (pattern: string, allowInvalid?: boolean) => CompiledRegex;
  calendarBridge?: (request: string) => string;
  unicodeBridge?: UnicodeBridge;
  cryptoBridge?: (request: string) => string;
  urlBridge?: (request: string) => string;
  xmlBridge?: (source: string) => import("./v1/xml.js").XmlNode;
  protobufBridge?: () => import("./v1/wasm-owners.js").ProtoMessage;
}

export interface RunOptions extends WasmBridgeOptions {
  /** Allow host entropy and wall time for result-only execution. */
  live?: boolean;
  /** Explicit browser filesystem authority; absent roots grant no access. */
  directoryRoots?: import("./v1/browser-directory.js").DirectoryRoots;
  signal?: AbortSignal;
  /** Supplied process arguments including argv[0]. Defaults to ["main.hew"]. */
  argv?: readonly string[];
  /** Initial guest variables. Each run starts with its own copy, empty by default. */
  env?: Readonly<Record<string, string>>;
  /** Give the test host the terminal fault location before unwinding. */
  onFaultSite?: (
    site: import("./v1/instructions.generated.js").SourceSite,
  ) => void;
  /** One site per reported failure, including actor and cleanup faults, in stderr order. */
  onReportedFaultSite?: (
    site: import("./v1/instructions.generated.js").SourceSite | undefined,
  ) => void;
  propertyInput?: number[];
  fixtureId?: string;
  traceId?: string;
  replay?: Partial<ReplayConfig>;
  stepBudget?: number;
  /** Bytes the run may allocate for strings, collections and output. */
  allocationBudget?: number;
  sandboxVersion?: string;
  schedulerPolicy?: "round_robin" | "chaos";
}
