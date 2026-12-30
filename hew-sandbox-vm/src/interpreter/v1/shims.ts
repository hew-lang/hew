import { chargeAllocation, SLOT_BYTES } from "../allocation.js";
import {
  DIRECTORY_OPERATIONS,
  requiresRoot,
  type DirectoryOperation,
} from "./browser-directory.js";
import { executeCalendar } from "./calendar.js";
import {
  authenticate,
  entropy,
  uuid,
  wallTimeMillis,
  executeConstantTimeEq,
  executeHmacSha256,
  executeShaDigest,
} from "./crypto.js";
import { executeEncoding, type EncodingFormat } from "./encoding-values.js";
import { HeapExceeded, type ManagedBudget } from "./managed-budget.js";
import { releaseForeign, resizeForeign } from "./foreign-charge.js";
import { UrlHandleTable } from "./url.js";
import {
  charProperty,
  charCase,
  stringToUpper,
  stringToLower,
  stringTrim,
} from "../unicode.js";
import type { Pipes } from "./pipes.js";
import type { IndexedString } from "../strings.js";
import type { ProtoMessage, WasmOwners } from "./wasm-owners.js";
import type { CompiledRegex, WasmBridgeOptions } from "../types.js";
/// Runtime implementations and their host execution registration. Admission and
/// execution consume the same ordinary, resumable or refused disposition.

import {
  charValue,
  UNIT,
  byteVectorValue,
  bytesValue,
  clearByteVector,
  mutableVector,
  writableVectorSlots,
  vectorStorage,
  vectorItems,
  vectorLength,
  vectorElement,
  takeVectorEnd,
  sliceByteVector,
  cloneValue,
  cloneIntoBacking,
  cloneItems,
  compareUtf8,
  boolStringValue,
  stringValue,
  renderStdout,
  type VmValue,
} from "../values.js";
import { Mt19937, seededMt } from "./mt19937.js";
import type {
  ActorShape,
  AggregateShape,
  RuntimeFamilyEntry,
  RuntimeVariantRole,
  TrapName,
  VariantShape,
} from "./package.js";

/// A language-visible fault raised inside a shim. The executor routes it to the
/// call's `unwind` edge, or ends the program when the call names none.
export class ShimFault extends Error {
  constructor(
    readonly trap: TrapName,
    message: string,
  ) {
    super(message);
    this.name = "ShimFault";
  }
}

/** The longest string a JavaScript engine is required to hold (V8's limit). */
const MAX_STRING_LENGTH = 2 ** 29 - 24;

/** The longest text native can describe: `isize::MAX` bytes. */
const NATIVE_MAX_BYTES = (1n << 63n) - 1n;

/**
 * Fault an actor whose budget cannot take `bytes` of new text. Text of one
 * byte is one ASCII character, which is shared and free.
 */
function requireRoom(host: ShimHost, bytes: bigint): void {
  const room = host.actorHeadroom?.();
  if (room !== undefined && bytes > 1n && bytes > room)
    throw new HeapExceeded();
}

/**
 * Repeat text. A length native always refuses faults the actor with
 * `HeapExceeded`, as does one a `#[max_heap]` actor cannot hold when its
 * budget is the smaller limit. The run's allocation budget is a browser
 * limit, not the program's heap: going past it, or past the longest string
 * the engine holds, stops the run as `budget_exhausted`.
 */
function repeated(
  host: ShimHost,
  source: Extract<VmValue, { kind: "string" }>,
  count: bigint,
): string {
  if (count <= 0n) return "";
  const bytes = BigInt(source.byteLength) * count;
  if (bytes > NATIVE_MAX_BYTES) throw new HeapExceeded();
  // An actor that cannot hold the result faults alone, as natively; only a
  // result it can hold is charged against the run's budget.
  requireRoom(host, bytes);
  const length = source.value.length * Number(count);
  chargeAllocation(length);
  if (length > MAX_STRING_LENGTH) chargeAllocation(Number.POSITIVE_INFINITY);
  return source.value.repeat(Number(count));
}

/**
 * Pad text to a width in scalars with one write, as native does: a bounded
 * actor needs room only for the result, and text already that wide is shared.
 */
function padded(host: ShimHost, args: VmValue[], left: boolean): VmValue {
  const source = indexed(args, 0);
  const width = integer(args, 1);
  const missing = width - BigInt(source.scalarLength);
  if (missing <= 0n) return arg(args, 0);
  const unit = indexed(args, 2);
  const bytes = BigInt(unit.byteLength) * missing + BigInt(source.byteLength);
  if (bytes > NATIVE_MAX_BYTES) throw new HeapExceeded();
  requireRoom(host, bytes);
  const length = unit.value.length * Number(missing) + source.value.length;
  chargeAllocation(length);
  if (length > MAX_STRING_LENGTH) chargeAllocation(Number.POSITIVE_INFINITY);
  const fill = unit.value.repeat(Number(missing));
  return str(left ? fill + source.value : source.value + fill);
}

/** Split text, charging the array of parts before building it. */
function split(value: string, separator: string): string[] {
  let parts = separator === "" ? value.length : 1;
  if (separator !== "")
    for (
      let at = value.indexOf(separator);
      at >= 0;
      at = value.indexOf(separator, at + separator.length)
    )
      parts++;
  chargeAllocation(parts * SLOT_BYTES);
  return separator === "" ? Array.from(value) : value.split(separator);
}

/** Join parts, charging the text before building it. */
function joined(parts: string[], separator: string): string {
  let length = separator.length * Math.max(0, parts.length - 1);
  for (const part of parts) length += part.length;
  chargeAllocation(length);
  return parts.join(separator);
}

function checkedWrite(host: ShimHost, value: string, stderr: boolean): VmValue {
  try {
    if (value.length !== 0) {
      if (stderr) host.writeStderr(value);
      else host.writeStdout(value);
    }
    host.setFileError(null);
    return int(0n);
  } catch (error) {
    host.setFileError(error instanceof Error ? error.message : String(error));
    return int(-1n);
  }
}

/// What a shim may reach for. The executor owns faults and traces; a shim
/// never touches the frame stack or the value environment.
export interface ShimHost extends WasmBridgeOptions {
  /// A snapshot of the supplied process arguments, including argv[0].
  readonly argv: readonly string[];
  readonly env: Map<string, string>;
  readonly driverSeed: bigint;
  readonly observe: import("./observe.js").RuntimeObservation;
  inActorTurn(): boolean;
  /// The bytes the running `#[max_heap]` actor may still take, if bounded.
  actorHeadroom?(): bigint | undefined;
  /** The running actor's heap budget, when it is bounded. */
  actorBudget?(): ManagedBudget | undefined;
  unixTimeMillis(): number;
  errors(): {
    jwtError?: number;
    jwtErrorDetail?: string;
    passwordErrorKind?: number;
    passwordErrorDetail?: string;
    randomError?: number;
  };
  monotonicTimeNanos(): bigint;
  deadlineRemaining(): bigint;
  enterIoDeadline(duration: bigint): bigint;
  leaveIoDeadline(previous: bigint): void;
  fileError(
    operation: "HasError" | "LastErrorKind" | "LastErrno" | "LastError",
  ): VmValue;
  setFileError(message: string | null): void;
  urls?: UrlHandleTable;
  messages: WasmOwners<ProtoMessage>;
  xml: import("./xml.js").XmlHandles;
  encodingError?(format: EncodingFormat, message?: string): string;
  pipes?: Pipes;
  semaphores?: import("./semaphores.js").Semaphores;
  demonitor?(refId: bigint): void;
  newPipe?(capacity: number): VmValue;
  generatorStream?(generator: VmValue): VmValue;
  encoderSink?(sink: VmValue, encoder: VmValue): VmValue;
  cloneSink?(sink: VmValue): VmValue;
  /// Return bytes to the front of standard input, ahead of unread input.
  unreadStdin(bytes: Uint8Array): void;
  /// Write to the program's standard output.
  writeStdout(text: string): void;
  /// Write to the program's standard error.
  writeStderr(text: string): void;
  /// The program's own generator. `hew_random_seed` replaces it, and it is
  /// separate from the scheduler's chaos stream.
  prng: Mt19937;
  arenaInstanceId(): bigint;
  /// The package's regex literal pool.
  regexPatterns: readonly string[];
  regexLiteral?: (index: number) => CompiledRegex;
  ownRegex(source: string, handle: CompiledRegex): VmValue;
  freeRegex(handle: CompiledRegex): void;
  /// Build a value of the enum descriptor the call demands. The tag comes from
  /// that descriptor's declaration order, never from a guess.
  enumValue(
    shape: VariantShape,
    role: RuntimeVariantRole,
    payload: VmValue[],
  ): VmValue;
}

/// `shape` is the `result_shape` the call names: the variant descriptor its
/// result is built against, or `null` when the result is not an enum.
/// `aggregate` is the checked record descriptor for an aggregate result.
export type RuntimeShim = (
  host: ShimHost,
  args: VmValue[],
  shape: VariantShape | null,
  aggregate: AggregateShape | null,
) => VmValue;

type BridgeRequirement = keyof WasmBridgeOptions;
export type HostBridges = Pick<
  import("../types.js").RunOptions,
  BridgeRequirement | "directoryRoots" | "live"
>;
type OpaqueConstructor = {
  kind: "opaque";
  create: (resource: number | null) => VmValue;
};
export type DirectoryRegistration = {
  kind: "directory";
  operation: DirectoryOperation;
  bridge?: BridgeRequirement;
};
export type Refused = {
  kind: "refused";
  category: "native_only" | "not_implemented";
  capability: string;
  description?: string;
  message?: string;
};
type Ordinary = {
  kind: "ordinary";
  shim: RuntimeShim;
  live?: "entropy" | "clock" | "both";
  bridge?: BridgeRequirement;
};
type EnvelopeRelease = { handler: "envelope_release" };

export type RuntimeContinuation =
  | EnvelopeRelease
  | {
      handler:
        | "children_len"
        | "actor_trace"
        | "actor_caller"
        | "context_actor_id"
        | "context_supervisor"
        | "context_trace_span"
        | "process_exit"
        | "actor_refusal_log"
        | "actor_set_stage"
        | "structural_format"
        | "utf8_decode"
        | "close";
    }
  | {
      handler: "process_shutdown";
      operation: Extract<
        RuntimeFamilyEntry,
        { family: "ProcessShutdown" }
      >["detail"];
    }
  | ({ handler: "collection" } & (
      | {
          family: "Vector";
          operation: "Contains" | "Set" | "Clear" | "OpenSlot" | "RefillSlot";
        }
      | {
          family: "Map";
          operation: Extract<RuntimeFamilyEntry, { family: "Map" }>["detail"];
        }
      | {
          family: "Set";
          operation: Extract<RuntimeFamilyEntry, { family: "Set" }>["detail"];
        }
    ))
  | {
      handler: "shared";
      operation: Extract<
        RuntimeFamilyEntry["family"],
        | "RcNew"
        | "RcClone"
        | "RcDowngrade"
        | "WeakCloneRc"
        | "WeakUpgradeRc"
        | "RcGet"
        | "RcIsUnique"
        | "RcSet"
        | "RcStrongCount"
        | "RcWeakCount"
      >;
    };
export type RuntimeRegistration =
  | Ordinary
  | Refused
  | ({ kind: "resumable" } & RuntimeContinuation);

type ExternRegistration =
  | Ordinary
  | Refused
  | DirectoryRegistration
  | OpaqueConstructor
  | { kind: "envelope_release" }
  | { kind: "driver_settle" };

function ordinary(shim: RuntimeShim): Ordinary {
  return { kind: "ordinary", shim };
}
function markdownRenderer(safe: boolean): Ordinary {
  return bridged("codecBridge", (host, args) => {
    if (!host.codecBridge)
      throw new Error("Markdown requires the hew-wasm executeCodec bridge");
    const result: unknown = JSON.parse(
      host.codecBridge(
        JSON.stringify({ markdown: { source: text(args, 0), safe } }),
      ),
    );
    if (typeof result !== "string") {
      throw new Error("expected rendered Markdown from the codec bridge");
    }
    return str(result);
  });
}

function auth(operation: string, live?: Ordinary["live"]): Ordinary {
  return {
    kind: "ordinary",
    bridge: "cryptoBridge",
    live,
    shim: (host, args) =>
      authenticate(host.cryptoBridge, operation, args, host.errors()),
  };
}

function bridged(bridge: BridgeRequirement, shim: RuntimeShim): Ordinary {
  return { kind: "ordinary", bridge, shim };
}
function hasUnicodeBridge(
  bridge: import("../types.js").UnicodeBridge | undefined,
): bridge is import("../types.js").UnicodeBridge {
  return (
    typeof bridge?.charProperties === "function" &&
    typeof bridge?.charToUpper === "function" &&
    typeof bridge?.charToLower === "function" &&
    typeof bridge?.charToTitle === "function" &&
    typeof bridge?.stringToUpper === "function" &&
    typeof bridge?.stringToLower === "function" &&
    typeof bridge?.stringTrim === "function"
  );
}

// VM programs always run on the deterministic scheduler. Its replay
// seed is independent of the guest's mutable random generator.
// Attribution is synchronous on the single driver. A turn still
// cannot wait for its own completion.
const observeReadU64: RuntimeShim = (host, args) =>
  int(host.observe.read(text(args, 0)));
const observeScrape: RuntimeShim = (host) => str(host.observe.scrape());
const observeSeries: RuntimeShim = (host) => str(host.observe.series());
const observeBarrier: RuntimeShim = (host) =>
  int(host.inActorTurn() ? -1n : 0n);
function refused(capability: string, native = false): Refused {
  return {
    kind: "refused",
    category: native ? "native_only" : "not_implemented",
    capability,
  };
}
function resumable(continuation: RuntimeContinuation): RuntimeRegistration {
  return { kind: "resumable", ...continuation };
}

/// A registered algorithm may still require a host-supplied Wasm bridge.
export function registrationRefusal(
  registration:
    | RuntimeRegistration
    | ExternRegistration
    | { kind: "resumable"; bridge: BridgeRequirement },
  bridges: HostBridges,
  capability = "live",
): Refused | null {
  if (registration.kind === "refused") return registration;
  if (
    registration.kind === "directory" &&
    requiresRoot(registration.operation) &&
    !bridges.directoryRoots?.[registration.operation.access]
  )
    return {
      ...refused(`directoryRoots.${registration.operation.access}`),
      message: `This operation requires a host-supplied OPFS ${registration.operation.access} directory handle.`,
    };
  if (registration.kind === "ordinary" && registration.live) {
    const need = registration.live;
    try {
      if (bridges.live !== true) throw new Error();
      if (need !== "entropy") wallTimeMillis();
      if (
        need !== "clock" &&
        typeof globalThis.crypto?.getRandomValues !== "function"
      )
        throw new Error();
    } catch {
      return {
        ...refused(capability),
        message:
          "This operation requires live execution with a host clock or entropy source.",
      };
    }
  }
  if (!("bridge" in registration) || !registration.bridge) return null;
  const bridge = registration.bridge;
  const available =
    bridge === "unicodeBridge"
      ? hasUnicodeBridge(bridges.unicodeBridge)
      : typeof bridges[bridge] === "function";
  if (available) return null;
  return {
    ...refused(bridge),
    message: `This operation requires the ${bridge.replace(/Bridge$/, "")} Wasm bridge.`,
  };
}

export const CODEC_REGISTRATION = {
  kind: "resumable",
  bridge: "codecBridge",
} as const;

/// Each typed runtime identity has exactly one host disposition. An added Rust
/// family or nested operation must acquire a disposition before TypeScript builds.
export function resolveRuntime(
  entry: RuntimeFamilyEntry,
  actors: readonly ActorShape[] | undefined,
): RuntimeRegistration {
  switch (entry.family) {
    case "ProcessShutdown":
      return resumable({
        handler: "process_shutdown",
        operation: entry.detail,
      });
    case "Print":
      return ordinary(printShim(entry.detail));
    case "FileRead":
      switch (entry.detail) {
        case "HasError":
        case "LastErrorKind":
        case "LastErrno":
        case "LastError": {
          const operation = entry.detail;
          return ordinary((host) => host.fileError(operation));
        }
        case "StreamIsValid":
          return ordinary((host, args) =>
            bool(!host.pipes!.isClosed(arg(args, 0))),
          );
        case "ErrnoKind":
          return ordinary((_host, args) => errnoKindShim(integer(args, 0)));
        default:
          return refused(`FileRead::${entry.detail}`, true);
      }
    case "AsyncIo":
    case "Tcp":
      return refused(`${entry.family}::${entry.detail}`, true);
    case "Semaphore":
    case "Service":
      return refused(`${entry.family}::${entry.detail}`);
    case "Encoding": {
      const { format, op } = entry.detail;
      if (
        op === "GetDatetime"
          ? format !== "Toml"
          : format === "Toml" &&
            ["GetU64", "IntStatus", "FromU64", "FromNull"].includes(op)
      )
        return refused(`Encoding::${format}`);
      const shim: RuntimeShim = (host, args) =>
        executeEncoding(host, format, op, args);
      // Actor heap accounting uses the native codec to measure retained trees.
      return op === "Parse" ||
        op === "Stringify" ||
        actors?.some((actor) => actor.max_heap_bytes != null)
        ? bridged("codecBridge", shim)
        : ordinary(shim);
    }
    case "Vector":
      switch (entry.detail) {
        case "OpenSlot":
        case "RefillSlot":
        case "Contains":
        case "Set":
        case "Clear":
          return resumable({
            handler: "collection",
            family: "Vector",
            operation: entry.detail,
          });
        case "TakeFirst":
          return refused(`Vector::${entry.detail}`);
        default:
          return ordinary(VECTOR_SHIMS[entry.detail]);
      }
    case "Array":
      switch (entry.detail) {
        case "OpenSlot":
        case "RefillSlot":
        case "Set":
          return resumable({
            handler: "collection",
            family: "Vector",
            operation: entry.detail,
          });
        case "Len":
        case "Index":
        case "IndexBorrow":
          return ordinary(VECTOR_SHIMS[entry.detail]);
        default: {
          const exhaustive: never = entry;
          throw new Error(`unknown array operation ${String(exhaustive)}`);
        }
      }
    case "Map":
      return resumable({
        handler: "collection",
        family: "Map",
        operation: entry.detail,
      });
    case "Set":
      return resumable({
        handler: "collection",
        family: "Set",
        operation: entry.detail,
      });
    case "MathIntrinsic":
      return ordinary(MATH_SHIMS[entry.detail]);
    case "FloatMethod":
      return ordinary(FLOAT_METHOD_SHIMS[entry.detail]);
    case "IntMethod":
      return ordinary(intMethodShim(entry.detail));
    case "IntArith":
      return ordinary(intArithShim(entry.detail));
    default: {
      const registration = UNIT_FAMILIES[entry.family];
      return typeof registration === "function"
        ? ordinary(registration)
        : registration;
    }
  }
}

export function resolveExtern(entry: {
  symbol: string;
  native_capability?: string | null;
}): ExternRegistration {
  if (entry.symbol === "hew_test_settle") return { kind: "driver_settle" };
  if (entry.symbol === "hew_deque_new")
    return {
      kind: "opaque",
      create: (resource) => ({
        kind: "deque",
        resource,
        items: new Map(),
        front: 0,
        capacity: 0,
        closed: false,
      }),
    };
  if (entry.symbol === "hew_msg_envelope_release")
    return { kind: "envelope_release" };
  if (Object.hasOwn(DIRECTORY_OPERATIONS, entry.symbol)) {
    const operation =
      DIRECTORY_OPERATIONS[entry.symbol as keyof typeof DIRECTORY_OPERATIONS];
    return {
      kind: "directory",
      operation,
      bridge: "bridge" in operation ? operation.bridge : undefined,
    };
  }
  const registration = Object.hasOwn(EXTERN_SHIMS, entry.symbol)
    ? EXTERN_SHIMS[entry.symbol]
    : undefined;
  if (typeof registration === "function") return ordinary(registration);
  return (
    registration ?? {
      ...refused(entry.symbol, entry.native_capability != null),
      description: entry.native_capability ?? undefined,
    }
  );
}

/** A synchronous shim returns the exclusive loan before any other task
 * can run. Only copied arguments may enter an abandonable host operation. */
export function resolveOffload(
  entry: { symbol: string; native_capability?: string | null },
  term: Extract<SuspendTerm, { kind: "Offload" }>,
) {
  const endpoint = resolveExtern(entry);
  if (term.inputs.some((input) => input.decision === "borrow_mut")) {
    if (endpoint.kind === "ordinary") return endpoint;
    return {
      ...refused("blocking-on", true),
      description:
        "Blocking calls without a synchronous sandbox implementation",
    };
  }
  if (endpoint.kind === "ordinary" || endpoint.kind === "refused")
    return endpoint;
  if (endpoint.kind === "directory") {
    switch (endpoint.operation.action) {
      case "wholeFile":
      case "exists":
      case "isDirectory":
      case "isFile":
      case "mkdirAll":
      case "delete":
        return endpoint;
    }
  }
  return refused(entry.symbol);
}

type SuspendTerm = Extract<import("./package.js").TermV1, { op: "suspend" }>;
const SUSPENSION_ROUTES = {
  GeneratorNext: "GeneratorNext",
  Yield: "Yield",
  Sleep: "Sleep",
  SleepUntil: "SleepUntil",
  Safepoint: "Safepoint",
  Ask: "Ask",
  Await: "Await",
  Join: "Join",
  Select: "Select",
  StreamSend: "StreamSend",
  StreamNext: "StreamNext",
  NativeIo: "NativeIo",
  Read: refused("Read", true),
  Accept: refused("Accept", true),
  ServiceAcquire: refused("ServiceAcquire"),
  SemaphoreAcquire: "SemaphoreAcquire",
  ActorSend: refused("ActorSend"),
  RestartWait: refused("RestartWait"),
  CallClosure: refused("CallClosure"),
  Timeout: refused("Timeout"),
  ScopeDeadline: refused("ScopeDeadline"),
  Offload: "Offload",
} as const satisfies { [K in SuspendTerm["kind"]]: K | Refused };

type ExecutableSuspension = Extract<
  SuspendTerm,
  {
    kind: Extract<
      (typeof SUSPENSION_ROUTES)[keyof typeof SUSPENSION_ROUTES],
      string
    >;
  }
>;

export function suspensionRefusal(kind: SuspendTerm["kind"]): Refused | null {
  const route = SUSPENSION_ROUTES[kind];
  return typeof route === "string" ? null : route;
}

function executableSuspension(term: SuspendTerm): term is ExecutableSuspension {
  return suspensionRefusal(term.kind) === null;
}

type NativeIoTerm = Extract<SuspendTerm, { kind: "NativeIo" }>;
const NATIVE_IO_ROUTES = {
  StdinReadLine: "StdinReadLine",
  WaitForShutdown: "WaitForShutdown",
  SinkFinish: "SinkFinish",
  TcpRead: refused("NativeIo::TcpRead", true),
  TcpWrite: refused("NativeIo::TcpWrite", true),
  TcpAccept: refused("NativeIo::TcpAccept", true),
  TcpConnect: refused("NativeIo::TcpConnect", true),
  TcpConnectTimeout: refused("NativeIo::TcpConnectTimeout", true),
  TlsConnect: refused("NativeIo::TlsConnect", true),
  TlsRead: refused("NativeIo::TlsRead", true),
  TlsWrite: refused("NativeIo::TlsWrite", true),
  WebSocketAccept: refused("NativeIo::WebSocketAccept", true),
  WebSocketSendText: refused("NativeIo::WebSocketSendText", true),
  WebSocketSendBinary: refused("NativeIo::WebSocketSendBinary", true),
  WebSocketConnect: refused("NativeIo::WebSocketConnect", true),
  WebSocketRecv: refused("NativeIo::WebSocketRecv", true),
  HttpAccept: refused("NativeIo::HttpAccept", true),
  HttpRequestBody: refused("NativeIo::HttpRequestBody", true),
  HttpRespond: refused("NativeIo::HttpRespond", true),
  HttpSend: refused("NativeIo::HttpSend", true),
  QuicConnect: refused("NativeIo::QuicConnect", true),
  QuicAccept: refused("NativeIo::QuicAccept", true),
  QuicEndpointEvent: refused("NativeIo::QuicEndpointEvent", true),
  QuicOpenStream: refused("NativeIo::QuicOpenStream", true),
  QuicAcceptStream: refused("NativeIo::QuicAcceptStream", true),
  QuicConnectionEvent: refused("NativeIo::QuicConnectionEvent", true),
  QuicSend: refused("NativeIo::QuicSend", true),
  QuicRecv: refused("NativeIo::QuicRecv", true),
  SmtpConnect: refused("NativeIo::SmtpConnect", true),
  SmtpConnectTls: refused("NativeIo::SmtpConnectTls", true),
  SmtpSend: refused("NativeIo::SmtpSend", true),
  SmtpSendHtml: refused("NativeIo::SmtpSendHtml", true),
  SmtpSendOnce: refused("NativeIo::SmtpSendOnce", true),
  SmtpSendHtmlOnce: refused("NativeIo::SmtpSendHtmlOnce", true),
  DirectoryOpenReadFile: "DirectoryOpenReadFile",
  DirectoryOpenWriteFile: "DirectoryOpenWriteFile",
  FileOpenRead: "FileOpenRead",
  FileOpenWrite: "FileOpenWrite",
  StreamOpenFile: "StreamOpenFile",
  FileRead: "FileRead",
  FileWrite: "FileWrite",
} as const satisfies {
  [K in NativeIoTerm["detail"]["operation"]]: K | Refused;
};

type ExecutableNativeIo = NativeIoTerm & {
  detail: {
    operation: Extract<
      (typeof NATIVE_IO_ROUTES)[keyof typeof NATIVE_IO_ROUTES],
      string
    >;
  };
};
function nativeIoRefusal(
  operation: NativeIoTerm["detail"]["operation"],
): Refused | null {
  const route = NATIVE_IO_ROUTES[operation];
  return typeof route === "string" ? null : route;
}
function executableNativeIo(term: NativeIoTerm): term is ExecutableNativeIo {
  return nativeIoRefusal(term.detail.operation) === null;
}

/// The executor handles exactly the resumable identities registered above.
export function resolveSuspension(term: SuspendTerm) {
  if (!executableSuspension(term)) return suspensionRefusal(term.kind)!;
  if (term.kind === "NativeIo") {
    if (!executableNativeIo(term))
      return nativeIoRefusal(term.detail.operation)!;
    return { kind: "resumable" as const, term };
  }
  return { kind: "resumable" as const, term };
}

// ── families ────────────────────────────────────────────────────────────────

/// `Print { kind, newline }`. The rendering follows the value's own
/// representation: casts normalize an integer into its target range, so the
/// declared `kind` never changes how a value prints.
function printShim(
  detail: Extract<RuntimeFamilyEntry, { family: "Print" }>["detail"],
): RuntimeShim {
  const newline = detail.newline;
  return (host, args) => {
    host.writeStdout(
      newline ? `${renderStdout(arg(args, 0))}\n` : renderStdout(arg(args, 0)),
    );
    return UNIT;
  };
}

const UNIT_FAMILIES = {
  TimestampNow: (host, _args, _variant, aggregate) => {
    const millis = host.unixTimeMillis();
    if (!Number.isFinite(millis))
      throw new ShimFault("integer_overflow", "host wall clock is not finite");
    const seconds = Math.floor(millis / 1000);
    let nanos = Math.round((millis - seconds * 1000) * 1_000_000);
    let whole = BigInt(seconds);
    if (nanos === 1_000_000_000) {
      whole += 1n;
      nanos = 0;
    }
    if (
      whole < -(1n << 63n) ||
      whole >= 1n << 63n ||
      nanos < 0 ||
      nanos >= 1_000_000_000
    )
      throw new ShimFault(
        "integer_overflow",
        "host wall clock exceeds timestamp range",
      );
    if (!aggregate || aggregate.builtin !== "Timestamp")
      throw new TypeError("timestamp clock lacks its aggregate descriptor");
    return {
      kind: "record",
      typeId: aggregate.name,
      shape: aggregate.id,
      fields: [int(whole), int(BigInt(nanos))],
    };
  },
  StderrWrite: (host, args) => {
    host.writeStderr(text(args, 0));
    return UNIT;
  },
  StringToBytes: (_host, args) => bytesValue(indexed(args, 0).encoded()),
  StringToUppercase: bridged("unicodeBridge", (host, args) =>
    str(stringToUpper(host.unicodeBridge, text(args, 0))),
  ),
  StringToLowercase: bridged("unicodeBridge", (host, args) =>
    str(stringToLower(host.unicodeBridge, text(args, 0))),
  ),
  StreamPipe: (host, args) => {
    const pair = host.newPipe!(Number(integer(args, 0)));
    const fields = [
      host.pipes!.extract(pair, "sink"),
      host.pipes!.extract(pair, "stream"),
      bool(true),
    ];
    host.pipes!.freePair(pair);
    return { kind: "record", typeId: "", fields };
  },
  StreamPairSink: (host, args) => host.pipes!.extract(arg(args, 0), "sink"),
  WatchStateReader: (host, args) => host.pipes!.watchStateReader(arg(args, 0)),
  StreamPairStream: (host, args) => host.pipes!.extract(arg(args, 0), "stream"),
  StreamFromGenerator: (host, args) => host.generatorStream!(arg(args, 0)),
  SinkFromEncoder: (host, args) =>
    host.encoderSink!(arg(args, 0), arg(args, 1)),
  SinkClone: (host, args) => host.cloneSink!(arg(args, 0)),
  SinkClose: resumable({ handler: "close" }),
  StreamClose: resumable({ handler: "close" }),
  StreamTake: (_host, args) => {
    const stream = arg(args, 0);
    if (stream.kind !== "stream") throw new TypeError("take requires a stream");
    const count = bigMax(0n, integer(args, 1));
    stream.remaining = bigMin(count, stream.remaining ?? count);
    return stream;
  },
  StringConcat: (host, args) => {
    const result = indexed(args, 0).concat(indexed(args, 1));
    host.observe.stringCopied(result.byteLength);
    return result;
  },
  StringClone: (_host, args) => cloneValue(arg(args, 0)),
  StringEquals: (_host, args) => bool(text(args, 0) === text(args, 1)),
  StringCompare: compareStrings,
  StringStartsWith: (_host, args) =>
    bool(text(args, 0).startsWith(text(args, 1))),
  StringEndsWith: (_host, args) => bool(text(args, 0).endsWith(text(args, 1))),
  StringContains: (_host, args) =>
    bool(indexed(args, 0).find(indexed(args, 1)) !== undefined),
  StringTrim: bridged("unicodeBridge", (host, args) => {
    const source = indexed(args, 0);
    const original = source.value;
    const trimmed = stringTrim(host.unicodeBridge, original);
    if (trimmed.length === 0) return str("");
    if (trimmed.length === original.length) return source.retainOrCompact();
    return str(trimmed);
  }),
  StringLen: (_host, args) => int(BigInt(indexed(args, 0).scalarLength)),
  StringByteLen: (_host, args) => int(BigInt(indexed(args, 0).byteLength)),
  StringCursorStep: (_host, args) => {
    const [scalar, next] = indexed(args, 0).cursorStep(index(args, 1));
    return {
      kind: "record",
      typeId: "",
      fields: [charValue(scalar), int(BigInt(next))],
    };
  },
  StringIndex: (_host, args) => {
    const value = indexed(args, 0);
    const at = index(args, 1);
    const scalar = value.at(at);
    if (scalar === undefined)
      throw new ShimFault(
        "vector_bounds",
        `string index ${integer(args, 1)} out of bounds for length ${value.scalarLength}`,
      );
    return charValue(scalar);
  },
  StringGet: (host, args, shape) => {
    if (!shape) throw new TypeError("string get requires its Option shape");
    const scalar = indexed(args, 0).at(index(args, 1));
    return scalar === undefined
      ? host.enumValue(shape, "OptionNone", [])
      : host.enumValue(shape, "OptionSome", [charValue(scalar)]);
  },
  StringFind: (host, args, shape) => {
    if (!shape) throw new TypeError("string find requires its Option shape");
    const found = indexed(args, 0).find(indexed(args, 1));
    return found === undefined
      ? host.enumValue(shape, "OptionNone", [])
      : host.enumValue(shape, "OptionSome", [int(BigInt(found))]);
  },
  StringFindFrom: (host, args, shape) => {
    if (!shape)
      throw new TypeError("string find_from requires its Option shape");
    const found = indexed(args, 0).find(indexed(args, 1), index(args, 2));
    return found === undefined
      ? host.enumValue(shape, "OptionNone", [])
      : host.enumValue(shape, "OptionSome", [int(BigInt(found))]);
  },
  StringAppend: (host, args) =>
    indexed(args, 0).append(indexed(args, 1), host.observe),
  StringPush: (_host, args) => indexed(args, 0).append(indexed(args, 1)),
  StringAppendI64: (_host, args) => appendRendered(args),
  StringAppendU64: (_host, args) => appendRendered(args),
  StringAppendF64: (_host, args) => appendRendered(args),
  StringAppendBool: (_host, args) => appendRendered(args),
  StringAppendLiteral: (_host, args) => {
    const receiver = indexed(args, 0);
    const count = arg(args, 2);
    if (count.kind !== "i64")
      throw new TypeError("literal byte length must be an integer");
    const length = Number(count.value);
    if (!Number.isSafeInteger(length) || length < 0 || length > 0xffffffff)
      throw new RangeError("literal byte length is outside u32");
    if (length === 0) return receiver;
    const literal = indexed(args, 1);
    if (length > literal.byteLength)
      throw new RangeError("literal byte length exceeds its storage");
    if (length === literal.byteLength) return receiver.append(literal);
    // The ABI lends exactly this UTF-8 prefix. Malformed untrusted packages
    // must not silently append a different value or replace a split scalar.
    const text = new TextDecoder("utf-8", {
      fatal: true,
      ignoreBOM: true,
    }).decode(literal.encoded().subarray(0, length));
    const prefix = stringValue(text);
    try {
      return receiver.append(prefix);
    } finally {
      prefix.release();
    }
  },
  StringClear: (_host, args) => {
    indexed(args, 0).release();
    return str("");
  },
  StringIsEmpty: (_host, args) => bool(indexed(args, 0).scalarLength === 0),
  StringSplit: (_host, args) => {
    const value = indexed(args, 0).value;
    const separator = indexed(args, 1).value;
    return stringVector(split(value, separator));
  },
  StringLines: (_host, args) => {
    // Like hew_string_lines, a final newline ends the last line, and one
    // trailing carriage return goes even from an unterminated line.
    const lines = split(indexed(args, 0).value, "\n");
    if (lines[lines.length - 1] === "") lines.pop();
    return stringVector(
      lines.map((line) => (line.endsWith("\r") ? line.slice(0, -1) : line)),
    );
  },
  StringReplace: replaceString,
  StringRepeat: (_host, args) =>
    str(repeated(_host, indexed(args, 0), integer(args, 1))),
  StringPadLeft: (host, args) => padded(host, args, true),
  StringPadRight: (host, args) => padded(host, args, false),
  StringGetRange: (host, args, shape) => {
    if (!shape)
      throw new TypeError("string range get requires its Option shape");
    const value = stringRange(args);
    return value === undefined
      ? host.enumValue(shape, "OptionNone", [])
      : host.enumValue(shape, "OptionSome", [value]);
  },
  StringSliceRange: (_host, args) => {
    const value = stringRange(args);
    if (value === undefined)
      throw new ShimFault("vector_bounds", "string range out of bounds");
    return value;
  },
  StringSliceRangeStartsWith: (_host, args) => stringRangeTest(args, false),
  StringSliceRangeEquals: (_host, args) => stringRangeTest(args, true),
  StringSliceCodepoints: (_host, args) => {
    const value = indexed(args, 0);
    const start = index(args, 1);
    const end = index(args, 2);
    const sliced = value.slice(start, end);
    if (!sliced)
      throw new ShimFault(
        "vector_bounds",
        `string slice ${integer(args, 1)}..${integer(args, 2)} out of bounds for length ${value.scalarLength}`,
      );
    return sliced;
  },
  StringSliceCodepointsFrom: (_host, args) => {
    const value = indexed(args, 0);
    const start = index(args, 1);
    const sliced = value.slice(start, value.scalarLength);
    if (!sliced)
      throw new ShimFault(
        "vector_bounds",
        `string slice ${integer(args, 1)}.. out of bounds for length ${value.scalarLength}`,
      );
    return sliced;
  },
  I64ToString: (_host, args) => str(renderStdout(arg(args, 0))),
  U64ToString: (_host, args) => str(renderStdout(arg(args, 0))),
  U32ToString: (_host, args) => str(renderStdout(arg(args, 0))),
  I32ToString: (_host, args) => str(renderStdout(arg(args, 0))),
  U8ToString: (_host, args) => str(renderStdout(arg(args, 0))),
  BoolToString: (_host, args) => {
    const value = arg(args, 0);
    if (value.kind !== "bool")
      throw new TypeError(`expected bool, got ${value.kind}`);
    return boolStringValue(value.value);
  },
  F64ToString: (_host, args) => str(renderStdout(arg(args, 0))),
  CharIsDigit: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 0)),
  ),
  CharIsLetter: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 1)),
  ),
  CharIsAlphanumeric: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 2)),
  ),
  CharIsWhitespace: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 3)),
  ),
  CharIsUpper: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 4)),
  ),
  CharIsLower: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 5)),
  ),
  CharIsPunctuation: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 6)),
  ),
  CharIsControl: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 7)),
  ),
  CharIsAscii: bridged("unicodeBridge", (host, args) =>
    bool(charProperty(host.unicodeBridge, text(args, 0), 8)),
  ),
  CharLenUtf8: (_host, args) => int(BigInt(indexed(args, 0).byteLength)),
  CharToUpper: bridged("unicodeBridge", (host, args) =>
    charValue(charCase(host.unicodeBridge, text(args, 0), "upper")),
  ),
  CharToLower: bridged("unicodeBridge", (host, args) =>
    charValue(charCase(host.unicodeBridge, text(args, 0), "lower")),
  ),
  CharToTitle: bridged("unicodeBridge", (host, args) =>
    charValue(charCase(host.unicodeBridge, text(args, 0), "title")),
  ),
  CharToDigit: (host, args, shape) => {
    if (!shape) throw new TypeError("char to_digit requires its Option shape");
    const radix = index(args, 1);
    const scalar = text(args, 0).codePointAt(0)!;
    const digit =
      scalar >= 48 && scalar <= 57
        ? scalar - 48
        : scalar >= 65 && scalar <= 90
          ? scalar - 65 + 10
          : scalar >= 97 && scalar <= 122
            ? scalar - 97 + 10
            : -1;
    return radix < 2 || radix > 36 || digit < 0 || digit >= radix
      ? host.enumValue(shape, "OptionNone", [])
      : host.enumValue(shape, "OptionSome", [int(BigInt(digit))]);
  },
  CharFromI64: checkedChar,
  CharFromU64: checkedChar,
  CharToString: (_host, args) => str(renderStdout(arg(args, 0))),
  BytesDecodeUtf8: resumable({ handler: "utf8_decode" }),
  // TextDecoder replaces each maximal invalid subsequence with U+FFFD, as
  // native lossy decoding does.
  BytesDecodeUtf8Lossy: (_host, args) => str(decodeUtf8(arg(args, 0))),
  BytesNew: () => byteVectorValue([]),
  BytesIsEmpty: (_host, args) => bool(vectorLength(vec(args, 0)) === 0),
  BytesLen: (_host, args) => int(BigInt(vectorLength(vec(args, 0)))),
  BytesContains: (_host, args) => {
    const byte = integer(args, 1);
    return bool(
      vectorItems(vec(args, 0)).some((item) => integer([item], 0) === byte),
    );
  },
  BytesIndex: (_host, args) => {
    const items = vectorItems(vec(args, 0));
    const at = index(args, 1);
    if (at < 0 || at >= items.length) {
      throw new ShimFault(
        "vector_bounds",
        `bytes index ${integer(args, 1)} out of bounds for length ${items.length}`,
      );
    }
    return cloneValue(items[at]!);
  },
  // Nonempty views retain the exact original allocation and payload capacity.
  BytesSlice: (_host, args) => {
    const items = vectorItems(vec(args, 0));
    const start = index(args, 1);
    const end = index(args, 2);
    checkSliceBounds(args, items.length);
    return sliceByteVector(vec(args, 0), start, end);
  },
  BytesSliceFrom: (_host, args) => {
    const items = vectorItems(vec(args, 0));
    const start = index(args, 1);
    checkSliceBounds(args, items.length);
    return sliceByteVector(vec(args, 0), start, items.length);
  },
  BytesConcat: (_host, args) =>
    byteVector([...vectorItems(vec(args, 0)), ...vectorItems(vec(args, 1))]),
  BytesStartsWith: (_host, args) =>
    bool(runAt(vectorItems(vec(args, 0)), vectorItems(vec(args, 1)), 0)),
  BytesEndsWith: (_host, args) => {
    const items = vectorItems(vec(args, 0));
    const run = vectorItems(vec(args, 1));
    return bool(runAt(items, run, items.length - run.length));
  },
  // A mutating call receives its receiver by `move` and returns it.
  BytesPush: (_host, args) => {
    const target = vec(args, 0);
    mutableVector(target, vectorLength(target) + 1);
    target.items.push(cloneValue(arg(args, 1)));
    return target;
  },
  BytesSet: (_host, args) => {
    const target = vec(args, 0);
    const at = index(args, 1);
    if (at < 0 || at >= vectorLength(target)) {
      throw new ShimFault(
        "vector_bounds",
        `bytes index ${integer(args, 1)} out of bounds for length ${vectorLength(target)}`,
      );
    }
    mutableVector(target);
    target.items[at] = cloneValue(arg(args, 2));
    return target;
  },
  BytesClear: (_host, args) => {
    const target = vec(args, 0);
    return clearByteVector(target);
  },
  BytesGet: (host, args, shape) => {
    if (!shape) {
      throw new TypeError(
        "BytesGet names no result shape to build its Option against",
      );
    }
    const items = vectorItems(vec(args, 0));
    const at = index(args, 1);
    return at >= 0 && at < items.length
      ? host.enumValue(shape, "OptionSome", [cloneValue(items[at]!)])
      : host.enumValue(shape, "OptionNone", []);
  },
  // The receiver arrives by `move` and leaves in the result: alone for an
  // append, paired with the removed byte for a pop.
  BytesAppend: (_host, args) => {
    const target = vec(args, 0);
    const added = vectorItems(vec(args, 1));
    mutableVector(target, vectorLength(target) + added.length);
    appendCopies(target.items, added);
    return target;
  },
  BytesPop: (host, args, shape) => {
    if (!shape) {
      throw new TypeError(
        "BytesPop names no result shape to build its Option against",
      );
    }
    const target = vec(args, 0);
    if (vectorLength(target)) mutableVector(target);
    const last = target.items.pop();
    return {
      kind: "record",
      typeId: "",
      fields: [
        target,
        last === undefined
          ? host.enumValue(shape, "OptionNone", [])
          : host.enumValue(shape, "OptionSome", [last]),
      ],
    };
  },

  ActorDemonitor: ordinary(() => {
    throw new Error("local observations dispatch through actor.call");
  }),
  ActorLink: ordinary(() => {
    throw new Error("local observations dispatch through actor.call");
  }),
  ActorMonitor: ordinary(() => {
    throw new Error("local observations dispatch through actor.call");
  }),
  ActorTrace: resumable({ handler: "actor_trace" }),
  ActorCaller: resumable({ handler: "actor_caller" }),
  ContextActorId: resumable({ handler: "context_actor_id" }),
  ContextSupervisor: resumable({ handler: "context_supervisor" }),
  ContextTraceSpan: resumable({ handler: "context_trace_span" }),
  ActorRefusalLog: resumable({ handler: "actor_refusal_log" }),
  ActorSetStage: resumable({ handler: "actor_set_stage" }),
  ActorUnlink: ordinary(() => {
    throw new Error("local observations dispatch through actor.call");
  }),
  AutoMutexAlloc: refused("AutoMutexAlloc"),
  AutoMutexFree: refused("AutoMutexFree"),
  AutoMutexLock: refused("AutoMutexLock"),
  AutoMutexUnlock: refused("AutoMutexUnlock"),
  DequePopFront: popFront,
  DequePopBack: popBack,
  DequePushFront: (host, args) => pushDeque(host, args, true),
  DequePushBack: (host, args) => pushDeque(host, args, false),
  ProtoSetString: bridged("protobufBridge", setProtoString),
  ProtoSetVarint: bridged("protobufBridge", setProtoVarint),
  CancelTokenIsRequested: refused("CancelTokenIsRequested"),
  CancelTokenRelease: refused("CancelTokenRelease"),
  CancelTokenRetain: refused("CancelTokenRetain"),
  ActorRequestRelease: resumable({ handler: "envelope_release" }),
  ActorCallFree: refused("ActorCallFree"),
  ActorRequestTake: refused("ActorRequestTake"),
  DurationAbs: (_host, args) => {
    const nanos = integer(args, 0);
    return int(
      nanos === -(1n << 63n) ? (1n << 63n) - 1n : nanos < 0n ? -nanos : nanos,
    );
  },
  DurationHours: (_host, args) => int(integer(args, 0) / 3_600_000_000_000n),
  DurationIsZero: (_host, args) => bool(integer(args, 0) === 0n),
  DurationMicros: (_host, args) => int(integer(args, 0) / 1_000n),
  DurationMillis: (_host, args) => int(integer(args, 0) / 1_000_000n),
  DurationMins: (_host, args) => int(integer(args, 0) / 60_000_000_000n),
  DurationNanos: (_host, args) => int(integer(args, 0)),
  DurationSecs: (_host, args) => int(integer(args, 0) / 1_000_000_000n),
  DynBoxAlloc: refused("DynBoxAlloc"),
  DynBoxFree: refused("DynBoxFree"),
  HashMapContainsKeyLayout: refused("HashMapContainsKeyLayout"),
  HashMapClearLayout: refused("HashMapClearLayout"),
  HashMapCloneLayout: refused("HashMapCloneLayout"),
  HashMapEntriesLayout: refused("HashMapEntriesLayout"),
  HashMapFreeLayout: refused("HashMapFreeLayout"),
  HashMapGetLayout: refused("HashMapGetLayout"),
  HashMapInsertLayout: refused("HashMapInsertLayout"),
  HashMapKeysLayout: refused("HashMapKeysLayout"),
  HashMapLenLayout: refused("HashMapLenLayout"),
  HashMapNew: refused("HashMapNew"),
  HashMapNewWithLayout: refused("HashMapNewWithLayout"),
  HashMapRemoveLayout: refused("HashMapRemoveLayout"),
  HashMapValuesLayout: refused("HashMapValuesLayout"),
  HashSetContainsLayout: refused("HashSetContainsLayout"),
  HashSetClearLayout: refused("HashSetClearLayout"),
  HashSetCloneLayout: refused("HashSetCloneLayout"),
  HashSetFreeLayout: refused("HashSetFreeLayout"),
  HashSetInsertLayout: refused("HashSetInsertLayout"),
  HashSetIsEmptyLayout: refused("HashSetIsEmptyLayout"),
  HashSetLenLayout: refused("HashSetLenLayout"),
  HashSetNew: refused("HashSetNew"),
  HashSetNewWithLayout: refused("HashSetNewWithLayout"),
  HashSetRemoveLayout: refused("HashSetRemoveLayout"),
  HashSetToVecLayout: refused("HashSetToVecLayout"),
  InstantDurationSince: (_host, args) =>
    int(saturatingI64(integer(args, 0) - integer(args, 1))),
  InstantElapsed: (host, args) =>
    int(
      saturatingI64(
        saturatingI64(host.monotonicTimeNanos()) - integer(args, 0),
      ),
    ),
  InstantNow: (host) => int(saturatingI64(host.monotonicTimeNanos())),
  NodeConnect: refused("NodeConnect"),
  NodeId: refused("NodeId"),
  NodeIdDisplay: refused("NodeIdDisplay"),
  LocationNodeId: refused("LocationNodeId"),
  LocationIncarnation: refused("LocationIncarnation"),
  LocationDisplay: refused("LocationDisplay"),
  NodeIdentityKey: refused("NodeIdentityKey"),
  NodeShutdown: refused("NodeShutdown"),
  NodeStart: refused("NodeStart"),
  MetricCounterRegister: refused("MetricCounterRegister"),
  MetricCounterInc: refused("MetricCounterInc"),
  MetricCounterAdd: refused("MetricCounterAdd"),
  MetricGaugeRegister: refused("MetricGaugeRegister"),
  MetricGaugeSet: refused("MetricGaugeSet"),
  MetricGaugeInc: refused("MetricGaugeInc"),
  MetricGaugeDec: refused("MetricGaugeDec"),
  MetricGaugeAdd: refused("MetricGaugeAdd"),
  MetricHistogramRegister: refused("MetricHistogramRegister"),
  MetricHistogramRegisterSimple: refused("MetricHistogramRegisterSimple"),
  MetricHistogramRecord: refused("MetricHistogramRecord"),
  MetricVecRegister: refused("MetricVecRegister"),
  MetricVecWith: refused("MetricVecWith"),
  ObserveReadU64: observeReadU64,
  ObserveScrape: observeScrape,
  ObserveSeries: observeSeries,
  ObserveBarrier: observeBarrier,
  RcClone: resumable({ handler: "shared", operation: "RcClone" }),
  RcDowngrade: resumable({ handler: "shared", operation: "RcDowngrade" }),
  RcDrop: refused("RcDrop"),
  RcGet: resumable({ handler: "shared", operation: "RcGet" }),
  RcIsUnique: resumable({ handler: "shared", operation: "RcIsUnique" }),
  RcNew: resumable({ handler: "shared", operation: "RcNew" }),
  RcSet: resumable({ handler: "shared", operation: "RcSet" }),
  RcStrongCount: resumable({ handler: "shared", operation: "RcStrongCount" }),
  RcWeakCount: resumable({ handler: "shared", operation: "RcWeakCount" }),
  WeakCloneRc: resumable({ handler: "shared", operation: "WeakCloneRc" }),
  WeakDropRc: refused("WeakDropRc"),
  WeakUpgradeRc: resumable({ handler: "shared", operation: "WeakUpgradeRc" }),
  RegexCapture: refused("RegexCapture"),
  RegexCompile: refused("RegexCompile"),
  RegexFreeCapture: refused("RegexFreeCapture"),
  RegexHandle: bridged("regexBridge", (host, args) => {
    const index = Number(integer(args, 0));
    const handle = host.regexLiteral!(index).cloneHandle();
    return host.ownRegex(host.regexPatterns[index]!, handle);
  }),
  RegexMatch: {
    kind: "ordinary",
    bridge: "regexBridge",
    shim: (host, args) =>
      bool(host.regexLiteral!(Number(integer(args, 0))).isMatch(text(args, 1))),
  },
  RegexCaptureSpans: {
    kind: "ordinary",
    bridge: "regexBridge",
    shim: (host, args) => ({
      kind: "vector",
      elementType: "i64",
      items: Array.from(
        host.regexLiteral!(Number(integer(args, 0))).captureSpans(
          text(args, 1),
        ),
        int,
      ),
    }),
  },
  RegexGroupPresent: (_host, args) => bool(regexGroup(args) !== undefined),
  RegexGroupText: (_host, args) => {
    const range = regexGroup(args);
    return str(range ? text(args, 2).slice(range[0], range[1]) : "");
  },
  ReplyChannelCancel: refused("ReplyChannelCancel"),
  ReplyChannelFree: refused("ReplyChannelFree"),
  ReplyChannelNew: refused("ReplyChannelNew"),
  ReplyPayloadFree: refused("ReplyPayloadFree"),
  ReplyWait: refused("ReplyWait"),
  SelectFirst: refused("SelectFirst"),
  StreamNextLayout: refused("StreamNextLayout"),
  StreamSendLayout: refused("StreamSendLayout"),
  StreamTryNextLayout: refused("StreamTryNextLayout"),
  StreamTrySendLayout: refused("StreamTrySendLayout"),
  StructuralFormat: resumable({ handler: "structural_format" }),
  ProcessExit: resumable({ handler: "process_exit" }),
  SupervisorDirectId: refused("SupervisorDirectId"),
  SupervisorChildGet: refused("SupervisorChildGet"),
  LocalPidSupervisorChildGet: refused("LocalPidSupervisorChildGet"),
  SupervisorNestedGet: refused("SupervisorNestedGet"),
  ChildrenLen: resumable({ handler: "children_len" }),
  SupervisorStop: refused("SupervisorStop"),
  TlsAttachLocal: refused("TlsAttachLocal"),
  WebSocketAttachLocal: refused("WebSocketAttachLocal"),
  TaskFree: refused("TaskFree"),
  GeneratorFree: refused("GeneratorFree"),
  VecNew: refused("VecNew"),
  VtableDispatchPanicOnOob: refused("VtableDispatchPanicOnOob"),
} satisfies Partial<
  Record<RuntimeFamilyEntry["family"], RuntimeShim | RuntimeRegistration>
>;

function vectorGet(copy: boolean): RuntimeShim {
  return (host, args, shape) => {
    if (!shape) throw new TypeError("vector get has no Option result shape");
    const item = vectorElement(vec(args, 0), index(args, 1));
    return item
      ? host.enumValue(shape, "OptionSome", [copy ? cloneValue(item) : item])
      : host.enumValue(shape, "OptionNone", []);
  };
}

const VECTOR_SHIMS = {
  IsUnique: (_host, args) => ({
    kind: "bool",
    value: vectorStorage(vec(args, 0)).owners === 1,
  }),
  Swap: (_host, args) => {
    const target = vec(args, 0);
    const left = index(args, 1);
    const right = index(args, 2);
    if (
      left < 0 ||
      left >= vectorLength(target) ||
      right < 0 ||
      right >= vectorLength(target)
    ) {
      throw new ShimFault("vector_bounds", "vector swap index out of bounds");
    }
    const { items, front = 0 } = writableVectorSlots(target);
    [items[front + left], items[front + right]] = [
      items[front + right]!,
      items[front + left]!,
    ];
    return target;
  },
  Pop: (_host, args) => {
    const target = vec(args, 0);
    if (vectorLength(target) === 0) {
      throw new ShimFault("vector_bounds", "pop from empty vector");
    }
    return {
      kind: "record",
      typeId: "",
      fields: [target, takeVectorEnd(target, true)],
    };
  },
  New: () => ({ kind: "vector", elementType: "", items: [] }),
  // The receiver arrives by `move` and leaves as the call's result, so the
  // package can store the vector back into its place. The element carries the
  // ownership decision SIR proved, so it moves in as it arrives.
  Push: (_host, args) => {
    const target = vec(args, 0);
    mutableVector(target, vectorLength(target) + 1);
    target.items.push(arg(args, 1));
    return target;
  },
  Append: (_host, args) => {
    const target = vec(args, 0);
    const added = vectorItems(vec(args, 1));
    if (added.length) {
      mutableVector(target, vectorLength(target) + added.length, added);
      appendCopies(target.items, added);
    }
    return target;
  },
  Remove: (_host, args) => {
    const target = vec(args, 0);
    const at = index(args, 1);
    if (at < 0 || at >= vectorLength(target)) {
      throw new ShimFault(
        "vector_bounds",
        `vector index ${integer(args, 1)} out of bounds for length ${vectorLength(target)}`,
      );
    }
    const item =
      at === 0
        ? takeVectorEnd(target, false)
        : mutableVector(target).items.splice(at, 1)[0]!;
    return { kind: "record", typeId: "", fields: [target, item!] };
  },
  Get: vectorGet(true),
  GetBorrow: vectorGet(false),
  Index: (_host, args) => cloneValue(sequenceElement(args)),
  IndexBorrow: (_host, args) => sequenceElement(args),
  Len: (_host, args) => int(BigInt(vectorLength(vec(args, 0)))),
  Join: (_host, args) => {
    const items = vectorItems(vec(args, 0));
    if (items.length === 0) return str("");
    if (items.length === 1) return indexed(items, 0).retainOrCompact();
    return str(
      joined(
        items.map((_, at) => indexed(items, at).value),
        indexed(args, 1).value,
      ),
    );
  },
  Slice: (_host, args) => {
    const source = vec(args, 0);
    const start = index(args, 1);
    const end = index(args, 2);
    checkSliceBounds(args, vectorLength(source));
    return vectorSlice(source, start, end);
  },
  SliceFrom: (_host, args) => {
    const source = vec(args, 0);
    const start = index(args, 1);
    const end = vectorLength(source);
    checkSliceBounds(args, end);
    return vectorSlice(source, start, end);
  },
} satisfies Record<string, RuntimeShim>;

// Keep the original bound for self-append. Passing each item as a call
// argument would tie the maximum collection size to the host stack.
function appendCopies(target: VmValue[], items: readonly VmValue[]): void {
  cloneItems(items.length, (index) => cloneValue(items[index]!), target);
}

function vectorSlice(
  source: Extract<VmValue, { kind: "vector" }>,
  start: number,
  end: number,
): VmValue {
  const items = vectorItems(source).slice(start, end);
  const result: Extract<VmValue, { kind: "vector" }> = {
    kind: "vector",
    elementType: "",
    items: [],
  };
  mutableVector(result, items.length);
  cloneIntoBacking(source, vectorStorage(result).capacity, () =>
    appendCopies(result.items, items),
  );
  return result;
}

function sequenceElement(args: VmValue[]): VmValue {
  const target = vec(args, 0);
  const at = index(args, 1);
  const item = vectorElement(target, at);
  if (!item) {
    throw new ShimFault(
      "vector_bounds",
      `vector index ${integer(args, 1)} out of bounds for length ${vectorLength(target)}`,
    );
  }
  return item;
}

function byteVector(items: readonly VmValue[]): VmValue {
  return byteVectorValue(items.map((item) => cloneValue(item)));
}

/// Whether `run` occurs in `items` starting at `at`.
function runAt(
  items: readonly VmValue[],
  run: readonly VmValue[],
  at: number,
): boolean {
  return (
    at >= 0 &&
    at + run.length <= items.length &&
    run.every(
      (byte, offset) =>
        integer([items[at + offset]!], 0) === integer([byte], 0),
    )
  );
}

/// A slice outside `0 <= start <= end <= length` faults like native's
/// `IndexOutOfBounds` rather than clamping to the valid range.
function checkSliceBounds(args: VmValue[], length: number): void {
  const start = integer(args, 1);
  const end = args.length > 2 ? integer(args, 2) : BigInt(length);
  if (start < 0 || end < start || end > length) {
    throw new ShimFault(
      "vector_bounds",
      `slice ${start}..${end} out of bounds for length ${length}`,
    );
  }
}

/// `std.math`. Native emits the LLVM intrinsic for each of these, so the
/// mapping is to the matching IEEE operation rather than to whatever JS spells
/// similarly: `Round` is half away from zero, `MinF64`/`MaxF64` are IEEE
/// 754-2019 `minimumNumber`/`maximumNumber`, and `Fma` is fused.
const MATH_SHIMS = {
  Sqrt: float1(Math.sqrt),
  Exp: float1(Math.exp),
  Log: float1(Math.log),
  Sin: float1(Math.sin),
  Cos: float1(Math.cos),
  Tan: float1(Math.tan),
  Asin: float1(Math.asin),
  Acos: float1(Math.acos),
  Atan: float1(Math.atan),
  Sinh: float1(Math.sinh),
  Cosh: float1(Math.cosh),
  Tanh: float1(Math.tanh),
  Exp2: float1((x) => Math.pow(2, x)),
  Log2: float1(Math.log2),
  Log10: float1(Math.log10),
  Log1p: float1(Math.log1p),
  Expm1: float1(Math.expm1),
  Cbrt: float1(Math.cbrt),
  Floor: float1(Math.floor),
  Ceil: float1(Math.ceil),
  Trunc: float1(Math.trunc),
  AbsF64: float1(Math.abs),
  Round: float1(roundHalfAwayFromZero),
  Pow: float2(Math.pow),
  Atan2: float2(Math.atan2),
  Hypot: float2(Math.hypot),
  // JavaScript `%` on numbers is C `fmod`: the result takes the dividend's sign.
  Fmod: float2((x, y) => x % y),
  Copysign: float2(copysign),
  MinF64: float2(minimumNumber),
  MaxF64: float2(maximumNumber),
  Fma: (_host, args) => num(fma(real(args, 0), real(args, 1), real(args, 2))),
  // `powi` takes an i32 exponent, so the second operand is an integer.
  Powi: (_host, args) => num(Math.pow(real(args, 0), Number(integer(args, 1)))),
  // f64::from_bits: reinterpret the bit pattern, not a numeric conversion.
  FromBits: (_host, args) => num(fromBits(integer(args, 0))),
} satisfies Record<string, RuntimeShim>;

function float1(apply: (x: number) => number): RuntimeShim {
  return (_host, args) => num(apply(real(args, 0)));
}

function float2(apply: (x: number, y: number) => number): RuntimeShim {
  return (_host, args) => num(apply(real(args, 0), real(args, 1)));
}

/// `llvm.round`: ties go away from zero, and the sign of a zero is kept.
/// `Math.round` ties toward positive infinity, so -2.5 would read -2.
function roundHalfAwayFromZero(x: number): number {
  if (!Number.isFinite(x) || Number.isInteger(x)) {
    return x;
  }
  // The fraction is compared directly rather than adding 0.5 first: for
  // 0.49999999999999994 that sum rounds up to exactly 1, which would read 1
  // where native reads 0.
  const truncated = Math.trunc(x);
  const fraction = x - truncated;
  return Math.abs(fraction) >= 0.5 ? truncated + Math.sign(x) : truncated;
}

function copysign(magnitude: number, sign: number): number {
  const negative = sign < 0 || Object.is(sign, -0);
  return negative ? -Math.abs(magnitude) : Math.abs(magnitude);
}

/// IEEE 754-2019 `minimumNumber`, as native's `llvm.minimumnum`: a NaN
/// operand loses, both NaN gives NaN, and -0 orders below +0 in either order.
function minimumNumber(left: number, right: number): number {
  if (Number.isNaN(left)) return right;
  if (Number.isNaN(right)) return left;
  if (left === 0 && right === 0) return Object.is(left, -0) ? left : right;
  return right < left ? right : left;
}

/// IEEE 754-2019 `maximumNumber`: as `minimumNumber`, with +0 above -0.
function maximumNumber(left: number, right: number): number {
  if (Number.isNaN(left)) return right;
  if (Number.isNaN(right)) return left;
  if (left === 0 && right === 0) return Object.is(left, -0) ? right : left;
  return right > left ? right : left;
}

/// Fused multiply-add: `a * b` is not rounded before `c` is added. The product
/// is carried exactly as an unevaluated head and tail pair, so the result
/// rounds once, as the hardware instruction native emits does.
function fma(a: number, b: number, c: number): number {
  const product = a * b;
  if (!Number.isFinite(product) || !Number.isFinite(c) || product === 0) {
    return product + c;
  }
  // Dekker's exact product: head + tail is a * b with no rounding lost.
  const SPLIT = 134217729; // 2^27 + 1
  const splitHigh = (x: number) => {
    const t = SPLIT * x;
    return t - (t - x);
  };
  const aHigh = splitHigh(a);
  const aLow = a - aHigh;
  const bHigh = splitHigh(b);
  const bLow = b - bHigh;
  const tail =
    aLow * bLow - (product - aHigh * bHigh - aLow * bHigh - aHigh * bLow);

  // Exact sum of the product head with the addend, then one rounding.
  const sum = product + c;
  const bVirtual = sum - product;
  const sumTail = product - (sum - bVirtual) + (c - bVirtual);
  return sum + (sumTail + tail);
}

/// `f64` classification and bit methods. Native reads the IEEE bits
/// directly, so `IsSignNegative` tests the sign bit (true for `-0.0`) rather
/// than comparing against zero.
const FLOAT_METHOD_SHIMS = {
  ToBits: (_host, args) => int(toBits(real(args, 0))),
  IsNan: (_host, args) => bool(Number.isNaN(real(args, 0))),
  IsFinite: (_host, args) => bool(Number.isFinite(real(args, 0))),
  IsInfinite: (_host, args) => {
    const value = real(args, 0);
    return bool(value === Infinity || value === -Infinity);
  },
  IsSignNegative: (_host, args) => bool(toBits(real(args, 0)) >> 63n === 1n),
} satisfies Record<string, RuntimeShim>;

/// The receiver width an `IntMethod`/`IntArith` detail names. The VM is a
/// 64-bit target, so the pointer-sized widths are 64 bits wide.
type IntWidthName = Extract<
  RuntimeFamilyEntry,
  { family: "IntMethod" }
>["detail"][1];
type IntWidth = { bits: number; signed: boolean };
const INT_WIDTHS = {
  I8: { bits: 8, signed: true },
  I16: { bits: 16, signed: true },
  I32: { bits: 32, signed: true },
  I64: { bits: 64, signed: true },
  Isize: { bits: 64, signed: true },
  U8: { bits: 8, signed: false },
  U16: { bits: 16, signed: false },
  U32: { bits: 32, signed: false },
  U64: { bits: 64, signed: false },
  Usize: { bits: 64, signed: false },
} satisfies Record<IntWidthName, IntWidth>;

function wrapTo(width: IntWidth, value: bigint): bigint {
  return width.signed
    ? BigInt.asIntN(width.bits, value)
    : BigInt.asUintN(width.bits, value);
}

function intBounds(width: IntWidth): [bigint, bigint] {
  const bits = BigInt(width.bits);
  return width.signed
    ? [-(1n << (bits - 1n)), (1n << (bits - 1n)) - 1n]
    : [0n, (1n << bits) - 1n];
}

function popcount(value: bigint): bigint {
  let count = 0n;
  for (let rest = value; rest !== 0n; rest >>= 1n) {
    count += rest & 1n;
  }
  return count;
}

/// Integer bit methods. Native emits `ctpop`/`ctlz`/`cttz`/`bswap`/
/// `bitreverse`/`fshl`/`fshr` at the receiver's width, so every operation
/// works on the receiver's unsigned bit pattern and the rotate amount is taken
/// modulo the width.
function intMethodShim(
  detail: Extract<RuntimeFamilyEntry, { family: "IntMethod" }>["detail"],
): RuntimeShim {
  const [op, name] = detail;
  const width = INT_WIDTHS[name];
  const bits = BigInt(width.bits);
  const unsigned = (args: VmValue[]) =>
    BigInt.asUintN(width.bits, integer(args, 0));
  const result = (pattern: bigint) => int(wrapTo(width, pattern));
  const rotate = (args: VmValue[], left: boolean) => {
    const pattern = unsigned(args);
    const amount = BigInt.asUintN(32, integer(args, 1)) % bits;
    const shift = left ? amount : (bits - amount) % bits;
    return result((pattern << shift) | (pattern >> ((bits - shift) % bits)));
  };
  switch (op) {
    case "CountOnes":
      return (_host, args) => int(popcount(unsigned(args)));
    case "CountZeros":
      return (_host, args) => int(bits - popcount(unsigned(args)));
    case "LeadingZeros":
      return (_host, args) => {
        const pattern = unsigned(args);
        return int(
          pattern === 0n ? bits : bits - BigInt(pattern.toString(2).length),
        );
      };
    case "TrailingZeros":
      return (_host, args) => {
        let pattern = unsigned(args);
        if (pattern === 0n) {
          return int(bits);
        }
        let count = 0n;
        while ((pattern & 1n) === 0n) {
          pattern >>= 1n;
          count += 1n;
        }
        return int(count);
      };
    case "SwapBytes":
      return (_host, args) => {
        let pattern = unsigned(args);
        let swapped = 0n;
        for (let byte = 0; byte < width.bits / 8; byte += 1) {
          swapped = (swapped << 8n) | (pattern & 0xffn);
          pattern >>= 8n;
        }
        return result(swapped);
      };
    case "ReverseBits":
      return (_host, args) => {
        let pattern = unsigned(args);
        let reversed = 0n;
        for (let bit = 0; bit < width.bits; bit += 1) {
          reversed = (reversed << 1n) | (pattern & 1n);
          pattern >>= 1n;
        }
        return result(reversed);
      };
    case "RotateLeft":
      return (_host, args) => rotate(args, true);
    case "RotateRight":
      return (_host, args) => rotate(args, false);
    default: {
      const exhaustive: never = op;
      throw new Error(`unknown integer operation ${String(exhaustive)}`);
    }
  }
}

/// Non-trapping integer arithmetic at the receiver's width: wrapping keeps
/// the low bits, saturating clamps to the width's bounds and checked answers
/// `None` where native's overflow flag is set.
function intArithShim(
  detail: Extract<RuntimeFamilyEntry, { family: "IntArith" }>["detail"],
): RuntimeShim {
  const [kind, name] = detail;
  const width = INT_WIDTHS[name];
  const [min, max] = intBounds(width);
  type ArithKind = typeof kind;
  const add = (x: bigint, y: bigint) => x + y;
  const sub = (x: bigint, y: bigint) => x - y;
  const mul = (x: bigint, y: bigint) => x * y;
  const operations = {
    WrappingAdd: ["Wrapping", add],
    WrappingSub: ["Wrapping", sub],
    WrappingMul: ["Wrapping", mul],
    SaturatingAdd: ["Saturating", add],
    SaturatingSub: ["Saturating", sub],
    SaturatingMul: ["Saturating", mul],
    CheckedAdd: ["Checked", add],
    CheckedSub: ["Checked", sub],
    CheckedMul: ["Checked", mul],
  } as const satisfies Record<
    ArithKind,
    readonly [
      "Wrapping" | "Saturating" | "Checked",
      (x: bigint, y: bigint) => bigint,
    ]
  >;
  const [mode, apply] = operations[kind];
  const exact = (args: VmValue[]) =>
    apply(wrapTo(width, integer(args, 0)), wrapTo(width, integer(args, 1)));
  switch (mode) {
    case "Wrapping":
      return (_host, args) => int(wrapTo(width, exact(args)));
    case "Saturating":
      return (_host, args) => {
        const value = exact(args);
        return int(value < min ? min : value > max ? max : value);
      };
    default:
      return (host, args, shape) => {
        if (!shape) {
          throw new TypeError(
            "checked arithmetic names no result shape to build its Option against",
          );
        }
        const value = exact(args);
        return value < min || value > max
          ? host.enumValue(shape, "OptionNone", [])
          : host.enumValue(shape, "OptionSome", [int(value)]);
      };
  }
}

function toBits(value: number): bigint {
  // Every NaN reads as one value, as native does.
  if (Number.isNaN(value)) return 0x7ff8000000000000n;
  const view = new DataView(new ArrayBuffer(8));
  view.setFloat64(0, value);
  return view.getBigUint64(0);
}

function fromBits(bits: bigint): number {
  const view = new DataView(new ArrayBuffer(8));
  view.setBigUint64(0, BigInt.asUintN(64, bits));
  return view.getFloat64(0);
}

function bigMin(left: bigint, right: bigint): bigint {
  return right < left ? right : left;
}

function bigMax(left: bigint, right: bigint): bigint {
  return right > left ? right : left;
}

function saturatingI64(value: bigint): bigint {
  return bigMax(-(1n << 63n), bigMin((1n << 63n) - 1n, value));
}

const MAX_FIXED_DECIMALS = 325;

/// Format an IEEE 754 binary64 value in fixed-point decimal notation using
/// exact BigInt binary-to-decimal round-half-to-even, matching Rust's
/// `hew_float_to_fixed` bit-for-bit across all finite and non-finite inputs.
function formatFloatFixed(value: number, decimals: bigint): string {
  if (Number.isNaN(value)) return "NaN";
  const buffer = new ArrayBuffer(8);
  const view = new DataView(buffer);
  view.setFloat64(0, value, false);
  const bits = view.getBigUint64(0, false);
  const negative = bits >> 63n !== 0n;
  const rawExp = Number((bits >> 52n) & 0x7ffn);
  const frac = bits & ((1n << 52n) - 1n);
  if (rawExp === 0x7ff) return negative ? "-inf" : "inf";
  const prec =
    decimals < 0n
      ? 0
      : decimals > BigInt(MAX_FIXED_DECIMALS)
        ? MAX_FIXED_DECIMALS
        : Number(decimals);
  const sign = negative ? "-" : "";
  if (rawExp === 0 && frac === 0n) {
    return prec === 0 ? `${sign}0` : `${sign}0.${"0".repeat(prec)}`;
  }
  const mantissa = rawExp === 0 ? frac : (1n << 52n) | frac;
  const exp2 = rawExp === 0 ? -1074 : rawExp - 1075;
  const scale10 = 10n ** BigInt(prec);
  let scaled: bigint;
  if (exp2 >= 0) {
    scaled = (mantissa << BigInt(exp2)) * scale10;
  } else {
    const num = mantissa * scale10;
    const den = 1n << BigInt(-exp2);
    const q = num / den;
    const r = num % den;
    const twiceR = r << 1n;
    scaled = twiceR > den || (twiceR === den && (q & 1n) === 1n) ? q + 1n : q;
  }
  const raw = scaled.toString();
  if (prec === 0) return `${sign}${raw}`;
  if (raw.length <= prec) {
    return `${sign}0.${"0".repeat(prec - raw.length)}${raw}`;
  }
  const split = raw.length - prec;
  return `${sign}${raw.slice(0, split)}.${raw.slice(split)}`;
}

// ── externs ─────────────────────────────────────────────────────────────────

// Only the indices between front and front + size are occupied. A push or
// pop at either end leaves the other entries in place.
function deque(args: VmValue[]): Extract<VmValue, { kind: "deque" }> {
  const handle = arg(args, 0);
  if (handle.kind !== "deque" || handle.closed)
    throw new TypeError("expected an open deque");
  return handle;
}

/**
 * The status a raw `_checked` growth export returns, as native does: 0, or
 * `HEAP_EXCEEDED` (3) with the handle unchanged when the budget refuses it.
 */
function growthStatus(grow: () => VmValue): VmValue {
  try {
    grow();
    return int(0n);
  } catch (error) {
    if (error instanceof HeapExceeded) return int(3n);
    throw error;
  }
}

function pushDeque(host: ShimHost, args: VmValue[], front: boolean): VmValue {
  const queue = deque(args);
  if (queue.items.size === queue.capacity) {
    const capacity = queue.capacity < 4 ? 4 : queue.capacity * 2;
    resizeForeign(queue, host.actorBudget?.(), BigInt(capacity) * 8n);
    queue.capacity = capacity;
  }
  const value = integer(args, 1);
  if (front) queue.items.set(--queue.front, value);
  else queue.items.set(queue.front + queue.items.size, value);
  return UNIT;
}

/** Set a string field, charging the message's new size to the grower first. */
function setProtoString(host: ShimHost, args: VmValue[]): VmValue {
  const message = protoMessage(host, args);
  const field = Number(integer(args, 1));
  const value = text(args, 2);
  if (!message) return UNIT;
  resizeForeign(
    message,
    host.actorBudget?.(),
    message.bytesAfterString(field, value),
  );
  message.setString(field, value);
  return UNIT;
}

/** Set a varint field, charging the message's new size to the grower first. */
function setProtoVarint(host: ShimHost, args: VmValue[]): VmValue {
  const message = protoMessage(host, args);
  const field = Number(integer(args, 1));
  if (!message) return UNIT;
  resizeForeign(message, host.actorBudget?.(), message.bytesAfterVarint(field));
  message.setVarint(field, integer(args, 2));
  return UNIT;
}

function protoMessage(
  host: ShimHost,
  args: VmValue[],
): ProtoMessage | undefined {
  return host.messages.get(integer(args, 0));
}

function popDeque(args: VmValue[], front: boolean): VmValue {
  const queue = deque(args);
  if (queue.items.size === 0)
    throw new ShimFault("vector_bounds", "pop from empty deque");
  const at = front ? queue.front++ : queue.front + queue.items.size - 1;
  const value = queue.items.get(at)!;
  queue.items.delete(at);
  return int(value);
}

function popFront(_host: ShimHost, args: VmValue[]): VmValue {
  return popDeque(args, true);
}

function popBack(_host: ShimHost, args: VmValue[]): VmValue {
  return popDeque(args, false);
}

function replaceString(_host: ShimHost, args: VmValue[]): VmValue {
  const source = indexed(args, 0);
  const original = source.value;
  if (original.length === 0) return str("");
  const pattern = text(args, 1);
  const replacement = text(args, 2);
  // An empty pattern, identity replacement, or absent needle leaves text intact.
  if (
    pattern === "" ||
    pattern === replacement ||
    !original.includes(pattern)
  ) {
    return source.retainOrCompact();
  }
  return str(joined(split(original, pattern), replacement));
}

const EXTERN_SHIMS: Record<string, RuntimeShim | Ordinary | undefined> = {
  hew_deadline_remaining: (host) =>
    int(saturatingI64(host.deadlineRemaining())),
  hew_io_deadline_enter: (host, args) =>
    int(host.enterIoDeadline(integer(args, 0))),
  hew_io_deadline_leave: (host, args) => {
    host.leaveIoDeadline(integer(args, 0));
    return UNIT;
  },
  hew_deque_pop_front: popFront,
  hew_deque_pop_back: popBack,
  hew_deque_len: (_host, args) => int(BigInt(deque(args).items.size)),
  hew_deque_push_back_checked: (host, args) =>
    growthStatus(() => pushDeque(host, args, false)),
  hew_deque_push_front_checked: (host, args) =>
    growthStatus(() => pushDeque(host, args, true)),
  hew_proto_msg_set_string_checked: bridged("protobufBridge", (host, args) =>
    growthStatus(() => setProtoString(host, args)),
  ),
  hew_proto_msg_set_varint_checked: bridged("protobufBridge", (host, args) =>
    growthStatus(() => setProtoVarint(host, args)),
  ),
  hew_deque_is_empty: (_host, args) => bool(deque(args).items.size === 0),
  hew_deque_free: (_host, args) => {
    const queue = deque(args);
    releaseForeign(queue);
    queue.items.clear();
    queue.closed = true;
    return UNIT;
  },
  hew_string_compare: compareStrings,
  hew_string_replace: replaceString,
  hew_string_drop: (_host, args) => {
    indexed(args, 0).release();
    return UNIT;
  },
  hew_float_to_fixed: (_host, args) =>
    str(formatFloatFixed(real(args, 0), integer(args, 1))),
  // `to_float` has already held the text to its grammar, which `Number`
  // accepts in full; like Rust's parser it rounds to the nearest double.
  hew_string_parse_float: (_host, args) => num(Number(text(args, 0))),
  hew_arena_instance_id_new: (host) => ({
    kind: "i64",
    value: host.arenaInstanceId(),
  }),
  hew_semaphore_new: (host, args) => host.semaphores!.create(integer(args, 0)),
  hew_semaphore_clone: (host, args) => host.semaphores!.clone(arg(args, 0)),
  hew_semaphore_try_acquire: (host, args) =>
    int(host.semaphores!.tryAcquire(arg(args, 0)) ? 1n : 0n),
  hew_semaphore_count: (host, args) =>
    int(host.semaphores!.count(arg(args, 0))),
  hew_semaphore_release: (host, args) => {
    host.semaphores!.release(arg(args, 0));
    return UNIT;
  },
  hew_semaphore_free: (host, args) => {
    host.semaphores!.close(arg(args, 0));
    return UNIT;
  },
  hew_actor_demonitor: (host, args) => {
    host.demonitor!(integer(args, 0));
    return UNIT;
  },
  hew_path_separator: () => str("/"),
  hew_stdin_unread: (host, args) => {
    host.unreadStdin(
      Uint8Array.from(vectorItems(vec(args, 0)), (item) =>
        Number(integer([item], 0)),
      ),
    );
    return UNIT;
  },
  hew_calendar_format: {
    kind: "ordinary",
    bridge: "calendarBridge",
    shim: (host, args, _variant, shape) =>
      executeCalendar(host.calendarBridge, "hew_calendar_format", args, shape),
  },

  hew_calendar_format_iso8601: {
    kind: "ordinary",
    bridge: "calendarBridge",
    shim: (host, args, _variant, shape) =>
      executeCalendar(
        host.calendarBridge,
        "hew_calendar_format_iso8601",
        args,
        shape,
      ),
  },
  hew_calendar_parse: {
    kind: "ordinary",
    bridge: "calendarBridge",
    shim: (host, args, _variant, shape) =>
      executeCalendar(host.calendarBridge, "hew_calendar_parse", args, shape),
  },

  hew_calendar_parse_iso8601: {
    kind: "ordinary",
    bridge: "calendarBridge",
    shim: (host, args, _variant, shape) =>
      executeCalendar(
        host.calendarBridge,
        "hew_calendar_parse_iso8601",
        args,
        shape,
      ),
  },
  hew_calendar_components: {
    kind: "ordinary",
    bridge: "calendarBridge",
    shim: (host, args, _variant, shape) =>
      executeCalendar(
        host.calendarBridge,
        "hew_calendar_components",
        args,
        shape,
      ),
  },
  hew_calendar_from_parts: {
    kind: "ordinary",
    bridge: "calendarBridge",
    shim: (host, args, _variant, shape) =>
      executeCalendar(
        host.calendarBridge,
        "hew_calendar_from_parts",
        args,
        shape,
      ),
  },

  hew_env_get: (host, args) => str(host.env.get(text(args, 0)) ?? ""),
  hew_env_has: (host, args) => {
    const name = text(args, 0);
    return int(validEnvName(name) && host.env.has(name) ? 1n : 0n);
  },
  hew_env_set: (host, args) => {
    const name = text(args, 0);
    const value = text(args, 1);
    if (!validEnvName(name)) return int(-1n);
    if (value.includes("\0")) return int(-2n);
    host.env.set(name, value);
    return int(0n);
  },
  hew_env_remove: (host, args) => {
    const name = text(args, 0);
    if (!validEnvName(name)) return int(-1n);
    host.env.delete(name);
    return int(0n);
  },
  hew_cwd: (host) => {
    host.setFileError(null);
    return str("/");
  },
  hew_path_absolute: (_, args) => {
    const path = text(args, 0);
    if (!path || path.includes("\0")) return str("");
    // Resolve against the guest cwd. A lexical absolute path preserves ..
    // and grants no permission to open the corresponding file.
    const parts = path.split("/").filter((part) => part && part !== ".");
    return str(
      "/" + parts.join("/") + (parts.length && path.endsWith("/") ? "/" : ""),
    );
  },
  hew_temp_dir: (host) => {
    const path = host.env.get("TMPDIR") || "/tmp";
    let end = path.length;
    while (end > 1 && path[end - 1] === "/") end--;
    return str(path.slice(0, end));
  },
  hew_home_dir: (host) =>
    str(host.env.get("HOME") ?? host.env.get("USERPROFILE") ?? ""),
  hew_args_count: (host) => int(BigInt(host.argv.length)),
  // A native null managed string is canonical empty. Each result owns fresh
  // string storage; releasing it cannot change the host's supplied arguments.
  hew_args_get: (host, args) => str(host.argv[index(args, 0)] ?? ""),
  hew_actor_timer_cancel: (_host, args) => {
    const timer = arg(args, 0);
    if (timer.kind !== "timer" || timer.closed)
      throw new Error("invalid timer handle");
    timer.cancel();
    return UNIT;
  },
  hew_actor_timer_release: (_host, args) => {
    const timer = arg(args, 0);
    if (timer.kind !== "timer" || timer.closed)
      throw new Error("invalid timer handle");
    timer.closed = true;
    return UNIT;
  },
  hew_bytes_find_byte_in: (_host, args) => {
    const items = vectorItems(vec(args, 0));
    const target = integer(args, 1);
    const len = items.length;
    const lo = Math.max(0, Math.min(len, Number(integer(args, 2))));
    const hi = Math.max(0, Math.min(len, Number(integer(args, 3))));
    for (let i = lo; i < hi; i++) {
      if (integer([items[i]!], 0) === target) {
        return int(BigInt(i));
      }
    }
    return int(-1n);
  },
  hew_stream_channel: (host, args) => host.newPipe!(Number(integer(args, 0))),
  hew_stream_pair_is_valid: () => ({ kind: "bool", value: true }),
  hew_stream_pair_free: (host, args) => {
    host.pipes!.freePair(arg(args, 0));
    return UNIT;
  },
  hew_stream_last_error: (host) => host.fileError("LastError"),
  hew_errno_message: (_, args) => {
    const code = Number(integer(args, 0));
    if (code <= 0) return str("");
    const messages: Record<number, string> = {
      1: "operation not permitted",
      2: "no such file or directory",
      4: "interrupted system call",
      5: "input/output error",
      9: "bad file descriptor",
      11: "resource temporarily unavailable",
      12: "cannot allocate memory",
      13: "permission denied",
      17: "file exists",
      20: "not a directory",
      21: "is a directory",
      22: "invalid argument",
      28: "no space left on device",
      32: "broken pipe",
      36: "file name too long",
      39: "directory not empty",
      98: "address already in use",
      99: "cannot assign requested address",
      104: "connection reset by peer",
      110: "connection timed out",
      111: "connection refused",
    };
    return str(messages[code] ?? `OS error ${code}`);
  },
  hew_io_write: (host, args) => checkedWrite(host, text(args, 0), false),
  hew_io_write_err: (host, args) => checkedWrite(host, text(args, 0), true),

  hew_regex_new: bridged("regexBridge", (host, args) => {
    const value = arg(args, 0);
    const source =
      value.kind === "i64"
        ? (host.regexPatterns[Number(value.value)] ?? "")
        : text(args, 0);
    const handle = host.regexBridge!(source, true);
    if (handle.isValid()) return host.ownRegex(source, handle);
    handle.free();
    return UNIT;
  }),
  hew_regex_clone: bridged("regexBridge", (host, args) => {
    const value = arg(args, 0);
    return value.kind === "regex"
      ? host.ownRegex(value.source, value.handle.cloneHandle())
      : UNIT;
  }),
  hew_regex_free: bridged("regexBridge", (host, args) => {
    const handle = regexHandle(args);
    if (handle) host.freeRegex(handle);
    return UNIT;
  }),
  hew_regex_is_valid: bridged("regexBridge", (_host, args) =>
    bool(regexHandle(args)?.isValid() ?? false),
  ),
  hew_regex_is_match: bridged("regexBridge", (_host, args) =>
    bool(regexHandle(args)?.isMatch(text(args, 1)) ?? false),
  ),
  hew_regex_find: bridged("regexBridge", (_host, args) =>
    str(regexHandle(args)?.find(text(args, 1)) ?? ""),
  ),
  hew_regex_find_all: bridged("regexBridge", (_host, args) =>
    stringVector(regexHandle(args)?.findAll(text(args, 1)) ?? []),
  ),
  hew_regex_capture_index_one: bridged("regexBridge", (_host, args) =>
    regexCapture(regexHandle(args)?.capture(text(args, 1), integer(args, 2))),
  ),
  hew_regex_capture_name_one: bridged("regexBridge", (_host, args) =>
    regexCapture(regexHandle(args)?.captureNamed(text(args, 1), text(args, 2))),
  ),
  hew_regex_captures_flat: bridged("regexBridge", (_host, args) =>
    stringVector(regexHandle(args)?.captures(text(args, 1)) ?? []),
  ),
  hew_regex_find_all_submatch_flat: bridged("regexBridge", (_host, args) =>
    stringVector(regexHandle(args)?.findAllSubmatch(text(args, 1)) ?? []),
  ),
  hew_regex_capture_width: bridged("regexBridge", (_host, args) =>
    int(BigInt(regexHandle(args)?.captureWidth() ?? 0)),
  ),
  hew_regex_replace: bridged("regexBridge", (_host, args) =>
    str(regexHandle(args)?.replace(text(args, 1), text(args, 2)) ?? ""),
  ),
  hew_observe_read_u64: observeReadU64,
  hew_observe_scrape: observeScrape,
  hew_observe_series: observeSeries,
  hew_observe_barrier: observeBarrier,
  hew_test_driver_active: () => bool(true),
  hew_test_seed: (host) => int(host.driverSeed),
  hew_random_seed: (host, args) => {
    host.prng = seededMt(integer(args, 0));
    return UNIT;
  },
  hew_random_random: (host) => num(host.prng.random()),
  hew_random_randint: (host, args) => {
    const low = integer(args, 0);
    const high = integer(args, 1);
    return int(high <= low ? low : low + host.prng.randbelow(high - low));
  },
  hew_markdown_to_html: markdownRenderer(false),
  hew_markdown_to_html_safe: markdownRenderer(true),
  hew_uuid_v4: { kind: "ordinary", live: "entropy", shim: () => str(uuid(4)) },
  hew_uuid_v7: { kind: "ordinary", live: "both", shim: () => str(uuid(7)) },
  hew_random_bytes_hew: {
    kind: "ordinary",
    live: "entropy",
    shim: (host, args) => {
      const size = integer(args, 0);
      const errors = host.errors();
      errors.randomError = size < 0n ? 1 : size > 16777216n ? 2 : 0;
      let bytes: ArrayLike<number> = [];
      if (!errors.randomError) {
        try {
          bytes = entropy(Number(size));
        } catch {
          errors.randomError = 3;
        }
      }
      return bytesValue(bytes);
    },
  },
  hew_random_last_error_code: (host) =>
    int(BigInt(host.errors().randomError ?? 0)),
  hew_password_hash: auth("hew_password_hash", "entropy"),
  hew_password_hash_custom: auth("hew_password_hash_custom", "entropy"),
  hew_password_verify: auth("hew_password_verify"),
  hew_password_last_error_kind: (host) =>
    int(BigInt(host.errors().passwordErrorKind ?? 0)),
  hew_password_last_error: (host) =>
    str(host.errors().passwordErrorDetail ?? ""),
  hew_jwt_encode_hew: auth("hew_jwt_encode_hew"),
  hew_jwt_decode_hew: auth("hew_jwt_decode_hew", "clock"),
  hew_jwt_decode_with_policy_hew: auth(
    "hew_jwt_decode_with_policy_hew",
    "clock",
  ),
  hew_jwt_decode_insecure: auth("hew_jwt_decode_insecure"),
  hew_jwt_validate: auth("hew_jwt_validate", "clock"),
  hew_jwt_validate_with_policy: auth("hew_jwt_validate_with_policy", "clock"),
  hew_jwt_last_error_code: (host) => int(BigInt(host.errors().jwtError ?? 0)),
  hew_jwt_last_error: (host) => str(host.errors().jwtErrorDetail ?? ""),
  hew_sha256_hew: bridged("cryptoBridge", (host, args) =>
    executeShaDigest(host.cryptoBridge, "sha256", args),
  ),
  hew_sha384_hew: bridged("cryptoBridge", (host, args) =>
    executeShaDigest(host.cryptoBridge, "sha384", args),
  ),
  hew_sha512_hew: bridged("cryptoBridge", (host, args) =>
    executeShaDigest(host.cryptoBridge, "sha512", args),
  ),
  hew_hmac_sha256_hew: bridged("cryptoBridge", (host, args) =>
    executeHmacSha256(host.cryptoBridge, args),
  ),
  hew_constant_time_eq_hew: bridged("cryptoBridge", (host, args) =>
    executeConstantTimeEq(host.cryptoBridge, args),
  ),
  hew_proto_msg_new: bridged("protobufBridge", (host) =>
    int(host.messages.retain(host.protobufBridge!())),
  ),
  hew_proto_msg_get_string: bridged("protobufBridge", (host, args) =>
    str(
      host.messages.get(integer(args, 0))?.string(Number(integer(args, 1))) ??
        "",
    ),
  ),
  hew_proto_msg_get_varint: bridged("protobufBridge", (host, args) => {
    const fallback = integer(args, 2);
    return int(
      host.messages
        .get(integer(args, 0))
        ?.varint(Number(integer(args, 1)), fallback) ?? fallback,
    );
  }),
  hew_proto_msg_has_field: bridged("protobufBridge", (host, args) =>
    int(
      host.messages.get(integer(args, 0))?.has(Number(integer(args, 1)))
        ? 1n
        : 0n,
    ),
  ),
  hew_proto_msg_free: bridged("protobufBridge", (host, args) => {
    const message = protoMessage(host, args);
    if (message) releaseForeign(message);
    host.messages.close(integer(args, 0));
    return UNIT;
  }),
  hew_xml_parse: bridged("xmlBridge", (host, args) =>
    int(host.xml.parse(host.xmlBridge!, text(args, 0))),
  ),
  hew_xml_last_error: bridged("xmlBridge", (host) => str(host.xml.lastError)),
  hew_xml_to_string: bridged("xmlBridge", (host, args) =>
    str(host.xml.get(integer(args, 0))?.serialize() ?? ""),
  ),
  hew_xml_get_tag: bridged("xmlBridge", (host, args) =>
    str(host.xml.get(integer(args, 0))?.tag() ?? ""),
  ),
  hew_xml_get_attribute: bridged("xmlBridge", (host, args) =>
    str(host.xml.get(integer(args, 0))?.attribute(text(args, 1)) ?? ""),
  ),
  hew_xml_children_count: bridged("xmlBridge", (host, args) =>
    int(BigInt(host.xml.get(integer(args, 0))?.childCount() ?? 0)),
  ),
  hew_xml_get_child: bridged("xmlBridge", (host, args) =>
    int(host.xml.child(integer(args, 0), Number(integer(args, 1)))),
  ),
  hew_xml_get_text: bridged("xmlBridge", (host, args) =>
    str(host.xml.get(integer(args, 0))?.text() ?? ""),
  ),
  hew_xml_is_element: bridged("xmlBridge", (host, args) => {
    const node = host.xml.get(integer(args, 0));
    return int(node ? BigInt(node.isElement()) : -1n);
  }),
  hew_xml_free: bridged("xmlBridge", (host, args) => {
    host.xml.close(integer(args, 0));
    return UNIT;
  }),
  hew_url_parse: bridged("urlBridge", (host, args) =>
    host.urls!.parse(host.urlBridge, args),
  ),
  hew_url_last_error: bridged("urlBridge", (host) =>
    host.urls!.lastErrorValue(),
  ),
  hew_url_is_valid: bridged("urlBridge", (host, args) =>
    host.urls!.isValid(args),
  ),
  hew_url_scheme: bridged("urlBridge", (host, args) =>
    host.urls!.component(args, "scheme"),
  ),
  hew_url_host: bridged("urlBridge", (host, args) =>
    host.urls!.component(args, "host"),
  ),
  hew_url_port: bridged("urlBridge", (host, args) => host.urls!.port(args)),
  hew_url_path: bridged("urlBridge", (host, args) =>
    host.urls!.component(args, "path"),
  ),
  hew_url_query: bridged("urlBridge", (host, args) =>
    host.urls!.component(args, "query"),
  ),
  hew_url_fragment: bridged("urlBridge", (host, args) =>
    host.urls!.component(args, "fragment"),
  ),
  hew_url_to_string: bridged("urlBridge", (host, args) =>
    host.urls!.component(args, "href"),
  ),
  hew_url_join: bridged("urlBridge", (host, args) =>
    host.urls!.join(host.urlBridge, args),
  ),
  hew_url_free: bridged("urlBridge", (host, args) => host.urls!.free(args)),
};

export function decodeUtf8Checked(
  value: VmValue,
): { value: string } | { validUpTo: number; errorLen: number | null } {
  if (value.kind !== "vector") throw new TypeError("UTF-8 input must be bytes");
  const bytes = Uint8Array.from(
    vectorItems(value).map((item) => Number(integer([item], 0))),
  );
  let at = 0;
  while (at < bytes.length) {
    const first = bytes[at]!;
    if (first < 128) {
      at++;
      continue;
    }
    const width =
      first >= 194 && first <= 223
        ? 2
        : first >= 224 && first <= 239
          ? 3
          : first >= 240 && first <= 244
            ? 4
            : 0;
    if (width === 0) return { validUpTo: at, errorLen: 1 };
    for (let offset = 1; offset < width; offset++) {
      if (at + offset >= bytes.length) return { validUpTo: at, errorLen: null };
      const next = bytes[at + offset]!;
      const lower =
        offset === 1 && first === 224
          ? 160
          : offset === 1 && first === 240
            ? 144
            : 128;
      const upper =
        offset === 1 && first === 237
          ? 159
          : offset === 1 && first === 244
            ? 143
            : 191;
      if (next < lower || next > upper)
        return { validUpTo: at, errorLen: offset };
    }
    at += width;
  }
  return { value: new TextDecoder("utf-8", { ignoreBOM: true }).decode(bytes) };
}

/// `bytes` is a vector of byte values, so decoding walks its items.
function decodeUtf8(value: VmValue): string {
  if (value.kind === "string") {
    return value.value;
  }
  if (value.kind !== "vector") {
    return renderStdout(value);
  }
  return new TextDecoder().decode(
    Uint8Array.from(
      vectorItems(value).map((item) =>
        item.kind === "i64" ? Number(item.value) : 0,
      ),
    ),
  );
}

function regexHandle(args: VmValue[]): CompiledRegex | undefined {
  const value = arg(args, 0);
  return value.kind === "regex" ? value.handle : undefined;
}

function compareStrings(_host: ShimHost, args: VmValue[]): VmValue {
  return int(BigInt(compareUtf8(text(args, 0), text(args, 1))));
}

function stringVector(items: string[]): VmValue {
  return { kind: "vector", elementType: "string", items: items.map(str) };
}

function regexCapture(capture: string | undefined): VmValue {
  return stringVector(capture === undefined ? [] : [capture]);
}

function regexGroup(args: VmValue[]): [number, number] | undefined {
  const ranges = vec(args, 0);
  const first = Number(integer(args, 1)) * 2;
  if (first < 0 || first + 1 >= vectorLength(ranges)) return undefined;
  const start = vectorElement(ranges, first),
    end = vectorElement(ranges, first + 1);
  return start?.kind === "i64" && end?.kind === "i64" && start.value >= 0n
    ? [Number(start.value), Number(end.value)]
    : undefined;
}

// ── operand helpers ─────────────────────────────────────────────────────────

function arg(args: VmValue[], at: number): VmValue {
  return args[at] ?? UNIT;
}

function indexed(
  args: VmValue[],
  at: number,
): Extract<VmValue, { kind: "string" }> {
  const value = arg(args, at);
  if (value.kind !== "string")
    throw new TypeError(
      `runtime call expected a string operand, got ${value.kind}`,
    );
  return value;
}

/** Append a scalar segment, rendered as its `to_string` renders it. */
function appendRendered(args: VmValue[]): VmValue {
  const rendered = stringValue(renderStdout(arg(args, 1)));
  try {
    return indexed(args, 0).append(rendered);
  } finally {
    rendered.release();
  }
}

function validEnvName(name: string): boolean {
  return name !== "" && !name.includes("=") && !name.includes("\0");
}

function text(args: VmValue[], at: number): string {
  const value = arg(args, at);
  return value.kind === "string" ? value.value : renderStdout(value);
}

function real(args: VmValue[], at: number): number {
  const value = arg(args, at);
  return value.kind === "f64" ? value.value : Number(integer(args, at));
}

function num(value: number): VmValue {
  return { kind: "f64", value };
}

function integer(args: VmValue[], at: number): bigint {
  const value = arg(args, at);
  return value.kind === "i64" ? value.value : 0n;
}

function index(args: VmValue[], at: number): number {
  return Number(integer(args, at));
}

function vec(
  args: VmValue[],
  at: number,
): Extract<VmValue, { kind: "vector" }> {
  const value = arg(args, at);
  if (value.kind !== "vector") {
    throw new TypeError(
      `runtime call expected a vector operand, got ${value.kind}`,
    );
  }
  return value;
}

function comparable(value: VmValue): string {
  return `${value.kind}:${renderStdout(value)}`;
}

function str(value: string): VmValue {
  return stringValue(value);
}

function bool(value: boolean): VmValue {
  return { kind: "bool", value };
}

function int(value: bigint): VmValue {
  return { kind: "i64", value };
}

function errnoKindShim(raw: bigint): VmValue {
  const errno = Number(BigInt.asIntN(32, raw));
  switch (errno) {
    case 2:
      return int(1n);
    case 13:
      return int(2n);
    case 17:
    case 183:
      return int(3n);
    case 110:
    case 60:
    case 10060:
      return int(4n);
    case 125:
    case 89:
    case 85:
    case 995:
    case 10103:
      return int(7n);
    case 111:
    case 61:
    case 10061:
      return int(8n);
    case 98:
    case 48:
    case 10048:
      return int(9n);
    case 99:
    case 49:
    case 10049:
      return int(10n);
    default:
      return int(0n);
  }
}

function checkedChar(
  host: ShimHost,
  args: VmValue[],
  shape: VariantShape | null,
): VmValue {
  if (!shape) throw new TypeError("try_to_char requires its Option shape");
  const value = integer(args, 0);
  return value < 0n ||
    value > 0x10ffffn ||
    (value >= 0xd800n && value <= 0xdfffn)
    ? host.enumValue(shape, "OptionNone", [])
    : host.enumValue(shape, "OptionSome", [
        charValue(String.fromCodePoint(Number(value))),
      ]);
}

function stringRangeBounds(
  args: VmValue[],
): [IndexedString, number, number] | undefined {
  const value = indexed(args, 0);
  const inclusive = arg(args, 3);
  const openEnd = arg(args, 4);
  if (inclusive.kind !== "bool" || openEnd.kind !== "bool")
    throw new TypeError("string range flags must be bool");
  const start = integer(args, 1);
  const last = openEnd.value ? BigInt(value.scalarLength) : integer(args, 2);
  // `0..=-1` names a character before the text, so it is not an empty range.
  if (last < 0n) return undefined;
  const end = last + (inclusive.value && !openEnd.value ? 1n : 0n);
  if (start < 0n || end < start || end > BigInt(value.scalarLength))
    return undefined;
  return [value, Number(start), Number(end)];
}

function stringRangeTest(args: VmValue[], whole: boolean): VmValue {
  const bounds = stringRangeBounds(args);
  if (bounds !== undefined) {
    const [value, start, end] = bounds;
    const matched = value.sliceMatches(start, end, indexed(args, 5), whole);
    if (matched !== undefined) return bool(matched);
  }
  throw new ShimFault("vector_bounds", "string range out of bounds");
}

function stringRange(args: VmValue[]): VmValue | undefined {
  const bounds = stringRangeBounds(args);
  if (bounds === undefined) return undefined;
  const [value, start, end] = bounds;
  return value.slice(start, end);
}
