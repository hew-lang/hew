import { RuntimeObservation } from "./observe.js";
import {
  BrowserDirectories,
  BROWSER_IO_KIND,
  errorOf as browserIoError,
  isFileAcquisition,
  type BrowserIoError,
  type BrowserIoResult,
  type DirectoryOperation,
} from "./browser-directory.js";
import { wallTimeMillis } from "./crypto.js";
import {
  chargeAllocation,
  DEFAULT_ALLOCATION_BUDGET,
  ELEMENT_BYTES,
  meterAllocations,
} from "../allocation.js";
import type { EncodingFormat } from "./encoding-values.js";
import { encodingStorage, releaseEncoding } from "./encoding-storage.js";
/// The `hew.sandbox.bytecode.v1` executor.
///
/// The package is a projection of verified ownership SIR, so this executor
/// carries out the decisions it records and makes none of its own: it copies
/// where the package says `copy_value`, releases where it says `destroy_value`,
/// follows the `unwind` edge the package names, and takes the failure edge a
/// `checked.binary` names rather than trapping on its own.

import { executeCodec } from "./codecs.js";
import { UrlHandleTable } from "./url.js";
import { WasmOwners } from "./wasm-owners.js";
import { XmlHandles } from "./xml.js";
import {
  actorIdentical,
  ActorRegistry,
  type ActorHandle,
} from "./actor-identity.js";
import { ActorTurns, type TurnContext } from "./actor-waits.js";
import { TraceBuilder, runtimeFailure } from "../trace.js";
import type {
  CompiledRegex,
  JsonValue,
  ReplayConfig,
  RunOptions,
  RuntimeFailure,
  RuntimeStatus,
  SandboxTrace,
  TrapKind,
} from "../types.js";
import {
  charValue,
  UNIT,
  cloneValue,
  cloneItems,
  FailedCopy,
  storeBits,
  compareUtf8,
  dynamicValue,
  mutableDynamic,
  releaseDynamic,
  type VmDyn,
  releaseVector,
  releaseMap,
  occupiedSlots,
  bytesValue,
  vectorStorage,
  vectorItems,
  literalValue,
  stringValue,
  toJsonValue,
  type VmValue,
  type DeliveryContext,
  type RcOwner,
} from "../values.js";
import { DEFAULT_RELEASE_ORDER } from "./instructions.generated.js";
import type {
  CoalesceEquality,
  ReleaseDirection,
  SendPolicy,
  SupervisedRole,
} from "./instructions.generated.js";
import type {
  ActorShape,
  SupervisorShape,
  ActorProtocol,
  RequestShapes,
  BlockV1,
  BoundaryDecision,
  BoundaryOperand,
  CallResult,
  ClosureShape,
  Edge,
  FunctionV1,
  OpV1,
  PackageV1,
  TermV1,
  TrapName,
  ValueDef,
  VariantShape,
  RuntimeVariantRole,
} from "./package.js";
import {
  CRASH_ACTION_ROLE_BY_LEGACY_NAME,
  runtimeTag,
  staticOperations,
  type CrashActionRole,
} from "./package.js";
import { StructuralRenderer } from "./structural.js";
import { timestampBinary } from "./timestamp.js";
import {
  selectedValue,
  collectionOperation,
  sharedOperation,
  type ValueProgram,
} from "./value-operations.js";
import { isPipeHandle, Pipes, type FileSource } from "./pipes.js";
import { Semaphores, type Acquisition } from "./semaphores.js";
import { FrameScheduler } from "./scheduler.js";
import { DeterministicIds } from "../../scheduler/ids.js";
import { Mt19937 } from "./mt19937.js";
import { integerType, type IntegerType } from "./scalar-types.js";
import {
  FAILURE_TEXT_LIMIT,
  FAILURE_TRUNCATED_SUFFIX,
  HEW_FAILURE_KIND_BY_CODE,
  HEW_TRAP_CODES,
  type HewCrashKindRole as CrashKindRole,
  type HewTrapCode,
} from "./failure-limits.generated.js";
import {
  ShimFault,
  CODEC_REGISTRATION,
  decodeUtf8Checked,
  resolveExtern,
  resolveOffload,
  resolveRuntime,
  resolveSuspension,
  type ShimHost,
  type RuntimeShim,
} from "./shims.js";
import { AdmittedPackage } from "./validate.js";
import {
  HeapExceeded,
  ManagedBudget,
  ManagedLayouts,
  type ManagedLease,
  type ManagedRoot,
  type ManagedProjection,
} from "./managed-budget.js";
import type { CheckedPackage } from "../schema-validator.js";

const DEFAULT_STEP_BUDGET = 1_000_000;

/// A storage cell. Every SSA value and every place owns one; a loan refers to
/// one rather than holding a snapshot of its contents.
interface Cell {
  value: VmValue;
  valid: boolean;
  budget?: ManagedBudget;
  type?: number;
  lease?: ManagedLease;
}

/// Where a value id or a place currently lives. A projected loan is a
/// `(container, key)` reference, so writing through it is visible in the
/// container and a later `store.assign` is visible through the loan.
type Ref =
  | { kind: "cell"; cell: Cell }
  | { kind: "field"; parent: Ref; index: number }
  | { kind: "payload"; parent: Ref; index: number };

type Fault = (
  | {
      kind: "panic";
      message: string;
      assertion?: { operator: string; left: string; right: string };
      cancelled?: boolean;
      deadline?: boolean;
      handlerFailed?: boolean;
      timerOverdue?: boolean;
      waitCycle?: boolean;
      actorSendFailed?: boolean;
      linkedExit?: boolean;
    }
  | { kind: "trap"; trap: TrapName; message?: string }
) & {
  stage?: number;
  primary?: Fault;
  secondary?: Fault[];
  reported?: boolean;
  taskOrigin?: boolean;
  /// The line that gives the role whose construction this fault ended.
  constructing?: string;
  site?: number;
  frames?: Array<{ function: string; repeat: number; site?: number }>;
};

type CallerStamp =
  | { kind: "Task" | "Timer" }
  | { kind: "Actor"; identity: bigint };

/// How a cut or a stall ends `main`.
const CANCELLED_MAIN: Fault = {
  kind: "panic",
  message: "main cancelled",
  cancelled: true,
};

/// Deepest activation a task may reach below its root before a call fails
/// with `StackOverflow`. HEW-SPEC-2026 §2.2 guarantees 10,000 frames. Twice
/// that matches what a native stack admits for small frames and leaves an
/// unbounded recursion failing well inside the default step budget.
const MAX_FRAME_DEPTH = 20_000;

/** Main and each of its forked tasks can progress independently. They
 * have distinct wait nodes but share the root identity in diagnostics. */
type WaitOwner = ActorInstance | { readonly identity: 0n };

interface FrameContext {
  incoming?: DeliveryContext;
  activeTrace?: DeliveryContext["trace"];
  stage?: number;
  periodic?: boolean;
  /** Set when the context's first frame is activated. */
  turn?: TurnContext<WaitOwner>;
  activeFrame?: Activation;
  /** A forked task can charge an actor without executing its handler. */
  task?: boolean;
  retainsTransferableFrame?: boolean;
  fileError?: BrowserIoError | null;
  /** Absolute operation cap, independent of lexical cancellation. */
  ioDeadline?: bigint;
  jwtError?: number;
  jwtErrorDetail?: string;
  passwordErrorKind?: number;
  passwordErrorDetail?: string;
  randomError?: number;
  parked?: boolean;
  waitingOnTasks?: TaskEntry[];
  waitingOnPipe?: VmValue;
  rcOwner?: RcOwner | null;
  pollBudget?: { remaining: number };
  pollSuppression?: number;
  /** Runs a close, which a cancellation of its caller does not reach. */
  closing?: boolean;
  /** The context that last asked this generator for an item, and so the one
   * its body runs for. */
  consumer?: FrameContext;
  /** The generators that this context waits on for an item. */
  reading?: Set<GeneratorEntry>;
  /** Ready continuations inside one non-suspending Clone call. */
  copySteps?: Array<() => void>;
  /** The activation whose copy this Clone call makes, or for a callback inside
   * a Clone, the one that calls it. */
  copiedFor?: Activation;
  /// Constructs a replacement for a child whose supervisor already runs.
  restart?: boolean;
  /// The supervisor whose nested role this context's body constructs, and the
  /// latest supervisor the body made, which it returns.
  nestedRole?: {
    owner: SupervisorInstance;
    child: number;
    made?: SupervisorInstance;
  };
  /// The exact initial member whose evaluated keys this constructor saves.
  initialMember?: RoleState;
  pendingCancellation?: Fault;
  requestDeadline?: number;
  caller?: CallerStamp;
  reply?: boolean;
  id: string;
  actor: ActorInstance | null;
  cancel?: (fault?: Fault) => void;
  generator?: GeneratorEntry;
  returned(value: VmValue, released: () => void): void;
  failed(fault: Fault, handback?: VmValue | null): void;
}

interface GeneratorEntry {
  managedType?: number;
  id: string;
  frame: Activation;
  callable: VmValue;
  started: boolean;
  done: boolean;
  fault: Fault | null;
  resume?: () => void;
  receive?: (value: VmValue | null, fault: Fault | null) => void;
  closed: Array<(fault: Fault | null) => void>;
  /** Whether a read, a selection or a close runs the body now. The body of a
   * nested generator runs only while the one that reads it does. */
  driven: boolean;
  /** Whether the body waits, on more than an item that it can have at once. */
  waits: boolean;
  /** Whether the reader's own cancellation or deadline ended the body. */
  cut?: boolean;
  /** Continues a body whose wait ended while nothing ran it. */
  held?: () => void;
  /** Answers the `try_recv` that runs the body once the body waits. */
  trying?: () => void;
}

interface GeneratorStream {
  generator: GeneratorEntry;
  closed: boolean;
  pending: VmValue | null;
  receiving: boolean;
  observers: Set<() => void>;
  waiting?: (value: VmValue | null, fault: Fault | null) => void;
}

interface SenderOwner {
  sink: VmValue;
  encoder: VmValue;
  references: number;
  endpoints: number;
  busy: boolean;
  waiting: Set<() => void>;
}

interface SenderEndpoint {
  owner: SenderOwner;
  open: boolean;
}

interface ActorTimer {
  /// A one-shot holds work until its delivery. Periodic handlers omit this instant.
  dueAt?: number;
  cancel(): void;
}

interface DeliveryTimer extends ActorTimer {
  periodic?: boolean;
  started(): boolean;
  discarded(reason: "mailbox" | "admission"): void;
  /// Present only while this timer owns a delivery waiting for capacity.
  withdraw?: () => void;
}

interface ActorMessage {
  delivery: DeliveryContext;
  managedLease?: ManagedLease;
  timer?: DeliveryTimer;
  requestDeadline?: number;
  caller: CallerStamp;
  handler: ActorShape["handlers"][number];
  payload: VmValue[];
  reply: boolean;
  obligated: boolean;
  /// Set when its receiver's mailbox drops it unrun as that incarnation ends.
  unrun?: boolean;
  /// Effective role answer recorded synchronously when the mailbox drained.
  unrunRoleAnswer?: "Dead" | "Restarting";
  complete(
    value: VmValue | null,
    error: string | null,
    drained?: (fault: Fault | null) => void,
    envelope?: VmValue,
    actorFault?: Fault,
  ): void;
}

const CRASH_ACTION_ROLES = Object.values(CRASH_ACTION_ROLE_BY_LEGACY_NAME);

type NotificationTargetPayload =
  | { kind: "local"; serial: bigint }
  | { kind: "role"; roleId: bigint };

type SystemMessage =
  | {
      kind: "exit";
      target: NotificationTargetPayload;
      fault: Fault;
      crashKind: CrashKindRole;
      /** The role the receiver linked through, so `unlink` can match it. */
      linkedRole: bigint | undefined;
    }
  | {
      kind: "down";
      monitorId: bigint;
      target: NotificationTargetPayload;
      reason: "Stopped" | "Terminated" | "Crashed";
      crashKind: CrashKindRole;
    };

/** A handler's actual reply envelope and the handler whose descriptor types it. */
interface DeliveredReply {
  value: VmValue;
  handler: ActorShape["handlers"][number];
}

/// What a parked turn waits on, when its suspension names it.
type TurnWait =
  | { kind: "sleep"; wakesAtMs: number }
  | { kind: "reply" | "stream" | "io" | "task" };

interface ActorStream {
  reader: WaitOwner;
  target?: ActorInstance;
  reading: boolean;
  acknowledged: boolean;
  stage?: number;
  release?: () => void;
}

interface ActorInstance {
  stream?: ActorStream;
  readonly handle: ActorHandle;
  budget?: ManagedBudget;
  stateLease?: ManagedLease;
  /** Native encoding error slots follow actor identity across handler turns. */
  encodingErrors?: Partial<Record<EncodingFormat, string>>;
  rcOwner: RcOwner;
  identity: bigint;
  id: string;
  layout: ActorShape;
  state: VmValue;
  mailbox: ActorMessage[];
  sysMailbox: SystemMessage[];
  /** Linked actor ids, with the role each link was made through, if any. */
  links: Map<string, bigint | undefined>;
  monitors: Array<{ refId: bigint; watcherId: string }>;
  endOutcome?: {
    reason: "Stopped" | "Terminated" | "Crashed";
    crashKind: CrashKindRole;
    fault: Fault | null;
  };
  timers: Set<ActorTimer>;
  disposals: VmValue[];
  disposalLeases: ManagedLease[];
  // Queue length is the occupied count. VM admission is synchronous from
  // the capacity check through publication. Only callers own waiter credits.
  admission: {
    capacity: number | null;
    waiterLimit: number;
    callers: Map<() => void, FrameContext>;
    timers: Set<() => void>;
  };
  busy: boolean;
  constructing: boolean;
  /// Main may hand accepted work to an actor it finishes spawning after Close.
  /// Constructed by a supervisor's restart rather than by a running `spawn`.
  restarting: boolean;
  alive: boolean;
  completed: boolean;
  closing: boolean;
  terminating: boolean;
  drainingMailbox: boolean;
  mailboxDrained: Array<() => void>;
  closingFault: Fault | null;
  crashing: Fault | null;
  active: FrameContext | null;
  /// The handler whose turn `active` runs, for the end-of-program reports.
  turn: ActorShape["handlers"][number] | null;
  /// What its turn last parked on, for the end-of-program reports. Each park
  /// of its own turn or hook overwrites it, as the native suspension does.
  wait: TurnWait | null;
  terminalHook: FrameContext | null;
  /// Its hooks are done and its state is being released.
  releasing?: boolean;
  /// The resource close that release last parked in.
  terminalClose?: FrameContext;
  /// Not even termination could end it: what its cleanup waits for cannot
  /// arrive, and the stop order goes on without it.
  leftBehind?: boolean;
  closed: Array<() => void>;
  supervisor?: { owner: SupervisorInstance; child: number };
  /// Why a supervisor stops this incarnation, recorded as it asks: the group
  /// restart that stops it, or the supervisor whose stop takes it.
  stopOrigin?: { group: GroupStop | null; supervisor: SupervisorInstance };
  /// The outermost supervisor whose end has begun above this incarnation: it
  /// takes calls and sends only from inside that tree (spec 5.10.3, rule 2).
  closedOutside?: SupervisorInstance;
}

/// The roles one group restart takes. Each incarnation it stops shares it, as
/// does each nested supervisor it stops, for the actors that one stops in
/// turn. None of those roles returns before every one of those stops
/// finishes, so a stopping turn that waits for one of them waits on its own
/// stop (matching native).
interface GroupStop {
  owner: SupervisorInstance;
  roles: Set<number>;
}

type StartKeys = Extract<VmValue, { kind: "start_keys" }>;

interface ChildDeclaration {
  index: number;
  spec: SupervisorShape["children"][number];
  maximum: number | null;
  initial: number;
  reserved: number;
  nextMember: number;
  members: Set<number>;
  backoff: { initial: bigint; maximum: bigint } | null;
  stopBound: number | null;
}

interface SupervisorInstance {
  id: string;
  /// Its own actor's number in reports; 0 until its children have started.
  identity: bigint;
  layout: SupervisorShape;
  config: VmValue[];
  children: Map<number, VmValue>;
  declarations: ChildDeclaration[];
  nextRole: number;
  pendingStarts: Set<() => void>;
  alive: boolean;
  terminating: boolean;
  teardownChild: VmValue | null;
  /// Leave the child its teardown waits on behind and stop the next one.
  teardownLeave?: () => void;
  /// A child was left behind: the tree never finishes its stop.
  leftChild?: boolean;
  /// Its stop went past every child and left one behind.
  leftBehind?: boolean;
  maxRestarts: bigint;
  windowNs: bigint;
  restartTimes: bigint[];
  restartDelays: Map<number, { delay: bigint; publishedAt: bigint | null }>;
  /// The children whose restart waits on its backoff, with the faults it
  /// would recover and the roles it stopped with that child and has not
  /// started again.
  restartTimers: Map<
    number,
    { cancel: () => void; debts: number[]; unstarted: number[] }
  >;
  recovering: Set<number>;
  /// One role state per slot, written only by `rule` (spec 5.10.1).
  book: Record<number, RoleState>;
  /// The ruling of this supervisor's own end, once it began: `Gone`, or
  /// `Restarting` when its parent brings it back.
  ending: Ruling | null;
  /// The faults a restart under way would recover. The first start is one too.
  restarting: number[] | null;
  /// While a group restart is still stopping its siblings, adds another
  /// crash's roles and faults to it, as natively.
  joinRestart: ((child: number, debts: number[]) => void) | null;
  /// The roles the restart under way has yet to bring back.
  returning: Set<number>;
  /// The roles a group restart still stopping its siblings has taken.
  groupRoles: Set<number> | null;
  constructor: FrameContext | null;
  /// The init frames of member starts under way beside `constructor`.
  memberStarts: Set<FrameContext>;
  /// Member starts that have not finished: in `init` or awaiting publication.
  startsUnderway: number;
  /// Its children's stop has begun, once every construction ended.
  stopSettled?: boolean;
  /// Failures already charged that wait for the construction under way.
  pendingRestarts: PendingRestart[];
  spent: Set<number>;
  /// The last incarnation seen crashing in each slot, which a later crash in
  /// that slot reports it was restarted from.
  crashedIncarnations: Map<number, bigint>;
  completed: boolean;
  /// How its end began, as `stopped` answers it: a stop, a forced end, or
  /// the crash of giving up.
  endReason?: "Stopped" | "Terminated" | "Crashed";
  supervisor?: { owner: SupervisorInstance; child: number };
  /// The nested role it was made for, known before its children start.
  madeFor?: { owner: SupervisorInstance; child: number };
  /// The context that spawned it, which can be a nested role's body whose
  /// supervisor is still to adopt it.
  spawnedBy: FrameContext;
  closed: Array<() => void>;
  /// The parent's group restart this supervisor's stop belongs to.
  groupStop?: GroupStop;
  /// The fault whose ruling answers this subtree once it stops by
  /// escalating, or by a parent's group restart that brings it back.
  handedTo?: number;
  /// A stop of this top-level supervisor waiting for the restart it met.
  stopHeld?: boolean;
  /// The program's end cancelled the restart construction under way.
  endCut?: boolean;
}

interface PendingRestart {
  child: number;
  debts: number[];
  /// The incarnation that failed.
  incarnation: VmValue | null;
  /// The roles its interrupted group stopped and had not started again.
  unstarted: number[];
  /// Its delay has passed, and a stop still settles the role at once.
  fired: boolean;
  /// The restarts already made when the budget refused this one, which makes
  /// the supervisor give up.
  refused: number | null;
}

/// A request a role holds for the incarnation that returns.
interface HeldRequest {
  /// What decides whether the role returns: a stop, once one was asked for.
  rules: "stop" | "terminate";
  /// How the incarnation ends: a terminate escalates a stop.
  ends: "stop" | "terminate";
}

/// A role token's path: the slot `child` of the supervisor `ownerId` names,
/// which is itself a role token for a nested role.
interface RoleSlot {
  ownerId: string;
  child: number;
}

/// How a role stands (spec 5.10.1): it holds a running incarnation, it is on
/// its way back (restarting now or after a backoff delay), or it does not
/// come back.
type Ruling = "Live" | "Restarting" | "BackoffDelay" | "Gone";

/// Why an incarnation's end began: a graceful stop, or one of the cuts.
type EndCause = "stop" | "terminate" | "bound" | "ownStop" | "stall";

/// One declared role of a supervisor incarnation, as native `RoleState`.
interface RoleState {
  declaration: ChildDeclaration;
  serial: number;
  replay?: StartKeys;
  token?: ActorHandle;
  ruling: Ruling;
  /// Whether the restart kind brings the role back after a stopped or a
  /// terminated end.
  returnsAfter: readonly [boolean, boolean];
  /// The incarnation the slot holds.
  occupant: VmValue | null;
  /// The incarnation that last held the slot.
  last: VmValue | null;
  /// The end `stopped(role)` waits for: the most recent one that began.
  latest: VmValue | null;
  /// The supervisor last made for this nested role, also one still under
  /// construction. Its roles carry on from those of the one before it.
  below: SupervisorInstance | null;
  /// A role request waiting for the incarnation that returns.
  held: HeldRequest | null;
  /// Requests for roles below this nested one that wait for the supervisor
  /// that returns to it, by the slots that lead there.
  passed: Map<string, HeldRequest>;
  /// The cause of the requested end of the occupant; its ruling follows it.
  requested: EndCause | null;
  /// When it began to fail, which is when its restart counts, until that
  /// restart is charged.
  failedAt: bigint | null;
  /// The occupant's own fault, once ruled.
  fault: number | null;
  /// Faults that may take the role until each settles: its own and those of
  /// siblings its strategy takes (`taken`), or one below a nested role. One
  /// whose restart waits out a backoff delay (`delayed`) holds no stop.
  pending: Array<{ debt: number; taken: boolean; delayed?: boolean }>;
  /// Disarms the bound of the occupant's graceful stop, while it runs.
  stop: (() => void) | null;
}

/// What changes a role. Each is written at one site, as natively.
type RoleEvent =
  | { kind: "installed"; occupant: VmValue }
  | { kind: "endRequested"; target: VmValue; cause: EndCause; budget: boolean }
  | { kind: "faulted"; target: VmValue; debt: number; returns: boolean }
  | { kind: "marked"; debt: number; taken: boolean; delayed?: boolean }
  | { kind: "settled"; debt: number }
  | { kind: "delayed"; debt: number; delayed: boolean }
  | {
      kind: "ruled";
      outcome: "restart" | "BackoffDelay" | "declined";
    }
  | { kind: "requested"; request: HeldRequest; budget: boolean }
  | { kind: "vacated"; target: VmValue }
  | { kind: "bounded"; target: VmValue; cancel: () => void }
  | { kind: "endArrived" };

const returning = (ruling: Ruling): boolean =>
  ruling !== "Live" && ruling !== "Gone";

/// The ruling a request with `cause` gives the role.
function requestRuling(state: RoleState, cause: EndCause): Ruling {
  return state.returnsAfter[cause === "terminate" ? 1 : 0]
    ? "Restarting"
    : "Gone";
}

/// The role's own ruling: a pending fault makes a running role return.
function ownRuling(state: RoleState): Ruling {
  return state.ruling === "Live" && state.pending.length > 0
    ? "Restarting"
    : state.ruling;
}

/// Whether a nested role runs and every crash below it waits out a restart
/// delay, which holds no stop (spec 5.3).
function onlyDelaysBelow(state: RoleState): boolean {
  return (
    state.ruling === "Live" &&
    state.pending.every((mark) => !mark.taken && mark.delayed)
  );
}

/// The ruling a nested role passes down to the roles below it: a pending
/// fault that takes the nested role does, one below it does not.
function passesDown(state: RoleState): Ruling | null {
  if (state.ruling !== "Live") return state.ruling;
  return state.pending.some((mark) => mark.taken) ? "Restarting" : null;
}

/// `request` joined with one that already waits for the same role.
function joinRequests(
  request: HeldRequest,
  earlier: HeldRequest | null | undefined,
): HeldRequest {
  if (!earlier) return request;
  return {
    rules:
      request.rules === "stop" || earlier.rules === "stop"
        ? "stop"
        : "terminate",
    ends:
      request.ends === "terminate" || earlier.ends === "terminate"
        ? "terminate"
        : "stop",
  };
}

/// Hold `request` for the role `path` leads to.
function holdRequest(
  passed: RoleState["passed"],
  path: Array<number | string>,
  request: HeldRequest,
): void {
  const key = path.join();
  passed.set(key, joinRequests(request, passed.get(key)));
}

/// Whether the occupant's requested end is one its restart kind does not
/// bring back, so the supervisor declines its restart whatever ended it.
function declinedByRequest(state: RoleState): boolean {
  return (
    state.requested !== null &&
    requestRuling(state, state.requested) !== "Restarting"
  );
}

function sameValue(a: VmValue | null, b: VmValue | null): boolean {
  return (
    !!a && !!b && a.kind === b.kind && "id" in a && "id" in b && a.id === b.id
  );
}

interface TaskEntry {
  handles: Set<VmValue>;
  scopeAlive: boolean;
  budget?: ManagedBudget;
  managedReply?: VmValue;
  managedResult?: VmValue;
  managedType?: number;
  resultInitialized?: boolean;
  invocationPending?: boolean;
  frame?: Activation;
  turn?: TurnContext<WaitOwner>;
  callable?: VmValue;
  managedLease?: ManagedLease;
  taken?: boolean;
  /// The open scope that lists this child until it settles.
  group?: TaskGroup;
  id: string;
  done: boolean;
  finishing: boolean;
  value: VmValue;
  fault: Fault | null;
  actorError: string | null;
  actorFault?: Fault;
  actorTarget?: ActorInstance;
  cancel(): void;
  // Actor-call handles own admission and reply storage. Scoped task handles
  // leave their execution and any unclaimed result with the enclosing scope.
  close?: (done: (fault: Fault | null) => void) => void;
  completedAt: number;
  changed: Array<() => void>;
}

interface TaskGroup {
  expiresAt?: number;
  tasks: TaskEntry[];
  /// The frame whose scope this is, which releases discarded results.
  owner: Activation;
  /// Discarded results still being released, which the join waits for.
  settling: number;
  /// Faults from results released before the scope closed.
  cleanupFault: Fault | null;
  changed: Array<() => void>;
  deadline: Fault | null;
  joining: boolean;
  cancelTimer?: () => void;
}

interface Activation {
  accountActor: ActorInstance | null;
  rcOwner: RcOwner | null;
  context: FrameContext;
  fn: FunctionV1;
  /// The receiver an authored close, or a linear type's consuming method,
  /// finishes. Released by this frame, it releases its members instead of
  /// being closed or abandoned again. Passed on or stored in another value,
  /// it is an ordinary value with its own release.
  finishedReceiver?: object;
  block: BlockV1;
  opIndex: number;
  instruction?: OpV1 | TermV1;
  env: Map<number, Ref>;
  trivial: Set<number>;
  owned: Set<number>;
  managedTypes: Map<number, number>;
  managedInputs: ManagedLease[];
  managedCleanup: Set<{ roots: readonly ManagedRoot[]; lease: ManagedLease }>;
  managedChildren: Set<Activation>;
  scopes: Map<number, TaskGroup>;
  places: Map<number, Cell>;
  fault: Fault | null;
  /// Faults parked by the `enter_defer` boundaries this activation is inside,
  /// innermost last. A deferred body runs with its own fault state; its
  /// `finish_defer` restores the fault the boundary was entered with.
  parked: Array<Fault | null>;
  caller: Activation | null;
  /// A runtime callback's real Hew invoker, without a return/unwind edge.
  traceCaller?: Activation;
  /// Frames between this activation and its task's root, which is 0.
  depth: number;
  /// Where the caller binds this activation's return value.
  result: CallResult;
  normal: Edge | undefined;
  unwind: Edge | null;
  /// Where the caller binds the receiver a failing `var self` method hands
  /// back on the unwind edge.
  handback?: ValueDef | null;
  erasedHandback?: VmDyn;
  /// A consuming invocation of a borrowed closure body owns this receiver
  /// until both the body and its capture cleanup have completed.
  consumedCallable?: Extract<VmValue, { kind: "closure" }>;
}

class CloneFailure extends FailedCopy {
  constructor(readonly fault: Fault) {
    super("concrete Clone failed");
  }
}

/// Ends the run. The status is already recorded on the trace.
class Halt extends Error {
  constructor(readonly status: RuntimeStatus) {
    super(status);
  }
}

/// Page stdin travels as a replay input and is handed out one line per read at
/// run time, so a loop sees successive lines. A line keeps its terminator and
/// the unterminated tail is returned as it is, matching native
/// `hew_stdin_read_line`; `null` is end of input. Bytes the program returns
/// with `hew_stdin_unread` are read again first. They were recorded when first
/// read, so `fresh` leaves them out and the records still concatenate to the
/// input the program consumed.
class StdinReader {
  private bytes: Uint8Array;
  private offset = 0;
  private returned = 0;

  constructor(stdin: string) {
    this.bytes = new TextEncoder().encode(stdin);
  }

  static fromReplay(
    inputs: ReadonlyArray<{ kind: string; data: JsonValue }>,
  ): StdinReader {
    return new StdinReader(
      inputs
        .filter((input) => input.kind === "stdin")
        .map((input) => (typeof input.data === "string" ? input.data : ""))
        .join(""),
    );
  }

  readLine(): { line: Uint8Array; fresh: Uint8Array } | null {
    if (this.offset >= this.bytes.length) {
      return null;
    }
    const start = this.offset;
    const newline = this.bytes.indexOf(0x0a, start);
    this.offset = newline < 0 ? this.bytes.length : newline + 1;
    const line = this.bytes.slice(start, this.offset);
    const reread = Math.min(this.returned, line.length);
    this.returned -= reread;
    return { line, fresh: line.subarray(reread) };
  }

  unread(bytes: Uint8Array): void {
    const rest = this.bytes.subarray(this.offset);
    const joined = new Uint8Array(bytes.length + rest.length);
    joined.set(bytes);
    joined.set(rest, bytes.length);
    this.bytes = joined;
    this.offset = 0;
    this.returned += bytes.length;
  }
}

export async function runPackageV1(
  pkg: CheckedPackage,
  options: RunOptions = {},
  resultOnly?: { schedulerBudget?: number },
): Promise<SandboxTrace> {
  const fixtureId = options.fixtureId ?? "package";
  // As on WASI, the initial environment selects generator mode. A guest
  // cannot change this decision later with os.set_env or os.remove_env.
  const generator = Object.hasOwn(options.env ?? {}, "HEW_GENERATE_POLICY");
  if (generator) {
    const argv = [...(options.argv ?? ["main.hew"])];
    if (argv.length) argv[0] = "hew generate";
    // Generator paths require a native policy. A browser directory grant
    // cannot replace it.
    options = { ...options, argv, directoryRoots: undefined };
  }
  const live = options.live === true;
  const replay: ReplayConfig = {
    ...(live || options.replay?.replayable === false
      ? { replayable: false }
      : {}),
    seed: options.replay?.seed ?? 0,
    step_budget:
      options.stepBudget ?? options.replay?.step_budget ?? DEFAULT_STEP_BUDGET,
    virtual_clock:
      !generator && options.replay?.virtual_clock
        ? { ...options.replay.virtual_clock }
        : { epoch_ms: 0, tick_ms: 1, current_ms: 0 },
    inputs: [...(options.replay?.inputs ?? [])],
  };
  const trace = new TraceBuilder(
    pkg,
    fixtureId,
    options.traceId ?? `trace:${fixtureId}`,
    replay,
    options.sandboxVersion ?? "0.0.0-spec",
    resultOnly === undefined,
  );

  if (
    options.replay?.replayable === false ||
    (live &&
      (generator ||
        !resultOnly ||
        options.replay !== undefined ||
        Object.hasOwn(options.env ?? {}, "HEW_DETERMINISTIC")))
  ) {
    trace.reject({
      category: "not_implemented",
      code: "sandbox.host.live",
      capability: "live",
      message:
        "Live execution requires runForResult without replay, deterministic scheduling or generation.",
      span: null,
    });
    return trace.finish();
  }

  // Admission is a load-time decision: nothing runs when the package names a
  // capability the VM has no shim for.
  const admission = AdmittedPackage.load(pkg, options);
  if (!(admission instanceof AdmittedPackage)) {
    trace.reject(admission);
    return trace.finish();
  }

  const directoryRefusal = await BrowserDirectories.admission(
    options.directoryRoots,
  );
  if (directoryRefusal) {
    trace.reject({
      category: "not_implemented",
      code: "sandbox.host.directory",
      capability: "directoryRoots",
      message: directoryRefusal,
      span: null,
    });
    return trace.finish();
  }

  const vm = new ExecutorV1(
    admission,
    trace,
    StdinReader.fromReplay(replay.inputs),
    options.schedulerPolicy ?? "round_robin",
    options,
    generator,
    resultOnly?.schedulerBudget,
  );
  try {
    await vm.run().finally(() => meterAllocations(undefined));
  } catch (error) {
    if (!(error instanceof Halt)) {
      const message = error instanceof Error ? error.message : String(error);
      trace.fail(
        "runtime_failure",
        "runtime.failure",
        runtimeFailure(
          "internal_error",
          `sandbox internal error: ${message}`,
          "internal_error",
          null,
        ),
      );
    }
  }
  return trace.finish();
}

class ExecutorV1 {
  private readonly regexes = new Map<number, CompiledRegex>();
  private readonly regexHandles = new Set<CompiledRegex>();
  private encodingErrors: Partial<Record<EncodingFormat, string>> = {};
  private current: Activation;
  private readonly host: ShimHost;
  private readonly scheduler: FrameScheduler;
  private readonly ids: DeterministicIds;
  private readonly actors = new ActorRegistry<ActorInstance>();
  private readonly actorStreams = new WeakMap<object, ActorStream>();
  private readonly mainTurn = { identity: 0n } as const;
  private readonly turns = new ActorTurns<WaitOwner>(
    (context) =>
      (this.running && this.current.context.turn === context) ||
      this.scheduler.isReady(context.id),
    (actor) =>
      "stream" in actor &&
      actor.stream &&
      !actor.stream.reading &&
      !actor.stream.acknowledged
        ? actor.stream.reader
        : undefined,
  );
  private readonly supervisors = new Map<string, SupervisorInstance>();
  private readonly roles = new Map<string, RoleSlot>();
  /// Each parked `restarted` wait's check for a wait on its own stop.
  private readonly restartWaits: Array<() => void> = [];
  /// Role observers, each woken once after every role book write.
  private readonly roleWaiters = new Set<() => void>();
  /// The roles each open supervised fault marks, until it settles.
  private readonly faultMarks = new Map<
    number,
    Array<[SupervisorInstance, number]>
  >();
  private readonly pipes = new Pipes();
  private readonly generators = new Map<string, GeneratorEntry>();
  private readonly generatorStreams = new Map<string, GeneratorStream>();
  private readonly senderEndpoints = new Map<string, SenderEndpoint>();
  private readonly tasks = new Map<string, TaskEntry>();
  private completedTasks = 0;
  private actorIdentity = 0n;
  private spanIdentity = 0n;
  private arenaIdentity = 0n;
  private nextObservationId = 0n;
  private readonly monitorByRef = new Map<bigint, string>();
  private readonly roleObservationIds = new Map<string, bigint>();
  private nextRoleObservationId = 0n;
  /// The unrecovered faults, each with the supervised role that raised it,
  /// and whether a ruling has settled it.
  private readonly faultDebts = new Map<
    number,
    {
      /// The actor that crashed is `#[background]`.
      background: boolean;
      path: string | null;
      fault: Fault;
      chain: SupervisorInstance[];
      settled?: boolean;
    }
  >();
  /// Faults waiting on the fault that answers their subtree: joined -> into.
  private readonly joinedFaults = new Map<number, number>();
  private nextFaultDebt = 0;
  private readonly consumedResources = new WeakSet<object>();
  private running = false;
  /// What the current operation's copy has built so far, which counts against
  /// the heap while later authored clones run. The next operation lets it go.
  private building: ManagedLease[] = [];
  private readonly root: FrameContext;
  private rootComplete = false;
  private rootReturnedAt = 0;
  private terminating = false;
  private rootFault: Fault | null = null;
  /// Program end (HEW-SPEC-2026 §5.9), mirroring the native runtime. `running`
  /// lasts until a shutdown request; `requested` closes admission and finishes
  /// accepted work; `stopping` runs the stop order.
  private phase: "running" | "requested" | "stopping" = "running";
  /// The remaining work was cut or reported as a stall, or the stop order has
  /// begun: no supervisor restarts and no deadline applies from here on.
  private ended = false;
  private shutdownDeadline: { at: number; within: bigint } | null = null;
  private readonly shutdownObservers = new Map<FrameContext, () => void>();
  /// `main` learns of a shutdown request by itself: it has waited for one or
  /// made it. Its new calls are then admitted until it returns. Any other
  /// `main` ends at the first call the request refuses.
  private mainTakesPart = false;
  /// The request's deadline cut the work that remained.
  private deadlineCut = false;
  /// A cut or a stall cancelled `main`.
  private mainCancelled = false;
  /// The first non-zero `shutdown(code:)`.
  private shutdownCode = 0n;
  /// `main`'s returned status, before the run's faults join it.
  private mainCode = 0n;
  /// A stall or a deadline cut ended work that was never finished.
  private workLost = false;
  /// A program reports one stall.
  private stallReported = false;

  private readonly pkg: PackageV1;
  private readonly managed: ManagedLayouts;
  private readonly directories: BrowserDirectories;
  private readonly semaphores: Semaphores;
  private allocationRemaining: number;

  constructor(
    admission: AdmittedPackage,
    private readonly trace: TraceBuilder,
    private readonly stdin: StdinReader,
    policy: "round_robin" | "chaos",
    private readonly options: RunOptions,
    generator: boolean,
    schedulerBudget?: number,
  ) {
    const pkg = admission.bytecode;
    this.pkg = pkg;
    this.allocationRemaining =
      options.allocationBudget ?? DEFAULT_ALLOCATION_BUDGET;
    this.managed = new ManagedLayouts(
      pkg.managed_types ?? [],
      (value, type) => this.managedRetained(value, type),
      pkg.variants,
    );
    this.directories = new BrowserDirectories(
      this.pipes,
      options.directoryRoots,
      options.globBridge,
    );
    this.scheduler = new FrameScheduler(
      trace,
      policy,
      (id) => this.actors.live.get(id)?.layout.background === true,
      schedulerBudget,
      generator,
    );
    this.semaphores = new Semaphores((nanos, ready) =>
      this.scheduler.after(nanos, ready),
    );
    this.ids = new DeterministicIds(trace.replay.seed);
    this.host = {
      argv: [...(options.argv ?? ["main.hew"])],
      env: new Map(Object.entries(options.env ?? {})),
      driverSeed: BigInt(trace.replay.seed),
      observe: new RuntimeObservation(
        options.env?.HEW_OBSERVE,
        this.scheduler,
        () => this.managed.measure(this.liveManagedRoots()),
        this.actors.live,
      ),
      inActorTurn: () => this.current.context.actor !== null,
      actorBudget: () => this.current.context.actor?.budget,
      actorHeadroom: () => {
        const budget = this.current.context.actor?.budget;
        if (budget === undefined) return undefined;
        const room = budget.cap - budget.liveBytes;
        return room > 0n ? room : 0n;
      },
      arenaInstanceId: () =>
        this.arenaIdentity === 0x7fffffffffffffffn ? 0n : ++this.arenaIdentity,
      unixTimeMillis: () =>
        options.live === true ? wallTimeMillis() : this.trace.virtualTimeMs,
      errors: () => this.current.context,
      monotonicTimeNanos: () => {
        const millis = this.trace.virtualTimeMs;
        return (
          BigInt(Math.trunc(millis)) * 1_000_000n +
          BigInt(Math.round((millis % 1) * 1_000_000))
        );
      },
      deadlineRemaining: () => {
        const at = this.requestDeadline(this.current);
        return at === undefined
          ? -1n
          : BigInt(
              Math.max(
                0,
                Math.round((at - this.trace.virtualTimeMs) * 1_000_000),
              ),
            );
      },
      enterIoDeadline: (duration) => {
        const context = this.current.context;
        const previous = context.ioDeadline;
        const at =
          this.host.monotonicTimeNanos() + (duration < 0n ? 0n : duration);
        const upper = previous ?? 0x7fff_ffff_ffff_ffffn;
        context.ioDeadline = at < upper ? at : upper;
        return previous ?? -1n;
      },
      leaveIoDeadline: (previous) => {
        this.current.context.ioDeadline = previous < 0n ? undefined : previous;
      },
      calendarBridge: options.calendarBridge,
      codecBridge: options.codecBridge,
      regexBridge: options.regexBridge,
      unicodeBridge: options.unicodeBridge,
      cryptoBridge: options.cryptoBridge,
      urlBridge: options.urlBridge,
      urls: new UrlHandleTable(),
      protobufBridge: options.protobufBridge,
      messages: new WasmOwners(),
      xmlBridge: options.xmlBridge,
      xml: new XmlHandles(),
      encodingError: (format, message) => {
        const actor = this.current.context.actor;
        const errors = actor
          ? (actor.encodingErrors ??= {})
          : this.encodingErrors;
        if (message !== undefined) errors[format] = message;
        return errors[format] ?? "";
      },
      setFileError: (message) => {
        this.current.context.fileError =
          message === null ? null : { role: "IoErrorMessage", message };
      },
      fileError: (operation) => {
        const error = this.current.context.fileError;
        switch (operation) {
          case "HasError":
            return { kind: "bool", value: error != null };
          case "LastErrorKind":
            return {
              kind: "i64",
              value: BigInt(error ? BROWSER_IO_KIND[error.role] : 0),
            };
          case "LastErrno":
            if (error) error.role = "IoErrorMessage";
            return { kind: "i64", value: 0n };
          case "LastError":
            this.current.context.fileError = null;
            return stringValue(error?.message ?? "");
        }
      },
      pipes: this.pipes,
      semaphores: this.semaphores,
      demonitor: (refId) => this.demonitorByRef(refId),
      generatorStream: (value) => {
        const id = this.ids.channel();
        this.generatorStreams.set(id, {
          generator: this.generatorFor(value),
          closed: false,
          pending: null,
          receiving: false,
          observers: new Set(),
        });
        return { kind: "stream", channelId: id };
      },
      encoderSink: (sink, encoder) =>
        this.senderEndpoint(
          {
            sink,
            encoder,
            references: 0,
            endpoints: 0,
            busy: false,
            waiting: new Set(),
          },
          !this.sinkClosed(sink),
        ),
      cloneSink: (value) => {
        const endpoint =
          value.kind === "sink"
            ? this.senderEndpoints.get(value.channelId)
            : undefined;
        return endpoint
          ? this.senderEndpoint(endpoint.owner, endpoint.open)
          : this.pipes.cloneSink(value);
      },
      newPipe: (capacity) => this.newPipe(capacity),
      unreadStdin: (bytes) => this.stdin.unread(bytes),
      writeStdout: (text) => this.trace.writeStdout(text, null),
      writeStderr: (text) => this.trace.writeStderr(text, null),
      prng: new Mt19937(),
      regexPatterns: pkg.regex_patterns,
      ownRegex: (source, handle) => {
        this.regexHandles.add(handle);
        return { kind: "regex", source, handle };
      },
      freeRegex: (handle) => {
        if (this.regexHandles.delete(handle)) handle.free();
      },
      regexLiteral:
        options.regexBridge &&
        ((index) => {
          const source = pkg.regex_patterns[index];
          if (source === undefined)
            throw new RangeError("regex literal index is outside this package");
          let compiled = this.regexes.get(index);
          if (!compiled) {
            compiled = options.regexBridge!(source);
            this.regexes.set(index, compiled);
          }
          return compiled;
        }),
      enumValue: (shape, role, payload) => ({
        kind: "enum",
        typeId: shape.name,
        shape: shape.id,
        tag: runtimeTag(shape, role),
        payload,
      }),
    };
    if (this.host.observe.hot) this.managed.enableCounters(this.host.observe);
    // `entry` is present: admission refused the package otherwise.
    this.root = {
      id: "actor:root",
      actor: null,
      returned: (value, released) => {
        this.completeRoot();
        this.mainCode =
          pkg.entry?.exit === "status" && value.kind === "i64"
            ? value.value
            : 0n;
        released();
      },
      failed: (fault) => {
        // A `main` the program's own ending cancelled is not a fault; the cut
        // or the stall fails the run on its own record. A fault its cleanup
        // raised is, and follows the cancellation.
        if (!this.mainCancelled) {
          this.rootFault = fault;
          this.reportFault(fault);
        } else if (fault.kind !== "panic" || !fault.cancelled) {
          this.rootFault = fault;
          this.reportFault({
            ...CANCELLED_MAIN,
            secondary: [fault.primary ?? fault, ...(fault.secondary ?? [])],
          });
        }
        this.completeRoot();
        // A failed main has already unwound. Cut outstanding turns before
        // advancing the clock to any pending wake, then stop idle actors.
        if (!this.mainCancelled) this.requestShutdown(0n, 0n);
      },
    };
    this.current = this.activate(
      this.functionAt(pkg.entry!.function),
      [],
      null,
      null,
      undefined,
      null,
      this.root,
    );
    this.turns.join(this.root.turn!);
  }

  /// One instruction or terminator executed is one step, ownership ops
  /// included: the package's ops are what the program does.
  async run(): Promise<void> {
    const fault: Fault = {
      kind: "panic",
      message: "execution cancelled",
      cancelled: true,
    };
    const cancel = () => {
      if (this.root.cancel) this.root.cancel(fault);
      else this.root.pendingCancellation ??= fault;
    };
    this.options.signal?.addEventListener("abort", cancel, { once: true });
    try {
      // Admission may have yielded to the caller. Before entry there is
      // nothing to unwind, and a synchronous main may never suspend.
      if (this.options.signal?.aborted) this.haltWithFault(fault);
      this.runFrame(this.current);
      // Returning from `main` is not a request to stop: the program runs
      // until no work remains, or until work that remains can never wake.
      await this.settle(() => this.workRemains());
      if (this.phase === "running" && this.shutdownObservers.size > 0) {
        this.requestShutdown(null, 0n);
        await this.settle(() => this.workRemains());
      }
      await this.stopProgram();
      if (this.rootFault) this.haltWithFault(this.rootFault);
      this.trace.exitCode = this.finalStatus(this.mainCode);
    } finally {
      this.terminating = true;
      // Recovered debts are removed. Publish the rest without changing the
      // process status or repeating a fault that reached the root.
      const rootFailure = this.rootFault?.primary ?? this.rootFault;
      for (const { fault } of this.faultDebts.values()) {
        if ((fault.primary ?? fault) !== rootFailure)
          this.trace.recordFailure(failureForFault(fault));
      }
      for (const compiled of this.regexes.values()) compiled.free();
      for (const handle of this.regexHandles) handle.free();
      this.host.xml.retire();
      this.host.messages.retire();
      this.regexHandles.clear();
      this.regexes.clear();
      await this.scheduler.retireHost();
      this.directories.retire((value) => this.closeHostResource(value));
      this.options.signal?.removeEventListener("abort", cancel);
    }
  }

  private resumeContext(context: FrameContext, resume: () => void): void {
    if (context.copySteps) context.copySteps.push(resume);
    else this.scheduler.enqueue(context.id, resume);
  }

  private runFrame(frame: Activation): void {
    this.current = frame;
    this.running = true;
    frame.context.turn!.state = "running";
    while (this.running) {
      const act = this.current;
      act.context.activeFrame = act;
      act.context.cancel = (
        fault = { kind: "panic", message: "task cancelled", cancelled: true },
      ) => {
        if (this.scopeDeadline(act, fault) !== fault)
          act.context.pendingCancellation ??= fault;
      };
      while (act.opIndex < act.block.ops.length) {
        const op = act.block.ops[act.opIndex++]!;
        if (op.op !== "coverage.hit") this.commitStep();
        try {
          act.instruction = op;
          this.execute(act, op);
        } catch (error) {
          if (error instanceof Halt) throw error;
          throw new Error(
            `${act.fn.name} block ${act.block.id} ${op.op}: ${String(error)}`,
          );
        }
        if (!this.running) return;
      }
      if (!this.running) return;
      this.commitStep();
      try {
        act.instruction = act.block.term;
        this.terminate(act, act.block.term);
      } catch (error) {
        if (error instanceof Halt) throw error;
        throw new Error(
          `${act.fn.name} block ${act.block.id} ${act.block.term.op}: ${String(error)}`,
        );
      }
      if (!this.running && act.context.parked) this.settleGenerator(act);
    }
  }

  // ── frames ───────────────────────────────────────────────────────────────

  private waitOwner(context: FrameContext): WaitOwner {
    return context.actor ?? context.turn?.actor ?? this.mainTurn;
  }

  /** A frame context runs for the frame that invoked it until it ends. */
  private beginTurnContext(context: FrameContext): void {
    const invoker = this.current?.context.turn ?? null;
    const turn = this.turns.context(
      context.id,
      context.actor ?? invoker?.actor ?? this.mainTurn,
      invoker,
    );
    const { returned, failed } = context;
    context.turn = turn;
    context.returned = (value, released) => {
      // A generator in a reply leaves the turn with its tasks. They may still
      // ask this actor, which is free to answer.
      const layout = context.reply ? this.managed.layoutOf(value) : undefined;
      if (layout)
        this.adoptManaged({ value, type: layout.id }, { identity: 0n });
      this.turns.end(turn);
      returned(value, released);
    };
    context.failed = (fault, handback) => {
      this.turns.end(turn);
      failed(fault, handback);
    };
  }

  /** A frame that takes its actor's turn: a handler or a lifecycle hook. A
   * construction's also runs for the frame that spawns the actor. */
  private beginTurn(context: FrameContext, constructing = false): FrameContext {
    if (!context.turn) this.beginTurnContext(context);
    if (!constructing) this.turns.detach(context.turn!);
    this.turns.join(context.turn!);
    return context;
  }

  private activate(
    fn: FunctionV1,
    args: VmValue[],
    caller: Activation | null,
    result: CallResult,
    normal: Edge | null | undefined,
    unwind: Edge | null,
    context?: FrameContext,
  ): Activation {
    const mandatoryClose = this.closes(fn);
    const parentContext = caller?.context ?? context!;
    if (!parentContext.turn) this.beginTurnContext(parentContext);
    parentContext.pollBudget ??= { remaining: 0 };
    const finishedReceiver =
      (fn.finishes_receiver || mandatoryClose) && args[0] ? args[0] : undefined;
    const executionContext = mandatoryClose
      ? {
          ...parentContext,
          cancel: undefined,
          pendingCancellation: undefined,
          requestDeadline: undefined,
          ioDeadline: undefined,
          copiedFor: undefined,
          pollSuppression: this.pollsSuppressed(parentContext) ? 1 : 0,
          closing: true,
        }
      : parentContext;
    const env = new Map<number, Ref>();
    for (const [at, param] of fn.params.entries()) {
      env.set(
        param.value,
        ownedRef(
          args[at] ?? UNIT,
          param.own === "owned" ? executionContext.actor?.budget : undefined,
          param.managed_type ?? undefined,
        ),
      );
    }
    const places = new Map<number, Cell>();
    const trivial = new Set<number>();
    const owned = new Set<number>();
    const managedTypes = new Map<number, number>();
    const record = (value: ValueDef) => {
      if (value.own === "none") trivial.add(value.value);
      if (value.own === "owned") owned.add(value.value);
      if (value.managed_type != null)
        managedTypes.set(value.value, value.managed_type);
    };
    fn.params.forEach(record);
    for (const block of fn.blocks) {
      block.params.forEach(record);
      for (const op of staticOperations(block)) {
        op.definitions?.forEach(record);
        if ("dst" in op && op.dst != null && op.own === "none")
          trivial.add(op.dst);
      }
      const term = block.term;
      if ("result" in term && term.result && term.result !== "never")
        record(term.result);
      if (term.op === "call" && term.handback) record(term.handback);
      if (term.op === "switch.variant")
        for (const arm of term.arms) arm.fields.forEach(record);
    }
    for (const [index, param] of fn.params.entries())
      if (param.managed_type != null && args[index])
        this.stampManaged(
          args[index]!,
          param.managed_type,
          this.waitOwner(executionContext),
        );
    return {
      accountActor: executionContext.actor,
      rcOwner: fn.actor_construction
        ? {
            blocks: new Set(),
            closed: false,
            builder: executionContext.actor,
          }
        : (caller?.rcOwner ??
          executionContext.rcOwner ??
          executionContext.actor?.rcOwner ??
          null),
      context: executionContext,
      fn,
      finishedReceiver,
      block: this.blockAt(fn, fn.entry),
      opIndex: 0,
      env,
      trivial,
      owned,
      managedTypes,
      managedInputs: [],
      managedCleanup: new Set(),
      managedChildren: new Set(),
      scopes: new Map(),
      places,
      fault: null,
      parked: [],
      caller,
      depth: caller ? caller.depth + 1 : 0,
      result,
      normal: normal ?? undefined,
      unwind,
    };
  }

  private functionAt(id: number): FunctionV1 {
    const fn =
      this.pkg.functions[id] ??
      this.pkg.functions.find((candidate) => candidate.id === id);
    if (!fn) {
      throw new Error(`function ${id} is not in the package`);
    }
    return fn;
  }

  private blockAt(fn: FunctionV1, id: number): BlockV1 {
    const block =
      fn.blocks[id] ?? fn.blocks.find((candidate) => candidate.id === id);
    if (!block) {
      throw new Error(`${fn.name}: block ${id} is not in the function`);
    }
    return block;
  }

  private commitStep(): void {
    if (this.trace.budgetRemaining === 0) this.exhaustBudget("step");
    this.trace.stepCount += 1;
    // A host operation may report the stop as its own failure.
    if (this.allocationRemaining < 0) throw new Halt("budget_exhausted");
    // Runs share a page and interleave at host waits.
    meterAllocations(this);
  }

  chargeAllocation(bytes: number): void {
    this.allocationRemaining -= bytes;
    if (this.allocationRemaining >= 0) return;
    // Reporting the failure allocates too.
    meterAllocations(undefined);
    this.exhaustBudget("allocation");
  }

  private exhaustBudget(kind: "step" | "scheduler" | "allocation"): never {
    this.reportHeldOpen();
    this.trace.fail(
      "budget_exhausted",
      "budget.exhausted",
      runtimeFailure(
        "budget_exhausted",
        `${kind} budget exhausted`,
        "budget_exhausted",
        null,
      ),
    );
    throw new Halt("budget_exhausted");
  }

  // ── values, refs and places ──────────────────────────────────────────────

  private refOf(act: Activation, id: number): Ref {
    const ref = act.env.get(id);
    if (!ref) {
      throw new Error(
        `${act.fn.name}: value ${id} is not defined on this path`,
      );
    }
    return ref;
  }

  private read(act: Activation, id: number): VmValue {
    try {
      const value = readRef(this.refOf(act, id));
      const type = act.managedTypes.get(id);
      if (type != null)
        this.stampManaged(value, type, this.waitOwner(act.context));
      return value;
    } catch (error) {
      throw new Error(
        `${act.fn.name} block ${act.block.id} value ${id}: ${(error as Error).message}`,
      );
    }
  }

  private define(
    act: Activation,
    id: number | null | undefined,
    value: VmValue,
  ): void {
    if (id === null || id === undefined) {
      return;
    }
    const type = act.managedTypes.get(id);
    if (type != null)
      this.stampManaged(value, type, this.waitOwner(act.context));
    const budget = act.owned.has(id) ? act.context.actor?.budget : undefined;
    act.env.set(id, ownedRef(value, budget, type));
  }

  private stampManaged(value: VmValue, type: number, owner: WaitOwner): void {
    const actor = "layout" in owner ? owner : null;
    const budget = actor?.budget;
    this.managed.stamp(value, type);
    if (value.kind === "record" || value.kind === "enum") {
      const row = this.managed.row(type);
      if (value.kind === "enum" && row.kind === "variant" && row.indirect)
        value.indirect = true;
      const implementation = row.clone_impl;
      if (implementation != null)
        value.cloneImpl ??= (source) =>
          this.cloneConcrete(implementation, source);
    }
    if (this.host.observe.hot) {
      this.managed.produced({ value, type });
      if (
        value.kind === "vector" ||
        value.kind === "string" ||
        value.kind === "map"
      )
        value.storageChanged = () => {
          this.managed.produced({ value, type });
        };
    }
    if (
      value.kind === "rc" &&
      !value.closed &&
      value.cell?.owner &&
      budget &&
      !value.cell.managedLease
    ) {
      const row = this.managed.row(type);
      if (row.kind !== "shared")
        throw new Error("Rc has no canonical payload descriptor");
      value.cell.managedPayload = row.payload;
      value.cell.managedLease = budget.retain({
        value: { kind: "rc", cell: value.cell, closed: false },
        type,
      });
    }
    if (value.kind === "task") {
      const task = this.taskFor(value);
      task.managedType = type;
      task.handles.add(value);
    }
    if (value.kind === "stream" && !this.generatorStreams.has(value.channelId))
      this.bindManagedStream(value, type, owner);
    if (value.kind === "generator") this.generatorFor(value).managedType = type;
    if (value.kind === "encoding") {
      value.prepareMutation = budget
        ? (replacement, detached) =>
            budget.checkMutation(value, replacement, detached)
        : undefined;
    } else if (value.kind === "string") {
      value.prepareGrowth = budget
        ? (capacity, detached) =>
            budget.checkStringGrowth(value, capacity, detached)
        : undefined;
    } else if (value.kind === "map") {
      value.prepareMutation = budget
        ? (staged, copiedKey) =>
            budget.checkMapMutation(value, type, staged, copiedKey)
        : undefined;
    } else if (value.kind === "vector") {
      value.reserveBacking =
        budget && !vectorStorage(value).bytes
          ? (capacity) => this.reserveBacking(budget, type, capacity)
          : undefined;
      value.prepareMutation = budget
        ? (capacity, detached, appended) => {
            const row = this.managed.row(type);
            const storage = vectorStorage(value);
            let items =
              detached &&
              (row.kind === "vector" ||
                row.kind === "array" ||
                row.kind === "slice")
                ? vectorItems(value).map((item) =>
                    this.managed.copy(item, row.element),
                  )
                : vectorItems(value);
            if (appended?.length) {
              if (
                row.kind !== "vector" &&
                row.kind !== "array" &&
                row.kind !== "slice"
              )
                throw new Error(
                  "vector append lacks its canonical element type",
                );
              items = [
                ...items,
                ...appended.map((item) => this.managed.copy(item, row.element)),
              ];
            }
            budget.checkMutation(
              value,
              {
                ...value,
                items,
                offset: 0,
                storage: { bytes: storage.bytes, capacity, items, owners: 1 },
              },
              detached,
            );
          }
        : undefined;
    }
  }

  // Walk the same compiler-described storage as actor heap limits. Deduplicate
  // shared backing across frames, tasks, actor state and queued payloads.
  private *liveManagedRoots(): Iterable<ManagedRoot> {
    const frames = new Set<Activation>([this.current]);
    if (!this.rootComplete && this.root.activeFrame)
      frames.add(this.root.activeFrame);
    for (const actor of this.actors.live.values()) {
      for (const context of [
        actor.active,
        actor.terminalHook,
        actor.terminalClose,
      ])
        if (context?.activeFrame) frames.add(context.activeFrame);
      if (!actor.alive) continue;
      if (actor.layout.state_type != null)
        yield {
          value: actor.state,
          type: actor.layout.state_type,
          slots: true,
          identity: actor,
        };
      for (const message of actor.mailbox)
        yield* this.messageRoots(
          actor,
          this.functionAt(message.handler.callable).params.slice(1),
          message.payload,
        );
      for (const lease of actor.disposalLeases) yield* lease.roots ?? [];
    }
    for (const owner of this.supervisors.values()) {
      if (owner.constructor?.activeFrame)
        frames.add(owner.constructor.activeFrame);
      for (const start of owner.memberStarts)
        if (start.activeFrame) frames.add(start.activeFrame);
      for (const { replay } of Object.values(owner.book)) {
        if (!replay) continue;
        for (const [index, type] of replay.types.entries())
          yield { value: replay.keys[index]!, type };
      }
    }
    for (const frame of frames) yield* this.frameManagedRoots(frame);
  }

  private frameManagedRoots(start: Activation): ManagedRoot[] {
    const roots: ManagedRoot[] = [];
    const pending = [start];
    while (pending.length) {
      const frame = pending.pop()!;
      for (const [id, ref] of frame.env) {
        const type = frame.managedTypes.get(id);
        if (type != null && frame.owned.has(id) && liveRef(ref))
          roots.push({ value: readRef(ref), type });
      }
      for (const [id, cell] of frame.places) {
        const type = frame.fn.places[id]?.managed_type;
        if (type != null && cell.valid) roots.push({ value: cell.value, type });
      }
      for (const scope of frame.scopes.values())
        for (const task of scope.tasks)
          if (task.managedType != null)
            roots.push({
              value: { kind: "task", id: task.id },
              type: task.managedType,
            });
      for (const lease of frame.managedInputs)
        for (const root of lease.roots ?? []) roots.push(root);
      for (const cleanup of frame.managedCleanup)
        for (const root of cleanup.roots) roots.push(root);
      // Visit invoked frames in order before returning to their caller.
      if (frame.caller) pending.push(frame.caller);
      for (const child of [...frame.managedChildren].reverse())
        pending.push(child.context.activeFrame ?? child);
    }
    return roots;
  }

  private bindManagedStream(
    value: VmValue,
    type: number,
    owner: WaitOwner,
  ): void {
    const row = this.managed.row(type);
    if (
      row.kind !== "provider" ||
      row.provider !== "stream" ||
      value.kind !== "stream" ||
      this.generatorStreams.has(value.channelId)
    )
      return;
    const stream = this.actorStreams.get(this.pipes.identity(value));
    if (stream) stream.reader = owner;
    const actor = "layout" in owner ? owner : null;
    const budget = actor?.budget;
    this.pipes.bind(
      value,
      budget && actor
        ? {
            owner: actor,
            acquire: (envelope) => {
              const lease = budget.retain({
                value: envelope.value,
                type: row.children[0]!,
                slots: true,
                identity: envelope,
              });
              return () => lease.release();
            },
            refused: () => this.failActorBudget(actor),
          }
        : undefined,
    );
  }

  private adoptManaged(root: ManagedRoot, owner: WaitOwner): void {
    const arriving = "layout" in owner ? owner.rcOwner.arriving : undefined;
    if (!arriving?.size && !this.managed.needsAdoption(root.type)) return;
    this.managed.collect(
      root,
      new Map(),
      undefined,
      undefined,
      (value, type) => {
        this.bindManagedStream(value, type, owner);
        const row = this.managed.row(type);
        if (row.kind === "generator")
          this.moveTasks(this.generatorFor(value).frame, owner);
        if (!("layout" in owner)) return;
        const actor = owner;
        if (value.kind === "rc" && value.cell && !value.closed) {
          if (row.kind !== "shared")
            throw new Error("Rc has no canonical payload descriptor");
          const cell = value.cell;
          if (
            (arriving?.delete(cell) || cell.owner !== actor.rcOwner) &&
            cell.owner?.builder !== actor &&
            !cell.dying
          ) {
            cell.owner?.blocks.delete(cell);
            cell.owner = actor.rcOwner;
            cell.managedPayload = row.payload;
            actor.rcOwner.blocks.add(cell);
            cell.managedLease = this.rehomeLease(
              cell.managedLease,
              actor.budget,
            );
            if (!cell.managedLease && actor.budget)
              cell.managedLease = actor.budget.retain({ value, type });
          }
        } else if (value.kind === "weak" && arriving?.delete(value.cell)) {
          // Nothing else names this cell, so it comes along with the state.
          if (row.kind !== "shared")
            throw new Error("Weak has no canonical payload descriptor");
          const cell = value.cell;
          const held = {
            value: cell.value,
            type: row.payload,
            slots: true,
            identity: cell,
          };
          cell.managedPayload = row.payload;
          cell.managedLease?.release();
          cell.managedLease = undefined;
          if (actor.budget) cell.managedLease = actor.budget.retain(held);
          else this.adoptManaged(held, actor);
        } else if (row.kind === "generator")
          this.rehomeFrame(this.generatorFor(value).frame, actor);
        else if (value.kind === "task")
          this.rehomeTask(this.taskFor(value), actor);
      },
      (value, type) => {
        const row = this.managed.row(type);
        // Encoding trees cannot contain receiving stream handles. This
        // traversal changes queue ownership only; their payload accounting
        // keeps its separate canonical visitor.
        return row.kind === "provider" &&
          ["json", "yaml", "toml"].includes(row.provider)
          ? { identity: value, bytes: 0n, children: [] }
          : this.managedRetained(value, type);
      },
    );
  }

  private rehomeLease(
    lease: ManagedLease | undefined,
    budget?: ManagedBudget,
  ): ManagedLease | undefined {
    if (!lease?.roots) return lease;
    const replacement = this.retainRoots(lease.roots, budget);
    lease.release();
    return replacement;
  }

  private retainRoots(
    roots: readonly ManagedRoot[],
    budget?: ManagedBudget,
  ): ManagedLease {
    // Unbounded frames keep typed ownership metadata for a later generator
    // transfer, without building an allocation graph for an account.
    return budget?.retainMany(roots) ?? { roots, release() {} };
  }

  private retainCleanup(
    frame: Activation,
    roots: readonly ManagedRoot[],
  ): ManagedLease {
    const cleanup = {
      roots,
      lease: this.retainRoots(roots, frame.accountActor?.budget),
    };
    frame.managedCleanup.add(cleanup);
    return {
      roots,
      release: () => {
        if (!frame.managedCleanup.delete(cleanup)) return;
        cleanup.lease.release();
      },
    };
  }

  /** The tasks that a moved frame forked and the generators that it reads
   * belong to the turn of its new owner. */
  private moveTasks(moved: Activation, owner: WaitOwner): void {
    const frames = [{ frame: moved, owner }];
    const seen = new Set<Activation>();
    for (let next = frames.pop(); next; next = frames.pop()) {
      const { frame, owner } = next;
      if (seen.has(frame)) continue;
      seen.add(frame);
      const { context } = frame;
      // A generator is no participant of its own: it waits for its reader.
      if (context.generator && context.turn) context.turn.actor = owner;
      for (const read of context.reading ?? [])
        frames.push({
          frame: read.frame.context.activeFrame ?? read.frame,
          owner,
        });
      for (const child of frame.managedChildren)
        frames.push({ frame: child.context.activeFrame ?? child, owner });
      for (const scope of frame.scopes.values())
        for (const task of scope.tasks) {
          if (task.done) continue;
          // Each task outside an actor is a participant of its own.
          const home: WaitOwner = "layout" in owner ? owner : { identity: 0n };
          if (task.turn) this.turns.move(task.turn, home);
          const inner = task.frame?.context.activeFrame ?? task.frame;
          if (inner) frames.push({ frame: inner, owner: home });
        }
      if (frame.caller) frames.push({ frame: frame.caller, owner });
    }
  }

  private rehomeTask(task: TaskEntry, actor: ActorInstance): void {
    const frame = task.frame?.context.activeFrame ?? task.frame;
    if (task.budget === actor.budget && frame?.accountActor === actor) return;
    task.budget = actor.budget;
    if (frame) this.rehomeFrame(frame, actor);
    task.managedLease = this.rehomeLease(task.managedLease, actor.budget);
  }

  private rehomeFrame(frame: Activation, actor: ActorInstance): void {
    if (frame.accountActor === actor) return;
    const previous = frame.accountActor;
    frame.accountActor = actor;
    frame.rcOwner = actor.rcOwner;
    frame.context.actor = actor;
    frame.context.id = actor.id;
    const cells = new Set<Cell>();
    const rehome = (cell: Cell) => {
      if (cells.has(cell)) return;
      cells.add(cell);
      cell.budget = actor.budget;
      if (cell.valid && cell.type != null)
        this.stampManaged(cell.value, cell.type, actor);
      cell.lease = this.rehomeLease(cell.lease, actor.budget);
      if (!cell.lease && cell.valid && cell.type != null)
        cell.lease = actor.budget?.retain({
          value: cell.value,
          type: cell.type,
        });
    };
    const ref = (value: Ref): void => {
      if (value.kind === "cell") rehome(value.cell);
      else ref(value.parent);
    };
    for (const value of frame.env.values()) ref(value);
    for (const cell of frame.places.values()) rehome(cell);
    frame.managedInputs = frame.managedInputs.flatMap((lease) => {
      const replacement = this.rehomeLease(lease, actor.budget);
      return replacement ? [replacement] : [];
    });
    for (const cleanup of frame.managedCleanup)
      cleanup.lease = this.rehomeLease(cleanup.lease, actor.budget)!;
    for (const child of frame.managedChildren)
      this.rehomeFrame(child.context.activeFrame ?? child, actor);
    for (const scope of frame.scopes.values())
      for (const task of scope.tasks) this.rehomeTask(task, actor);
    if (frame.caller) this.rehomeFrame(frame.caller, actor);
    previous?.budget?.changed();
    actor.budget?.changed();
  }

  private failActorBudget(
    actor: ActorInstance,
    fault: Fault = { kind: "trap", trap: "heap_exceeded" },
  ): void {
    if (!actor.active) {
      fault.stage ??= actor.stream?.stage;
      this.crashActor(actor, fault);
    } else {
      // A suspended turn owns its frame until authored unwind and lexical
      // task drains finish. Admission must not retire its state underneath it.
      fault.stage ??= actor.active.stage;
      actor.closing = true;
      actor.crashing ??= fault;
      actor.active.pendingCancellation ??= fault;
      actor.active.cancel?.(fault);
    }
  }

  private managedRetained(value: VmValue, type: number): ManagedProjection {
    const row = this.managed.row(type);
    const typed = (value: VmValue): ManagedRoot => ({
      value,
      type: this.managed.type(value),
    });
    if (row.kind === "generator") {
      const generator = this.generatorFor(value);
      return {
        identity: generator,
        bytes: BigInt(row.payload_bytes),
        children: [
          typed(generator.callable),
          ...this.frameManagedRoots(generator.frame),
        ],
      };
    }
    if (row.kind === "actor_call") {
      const task = this.taskFor(value);
      const reply = !task.taken && !task.fault && task.managedReply;
      return {
        identity: task,
        bytes: reply ? this.managed.width(row.reply) : 0n,
        children: reply ? [{ value: reply, type: row.reply }] : [],
      };
    }
    if (row.kind !== "provider")
      throw new Error("managed retained visitor received no provider");
    switch (row.provider) {
      case "json":
      case "yaml":
      case "toml": {
        if (value.kind !== "encoding")
          throw new Error("managed encoding has no tree");
        const retained = encodingStorage(value);
        return {
          identity: retained,
          bytes: value.value === null ? 0n : retained.bytes!,
          children: [],
        };
      }
      case "task": {
        const task = this.taskFor(value);
        const reply =
          task.resultInitialized &&
          !task.taken &&
          !task.fault &&
          (!task.actorError || task.actorError === "Failed");
        const children: ManagedRoot[] =
          task.frame && !task.done
            ? this.frameManagedRoots(
                task.frame.context.activeFrame ?? task.frame,
              )
            : [];
        if (task.callable?.kind === "closure" && !task.done)
          children.push(typed(task.callable));
        if (reply)
          children.push({
            value: task.managedResult ?? task.value,
            type: row.children[0]!,
          });
        return {
          identity: task,
          bytes:
            (task.invocationPending
              ? BigInt(
                  row.invocation_slot_bytes ??
                    (() => {
                      throw new Error(
                        "task invocation has no canonical carrier width",
                      );
                    })(),
                )
              : 0n) + this.managed.width(row.children[0]!),
          children,
        };
      }
      case "sink": {
        if (value.kind !== "sink")
          throw new Error("typed sink has no endpoint");
        const sender = this.senderEndpoints.get(value.channelId);
        if (sender) {
          const children = [
            typed(sender.owner.sink),
            typed(sender.owner.encoder),
          ];
          return {
            identity: sender.owner,
            bytes: children.reduce(
              (bytes, child) => bytes + this.managed.width(child.type),
              0n,
            ),
            children,
          };
        }
        return {
          identity: this.pipes.managedRetained(value).identity,
          bytes: 0n,
          children: [],
        };
      }
      case "stream": {
        if (value.kind !== "stream")
          throw new Error("typed stream has no endpoint");
        const adapter = this.generatorStreams.get(value.channelId);
        if (adapter) {
          const generatorType = adapter.generator.managedType;
          if (generatorType == null)
            throw new Error("generator stream lacks its producer descriptor");
          const children: ManagedRoot[] = [
            {
              value: { kind: "generator", id: adapter.generator.id },
              type: generatorType,
            },
          ];
          if (adapter.pending)
            children.push({
              value: adapter.pending,
              type: row.children[0]!,
              slots: true,
              identity: adapter,
            });
          return {
            identity: adapter,
            bytes: this.managed.width(generatorType),
            children,
          };
        }
        const graph = this.pipes.managedRetained(value);
        const children: ManagedRoot[] = graph.queued.map((item) => ({
          value: item.value,
          type: row.children[0]!,
          slots: true,
          identity: item,
        }));
        if (graph.request)
          children.push({ ...typed(graph.request), slots: true });
        return { identity: graph.identity, bytes: 0n, children };
      }
      default:
        throw new HeapExceeded();
    }
  }

  private invalidate(act: Activation, id: number): void {
    // A boundary's transfer of a trivial value has no ownership to end. SIR
    // can use that SSA value again, including a supervisor or child role.
    if (!act.trivial.has(id)) invalidateRef(this.refOf(act, id));
  }

  /// The value an operation stores into a place, a container or a captured
  /// environment. A trivial value stays live after the transfer, so the store
  /// receives its own copy: a later projected store through the place must
  /// not reach the SSA value or another copy of it.
  private stored(act: Activation, id: number): VmValue {
    const value = this.read(act, id);
    return act.trivial.has(id) ? storeBits(value) : value;
  }

  /// Where a place currently lives. Only a `local` is a cell of its own; a
  /// projected place is a `(container, field)` reference through the storage
  /// its base already holds, so a store through it is visible in the container
  /// and a loan of it sees a later `store.assign`.
  private placeRef(act: Activation, id: number): Ref {
    const decl =
      act.fn.places[id] ??
      act.fn.places.find((candidate) => candidate.id === id);
    if (!decl) {
      throw new Error(`${act.fn.name}: place ${id} is not declared`);
    }
    switch (decl.origin) {
      case "local": {
        const cell = act.places.get(id);
        if (!cell) {
          throw new Error(
            `${act.fn.name}: place ${id} was never created by alloc_place`,
          );
        }
        return { kind: "cell", cell };
      }
      case "aggregate":
        return {
          kind: "field",
          parent:
            "place" in decl.base
              ? this.placeRef(act, decl.base.place)
              : this.refOf(act, decl.base.value),
          index: decl.field,
        };
      case "actor_state":
      case "capture":
        // `environment` is the value id the body holds its environment under,
        // and the place is one field of it.
        return {
          kind: "field",
          parent: this.refOf(act, decl.environment),
          index: decl.field,
        };
      default:
        throw new Error(
          `${act.fn.name}: place origin ${decl.origin} has no sequential executor`,
        );
    }
  }

  /// Whether `fn` is a type's authored close or abandonment action, which
  /// cleanup runs and nothing cancels.
  private closes(fn: FunctionV1): boolean {
    return (this.pkg.resources ?? []).some(
      (resource) => "close" in resource && resource.close === fn.id,
    );
  }

  /// A consuming method that passes its receiver on or stores it in another
  /// value, a tuple included, no longer protects it: a later release
  /// abandons it.
  private passOn(act: Activation, value: VmValue): void {
    if (act.finishedReceiver && holds(value, act.finishedReceiver))
      act.finishedReceiver = undefined;
  }

  /// A copy or snapshot retains collection storage. A move transfers and
  /// invalidates the source, and a borrow passes the live value.
  private boundary(act: Activation, operand: BoundaryOperand): VmValue {
    const value = this.read(act, operand.value);
    const budget = act.context.actor?.budget;
    const type = act.managedTypes.get(operand.value);
    const transferable =
      act.context.generator || act.context.retainsTransferableFrame;
    if (!budget && transferable && type != null)
      this.managed.stampGraph({ value, type });
    switch (operand.decision) {
      case "copy":
      case "snapshot": {
        if (budget && type != null)
          budget.check([{ value: this.managed.copy(value, type), type }]);
        const copy = cloneValue(value);
        // A new collection handle needs its own admission callback. Its
        // children already carry the source backing's typed descriptors.
        if (type != null && (copy.kind === "vector" || copy.kind === "map"))
          this.stampManaged(copy, type, this.waitOwner(act.context));
        else if (!budget && transferable && type != null)
          this.managed.stampGraph({ value: copy, type });
        if (type != null)
          act.managedInputs.push(
            this.retainRoots([{ value: copy, type }], budget),
          );
        return copy;
      }
      case "move":
        if (type != null)
          act.managedInputs.push(this.retainRoots([{ value, type }], budget));
        this.invalidate(act, operand.value);
        this.passOn(act, value);
        return value;
      default:
        return value;
    }
  }

  // ── instructions ─────────────────────────────────────────────────────────

  private execute(act: Activation, op: OpV1): void {
    this.settleCopy();
    try {
      this.executeOperation(act, op);
    } finally {
      switch (op.op) {
        case "store.init":
        case "store.assign":
        case "load.take":
        case "destructure":
        case "variant.destructure":
        case "destroy_value":
        case "abandon":
        case "end_lifetime":
        case "task_scope.close":
          act.context.actor?.budget?.changed();
      }
    }
  }

  private executeOperation(act: Activation, op: OpV1): void {
    switch (op.op) {
      case "coverage.hit": {
        const key = String(op.counter);
        this.trace.coverage[key] = (this.trace.coverage[key] ?? 0) + 1;
        return;
      }
      case "const.int":
        this.define(act, op.dst, {
          kind: "i64",
          value: narrowInt(BigInt(op.value), op.ty),
        });
        return;
      case "const.bool":
        this.define(act, op.dst, { kind: "bool", value: op.value });
        return;
      case "const.float":
        this.define(act, op.dst, { kind: "f64", value: floatConst(op) });
        return;
      case "const.char":
        this.define(act, op.dst, charValue(op.value));
        return;
      case "const.unit":
        this.define(act, op.dst, UNIT);
        return;
      case "const.duration":
        this.define(act, op.dst, { kind: "i64", value: BigInt(op.nanos) });
        return;
      case "const.str":
        this.define(act, op.dst, literalValue(this.pkg.strings[op.str] ?? ""));
        return;
      case "const.bytes":
        this.define(act, op.dst, bytesValue(this.pkg.bytes[op.bytes] ?? []));
        return;

      case "copy_value":
      case "fork":
        this.define(act, op.dst, cloneValue(this.read(act, op.source)));
        return;
      case "dyn.clone": {
        const source = this.read(act, op.source);
        if (source.kind !== "dyn" || source.closed)
          throw new Error("missing trait object to clone");
        const copy = this.cloneDynamic(act, source);
        this.define(act, op.dst, copy);
        if (this.host.observe.hot) {
          const type = act.managedTypes.get(op.source);
          if (type != null) this.managed.produced({ value: copy, type });
        }
        return;
      }
      case "move":
        this.define(act, op.dst, this.read(act, op.source));
        this.invalidate(act, op.source);
        return;
      case "destroy_value":
      case "abandon": {
        const value = this.read(act, op.value);
        // An explicit abandonment runs the action even on the receiver this
        // frame finishes.
        if (op.op === "abandon") this.passOn(act, value);
        const type = act.managedTypes.get(op.value);
        const cleanup =
          type == null ? undefined : this.retainCleanup(act, [{ value, type }]);
        this.invalidate(act, op.value);
        this.releaseOperation(act, value, () => cleanup?.release());
        return;
      }
      case "begin_borrow":
        act.env.set(op.dst, this.refOf(act, op.owner));
        return;
      case "end_borrow":
      case "finish_linear_receiver":
        return;

      case "alloc_place":
        act.places.set(op.place, {
          value: UNIT,
          valid: false,
          budget: act.context.actor?.budget,
          type: act.fn.places[op.place]?.managed_type ?? undefined,
        });
        return;
      case "store.init": {
        const ref = this.placeRef(act, op.place);
        const value = this.stored(act, op.value);
        writeRef(ref, value);
        this.invalidate(act, op.value);
        // A field of another value stores the receiver; a local cell holds it.
        if (ref.kind !== "cell") this.passOn(act, value);
        return;
      }
      case "store.assign": {
        const ref = this.placeRef(act, op.place);
        const replacement = this.stored(act, op.value);
        if (ref.kind !== "cell") this.passOn(act, replacement);
        const previous = liveRef(ref) ? readRef(ref) : UNIT;
        const type = act.fn.places[op.place]?.managed_type;
        const cleanup =
          type == null
            ? undefined
            : this.retainCleanup(act, [{ value: previous, type }]);
        // Retire the old owner before invoking user close code. Publish the
        // replacement after cleanup, including when close records a fault;
        // the following cleanup.dispatch then drains the new owner once.
        invalidateRef(ref);
        this.releaseOperation(act, previous, () => {
          writeRef(ref, replacement);
          this.invalidate(act, op.value);
          cleanup?.release();
        });
        return;
      }
      case "load.copy":
        this.define(
          act,
          op.dst,
          cloneValue(readRef(this.placeRef(act, op.place))),
        );
        return;
      case "load.take": {
        const ref = this.placeRef(act, op.place);
        this.define(act, op.dst, readRef(ref));
        invalidateRef(ref);
        return;
      }
      case "load.borrow":
        act.env.set(op.dst, this.placeRef(act, op.place));
        return;
      case "end_lifetime": {
        const ref = this.placeRef(act, op.place);
        const value = liveRef(ref) ? readRef(ref) : UNIT;
        const type = act.fn.places[op.place]?.managed_type;
        const cleanup =
          type == null ? undefined : this.retainCleanup(act, [{ value, type }]);
        invalidateRef(ref);
        this.releaseOperation(act, value, () => cleanup?.release());
        return;
      }

      case "tuple.make":
        this.define(act, op.dst, {
          kind: "record",
          typeId: "",
          fields: op.elements.map((id) => this.stored(act, id)),
        });
        op.elements.forEach((id) => this.invalidate(act, id));
        this.passOn(act, this.read(act, op.dst));
        return;
      case "tuple.get":
        this.define(
          act,
          op.dst,
          cloneValue(fieldsOf(this.read(act, op.tuple))[op.index] ?? UNIT),
        );
        return;
      case "aggregate.make":
        this.define(act, op.dst, {
          kind: "record",
          typeId: op.shape === null ? "" : this.aggregateName(op.shape),
          shape: op.shape ?? undefined,
          fields: op.fields.map((id) => this.stored(act, id)),
        });
        op.fields.forEach((id) => this.invalidate(act, id));
        this.passOn(act, this.read(act, op.dst));
        return;
      case "aggregate.project_copy":
        this.define(
          act,
          op.dst,
          cloneValue(fieldsOf(this.read(act, op.aggregate))[op.field] ?? UNIT),
        );
        return;
      case "aggregate.project_borrow":
        act.env.set(op.dst, {
          kind: "field",
          parent: this.refOf(act, op.aggregate),
          index: op.field,
        });
        return;
      case "destructure":
        this.spread(act, fieldsOf(this.read(act, op.aggregate)), op.results);
        this.invalidate(act, op.aggregate);
        return;
      case "array.make":
        this.define(act, op.dst, {
          kind: "vector",
          elementType: "",
          items: op.elements.map((id) => this.stored(act, id)),
        });
        op.elements.forEach((id) => this.invalidate(act, id));
        this.passOn(act, this.read(act, op.dst));
        return;
      case "array.repeat": {
        const seed = this.stored(act, op.value);
        const count = this.arrayRepeatLength(op);
        const type = op.definitions?.[0]?.managed_type;
        const budget = act.context.actor?.budget;
        const release =
          budget && type != null
            ? this.reserveBacking(budget, type, count)
            : undefined;
        let items: VmValue[];
        try {
          items = count
            ? cloneItems(count - 1, () => cloneValue(seed), [seed])
            : [];
        } finally {
          release?.();
        }
        this.define(act, op.dst, { kind: "vector", elementType: "", items });
        this.invalidate(act, op.value);
        this.passOn(act, this.read(act, op.dst));
        return;
      }

      case "variant.make":
        this.define(act, op.dst, {
          kind: "enum",
          typeId: this.variantName(op.shape),
          shape: op.shape,
          tag: op.variant,
          payload: op.fields.map((id) => this.stored(act, id)),
        });
        op.fields.forEach((id) => this.invalidate(act, id));
        this.passOn(act, this.read(act, op.dst));
        return;
      case "variant.is":
        this.define(act, op.dst, {
          kind: "bool",
          value:
            this.variantAt(this.read(act, op.source), op.shape).tag ===
            op.variant,
        });
        return;
      case "variant.project_copy":
        this.define(
          act,
          op.dst,
          cloneValue(
            this.variantAt(this.read(act, op.source), op.shape, op.variant)
              .payload[op.field] ?? UNIT,
          ),
        );
        return;
      case "variant.project_borrow":
        this.variantAt(this.read(act, op.source), op.shape, op.variant);
        act.env.set(op.dst, {
          kind: "payload",
          parent: this.refOf(act, op.source),
          index: op.field,
        });
        return;
      case "variant.destructure":
        this.spread(
          act,
          this.variantAt(this.read(act, op.source), op.shape, op.variant)
            .payload,
          op.results,
        );
        this.invalidate(act, op.source);
        return;

      case "unary":
        this.define(
          act,
          op.dst,
          applyUnary(op.unary_op, this.read(act, op.value), op.ty),
        );
        return;
      case "binary":
        this.define(
          act,
          op.dst,
          applyBinary(
            op.binary_op,
            this.read(act, op.lhs),
            this.read(act, op.rhs),
            op.ty,
          ),
        );
        return;
      case "cast":
        this.define(act, op.dst, applyCast(this.read(act, op.value), op.to));
        return;
      case "str.eq":
      case "bytes.eq":
        this.define(act, op.dst, {
          kind: "bool",
          value:
            canonical(this.read(act, op.lhs)) ===
            canonical(this.read(act, op.rhs)),
        });
        return;

      case "function.make":
        this.define(act, op.dst, { kind: "function", id: String(op.callable) });
        return;
      case "closure.make": {
        // The captures become one environment, in the order the closure shape
        // declares; a `capture` place in the body reaches its field.
        const shape = this.closureAt(op.closure);
        this.define(act, op.dst, {
          kind: "closure",
          entries: shape.entries,
          specialization: null,
          environment: {
            kind: "record",
            typeId: "",
            fields: op.fields.map((id) => this.stored(act, id)),
          },
        });
        op.fields.forEach((id) => this.invalidate(act, id));
        this.passOn(act, this.read(act, op.dst));
        return;
      }
      case "callable.coerce": {
        const callable = this.read(act, op.source);
        if (op.specialization === null) {
          this.define(act, op.dst, callable);
        } else {
          if (
            callable.kind !== "closure" ||
            !callable.entries.some(
              (entry) => entry.specialization === op.specialization,
            )
          ) {
            throw new Error(
              "callable specialization has no checked invocation entry",
            );
          }
          this.define(act, op.dst, {
            ...callable,
            specialization: op.specialization,
          });
        }
        return;
      }
      case "dyn.make":
        this.define(
          act,
          op.dst,
          this.dynamicBox(act, op, this.stored(act, op.value)),
        );
        this.invalidate(act, op.value);
        this.passOn(act, this.read(act, op.dst));
        return;

      // The registration reserves the free places the body reaches; the drain
      // order is already the CFG's, so there is nothing to record here.
      case "register_defer":
        return;

      case "stream.pipe": {
        const pair = this.newPipe(op.capacity);
        this.define(
          act,
          op.results[0]!.value,
          this.pipes.extract(pair, "stream"),
        );
        this.define(
          act,
          op.results[1]!.value,
          this.pipes.extract(pair, "sink"),
        );
        this.pipes.freePair(pair);
        return;
      }
      case "task_scope.enter": {
        const group: TaskGroup = {
          tasks: [],
          owner: act,
          settling: 0,
          cleanupFault: null,
          changed: [],
          deadline: null,
          joining: false,
        };
        act.scopes.set(op.scope, group);
        if (op.duration !== null) {
          const duration = this.read(act, op.duration);
          if (duration.kind !== "i64")
            throw new Error("scope duration is not a duration");
          group.expiresAt =
            this.trace.virtualTimeMs +
            Math.max(0, Number(duration.value) / 1_000_000);
          group.cancelTimer = this.scheduler.after(duration.value, () => {
            group.deadline = {
              kind: "panic",
              message: "scope deadline elapsed",
              deadline: true,
            };
            for (const task of group.tasks) if (!task.done) task.cancel();
            if (!group.joining) act.context.cancel?.(group.deadline);
            for (const changed of [...group.changed]) changed();
          });
        }
        return;
      }
      case "task_scope.close": {
        const group = act.scopes.get(op.scope);
        group?.cancelTimer?.();
        this.releaseOperation(
          act,
          {
            kind: "vector",
            elementType: "task",
            items: (group?.tasks ?? []).map((task) => ({
              kind: "task",
              id: task.id,
            })),
          },
          () => {
            act.scopes.delete(op.scope);
            // A join reports the faults it collected; anything after it is
            // reported with the scope's own exit.
            if (group) act.fault = combineFaults(act.fault, group.cleanupFault);
            act.context.actor?.budget?.changed();
            for (const task of group?.tasks ?? []) task.scopeAlive = false;
            for (const task of group?.tasks ?? []) this.releaseTaskState(task);
          },
        );
        return;
      }
      case "generator.make": {
        const callable = this.read(act, op.callable);
        this.invalidate(act, op.callable);
        const id = `generator:${this.generators.size}`;
        const context: FrameContext = {
          id,
          actor: act.context.actor,
          turn: this.turns.context(id, act.context.actor, null),
          rcOwner: act.rcOwner,
          requestDeadline: this.requestDeadline(act),
          returned: (value, released) =>
            this.closeValueAsync(
              value,
              null,
              (fault) => {
                released();
                this.finishGenerator(generator, fault);
              },
              act.context.actor,
              act.rcOwner,
            ),
          failed: (fault) => this.finishGenerator(generator, fault),
        };
        const generator: GeneratorEntry = {
          id,
          callable,
          started: false,
          done: false,
          fault: null,
          closed: [],
          driven: false,
          waits: false,
          frame: this.activate(
            this.functionAt(calleeFunction(callable)),
            callable.kind === "closure" ? [callable.environment] : [],
            null,
            null,
            undefined,
            null,
            context,
          ),
        };
        context.generator = generator;
        this.generators.set(id, generator);
        this.define(act, op.dst, { kind: "generator", id });
        return;
      }
      case "task.spawn":
      case "task.invoke": {
        const group = act.scopes.get(op.scope);
        if (!group) throw new Error(`task scope ${op.scope} is missing`);
        const consuming =
          op.op === "task.spawn" ||
          ("receiver" in op.callee && op.callee.receiver.decision === "move");
        const dynamic =
          op.op === "task.invoke" && "dyn" in op.callee ? op.callee : null;
        const prepared = dynamic
          ? this.dynamicBoundary(act, dynamic.receiver, dynamic.dyn)
          : null;
        const dynamicReceiver = prepared?.owner;
        const dynamicEntry = prepared?.entry;
        if (dynamic && dynamicEntry?.method !== dynamic.method)
          throw new Error(
            "prepared dynamic slot differs from its checked method",
          );
        const callable =
          op.op === "task.spawn"
            ? this.read(act, op.callable)
            : "direct" in op.callee
              ? { kind: "function" as const, id: String(op.callee.direct) }
              : "mutable" in op.callee
                ? { kind: "function" as const, id: String(op.callee.mutable) }
                : "dyn" in op.callee
                  ? {
                      kind: "function" as const,
                      id: String(dynamicEntry!.callee),
                    }
                  : this.boundary(act, op.callee.receiver);
        if (op.op === "task.spawn") this.invalidate(act, op.callable);
        const args =
          op.op === "task.invoke"
            ? op.args.map((arg) => this.boundary(act, arg))
            : [];
        const specialization =
          op.op === "task.invoke" && "specialization" in op.callee
            ? op.callee.specialization
            : null;
        const task = this.newTask(
          act.context.actor?.budget,
          act.managedTypes.get(op.dst),
          true,
        );
        task.group = group;
        group.tasks.push(task);
        let consumedBox: ManagedLease | undefined;
        let releaseReturn = () => {};
        const settle = (value: VmValue, fault: Fault | null) => {
          if (task.done || task.finishing) return;
          task.finishing = true;
          consumedBox?.release();
          if (
            fault &&
            !(fault.kind === "panic" && (fault.cancelled || fault.deadline)) &&
            act.context.actor
          )
            act.context.actor.crashing ??= fault;
          const complete = (closeFault: Fault | null) => {
            if (!fault || (fault.kind === "panic" && fault.cancelled))
              fault = closeFault ?? fault;
            this.settleTask(task, value, fault);
            releaseReturn();
            this.releaseUnheld(task);
            if (fault && !(fault.kind === "panic" && fault.cancelled)) {
              for (const sibling of group.tasks)
                if (!sibling.done) sibling.cancel();
              if (!group.joining) act.context.cancel?.(fault);
            }
            for (const changed of [...group.changed]) changed();
          };
          if (!consuming) {
            complete(null);
            return;
          }
          this.closeValueAsync(
            callable,
            act.context.actor
              ? this.faultText(act.context.actor.crashing)
              : null,
            complete,
            act.context.actor,
            act.rcOwner,
          );
        };
        const mutable =
          op.op === "task.invoke" && "mutable" in op.callee ? op.callee : null;
        const receiverRef = mutable
          ? this.refOf(act, mutable.receiver.value)
          : null;
        if (dynamicReceiver && dynamicEntry && dynamic)
          args.unshift(
            this.erasedReceiver(
              act,
              dynamic.receiver,
              dynamicReceiver,
              dynamicEntry.receiver,
            ),
          );
        if (receiverRef)
          args.unshift(
            mutable!.staged
              ? cloneValue(readRef(receiverRef))
              : readRef(receiverRef),
          );
        const handback = (
          value: VmValue | null,
          fault: Fault | null,
          result: VmValue,
        ) => {
          if (!receiverRef || !mutable || value === null)
            throw new Error(
              "prepared mutable method omitted its receiver handback",
            );
          if (mutable.staged && fault) {
            this.closeValueAsync(
              value,
              this.faultText(fault),
              (closeFault) => settle(UNIT, combineFaults(fault, closeFault)),
              act.context.actor,
              act.rcOwner,
            );
          } else {
            const previous = readRef(receiverRef);
            writeRef(receiverRef, value);
            if (mutable.staged)
              this.closeValueAsync(
                previous,
                null,
                (closeFault) => {
                  if (closeFault)
                    this.closeValueAsync(
                      result,
                      this.faultText(closeFault),
                      (resultFault) =>
                        settle(UNIT, combineFaults(closeFault, resultFault)),
                      act.context.actor,
                      act.rcOwner,
                    );
                  else settle(result, null);
                },
                act.context.actor,
                act.rcOwner,
              );
            else settle(result, fault);
          }
        };
        const taskOwner = act.context.actor ?? ({ identity: 0n } as const);
        task.turn = this.turns.context(task.id, taskOwner, null);
        this.turns.join(task.turn);
        const context: FrameContext = {
          id: task.id,
          actor: act.context.actor,
          task: true,
          activeTrace: act.context.activeTrace,
          stage: act.context.stage,
          turn: task.turn,
          retainsTransferableFrame:
            !!act.context.generator || act.context.retainsTransferableFrame,
          rcOwner: act.rcOwner,
          requestDeadline: this.requestDeadline(act),
          ioDeadline:
            op.op === "task.invoke" ? act.context.ioDeadline : undefined,
          returned: (value, released) => {
            releaseReturn = released;
            if (dynamicEntry?.receiver_handback && dynamicReceiver) {
              if (value.kind !== "record" || value.fields.length !== 2)
                throw new Error(
                  "prepared dynamic method omitted its dual result",
                );
              this.handBackDynamic(act, dynamicReceiver, value.fields[1]!);
              settle(value.fields[0]!, null);
            } else if (!mutable) settle(value, null);
            else if (value.kind === "record" && value.fields.length === 2)
              handback(value.fields[1]!, null, value.fields[0]!);
            else
              throw new Error(
                "prepared mutable method returned no dual result",
              );
          },
          failed: (fault, value) => {
            if (dynamicEntry?.receiver_handback && dynamicReceiver) {
              if (!value)
                throw new Error(
                  "prepared dynamic method omitted its fault handback",
                );
              this.handBackDynamic(act, dynamicReceiver, value);
            }
            if (mutable) handback(value ?? null, fault, UNIT);
            else settle(UNIT, fault);
          },
        };
        const frame = this.activate(
          this.functionAt(calleeFunction(callable, specialization)),
          callable.kind === "closure" ? [callable.environment, ...args] : args,
          null,
          null,
          undefined,
          null,
          context,
        );
        // A consuming task owns the box until the method completes, even
        // across suspension. Its frame already owns the concrete fields.
        if (
          dynamicEntry?.receiver === "move" &&
          dynamicReceiver &&
          dynamicReceiver.storage.managedPayload != null
        ) {
          consumedBox = this.retainCleanup(frame, [
            {
              value: UNIT,
              type: dynamicReceiver.storage.managedPayload,
              identity: dynamicReceiver.storage,
              slots: true,
            },
          ]);
        }
        // A child can release the producer before the next poll. Move
        // captured stream obligations when the fork takes its inputs.
        if (!act.context.actor) {
          for (const value of [callable, ...args]) {
            const layout = this.managed.layoutOf(value);
            if (layout)
              this.adoptManaged({ value, type: layout.id }, taskOwner);
          }
        }
        task.frame = frame;
        task.callable = callable;
        task.invocationPending = true;
        task.cancel = () => {
          if (task.done || task.finishing) return;
          context.pendingCancellation ??= {
            kind: "panic",
            message: "task cancelled",
            cancelled: true,
          };
          context.cancel?.(context.pendingCancellation);
        };
        this.scheduler.enqueue(task.id, () => {
          if (task.done || task.finishing) return;
          task.invocationPending = false;
          task.budget?.changed();
          this.runFrame(frame);
        });
        this.trace.allocateId("task", task.id, act.context.id);
        this.define(act, op.dst, { kind: "task", id: task.id });
        return;
      }
      case "actor.ingress_adapter":
        throw new Error("actor ingress adapters are not admitted in the VM");
      default: {
        const exhaustive: never = op;
        throw new Error("unhandled instruction: " + String(exhaustive));
      }
    }
  }

  /// Hand each field of a consumed container, or each payload of a matched
  /// case, to the values the package names.
  private spread(
    act: Activation,
    fields: VmValue[],
    defs: Array<ValueDef | number>,
  ): void {
    for (const [at, def] of defs.entries()) {
      if (typeof def !== "number" && def.own === "none")
        act.trivial.add(def.value);
      this.define(
        act,
        typeof def === "number" ? def : def.value,
        fields[at] ?? UNIT,
      );
    }
  }

  private aggregateName(shape: number): string {
    return this.pkg.aggregates[shape]?.name ?? "";
  }

  private variantName(shape: number): string {
    return this.pkg.variants[shape]?.name ?? "";
  }

  private closureAt(id: number): ClosureShape {
    const shape =
      this.pkg.closures[id] ??
      this.pkg.closures.find((candidate) => candidate.id === id);
    if (!shape) {
      throw new Error(`closure ${id} is not in the package`);
    }
    return shape;
  }

  // ── terminators ──────────────────────────────────────────────────────────

  /** Count a sequence backing of `capacity` slots until the returned call. */
  private reserveBacking(
    budget: ManagedBudget,
    type: number,
    capacity: number,
  ): () => void {
    const items: VmValue[] = [];
    const storage = { items, capacity, owners: 1, bytes: false };
    const lease = budget.retain({
      value: { kind: "vector", elementType: "", items, storage },
      type,
    });
    return () => lease.release();
  }

  private settleCopy(): void {
    if (!this.building.length) return;
    for (const lease of this.building.splice(0)) lease.release();
  }

  private terminate(act: Activation, term: TermV1): void {
    this.settleCopy();
    const mutable = [
      "runtime.call",
      "extern.call",
      "value.call",
      "wire.codec",
      "suspend",
    ].includes(term.op);
    if (mutable) act.context.actor?.budget?.changed();
    try {
      this.terminateOperation(act, term);
    } finally {
      if (mutable) act.context.actor?.budget?.changed();
    }
  }

  private terminateOperation(act: Activation, term: TermV1): void {
    switch (term.op) {
      case "materialize": {
        const budget = act.context.actor?.budget;
        try {
          if (term.operation.op === "array.repeat")
            this.arrayRepeatLength(term.operation);
          if (budget) this.prepareMaterialize(act, term.operation, budget);
        } catch (error) {
          if (!(error instanceof HeapExceeded)) throw error;
          this.takeEdge(act, term.failure);
          return;
        }
        if (this.materializeInFrame(act, term)) return;
        try {
          this.execute(act, term.operation);
        } catch (error) {
          if (!(error instanceof CloneFailure)) throw error;
          // Materialization refused before taking the inputs. The checked
          // failure block normally constructs a heap fault; here the clone
          // body already supplied its own fault for the same cleanup.
          const failure = this.blockAt(act.fn, term.failure.to).term;
          if (failure.op !== "checked_raise") throw error;
          this.unwindClone(act, error, failure.cleanup);
          return;
        }
        this.takeEdge(act, term.normal);
        return;
      }
      case "goto":
        this.takeEdge(act, term.edge);
        return;
      case "branch":
        this.takeEdge(
          act,
          truth(this.read(act, term.condition)) ? term.then : term.else,
        );
        return;
      case "switch.variant": {
        const scrutinee = this.variantAt(
          this.read(act, term.scrutinee),
          term.shape,
        );
        const tag = scrutinee.tag;
        // The arms cover every tag; there is no default.
        const arm = term.arms.find((candidate) => candidate.variant === tag);
        if (!arm) {
          throw new Error(`switch.variant has no arm for tag ${tag}`);
        }
        this.spread(act, payloadOf(scrutinee), arm.fields);
        if (act.owned.has(term.scrutinee)) {
          this.invalidate(act, term.scrutinee);
          this.managed.retire(scrutinee);
          act.context.actor?.budget?.changed();
        }
        this.takeEdge(act, arm.edge);
        return;
      }
      case "return":
        this.returnFrom(
          act,
          term.value ? this.boundary(act, term.value) : UNIT,
        );
        return;
      case "timestamp.binary": {
        const outcome = timestampBinary(
          this.pkg,
          term,
          this.read(act, term.lhs),
          this.read(act, term.rhs),
        );
        if (outcome === null) {
          const failure = term.failures.find(
            (edge) => edge.trap === "integer_overflow",
          );
          if (!failure)
            throw new Error("timestamp arithmetic lacks its overflow edge");
          this.takeEdge(act, failure.edge);
        } else {
          this.define(act, term.result.value, outcome);
          this.takeEdge(act, term.normal);
        }
        return;
      }
      case "checked.binary": {
        const failure = checkedFailure(
          term.binary_op,
          this.read(act, term.lhs),
          this.read(act, term.rhs),
          term.ty,
        );
        if (failure) {
          // Earlier v1 packages fold the signed minimum by -1 into their
          // overflow edge, so they keep the IntegerOverflow trap their
          // compiler emitted.
          const edge =
            term.failures.find((candidate) => candidate.trap === failure) ??
            (failure === "signed_min_div_neg_one"
              ? term.failures.find(
                  (candidate) => candidate.trap === "integer_overflow",
                )
              : undefined);
          if (!edge) {
            throw new Error(`checked.binary names no ${failure} edge`);
          }
          this.takeEdge(act, edge.edge);
          return;
        }
        this.define(
          act,
          term.result.value,
          applyBinary(
            term.binary_op,
            this.read(act, term.lhs),
            this.read(act, term.rhs),
            term.ty,
          ),
        );
        this.takeEdge(act, term.normal);
        return;
      }

      case "dyn.call": {
        if (act.context.actor?.budget) {
          const detached = this.previewDynamic(act, term.receiver, term.slot);
          if (detached && !this.checkRuntimePayload(act, term, 0n, [detached]))
            return;
        }
        const shared = this.read(act, term.receiver.value);
        if (
          shared.kind === "dyn" &&
          !shared.closed &&
          shared.storage.owners > 1 &&
          ["borrow_mut", "move"].includes(
            this.dynamicEntry(shared, term.slot).receiver,
          ) &&
          this.detachInFrame(act, term, shared)
        )
          return;
        let prepared;
        try {
          prepared = this.dynamicBoundary(act, term.receiver, term.slot);
        } catch (error) {
          if (!(error instanceof CloneFailure)) throw error;
          this.failRuntimePayload(act, term, error.fault, error.partial);
          return;
        }
        const { owner: receiver, entry } = prepared;
        // The wrapped value is the method's receiver, ahead of the call's own
        // arguments, passed under the decision the slot records: the erasure
        // the concrete type was made under, not something read off the method.
        const args = [
          this.erasedReceiver(act, term.receiver, receiver, entry.receiver),
          ...term.args.map((operand) => this.boundary(act, operand)),
        ];
        this.current = this.activate(
          this.functionAt(entry.callee),
          args,
          act,
          term.result,
          term.normal,
          term.unwind,
        );
        if (entry.receiver_handback) this.current.erasedHandback = receiver;
        return;
      }
      case "call": {
        const args = term.args.map((operand) => this.boundary(act, operand));
        this.current = this.activate(
          this.functionAt(term.callee),
          args,
          act,
          term.result,
          term.normal,
          term.unwind,
        );
        this.current.handback = term.handback ?? null;
        return;
      }
      case "indirect.call": {
        // A closure's environment reaches its body's first parameter, ahead of
        // the call's own arguments, the way a trait object's value reaches
        // `self`. A plain function value carries none.
        const callee = this.boundary(act, term.callee);
        const args = term.args.map((operand) => this.boundary(act, operand));
        const body = this.functionAt(
          calleeFunction(callee, term.specialization),
        );
        this.current = this.activate(
          body,
          callee.kind === "closure" ? [callee.environment, ...args] : args,
          act,
          term.result,
          term.normal,
          term.unwind,
        );
        // SIR already distinguishes a consuming body from a borrowed body
        // exposed through a once-callable view. Only the latter leaves its
        // receiver cleanup to this invocation boundary.
        if (
          callee.kind === "closure" &&
          term.callee.decision === "move" &&
          body.params[0]?.own !== "owned"
        )
          this.current.consumedCallable = callee;
        return;
      }
      case "actor.call":
        this.actorCall(act, term);
        return;
      case "runtime.call": {
        const entry = this.pkg.runtime_families[term.family];
        if (!entry) throw new Error("runtime family is absent after admission");
        const registration = resolveRuntime(entry, this.pkg.actors);
        if (registration.kind === "ordinary") {
          this.callShim(act, term, registration.shim);
          return;
        }
        if (registration.kind === "refused")
          throw new Error(
            `runtime family ${registration.capability} was refused after admission`,
          );
        switch (registration.handler) {
          case "envelope_release":
            this.releaseCall(act, term);
            return;
          case "context_actor_id":
            this.completeShim(act, term, {
              kind: "i64",
              value: act.context.actor?.identity ?? 0n,
            });
            return;
          case "context_supervisor": {
            const parent = act.context.actor?.supervisor?.owner;
            this.completeShim(
              act,
              term,
              parent
                ? { kind: "supervisor", id: parent.id }
                : { kind: "i64", value: 0n },
            );
            return;
          }
          case "context_trace_span": {
            // As on native targets, only the reader projects a receiving
            // span. The non-zero identifier space wraps past zero.
            const span = act.context.activeTrace?.spanId ?? 0n;
            const actor = act.context.actor;
            this.completeShim(act, term, {
              kind: "i64",
              value:
                actor && span !== 0n
                  ? ((span - 1n + actor.identity) % 0xffff_ffff_ffff_ffffn) + 1n
                  : span,
            });
            return;
          }
          case "process_exit": {
            // `exit(code)` ends the run at once: no stop order, no hooks.
            const code = this.boundary(act, term.args[0]!);
            if (code.kind !== "i64")
              throw new Error("exit code is not an integer");
            this.trace.exit(this.finalStatus(code.value), null);
            throw new Halt("ok");
          }
          case "process_shutdown": {
            // The operands are the written labelled arguments, in order.
            const written = term.args.map((operand) =>
              this.boundary(act, operand),
            );
            const within = registration.operation.within
              ? written.shift()
              : undefined;
            const code = registration.operation.code
              ? written.shift()
              : undefined;
            if (
              (within && within.kind !== "i64") ||
              (code && code.kind !== "i64")
            )
              throw new Error("shutdown lost its checked arguments");
            this.noteMainTakesPart(act.context);
            this.requestShutdown(
              within?.kind === "i64"
                ? within.value < 0n
                  ? 0n
                  : within.value
                : null,
              code?.kind === "i64" ? code.value : 0n,
            );
            this.completeShim(act, term, UNIT);
            return;
          }
          case "actor_trace": {
            const trace = act.context.incoming?.trace;
            const shape = term.aggregate_result_shape;
            if (!trace || shape == null)
              throw new Error("missing incoming trace or record shape");
            const row = this.pkg.aggregates[shape]!;
            const word = (value: bigint): VmValue => ({ kind: "i64", value });
            const identifier = (index: number, value: VmValue): VmValue => ({
              kind: "record",
              typeId: row.fields[index]!,
              fields: [value],
            });
            this.completeShim(act, term, {
              kind: "record",
              typeId: row.name,
              shape,
              fields: [
                identifier(0, {
                  kind: "record",
                  typeId: "",
                  fields: [word(trace.traceIdHi), word(trace.traceIdLo)],
                }),
                identifier(1, word(trace.spanId)),
                identifier(2, word(trace.parentSpanId)),
              ],
            });
            return;
          }
          case "actor_caller": {
            const caller = act.context.caller ?? { kind: "Task" };
            const payload: VmValue[] = [];
            if (caller.kind === "Actor") {
              const shape = this.pkg.variants[term.result_shape!];
              const tag = runtimeTag(shape!, "CallerActor");
              payload.push({
                kind: "record",
                typeId: shape!.cases[tag]!.fields[0]!,
                fields: [{ kind: "i64", value: caller.identity }],
              });
            }
            this.completeShim(
              act,
              term,
              this.variant(
                term.result_shape,
                caller.kind === "Actor"
                  ? "CallerActor"
                  : caller.kind === "Timer"
                    ? "CallerTimer"
                    : "CallerTask",
                payload,
              ),
            );
            return;
          }
          case "actor_set_stage": {
            const tag = this.boundary(act, term.args[0]!);
            if (tag.kind !== "i64" || (tag.value !== 1n && tag.value !== 2n))
              throw new Error("invalid handler transition");
            act.context.stage = Number(tag.value);
            this.completeShim(act, term, UNIT);
            return;
          }
          case "actor_refusal_log": {
            const [message, handler, reason] = term.args.map((argument) =>
              this.boundary(act, argument),
            );
            this.trace.snapshot("actor.delivery_refused", {
              actor_id: act.context.actor?.id ?? null,
              handler: toJsonValue(handler!),
              message: toJsonValue(message!),
              reason: toJsonValue(reason!),
            });
            if (!act.context.reply && !act.context.actor?.stream)
              this.trace.writeStderr(
                `WARN actor.delivery_refused actor=${act.context.actor?.identity ?? 0n} handler=${asString(handler!)} reason=${JSON.stringify(asString(reason!))}\n`,
                null,
              );
            this.completeShim(act, term, UNIT);
            return;
          }
          case "collection": {
            const receiverType =
              term.args[0] && act.managedTypes.get(term.args[0].value);
            const receiverLayout =
              receiverType == null ? undefined : this.managed.row(receiverType);
            const args = term.args.map((operand) =>
              this.boundary(act, operand),
            );
            const iterator = collectionOperation(
              this.pkg,
              registration,
              args,
              term.callbacks ?? [],
              term.result_member_shapes?.[1] ?? term.result_shape,
              receiverLayout,
              registration.family === "Map" &&
                term.args[1]?.decision === "borrow",
            );
            this.runValueProgram(act, term, args, iterator);
            return;
          }
          case "shared": {
            if (
              act.context.actor?.budget &&
              (registration.operation === "RcNew" ||
                registration.operation === "RcSet")
            ) {
              const constructing = registration.operation === "RcNew";
              const operand = term.args[constructing ? 0 : 1]!;
              const type = act.managedTypes.get(operand.value);
              if (type == null)
                throw new Error("Rc payload lacks its typed descriptor");
              if (
                !this.checkRuntimePayload(
                  act,
                  term,
                  constructing ? this.managed.width(type) : 0n,
                  [{ value: this.read(act, operand.value), type }],
                )
              )
                return;
            }
            const args = term.args.map((operand) =>
              this.boundary(act, operand),
            );
            this.runValueProgram(
              act,
              term,
              args,
              sharedOperation(
                registration.operation,
                args,
                act.rcOwner,
                term.shared_payload_type ?? "",
                (value) =>
                  this.variant(
                    term.result_shape,
                    value ? "OptionSome" : "OptionNone",
                    value ? [value] : [],
                  ),
              ),
            );
            return;
          }
          case "children_len": {
            const view = this.boundary(act, term.args[0]!);
            if (view.kind !== "children")
              throw new Error("length requires a children set");
            const owner = this.supervisorFor({
              kind: "supervisor",
              id: view.owner,
            });
            const declaration = owner.declarations[view.declaration];
            if (!declaration?.spec.set_limit)
              throw new Error("children set is missing");
            this.completeShim(act, term, {
              kind: "i64",
              value: BigInt(memberCount(owner, declaration)),
            });
            return;
          }
          case "close": {
            const value = this.boundary(act, term.args[0]!);
            this.running = false;
            this.closeValueAsync(
              value,
              this.pipeFault(act),
              (fault) => {
                if (fault) this.raiseFault(act, fault, term.unwind);
                else this.completeShim(act, term, UNIT);
                this.resumeContext(act.context, () => this.runFrame(act));
              },
              act.context.actor,
              act.rcOwner,
            );
            return;
          }
          case "structural_format": {
            this.structuralFormat(act, term);
            return;
          }
          case "utf8_decode": {
            const value = decodeUtf8Checked(this.boundary(act, term.args[0]!));
            let result: VmValue;
            if ("value" in value)
              result = this.variant(term.result_shape, "ResultOk", [
                stringValue(value.value),
              ]);
            else {
              const shapes = term.variant_result_shapes!;
              const error = this.pkg.aggregates[shapes.error]!;
              result = this.variant(term.result_shape, "ResultErr", [
                {
                  kind: "record",
                  typeId: error.name,
                  shape: error.id,
                  fields: [
                    { kind: "i64", value: BigInt(value.validUpTo) },
                    this.variant(
                      shapes.error_len,
                      value.errorLen === null ? "OptionNone" : "OptionSome",
                      value.errorLen === null
                        ? []
                        : [{ kind: "i64", value: BigInt(value.errorLen) }],
                    ),
                  ],
                },
              ]);
            }
            this.completeShim(act, term, result);
            return;
          }
          default: {
            const exhaustive: never = registration;
            throw new Error(
              `unknown runtime continuation ${String(exhaustive)}`,
            );
          }
        }
      }
      case "extern.call": {
        const entry = this.pkg.externs[term.extern];
        if (!entry)
          throw new Error("external operation is absent after admission");
        const registration = resolveExtern(entry);
        if (registration.kind === "refused")
          throw new Error(
            `external operation ${registration.capability} was refused after admission`,
          );
        if (registration.kind === "opaque")
          this.completeShim(
            act,
            term,
            registration.create(term.result_resource ?? null),
          );
        else if (registration.kind === "directory")
          this.callDirectory(act, term, registration.operation);
        else if (registration.kind === "envelope_release")
          this.releaseCall(act, term);
        else if (registration.kind === "driver_settle") {
          this.running = false;
          act.context.parked = true;
          act.context.turn!.state = "outside";
          this.scheduler.afterReady(() => {
            act.context.parked = false;
            this.completeShim(act, term, UNIT);
            this.runFrame(act);
          });
        } else this.callShim(act, term, registration.shim);
        return;
      }
      case "wire.codec": {
        const args = term.args.map((operand) => this.boundary(act, operand));
        this.runValueProgram(
          act,
          term,
          args,
          executeCodec(
            this.pkg,
            term,
            args[0]!,
            this.options[CODEC_REGISTRATION.bridge],
            this.options.propertyInput ?? [],
            act.context.incoming,
            args[1],
          ),
        );
        return;
      }
      case "value.call": {
        const args = term.args.map((operand) => this.boundary(act, operand));
        this.runValueProgram(
          act,
          term,
          args,
          selectedValue(this.pkg, term.plan, args),
        );
        return;
      }

      case "panic": {
        const message = this.boundary(act, term.message);
        const assertion = term.assertion
          ? {
              operator: renderMessage(this.boundary(act, term.assertion[0])),
              left: renderMessage(this.boundary(act, term.assertion[1])),
              right: renderMessage(this.boundary(act, term.assertion[2])),
            }
          : undefined;
        act.fault = {
          kind: "panic",
          message: renderMessage(message),
          ...(assertion ? { assertion } : {}),
        };
        this.captureFault(act, act.fault);
        if (act.context.actor) act.context.actor.crashing ??= act.fault;
        this.takeEdge(act, term.cleanup);
        return;
      }
      case "checked_raise":
        act.fault = { kind: "trap", trap: term.trap };
        this.captureFault(act, act.fault);
        if (act.context.actor) act.context.actor.crashing ??= act.fault;
        this.takeEdge(act, term.cleanup);
        return;
      case "trap":
        this.haltWithFault({ kind: "trap", trap: term.trap });
        return;
      case "cleanup.dispatch":
        this.takeEdge(act, act.fault ? term.fault : term.normal);
        return;
      case "enter_defer":
        act.context.pollSuppression = (act.context.pollSuppression ?? 0) + 1;
        // The deferred body runs on its own fault state: a body reached while
        // unwinding must not read the fault it is cleaning up after.
        act.parked.push(act.fault);
        act.fault = null;
        this.takeEdge(act, term.body);
        return;
      case "finish_defer": {
        act.context.pollSuppression = (act.context.pollSuppression ?? 0) - 1;
        // Combine the parked fault with whatever the body left, keeping the
        // first: a join must never forget the fault the boundary carried in.
        const parked = act.parked.pop();
        if (parked === undefined) {
          throw new Error(`${act.fn.name}: finish_defer has no active body`);
        }
        act.fault = combineFaults(parked, act.fault);
        this.takeEdge(act, term.next);
        return;
      }
      case "recover_fault": {
        const fault = act.fault;
        if (!fault) throw new Error("recover_fault has no pending fault");
        // A deadline belongs to its issuing scope. While that scope is
        // still open this handler is unwinding on behalf of its parent.
        if (
          fault.kind === "panic" &&
          (fault.cancelled ||
            (fault.deadline &&
              this.deadlineIsOpen(act, fault.primary ?? fault)))
        ) {
          this.raiseFault(act, fault, term.unwind);
          return;
        }
        const shape =
          term.result_shape == null
            ? undefined
            : this.pkg.variants[term.result_shape];
        if (!shape) throw new Error("recover_fault has no exact variant shape");
        const deadline = fault.kind === "panic" && fault.deadline;
        // Recovery settles the fault: its cleanup window closes before the
        // recovery value is charged, so the recovery body runs under the limit.
        act.context.actor?.budget?.settleCleanup([
          fault.primary ?? fault,
          ...(fault.secondary ?? []),
        ]);
        const value: VmValue = {
          kind: "enum",
          typeId: shape.name,
          shape: shape.id,
          tag: deadline ? term.deadline_variant : term.fault_variant,
          payload: [stringValue(faultRecoveryMessage(fault))],
        };
        // Scope recovery must preserve the original fault even when the
        // current actor cannot retain its diagnostic text. Preflight the same
        // managed graph that completion will retain, then use the canonical
        // empty string on refusal without publishing an uncharged owner.
        const result = term.result?.value;
        const type = result == null ? undefined : act.managedTypes.get(result);
        const budget =
          result != null && act.owned.has(result)
            ? act.context.actor?.budget
            : undefined;
        if (budget && type != null) {
          try {
            this.managed.stampGraph({ value, type });
            budget.check([{ value, type }]);
          } catch (error) {
            if (!(error instanceof HeapExceeded)) throw error;
            value.payload[0] = stringValue("");
          }
        }
        act.fault = null;
        if (act.context.actor) act.context.actor.crashing = null;
        this.completeShim(act, term, value);
        return;
      }
      case "resume_unwind":
        this.resumeUnwind(
          act,
          term.handback ? this.boundary(act, term.handback) : null,
        );
        return;

      case "suspend":
        this.suspend(act, term);
        this.deliverLatched(act, term.kind === "Join");
        return;

      case "unreachable":
        throw new Error(`${act.fn.name}: reached an unreachable endpoint`);
      default: {
        const exhaustive: never = term;
        throw new Error(`unhandled terminator: ${String(exhaustive)}`);
      }
    }
  }

  /** Reserve the exact constructor/copy graph before any operand is consumed. */
  private arrayRepeatLength(op: Extract<OpV1, { op: "array.repeat" }>): number {
    const type = op.definitions?.[0]?.managed_type;
    const row = type == null ? undefined : this.managed.row(type);
    if (row?.kind !== "array")
      throw new Error("array repeat lacks its canonical length");
    const count = BigInt(row.length);
    this.managed.width(row.element, count);
    if (count > 0xffffffffn) throw new HeapExceeded();
    return Number(count);
  }

  private prepareMaterialize(
    act: Activation,
    op: OpV1,
    budget: ManagedBudget,
  ): void {
    const type = op.definitions?.[0]?.managed_type;
    if (type == null)
      throw new Error("materialization has no managed result descriptor");
    const read = (id: number) => this.read(act, id);
    const copy = (value: VmValue) => this.managed.copy(value, type);
    let value: VmValue;
    const copied = this.copiedSource(act, op);
    switch (op.op) {
      case "const.str":
        value = literalValue(this.pkg.strings[op.str] ?? "");
        break;
      case "const.bytes":
        value = bytesValue(this.pkg.bytes[op.bytes] ?? []);
        break;
      case "copy_value":
      case "load.copy":
      case "tuple.get":
      case "aggregate.project_copy":
      case "variant.project_copy":
        value = copy(copied!);
        break;
      case "dyn.clone": {
        const source = read(op.source);
        if (source.kind !== "dyn")
          throw new Error("missing trait object to clone");
        value = this.managed.detachedDynamic(source).value;
        break;
      }
      case "array.make":
        value = {
          kind: "vector",
          elementType: "",
          items: op.elements.map(read),
        };
        break;
      case "array.repeat": {
        const count = this.arrayRepeatLength(op);
        const row = this.managed.row(type);
        if (row.kind !== "array")
          throw new Error("array repeat lacks its element descriptor");
        const empty: VmValue[] = [];
        const storage = {
          items: empty,
          capacity: count,
          owners: 1,
          bytes: false,
        };
        value = { kind: "vector", elementType: "", items: empty, storage };
        budget.check([{ value, type }]);
        const seed = read(op.value);
        chargeAllocation(count * ELEMENT_BYTES);
        storage.items = Array.from({ length: count }, (_, index) =>
          index ? this.managed.copy(seed, row.element) : seed,
        );
        value.items = storage.items;
        break;
      }
      case "variant.make":
        value = {
          kind: "enum",
          typeId: "",
          shape: op.shape,
          tag: op.variant,
          payload: op.fields.map(read),
        };
        break;
      case "closure.make":
        value = {
          kind: "closure",
          entries: this.closureAt(op.closure).entries,
          specialization: null,
          environment: {
            kind: "record",
            typeId: "",
            fields: op.fields.map(read),
          },
        };
        break;
      case "dyn.make":
        value = this.dynamicBox(act, op, read(op.value));
        break;
      case "generator.make": {
        const row = this.managed.row(type);
        if (row.kind !== "generator")
          throw new Error("generator lacks its payload descriptor");
        const callable = read(op.callable);
        budget.checkPayload(BigInt(row.payload_bytes), [
          { value: callable, type: this.managed.type(callable) },
        ]);
        return;
      }
      case "task.spawn":
      case "task.invoke": {
        const row = this.managed.row(type);
        if (row.kind !== "provider" || row.provider !== "task")
          throw new Error(
            "checked task lacks its canonical provider descriptor",
          );
        const carrier = BigInt(row.invocation_slot_bytes!);
        const children: ManagedRoot[] = [];
        if (op.op === "task.invoke") {
          if ("dyn" in op.callee) {
            const detached = this.previewDynamic(
              act,
              op.callee.receiver,
              op.callee.dyn,
            );
            if (detached) children.push(detached);
          }
          const operands = [...op.args];
          if ("receiver" in op.callee) operands.push(op.callee.receiver);
          for (const operand of operands) {
            const type = act.managedTypes.get(operand.value);
            if (type == null)
              throw new Error("task input lacks its canonical descriptor");
            const value = read(operand.value);
            children.push({
              value:
                operand.decision === "copy" || operand.decision === "snapshot"
                  ? this.managed.copy(value, type)
                  : value,
              type,
            });
          }
        }
        budget.checkPayload(
          this.managed.width(row.children[0]!) + carrier,
          children,
        );
        return;
      }
      default:
        throw new Error(`unexpected managed materialization ${op.op}`);
    }
    budget.check([{ value, type }]);
  }

  private takeEdge(act: Activation, edge: Edge): void {
    // A cancellation reaches its frame on a cancel edge with no capture first,
    // and its cleanup runs inside the window it opens.
    if (act.fault)
      act.context.actor?.budget?.claimCleanupReserve(
        act.fault.primary ?? act.fault,
      );
    // Read every argument before rebinding, so a block that branches to itself
    // with permuted parameters binds the incoming values, not the rebound ones.
    const args = edge.args.map((id) => this.refOf(act, id));
    const target = this.blockAt(act.fn, edge.to);
    for (const lease of act.managedInputs.splice(0)) lease.release();
    for (const [at, param] of target.params.entries()) {
      act.env.set(param.value, args[at] ?? ownedRef(UNIT));
    }
    act.block = target;
    act.opIndex = 0;
  }

  private callDirectory(
    act: Activation,
    term: Extract<TermV1, { op: "extern.call" }>,
    operation: DirectoryOperation,
  ): void {
    const args = term.args.map((operand) => this.boundary(act, operand));
    const result = this.directories.call(
      operation,
      args,
      term.result_resource,
      () => act.context.pendingCancellation != null || this.terminating,
    );
    if (!(result instanceof Promise)) {
      this.completeShim(act, term, result);
      return;
    }
    // Acquisitions are synchronous in the language. Retain borrowed inputs and
    // publish the new owner before the next authored cancellation safepoint.
    this.running = false;
    act.context.parked = true;
    act.context.turn!.state = "outside";
    act.context.cancel = (
      fault = { kind: "panic", message: "task cancelled", cancelled: true },
    ) => {
      act.context.pendingCancellation ??= fault;
    };
    this.scheduler.submitHost(
      act.context.id,
      result,
      (outcome) => {
        act.context.parked = false;
        act.context.fileError = outcome.error;
        this.completeShim(act, term, outcome.value);
        this.runFrame(act);
      },
      (error) => {
        throw error;
      },
    );
  }

  /** Reserve typed runtime payload before construction or replacement. Refusal
   * follows the call's existing input ownership and authored cleanup edge. */
  private checkRuntimePayload(
    act: Activation,
    term: Extract<TermV1, { op: "runtime.call" | "extern.call" | "dyn.call" }>,
    bytes: bigint,
    children: readonly ManagedRoot[],
  ): boolean {
    const budget = act.context.actor?.budget;
    if (!budget) return true;
    try {
      budget.checkPayload(bytes, children);
      return true;
    } catch (error) {
      if (!(error instanceof HeapExceeded)) throw error;
      this.failRuntimePayload(act, term, {
        kind: "trap",
        trap: "heap_exceeded",
      });
      return false;
    }
  }

  private failRuntimePayload(
    act: Activation,
    term: Extract<TermV1, { op: "runtime.call" | "extern.call" | "dyn.call" }>,
    fault: Fault,
    partial: VmValue[] = [],
  ): void {
    if (this.keepsInputs(term)) {
      // No new payload exists and none of the consuming inputs has moved.
      this.raiseFault(act, fault, term.unwind);
      return;
    }
    const operands =
      term.op === "dyn.call" ? [term.receiver, ...term.args] : term.args;
    const consumed = operands
      .filter((operand) => operand.decision === "move")
      .map((operand) => this.boundary(act, operand));
    this.running = false;
    this.closeValueAsync(
      { kind: "record", typeId: "", fields: [...consumed, ...partial] },
      this.faultText(fault),
      (cleanupFault) => {
        this.raiseFault(act, combineFaults(fault, cleanupFault)!, term.unwind);
        this.resumeContext(act.context, () => this.runFrame(act));
      },
      act.context.actor,
      act.rcOwner,
      act,
    );
  }

  /// Run a runtime or extern shim through its authored fault continuation.
  private callShim(
    act: Activation,
    term: Extract<TermV1, { op: "runtime.call" | "extern.call" }>,
    shim: RuntimeShim,
  ): void {
    const family =
      term.op === "runtime.call"
        ? this.pkg.runtime_families[term.family]?.family
        : undefined;
    const budget = act.context.actor?.budget;
    if (
      budget &&
      (family === "SinkFromEncoder" || family === "StreamFromGenerator")
    ) {
      const children = term.args.map((operand) => {
        const type = act.managedTypes.get(operand.value);
        if (type == null)
          throw new Error("stream adapter input lacks its typed descriptor");
        return { value: this.read(act, operand.value), type };
      });
      if (
        !this.checkRuntimePayload(
          act,
          term,
          children.reduce(
            (bytes, child) => bytes + this.managed.width(child.type),
            0n,
          ),
          children,
        )
      )
        return;
    }
    const args = term.args.map((operand) => this.boundary(act, operand));
    // A call that hands back its updated receiver names its value's shape as
    // the pair's second member.
    const shapeId =
      (term.op === "runtime.call" ? term.result_member_shapes?.[1] : null) ??
      term.result_shape;
    const shape =
      shapeId === null || shapeId === undefined
        ? null
        : (this.pkg.variants[shapeId] ?? null);
    let value: VmValue;
    try {
      const aggregateId = term.aggregate_result_shape;
      const aggregate =
        aggregateId == null ? null : (this.pkg.aggregates[aggregateId] ?? null);
      value = shim(this.host, args, shape, aggregate);
    } catch (error) {
      if (error instanceof CloneFailure) {
        this.keepInputs(act, term, args);
        this.unwindClone(act, error, term.unwind);
        return;
      }
      if (error instanceof ShimFault || error instanceof HeapExceeded) {
        this.keepInputs(act, term, args);
        this.raiseFault(
          act,
          error instanceof HeapExceeded
            ? { kind: "trap", trap: "heap_exceeded" }
            : { kind: "trap", trap: error.trap, message: error.message },
          term.unwind,
        );
        return;
      }
      throw error;
    }
    this.completeShim(act, term, value);
  }

  /// A runtime call whose contract keeps its inputs on failure fails before
  /// taking them, so each moved argument stays with the caller, whose unwind
  /// edge stores it back.
  private keepsInputs(term: TermV1): boolean {
    return term.op === "runtime.call" && term.keeps_inputs_on_failure === true;
  }

  private keepInputs(
    act: Activation,
    term: Extract<
      TermV1,
      { op: "runtime.call" | "extern.call" | "value.call" | "wire.codec" }
    >,
    args: VmValue[],
  ): void {
    if (!this.keepsInputs(term)) return;
    term.args.forEach((operand, index) => {
      if (operand.decision === "move")
        this.define(act, operand.value, args[index]!);
    });
  }

  private runValueProgram(
    act: Activation,
    term: Extract<TermV1, { op: "runtime.call" | "value.call" | "wire.codec" }>,
    args: VmValue[],
    iterator: ValueProgram,
  ): void {
    this.running = false;
    let initial = true;
    const resume = () => {
      act.context.cancel = undefined;
      if (initial) this.running = true;
      else this.resumeContext(act.context, () => this.runFrame(act));
    };
    const fail = (fault: Fault, extra: VmValue = UNIT) => {
      const kept = this.keepsInputs(term) ? ["move"] : [];
      const owned = args.filter((_arg, index) => {
        const decision = term.args[index]!.decision;
        return (
          ["move", "copy", "snapshot"].includes(decision) &&
          !kept.includes(decision)
        );
      });
      this.closeValueAsync(
        { kind: "vector", elementType: "", items: [...owned, extra] },
        this.faultText(fault),
        (closeFault) => {
          if (fault.kind === "panic" && fault.cancelled && closeFault)
            fault = closeFault;
          this.keepInputs(act, term, args);
          this.raiseFault(act, fault, term.unwind);
          resume();
        },
        act.context.actor,
        act.rcOwner,
        act,
      );
    };
    // Calling an authored Hash or Eq method is part of evaluating the
    // operation. Enter its frame in this turn. Cleanup may complete from
    // outside the frame loop, so only the caller and a returning callback
    // can hand their current turn to the next call.
    const next = (value: VmValue = UNIT, inline = false) => {
      let step: IteratorResult<
        import("./value-operations.js").ValueRequest,
        VmValue
      >;
      try {
        step = iterator.next(value);
        act.context.actor?.budget?.changed();
      } catch (error) {
        if (error instanceof CloneFailure) {
          fail(error.fault, {
            kind: "record",
            typeId: "",
            fields: error.partial,
          });
          return;
        }
        if (error instanceof ShimFault || error instanceof HeapExceeded) {
          // A heap refusal carries no message, as on native.
          fail(
            error instanceof HeapExceeded
              ? { kind: "trap", trap: "heap_exceeded" }
              : { kind: "trap", trap: error.trap, message: error.message },
          );
          return;
        }
        throw error;
      }
      if (step.done) {
        this.completeShim(act, term, step.value);
        resume();
      } else if (step.value.kind === "trap") {
        fail(step.value);
      } else if (step.value.kind === "fault") {
        fail({ kind: "panic", message: step.value.message });
      } else if (step.value.kind === "release") {
        const request = step.value;
        const lease =
          act.context.actor?.budget ||
          act.context.generator ||
          act.context.retainsTransferableFrame
            ? this.retainCleanup(
                act,
                (request.retained ?? [request.value]).map((value, index) => ({
                  value,
                  type: Array.isArray(request.retainedType)
                    ? request.retainedType[index % 2]!
                    : (request.retainedType ?? this.managed.type(value)),
                })),
              )
            : undefined;
        this.closeValueAsync(
          request.value,
          this.pipeFault(act),
          (fault) => {
            lease?.release();
            if (fault) {
              if (term.op !== "runtime.call" || !term.releases_contents) {
                fail(fault, request.onFault);
                return;
              }
              // The shared contract republishes the receiver and result owners
              // before SIR dispatches a failure from releasing their contents.
              act.fault ??= fault;
            }
            next();
          },
          act.context.actor,
          act.rcOwner,
          act,
        );
      } else {
        const request = step.value;
        const child = this.invokeFrame(
          act.context.actor,
          request.callee,
          request.args,
          (result) => next(result, true),
          fail,
          act.rcOwner,
          inline,
          act,
        );
        act.context.cancel = (fault) => child.cancel?.(fault);
      }
    };
    next(UNIT, true);
    initial = false;
  }

  private structuralFormat(
    act: Activation,
    term: Extract<TermV1, { op: "runtime.call" }>,
  ): void {
    if (term.structural == null)
      throw new Error("StructuralFormat has no checked recipe");
    const renderer = new StructuralRenderer(
      this.pkg.structural_render ?? [],
      term.structural,
      this.boundary(act, term.args[0]!),
    );
    this.running = false;
    const continueRendering = () => {
      const next = renderer.next();
      if (typeof next === "string") {
        this.completeShim(act, term, stringValue(next));
        this.resumeContext(act.context, () => this.runFrame(act));
        return;
      }
      const callback = this.invokeFrame(
        act.context.actor,
        next.callee,
        [next.value],
        (value) => {
          renderer.append(value);
          continueRendering();
        },
        (fault) => {
          this.raiseFault(act, fault, term.unwind);
          this.resumeContext(act.context, () => this.runFrame(act));
        },
        act.context.actor?.rcOwner ?? null,
        false,
        undefined,
        act,
      );
      act.context.cancel = (fault) => callback.cancel?.(fault);
    };
    continueRendering();
  }

  /// A shim returned: bind the call's result on its normal edge and continue.
  private completeShim(
    act: Activation,
    term: TermV1 & Pick<Extract<TermV1, { op: "call" }>, "result" | "normal">,
    value: VmValue,
  ): void {
    if (!term.normal) {
      throw new Error(
        `${term.op} with a "never" result cannot return in the sandbox`,
      );
    }
    if (term.result && term.result !== "never") {
      try {
        this.define(act, term.result.value, value);
      } catch (error) {
        if (!(error instanceof HeapExceeded)) throw error;
        this.closeValueAsync(
          value,
          error.message,
          (fault) => {
            this.raiseFault(
              act,
              combineFaults({ kind: "trap", trap: "heap_exceeded" }, fault)!,
              "unwind" in term ? term.unwind : null,
            );
          },
          act.context.actor,
          act.rcOwner,
        );
        return;
      }
    }
    this.takeEdge(act, term.normal);
  }

  private sweepRcOwner(
    owner: RcOwner,
    actor: ActorInstance | null,
    done: (fault: Fault | null) => void,
  ): void {
    let firstFault: Fault | null = null;
    let count = 0;
    const byType = new Map<string, number>();
    const schedule = (work: () => void) =>
      this.scheduler.enqueue(actor?.id ?? "actor:root", work);
    const next = () => {
      const blocks = owner.blocks;
      owner.blocks = new Set();
      if (!blocks.size) {
        owner.closed = true;
        if (actor && count)
          this.trace.snapshot("actor.rc_sweep", {
            actor_id: actor.id,
            rc_sweep: {
              count: String(count),
              by_type: [...byType]
                .sort(([a], [b]) => a.localeCompare(b))
                .map(([type_name, amount]) => ({
                  type_name,
                  count: String(amount),
                })),
            },
          });
        done(firstFault);
        return;
      }
      const marking = blocks.values();
      const payloads = blocks.values();
      let remaining = 64;
      const release = () => {
        if (!remaining--) {
          remaining = 64;
          schedule(release);
          return;
        }
        const item = payloads.next();
        if (item.done) {
          schedule(next);
          return;
        }
        const cell = item.value;
        const payload = cell.value;
        let payloadLease: ManagedLease | undefined;
        if (actor?.budget && cell.managedPayload != null)
          payloadLease = actor.budget.retain({
            value: payload,
            type: cell.managedPayload,
            slots: true,
            identity: cell,
          });
        cell.managedLease?.release();
        cell.managedLease = undefined;
        cell.value = UNIT;
        blocks.delete(cell);
        this.closeValueAsync(
          payload,
          this.faultText(firstFault),
          (fault) => {
            payloadLease?.release();
            firstFault = combineFaults(firstFault, fault);
            release();
          },
          actor,
          owner,
        );
      };
      const mark = () => {
        for (let i = 0; i < 64; i++) {
          const item = marking.next();
          if (item.done) {
            release();
            return;
          }
          const cell = item.value;
          cell.dying = true;
          cell.refs = 0;
          cell.owner = null;
          count += 1;
          byType.set(cell.typeName, (byType.get(cell.typeName) ?? 0) + 1);
        }
        schedule(mark);
      };
      mark();
    };
    next();
  }

  private finishConstruction(act: Activation, done: () => void): boolean {
    if (!act.fn.actor_construction || !act.rcOwner) return false;
    const owner = act.rcOwner;
    act.rcOwner = null;
    this.running = false;
    this.sweepRcOwner(owner, act.context.actor, (fault) => {
      act.fault = combineFaults(act.fault, fault);
      done();
      const current = this.current;
      this.resumeContext(current.context, () => this.runFrame(current));
    });
    return true;
  }

  private returnFrom(act: Activation, value: VmValue): void {
    if (
      this.finishConsumedCallable(act, value, () => this.returnFrom(act, value))
    )
      return;
    if (this.finishConstruction(act, () => this.returnFrom(act, value))) return;
    const caller = act.caller;
    if (!caller) {
      this.running = false;
      let reply: ManagedLease | undefined;
      if (
        act.context.reply &&
        act.context.actor?.budget &&
        act.block.term.op === "return" &&
        act.block.term.value
      ) {
        const type = act.managedTypes.get(act.block.term.value.value);
        if (type == null)
          throw new Error("actor reply lacks its managed descriptor");
        try {
          if (type != null)
            reply = act.context.actor.budget.retain({
              value,
              type,
              slots: true,
            });
        } catch (error) {
          if (!(error instanceof HeapExceeded)) throw error;
          // The refusal carries the returning handler's frames.
          const refused: Fault = { kind: "trap", trap: "heap_exceeded" };
          this.captureFault(act, refused);
          this.closeValueAsync(
            value,
            error.message,
            (fault) => {
              for (const lease of act.managedInputs.splice(0)) lease.release();
              act.context.failed(combineFaults(refused, fault)!);
            },
            act.context.actor,
            act.rcOwner,
          );
          return;
        }
      }
      const inputs = act.managedInputs.splice(0);
      act.context.returned(value, () => {
        reply?.release();
        for (const lease of inputs) lease.release();
      });
      return;
    }
    if (!act.normal) {
      throw new Error(
        `${act.fn.name}: returned from a call with a "never" result`,
      );
    }
    if (act.erasedHandback) {
      if (value.kind !== "record" || value.fields.length !== 2) {
        throw new Error(`${act.fn.name}: invalid erased receiver dual return`);
      }
      this.handBackDynamic(act, act.erasedHandback, value.fields[1]!);
      value = value.fields[0]!;
    }
    // The result is defined on the normal edge, like a block parameter, so it
    // is in scope for that edge's arguments.
    if (act.result && act.result !== "never") {
      this.define(caller, act.result.value, value);
    }
    this.current = caller;
    this.takeEdge(caller, act.normal);
    for (const lease of act.managedInputs.splice(0)) lease.release();
  }

  private unwindClone(
    act: Activation,
    error: CloneFailure,
    unwind: Edge | null,
  ): void {
    this.releaseForFrame(
      act,
      { kind: "record", typeId: "", fields: error.partial },
      (cleanup) =>
        this.raiseFault(act, combineFaults(error.fault, cleanup)!, unwind),
    );
  }

  /** Clone is a non-suspending call. Run its checked body to completion
   * before publishing any replacement storage, including when a collection
   * invokes the recipe for one of its elements. */
  private cloneConcrete(implementation: number, source: VmValue): VmValue {
    const caller = this.current;
    const running = this.running;
    const building = this.building;
    this.building = [];
    let result: VmValue | undefined;
    let failure: Fault | undefined;
    try {
      const context = this.invokeFrame(
        caller.context.actor,
        implementation,
        [source],
        (value) => {
          result = value;
        },
        (fault) => {
          failure = fault;
        },
        caller.rcOwner,
        true,
        caller,
      );
      // A non-waiting body can still have ready continuations, for example
      // after Hash or Eq callbacks or a scope with no outstanding children.
      // Complete only this call's work before publishing the new owner.
      const steps: Array<() => void> = [];
      context.copySteps = steps;
      context.copiedFor = caller;
      this.runFrame(this.current);
      while (steps.length) steps.shift()!();
    } finally {
      this.settleCopy();
      this.building = building;
      this.current = caller;
      this.running = running;
    }
    if (failure) throw new CloneFailure(failure);
    if (!result) throw new Error("a concrete Clone cannot suspend");
    const budget = caller.context.actor?.budget;
    if (budget)
      building.push(
        budget.retain({ value: result, type: this.managed.type(source) }),
      );
    return result;
  }

  private dynamicBox(
    act: Activation,
    op: Extract<OpV1, { op: "dyn.make" }>,
    value: VmValue,
  ): VmDyn {
    return dynamicValue(
      op.vtable,
      this.pkg.vtables[op.vtable]!.shared === true,
      value,
      act.managedTypes.get(op.value),
    );
  }

  private handBackDynamic(act: Activation, owner: VmDyn, value: VmValue): void {
    owner.storage.value = value;
    act.context.actor?.budget?.changed();
  }

  private previewDynamic(
    act: Activation,
    operand: BoundaryOperand,
    slot: number,
  ): ManagedRoot | undefined {
    const owner = this.read(act, operand.value);
    if (owner.kind !== "dyn") throw new Error("missing dynamic receiver");
    const { receiver } = this.dynamicEntry(owner, slot);
    if (
      (receiver === "borrow_mut" || receiver === "move") &&
      owner.storage.owners > 1
    )
      return this.managed.detachedDynamic(owner);
    return undefined;
  }

  private dynamicEntry(receiver: VmDyn, slot: number) {
    const table =
      this.pkg.vtables[receiver.vtable] ??
      this.pkg.vtables.find((table) => table.id === receiver.vtable);
    const entry = table?.slots.find((entry) => entry.slot === slot);
    if (!entry)
      throw new Error(`vtable ${receiver.vtable} has no slot ${slot}`);
    return entry;
  }

  /** Reserve the new slot while an authored clone constructs its own child
   * graph. That graph may differ in size from the source. */
  private withPayloadReservation<T>(
    act: Activation,
    owner: VmDyn,
    build: () => T,
  ): T {
    const reservation = this.payloadReservation(act, owner);
    let built: T;
    try {
      built = build();
    } finally {
      reservation?.release();
    }
    act.context.actor?.budget?.changed();
    return built;
  }

  private payloadReservation(
    act: Activation,
    owner: VmDyn,
  ): ManagedLease | undefined {
    const payload = owner.storage.managedPayload;
    return act.context.actor?.budget && payload != null
      ? this.retainCleanup(act, [{ value: UNIT, type: payload, slots: true }])
      : undefined;
  }

  /** The source's `.clone()` of a trait object: a box of its own holding
   * the payload's Clone. A failed clone leaves the source untouched. */
  private cloneDynamic(act: Activation, source: VmDyn): VmDyn {
    const value = this.withPayloadReservation(act, source, () =>
      cloneValue(source.storage.value),
    );
    return {
      kind: "dyn",
      vtable: source.vtable,
      storage: { ...source.storage, owners: 1, value },
    };
  }

  /** The authored Clone a copy of `value` runs first, if any. */
  private authoredClone(value: VmValue): number | undefined {
    if ((value.kind !== "record" && value.kind !== "enum") || !value.cloneImpl)
      return undefined;
    return this.managed.row(this.managed.type(value)).clone_impl ?? undefined;
  }

  /** Run an authored Clone as an ordinary frame called by `act`, so a
   * recursion through Clone reaches the frame limit as a direct recursion
   * does, rather than nesting on the host's stack. `act` stops here and
   * resumes once `done` or `failed` has settled where it goes next; `failed`
   * reports whether `act` itself still runs. */
  private cloneInFrame(
    act: Activation,
    implementation: number,
    source: VmValue,
    done: (value: VmValue) => void,
    failed: (fault: Fault) => boolean,
  ): void {
    this.running = false;
    const resume = () =>
      this.resumeContext(act.context, () => this.runFrame(act));
    const context = this.invokeFrame(
      act.context.actor,
      implementation,
      [source],
      (value) => {
        const budget = act.context.actor?.budget;
        if (budget)
          this.building.push(
            budget.retain({ value, type: this.managed.type(source) }),
          );
        done(value);
        resume();
      },
      (fault) => {
        if (failed(fault)) resume();
      },
      act.rcOwner,
      true,
      act,
    );
    // Its polls answer to the copying function's deferred regions and
    // cancellation, as the copy belongs to that function.
    context.copiedFor = act;
  }

  /** The value a copying materialization copies, for those that copy one
   * existing value whole. */
  private copiedSource(act: Activation, op: OpV1): VmValue | undefined {
    switch (op.op) {
      case "copy_value":
        return this.read(act, op.source);
      case "load.copy":
        return readRef(this.placeRef(act, op.place));
      case "tuple.get":
        return fieldsOf(this.read(act, op.tuple))[op.index];
      case "aggregate.project_copy":
        return fieldsOf(this.read(act, op.aggregate))[op.field];
      case "variant.project_copy":
        return payloadOf(this.read(act, op.source))[op.field];
      default:
        return undefined;
    }
  }

  /** A checked copy whose value has an authored Clone runs it as a frame of
   * its own. Returns false when the copy runs none first and completes
   * inline. */
  private materializeInFrame(
    act: Activation,
    term: Extract<TermV1, { op: "materialize" }>,
  ): boolean {
    const op = term.operation;
    const dynamic = op.op === "dyn.clone" ? this.read(act, op.source) : null;
    if (dynamic && (dynamic.kind !== "dyn" || dynamic.closed))
      throw new Error("missing trait object to clone");
    const source =
      dynamic?.kind === "dyn"
        ? dynamic.storage.value
        : this.copiedSource(act, op);
    const implementation = source && this.authoredClone(source);
    if (implementation == null || !("dst" in op)) return false;
    const reservation =
      dynamic?.kind === "dyn" ? this.payloadReservation(act, dynamic) : null;
    this.cloneInFrame(
      act,
      implementation,
      source!,
      (value) => {
        reservation?.release();
        let result = value;
        if (dynamic?.kind === "dyn") {
          act.context.actor?.budget?.changed();
          result = {
            kind: "dyn",
            vtable: dynamic.vtable,
            storage: { ...dynamic.storage, owners: 1, value },
          };
        }
        this.define(act, op.dst, result);
        if (op.op === "dyn.clone" && this.host.observe.hot) {
          const type = act.managedTypes.get(op.source);
          if (type != null) this.managed.produced({ value: result, type });
        }
        this.takeEdge(act, term.normal);
      },
      (fault) => {
        reservation?.release();
        // As when the copy is refused before taking its inputs: the clone
        // body supplied the fault the checked failure block would raise.
        const failure = this.blockAt(act.fn, term.failure.to).term;
        if (failure.op !== "checked_raise")
          throw new Error("checked copy has no raising failure block");
        this.raiseFault(act, fault, failure.cleanup);
        return failure.cleanup != null;
      },
    );
    return true;
  }

  /** Detach a shared receiver whose payload has an authored Clone by
   * running it as a frame of its own. The call's terminator runs again once
   * the receiver is unique. Returns false when the detach runs no authored
   * Clone first and completes inline. */
  private detachInFrame(
    act: Activation,
    term: Extract<TermV1, { op: "dyn.call" }>,
    owner: VmDyn,
  ): boolean {
    const implementation = this.authoredClone(owner.storage.value);
    if (implementation == null) return false;
    const reservation = this.payloadReservation(act, owner);
    const old = owner.storage;
    this.cloneInFrame(
      act,
      implementation,
      old.value,
      (value) => {
        reservation?.release();
        owner.storage = { ...old, owners: 1, value };
        old.owners--;
        act.context.actor?.budget?.changed();
        if (this.host.observe.hot) {
          const type = act.managedTypes.get(term.receiver.value);
          if (type != null) this.managed.produced({ value: owner, type });
        }
      },
      (fault) => {
        reservation?.release();
        this.failRuntimePayload(act, term, fault);
        return false;
      },
    );
    return true;
  }

  /** Establish uniqueness before moving the receiver or its arguments.
   * A failed concrete clone leaves the original owners untouched. */
  private dynamicBoundary(
    act: Activation,
    operand: BoundaryOperand,
    slot: number,
  ) {
    const owner = this.read(act, operand.value);
    if (owner.kind !== "dyn" || owner.closed)
      throw new Error("missing dynamic receiver");
    const entry = this.dynamicEntry(owner, slot);
    if (
      (entry.receiver === "borrow_mut" || entry.receiver === "move") &&
      owner.storage.owners > 1
    ) {
      this.withPayloadReservation(act, owner, () => mutableDynamic(owner));
      if (this.host.observe.hot) {
        const type = act.managedTypes.get(operand.value);
        if (type != null) this.managed.produced({ value: owner, type });
      }
    }
    const result = this.boundary(act, operand);
    if (result.kind !== "dyn") throw new Error("missing dynamic receiver");
    return { owner: result, entry };
  }

  /** A consuming slot takes the unique payload without destroying it. */
  private erasedReceiver(
    act: Activation,
    operand: BoundaryOperand,
    owner: VmDyn,
    decision: BoundaryDecision,
  ): VmValue {
    if (owner.closed) throw new Error("released dynamic receiver");
    switch (decision) {
      case "copy":
      case "snapshot":
        return cloneValue(owner.storage.value);
      case "borrow":
      case "borrow_mut":
        return owner.storage.value;
      case "move":
        if (operand.decision !== "move") this.invalidate(act, operand.value);
        releaseDynamic(owner);
        this.passOn(act, owner.storage.value);
        return owner.storage.value;
    }
  }

  /// Re-raise in the spawning delivery without changing the lifecycle
  /// diagnostic retained by the child or its cleanup budget.
  private raiseConstructionFault(
    act: Activation,
    fault: Fault,
    unwind: Edge | null,
  ): void {
    const stage = act.context.stage;
    this.raiseFault(
      act,
      stage === undefined
        ? fault
        : { ...fault, primary: fault.primary ?? fault, stage },
      unwind,
    );
    // With no unwind edge raiseFault has already ended the context.
    // Replaying the spawn would read the transferred config a second time.
    if (unwind) this.resumeContext(act.context, () => this.runFrame(act));
  }

  /// Raise a fault at a call site: enter the named unwind edge, or end the
  /// program when the call names none.
  private raiseFault(act: Activation, fault: Fault, unwind: Edge | null): void {
    this.captureFault(act, fault);
    if (!unwind) {
      this.running = false;
      this.settleCancellation(act, fault);
      act.context.failed(fault);
      return;
    }
    act.fault = fault;
    this.takeEdge(act, unwind);
  }

  private resumeUnwind(act: Activation, handback: VmValue | null): void {
    if (act.fault) this.captureFault(act, act.fault);
    if (
      this.finishConsumedCallable(act, null, () =>
        this.resumeUnwind(act, handback),
      )
    )
      return;
    if (this.finishConstruction(act, () => this.resumeUnwind(act, handback)))
      return;
    const fault = act.fault;
    if (!fault) {
      throw new Error(`${act.fn.name}: resume_unwind with no pending fault`);
    }
    const caller = act.caller;
    if (!caller) {
      this.running = false;
      this.settleCancellation(act, fault);
      act.context.failed(fault, handback);
      for (const lease of act.managedInputs.splice(0)) lease.release();
      return;
    }
    if (!act.unwind) {
      throw new Error(
        `${act.fn.name}: unwound into a call that names no unwind edge`,
      );
    }
    // A failing `var self` method hands its receiver back, defined on the
    // unwind edge like a result on the normal edge.
    if ((handback === null) !== !(act.handback || act.erasedHandback)) {
      throw new Error(
        `${act.fn.name}: receiver handback disagrees with its call`,
      );
    }
    if (handback !== null && act.handback) {
      this.define(caller, act.handback.value, handback);
    }
    if (handback !== null && act.erasedHandback) {
      this.handBackDynamic(act, act.erasedHandback, handback);
    }
    caller.fault = fault;
    this.current = caller;
    this.takeEdge(caller, act.unwind);
    for (const lease of act.managedInputs.splice(0)) lease.release();
  }

  private finishConsumedCallable(
    act: Activation,
    value: VmValue | null,
    done: () => void,
  ): boolean {
    const callable = act.consumedCallable;
    if (!callable) return false;
    act.consumedCallable = undefined;
    this.running = false;
    this.closeValueAsync(
      callable,
      this.faultText(act.fault),
      (fault) => {
        act.fault = combineFaults(act.fault, fault);
        const resume = () => {
          if (value !== null && act.fault) this.resumeUnwind(act, null);
          else done();
          const current = this.current;
          this.resumeContext(current.context, () => this.runFrame(current));
        };
        // A successful body result is not observable until receiver cleanup
        // succeeds. A cleanup fault must release that unpublished result.
        if (value !== null && act.fault)
          this.closeValueAsync(
            value,
            this.faultText(act.fault),
            (resultFault) => {
              act.fault = combineFaults(act.fault, resultFault);
              resume();
            },
            act.context.actor,
            act.rcOwner,
          );
        else resume();
      },
      act.context.actor,
      act.rcOwner,
    );
    return true;
  }

  /** Capture once, before the adapter opens a file or starts a transfer. */
  private ioDeadline(act: Activation): number {
    const cap = act.context.ioDeadline;
    return Math.min(
      this.requestDeadline(act) ?? Infinity,
      cap === undefined ? Infinity : Number(cap) / 1_000_000,
    );
  }

  /** Do not release a borrowed owner until its producer has become quiescent.
   * Cancellation still follows the scope edge. A request or operation timeout
   * instead resumes with the operation's own error carrier. */
  private awaitIo(
    act: Activation,
    term: Extract<TermV1, { op: "suspend" }>,
    deadline: number,
    submit: (stopped: () => boolean) => Promise<BrowserIoResult>,
    timeout: () => VmValue,
    success: (value: VmValue) => VmValue,
  ): void {
    const wake = this.park(act, term);
    const cancel = act.context.cancel!;
    let stopped = act.context.pendingCancellation ?? this.scopeDeadline(act);
    if (stopped) {
      cancel(stopped);
      return;
    }
    let expired = deadline <= this.trace.virtualTimeMs;
    if (expired) {
      wake(timeout());
      return;
    }
    // Offloads own their arguments and return plain data. They can finish
    // after the caller resumes without writing to its error slot or frame.
    const copied = term.kind === "Offload";
    const removeTimer =
      deadline === Infinity
        ? undefined
        : this.scheduler.at(deadline, () => {
            expired = true;
            if (copied) {
              act.context.cancel = cancel;
              wake(timeout());
            }
          });
    act.context.cancel = (
      fault = { kind: "panic", message: "task cancelled", cancelled: true },
    ) => {
      stopped ??= fault;
      if (copied) {
        removeTimer?.();
        act.context.cancel = cancel;
        cancel(stopped);
      }
    };
    this.scheduler.submitHost(
      act.context.id,
      submit(() => !!stopped || this.terminating || expired),
      (outcome) => {
        if (copied && (stopped || expired)) return;
        removeTimer?.();
        act.context.cancel = cancel;
        if (stopped || expired) {
          const fault = stopped;
          this.closeValueAsync(
            outcome.value,
            null,
            (releaseFault) => {
              if (fault || releaseFault)
                cancel(combineFaults(fault ?? null, releaseFault)!);
              else wake(timeout());
            },
            act.context.actor,
            act.rcOwner,
            act,
          );
          return;
        }
        act.context.fileError = outcome.error;
        wake(success(outcome.value));
      },
      (error) => {
        throw error;
      },
    );
  }

  private suspend(
    act: Activation,
    input: Extract<TermV1, { op: "suspend" }>,
  ): void {
    const registration = resolveSuspension(input);
    if (registration.kind === "refused")
      throw new Error(
        `suspension ${registration.capability} was refused after admission`,
      );
    const term = registration.term;
    switch (term.kind) {
      case "Yield": {
        const generator = act.context.generator;
        if (!generator || !generator.receive)
          throw new Error("yield has no generator consumer");
        generator.frame = act;
        const value = this.boundary(act, term.inputs[0]!);
        const wake = this.park(act, term);
        generator.resume = () => wake(UNIT);
        const receive = generator.receive;
        generator.receive = undefined;
        receive(value, null);
        return;
      }
      case "GeneratorNext": {
        const generator = this.generatorFor(
          this.boundary(act, term.inputs[0]!),
        );
        const wake = this.park(act, term);
        const receive = (value: VmValue | null, fault: Fault | null) => {
          this.releaseGenerator(generator);
          if (value === null) this.takeGeneratorFault(generator);
          if (fault) wake(UNIT, fault);
          else
            wake(
              this.variant(
                term.result_shape,
                value === null ? "OptionNone" : "OptionSome",
                value === null ? [] : [value],
              ),
            );
        };
        if (generator.done) {
          receive(null, generator.fault);
          return;
        }
        if (generator.receive)
          throw new Error("generator already has a pending next");
        generator.receive = receive;
        this.driveGenerator(generator, act.context);
        const cancel = act.context.cancel;
        act.context.cancel = (fault) => {
          generator.receive = undefined;
          this.closeGenerator(generator, act.context, (closeFault) =>
            cancel?.(closeFault ?? fault),
          );
        };
        if (generator.started) {
          const resume = generator.resume;
          generator.resume = undefined;
          if (!resume) throw new Error("generator has no suspended yield");
          resume();
        } else {
          // A consumer cancelled before this body runs closes it unstarted.
          this.scheduler.enqueue(generator.id, () => {
            if (generator.done) return;
            generator.started = true;
            this.runFrame(generator.frame);
          });
        }
        this.parkInTurn(act, "next", [], [generator]);
        return;
      }
      case "StreamSend": {
        const sink = this.boundary(act, term.inputs[0]!);
        const value = this.boundary(act, term.inputs[1]!);
        const type = act.managedTypes.get(term.inputs[1]!.value);
        if (type == null)
          throw new Error("stream write lacks its typed input descriptor");
        // The native operation owns one aligned input slot until accepted or
        // terminal cleanup, independently of the receiving queue's slot.
        const wake = this.park(act, term);
        try {
          act.managedInputs.push(
            this.retainRoots(
              [{ value, type, slots: true, identity: {} }],
              act.context.actor?.budget,
            ),
          );
        } catch (error) {
          if (!(error instanceof HeapExceeded)) throw error;
          const refused: Fault = { kind: "trap", trap: "heap_exceeded" };
          this.closeValueAsync(
            value,
            error.message,
            (fault) => wake(UNIT, combineFaults(refused, fault)),
            act.context.actor,
            act.rcOwner,
            act,
          );
          return;
        }
        const cancel = act.context.cancel;
        let submitting = true;
        const stop = this.sendStream(
          sink,
          value,
          term.detail.park,
          act.context.actor,
          (status, fault) => {
            if (status === 0)
              for (const lease of act.managedInputs.splice(0)) lease.release();
            // A write accepted on the first poll wakes the reader without
            // yielding this turn. Only a blocked sender needs another turn.
            wake(UNIT, fault, status, submitting && status === 0);
          },
          act.rcOwner,
        );
        submitting = false;
        if (this.running) return;
        act.context.cancel = (
          fault = { kind: "panic", message: "task cancelled", cancelled: true },
        ) => {
          stop(fault, (closeFault) => cancel?.(closeFault ?? fault));
        };
        return;
      }
      case "StreamNext": {
        const stream = this.boundary(act, term.inputs[0]!);
        if (stream.kind !== "stream") throw new TypeError("expected a stream");
        // Only a delivered item consumes a slot. An empty try_recv or a
        // losing select arm must leave the next read available.
        const wrap = (item: VmValue | null) =>
          this.variant(
            term.result_shape,
            item === null ? "OptionNone" : "OptionSome",
            item === null ? [] : [item],
          );
        const option = (item: VmValue | null) => {
          if (item !== null && stream.remaining !== undefined)
            stream.remaining--;
          return wrap(item);
        };
        if (stream.remaining === 0n) {
          if (term.result && term.result !== "never")
            this.define(act, term.result.value, option(null));
          this.takeEdge(act, term.resumes[0]!);
          return;
        }
        const adapter = this.generatorStreams.get(stream.channelId);
        if (adapter) {
          this.receiveGeneratorStream(act, term, adapter, option);
          return;
        }
        const source = this.pipes.source(stream);
        if (source) {
          this.receiveFileStream(act, term, stream, source, wrap);
          return;
        }
        if (term.result && term.result !== "never") {
          const result = term.result;
          try {
            if (
              this.pipes.claimWatchState(stream, term.detail.park, (item) => {
                this.define(act, result.value, option(item));
              })
            ) {
              this.takeEdge(act, term.resumes[0]!);
              return;
            }
          } catch (error) {
            if (!(error instanceof HeapExceeded)) throw error;
            act.fault = { kind: "trap", trap: "heap_exceeded" };
            this.takeEdge(act, term.unwind!);
            return;
          }
        }
        let cancelWait = () => {};
        let cancelDeadline: (() => void) | undefined;
        let releaseEnvelope = () => {};
        const wake = this.park(
          act,
          term,
          () => {
            if (producer) {
              producer.reading = false;
              this.pipes.pauseStart(stream);
            }
            cancelDeadline?.();
            cancelWait();
          },
          undefined,
          () => releaseEnvelope(),
        );
        const producer = this.actorStreams.get(this.pipes.identity(stream));
        if (producer) {
          producer.reader = this.waitOwner(act.context);
          producer.reading = true;
          const deadline = act.context.requestDeadline;
          if (deadline !== undefined && this.pipes.awaitsStreamResult(stream)) {
            const expire = () => this.pipes.expireStreamResult(stream);
            if (deadline <= this.trace.virtualTimeMs) expire();
            else cancelDeadline = this.scheduler.at(deadline, expire);
          }
          this.pipes.start(stream);
        }
        cancelWait = this.pipes.receive(
          stream,
          term.detail.park,
          (value, fault, released) => {
            cancelDeadline?.();
            releaseEnvelope = released ?? (() => {});
            if (fault !== null) wake(UNIT, { kind: "panic", message: fault });
            else wake(option(value));
          },
        );
        if (producer && act.context.parked) {
          this.parkInTurn(act, "stream read", [producer.target], [], (fault) =>
            wake(UNIT, fault),
          );
        } else if (act.context.parked) act.context.waitingOnPipe = stream;
        return;
      }
      case "Await": {
        const handle = this.boundary(act, term.inputs[0]!);
        const task = this.taskFor(handle);
        let unwatch = () => {};
        let resultLease: ManagedLease | undefined;
        const wake = this.park(
          act,
          term,
          () => unwatch(),
          undefined,
          () => {
            resultLease?.release();
            task.handles.delete(handle);
            this.managed.retire(handle);
            task.budget?.changed();
            this.releaseUnheld(task);
            this.releaseTaskState(task);
          },
        );
        act.context.waitingOnTasks = [task];
        const ready = () => {
          if (!task.done) {
            // A completion call is the turn's wait on its actor; any other
            // task waits for itself.
            if (task.close)
              this.parkInTurn(act, "ask", [task.actorTarget], [], (fault) =>
                wake(UNIT, fault),
              );
            else this.parkInTurn(act, "await", [], []);
            return;
          }
          if (task.fault) wake(UNIT, task.fault);
          else {
            const value = task.value;
            resultLease = this.retainTaskResult(
              task,
              act.context.actor?.budget,
            );
            task.value = UNIT;
            task.taken = true;
            wake(value);
          }
        };
        task.changed.push(ready);
        unwatch = () => {
          const index = task.changed.indexOf(ready);
          if (index >= 0) task.changed.splice(index, 1);
        };
        ready();
        return;
      }
      case "Join": {
        const group = act.scopes.get(term.detail.scope);
        if (!group) throw new Error("join has no task scope");
        group.joining = true;
        const wake = this.park(act, term);
        act.context.waitingOnTasks = group.tasks;
        const cancel = act.context.cancel!;
        let cancellation: Fault | null = null;
        const mode = term.detail.mode;
        if (mode !== "wait")
          for (const task of group.tasks) if (!task.done) task.cancel();
        let collected = false;
        // A `close` of a result ends on its own, so the turn isn't stuck while
        // one runs.
        const wait = () => {
          const turn = act.context.turn!;
          if (!group.settling) this.parkInTurn(act, "join", [], []);
          else if (turn.state !== "running") turn.state = "outside";
        };
        const ready = () => {
          if (group.settling || group.tasks.some((task) => !task.done)) {
            wait();
            return;
          }
          // The join owns every result nobody took. It closes them before it
          // reports, so a `close` that fails reaches the scope's own fault.
          if (!collected) {
            collected = true;
            for (const task of [...group.tasks])
              if (task.done && !task.taken && !task.fault && !task.close)
                this.releaseResult(group, task, () => {});
            if (group.settling) {
              wait();
              return;
            }
          }
          const cleanup = group.cleanupFault;
          group.cleanupFault = null;
          const failure =
            group.deadline ??
            group.tasks.find(
              (task) =>
                task.fault &&
                !(task.fault.kind === "panic" && task.fault.cancelled),
            )?.fault ??
            null;
          if (cancellation) {
            cancel(
              combineFaults(combineFaults(cancellation, failure), cleanup)!,
            );
            return;
          }
          if (mode === "propagate_fault") {
            // The unwind already carries the scope's primary fault. A
            // cancellation alone must yield to a descendant's cleanup fault.
            if (act.fault?.kind === "panic" && act.fault.cancelled && failure)
              act.fault = combineFaults(act.fault, failure);
            act.fault = combineFaults(act.fault, cleanup);
            wake(UNIT);
          } else wake(UNIT, combineFaults(failure, cleanup));
        };
        // Cancellation requests descendant cleanup; it cannot bypass the
        // join barrier and let the parent retire their captured resources.
        act.context.cancel = (
          fault = { kind: "panic", message: "task cancelled", cancelled: true },
        ) => {
          cancellation ??= fault;
          for (const task of group.tasks) if (!task.done) task.cancel();
          ready();
        };
        group.changed.push(ready);
        ready();
        return;
      }
      case "Select": {
        const values = term.inputs.map((input) => this.boundary(act, input));
        const hasTimeout = term.detail.has_timeout;
        const sources = hasTimeout ? values.slice(0, -1) : values;
        const unwatch: Array<() => void> = [];
        const wake = this.park(act, term, () =>
          unwatch.forEach((remove) => remove()),
        );
        if (!hasTimeout && sources.every((source) => source.kind !== "stream"))
          act.context.waitingOnTasks = sources.map((source) =>
            this.taskFor(source),
          );
        let cancelTimer: (() => void) | undefined;
        const deadline = act.context.requestDeadline;
        const expired = (stream: VmValue) =>
          deadline !== undefined &&
          deadline <= this.trace.virtualTimeMs &&
          this.pipes.awaitsStreamResult(stream);
        const choose = () => {
          const ready: Array<{ index: number; order: number }> = [];
          for (const [index, value] of sources.entries()) {
            if (value.kind === "stream" && value.remaining === 0n) {
              ready.push({ index, order: 0 });
            } else if (value.kind === "stream") {
              const adapter = this.generatorStreams.get(value.channelId);
              if (adapter) this.pollGeneratorStream(adapter, act.context);
              const readable = adapter
                ? adapter.pending !== null ||
                  adapter.generator.done ||
                  adapter.closed
                : this.pipes.readable(value) || expired(value);
              if (readable) ready.push({ index, order: 0 });
            } else {
              const task = this.taskFor(value);
              if (task.done) ready.push({ index, order: task.completedAt });
            }
            if (ready.length && term.detail.order !== "completion") break;
          }
          if (term.detail.order === "completion")
            ready.sort((a, b) => a.order - b.order);
          if (ready[0]) {
            cancelTimer?.();
            wake({ kind: "i64", value: BigInt(ready[0].index) });
          } else {
            this.parkSelection(act, sources, hasTimeout, (fault) =>
              wake(UNIT, fault),
            );
          }
        };
        if (hasTimeout) {
          const duration = values[values.length - 1];
          if (duration?.kind !== "i64")
            throw new Error("selection timeout is not a duration");
          cancelTimer = this.scheduler.after(duration.value, () =>
            wake({ kind: "i64", value: BigInt(sources.length) }),
          );
        }
        for (const value of sources) {
          let armReady = false;
          if (value.kind === "stream" && value.remaining === 0n) {
            armReady = true;
          } else if (value.kind === "stream") {
            const adapter = this.generatorStreams.get(value.channelId);
            if (adapter) {
              this.pollGeneratorStream(adapter, act.context);
              adapter.observers.add(choose);
              unwatch.push(() => {
                adapter.observers.delete(choose);
                this.releaseGenerator(adapter.generator);
              });
              armReady =
                adapter.pending !== null ||
                adapter.generator.done ||
                adapter.closed;
            } else {
              const producer = this.actorStreams.get(
                this.pipes.identity(value),
              );
              if (producer) {
                producer.reader = this.waitOwner(act.context);
                producer.reading = true;
                unwatch.push(() => {
                  producer.reading = false;
                  this.pipes.pauseStart(value);
                });
                if (
                  deadline !== undefined &&
                  this.pipes.awaitsStreamResult(value) &&
                  !expired(value)
                )
                  unwatch.push(this.scheduler.at(deadline, choose));
                if (!expired(value)) this.pipes.start(value);
              }
              unwatch.push(this.pipes.observe(value, choose));
              armReady = this.pipes.readable(value) || expired(value);
            }
          } else {
            const task = this.taskFor(value);
            task.changed.push(choose);
            unwatch.push(() => {
              const index = task.changed.indexOf(choose);
              if (index >= 0) task.changed.splice(index, 1);
            });
            armReady = task.done;
          }
          if (armReady && term.detail.order !== "completion") break;
        }
        choose();
        return;
      }
      case "Ask": {
        const protocol = term.detail as ActorProtocol;
        const inputs = term.inputs.map((input) => this.boundary(act, input));
        const wake = this.park(act, term);
        let target: ActorInstance | undefined;
        let checkWait: (() => void) | undefined;
        const cancelRequest = this.ask(
          protocol,
          inputs,
          term.inputs,
          (value, error, closeFault, reply, actorFault) => {
            if (!closeFault && !this.replyFits(act.context.actor, reply)) {
              const fault: Fault = { kind: "trap", trap: "heap_exceeded" };
              this.captureFault(act, fault);
              wake(UNIT, fault);
              this.failActorBudget(act.context.actor!, fault);
              return false;
            }
            act.fault ??= closeFault ?? null;
            if (reply)
              this.adoptManaged(
                this.replyRoot(reply),
                this.waitOwner(act.context),
              );
            return wake(
              this.completion(
                term.result_shape,
                term.error_shape,
                value,
                error,
                actorFault,
                act.accountActor?.budget,
              ),
            );
          },
          term.request_shapes,
          (actor) => {
            target = actor;
            checkWait?.();
          },
        );
        const cancel = act.context.cancel!;
        act.context.cancel = (fault) =>
          cancelRequest((closeFault) => cancel(closeFault ?? fault));
        checkWait = () =>
          this.parkInTurn(act, "ask", [target], [], (fault) =>
            cancelRequest((closeFault) => {
              // An actor faults its turn. Main and its tasks have no
              // supervising caller, so their own call receives the error.
              if (act.context.actor || closeFault)
                wake(UNIT, closeFault ?? fault);
              else
                wake(
                  this.completion(
                    term.result_shape,
                    term.error_shape,
                    null,
                    "Trapped",
                    fault,
                  ),
                );
            }),
          );
        checkWait();
        return;
      }
      case "Offload": {
        const deadline = term.detail.observes_deadline
          ? this.ioDeadline(act)
          : Infinity;
        const args = term.inputs.map((operand) => this.boundary(act, operand));
        const endpoint = resolveOffload(
          this.pkg.externs[term.detail.endpoint]!,
          term,
        );
        const success = (value: VmValue) =>
          this.variant(term.result_shape, "ResultOk", [value]);
        const timeout = () =>
          this.variant(term.result_shape, "ResultErr", [
            this.variant(term.error_shape, "OffloadTimedOut"),
          ]);
        if (endpoint.kind === "directory") {
          this.awaitIo(
            act,
            term,
            deadline,
            (stopped) => {
              const result = this.directories.call(
                endpoint.operation,
                args,
                null,
                stopped,
              );
              if (!(result instanceof Promise))
                throw new Error("offload requires a directory operation");
              return result;
            },
            timeout,
            success,
          );
        } else if (endpoint.kind === "ordinary") {
          const wake = this.park(act, term);
          const stopped =
            act.context.pendingCancellation ?? this.scopeDeadline(act);
          if (stopped) act.context.cancel!(stopped);
          else if (deadline <= this.trace.virtualTimeMs) wake(timeout());
          else wake(success(endpoint.shim(this.host, args, null, null)));
        } else throw new Error("unavailable offload after admission");
        return;
      }
      case "NativeIo": {
        if (
          term.detail.operation === "FileRead" ||
          term.detail.operation === "FileWrite" ||
          isFileAcquisition(term.detail.operation)
        ) {
          const deadline = this.ioDeadline(act);
          const operation = term.detail.operation;
          const args = term.inputs.map((operand) =>
            this.boundary(act, operand),
          );
          this.awaitIo(
            act,
            term,
            deadline,
            (stopped) =>
              this.directories.io(
                operation,
                args,
                stopped,
                term.detail.result_resource,
              ),
            () => {
              act.context.fileError = {
                role: "IoErrorTimedOut",
                message: "I/O timed out",
              };
              return this.directories.failedIo(
                operation,
                term.detail.result_resource,
              );
            },
            (value) => value,
          );
          return;
        }
        if (term.detail.operation === "WaitForShutdown") {
          this.noteMainTakesPart(act.context);
          const wake = this.park(act, term, () => {
            this.shutdownObservers.delete(act.context);
          });
          if (this.phase === "running") {
            this.shutdownObservers.set(act.context, () => wake(UNIT));
          } else {
            // Cancellation already delivered to the caller still wins when
            // Close made the observer ready before this call.
            this.deliverLatched(act);
            wake(UNIT);
          }
          return;
        }
        if (term.detail?.operation === "SinkFinish") {
          const wake = this.park(act, term);
          const cancel = act.context.cancel!;
          let stopped: Fault | null = null;
          act.context.cancel = (
            fault = {
              kind: "panic",
              message: "task cancelled",
              cancelled: true,
            },
          ) => {
            stopped ??= fault;
          };
          this.finishSink(this.boundary(act, term.inputs[0]!), null, () => {
            if (stopped) cancel(stopped);
            else wake(UNIT);
          });
          return;
        }
        if (term.detail.operation !== "StdinReadLine") {
          const exhaustive: never = term.detail.operation;
          throw new Error(`unknown native I/O handler ${String(exhaustive)}`);
        }
        if (this.ioDeadline(act) <= this.trace.virtualTimeMs) {
          act.context.fileError = {
            role: "IoErrorTimedOut",
            message: "I/O timed out",
          };
          this.park(act, term)(bytesValue([]));
          return;
        }
        // The record is the raw line,
        // so the records concatenate to the stdin the program consumed.
        const read = this.stdin.readLine();
        const line = read?.line ?? new Uint8Array();
        act.context.fileError = null;
        this.trace.recordReplayInput(
          {
            kind: "stdin",
            data: new TextDecoder().decode(read?.fresh ?? line),
          },
          false,
        );
        this.park(act, term)(bytesValue(line));
        return;
      }
      case "Safepoint": {
        // A function's entry safepoint is its stack check (HEW-SPEC-2026
        // §2.2): past the frame limit the call fails with `StackOverflow`
        // and its parameters follow the cancellation cleanup.
        if (
          term.cancel &&
          act.depth > MAX_FRAME_DEPTH &&
          act.block.id === act.fn.entry
        ) {
          act.fault = { kind: "trap", trap: "stack_overflow" };
          this.captureFault(act, act.fault);
          this.takeEdge(act, term.cancel);
          return;
        }
        // An authored close is never cancelled: its entry edge serves only
        // the stack check above.
        const cancel = this.closes(act.fn) ? null : term.cancel;
        const budget = term.detail?.budget;
        if (!Number.isInteger(budget) || budget <= 0)
          throw new Error(
            "safepoint requires a positive compiler-authored budget",
          );
        // An entry native code compiles to its stack check alone neither
        // polls nor observes cancellation, but the work it starts still
        // takes time: it moves the clock as a polling safepoint does, and a
        // deadline that passes is observed at the next poll or suspension.
        if (term.detail.stack_check_only) {
          this.scheduler.countWork(budget);
          this.takeEdge(act, term.resumes[0]!);
          return;
        }
        if (this.pollsSuppressed(act.context)) {
          this.takeEdge(act, term.resumes[0]!);
          return;
        }
        const countdown = act.context.pollBudget!;
        countdown.remaining = (countdown.remaining || budget) - 1;
        if (countdown.remaining > 0) {
          this.takeEdge(act, term.resumes[0]!);
          return;
        }
        countdown.remaining = budget;
        this.scheduler.advanceSlice();
        const fault = this.observedCancellation(act);
        if (fault && cancel) {
          act.fault = fault;
          this.takeEdge(act, cancel);
        } else if (this.scheduler.hasRunnableWork()) {
          this.park(act, term)(UNIT);
        } else {
          this.takeEdge(act, term.resumes[0]!);
        }
        return;
      }
      case "SemaphoreAcquire": {
        const handle = this.boundary(act, term.inputs[0]!);
        const timeout =
          term.detail.operation === "AcquireTimeout"
            ? this.boundary(act, term.inputs[1]!)
            : null;
        if (timeout !== null && timeout.kind !== "i64")
          throw new Error("semaphore timeout must be an integer");
        let operation: Acquisition | undefined;
        const wake = this.park(
          act,
          term,
          () => {},
          () => operation?.take(),
        );
        operation = this.semaphores.acquire(
          handle,
          timeout?.value ?? null,
          (acquired) => {
            wake(timeout === null ? UNIT : { kind: "bool", value: acquired });
          },
        );
        const cancel = act.context.cancel;
        act.context.cancel = (fault) => {
          operation?.cancel();
          cancel?.(fault);
        };
        return;
      }
      case "Sleep":
      case "SleepUntil": {
        const input = term.inputs[0]
          ? this.boundary(act, term.inputs[0])
          : UNIT;
        const at = this.sleepDeadline(term.kind, input);
        if (term.kind === "SleepUntil" && at <= this.trace.virtualTimeMs) {
          this.takeEdge(act, term.resumes[0]!);
          return;
        }
        let cancelTimer = () => {};
        const wake = this.park(act, term, () => cancelTimer());
        cancelTimer = this.scheduler.at(at, () => wake(UNIT));
        return;
      }
      default: {
        const exhaustive: never = term;
        throw new Error(`unknown suspension handler ${String(exhaustive)}`);
      }
    }
  }

  /// A construction runs within its caller's wait. A cancellation the caller
  /// has not met yet reaches the construction at its first suspension; one
  /// that never waits finishes, and so does its caller's turn.
  private latchConstruction(
    constructor: FrameContext | null,
    caller: FrameContext,
  ): void {
    if (constructor && !caller.pollSuppression)
      constructor.pendingCancellation ??= caller.pendingCancellation;
  }

  /// A cancellation latched while the frame ran reaches it at its next
  /// suspension. The suspension is armed first, so cancelling it withdraws
  /// the wait and retires what it owns. A join answers for a failed member of
  /// its own scope, and cleanup runs to completion.
  private deliverLatched(act: Activation, join = false): void {
    const fault = act.context.pendingCancellation;
    if (
      fault &&
      act.context.parked &&
      !act.fault &&
      !act.context.pollSuppression &&
      !(join && !(fault.kind === "panic" && fault.cancelled))
    )
      act.context.cancel?.(fault);
  }

  /// Park an actor operation, which has no suspension terminator of its own.
  /// `withdraw` releases what the wait owns when it is cancelled; the call
  /// then unwinds. The returned wake resumes the frame after `complete`, unless
  /// the wait was cancelled first.
  private parkCall(
    act: Activation,
    term: { unwind: Edge | null },
    withdraw: (done: (fault: Fault | null) => void) => void,
  ): (complete: () => void) => void {
    this.running = false;
    act.context.parked = true;
    act.context.turn!.state = "outside";
    this.recordWait(act, null);
    const latch = act.context.cancel;
    let waiting = true;
    const claim = () => {
      const first = waiting;
      waiting = false;
      if (first) {
        act.context.parked = false;
        act.context.turn!.state = "running";
        act.context.cancel = latch;
      }
      return first;
    };
    const { unwind } = term;
    act.context.cancel = (
      fault = { kind: "panic", message: "task cancelled", cancelled: true },
    ) => {
      if (!claim()) return;
      withdraw((closeFault) => {
        this.raiseFault(act, combineFaults(fault, closeFault)!, unwind);
        if (unwind) this.resumeContext(act.context, () => this.runFrame(act));
      });
    };
    this.deliverLatched(act);
    return (complete) => {
      if (!claim()) return;
      complete();
      this.resumeContext(act.context, () => this.runFrame(act));
    };
  }

  /** Register an actor or role wake and return the withdrawal for this wait. */
  private onCallReady(
    waiters: Array<() => void> | Set<() => void>,
    ready: () => void,
  ): () => void {
    if (waiters instanceof Set) {
      waiters.add(ready);
      return () => waiters.delete(ready);
    }
    waiters.push(ready);
    return () => {
      const index = waiters.indexOf(ready);
      if (index >= 0) waiters.splice(index, 1);
    };
  }

  /** A selection waits in the graph when nothing but actors, and tasks and
   * producers of its own turn, can resume it. */
  private parkSelection(
    act: Activation,
    sources: VmValue[],
    timed: boolean,
    fail: (fault: Fault) => void,
  ): void {
    const targets: Array<WaitOwner | undefined> = [];
    const producers: GeneratorEntry[] = [];
    const tasks: TaskEntry[] = [];
    for (const source of sources) {
      if (source.kind === "stream") {
        const adapter = this.generatorStreams.get(source.channelId);
        if (adapter) producers.push(adapter.generator);
        else {
          const producer = this.actorStreams.get(this.pipes.identity(source));
          if (producer) targets.push(producer.target);
          else timed = true;
        }
      } else {
        const task = this.taskFor(source);
        if (task.close) targets.push(task.actorTarget);
        else if (!act.context.waitingOnTasks) tasks.push(task);
      }
    }
    if (timed) return;
    this.parkInTurn(
      act,
      "select",
      targets,
      producers,
      targets.length + producers.length > 0 ||
        (tasks.length > 0 && !act.context.actor)
        ? fail
        : undefined,
      tasks,
    );
  }

  /** Park a suspended frame on a wait of its actor's turn. Without `fail` the
   * wait is one on tasks or producers of the turn, which never faults. */
  private parkInTurn(
    act: Activation,
    operation: string,
    targets: Array<WaitOwner | undefined>,
    producers: GeneratorEntry[],
    fail?: (fault: Fault) => void,
    selected: readonly TaskEntry[] = [],
  ): void {
    const turn = act.context.turn!;
    if (turn.state === "running") return;
    turn.state = "outside";
    // Actor tasks already belong to their actor's turn. Main depends only
    // on the tasks being joined; a runnable sibling is not a way to wake it.
    const tasks: TurnContext<WaitOwner>[] = [];
    for (const task of [...selected, ...(act.context.waitingOnTasks ?? [])]) {
      if (task.close || (task.done && !selected.includes(task))) continue;
      if (task.turn) tasks.push(task.turn);
      else if (!act.context.actor) return;
    }
    const actors = targets.filter((target) => target !== undefined);
    if (actors.length < targets.length) return;
    for (const producer of producers)
      producer.frame.context.turn!.actor = turn.actor;
    this.turns.park(turn, {
      operation,
      targets: actors,
      producers: producers.map((producer) => producer.frame.context.turn!),
      tasks,
      ...(fail && {
        fail: (path) => {
          // Nested root task joins are one participant in a public report.
          const ids = path
            .map((node) => node.identity)
            .filter((id, i, all) => id !== 0n || all[i - 1] !== 0n);
          fail({
            kind: "panic",
            waitCycle: true,
            message: `local actor wait cycle at ${operation}: ${ids.join(" -> ")}`,
          });
        },
      }),
    });
  }

  // The timer queue and wait report use the same monotonic instant.
  private sleepDeadline(kind: "Sleep" | "SleepUntil", input: VmValue): number {
    const nanos = input.kind === "i64" ? input.value : 0n;
    return kind === "Sleep"
      ? this.scheduler.deadlineAfter(nanos)
      : Number(nanos) / 1_000_000;
  }

  /// What a suspension waits on, as the native suspension names it:
  /// `undefined` for a yield, which leaves the last wait standing.
  private turnWait(
    act: Activation,
    term: Extract<TermV1, { op: "suspend" }>,
  ): TurnWait | null | undefined {
    switch (term.kind) {
      case "Sleep":
      case "SleepUntil": {
        const operand = term.inputs[0];
        const value = operand ? this.read(act, operand.value) : UNIT;
        return {
          kind: "sleep",
          wakesAtMs: this.sleepDeadline(term.kind, value),
        };
      }
      case "Ask":
      case "ServiceAcquire":
        return { kind: "reply" };
      case "StreamNext":
      case "StreamSend":
        return { kind: "stream" };
      case "NativeIo":
      case "Offload":
      case "Read":
      case "Accept":
        return { kind: "io" };
      case "Await":
      case "Join":
        return { kind: "task" };
      case "Yield":
      case "Safepoint":
        return undefined;
      default:
        return null;
    }
  }

  /// Only an actor's own turn or hook records, and a resource close its
  /// state release runs; its tasks and generators park on their own
  /// contexts, and the turn records what it awaits of them.
  private recordWait(act: Activation, wait: TurnWait | null | undefined): void {
    const actor = act.context.actor;
    if (wait === undefined || !actor) return;
    if (actor.releasing) actor.terminalClose = act.context;
    if (
      act.context === actor.active ||
      act.context === actor.terminalHook ||
      act.context === actor.terminalClose
    )
      actor.wait = wait;
  }

  private park(
    act: Activation,
    term: Extract<TermV1, { op: "suspend" }>,
    cleanup: () => void = () => {},
    accepted: () => void = () => {},
    drained: () => void = () => {},
  ): (
    value: VmValue,
    fault?: Fault | null,
    edgeIndex?: number,
    inline?: boolean,
  ) => boolean {
    this.running = false;
    act.context.parked = true;
    act.context.turn!.state = "outside";
    this.recordWait(act, this.turnWait(act, term));
    let pending: { value: VmValue; fault: Fault | null; edge: number } | null =
      null;
    let pendingLease: ManagedLease | undefined;
    const resume = (
      value: VmValue,
      fault: Fault | null = null,
      edge = 0,
      inline = false,
    ) => {
      if (pending) return false;
      if (
        !fault &&
        act.context.actor?.budget &&
        term.result &&
        term.result !== "never"
      ) {
        const type = term.result.managed_type;
        if (type == null)
          throw new Error("suspended result lacks its managed descriptor");
        try {
          pendingLease = act.context.actor.budget.retain({ value, type });
        } catch (error) {
          if (!(error instanceof HeapExceeded)) throw error;
          fault = { kind: "trap", trap: "heap_exceeded" };
        }
      }
      pending = { value, fault, edge };
      act.context.waitingOnTasks = undefined;
      act.context.waitingOnPipe = undefined;
      act.context.parked = false;
      act.context.turn!.state = "running";
      this.clearWaits(act.context.generator);
      cleanup();
      const continueTurn = inline && !fault;
      const deliver = () => {
        const outcome = pending!;
        act.context.cancel = undefined;
        const finish = (closeFault: Fault | null = null) => {
          const fault =
            closeFault ?? (outcome.fault ? (act.fault ?? outcome.fault) : null);
          if (fault) {
            act.fault = fault;
            this.takeEdge(
              act,
              term.kind === "Safepoint" ||
                (fault.kind === "panic" && fault.cancelled)
                ? term.cancel!
                : term.unwind!,
            );
          } else {
            accepted();
            if (term.result && term.result !== "never")
              this.define(act, term.result.value, outcome.value);
            const edge = term.resumes[outcome.edge];
            if (!edge) throw new Error(`${term.kind} has no resume edge`);
            this.takeEdge(act, edge);
          }
          pendingLease?.release();
          drained();
          if (continueTurn) this.running = true;
          else this.runFrame(act);
        };
        // A close can arrive after readiness but before this frame runs. Keep
        // the cancellation latch live through that window and retire a result
        // whose normal edge the consumer never entered.
        if (outcome.fault)
          this.closeValueAsync(
            outcome.value,
            this.faultText(act.fault ?? outcome.fault),
            finish,
            act.context.actor,
            act.rcOwner,
          );
        else finish();
      };
      const generator = act.context.generator;
      if (continueTurn) deliver();
      else if (generator && !generator.driven)
        // A body runs only for whoever reads it.
        generator.held = () => this.resumeContext(act.context, deliver);
      else this.resumeContext(act.context, deliver);
      return true;
    };
    act.context.cancel = (
      fault = { kind: "panic", message: "task cancelled", cancelled: true },
    ) => {
      if (term.cancel == null) return;
      if (pending) pending.fault ??= fault;
      else resume(UNIT, fault);
    };
    return resume;
  }

  private sinkClosed(value: VmValue): boolean {
    const endpoint =
      value.kind === "sink"
        ? this.senderEndpoints.get(value.channelId)
        : undefined;
    return endpoint ? !endpoint.open : this.pipes.isClosed(value);
  }

  private senderEndpoint(owner: SenderOwner, open = true): VmValue {
    const id = this.ids.channel();
    owner.references++;
    if (open) owner.endpoints++;
    this.senderEndpoints.set(id, { owner, open });
    return { kind: "sink", channelId: id };
  }

  private finishSink(
    value: VmValue,
    fault: string | null,
    done: () => void,
  ): void {
    const endpoint =
      value.kind === "sink"
        ? this.senderEndpoints.get(value.channelId)
        : undefined;
    if (!endpoint) {
      this.pipes.close(value, fault);
      done();
      return;
    }
    if (!endpoint.open) {
      done();
      return;
    }
    endpoint.open = false;
    endpoint.owner.endpoints--;
    if (fault || endpoint.owner.endpoints === 0) {
      const finish = () => {
        if (endpoint.owner.busy) {
          endpoint.owner.waiting.add(finish);
          return;
        }
        this.finishSink(endpoint.owner.sink, fault, done);
      };
      finish();
    } else done();
  }

  private sendStream(
    sink: VmValue,
    value: VmValue,
    park: boolean,
    actor: ActorInstance | null,
    complete: (status: number, fault: Fault | null) => void,
    rcOwner: RcOwner | null,
  ): (fault: Fault, drained: (fault: Fault | null) => void) => void {
    const endpoint =
      sink.kind === "sink"
        ? this.senderEndpoints.get(sink.channelId)
        : undefined;
    let owned = true;
    let finished = false;
    let closing = false;
    let claimed = false;
    let stopped: Fault | null = null;
    let encoder: FrameContext | null = null;
    let child: ReturnType<ExecutorV1["sendStream"]> | null = null;
    let withdraw = () => {};
    const drained: Array<(fault: Fault | null) => void> = [];
    const release = () => {
      if (!claimed || !endpoint) return;
      claimed = false;
      endpoint.owner.busy = false;
      for (const wake of endpoint.owner.waiting)
        this.scheduler.enqueue(actor?.id ?? "actor:root", wake);
      endpoint.owner.waiting.clear();
    };
    const finish = (status: number, fault: Fault | null = null) => {
      if (finished || closing) return;
      closing = true;
      release();
      const done = (closeFault: Fault | null = null) => {
        finished = true;
        const failure = combineFaults(fault, closeFault);
        if (stopped) for (const wake of drained.splice(0)) wake(failure);
        else complete(status, failure);
      };
      if (owned) {
        owned = false;
        this.closeValueAsync(
          value,
          this.faultText(fault ?? stopped),
          done,
          actor,
          rcOwner,
        );
      } else done();
    };
    const start = () => {
      withdraw();
      withdraw = () => {};
      if (stopped || finished || closing) return;
      if (!endpoint) {
        withdraw = this.pipes.send(sink, value, park, (status) => {
          if (status === 0) owned = false;
          finish(status);
        });
        return;
      }
      if (!endpoint.open) {
        finish(1);
        return;
      }
      const owner = endpoint.owner;
      if (owner.busy) {
        if (!park) {
          finish(2);
          return;
        }
        owner.waiting.add(start);
        withdraw = () => {
          owner.waiting.delete(start);
        };
        return;
      }
      owner.busy = true;
      claimed = true;
      const callable = owner.encoder;
      encoder = this.invokeFrame(
        actor,
        calleeFunction(callable, null),
        callable.kind === "closure" ? [callable.environment, value] : [value],
        (encoded) => {
          encoder = null;
          if (stopped) {
            this.closeValueAsync(
              encoded,
              this.faultText(stopped),
              (fault) => finish(0, fault),
              actor,
              rcOwner,
            );
          } else {
            child = this.sendStream(
              owner.sink,
              encoded,
              park,
              actor,
              (status, fault) => {
                child = null;
                finish(status, fault);
              },
              rcOwner,
            );
          }
        },
        (fault) => {
          encoder = null;
          finish(1, fault);
        },
        rcOwner,
      );
    };
    start();
    return (fault, done) => {
      if (finished) {
        done(null);
        return;
      }
      stopped ??= fault;
      drained.push(done);
      withdraw();
      if (closing) return;
      if (encoder) encoder.cancel?.(fault);
      else if (child)
        child(fault, (failure) => {
          child = null;
          finish(0, failure);
        });
      else finish(0);
    };
  }

  /** The host owns only a file snapshot. Construct the checked
   * Option<Result<bytes, IoError>> here before charging the reader. */
  private receiveFileStream(
    act: Activation,
    term: Extract<TermV1, { op: "suspend"; kind: "StreamNext" }>,
    stream: Extract<VmValue, { kind: "stream" }>,
    source: FileSource,
    wrap: (item: VmValue | null) => VmValue,
  ): void {
    const variant = (type?: number | null) => {
      const row = type == null ? undefined : this.managed.row(type);
      if (row?.kind !== "variant")
        throw new Error("file stream lacks its checked result descriptor");
      return row;
    };
    const option = variant(
      term.result && term.result !== "never"
        ? term.result.managed_type
        : undefined,
    );
    const some = runtimeTag(this.pkg.variants[option.shape]!, "OptionSome");
    const result = variant(option.cases[some]?.[0]);
    const err = runtimeTag(this.pkg.variants[result.shape]!, "ResultErr");
    const io = variant(result.cases[err]?.[0]);

    let waiting = true;
    let crossedDeadline = false;
    let advance: (() => void) | undefined;
    let eof = false;
    let notReady = false;
    let cancelDeadline: (() => void) | undefined;
    let cancelNonblocking: (() => void) | undefined;
    const wake = this.park(
      act,
      term,
      () => {
        waiting = false;
        cancelDeadline?.();
        cancelNonblocking?.();
      },
      () => {
        // A nonblocking probe that saw no ready chunk leaves the stream open.
        if (notReady) return;
        // Cancellation and allocation failure take the unwind edge without
        // committing the cursor, consuming a take slot or publishing EOF.
        if (advance) {
          advance();
          // A deadline crossed during this pull follows the committed bytes.
          // An already expired reader can still take each ready item or EOF.
          source.timeoutPending = crossedDeadline;
        } else this.pipes.finishSource(stream);
        if (!eof && stream.remaining !== undefined) stream.remaining--;
      },
    );
    const fail = ({ role, message }: BrowserIoError) => {
      if (!waiting) return;
      const detail: VmValue =
        role === "IoErrorMessage"
          ? stringValue(message)
          : { kind: "i64", value: 0n };
      const error = this.variant(io.shape, role, [detail]);
      wake(wrap(this.variant(result.shape, "ResultErr", [error])));
    };
    const expire = () =>
      fail({ role: "IoErrorTimedOut", message: "reader deadline elapsed" });
    if (source.timeoutPending) {
      expire();
      return;
    }
    const cap = this.ioDeadline(act);
    const deadline = cap === Infinity ? undefined : cap;
    const startedInTime =
      deadline !== undefined && deadline > this.trace.virtualTimeMs;
    const read = source.pull();
    // Avoid unhandled rejections if a timeout or nonblocking probe wins first.
    read.catch(() => {});
    let timeout: Promise<undefined> | undefined;
    let nonblocking: Promise<"pending"> | undefined;
    if (!term.detail.park) {
      nonblocking = new Promise((resolve) => {
        const channel = new MessageChannel();
        channel.port1.onmessage = () => {
          channel.port1.close();
          channel.port2.close();
          resolve("pending");
        };
        cancelNonblocking = () => {
          channel.port1.close();
          channel.port2.close();
          resolve("pending");
        };
        channel.port2.postMessage(null);
      });
    } else if (deadline !== undefined) {
      const active = startedInTime;
      // Virtual time can reach the deadline before a fulfilled snapshot's
      // promise callbacks run. Let the current host turn drain its microtasks
      // before timing out a still-pending pull. Only acceptance moves a cursor.
      timeout = new Promise((resolve) => {
        let channel: MessageChannel | undefined;
        const cancel = this.scheduler.at(deadline, () => {
          crossedDeadline = active;
          channel = new MessageChannel();
          channel.port1.onmessage = () => resolve(undefined);
          channel.port2.postMessage(null);
        });
        cancelDeadline = () => {
          cancel();
          channel?.port1.close();
          channel?.port2.close();
          resolve(undefined);
        };
      });
    }
    const race = nonblocking
      ? Promise.race([read, nonblocking])
      : timeout
        ? Promise.race([read, timeout])
        : read;
    this.scheduler.submitHost(
      act.context.id,
      race,
      (item) => {
        if (!waiting) return;
        if (item === "pending") {
          if (deadline !== undefined && deadline <= this.trace.virtualTimeMs) {
            expire();
          } else {
            notReady = true;
            wake(wrap(null));
          }
          return;
        }
        if (item === undefined) {
          expire();
          return;
        }
        if (
          item !== null &&
          startedInTime &&
          deadline <= this.trace.virtualTimeMs
        ) {
          crossedDeadline = true;
        }
        advance = item?.accept;
        eof = item === null;
        wake(
          wrap(
            item ? this.variant(result.shape, "ResultOk", [item.value]) : null,
          ),
        );
      },
      (error) => fail(browserIoError(error)),
      deadline,
    );
  }

  private receiveGeneratorStream(
    act: Activation,
    term: Extract<TermV1, { op: "suspend"; kind: "StreamNext" }>,
    adapter: GeneratorStream,
    option: (item: VmValue | null) => VmValue,
  ): void {
    const wake = this.park(act, term);
    const receive = (value: VmValue | null, fault: Fault | null) => {
      if (value === null && adapter.generator.done)
        this.takeGeneratorFault(adapter.generator);
      if (fault) wake(UNIT, fault);
      else wake(option(value));
    };
    if (adapter.pending !== null) {
      const value = adapter.pending;
      adapter.pending = null;
      receive(value, null);
      return;
    }
    const generator = adapter.generator;
    if (generator.done) {
      receive(null, generator.fault);
      return;
    }
    adapter.waiting = receive;
    const cancel = act.context.cancel;
    if (term.detail.park) {
      act.context.cancel = (fault) => {
        adapter.waiting = undefined;
        this.closeGenerator(generator, act.context, (closeFault) =>
          cancel?.(closeFault ?? fault),
        );
      };
      this.pollGeneratorStream(adapter, act.context);
      this.parkInTurn(act, "next", [], [generator]);
      return;
    }
    // A `try_recv` runs the body until it has an item or waits. Its reader
    // doesn't wait: like running code, the body observes a cancellation at its
    // next safepoint or wait, and an item it has at once still arrives.
    act.context.cancel = (
      fault = { kind: "panic", message: "task cancelled", cancelled: true },
    ) => {
      if (this.scopeDeadline(act, fault) !== fault)
        act.context.pendingCancellation ??= fault;
    };
    const nothing = () => {
      adapter.waiting = undefined;
      generator.trying = undefined;
      this.releaseGenerator(generator);
      receive(null, null);
    };
    if (adapter.receiving && generator.waits) {
      nothing();
      return;
    }
    generator.trying = nothing;
    this.pollGeneratorStream(adapter, act.context);
  }

  /** Readiness drives the same producer as recv but leaves a published item
   * retained until the winning receive. Losing observations only detach. */
  private pollGeneratorStream(
    adapter: GeneratorStream,
    consumer: FrameContext,
  ): void {
    const generator = adapter.generator;
    if (adapter.pending !== null || generator.done || adapter.closed) return;
    this.driveGenerator(generator, consumer);
    if (adapter.receiving) return;
    adapter.receiving = true;
    generator.receive = (value, fault) => {
      adapter.receiving = false;
      generator.trying = undefined;
      this.releaseGenerator(generator);
      if (adapter.closed) {
        if (value !== null) this.closeValueAsync(value, null, () => {});
        return;
      }
      const waiting = adapter.waiting;
      adapter.waiting = undefined;
      if (waiting) waiting(value, fault);
      else adapter.pending = value;
      for (const changed of [...adapter.observers]) changed();
    };
    if (generator.started) {
      const resume = generator.resume;
      generator.resume = undefined;
      if (!resume) throw new Error("generator stream lost its suspended yield");
      resume();
    } else {
      this.scheduler.enqueue(generator.id, () => {
        if (generator.done) return;
        generator.started = true;
        this.runFrame(generator.frame);
      });
    }
  }

  private newPipe(capacity: number): VmValue {
    const id = this.ids.channel();
    this.trace.allocateId(
      "channel",
      id,
      this.current?.context.id ?? "actor:root",
    );
    return this.pipes.create(id, capacity);
  }

  private faultText(fault: Fault | null): string | null {
    return !fault ||
      (fault.kind === "panic" && (fault.cancelled || fault.deadline))
      ? null
      : fault.kind === "panic"
        ? fault.message
        : (fault.message ?? faultInfo(fault)[1]);
  }

  private pipeFault(act: Activation): string | null {
    return this.faultText(act.context.actor?.crashing ?? act.fault);
  }

  private releaseOperation(
    act: Activation,
    value: VmValue,
    finish?: () => void,
  ): void {
    this.releaseForFrame(act, value, (fault) => {
      finish?.();
      act.fault = combineFaults(act.fault, fault);
    });
  }

  private releaseCall(
    act: Activation,
    term: Extract<TermV1, { op: "runtime.call" | "extern.call" }>,
  ): void {
    const value = this.boundary(act, term.args[0]!);
    this.releaseForFrame(act, value, (fault) => {
      if (fault) this.raiseFault(act, fault, term.unwind);
      else this.completeShim(act, term, UNIT);
    });
  }

  private releaseForFrame(
    act: Activation,
    value: VmValue,
    done: (fault: Fault | null) => void,
  ): void {
    let synchronous = true;
    let completed = false;
    this.closeValueAsync(
      value,
      this.pipeFault(act),
      (fault) => {
        completed = true;
        done(fault);
        if (!synchronous && act.context.turn!.state !== "ended")
          this.resumeContext(act.context, () => this.runFrame(act));
      },
      act.context.actor,
      act.rcOwner,
      act,
    );
    synchronous = false;
    if (!completed) this.running = false;
  }

  private generatorFor(value: VmValue): GeneratorEntry {
    if (value.kind !== "generator")
      throw new Error("generator operand has no generator identity");
    const generator = this.generators.get(value.id);
    if (!generator) throw new Error("generator does not exist");
    return generator;
  }

  private finishGenerator(
    generator: GeneratorEntry,
    fault: Fault | null,
  ): void {
    if (generator.done) return;
    generator.done = true;
    this.turns.end(generator.frame.context.turn!);
    const cancelled = fault?.kind === "panic" && fault.cancelled;
    const consumer = generator.frame.context.consumer?.activeFrame;
    // The reader's own cancellation or deadline concerns no later reader.
    generator.cut =
      fault?.kind === "panic" &&
      (cancelled || fault.deadline) &&
      consumer !== undefined &&
      this.observedCancellation(consumer) !== undefined;
    generator.fault =
      cancelled && !(generator.cut && generator.receive) ? null : fault;
    this.closeValueAsync(
      generator.callable,
      this.faultText(fault),
      (closeFault) => {
        generator.fault ??= closeFault;
        const receive = generator.receive;
        generator.receive = undefined;
        receive?.(null, generator.fault);
        for (const closed of generator.closed.splice(0))
          closed(generator.fault);
      },
      generator.frame.context.actor,
      generator.frame.rcOwner,
    );
  }

  /** A read took the fault that ended the body. */
  private takeGeneratorFault(generator: GeneratorEntry): void {
    if (generator.cut) generator.fault = null;
  }

  /** A body that parked waits, unless it can go on at once. One that reads
   * other generators waits once they all do. A `try_recv` doesn't wait with
   * the body it runs. */
  private settleGenerator(act: Activation): void {
    let generator = act.context.generator;
    const term = act.block.term;
    if (!generator || term.op !== "suspend") return;
    if (term.kind === "Safepoint" || term.kind === "Yield") return;
    if (term.kind === "Sleep" || term.kind === "SleepUntil") {
      const operand = term.inputs[0];
      const value = operand ? this.read(act, operand.value) : UNIT;
      if (this.sleepDeadline(term.kind, value) <= this.trace.virtualTimeMs)
        return;
    }
    while (generator) {
      const context: FrameContext = generator.frame.context;
      if (!context.parked) return;
      for (const read of context.reading ?? []) if (!read.waits) return;
      generator.waits = true;
      if (generator.trying) {
        generator.trying();
        return;
      }
      generator = context.consumer?.generator;
    }
  }

  /** The body can go on, and so can those that read it. */
  private clearWaits(generator: GeneratorEntry | undefined): void {
    for (
      ;
      generator?.waits;
      generator = generator.frame.context.consumer?.generator
    )
      generator.waits = false;
  }

  /** Run the body for a reader, and continue one whose wait has ended. */
  private driveGenerator(
    generator: GeneratorEntry,
    consumer: FrameContext,
  ): void {
    generator.frame.context.consumer = consumer;
    (consumer.reading ??= new Set()).add(generator);
    this.setDriven(generator, consumer.generator?.driven ?? true);
  }

  /** Leave the body where it next waits. */
  private releaseGenerator(generator: GeneratorEntry): void {
    if (generator.closed.length) return;
    generator.frame.context.consumer?.reading?.delete(generator);
    generator.frame.context.consumer = undefined;
    this.setDriven(generator, false);
  }

  /** The generators that a body reads run with it, for the same reader. */
  private setDriven(start: GeneratorEntry, driven: boolean): void {
    const changed = [start];
    for (let generator = changed.pop(); generator; generator = changed.pop()) {
      if (!driven && generator.closed.length) continue;
      const { context } = generator.frame;
      if (driven && context.consumer) {
        // The body may have last run in another turn, under another deadline.
        context.stage = context.consumer.stage;
        context.requestDeadline = context.consumer.requestDeadline;
      }
      generator.driven = driven;
      for (const read of context.reading ?? []) changed.push(read);
      if (!driven) continue;
      const held = generator.held;
      generator.held = undefined;
      held?.();
    }
  }

  private closeGenerator(
    generator: GeneratorEntry,
    consumer: FrameContext | undefined,
    done: (fault: Fault | null) => void,
  ): void {
    if (generator.done) {
      // The read that ran the body to its end reported its fault.
      done(null);
      return;
    }
    this.releaseGenerator(generator);
    generator.frame.context.stage = consumer?.stage;
    // Without a consumer, a deferred region doesn't shield the body from this.
    generator.closed.push(done);
    if (!generator.started) this.finishGenerator(generator, null);
    else {
      generator.frame.context.cancel?.();
      this.setDriven(generator, true);
    }
  }

  private closeValueAsync(
    value: VmValue,
    fault: string | null,
    done: (fault: Fault | null) => void,
    actor: ActorInstance | null = this.current.context.actor,
    rcOwner: RcOwner | null = actor?.rcOwner ?? this.current.rcOwner,
    retainedBy?: Activation,
  ): void {
    const pending: Array<
      | VmValue
      | { retire: VmValue }
      | { taskTaken: TaskEntry }
      | { managedRelease: ManagedLease }
    > = [value];
    const order = this.pkg.release_order ?? DEFAULT_RELEASE_ORDER;
    // The work stack reverses the schedule, never the physical recipe.
    const enqueue = (
      children: readonly VmValue[],
      direction: ReleaseDirection,
      recipe?: readonly number[] | null,
    ) => {
      const length = recipe?.length ?? children.length;
      for (let step = length - 1; step >= 0; step--) {
        const index =
          recipe?.[step] ??
          (direction === "forward" ? step : length - step - 1);
        pending.push(children[index]!);
      }
    };
    let firstFault: Fault | null = null;
    // A finished task or generator can close its result inline. Drain the
    // remaining siblings on this loop instead of growing the JS stack for
    // every result. A parked close resumes the same loop on completion.
    let draining = false;
    let resumed = false;
    const next = (failure: Fault | null = null) => {
      firstFault = combineFaults(firstFault, failure);
      if (draining) {
        resumed = true;
        return;
      }
      draining = true;
      do {
        resumed = false;
        drain();
      } while (resumed);
      draining = false;
    };
    const drain = () => {
      // Authored cleanup can fail after this drain began. Later owned sinks
      // must disclose that failure instead of publishing a clean end.
      const currentFault =
        fault ?? this.faultText(actor?.crashing ?? firstFault);
      while (pending.length) {
        const entry = pending.pop()!;
        if ("managedRelease" in entry) {
          entry.managedRelease.release();
          continue;
        }
        if ("taskTaken" in entry) {
          entry.taskTaken.value = UNIT;
          entry.taskTaken.taken = true;
          entry.taskTaken.managedResult = undefined;
          entry.taskTaken.managedReply = undefined;
          continue;
        }
        if ("retire" in entry) {
          if (entry.retire.kind === "stream" && isPipeHandle(entry.retire))
            this.pipes.finishClose(entry.retire);
          this.managed.retire(entry.retire);
          if (entry.retire.kind === "stream")
            this.generatorStreams.delete(entry.retire.channelId);
          actor?.budget?.changed();
          if (entry.retire.kind === "task") {
            const task = this.tasks.get(entry.retire.id);
            if (task) this.releaseTaskState(task);
          }
          continue;
        }
        const value = entry;
        pending.push({ retire: value });
        switch (value.kind) {
          case "encoding":
            releaseEncoding(value);
            break;
          case "string":
            value.release();
            break;
          case "rc":
            if (!value.closed) {
              value.closed = true;
              if (value.cell && !value.cell.dying && --value.cell.refs === 0) {
                if (actor?.budget) {
                  const row = this.managed.row(this.managed.type(value));
                  if (row.kind !== "shared")
                    throw new Error("Rc has no canonical payload descriptor");
                  pending.push({
                    managedRelease: actor.budget.retain({
                      value: value.cell.value,
                      type: row.payload,
                      slots: true,
                      identity: value.cell,
                    }),
                  });
                }
                value.cell.managedLease?.release();
                value.cell.managedLease = undefined;
                value.cell.owner?.blocks.delete(value.cell);
                value.cell.owner = null;
                pending.push(value.cell.value);
                value.cell.value = UNIT;
              }
            }
            break;
          case "weak":
            if (!value.closed) {
              value.closed = true;
              value.cell.weak -= 1;
            }
            break;
          case "semaphore":
            this.semaphores.close(value);
            break;
          case "host_resource": {
            if (value.owner.closed) break;
            this.closeHostResource(value);
            break;
          }
          case "deque":
          case "timer": {
            if (value.closed || value.resource == null) break;
            const resource = this.pkg.resources?.[value.resource];
            if (resource?.kind !== "opaque")
              throw new Error("opaque owner lost its selected close");
            this.invokeFrame(
              actor,
              resource.close,
              [value],
              () => next(),
              next,
              rcOwner,
              false,
              retainedBy,
            );
            return;
          }
          case "task": {
            // Dropping a handle does not cancel scoped work. Join drains the
            // task, and scope close releases any result that was never taken.
            const task = this.tasks.get(value.id);
            const owned = task?.handles.delete(value);
            if (task?.done && (!owned || !task.scopeAlive)) {
              const result = task.value;
              pending.push({ taskTaken: task });
              this.closeValueAsync(
                result,
                currentFault,
                (fault) => next(fault ?? (task.close ? task.fault : null)),
                actor,
                rcOwner,
                retainedBy,
              );
              return;
            }
            if (owned && task) this.releaseUnheld(task);
            if (task?.close) {
              task.close(next);
              return;
            }
            break;
          }
          case "map":
            for (const entry of releaseMap(value).reverse())
              pending.push(entry.value, entry.key);
            break;
          case "generator":
            this.closeGenerator(
              this.generatorFor(value),
              retainedBy?.context,
              next,
            );
            return;
          case "start_keys":
            enqueue(value.keys, order.fields);
            break;
          case "closure":
            pending.push(value.environment);
            break;
          case "dyn": {
            const payload = releaseDynamic(value);
            if (payload) pending.push(payload);
            break;
          }
          case "record": {
            const resource = (this.pkg.resources ?? []).find(
              (resource) =>
                resource.kind === "record" && resource.shape === value.shape,
            );
            if (resource?.kind === "record") {
              if (this.consumedResources.has(value)) break;
              if (value !== retainedBy?.finishedReceiver) {
                this.invokeFrame(
                  actor,
                  resource.close,
                  [value],
                  () => next(),
                  next,
                  rcOwner,
                  false,
                  retainedBy,
                );
                return;
              }
              this.consumedResources.add(value);
            }
            const row = this.managed.layoutOf(value);
            enqueue(
              value.fields,
              order.fields,
              row?.kind === "aggregate" ? row.release : undefined,
            );
            break;
          }
          case "enum": {
            const row = this.managed.layoutOf(value);
            enqueue(
              value.payload,
              order.fields,
              row?.kind === "variant" ? row.release?.[value.tag] : undefined,
            );
            break;
          }
          case "vector":
            enqueue(releaseVector(value), order.elements);
            break;
          case "stream": {
            const adapter = this.generatorStreams.get(value.channelId);
            if (adapter) {
              adapter.closed = true;
              if (adapter.pending !== null) pending.push(adapter.pending);
              adapter.pending = null;
              adapter.waiting = undefined;
              this.closeGenerator(adapter.generator, retainedBy?.context, next);
              return;
            }
            // A generator's stream that its reader closed already.
            if (!isPipeHandle(value)) break;
            for (const item of this.pipes.close(value, currentFault).reverse())
              pending.push(item);
            break;
          }
          case "sink": {
            const endpoint = this.senderEndpoints.get(value.channelId);
            if (endpoint) {
              this.finishSink(value, currentFault, () => {
                this.senderEndpoints.delete(value.channelId);
                if (--endpoint.owner.references === 0)
                  pending.push(endpoint.owner.sink, endpoint.owner.encoder);
                next();
              });
              return;
            } else {
              // A pipe reports the failed producer to its reader. The
              // producer's original diagnostic belongs to that actor.
              const failure =
                actor && currentFault !== null
                  ? `pipe faulted: producer actor ${actor.identity} crashed while holding a sink; no more items will arrive`
                  : currentFault;
              for (const item of this.pipes.close(value, failure).reverse())
                pending.push(item);
            }
            break;
          }
        }
      }
      done(firstFault);
    };
    next();
  }

  private closeHostResource(
    value: Extract<VmValue, { kind: "host_resource" }>,
  ): void {
    if (value.owner.closed) return;
    const resource = this.pkg.resources?.[value.resource];
    const release =
      resource?.kind === "nominal"
        ? resolveExtern({ symbol: resource.release })
        : null;
    if (release?.kind !== "directory" || release.operation.action !== "close")
      throw new Error("filesystem owner lost its selected release");
    this.directories.call(release.operation, [value]);
  }

  private newTask(
    budget?: ManagedBudget,
    type?: number,
    scopeAlive = false,
  ): TaskEntry {
    const task: TaskEntry = {
      handles: new Set(),
      scopeAlive,
      budget,
      managedType: type,
      id: this.ids.task(),
      done: false,
      finishing: false,
      value: UNIT,
      fault: null,
      actorError: null,
      cancel: () => {},
      completedAt: 0,
      changed: [],
    };
    this.tasks.set(task.id, task);
    if (budget) {
      if (type == null)
        throw new Error("task has no managed result descriptor");
      const row = this.managed.row(type);
      if (row.kind === "provider" && row.provider === "task")
        task.managedLease = budget.retain({
          value: { kind: "task", id: task.id },
          type,
        });
    }
    return task;
  }

  /// Release a finished child that no handle holds and that has no fault for
  /// its scope to report: its discarded result closes now and it leaves its
  /// scope. A join already owns every child it found; it waits for a close
  /// still running and reports a close that fails.
  private releaseUnheld(task: TaskEntry): void {
    const group = task.group;
    if (
      !group ||
      group.joining ||
      !task.done ||
      task.handles.size ||
      task.fault ||
      task.managedType == null
    )
      return;
    task.group = undefined;
    const index = group.tasks.indexOf(task);
    if (index >= 0) group.tasks.splice(index, 1);
    task.scopeAlive = false;
    this.releaseResult(group, task, () => this.releaseTaskState(task));
  }

  /// Close a finished child's untaken result for its scope, which reports a
  /// `close` that fails and waits for one still running.
  private releaseResult(
    group: TaskGroup,
    task: TaskEntry,
    released: () => void,
  ): void {
    const result = task.value;
    task.value = UNIT;
    task.taken = true;
    task.managedResult = undefined;
    task.managedReply = undefined;
    group.settling += 1;
    this.closeValueAsync(
      result,
      null,
      (fault) => {
        group.cleanupFault = combineFaults(group.cleanupFault, fault);
        released();
        group.settling -= 1;
        if (group.settling === 0)
          for (const changed of [...group.changed]) changed();
      },
      group.owner.context.actor,
      group.owner.rcOwner,
    );
  }

  private releaseTaskState(task: TaskEntry): void {
    if (task.scopeAlive || task.handles.size || !this.tasks.has(task.id))
      return;
    task.managedLease?.release();
    task.managedLease = undefined;
    this.tasks.delete(task.id);
    task.budget?.changed();
  }

  private taskFor(value: VmValue): TaskEntry {
    if (value.kind !== "task")
      throw new Error(`expected a task, got ${value.kind}`);
    const task = this.tasks.get(value.id);
    if (!task) throw new Error("task does not exist");
    return task;
  }

  private settleTask(
    task: TaskEntry,
    value: VmValue,
    fault: Fault | null,
  ): void {
    if (task.done) return;
    task.done = true;
    task.resultInitialized = true;
    task.value = value;
    task.fault = fault;
    task.budget?.changed();
    task.completedAt = ++this.completedTasks;
    for (const changed of [...task.changed]) changed();
    if (task.turn) this.turns.end(task.turn);
  }

  private retainTaskResult(
    task: TaskEntry,
    budget?: ManagedBudget,
  ): ManagedLease | undefined {
    if (!budget) return undefined;
    if (task.fault || (task.actorError && task.actorError !== "Failed"))
      return undefined;
    const row =
      task.managedType == null ? undefined : this.managed.row(task.managedType);
    if (row?.kind === "actor_call")
      return budget.retain({
        value: task.managedResult!,
        type: row.completion,
      });
    if (!row || row.kind !== "provider" || row.children[0] == null)
      throw new Error("task result lacks its canonical payload descriptor");
    return budget.retain({
      value: task.managedResult ?? task.value,
      type: row.children[0],
    });
  }

  private managedCompletion(
    task: TaskEntry,
    value: VmValue | null,
    error: string | null,
    reply?: DeliveredReply,
  ): { value: VmValue; reply: ManagedRoot } | undefined {
    if (
      task.managedType == null ||
      value === null ||
      (error !== null && error !== "Failed")
    )
      return undefined;
    const provider = this.managed.row(task.managedType);
    if (provider.kind !== "actor_call")
      throw new Error("actor completion has no canonical provider descriptor");
    const type = provider.completion;
    const result = this.managed.row(type);
    if (result.kind !== "variant")
      throw new Error("actor completion has no canonical result cases");
    const err = runtimeTag(this.pkg.variants[result.shape]!, "ResultErr");
    const failure = this.managed.row(result.cases[err]![0]!);
    if (failure.kind !== "variant")
      throw new Error("actor completion has no canonical error cases");
    if (!reply)
      throw new Error("actor completion lost its actual handler envelope");
    return {
      value: this.completion(result.shape, failure.shape, value, error),
      reply: this.replyRoot(reply),
    };
  }

  /** The replying handler's compiler descriptor types its reply envelope. */
  private replyRoot(reply: DeliveredReply): ManagedRoot {
    if (reply.handler.reply == null)
      throw new Error("actor handler lacks its reply descriptor");
    return { value: reply.value, type: reply.handler.reply };
  }

  /** A budgeted asker holds the reply's slot and descendants while it is
   * delivered, as a native reply buffer is charged before the asker takes it. */
  private replyFits(
    actor: ActorInstance | null,
    reply: DeliveredReply | undefined,
  ): boolean {
    if (!actor?.budget || !reply) return true;
    const root = this.replyRoot(reply);
    try {
      actor.budget.checkPayload(this.managed.width(root.type), [root]);
      return true;
    } catch (failure) {
      if (!(failure instanceof HeapExceeded)) throw failure;
      return false;
    }
  }

  private invokeFrame(
    actor: ActorInstance | null,
    callable: number,
    args: VmValue[],
    returned: (value: VmValue) => void,
    failed: (fault: Fault) => void,
    rcOwner: RcOwner | null = actor?.rcOwner ?? null,
    inline = false,
    retainedBy?: Activation,
    // The activation this frame runs on behalf of. Its depth carries on, so a
    // recursion through runtime callbacks reaches the frame limit as a direct
    // one does.
    invoker: Activation | undefined = retainedBy,
  ): FrameContext {
    const context: FrameContext = {
      id: actor?.id ?? "actor:root",
      actor,
      task: invoker?.context.task,
      copySteps: invoker?.context.copySteps,
      copiedFor: invoker?.context.copySteps && invoker,
      incoming: invoker?.context.incoming,
      activeTrace: invoker?.context.activeTrace,
      stage: invoker?.context.stage,
      closing: invoker?.context.closing,
      pollSuppression: invoker && this.pollsSuppressed(invoker.context) ? 1 : 0,
      retainsTransferableFrame:
        !!retainedBy?.context.generator ||
        retainedBy?.context.retainsTransferableFrame,
      rcOwner,
      returned: (value, released) => {
        retainedBy?.managedChildren.delete(frame);
        returned(value);
        released();
      },
      failed: (fault) => {
        retainedBy?.managedChildren.delete(frame);
        failed(fault);
      },
    };
    const frame = this.activate(
      this.functionAt(callable),
      args,
      null,
      null,
      undefined,
      null,
      context,
    );
    if (invoker) {
      frame.depth = invoker.depth + 1;
      frame.traceCaller = invoker;
    }
    retainedBy?.managedChildren.add(frame);
    let cancelled: Fault | null = null;
    context.cancel = (
      fault = { kind: "panic", message: "task cancelled", cancelled: true },
    ) => {
      cancelled = fault;
    };
    if (inline) {
      this.current = frame;
      this.running = true;
    } else {
      this.resumeContext(frame.context, () => {
        context.cancel = undefined;
        if (cancelled && frame.context === context) context.failed(cancelled);
        else this.runFrame(frame);
      });
    }
    return context;
  }

  private variant(
    shapeId: number | null | undefined,
    role: RuntimeVariantRole,
    payload: VmValue[] = [],
  ): VmValue {
    const shape = shapeId == null ? undefined : this.pkg.variants[shapeId];
    if (!shape)
      throw new Error(`runtime result has no variant shape ${shapeId}`);
    const tag = runtimeTag(shape, role);
    return { kind: "enum", typeId: shape.name, shape: shape.id, tag, payload };
  }

  private variantAt(
    value: VmValue,
    shape: number,
    tag?: number,
  ): Extract<VmValue, { kind: "enum" }> {
    if (
      value.kind !== "enum" ||
      value.shape !== shape ||
      (tag !== undefined && value.tag !== tag)
    ) {
      throw new TypeError(
        `expected variant ${shape}${tag === undefined ? "" : `:${tag}`}`,
      );
    }
    return value;
  }

  /// A cancellation's cleanup window closes once its cleanup has unwound the
  /// whole chain, with any failure that cleanup raised under it. A failure's
  /// stays open until recovery or terminal cleanup settles it.
  private settleCancellation(act: Activation, fault: Fault): void {
    const origin = fault.primary ?? fault;
    if (!(origin.kind === "panic" && (origin.cancelled || origin.deadline)))
      return;
    act.context.actor?.budget?.settleCleanup(
      [origin, ...(fault.secondary ?? [])].map(
        (diagnostic) => diagnostic.primary ?? diagnostic,
      ),
    );
  }

  /// Bytecode has real function identities but no file/line table. Capture
  /// up to the native snapshot's 48 physical activations at the origin, before
  /// unwind replaces them. The VM always captures available frames; it has no
  /// environment-variable trace policy. Repeated frames retain their count.
  private captureFault(act: Activation, fault: Fault): void {
    const origin = fault.primary ?? fault;
    if (origin.frames !== undefined) return;
    // A failure or a cancellation beginning to leave a frame opens its
    // account's cleanup window.
    act.context.actor?.budget?.claimCleanupReserve(origin);
    origin.stage ??= act.context.stage;
    origin.taskOrigin = act.context.task;
    origin.site = act.instruction?.source_site;
    origin.frames = [];
    let previous: number | undefined;
    let previousInstruction: OpV1 | TermV1 | undefined;
    let previousBlock: number | undefined;
    let previousIndex: number | undefined;
    for (
      let frame: Activation | null = act, count = 0;
      frame && count < 48;
      frame = frame.caller ?? frame.traceCaller ?? null, count++
    ) {
      if (!failureTextPrefix(frame.fn.name).complete) {
        previous = undefined;
        previousInstruction = undefined;
        continue;
      }
      if (
        previous === frame.fn.id &&
        frame.instruction !== undefined &&
        previousInstruction === frame.instruction &&
        previousBlock === frame.block.id &&
        previousIndex === frame.opIndex
      )
        origin.frames.at(-1)!.repeat++;
      else
        origin.frames.push({
          function: frame.fn.name,
          repeat: 1,
          site: frame.fn.source_site,
        });
      previous = frame.fn.id;
      previousInstruction = frame.instruction;
      previousBlock = frame.block.id;
      previousIndex = frame.opIndex;
    }
  }

  private errorPayloadType(shape: number, role: RuntimeVariantRole): number {
    const row = (this.pkg.managed_types ?? []).find(
      (row) => row.kind === "variant" && row.shape === shape,
    );
    if (!row || row.kind !== "variant")
      throw new Error("actor error lacks its managed variant descriptor");
    const tag = runtimeTag(this.pkg.variants[shape]!, role);
    const type = row.cases[tag]?.[0];
    if (type == null)
      throw new Error("actor error lacks its payload descriptor");
    return type;
  }

  private trappedError(
    errorShape: number,
    fault: Fault,
    budget?: ManagedBudget,
    role: "ActorErrorTrapped" | "StartErrorFaulted" = "ActorErrorTrapped",
  ): VmValue {
    const type = this.errorPayloadType(errorShape, role);
    return this.variant(errorShape, role, [
      this.crashInfo(type, fault, budget),
    ]);
  }

  private crashInfo(
    type: number,
    fault: Fault,
    budget?: ManagedBudget,
  ): VmValue {
    const origin = fault.primary ?? fault;
    const info = this.managed.row(type);
    if (info.kind !== "aggregate" || info.fields.length !== 6)
      throw new Error("crash payload lacks its six-field managed descriptor");
    const variant = (type: number) => {
      const row = this.managed.row(type);
      if (row.kind !== "variant")
        throw new Error("crash payload child is not a variant");
      return row;
    };
    const option = (type: number, value?: VmValue): VmValue =>
      this.variant(
        variant(type).shape,
        value === undefined ? "OptionNone" : "OptionSome",
        value === undefined ? [] : [value],
      );
    const someType = (type: number) => {
      const row = variant(type);
      const child =
        row.cases[runtimeTag(this.pkg.variants[row.shape]!, "OptionSome")]?.[0];
      if (child == null)
        throw new Error("crash payload option lacks its child descriptor");
      return child;
    };
    const aggregateShape = (type: number): number => {
      const row = this.managed.row(type);
      if (row.kind !== "aggregate")
        throw new Error("crash payload record lacks its descriptor");
      const shape = row.shape;
      if (shape == null)
        throw new Error("crash payload record lacks its aggregate identity");
      return shape;
    };
    const record = (type: number, fields: VmValue[]): VmValue => {
      const shape = aggregateShape(type);
      return {
        kind: "record",
        typeId: this.aggregateName(shape),
        shape,
        fields,
      };
    };
    const [kindType, trapType, , siteType, traceType, stageType] =
      info.fields as [number, number, number, number, number, number];
    const [code, reason] = faultInfo(origin);
    const kind = this.variant(
      variant(kindType).shape,
      faultCrashKindRole(origin),
    );
    const optionalTag = (type: number, tag?: number): VmValue => {
      if (tag == null || tag < 0) return option(type);
      const child = variant(someType(type));
      if (child.cases[tag]?.length !== 0)
        throw new Error("invalid crash payload tag");
      return option(type, {
        kind: "enum",
        typeId: this.variantName(child.shape),
        shape: child.shape,
        tag,
        payload: [],
      });
    };
    const vector = this.managed.row(someType(traceType));
    if (vector.kind !== "vector")
      throw new Error("crash trace lacks its vector descriptor");
    const frame = this.managed.row(vector.element);
    if (frame.kind !== "aggregate" || frame.fields.length !== 3)
      throw new Error("crash frame lacks its managed descriptor");
    const location = (type: number, id: number | undefined): VmValue => {
      if (id == null) return option(type);
      const point = this.pkg.source_sites![id]!;
      return option(
        type,
        record(someType(type), [
          stringValue(point.file),
          { kind: "i64", value: BigInt(point.line) },
          { kind: "i64", value: BigInt(point.column) },
        ]),
      );
    };
    const frames: VmValue = {
      kind: "vector",
      elementType: this.aggregateName(aggregateShape(vector.element)),
      items: (origin.frames ?? []).map((item) =>
        record(vector.element, [
          stringValue(item.function),
          location(frame.fields[1]!, item.site),
          { kind: "i64", value: BigInt(item.repeat) },
        ]),
      ),
    };
    const value = record(type, [
      kind,
      optionalTag(trapType, HEW_FAILURE_KIND_BY_CODE[code]?.trapTag),
      stringValue(
        boundedFailureMessage(faultApplicationMessage(origin) ?? reason),
      ),
      location(siteType, origin.site),
      // A capture that names no Hew frame is no trace, as on native.
      option(traceType, origin.frames?.length ? frames : undefined),
      optionalTag(stageType, fault.stage ?? origin.stage),
    ]);
    if (value.kind !== "record")
      throw new Error("crash payload is not a record");
    // Diagnostics must not replace the original failure with an allocation
    // failure. As on native, shed the trace, then the site, then the message.
    for (const omit of [null, 4, 3, 2] as const) {
      if (omit === 4) value.fields[4] = option(traceType);
      if (omit === 3) value.fields[3] = option(siteType);
      if (omit === 2) value.fields[2] = stringValue("");
      try {
        this.managed.stampGraph({ value, type });
        budget?.check([{ value, type }]);
        return value;
      } catch (error) {
        if (!(error instanceof HeapExceeded)) throw error;
      }
    }
    return value;
  }

  private completion(
    result: number | null | undefined,
    errorShape: number | null | undefined,
    value: VmValue | null,
    error: string | null,
    fault?: Fault,
    budget?: ManagedBudget,
  ): VmValue {
    if (error === "Trapped") {
      if (!fault)
        throw new Error("trapped actor completion lost its originating fault");
      return this.variant(result, "ResultErr", [
        this.trappedError(errorShape!, fault, budget),
      ]);
    }
    return error
      ? this.variant(result, "ResultErr", [
          this.variant(
            errorShape,
            actorErrorRole(error),
            (error === "Failed" || error === "Rejected") && value
              ? [value]
              : [],
          ),
        ])
      : this.variant(result, "ResultOk", [value ?? UNIT]);
  }

  // Only active incarnations belong to the scheduler. A retained handle can
  // still observe the terminal outcome after the actor releases its state.
  private retireActor(actor: ActorInstance): void {
    actor.stateLease?.release();
    actor.stateLease = undefined;
    actor.state = UNIT;
    this.actors.retire(actor);
  }

  private actorFor(value: VmValue): ActorInstance {
    if (value.kind !== "actor")
      throw new Error(`expected an actor handle, got ${value.kind}`);
    const role = this.roles.get(value.id);
    if (role) {
      const child = this.roleIncarnation(role);
      if (!child) throw new Error("supervised role is between incarnations");
      return this.actorFor(child);
    }
    const actor = this.actors.resolve(value);
    if (!actor) throw new Error(`actor ${value.id} does not exist`);
    return actor;
  }

  // Replay allocates identifiers only for sends without a parent.
  private nextRoot(): DeliveryContext["trace"] {
    const spanId = ++this.spanIdentity;
    return {
      traceIdHi: BigInt(this.trace.replay.seed),
      traceIdLo: spanId,
      spanId,
      parentSpanId: 0n,
    };
  }

  private captureDelivery(
    context: FrameContext,
    snapshot?: VmValue,
  ): DeliveryContext {
    return {
      trace: context.activeTrace ?? this.nextRoot(),
      metadata:
        snapshot?.kind === "vector" ? snapshot.storage?.metadata : undefined,
    };
  }

  private actorCall(
    act: Activation,
    term: Extract<TermV1, { op: "actor.call" }>,
  ): void {
    const args = term.args.map((arg) => this.boundary(act, arg));
    const operation = term.operation;
    const caller: CallerStamp = act.context.actor
      ? { kind: "Actor", identity: act.context.actor.identity }
      : { kind: "Task" };
    switch (operation.op) {
      case "identity": {
        const [left, right] = args;
        this.completeShim(act, term, {
          kind: "bool",
          value: actorIdentical(left, right),
        });
        return;
      }
      case "spawn": {
        const layout = this.pkg.actors?.find(
          (actor) => actor.id === operation.actor,
        );
        if (!layout)
          throw new Error(`actor layout ${operation.actor} is missing`);
        let capacity = layout.mailbox_capacity ?? null;
        let waiterLimit = layout.mailbox_waiters ?? capacity ?? 0;
        if (layout.mailbox_dynamic) {
          const waiting = args.pop();
          const queued = args.pop();
          if (queued?.kind !== "i64" || waiting?.kind !== "i64")
            throw new Error("actor spawn lacks integer mailbox limits");
          if (
            queued.value < 1n ||
            queued.value > 2147483647n ||
            waiting.value < 0n ||
            waiting.value > 2147483647n
          ) {
            const fault: Fault = {
              kind: "panic",
              message: "invalid mailbox limits",
              actorSendFailed: true,
            };
            this.running = false;
            this.closeValueAsync(
              { kind: "record", typeId: "", fields: args },
              fault.message,
              (closeFault) => {
                this.raiseConstructionFault(
                  act,
                  combineFaults(fault, closeFault)!,
                  term.unwind,
                );
              },
              act.context.actor,
              act.rcOwner,
            );
            return;
          }
          capacity = Number(queued.value);
          waiterLimit = Number(waiting.value);
        }
        let supplied = 0;
        const handle: ActorHandle = { kind: "actor", id: this.ids.actor() };
        const actor: ActorInstance = {
          handle,
          rcOwner: act.rcOwner ?? { blocks: new Set(), closed: false },
          identity: ++this.actorIdentity,
          id: handle.id,
          layout,
          state: {
            kind: "record",
            typeId: "",
            fields: layout.state_fields.map((field) =>
              field.deferred ? UNIT : (args[supplied++] ?? UNIT),
            ),
          },
          mailbox: [],
          sysMailbox: [],
          links: new Map(),
          monitors: [],
          timers: new Set(),
          disposals: [],
          disposalLeases: [],
          admission: {
            capacity,
            waiterLimit,
            callers: new Map(),
            timers: new Set(),
          },
          busy: true,
          constructing: true,
          restarting: act.context.restart ?? false,
          alive: true,
          completed: false,
          closing: false,
          terminating: false,
          drainingMailbox: false,
          mailboxDrained: [],
          closingFault: null,
          crashing: null,
          active: null,
          turn: null,
          wait: null,
          terminalHook: null,
          closed: [],
        };
        actor.rcOwner.builder = null;
        actor.rcOwner.arriving = new Set(actor.rcOwner.blocks);
        this.actors.register(actor);
        if (this.host.observe.hot && layout.state_type != null)
          this.managed.produced({
            identity: actor,
            value: actor.state,
            type: layout.state_type,
            slots: true,
          });
        this.trace.allocateId("actor", actor.id, act.context.id);
        this.trace.snapshot("actor.spawn", { actor_id: actor.id });
        act.context.cancel = (
          fault = {
            kind: "panic",
            message: "actor construction cancelled",
            cancelled: true,
          },
        ) => {
          actor.closing = true;
          if (actor.active) {
            actor.active.pendingCancellation ??= fault;
            actor.active.cancel?.(actor.active.pendingCancellation);
          }
        };
        const failed = (fault: Fault) => {
          act.context.cancel = undefined;
          actor.budget?.beginTerminalCleanup();
          actor.active = null;
          actor.alive = false;
          actor.constructing = false;
          act.rcOwner = null;
          this.cancelActorTimers(actor);
          this.drainMailbox(actor, this.faultText(fault), (payloadFault) => {
            const primary = combineFaults(fault, payloadFault)!;
            this.closeValueAsync(
              actor.state,
              this.faultText(primary),
              (stateFault) => {
                const retained = combineFaults(primary, stateFault)!;
                this.sweepRcOwner(actor.rcOwner, actor, (sweepFault) => {
                  actor.budget?.endTerminalCleanup();
                  actor.completed = true;
                  actor.endOutcome = {
                    reason:
                      retained.kind === "panic" && retained.cancelled
                        ? "Terminated"
                        : "Crashed",
                    crashKind: faultCrashKindRole(retained),
                    fault: retained,
                  };
                  this.propagateExitToLinks(actor);
                  this.notifyMonitorsOnEnd(actor);
                  this.retireActor(actor);
                  for (const closed of actor.closed.splice(0)) closed();
                  this.raiseConstructionFault(
                    act,
                    combineFaults(retained, sweepFault)!,
                    term.unwind,
                  );
                });
              },
              actor,
              actor.rcOwner,
            );
          });
        };
        const started = () => {
          if (actor.closing) {
            failed(
              actor.active?.pendingCancellation ?? {
                kind: "panic",
                message: "actor construction cancelled",
                cancelled: true,
              },
            );
            return;
          }
          actor.constructing = false;
          actor.active = null;
          act.context.cancel = undefined;
          act.rcOwner = null;
          actor.busy = false;
          this.startPeriodicTimers(actor);
          this.dispatchActor(actor);
          this.completeShim(act, term, handle);
          this.current = act;
          this.running = true;
        };
        // Construction enters the same interpreter loop as its caller. Only
        // a real suspension queues work and advances deterministic scheduling.
        const start = () => {
          if (layout.start != null) {
            actor.active = this.beginTurn(
              this.invokeFrame(
                actor,
                layout.start,
                [actor.state],
                started,
                failed,
                actor.rcOwner,
                true,
              ),
              true,
            );
            this.latchConstruction(actor.active, act.context);
          } else started();
        };
        if (layout.max_heap_bytes != null) {
          actor.budget = new ManagedBudget(
            this.managed,
            BigInt(layout.max_heap_bytes),
            (root) => this.adoptManaged(root, actor),
          );
          if (layout.state_type == null)
            throw new Error("limited actor state lacks a managed descriptor");
          try {
            actor.stateLease = actor.budget.retain({
              value: actor.state,
              type: layout.state_type,
              slots: true,
            });
          } catch (error) {
            if (!(error instanceof HeapExceeded)) throw error;
            // The account never held this state, so its cleanup isn't charged.
            actor.budget = undefined;
            this.running = false;
            failed({ kind: "trap", trap: "heap_exceeded" });
            return;
          }
        } else if (layout.state_type != null)
          this.adoptManaged(
            { value: actor.state, type: layout.state_type, slots: true },
            actor,
          );
        actor.rcOwner.arriving = undefined;
        if (layout.init == null) {
          start();
          return;
        }
        const given = args.slice(supplied);
        let init: FrameContext;
        try {
          init = this.invokeFrame(
            actor,
            layout.init,
            [actor.state, ...given],
            start,
            failed,
            actor.rcOwner,
            true,
          );
        } catch (error) {
          if (!(error instanceof HeapExceeded)) throw error;
          // `init` never ran, so its arguments still belong to the spawner.
          const fault: Fault = { kind: "trap", trap: "heap_exceeded" };
          this.running = false;
          this.closeValueAsync(
            { kind: "record", typeId: "", fields: given },
            this.faultText(fault),
            (closeFault) => failed(combineFaults(fault, closeFault)!),
            act.context.actor,
            act.rcOwner,
          );
          return;
        }
        actor.active = this.beginTurn(init, true);
        this.latchConstruction(actor.active, act.context);
        return;
      }
      case "mailbox_limits": {
        const [selector, capacity, waiters] = args;
        if (
          selector?.kind !== "i64" ||
          capacity?.kind !== "i64" ||
          waiters?.kind !== "i64"
        )
          throw new Error("invalid mailbox limits operands");
        const actor = act.context.actor;
        const finish = (value: bigint) =>
          this.completeShim(act, term, { kind: "i64", value });
        if (!actor || actor.closing || !actor.alive) return finish(-1n);
        const admission = actor.admission;
        if (admission.capacity === null) return finish(-2n);
        const mode = selector.value;
        if (mode === 4n) return finish(BigInt(admission.capacity));
        if (mode === 5n) return finish(BigInt(admission.waiterLimit));
        if (mode < 1n || mode > 3n) return finish(-1n);
        if (
          mode !== 2n &&
          (capacity.value < 1n || capacity.value > 2147483647n)
        )
          return finish(-3n);
        if (mode !== 1n && (waiters.value < 0n || waiters.value > 2147483647n))
          return finish(-4n);
        // Install the pair before any promoted sender can call back.
        const previous = admission.capacity;
        if (mode !== 1n) admission.waiterLimit = Number(waiters.value);
        if (mode !== 2n) admission.capacity = Number(capacity.value);
        if (admission.capacity > previous) this.wakeAdmission(actor);
        return finish(0n);
      }
      case "timer_schedule": {
        const [target, after, overdue, hasOverdue, payload] = args;
        const actor = this.actorFor(target!);
        if (
          actor !== act.context.actor ||
          after?.kind !== "i64" ||
          overdue?.kind !== "i64" ||
          hasOverdue?.kind !== "bool" ||
          payload?.kind !== "record"
        )
          throw new Error("timer schedule lost its checked owner or timing");
        const handler = actor.layout.handlers.find(
          (handler) => handler.message_id === operation.message,
        );
        if (!handler) throw new Error("timer schedule lost its handler");
        if (actor.closing) {
          this.running = false;
          const refused: Fault = {
            kind: "panic",
            actorSendFailed: true,
            message: "actor timer admission is closed",
          };
          this.closeValueAsync(
            payload,
            faultReport(refused),
            (fault) => {
              this.raiseFault(act, combineFaults(refused, fault)!, term.unwind);
              this.resumeContext(act.context, () => this.runFrame(act));
            },
            actor,
            act.rcOwner,
          );
          return;
        }
        // A pending message counts against its actor's budget from the arm,
        // as a pending send does, until it is cancelled or delivered.
        let armedLease: ManagedLease | undefined;
        try {
          if (actor.budget)
            armedLease = this.acquireActorMessage(
              actor,
              handler,
              payload.fields,
            );
        } catch (error) {
          if (!(error instanceof HeapExceeded)) throw error;
          this.raiseFault(
            act,
            { kind: "trap", trap: "heap_exceeded" },
            term.unwind,
          );
          return;
        }
        const delivery = this.captureDelivery(act.context, args[5]!);
        let phase: "scheduled" | "fired" | "started" | "cancelled" | "overdue" =
          "scheduled";
        let pending: VmValue | null = payload;
        let overdueAt: number | null = null;
        let disarm: (() => void) | null = null;
        const forget = () => {
          disarm?.();
          disarm = null;
          actor.timers.delete(timer);
          timer.withdraw?.();
        };
        const miss = (mailboxDiscard: boolean) => {
          if (phase !== "fired") return;
          phase = hasOverdue.value ? "overdue" : "cancelled";
          forget();
          if (mailboxDiscard && !hasOverdue.value)
            this.trace.snapshot("actor.timer_discarded", {
              actor_id: actor.id,
              handler: handler.name,
            });
          if (!hasOverdue.value || !actor.alive) return;
          const fault: Fault = {
            kind: "panic",
            timerOverdue: true,
            message: "actor timer did not start before its overdue deadline",
          };
          if (actor.active) {
            actor.active.pendingCancellation ??= fault;
            actor.active.cancel?.(actor.active.pendingCancellation);
          } else this.crashActor(actor, fault, handler);
        };
        const dueAt =
          this.trace.virtualTimeMs +
          Math.max(0, Number(after.value) / 1_000_000);
        const timer: DeliveryTimer = {
          dueAt,
          cancel: () => {
            if (phase !== "overdue") phase = "cancelled";
            forget();
            if (pending) {
              if (armedLease) actor.disposalLeases.push(armedLease);
              armedLease = undefined;
              actor.disposals.push(pending);
              pending = null;
              this.dispatchActor(actor);
            }
          },
          started: () => {
            if (
              phase === "fired" &&
              overdueAt !== null &&
              this.trace.virtualTimeMs >= overdueAt
            )
              miss(false);
            const allowed = phase !== "overdue";
            if (phase === "fired") phase = "started";
            forget();
            return allowed;
          },
          discarded: (reason) => miss(reason === "mailbox"),
        };
        actor.timers.add(timer);
        disarm = this.scheduler.at(dueAt, () => {
          disarm = null;
          if (phase !== "scheduled") return;
          phase = "fired";
          pending = null;
          if (hasOverdue.value) {
            overdueAt =
              this.trace.virtualTimeMs + Number(overdue.value) / 1_000_000;
            disarm = this.scheduler.after(overdue.value, () => miss(false));
          }
          const managedLease = armedLease;
          armedLease = undefined;
          this.submitTimer(
            actor,
            timer,
            handler,
            payload.fields,
            operation.policy,
            delivery,
            managedLease,
          );
        });
        // A request cancels everything future-dated, including what an
        // accepted turn schedules from then on.
        if (this.phase !== "running") timer.cancel();
        this.completeShim(act, term, {
          kind: "timer",
          resource: operation.resource,
          cancel: () => timer.cancel(),
          closed: false,
        });
        return;
      }
      case "stream_start": {
        // First pull can happen after the lexical scope and its frame have ended.
        const delivery = this.captureDelivery(act.context, args[2]);
        const [target, payload] = args;
        const fields = fieldsOf(payload!);
        const sink = fields.at(-1)!;
        const resultShape = this.prepareStreamResult(
          sink,
          operation.actor,
          operation.message,
        );
        const stream: ActorStream = {
          reader: this.waitOwner(act.context),
          reading: false,
          acknowledged: false,
        };
        this.actorStreams.set(this.pipes.identity(sink), stream);
        let withdrawn = false;
        let removeWait = () => {};
        const wait = (withdraw: () => void) => {
          removeWait = withdraw;
        };
        const discard = (
          reason: string,
          refusal: "Dead" | "Full" | "NodeNotRunning",
        ) => {
          this.pipes.submitted(sink);
          if (this.pipes.awaitsStreamResult(sink))
            this.pipes.finishStreamResult(
              sink,
              this.streamResult(resultShape, refusal),
            );
          const reader = "layout" in stream.reader ? stream.reader : null;
          this.closeValueAsync(
            payload!,
            reason,
            (fault) => {
              if (fault && reader) this.crashActor(reader, fault);
            },
            reader,
          );
        };
        const admit = () => {
          if (withdrawn) return;
          if (this.refusesRootCall(act.context, target!)) {
            if (this.refusalEndsMain(act.context)) return;
            discard("actor stream admission is closed", "NodeNotRunning");
            return;
          }
          // A role on its way back with its slot vacant takes the stream
          // once its incarnation returns.
          const role = "id" in target! ? this.roles.get(target.id) : undefined;
          const vacantReturning = () =>
            !!role &&
            !this.roleOwner(role)?.book[role.child]?.occupant &&
            returning(this.roleRuling(role) ?? "Gone");
          if (vacantReturning()) {
            const waiters: Array<() => void> = [];
            const unwatch = this.watchRoles(
              () => !vacantReturning(),
              () => {
                for (const waiter of waiters.splice(0)) waiter();
              },
            );
            wait(this.onCallReady(waiters, admit));
            const removeRoleWait = removeWait;
            removeWait = () => {
              removeRoleWait();
              unwatch();
            };
            return;
          }
          const actor = this.actorFor(target!);
          stream.target = actor;
          const closed = this.refusesSender(actor, act.context.actor);
          const full = this.mailboxFull(actor);
          if (!closed && full) {
            const withdraw = this.parkAdmission(actor, act.context, admit);
            if (withdraw) {
              wait(withdraw);
              return;
            }
          }
          if (closed || full) {
            discard(
              closed
                ? "stream producer is closed"
                : "stream producer mailbox is full",
              closed ? "Dead" : "Full",
            );
          } else {
            const handler = actor.layout.handlers.find(
              (handler) =>
                handler.message_id === operation.message && handler.streams,
            );
            if (!handler)
              throw new Error("stream request has no producer handler");
            let managedLease: ManagedLease | undefined;
            try {
              managedLease = this.acquireActorMessage(actor, handler, fields);
            } catch (error) {
              if (!(error instanceof HeapExceeded)) throw error;
              this.failActorBudget(actor);
              discard(error.message, "Dead");
              return;
            }
            this.pipes.submitted(sink);
            actor.mailbox.push({
              delivery,
              managedLease,
              caller,
              handler,
              payload: fields,
              reply: false,
              obligated: true,
              // Admission transfers the payload to the queue. The handler
              // or mailbox drain owns its release even on a failed turn.
              complete: (_value, _error, drained) => drained?.(null),
            });
            this.dispatchActor(actor);
          }
        };
        this.pipes.deferStart(
          sink,
          payload!,
          admit,
          () => {
            removeWait();
            removeWait = () => {};
          },
          () => {
            withdrawn = true;
            removeWait();
            removeWait = () => {};
          },
          () => {
            stream.acknowledged = true;
            stream.release?.();
          },
        );
        this.completeShim(act, term, UNIT);
        return;
      }
      case "call_start": {
        const task = this.newTask(
          act.context.actor?.budget,
          term.result && term.result !== "never"
            ? (term.result.managed_type ?? undefined)
            : undefined,
        );
        const cancelRequest = this.ask(
          operation.protocol,
          args,
          term.args,
          (value, error, closeFault, root, actorFault) => {
            task.actorFault = actorFault;
            const reply = this.managedCompletion(task, value, error, root);
            if (
              reply &&
              !closeFault &&
              !this.replyFits(act.context.actor, root)
            ) {
              const fault: Fault = { kind: "trap", trap: "heap_exceeded" };
              this.captureFault(act, fault);
              task.actorError = "Trapped";
              task.actorFault = fault;
              this.settleTask(task, UNIT, fault);
              this.failActorBudget(act.context.actor!, fault);
              return false;
            }
            task.managedResult = reply?.value;
            task.managedReply = reply?.reply.value;
            task.actorError = error;
            this.settleTask(task, value ?? UNIT, closeFault ?? null);
            return true;
          },
          term.request_shapes,
          (actor) => {
            task.actorTarget = actor;
            for (const changed of [...task.changed]) changed();
          },
        );
        task.close = (done) =>
          cancelRequest((fault) => {
            this.settleTask(task, UNIT, fault);
            done(fault);
          });
        this.completeShim(act, term, { kind: "task", id: task.id });
        return;
      }
      case "call_take": {
        const task = this.taskFor(args[0]!);
        if (!task.done)
          throw new Error("actor completion taken before readiness");
        act.fault ??= task.fault;
        const value = task.value;
        const lease = this.retainTaskResult(task, act.context.actor?.budget);
        if (lease) act.managedInputs.push(lease);
        task.value = UNIT;
        task.taken = true;
        const result =
          task.managedResult ??
          this.completion(
            term.result_shape,
            term.error_shape,
            value,
            task.actorError,
            task.actorFault,
            act.accountActor?.budget,
          );
        task.managedResult = undefined;
        task.managedReply = undefined;
        this.completeShim(act, term, result);
        task.handles.delete(args[0]!);
        this.managed.retire(args[0]!);
        task.budget?.changed();
        this.releaseUnheld(task);
        this.releaseTaskState(task);
        return;
      }
      case "submit": {
        const request = args[0];
        if (request?.kind !== "record")
          throw new Error("submission has no addressed request");
        const [target, member, payload] = request.fields;
        if (member?.kind !== "i64" || payload?.kind !== "record")
          throw new Error("invalid message description");
        const shapes = term.submission_shapes;
        if (!shapes) throw new Error("submission lacks its result shapes");
        // A returned message carries the original context through readdressing.
        const delivery = (payload.delivery ??= this.captureDelivery(
          act.context,
          request.fields[3],
        ));
        const accepted = (discarded: boolean) =>
          this.variant(term.result_shape, "ResultOk", [
            this.variant(
              shapes.success,
              discarded ? "DeliveryDiscarded" : "DeliveryAccepted",
            ),
          ]);
        const rejected = (reason: string) =>
          this.variant(term.result_shape, "ResultErr", [
            this.variant(term.error_shape, "ActorErrorRejected", [
              {
                kind: "record",
                typeId: this.aggregateName(shapes.failure!),
                shape: shapes.failure!,
                fields: [
                  this.variant(shapes.reason, sendErrorRole(reason)),
                  request,
                ],
              },
            ]),
          ]);
        // Admission borrows the sender's budget. Once admitted, a one-way
        // message has no request expiry and owns its fields until dispatch.
        const deadline = this.sendDeadline(act);
        let removeTimer: (() => void) | undefined;
        let wake: ((complete: () => void) => void) | null = null;
        let withdrawn = false;
        let removeWait = () => {};
        const finish = (value: VmValue) => {
          withdrawn = true;
          removeWait();
          removeTimer?.();
          if (wake) wake(() => this.completeShim(act, term, value));
          else this.completeShim(act, term, value);
        };
        const park = () => {
          wake ??= this.parkCall(act, term, (done) => {
            withdrawn = true;
            removeWait();
            removeTimer?.();
            this.closeValueAsync(
              payload,
              this.pipeFault(act),
              done,
              act.context.actor,
              act.rcOwner,
            );
          });
        };
        const submit = () => {
          if (withdrawn) return;
          if (this.refusesRootCall(act.context, target!)) {
            if (this.refusalEndsMain(act.context)) park();
            else finish(rejected("LocalShutdown"));
            return;
          }
          if (deadline !== undefined && deadline <= this.trace.virtualTimeMs) {
            finish(rejected("TimedOut"));
            return;
          }
          const admitted = this.admissionTarget(target!, act.context.actor);
          if ("refused" in admitted) {
            finish(rejected(admitted.refused));
            return;
          }
          const actor = admitted.actor;
          const handler = actor.layout.handlers.find(
            (handler) => handler.message_id === Number(member.value),
          );
          if (!handler) throw new Error("submission names no actor handler");
          const message: ActorMessage = {
            delivery,
            caller,
            handler,
            payload: payload.fields,
            reply: false,
            obligated: false,
            complete: (_value, _error, drained) => drained?.(null),
          };
          const status = this.admitActorMessage(actor, message);
          if (status === "trapped") {
            removeTimer?.();
            // The receiver faulted before its queue acquired the payload.
            // Return the whole request without running sender cleanup here.
            finish(rejected("Backpressure"));
            return;
          }
          if (
            status === "refused" ||
            (status === "would_wait" && operation.policy === "reject")
          ) {
            finish(rejected("Full"));
            return;
          }
          if (status === "would_wait") {
            const withdraw = this.parkAdmission(actor, act.context, submit);
            if (!withdraw) {
              finish(rejected("Full"));
              return;
            }
            removeWait = withdraw;
            if (deadline !== undefined)
              removeTimer ??= this.scheduler.at(deadline, submit);
            park();
            if (act.context.parked)
              this.parkInTurn(
                act,
                "mailbox wait",
                [actor],
                [],
                act.context.cancel,
              );
            return;
          }
          if (status === "closed") finish(rejected("Dead"));
          else finish(accepted(status === "discarded"));
        };
        submit();
        return;
      }
      case "supervisor_spawn": {
        const layout = this.pkg.supervisors?.find(
          (layout) => layout.id === operation.supervisor,
        );
        if (!layout) throw new Error("supervisor descriptor is missing");
        const setCount = layout.children.filter(
          (child) => child.set_limit,
        ).length;
        // The intensity operands follow all set sizes. Keep both in their
        // original width, including windows below one scheduler tick.
        const restarts = args.at(-2);
        const window = args.at(-1);
        if (restarts?.kind !== "i64" || window?.kind !== "i64")
          throw new Error("supervisor requires a restart count and duration");
        const validIntensity = restarts.value >= 0n && window.value > 0n;
        const configured = args.slice(0, args.length - 2 * setCount - 2);
        // Config, then each backoff child's `(initial, maximum)` pair and each
        // evaluated stop bound, both in declaration order.
        const pairs = layout.children.filter((child) => child.backoff).length;
        const bounds = layout.children.filter(
          (child) => child.stop_bound,
        ).length;
        const config = configured.slice(
          0,
          configured.length - 2 * pairs - bounds,
        );
        let pair = config.length;
        const declared = layout.children.map((child) => {
          if (!child.backoff) return null;
          const initial = configured[pair];
          const maximum = configured[pair + 1];
          pair += 2;
          return initial?.kind === "i64" && maximum?.kind === "i64"
            ? { initial: initial.value, maximum: maximum.value }
            : undefined;
        });
        let bound = pair;
        // A bound already passed acts as `0s`.
        const stopBounds = layout.children.map((child) => {
          if (!child.stop_bound) return null;
          const value = configured[bound++];
          if (value?.kind !== "i64")
            throw new Error("child stop bound is not a duration");
          return value.value < 0n ? 0 : Number(value.value);
        });
        const validBackoff = declared.every(
          (backoff) =>
            backoff === null ||
            (backoff !== undefined &&
              ((backoff.initial === 0n && backoff.maximum === 0n) ||
                (backoff.initial > 0n && backoff.maximum >= backoff.initial))),
        );
        // Every set contributes one pair after the bounds. Absence of a
        // template is structural, so a negative user count cannot mean empty.
        let size = configured.length;
        let validSize = true;
        const declarations = layout.children.map(
          (spec, index): ChildDeclaration => {
            let initial = 1;
            let maximum: number | null = 1;
            if (spec.set_limit) {
              const count = args[size++];
              const max = args[size++];
              if (count?.kind !== "i64" || max?.kind !== "i64")
                throw new Error("children set requires integer count and max");
              const unbounded = spec.set_limit === "unbounded";
              const countLimit = unbounded ? 2147483647n : max.value;
              if (
                (unbounded
                  ? max.value !== 0n
                  : max.value < 0n || max.value > 2147483647n) ||
                (spec.spawn == null
                  ? count.value !== -1n
                  : count.value < 0n || count.value > countLimit)
              )
                validSize = false;
              initial = spec.spawn == null ? 0 : Number(count.value);
              maximum = unbounded ? null : Number(max.value);
            }
            return {
              spec,
              index,
              initial,
              maximum,
              reserved: initial,
              nextMember: 0,
              members: new Set(),
              stopBound: stopBounds[index] ?? null,
              backoff: declared[index] ?? null,
            };
          },
        );
        if (!validIntensity || !validBackoff || !validSize) {
          const fault: Fault = {
            kind: "panic",
            message: !validIntensity
              ? "supervisor intensity requires a non-negative restart count and a window greater than 0ns"
              : !validBackoff
                ? "supervisor backoff requires positive initial and maximum >= initial, or both zero"
                : "children count and max must be between 0 and 2147483647, with count <= max",
          };
          this.running = false;
          this.closeValueAsync(
            { kind: "record", typeId: "", fields: config },
            fault.message,
            (closeFault) => {
              this.raiseConstructionFault(
                act,
                combineFaults(fault, closeFault)!,
                term.unwind,
              );
            },
            act.context.actor,
            act.rcOwner,
          );
          return;
        }
        const owner: SupervisorInstance = {
          id: this.ids.supervisor(),
          identity: 0n,
          layout,
          config,
          declarations,
          children: new Map(),
          nextRole: layout.children.length,
          pendingStarts: new Set(),
          recovering: new Set(),
          book: {},
          ending: null,
          restarting: [],
          constructor: null,
          spawnedBy: act.context,
          memberStarts: new Set(),
          startsUnderway: 0,
          pendingRestarts: [],
          joinRestart: null,
          groupRoles: null,
          returning: new Set(),
          spent: new Set(),
          crashedIncarnations: new Map(),
          completed: false,
          alive: true,
          terminating: false,
          teardownChild: null,
          maxRestarts: restarts.value,
          windowNs: window.value,
          restartTimes: [],
          restartDelays: new Map(),
          restartTimers: new Map(),
          closed: [],
        };
        this.supervisors.set(owner.id, owner);
        const nested = act.context.nestedRole;
        const argument = nested?.made;
        if (nested) {
          nested.made = owner;
          owner.madeFor = { owner: nested.owner, child: nested.child };
          if (argument) argument.madeFor = undefined;
        }
        this.declareRoles(owner);
        if (argument) this.resumeConstruction(argument);
        this.trace.allocateId("supervisor", owner.id, act.context.id);
        this.trace.snapshot("supervisor.spawn", { supervisor_id: owner.id });
        this.running = false;
        act.context.turn!.state = "outside";
        const order = this.initialRoles(owner);
        let fault: Fault | null = null;
        const fail = (cause: Fault) => {
          if (fault) return;
          fault = cause;
          owner.closed.push(() => {
            act.context.cancel = undefined;
            this.raiseConstructionFault(act, fault!, term.unwind);
          });
          if (owner.constructor)
            owner.constructor.pendingCancellation ??= cause;
          this.stopSupervisor(owner);
        };
        act.context.cancel = (
          cause = {
            kind: "panic",
            message: "construction cancelled",
            cancelled: true,
          },
        ) => fail(cause);
        const next = () => {
          const { value: child, done } = order.next();
          if (!done) {
            this.startChild(owner, child, next, fail);
            this.latchConstruction(owner.constructor, act.context);
          } else {
            act.context.cancel = undefined;
            owner.restarting = null;
            // The supervisor's own actor takes the identity after its
            // children's, as natively.
            owner.identity = ++this.actorIdentity;
            this.completeShim(act, term, { kind: "supervisor", id: owner.id });
            this.resumeContext(act.context, () => this.runFrame(act));
            this.resumeConstruction(owner);
          }
        };
        next();
        return;
      }
      case "supervisor_children":
      case "supervisor_child": {
        const handle = args[0];
        if (handle?.kind !== "supervisor")
          throw new Error("expected a supervisor handle");
        const owner = this.supervisorFor(handle);
        const spec = owner.layout.children[operation.child];
        if (!spec) throw new Error("supervisor child is missing");
        if (operation.op === "supervisor_children") {
          this.completeShim(act, term, {
            kind: "children",
            owner: handle.id,
            declaration: operation.child,
          });
          return;
        }
        const ownerId = handle.id;
        const id = `${ownerId}:role:${operation.child}`;
        if (!this.roles.has(id))
          this.roles.set(id, { ownerId, child: operation.child });
        this.completeShim(act, term, {
          kind: "actor" in spec.role ? "actor" : "supervisor",
          id,
        });
        return;
      }
      case "supervisor_start":
      case "supervisor_replay": {
        const owner = args[0];
        if (owner?.kind !== "supervisor")
          throw new Error("expected a supervisor handle");
        const keys: StartKeys = {
          kind: "start_keys",
          owner: owner.id,
          declaration: operation.child,
          spawn: operation.spawn,
          keys: args.slice(1),
          types: this.functionAt(operation.spawn)
            .params.slice(1)
            .map((param) => param.managed_type!),
        };
        if (operation.op === "supervisor_start")
          this.startMember(act, term, keys);
        else {
          const member = act.context.initialMember;
          if (
            !member ||
            member.replay ||
            member.declaration !==
              this.supervisorFor(owner).declarations[operation.child]
          )
            throw new Error(
              "replay keys must belong to the current initial member",
            );
          member.replay = keys;
          this.completeShim(act, term, UNIT);
        }
        return;
      }
      case "retry_start": {
        const keys = args[0];
        if (keys?.kind !== "start_keys")
          throw new Error("retry requires refused start keys");
        this.startMember(act, term, keys);
        return;
      }
      case "await_restarted": {
        const target = args[0]!;
        const role = "id" in target ? this.roles.get(target.id) : undefined;
        if (!role) {
          if (target.kind !== "actor" && target.kind !== "supervisor")
            throw new Error("restarted requires an actor or supervisor handle");
          this.completeShim(act, term, UNIT);
          return;
        }
        // `restarted` reads the role's effective ruling only: it returns once
        // the role is live or gone (spec 5.10.3).
        const settled = () => {
          return !returning(this.roleRuling(role) ?? "Gone");
        };
        if (settled()) {
          this.completeShim(act, term, UNIT);
          return;
        }
        // A turn of an actor a group restart is stopping cannot wait for a
        // role the same restart takes: it is cut at once (T6).
        const actor = act.context.actor;
        const check = () => {
          if (actor && this.waitsOnOwnStop(actor, role))
            this.beginEnd(actor, "ownStop");
        };
        const unwatch = this.watchRoles(settled, () => {
          withdrawCheck();
          wake(() => this.completeShim(act, term, UNIT));
        });
        const withdrawCheck = this.onCallReady(this.restartWaits, check);
        const wake = this.parkCall(act, term, (done) => {
          unwatch();
          withdrawCheck();
          done(null);
        });
        check();
        return;
      }
      case "stop":
      case "terminate": {
        const target = args[0]!;
        const cause = operation.op === "terminate" ? "terminate" : "stop";
        const role = "id" in target ? this.roles.get(target.id) : undefined;
        if (role) this.roleRequest(role, cause);
        else if (target.kind === "actor") this.requestEnd(target, cause);
        else if (target.kind === "supervisor")
          this.stopTopLevel(this.supervisorFor(target), cause === "terminate");
        else
          throw new Error(
            `${operation.op} requires an actor or supervisor handle`,
          );
        this.completeShim(act, term, UNIT);
        return;
      }
      case "await_stopped":
        this.awaitStopped(act, term, args[0]!);
        return;
      case "self_handle":
        if (!act.context.actor)
          throw new Error("self handle outside an actor turn");
        this.completeShim(act, term, act.context.actor.handle);
        return;
      case "local_observation": {
        const result = this.handleLocalObservation(
          act,
          term,
          operation.kind,
          args,
        );
        this.completeShim(act, term, result);
        return;
      }
      default: {
        const exhaustive: never = operation;
        throw new Error("unhandled actor operation: " + String(exhaustive));
      }
    }
  }

  /// A Clone that a copy runs belongs to the function that makes the copy, so
  /// its polls answer to that function's deferred regions and cancellation. So
  /// do those of a callback that the Clone runs, and a generator's body to the
  /// deferred regions of its consumer.
  /// The chain of makers is walked in a loop: a recursion through Clone
  /// nests one maker per level, as deep as the frame limit.
  private pollsSuppressed(context: FrameContext): boolean {
    for (let at: FrameContext | undefined = context; at; ) {
      if (at.pollSuppression) return true;
      at = at.copiedFor?.context ?? at.consumer;
    }
    return false;
  }

  private observedCancellation(act: Activation): Fault | undefined {
    for (
      let at: Activation | null | undefined = act;
      at;
      at = at.context.copiedFor ?? at.context.consumer?.activeFrame
    ) {
      const fault = at.context.pendingCancellation ?? this.scopeDeadline(at);
      if (fault) return fault;
    }
    return undefined;
  }

  /// Whether a scope around `act`, or around the work it runs for, issued
  /// this deadline and is still unwinding to it.
  private deadlineIsOpen(act: Activation, deadline: Fault): boolean {
    if (this.scopeDeadline(act, deadline)) return true;
    for (
      let maker = act.context.copiedFor;
      maker;
      maker = maker.context.copiedFor
    ) {
      if (
        maker.context.pendingCancellation === deadline ||
        this.scopeDeadline(maker, deadline)
      )
        return true;
    }
    return false;
  }

  private scopeDeadline(act: Activation, expected?: Fault): Fault | undefined {
    for (
      let frame: Activation | null = act;
      frame?.context === act.context;
      frame = frame.caller
    ) {
      for (const group of frame.scopes.values())
        if (group.deadline && (!expected || group.deadline === expected))
          return group.deadline;
    }
    return undefined;
  }

  /// The deadline of a request `act` sends. A deferred region runs to its end
  /// after its function's deadline, so what it sends has none.
  private sendDeadline(act: Activation): number | undefined {
    return this.pollsSuppressed(act.context)
      ? undefined
      : this.requestDeadline(act);
  }

  private requestDeadline(act: Activation): number | undefined {
    let root = act;
    while (root.context.copiedFor) root = root.context.copiedFor;
    let deadline = root.context.requestDeadline;
    for (let at: Activation | undefined = act; at; at = at.context.copiedFor) {
      for (
        let frame: Activation | null = at;
        frame?.context === at.context;
        frame = frame.caller
      ) {
        for (const group of frame.scopes.values()) {
          if (group.expiresAt !== undefined)
            deadline = Math.min(deadline ?? Infinity, group.expiresAt);
        }
      }
    }
    return deadline;
  }

  private ask(
    protocol: ActorProtocol,
    inputs: VmValue[],
    operands: readonly { decision: string }[],
    complete: (
      value: VmValue | null,
      error: string | null,
      closeFault?: Fault | null,
      reply?: DeliveredReply,
      actorFault?: Fault,
    ) => boolean,
    shapes?: RequestShapes | null,
    selectedTarget?: (actor: ActorInstance) => void,
  ): (done: (fault: Fault | null) => void) => void {
    let settled = false;
    let admitted = false;
    let closing = false;
    const owner = this.current.context.actor;
    const sender = this.current;
    const rcOwner = this.current.rcOwner;
    const deadline = this.sendDeadline(this.current);
    let cancelTimer: (() => void) | undefined;
    let message: ActorMessage | undefined;
    let removeWait: (() => void) | undefined;
    const caller: CallerStamp = owner
      ? { kind: "Actor", identity: owner.identity }
      : { kind: "Task" };
    let receiver: ActorInstance | null = null;
    const finish: ActorMessage["complete"] = (
      value,
      error,
      drained,
      envelope,
      actorFault,
    ) => {
      const alreadySettled = settled;
      settled = true;
      cancelTimer?.();
      const reply =
        envelope && message
          ? { value: envelope, handler: message.handler }
          : undefined;
      const isRole = "id" in target && this.roles.has(target.id);
      const answer =
        error === "Dead" && message?.unrun
          ? isRole
            ? (message.unrunRoleAnswer ?? "Dead")
            : "Dead"
          : error;
      if (
        alreadySettled ||
        complete(value, answer, undefined, reply, actorFault) === false
      ) {
        // The finishing receiver still owns a reply that its caller no
        // longer accepts. Its next turn must wait for this release.
        this.closeValueAsync(
          value ?? UNIT,
          null,
          (fault) => {
            if (drained) drained(fault);
            else if (fault && owner) this.crashActor(owner, fault);
            else if (fault) this.rootFault ??= fault;
          },
          admitted ? receiver : owner,
          admitted ? (receiver?.rcOwner ?? null) : rcOwner,
        );
      } else drained?.(null);
    };
    const target = inputs[0]!;
    // Earlier v1 packages borrow only the target. Every payload argument
    // moves, so a trailing borrow unambiguously identifies the snapshot.
    const hasSnapshot =
      operands.length > 1 &&
      operands[operands.length - 1]!.decision === "borrow";
    const payload = protocol.sealed
      ? fieldsOf(inputs[1]!)
      : inputs.slice(1, hasSnapshot ? -1 : undefined);
    const delivery =
      protocol.sealed && inputs[1]?.kind === "record"
        ? inputs[1].delivery
        : this.captureDelivery(
            sender.context,
            hasSnapshot ? inputs[inputs.length - 1] : undefined,
          );
    if (!delivery) throw new Error("sealed request lost its delivery context");
    let closed = false;
    let closeFault: Fault | null = null;
    const closeWaiters: Array<(fault: Fault | null) => void> = [];
    const closeRequest = (done: (fault: Fault | null) => void) => {
      if (closed) {
        done(closeFault);
        return;
      }
      closeWaiters.push(done);
      if (closing) return;
      closing = true;
      this.closeValueAsync(
        { kind: "record", typeId: "", fields: payload },
        null,
        (fault) => {
          closed = true;
          closeFault = fault;
          for (const waiter of closeWaiters.splice(0)) waiter(fault);
        },
        owner,
        rcOwner,
      );
    };
    const reject = (reason: string, actorFault?: Fault) => {
      if (settled || closing) return;
      closeRequest((fault) => {
        if (settled) return;
        settled = true;
        cancelTimer?.();
        complete(null, reason, fault, undefined, actorFault);
      });
    };
    const rejectSealed = (reason: RuntimeVariantRole) => {
      if (
        !shapes ||
        shapes.failure === null ||
        shapes.reason === null ||
        shapes.message === null ||
        shapes.request === null
      )
        throw new Error("rejected call lacks its checked request shapes");
      const record = (shape: number, fields: VmValue[]): VmValue => ({
        kind: "record",
        typeId: this.aggregateName(shape),
        shape,
        fields,
      });
      const requestOwner: VmValue = {
        kind: "record",
        delivery,
        typeId: "",
        fields: payload,
      };
      const request = record(shapes.request, [requestOwner]);
      const message = record(shapes.message, [
        target,
        { kind: "i64", value: BigInt(protocol.message) },
        request,
        // The opaque owner retains the context. Only native submissions
        // serialize the snapshot into the recovery record's fourth field.
        bytesValue([]),
      ]);
      finish(
        record(shapes.failure, [this.variant(shapes.reason, reason), message]),
        "Rejected",
      );
    };
    const attempt = () => {
      if (settled || closing) return;
      // A refused root call holds no request unless it chose `.Reject`.
      if (this.refusesRootCall(sender.context, target)) {
        if (this.refusalEndsMain(sender.context)) return;
        if (protocol.policy === "reject")
          rejectSealed("SendErrorLocalShutdown");
        else reject("NodeNotRunning");
        return;
      }
      if (deadline !== undefined && deadline <= this.trace.virtualTimeMs) {
        reject("TimedOut");
        return;
      }
      const receiving = this.admissionTarget(target, sender.context.actor);
      if ("refused" in receiving) {
        if (receiving.refused === "Dead") reject("Dead");
        else if (protocol.policy === "reject")
          rejectSealed("SendErrorRestarting");
        else reject("Restarting");
        return;
      }
      const actor = receiving.actor;
      const handler = actor.layout.handlers.find(
        (handler) => handler.message_id === protocol.message,
      );
      if (!handler)
        throw new Error(`actor ${actor.id} has no message ${protocol.message}`);
      selectedTarget?.(actor);
      if (settled || closing) return;
      if (this.mailboxFull(actor)) {
        if (protocol.policy === "reject") {
          rejectSealed("SendErrorFull");
        } else {
          removeWait = this.parkAdmission(actor, sender.context, attempt);
          if (!removeWait) reject("Full");
        }
        return;
      }
      let managedLease: ManagedLease | undefined;
      try {
        managedLease = this.acquireActorMessage(actor, handler, payload);
      } catch (error) {
        if (!(error instanceof HeapExceeded)) throw error;
        this.failActorBudget(actor);
        reject(
          "Trapped",
          actor.crashing ?? { kind: "trap", trap: "heap_exceeded" },
        );
        return;
      }
      admitted = true;
      for (const lease of sender.managedInputs.splice(0)) lease.release();
      receiver = actor;
      message = {
        delivery,
        managedLease,
        caller,
        handler,
        payload,
        complete: finish,
        reply: true,
        obligated: true,
        requestDeadline: deadline,
      };
      actor.mailbox.push(message);
      this.trace.snapshot("actor.ask", {
        actor_id: actor.id,
        handler: handler.name,
      });
      this.dispatchActor(actor);
    };
    const withdrawRequest = () => {
      removeWait?.();
      removeWait = undefined;
      if (!message || !receiver) return;
      const index = receiver.mailbox.indexOf(message);
      if (index < 0) return;
      receiver.mailbox.splice(index, 1);
      message.managedLease?.release();
      message.managedLease = undefined;
      admitted = false;
      this.wakeAdmission(receiver);
    };
    if (deadline !== undefined) {
      cancelTimer = this.scheduler.after(
        BigInt(
          Math.max(
            0,
            Math.round((deadline - this.trace.virtualTimeMs) * 1_000_000),
          ),
        ),
        () => {
          if (settled || closing) return;
          withdrawRequest();
          if (admitted) finish(null, "TimedOut");
          else reject("TimedOut");
        },
      );
    }
    attempt();
    return (done) => {
      const wasSettled = settled;
      settled = true;
      cancelTimer?.();
      withdrawRequest();
      if (admitted || (wasSettled && !closing)) done(null);
      else closeRequest(done);
    };
  }

  private acquireActorMessage(
    actor: ActorInstance,
    handler: ActorMessage["handler"],
    payload: VmValue[],
  ): ManagedLease | undefined {
    const params = this.functionAt(handler.callable).params.slice(1);
    if (params.length !== payload.length)
      throw new Error("typed message payload differs from its handler");
    if (
      !actor.budget &&
      !this.pipes.hasManagedReceivers &&
      params.every(
        (param) =>
          param.managed_type == null ||
          !this.managed.needsAdoption(param.managed_type),
      )
    )
      return undefined;
    const roots = this.messageRoots(actor, params, payload);
    if (actor.budget) return actor.budget.retainMany(roots);
    for (const root of roots) this.adoptManaged(root, actor);
    return undefined;
  }

  private messageRoots(
    actor: ActorInstance,
    params: readonly ValueDef[],
    payload: VmValue[],
  ): ManagedRoot[] {
    return params.flatMap((param, index) => {
      if (param.managed_type == null) {
        if (!actor.budget) return [];
        throw new Error("message parameter lacks its managed descriptor");
      }
      return [
        {
          value: payload[index]!,
          type: param.managed_type,
          slots: true,
        },
      ];
    });
  }

  private mailboxFull(actor: ActorInstance): boolean {
    const { capacity } = actor.admission;
    return capacity !== null && actor.mailbox.length >= capacity;
  }

  private parkAdmission(
    actor: ActorInstance,
    sender: FrameContext,
    retry: () => void,
  ): (() => void) | undefined {
    const { callers, capacity, waiterLimit } = actor.admission;
    if (capacity === null || callers.size >= waiterLimit) return undefined;
    callers.set(retry, sender);
    return () => callers.delete(retry);
  }

  private wakeAdmission(actor: ActorInstance): void {
    const { callers, timers } = actor.admission;
    // Consume only the credit being promoted. Other callers retain their
    // place and credit even if the actor has since lowered either bound.
    for (const [retry, sender] of callers) {
      if (this.mailboxFull(actor) && !this.refusesSender(actor, sender.actor)) {
        if (this.phase === "running") break;
        if (!this.refusesRootCall(sender, actor.handle)) continue;
      }
      callers.delete(retry);
      retry();
    }
    // Timer deliveries watch readiness without suspending a caller.
    for (const submit of timers) {
      if (this.mailboxFull(actor) && actor.alive && !actor.closing) break;
      timers.delete(submit);
      submit();
    }
  }

  private queueDisposal(actor: ActorInstance, message: ActorMessage): void {
    // A refused periodic tick has no payload. Retaining an empty disposal
    // for every tick would grow the queue throughout a long-running turn.
    if (!message.managedLease && message.payload.length === 0) return;
    if (message.managedLease) actor.disposalLeases.push(message.managedLease);
    actor.disposals.push({
      kind: "record",
      typeId: "",
      fields: message.payload,
    });
  }

  private admitActorMessage(
    actor: ActorInstance,
    message: ActorMessage,
  ):
    | "accepted"
    | "discarded"
    | "would_wait"
    | "refused"
    | "closed"
    | "trapped" {
    if (!actor.alive || actor.closing) return "closed";
    const full = this.mailboxFull(actor);
    let declared = full ? actor.layout.overflow : null;
    const acquire = () => {
      // A timer's message was charged when it was armed.
      if (message.managedLease) return true;
      try {
        message.managedLease = this.acquireActorMessage(
          actor,
          message.handler,
          message.payload,
        );
      } catch (error) {
        if (!(error instanceof HeapExceeded)) throw error;
        this.failActorBudget(actor);
        return false;
      }
      return true;
    };
    const discard = (lost: ActorMessage) => {
      this.queueDisposal(actor, lost);
      lost.timer?.discarded("mailbox");
      this.dispatchActor(actor);
    };
    const coalesce = actor.layout.coalesce;
    if (declared === "coalesce" && coalesce) {
      const key = coalesce.keys.find(
        (key) => key.message === message.handler.message_id,
      );
      const queued = key
        ? actor.mailbox.findIndex(
            (queued) =>
              !queued.obligated &&
              queued.handler.message_id === message.handler.message_id &&
              coalesceEqual(
                key.equality,
                queued.payload[key.param]!,
                message.payload[key.param]!,
              ),
          )
        : -1;
      if (queued >= 0) {
        if (!acquire()) return "trapped";
        const superseded = actor.mailbox[queued]!;
        actor.mailbox[queued] = message;
        this.host.observe.record(actor, "mailbox.coalesced_total");
        discard(superseded);
        return "accepted";
      }
      declared = coalesce.fallback;
    }
    if (declared === "drop_new") {
      this.host.observe.record(actor, "mailbox.dropped_new_total");
      discard(message);
      return "discarded";
    }
    const oldest =
      declared === "drop_old"
        ? actor.mailbox.findIndex((queued) => !queued.obligated)
        : -1;
    if (oldest >= 0) {
      if (!acquire()) return "trapped";
      const [evicted] = actor.mailbox.splice(oldest, 1);
      actor.mailbox.push(message);
      this.host.observe.record(actor, "mailbox.dropped_old_total");
      discard(evicted!);
      return "accepted";
    }
    // Only block can wait for capacity. A failed eviction leaves every
    // obligated request in place and returns the incoming request at once.
    if (full) return declared === "block" ? "would_wait" : "refused";
    if (!acquire()) return "trapped";
    actor.mailbox.push(message);
    this.trace.snapshot("actor.send", {
      actor_id: actor.id,
      handler: message.handler.name,
    });
    this.dispatchActor(actor);
    return "accepted";
  }

  private completeRoot(): void {
    this.rootComplete = true;
    this.rootReturnedAt = this.trace.virtualTimeMs;
  }

  /// The program's end arrived: a shutdown was requested or a signal came.
  /// `main` returning is not one. It does not wait for a restart (spec 5.3):
  /// a stop held behind one applies now, and a replacement still in its
  /// `init` is cancelled.
  private endArrived(): void {
    for (const owner of [...this.supervisors.values()])
      for (const child of Object.keys(owner.book).map(Number))
        this.rule(owner, child, { kind: "endArrived" });
    for (const owner of this.supervisors.values()) {
      if (owner.stopHeld) {
        owner.stopHeld = false;
        this.stopSupervisor(owner);
      } else if (owner.alive && owner.constructor?.restart) {
        owner.endCut = true;
        this.cancelConstruction(owner.constructor);
      }
    }
  }

  /// The timer owns a blocked delivery without parking a turn. Withdrawal
  /// takes constant time even when many timers await the same slot.
  private submitTimer(
    actor: ActorInstance,
    timer: DeliveryTimer,
    handler: ActorMessage["handler"],
    payload: VmValue[],
    policy: SendPolicy,
    delivery: DeliveryContext = { trace: this.nextRoot() },
    managedLease?: ManagedLease,
  ): void {
    const message: ActorMessage = {
      delivery,
      managedLease,
      timer,
      caller: { kind: "Timer" },
      handler,
      payload,
      reply: false,
      obligated: false,
      complete: (_value, _error, drained) => drained?.(null),
    };
    const submit = () => {
      // A previous callback in this wake may have stopped the actor.
      if (!actor.timers.has(timer)) return;
      timer.withdraw = undefined;
      const status = this.admitActorMessage(actor, message);
      if (status === "accepted" || status === "discarded") return;
      if (status === "would_wait" && policy === "declared") {
        actor.admission.timers.add(submit);
        timer.withdraw = () => {
          timer.withdraw = undefined;
          actor.admission.timers.delete(submit);
          this.queueDisposal(actor, message);
          this.dispatchActor(actor);
        };
        return;
      }
      if (status === "would_wait" || status === "refused") {
        const refused = status === "refused";
        this.host.observe.record(
          actor,
          refused ? "timer.refused_total" : "timer.rejected_total",
        );
        this.trace.snapshot(
          refused ? "actor.timer_refused" : "actor.timer_rejected",
          { actor_id: actor.id, handler: handler.name },
        );
      }
      this.queueDisposal(actor, message);
      timer.discarded("admission");
      this.dispatchActor(actor);
    };
    submit();
  }

  private startPeriodicTimers(actor: ActorInstance): void {
    if (this.phase !== "running" || actor.closing) return;
    for (const handler of actor.layout.handlers) {
      if (handler.every_ns == null) continue;
      const interval = BigInt(handler.every_ns);
      let next = this.host.monotonicTimeNanos() + interval;
      let disarm: (() => void) | null = null;
      let pending = false;
      const timer: DeliveryTimer = {
        periodic: true,
        started: () => {
          pending = false;
          return true;
        },
        discarded: () => {
          pending = false;
        },
        cancel: () => {
          disarm?.();
          disarm = null;
          actor.timers.delete(timer);
          timer.withdraw?.();
        },
      };
      const fire = () => {
        disarm = null;
        if (!actor.timers.has(timer)) return;
        if (!pending) {
          pending = true;
          this.submitTimer(actor, timer, handler, [], "declared");
        }
        if (!actor.timers.has(timer)) return;
        // Skip missed ticks while preserving the original phase, including
        // the fraction of a millisecond that each tick carries.
        const now = this.host.monotonicTimeNanos();
        next += interval;
        if (next <= now) next += ((now - next) / interval + 1n) * interval;
        arm();
      };
      const arm = () => {
        disarm = this.scheduler.after(
          next - this.host.monotonicTimeNanos(),
          fire,
        );
      };
      actor.timers.add(timer);
      arm();
    }
  }

  private cancelActorTimers(actor: ActorInstance): void {
    for (const timer of [...actor.timers]) timer.cancel();
  }

  private streamResult(
    result: number,
    reason: string,
    fault?: Fault,
    budget?: ManagedBudget,
  ): VmValue {
    const row = (this.pkg.managed_types ?? []).find(
      (row) => row.kind === "variant" && row.shape === result,
    );
    if (!row || row.kind !== "variant")
      throw new Error("actor stream lacks its result descriptor");
    const tag = runtimeTag(this.pkg.variants[result]!, "ResultErr");
    const type = row.cases[tag]?.[0];
    if (type == null) throw new Error("actor stream lacks its error type");
    const error = this.managed.row(type);
    if (error.kind !== "variant")
      throw new Error("actor stream error must be a variant");
    return this.completion(result, error.shape, null, reason, fault, budget);
  }

  private prepareStreamResult(
    sink: VmValue,
    actor: number,
    message: number,
  ): number {
    const handler = this.pkg.actors
      ?.find((row) => row.id === actor)
      ?.handlers.find((row) => row.message_id === message);
    if (!handler?.streams || handler.result_shape == null)
      throw new Error("actor stream lacks its result shape");
    const result = handler.result_shape;
    this.pipes.prepareStreamResult(
      sink,
      this.streamResult(result, "Dead"),
      this.streamResult(result, "TimedOut"),
      runtimeTag(this.pkg.variants[result]!, "ResultErr"),
    );
    return result;
  }

  private finishStreamResult(
    sink: VmValue,
    handler?: ActorMessage["handler"],
    fault?: Fault,
  ): void {
    let item: VmValue | undefined;
    if (handler?.streams && fault) {
      const reason =
        fault.kind === "trap" &&
        fault.trap === "actor_refused" &&
        !fault.secondary?.length
          ? "Refused"
          : fault.kind === "panic" && fault.deadline
            ? "TimedOut"
            : fault.kind === "panic" && fault.cancelled
              ? "Dead"
              : "Trapped";
      const stream = this.actorStreams.get(this.pipes.identity(sink));
      const reader = stream?.reader;
      const budget = reader && "layout" in reader ? reader.budget : undefined;
      item = this.streamResult(handler.result_shape!, reason, fault, budget);
    }
    this.pipes.finishStreamResult(sink, item);
  }

  private bindActorStream(context: FrameContext, sink: VmValue): () => void {
    this.pipes.bindStreamResult(sink);
    let unwatch = () => {};
    let active = true;
    const detach = () => {
      active = false;
      unwatch();
    };
    const closed = () => {
      if (!active || !this.pipes.peerClosed(sink)) return;
      // Bind the reader to this exact producer turn, including while it waits
      // on another operation. Later reader closes must not cancel a new turn.
      detach();
      context.pendingCancellation ??= {
        kind: "panic",
        message: "actor stream reader closed",
        cancelled: true,
      };
      context.cancel?.(context.pendingCancellation);
    };
    unwatch = this.pipes.observe(sink, closed);
    closed();
    return detach;
  }

  /// Match a native role wait. Only a held request has no target yet.
  /// Once selected, the wait and its answer belong to that incarnation.
  private stoppedTarget(
    asked: VmValue,
  ): ActorInstance | SupervisorInstance | null | "held" {
    if (asked.kind !== "actor" && asked.kind !== "supervisor")
      throw new Error("stopped requires an actor or supervisor handle");
    const role = this.roles.get(asked.id);
    let target: VmValue = asked;
    if (role) {
      const path = this.roleSlots(role);
      if (path && this.holdsRequest(path.root, path.slots)) return "held";
      const state = this.roleOwner(role)?.book[role.child];
      const current = state?.latest ?? state?.occupant;
      if (!current) return null;
      target = current;
    }
    return target.kind === "actor"
      ? this.actorFor(target)
      : this.supervisorFor(target);
  }

  /// Report how the selected incarnation ended. A missing end record
  /// reads as a clean stop.
  private stoppedEnd(
    term: Extract<TermV1, { op: "actor.call" }>,
    subject: ActorInstance | SupervisorInstance | null,
  ): VmValue {
    const result = term.result;
    // A program without `std.link_monitor` has `stopped` return unit.
    if (!result || result === "never" || result.managed_type == null)
      return UNIT;
    let end: {
      reason: "Stopped" | "Terminated" | "Crashed";
      crashKind: CrashKindRole;
    } = {
      reason: "Stopped",
      crashKind: "CrashKindFault",
    };
    if (subject && "mailbox" in subject) {
      if (subject.endOutcome) end = subject.endOutcome;
    } else if (subject?.endReason) {
      end = { reason: subject.endReason, crashKind: "CrashKindFault" };
    }
    const row = this.managed.row(result.managed_type);
    if (row.kind !== "variant") throw new Error("DownReason is not a variant");
    const payload: VmValue[] = [];
    if (end.reason === "Crashed") {
      const crashedTag = runtimeTag(
        this.pkg.variants[row.shape]!,
        "DownReasonCrashed",
      );
      const kindType = row.cases[crashedTag]?.[0];
      if (kindType == null)
        throw new Error("DownReason.Crashed lacks its CrashKind descriptor");
      const kindRow = this.managed.row(kindType);
      if (kindRow.kind !== "variant")
        throw new Error("DownReason CrashKind is not a variant");
      payload.push(this.variant(kindRow.shape, end.crashKind));
    }
    return this.variant(
      row.shape,
      end.reason === "Stopped"
        ? "DownReasonStopped"
        : end.reason === "Terminated"
          ? "DownReasonTerminated"
          : "DownReasonCrashed",
      payload,
    );
  }

  /// `stopped` on `asked`. A role waits for its most recent end that began or
  /// was requested (spec 5.10.4): while a request is held there is no end
  /// yet, so it waits on the role book. A direct handle waits for its own
  /// end. A fault in the stop hooks is not delivered here.
  private awaitStopped(
    act: Activation,
    term: Extract<TermV1, { op: "actor.call" }>,
    asked: VmValue,
  ): void {
    let target = this.stoppedTarget(asked);
    const answer = (selected: ActorInstance | SupervisorInstance | null) =>
      this.completeShim(act, term, this.stoppedEnd(term, selected));
    if (
      target !== "held" &&
      (!target || target.completed || target.leftBehind)
    ) {
      answer(target);
      return;
    }
    let unwatch = () => {};
    const wake = this.parkCall(act, term, (done) => {
      unwatch();
      done(null);
    });
    if (!act.context.parked) return;
    const attach = () => {
      const selected = target;
      if (selected === "held") return;
      const finish = () => wake(() => answer(selected));
      if (!selected || selected.completed || selected.leftBehind) {
        finish();
        return;
      }
      unwatch = this.onCallReady(selected.closed, finish);
      if ("mailbox" in selected)
        this.parkInTurn(
          act,
          "actor termination wait",
          [selected],
          [],
          act.context.cancel,
        );
    };
    if (target === "held") {
      unwatch = this.watchRoles(() => {
        target = this.stoppedTarget(asked);
        return target !== "held";
      }, attach);
    } else attach();
  }

  /// A stop or terminate through a role is addressed to the role, not to the
  /// incarnation holding it now (spec 5.10.3, rule 5): a running role ends
  /// now, a returning one holds the request for the incarnation that
  /// returns, one waiting out a restart delay settles it at once (QL2), and
  /// a gone one, or one a supervisor above overrides, takes nothing.
  private roleRequest(role: RoleSlot, cause: "stop" | "terminate"): void {
    const path = this.roleSlots(role);
    if (path)
      this.requestAlong(path.root, path.slots, { rules: cause, ends: cause });
    this.refuseStarts();
  }

  /// Hand a request to the role `slots` lead to from `owner`. One below a
  /// supervisor that is being replaced waits for the one that returns.
  private requestAlong(
    owner: SupervisorInstance,
    [child, ...below]: number[],
    request: HeldRequest,
  ): void {
    const state = child === undefined ? undefined : owner.book[child];
    // Every role under a supervisor that ends is gone.
    if (child === undefined || !state || this.isEnding(owner)) return;
    if (below.length === 0) {
      const nested = "supervisor" in state.declaration.spec.role;
      this.rule(owner, child, {
        kind: "requested",
        request,
        budget: nested || this.budgetAllows(owner, child),
      });
      return;
    }
    const next = this.nextHolder(state);
    if (next) this.requestAlong(next, below, request);
    // A role whose first supervisor has yet to be made reads `Live`.
    else if (returning(ownRuling(state)) || !state.occupant)
      if (state.ruling !== "Gone") holdRequest(state.passed, below, request);
  }

  /// Whether `owner` or a supervisor above it has begun to end.
  private isEnding(owner: SupervisorInstance): boolean {
    for (
      let current: SupervisorInstance | undefined = owner;
      current;
      current = (current.supervisor ?? current.madeFor)?.owner
    )
      if (current.ending) return true;
    return false;
  }

  /// The supervisor in the nested role `state`, or under construction for it,
  /// unless it is being replaced or ends.
  private nextHolder(state: RoleState): SupervisorInstance | null {
    if (!state.below || state.below.ending) return null;
    return state.occupant && passesDown(state) ? null : state.below;
  }

  /// A role token's place: the supervisor its path starts from, and the slots
  /// from there.
  private roleSlots(
    role: RoleSlot,
  ): { root: SupervisorInstance; slots: number[] } | null {
    const above = this.roles.get(role.ownerId);
    if (!above) {
      const root = this.supervisors.get(role.ownerId);
      return root ? { root, slots: [role.child] } : null;
    }
    const path = this.roleSlots(above);
    return path && { root: path.root, slots: [...path.slots, role.child] };
  }

  /// Whether a request for the role `slots` lead to waits for an incarnation
  /// that returns.
  private holdsRequest(
    owner: SupervisorInstance,
    [child, ...below]: number[],
  ): boolean {
    const state = child === undefined ? undefined : owner.book[child];
    if (child === undefined || !state) return false;
    if (below.length === 0) return state.held !== null;
    if (state.passed.has(below.join())) return true;
    return !!state.below && this.holdsRequest(state.below, below);
  }

  /// `owner` ends: what the roles in and below it still hold waits for its
  /// replacement. A set's member has no place there, and a role gone for good
  /// drops what waited for it.
  private passRequestsOn(owner: SupervisorInstance): void {
    const place = owner.supervisor ?? owner.madeFor;
    const above = place?.owner.book[place.child];
    for (const [slot, state] of Object.entries(owner.book)) {
      if (state.below && !state.below.completed)
        this.passRequestsOn(state.below);
      const at = Number(slot);
      const { held, passed } = state;
      state.held = null;
      if (above && above.ruling !== "Gone") {
        if (
          held &&
          state.ruling !== "Gone" &&
          !state.declaration.spec.set_limit
        )
          holdRequest(above.passed, [at], held);
        for (const [path, request] of passed)
          holdRequest(above.passed, [at, path], request);
      }
      passed.clear();
    }
  }

  /// `context` does what tells it of a shutdown request.
  private noteMainTakesPart(context: FrameContext): void {
    if (!context.actor) this.mainTakesPart = true;
  }

  /// The request refused a call of `main` that nothing told of it. End `main`
  /// there as an expired scope ends, with no report: the caller leaves its
  /// call waiting for the cancellation to withdraw.
  private refusalEndsMain(context: FrameContext): boolean {
    if (this.phase !== "requested" || this.ended || this.rootComplete)
      return false;
    if (this.runsCleanup(context)) return false;
    this.scheduler.after(0n, () => this.cancelMain());
    return true;
  }

  /// Whether `context` runs cleanup, which a cancellation passes by.
  private runsCleanup(context: FrameContext): boolean {
    for (let at: FrameContext | undefined = context; at; at = at.consumer)
      if (at.closing) return true;
    return this.pollsSuppressed(context);
  }

  private refusesRootCall(context: FrameContext, target: VmValue): boolean {
    if (context.actor || this.phase === "running") return false;
    // The end of `main` runs its cleanup, so what that starts belongs to it.
    if (
      this.phase === "requested" &&
      ((this.mainTakesPart && !this.ended) ||
        (!this.deadlineCut && this.runsCleanup(context)))
    )
      return false;
    // A call to an actor or role that has ended answers `Dead` whether or
    // not shutdown was requested, as natively.
    if (
      target.kind === "actor" &&
      (this.roles.has(target.id) || this.actors.resolve(target))
    ) {
      const admitted = this.admissionTarget(target, null);
      if ("refused" in admitted && admitted.refused === "Dead") return false;
    }
    return true;
  }

  private dispatchActor(actor: ActorInstance): void {
    if (actor.closing && actor.stream?.release) {
      actor.stream.release();
      return;
    }
    if (actor.busy || !actor.alive || actor.drainingMailbox) return;
    if (actor.disposals.length > 0) {
      actor.busy = true;
      const values = actor.disposals.splice(0);
      const leases = actor.disposalLeases.splice(0);
      this.closeValueAsync(
        { kind: "vector", elementType: "message", items: values },
        this.faultText(actor.crashing),
        (fault) => {
          leases.forEach((lease) => lease.release());
          actor.busy = false;
          if (fault) this.crashActor(actor, fault);
          else this.dispatchActor(actor);
        },
        actor,
      );
      return;
    }
    if (
      actor.terminating &&
      (actor.mailbox.length > 0 || actor.sysMailbox.length > 0)
    ) {
      actor.sysMailbox.length = 0;
      this.drainMailbox(actor, this.faultText(actor.closingFault), (fault) => {
        actor.closingFault = combineFaults(actor.closingFault, fault);
        this.dispatchActor(actor);
      });
      return;
    }
    if (actor.sysMailbox.length > 0) {
      actor.busy = true;
      this.scheduler.enqueue(actor.id, () => {
        if (!actor.alive || actor.terminating) {
          actor.busy = false;
          if (actor.closing && actor.alive) this.dispatchActor(actor);
          return;
        }
        const sys = actor.sysMailbox.shift();
        if (!sys) {
          actor.busy = false;
          if (actor.closing && actor.alive) this.dispatchActor(actor);
          return;
        }
        if (sys.kind === "exit") {
          if (actor.layout.exit == null) {
            actor.busy = false;
            this.crashActor(actor, sys.fault);
            return;
          }
          const note = this.buildCrashNotification(
            actor,
            sys.target,
            sys.crashKind,
          );
          const frame = this.activate(
            this.functionAt(actor.layout.exit),
            [actor.state, note],
            null,
            null,
            undefined,
            null,
            this.beginTurn({
              id: actor.id,
              actor,
              reply: false,
              returned: (_value, released) => {
                released();
                actor.active = null;
                actor.turn = null;
                actor.busy = false;
                this.dispatchActor(actor);
              },
              failed: (fault) => {
                actor.active = null;
                actor.turn = null;
                actor.busy = false;
                if (fault.kind === "panic" && fault.cancelled) {
                  this.dispatchActor(actor);
                } else {
                  this.crashActor(actor, fault);
                }
              },
            }),
          );
          actor.active = frame.context;
          this.runFrame(frame);
          return;
        }
        if (actor.layout.down == null) {
          actor.busy = false;
          this.dispatchActor(actor);
          return;
        }
        const note = this.buildDownNotification(
          actor,
          sys.monitorId,
          sys.target,
          sys.reason,
          sys.crashKind,
        );
        const frame = this.activate(
          this.functionAt(actor.layout.down),
          [actor.state, note],
          null,
          null,
          undefined,
          null,
          this.beginTurn({
            id: actor.id,
            actor,
            reply: false,
            returned: (_value, released) => {
              released();
              actor.active = null;
              actor.turn = null;
              actor.busy = false;
              this.dispatchActor(actor);
            },
            failed: (fault) => {
              actor.active = null;
              actor.turn = null;
              actor.busy = false;
              if (fault.kind === "panic" && fault.cancelled) {
                this.dispatchActor(actor);
              } else {
                this.crashActor(actor, fault);
              }
            },
          }),
        );
        actor.active = frame.context;
        this.runFrame(frame);
      });
      return;
    }
    if (actor.mailbox.length === 0) {
      if (actor.closing) {
        // The stop request makes the actor runnable. Its activation owns
        // admission to the stop hooks, which can themselves suspend.
        actor.busy = true;
        if (!actor.terminating && actor.layout.stop.length > 0)
          this.scheduler.enqueue(actor.id, () => this.stopActor(actor));
        else this.stopActor(actor);
      }
      return;
    }
    actor.busy = true;
    this.scheduler.enqueue(actor.id, () => {
      if (actor.terminating) {
        actor.busy = false;
        this.dispatchActor(actor);
        return;
      }
      const message = actor.mailbox[0];
      if (!message || !actor.alive) {
        actor.busy = false;
        if (actor.closing && actor.alive) this.dispatchActor(actor);
        return;
      }
      // An overdue claim can synchronously begin terminal cleanup. Keep the
      // payload in its mailbox until that claim succeeds.
      if (message.timer && !message.timer.started()) {
        actor.busy = false;
        this.dispatchActor(actor);
        return;
      }
      actor.mailbox.shift();
      message.managedLease?.release();
      message.managedLease = undefined;
      this.wakeAdmission(actor);
      if (message.timer?.periodic && !this.workRemains(true)) {
        actor.busy = false;
        this.dispatchActor(actor);
        return;
      }
      // StreamStart appends the output sink. If its reader left while
      // this message was queued, release the arguments without entering
      // the producer. Cancellation at the first yield would run user code.
      const sink = message.handler.streams ? message.payload.at(-1) : undefined;
      if (message.handler.streams && sink?.kind !== "sink")
        throw new Error("actor stream producer has no final sink");
      const expired =
        message.requestDeadline !== undefined &&
        message.requestDeadline <= this.trace.virtualTimeMs;
      if (expired || (sink && this.pipes.peerClosed(sink))) {
        this.closeValueAsync(
          { kind: "record", typeId: "", fields: message.payload },
          null,
          (fault) => {
            message.complete(null, expired ? "TimedOut" : "Dead");
            actor.busy = false;
            if (fault) this.crashActor(actor, fault);
            else this.dispatchActor(actor);
          },
          actor,
        );
        return;
      }
      this.trace.snapshot("actor.receive", {
        actor_id: actor.id,
        handler: message.handler.name,
      });
      if (sink) {
        actor.stream = this.actorStreams.get(this.pipes.identity(sink));
        this.turns.producerStarted(actor);
      }
      let unwatchStream = () => {};
      const frame = this.activate(
        this.functionAt(message.handler.callable),
        [actor.state, ...message.payload],
        null,
        null,
        undefined,
        null,
        this.beginTurn({
          id: actor.id,
          actor,
          caller: message.caller,
          incoming: message.delivery,
          activeTrace: message.delivery.trace,
          stage: message.handler.stage ?? 1,
          periodic: message.timer?.periodic === true,
          requestDeadline: message.requestDeadline,
          reply: message.reply,
          returned: (value, released) => {
            this.host.observe.completedTurn();
            unwatchStream();
            if (actor.stream) actor.stream.stage = frame.context.stage;
            actor.active = null;
            actor.turn = null;
            if (
              actor.crashing?.kind === "trap" &&
              actor.crashing.trap === "heap_exceeded"
            ) {
              const fault = actor.crashing;
              if (sink) this.finishStreamResult(sink, message.handler, fault);
              this.closeValueAsync(
                value,
                this.faultText(fault),
                (closeFault) => {
                  released();
                  this.crashActor(
                    actor,
                    combineFaults(fault, closeFault)!,
                    message.handler,
                  );
                  message.complete(
                    null,
                    "Trapped",
                    undefined,
                    undefined,
                    fault,
                  );
                },
                actor,
                actor.rcOwner,
              );
              return;
            }
            const drained = (fault: Fault | null) => {
              if (sink) this.finishStreamResult(sink);
              released();
              const stream = actor.stream;
              const resume = () => {
                if (stream) stream.release = undefined;
                actor.stream = undefined;
                actor.busy = false;
                if (fault) this.crashActor(actor, fault, message.handler);
                else this.dispatchActor(actor);
              };
              if (stream && !stream.acknowledged && !actor.closing && !fault)
                stream.release = resume;
              else resume();
            };
            this.trace.snapshot("actor.reply", {
              actor_id: actor.id,
              value: toJsonValue(value),
            });
            if (message.handler.fallible && value.kind === "enum") {
              const shape = this.pkg.variants[message.handler.result_shape!];
              if (shape?.cases[value.tag]?.name === "Err") {
                if (message.reply)
                  message.complete(
                    value.payload[0] ?? UNIT,
                    "Failed",
                    drained,
                    value,
                  );
                else {
                  // No caller receives the error: rendered, it is the actor's
                  // own fault.
                  const crash = (fault: Fault) => {
                    actor.active = null;
                    const cancelled = fault.kind === "panic" && fault.cancelled;
                    if (!cancelled) this.captureFault(frame, fault);
                    this.closeValueAsync(
                      value,
                      this.faultText(fault),
                      (closeFault) => {
                        drained(
                          cancelled
                            ? closeFault
                            : combineFaults(fault, closeFault),
                        );
                        message.complete(
                          null,
                          cancelled ? "Dead" : "Trapped",
                          undefined,
                          undefined,
                          cancelled ? undefined : fault,
                        );
                      },
                      actor,
                      actor.rcOwner,
                    );
                  };
                  const unhandled = (text: VmValue) =>
                    crash({
                      kind: "panic",
                      handlerFailed: true,
                      message: asString(text),
                    });
                  const error = value.payload[0]!;
                  const display = message.handler.failure_display;
                  if (display == null) unhandled(error);
                  else
                    actor.active = this.invokeFrame(
                      actor,
                      display,
                      [error],
                      unhandled,
                      crash,
                    );
                  return;
                }
              } else {
                message.complete(
                  value.payload[0] ?? UNIT,
                  null,
                  drained,
                  value,
                );
              }
            } else {
              message.complete(value, null, drained, value);
            }
          },
          failed: (fault) => {
            this.host.observe.completedTurn();
            unwatchStream();
            if (sink) this.finishStreamResult(sink, message.handler, fault);
            actor.stream = undefined;
            actor.active = null;
            actor.turn = null;
            actor.busy = false;
            if (
              fault.kind === "trap" &&
              fault.trap === "actor_refused" &&
              !fault.secondary?.length
            ) {
              actor.crashing = null;
              message.complete(null, "Refused");
              this.dispatchActor(actor);
            } else if (fault.kind === "panic" && fault.cancelled) {
              message.complete(null, "Dead");
              this.dispatchActor(actor);
            } else {
              this.crashActor(actor, fault, message.handler);
              message.complete(null, "Trapped", undefined, undefined, fault);
            }
          },
        }),
      );
      actor.active = frame.context;
      actor.turn = message.handler;
      if (sink) unwatchStream = this.bindActorStream(frame.context, sink);
      this.runFrame(frame);
    });
  }

  /// The lines under a failure that name the actor it ends (spec 5.8): the
  /// incarnation, the handler when a turn faulted, the supervised role from
  /// the outermost supervisor inwards, and the incarnation last seen failing
  /// in that role, which this one is recorded as replacing.
  private crashContext(
    actor: ActorInstance,
    handler?: ActorShape["handlers"][number],
  ): string {
    let text = `hew:   in actor ${actor.layout.name}#${actor.identity}`;
    if (handler) text += ` handler ${actor.layout.name}.${handler.name}`;
    text += "\n";
    if (actor.supervisor) {
      const { owner, child } = actor.supervisor;
      text += this.supervisedAs(owner, child);
      const previous = owner.crashedIncarnations.get(child);
      if (previous !== undefined && previous !== actor.identity)
        text += `hew:   restarted from actor #${previous}\n`;
      owner.crashedIncarnations.set(child, actor.identity);
    }
    return text;
  }

  /// The line that gives a role, from the outermost supervisor inwards.
  private supervisedAs(role: SupervisorInstance, child: number): string {
    let path = this.roleName(role, child);
    for (
      let owner: SupervisorInstance | undefined = role;
      owner;
      owner = this.parentOf(owner)?.owner
    )
      path = `${this.supervisorLabel(owner)}/${path}`;
    return `hew:   supervised as ${path}\n`;
  }

  /// A supervisor as reports write it: its type and its number, which it
  /// takes once its children are constructed.
  private supervisorLabel(owner: SupervisorInstance): string {
    const name = owner.layout.name ?? "supervisor";
    return owner.identity === 0n ? name : `${name}#${owner.identity}`;
  }

  /// Reports identify a member by its serial in the set and a nested
  /// supervisor by its place among the supervisor children.
  private roleName(owner: SupervisorInstance, child: number): string {
    const {
      declaration: { spec, index },
      serial,
    } = owner.book[child]!;
    return "supervisor" in spec.role
      ? `supervisor[${owner.layout.children.slice(0, index).filter((other) => "supervisor" in other.role).length}]`
      : spec.set_limit
        ? `${spec.name}[${serial}]`
        : spec.name;
  }

  private crashActor(
    actor: ActorInstance,
    fault: Fault,
    handler?: ActorShape["handlers"][number],
  ): void {
    this.reportFault(fault, this.crashContext(actor, handler));
    actor.budget?.beginTerminalCleanup();
    const debt = this.openFaultDebt(actor.supervisor, fault);
    // The role's ruling is published before the caller's `Trapped` or any
    // discarded request is answered (spec 5.10.3, rule 1).
    this.publishCrashRuling(actor, debt);
    if (actor.supervisor)
      actor.supervisor.owner.recovering.add(actor.supervisor.child);
    actor.crashing ??= fault;
    actor.alive = false;
    actor.busy = false;
    this.cancelActorTimers(actor);
    this.trace.snapshot("actor.crash", {
      actor_id: actor.id,
      message: this.faultText(fault),
    });
    const finished = (asked: CrashActionRole) => {
      // A requested end keeps its ruling: a fault that follows a request its
      // restart kind does not bring back leaves the role gone.
      const slot = this.slotOf(actor.handle);
      const action: CrashActionRole =
        slot && declinedByRequest(slot.owner.book[slot.child]!)
          ? "CrashActionGiveUp"
          : asked;
      if (actor.drainingMailbox) {
        actor.mailboxDrained.push(() => finished(asked));
        return;
      }
      this.closeValueAsync(
        actor.state,
        this.faultText(fault),
        (stateFault) => {
          actor.closingFault = combineFaults(actor.closingFault, stateFault);
          fault = combineFaults(fault, stateFault)!;
          actor.crashing = fault;
          this.reportFault(fault);
          this.drainMailbox(actor, this.faultText(fault), (payloadFault) => {
            actor.closingFault = combineFaults(
              actor.closingFault,
              payloadFault,
            );
            fault = combineFaults(fault, payloadFault)!;
            actor.crashing = fault;
            this.reportFault(fault);
            this.sweepRcOwner(actor.rcOwner, actor, (sweepFault) => {
              actor.closingFault = combineFaults(
                actor.closingFault,
                sweepFault,
              );
              actor.crashing = combineFaults(actor.crashing, sweepFault);
              this.reportFault(actor.crashing!);
              if (actor.closingFault) {
                this.reportFault(actor.closingFault);
              }
              actor.budget?.endTerminalCleanup();
              actor.completed = true;
              actor.endOutcome = {
                reason: "Crashed",
                crashKind: faultCrashKindRole(fault),
                fault,
              };
              this.propagateExitToLinks(actor);
              this.notifyMonitorsOnEnd(actor);
              this.retireActor(actor);
              const supervisor = actor.supervisor;
              if (supervisor) {
                const { owner, child } = supervisor;
                this.rule(owner, child, {
                  kind: "vacated",
                  target: actor.handle,
                });
                if (
                  action !== "CrashActionRestart" &&
                  action !== "CrashActionEscalate"
                ) {
                  // Publish the terminal ruling before waking admission
                  // waiters.
                  owner.spent.add(child);
                  owner.recovering.delete(child);
                  this.rule(owner, child, {
                    kind: "ruled",
                    outcome: "declined",
                  });
                  // A hook that answered `GiveUp` ruled the crash as the
                  // program declared; a request that declined the role
                  // leaves it unrecovered.
                  if (asked === "CrashActionGiveUp") this.recoverFault(debt);
                  else this.settleFault(debt);
                }
              }
              for (const wake of actor.closed.splice(0)) wake();
              this.wakeAdmission(actor);
              if (supervisor) {
                const { owner, child } = supervisor;
                if (action === "CrashActionRestart")
                  this.restartChild(owner, child, [debt]);
                else if (action === "CrashActionEscalate")
                  this.escalateSupervisor(owner, [debt]);
              }
            });
          });
        },
        actor,
      );
    };
    const runHook = () => {
      if (actor.layout.crash != null) {
        const type = this.functionAt(actor.layout.crash).params[1]
          ?.managed_type;
        if (type == null)
          throw new Error("crash hook lacks its crash payload descriptor");
        const info = this.crashInfo(type, fault, actor.budget);
        let cancelTimer: (() => void) | undefined;
        const complete = (action: CrashActionRole) => {
          cancelTimer?.();
          actor.terminalHook = null;
          finished(action);
        };
        const hook = this.invokeFrame(
          actor,
          actor.layout.crash,
          [actor.state, info],
          (value) => {
            const shape = this.pkg.variants[actor.layout.crash_action!];
            const action =
              value.kind === "enum" && shape
                ? CRASH_ACTION_ROLES.find(
                    (role) => runtimeTag(shape, role) === value.tag,
                  )
                : undefined;
            if (!action)
              throw new Error("crash hook returned no declared action");
            complete(action);
          },
          (hookFault) => {
            actor.closingFault = combineFaults(actor.closingFault, hookFault);
            fault = combineFaults(fault, hookFault)!;
            actor.crashing = fault;
            this.reportFault(fault);
            complete("CrashActionRestart");
          },
        );
        actor.terminalHook = this.beginTurn(hook);
        // The hook is bounded only by its child's written `stop:` clause.
        const parent = actor.supervisor;
        const stopNs = parent
          ? this.childStopBudget(parent.owner, parent.child)
          : null;
        if (stopNs === null) return;
        hook.requestDeadline = this.trace.virtualTimeMs + stopNs / 1_000_000;
        const expire = () => {
          hook.pendingCancellation ??= {
            kind: "panic",
            message: "crash hook deadline elapsed",
            deadline: true,
          };
          hook.cancel?.(hook.pendingCancellation);
        };
        if (stopNs <= 0) expire();
        else cancelTimer = this.scheduler.after(BigInt(stopNs), expire);
      } else finished("CrashActionRestart");
    };
    this.drainMailbox(actor, this.faultText(fault), (cleanupFault) => {
      actor.closingFault = combineFaults(actor.closingFault, cleanupFault);
      fault = combineFaults(fault, cleanupFault)!;
      actor.crashing = fault;
      this.reportFault(fault);
      runHook();
    });
  }

  private supervisorFor(value: VmValue): SupervisorInstance {
    if (value.kind !== "supervisor")
      throw new Error("expected a supervisor handle");
    const owner = this.supervisorInPlace(value.id);
    if (!owner) throw new Error("supervisor does not exist");
    return owner;
  }

  private declarationOrder(owner: SupervisorInstance): number[] {
    return (
      owner.layout.startup_order ?? owner.declarations.map((decl) => decl.index)
    );
  }

  /// Declare every single role before the first child starts, so a request
  /// finds the role it names. A role of a supervisor that replaces another
  /// carries on from the one it had there, and takes what waited for it.
  private declareRoles(owner: SupervisorInstance): void {
    const above = owner.madeFor?.owner.book[owner.madeFor.child];
    for (const declaration of owner.declarations) {
      if (declaration.spec.set_limit) continue;
      const state = newRoleState(declaration);
      const before = above?.below?.book[declaration.index];
      if (before) {
        state.last = before.last;
        state.latest = before.latest;
        state.below = before.below;
      }
      owner.book[declaration.index] = state;
    }
    if (!above) return;
    above.below = owner;
    for (const [path, request] of [...above.passed]) {
      const [child, ...below] = path.split(",").map(Number);
      const state = owner.book[child!];
      if (!state) continue;
      above.passed.delete(path);
      if (below.length === 0) state.held = request;
      else holdRequest(state.passed, below, request);
    }
  }

  /// Allocate members as construction advances. A large maximum, or an early
  /// failure in a large set, must not materialize every potential role.
  private *initialRoles(owner: SupervisorInstance): Generator<number> {
    for (const index of this.declarationOrder(owner)) {
      const declaration = owner.declarations[index]!;
      for (let i = 0; i < declaration.initial; ++i) {
        const child = declaration.spec.set_limit ? owner.nextRole++ : index;
        if (declaration.spec.set_limit)
          owner.book[child] = newRoleState(declaration);
        yield child;
      }
    }
  }

  private supervisorStartupOrder(owner: SupervisorInstance): number[] {
    return this.declarationOrder(owner).flatMap((index) => [
      ...owner.declarations[index]!.members,
    ]);
  }

  /// One invocation owns construction at a time. A pending start holds a
  /// reservation but has no visible role until its constructor succeeds.
  private resumeConstruction(owner: SupervisorInstance): void {
    if (owner.constructor || owner.restarting || !owner.alive) return;
    while (owner.alive && !owner.restarting) {
      const queue = this.awaitsAdoption(owner) ? [] : owner.pendingRestarts;
      // One the budget refused ends the supervisor, whatever else waits.
      const refused = queue.findIndex((each) => each.refused !== null);
      const pending = queue.splice(Math.max(refused, 0), 1)[0];
      if (pending && pending.refused !== null) {
        this.reportGiveup(owner, pending.child, pending.refused);
        this.escalateSupervisor(owner, pending.debts);
      } else if (pending)
        this.restartChild(
          owner,
          pending.child,
          pending.debts,
          false,
          true,
          pending.unstarted,
        );
      else {
        const next = owner.pendingStarts.values().next();
        if (next.done) break;
        next.value();
      }
    }
  }

  /// Whether `owner` takes in no more members: it, or a supervisor above it,
  /// ends or was asked to (spec 5.1). A stop held behind a restart counts,
  /// because that restart may wait on the start.
  private refusesStarts(owner: SupervisorInstance): boolean {
    for (
      let tree: SupervisorInstance | undefined = owner;
      tree;
      tree = tree.supervisor?.owner
    ) {
      const slot = tree.supervisor;
      const role = slot?.owner.book[slot.child];
      if (
        !tree.alive ||
        tree.ending ||
        tree.stopHeld ||
        role?.held ||
        role?.requested
      )
        return true;
    }
    return false;
  }

  /// Answer each waiting start that a stop now refuses.
  private refuseStarts(): void {
    for (const owner of [...this.supervisors.values()])
      if (owner.pendingStarts.size > 0 && this.refusesStarts(owner))
        for (const refuse of [...owner.pendingStarts]) refuse();
  }

  private startMember(
    act: Activation,
    term: Extract<TermV1, { op: "actor.call" }>,
    keys: StartKeys,
  ): void {
    const owner = this.supervisorFor({ kind: "supervisor", id: keys.owner });
    const declaration = owner.declarations[keys.declaration];
    if (!declaration?.spec.set_limit)
      throw new Error("supervised start has no set declaration");
    const refusal = (
      reason: "StartErrorStopping" | "StartErrorFull",
      returnKeys = true,
    ) => {
      let payload: VmValue = keys;
      if (reason === "StartErrorStopping") {
        const option = this.managed.row(
          this.errorPayloadType(term.error_shape!, reason),
        );
        if (option.kind !== "variant")
          throw new Error("Stopping lacks its optional key descriptor");
        payload = returnKeys
          ? this.variant(option.shape, "OptionSome", [keys])
          : this.variant(option.shape, "OptionNone");
      }
      this.completeShim(
        act,
        term,
        this.variant(term.result_shape, "ResultErr", [
          this.variant(term.error_shape, reason, [payload]),
        ]),
      );
    };
    const stopping = () => this.refusesStarts(owner);
    if (stopping()) return refusal("StartErrorStopping");
    if (
      declaration.maximum !== null &&
      memberCount(owner, declaration) + declaration.reserved >=
        declaration.maximum
    )
      return refusal("StartErrorFull");

    ++declaration.reserved;
    const replay = declaration.spec.restart !== "temporary";
    let cancel: ((fault: Fault | null) => void) | undefined;
    // The member's init runs beside the supervisor's restarts and its other
    // starts. Only publication joins the serialized section.
    let frame: FrameContext | null = null;
    let built: VmValue | null = null;
    let initDone = false;
    let publish: (() => void) | null = null;
    const finish = () => {
      --declaration.reserved;
      --owner.startsUnderway;
      if (frame) owner.memberStarts.delete(frame);
      frame = null;
      if (owner.alive) this.resumeConstruction(owner);
      else this.settleSupervisorStop(owner);
    };
    const fail = (fault: Fault) => {
      initDone = true;
      // Before the first instruction the frame has not taken its inputs.
      const retained = replay || !frame?.activeFrame;
      if (!cancel && stopping()) {
        finish();
        wake(() => refusal("StartErrorStopping", retained));
        return;
      }
      const done = (closeFault: Fault | null) => {
        finish();
        if (cancel) cancel(closeFault);
        else
          wake(() =>
            this.completeShim(
              act,
              term,
              this.variant(term.result_shape, "ResultErr", [
                this.trappedError(
                  term.error_shape!,
                  combineFaults(fault, closeFault)!,
                  act.accountActor?.budget,
                  "StartErrorFaulted",
                ),
              ]),
            ),
          );
      };
      if (retained)
        this.closeValueAsync(
          keys,
          this.faultText(fault),
          done,
          act.context.actor,
          act.rcOwner,
        );
      else done(null);
    };
    const adopt = () => {
      publish = null;
      owner.pendingStarts.delete(adopt);
      const value = built!;
      if (cancel || stopping()) {
        // The built member runs its own stop, within its declaration's
        // bound, as natively.
        this.stopUnadopted(
          value,
          declaration.stopBound ?? declaration.spec.stop_ns ?? null,
          () =>
            fail({
              kind: "panic",
              message: "supervised start cancelled",
              cancelled: true,
            }),
        );
        return;
      }
      const child = owner.nextRole++;
      const state = newRoleState(declaration);
      owner.book[child] = state;
      if (replay) {
        state.replay = keys;
        state.token = { kind: "actor", id: `${owner.id}:role:${child}` };
        this.roles.set(state.token.id, { ownerId: owner.id, child });
      }
      this.install(owner, child, value);
      this.trace.snapshot("supervisor.child", {
        supervisor_id: owner.id,
        child,
      });
      finish();
      wake(() =>
        this.completeShim(
          act,
          term,
          this.variant(term.result_shape, "ResultOk", [state.token ?? value]),
        ),
      );
    };
    const wake = this.parkCall(act, term, (done) => {
      cancel = done;
      if (publish) publish();
      else if (frame) this.cancelConstruction(frame);
    });
    ++owner.startsUnderway;
    frame = this.invokeFrame(
      null,
      keys.spawn,
      [{ kind: "supervisor", id: owner.id }, ...keys.keys],
      (value) => {
        if (value.kind !== "actor")
          throw new Error("member constructor did not return an actor");
        initDone = true;
        built = value;
        if (frame) owner.memberStarts.delete(frame);
        // A restart or another publication under way publishes first.
        if (!cancel && !stopping() && (owner.constructor || owner.restarting)) {
          publish = adopt;
          owner.pendingStarts.add(adopt);
        } else adopt();
      },
      fail,
    );
    if (!initDone) owner.memberStarts.add(frame);
  }

  /// Keep a retired role's end reachable from its handle, without retaining
  /// the role, replay keys or occupant in the live roster.
  private leaveMember(
    owner: SupervisorInstance,
    child: number,
    state: RoleState,
  ): void {
    if (
      !state.declaration.spec.set_limit ||
      state.occupant ||
      state.ruling !== "Gone" ||
      owner.recovering.has(child)
    )
      return;
    state.declaration.members.delete(child);
    owner.children.delete(child);
    owner.spent.delete(child);
    owner.crashedIncarnations.delete(child);
    owner.restartDelays.delete(child);
    if (state.token && state.last) {
      this.actors.retireRole(state.token, this.actorFor(state.last));
      this.roles.delete(state.token.id);
    }
    delete owner.book[child];
    if (state.replay) this.closeValueAsync(state.replay, null, () => {});
  }

  private startChild(
    owner: SupervisorInstance,
    child: number,
    done: () => void,
    failed: (fault: Fault) => void,
  ): void {
    const { declaration, replay } = owner.book[child]!;
    const spawn = replay?.spawn ?? declaration.spec.spawn;
    if (spawn == null) throw new Error("member has no construction recipe");
    const arity = this.functionAt(spawn).params.length;
    const config = replay?.keys ?? owner.config;
    // Packages predating sibling wiring have config-only constructors. Their
    // actual callable signature, rather than a source name, selects that ABI.
    const args =
      arity === config.length + 1
        ? [{ kind: "supervisor" as const, id: owner.id }, ...config]
        : arity === config.length
          ? config
          : null;
    if (!args)
      throw new Error(
        "supervisor constructor signature does not match its config",
      );
    owner.constructor = this.invokeFrame(
      null,
      spawn,
      args,
      (value) => {
        if (!declaration.members.has(child)) --declaration.reserved;
        const cancellation = owner.constructor?.pendingCancellation;
        owner.constructor = null;
        if (!owner.alive) {
          // The result is still owned here. Its declaration slot hands it to
          // canonical reverse-order teardown, including the configured budget;
          // it never takes calls from outside the ending tree.
          this.install(owner, child, value);
          failed(
            cancellation ?? {
              kind: "panic",
              message: "supervisor construction cancelled",
              cancelled: true,
            },
          );
          this.settleSupervisorStop(owner);
          return;
        }
        owner.recovering.delete(child);
        this.install(owner, child, value);
        this.trace.snapshot("supervisor.child", {
          supervisor_id: owner.id,
          child,
        });
        done();
      },
      (fault) => {
        (fault.primary ?? fault).constructing ??= this.supervisedAs(
          owner,
          child,
        );
        const stopped = !owner.alive;
        const initial = owner.constructor?.initialMember;
        owner.constructor = null;
        if (initial) {
          --declaration.reserved;
          this.rule(owner, child, { kind: "ruled", outcome: "declined" });
        }
        // The initial caller still needs one terminal notification if the
        // supervisor was stopped directly rather than through caller cancel.
        failed(fault);
        if (stopped) this.settleSupervisorStop(owner);
      },
    );
    if ("supervisor" in declaration.spec.role)
      owner.constructor.nestedRole = { owner, child };
    if (declaration.spec.set_limit && !declaration.members.has(child))
      owner.constructor.initialMember = owner.book[child];
  }

  /// Store a started incarnation in slot `child`. Below an ending supervisor
  /// it takes calls only from inside the outermost ending tree.
  private install(
    owner: SupervisorInstance,
    child: number,
    value: VmValue,
  ): void {
    owner.children.set(child, value);
    owner.book[child]!.declaration.members.add(child);
    if (value.kind === "actor") {
      const actor = this.actorFor(value);
      actor.supervisor = { owner, child };
      if (owner.ending) {
        let outermost = owner;
        while (outermost.supervisor?.owner.ending)
          outermost = outermost.supervisor.owner;
        actor.closedOutside = outermost;
      }
    } else if (value.kind === "supervisor")
      this.supervisorFor(value).supervisor = { owner, child };
    this.rule(owner, child, { kind: "installed", occupant: value });
    if (value.kind === "supervisor")
      this.resumeConstruction(this.supervisorFor(value));
  }

  /// The supervisor incarnation whose slot `role` names: the root it was
  /// made from, or the one last made for its parent role, whose own roles
  /// carry on from those before.
  private roleOwner(role: RoleSlot): SupervisorInstance | null {
    const parentRole = this.roles.get(role.ownerId);
    if (!parentRole) return this.supervisors.get(role.ownerId) ?? null;
    return this.roleOwner(parentRole)?.book[parentRole.child]?.below ?? null;
  }

  /// The incarnation an actor role holds, or the one that last held it.
  private roleIncarnation(role: RoleSlot): VmValue | null {
    const state = this.roleOwner(role)?.book[role.child];
    return state ? (state.occupant ?? state.last) : null;
  }

  /// The supervisor `id` names: a nested role's is the one in place, or the
  /// last one that was, at each role on the way.
  private supervisorInPlace(id: string): SupervisorInstance | null {
    const role = this.roles.get(id);
    if (!role) return this.supervisors.get(id) ?? null;
    const state = this.supervisorInPlace(role.ownerId)?.book[role.child];
    const value = state ? (state.occupant ?? state.last) : null;
    return value?.kind === "supervisor"
      ? (this.supervisors.get(value.id) ?? null)
      : null;
  }

  /// The slot that holds `value` now, if one does.
  private slotOf(
    value: VmValue,
  ): { owner: SupervisorInstance; child: number } | null {
    const parent =
      value.kind === "actor"
        ? this.actorFor(value).supervisor
        : this.supervisorFor(value).supervisor;
    return parent &&
      sameValue(parent.owner.book[parent.child]?.occupant ?? null, value)
      ? parent
      : null;
  }

  /// The effective ruling of role `child` under `owner`: its own, unless a
  /// supervisor above it is ending or a nested role on its path is being
  /// replaced or does not come back. The outermost hop wins (spec 5.10.3).
  private effectiveRuling(owner: SupervisorInstance, child: number): Ruling {
    const state = owner.book[child];
    // A waiting observer may hold the token across final member retirement.
    if (!state) return "Gone";
    const own = ownRuling(state);
    let over: Ruling | null = null;
    for (
      let current: SupervisorInstance | undefined = owner;
      current;
      current = (current.supervisor ?? current.madeFor)?.owner
    ) {
      over = current.ending ?? over;
      const parent = current.supervisor;
      if (parent) over = passesDown(parent.owner.book[parent.child]!) ?? over;
    }
    // A set's member belongs to the supervisor that started it, so it is gone
    // with that one, though another takes its place.
    if (over && state.declaration.spec.set_limit) over = "Gone";
    return over ?? own;
  }

  /// The effective ruling of the role a token names; a direct handle names
  /// no role.
  private tokenRuling(target: VmValue): Ruling | null {
    const role = "id" in target ? this.roles.get(target.id) : undefined;
    return role ? this.roleRuling(role) : null;
  }

  /// The ruling of `role` as its token reads it. The outermost empty slot on
  /// the way decides for everything below it, also once the supervisor being
  /// built there has started the role (matching native).
  private roleRuling(role: RoleSlot): Ruling | null {
    const owner = this.roleOwner(role);
    if (!owner) return null;
    let vacant: Ruling | null = null;
    for (
      let at = this.roles.get(role.ownerId);
      at;
      at = this.roles.get(at.ownerId)
    ) {
      const above = this.roleOwner(at);
      if (!above || above.book[at.child]?.occupant) continue;
      const ruling = this.effectiveRuling(above, at.child);
      vacant = ruling === "Live" ? "Restarting" : ruling;
    }
    return vacant ?? this.effectiveRuling(owner, role.child);
  }

  /// Whether `owner`'s restart budget lets role `child` return now: a
  /// backoff or a parent, also one still to adopt it, takes an exhausted
  /// budget over (matching native).
  private budgetAllows(owner: SupervisorInstance, child: number): boolean {
    const backoff = owner.book[child]!.declaration.backoff;
    if ((!!backoff && backoff.initial > 0n) || owner.supervisor) return true;
    if (this.awaitsAdoption(owner)) return true;
    // A crash of a role a group restart has taken joins it uncharged.
    if (owner.joinRestart && owner.groupRoles?.has(child)) return true;
    const affordable = (role: number) =>
      this.spentRestarts(owner, role) < owner.maxRestarts;
    if (affordable(child)) return true;
    // So does the restart of a sibling that takes it along: one that waits out
    // its delay, or one that the sibling's crash is certain of. A delay is
    // charged as it ends, so it always begins.
    return Object.entries(owner.book).some(([key, { fault, declaration }]) => {
      const role = Number(key);
      return (
        role !== child &&
        (owner.restartTimers.has(role) ||
          (fault !== null &&
            declaration.spec.restart !== "temporary" &&
            (affordable(role) || (declaration.backoff?.initial ?? 0n) > 0n))) &&
        this.restartGroup(owner, role).includes(child)
      );
    });
  }

  /// The role `owner` fills in its parent, also while the parent still builds
  /// it, or none for a top-level supervisor.
  private parentOf(owner: SupervisorInstance): ActorInstance["supervisor"] {
    if (owner.supervisor) return owner.supervisor;
    const nested = owner.spawnedBy.nestedRole;
    return nested?.made === owner &&
      nested.owner.constructor === owner.spawnedBy
      ? { owner: nested.owner, child: nested.child }
      : undefined;
  }

  /// Whether the body that made `owner` is still to return it to the parent
  /// whose nested role it fills. Until then it rules on no crash, because it
  /// would rule as a root (matching native).
  private awaitsAdoption(owner: SupervisorInstance): boolean {
    return !owner.supervisor && this.parentOf(owner) !== undefined;
  }

  /// The cause a request ends the occupant of `child` with: `stop: 0s` ends
  /// a stop at once.
  private endCause(
    owner: SupervisorInstance,
    child: number,
    cause: EndCause,
  ): EndCause {
    return cause === "stop" && this.childStopBudget(owner, child) === 0
      ? "bound"
      : cause;
  }

  /// The only writer of a role's state. Each write is followed by exactly
  /// one wake of the role observers; an occupant a request applies to begins
  /// its end before that wake.
  private rule(
    owner: SupervisorInstance,
    child: number,
    event: RoleEvent,
  ): void {
    const state = owner.book[child];
    if (!state) return;
    let end: [VmValue, EndCause] | null = null;
    let cancelRestart = false;
    const gone = state.ruling === "Gone";
    // A stop or terminate that meets a restart delay settles at once (QL2): it
    // ends no incarnation, so whether the role returns after a stop decides
    // it. One that does not is gone and its armed restart cancelled.
    const settleAtDelay = (): boolean => {
      if (requestRuling(state, "stop") === "Restarting") return false;
      state.ruling = "Gone";
      return true;
    };
    const applyHeld = () => {
      const { rules, ends } = state.held!;
      state.held = null;
      state.latest = state.occupant;
      state.requested = rules;
      state.ruling = requestRuling(state, rules);
      end = [state.occupant!, this.endCause(owner, child, ends)];
    };
    switch (event.kind) {
      case "installed":
        state.latest ??= event.occupant;
        state.occupant = event.occupant;
        state.last = event.occupant;
        state.requested = null;
        state.failedAt = null;
        state.fault = null;
        if (gone) {
          // Nothing brings a gone role back: an incarnation installed over
          // it is stopped at once.
          const cause = state.held?.ends ?? "stop";
          state.held = null;
          end = [event.occupant, this.endCause(owner, child, cause)];
        } else {
          state.ruling = "Live";
          // Every role a restart brings back counts as returning until the
          // last one is, and takes a request then.
          if (state.held && state.pending.length === 0) applyHeld();
        }
        break;
      case "endRequested":
        if (!sameValue(state.occupant, event.target)) break;
        if (!state.latest || !state.requested) state.latest = event.target;
        if (state.requested || state.fault !== null || state.ruling !== "Live")
          break;
        state.requested = event.cause;
        state.failedAt = this.host.monotonicTimeNanos();
        state.ruling = event.budget
          ? requestRuling(state, event.cause)
          : "Gone";
        break;
      case "faulted":
        if (!sameValue(state.occupant, event.target) || state.fault !== null)
          break;
        state.fault = event.debt;
        if (state.requested) break;
        state.failedAt ??= this.host.monotonicTimeNanos();
        // A requested end keeps its ruling; otherwise the role
        // returns once its fault settles, after every role its strategy
        // takes is back.
        state.latest = state.occupant;
        if (!state.pending.some((mark) => mark.debt === event.debt))
          state.pending.push({ debt: event.debt, taken: true });
        if (state.ruling === "Live")
          state.ruling = event.returns ? "Restarting" : "Gone";
        break;
      case "marked":
        if (!gone && !state.pending.some((mark) => mark.debt === event.debt))
          state.pending.push({
            debt: event.debt,
            taken: event.taken,
            delayed: event.delayed,
          });
        break;
      case "settled":
        state.pending = state.pending.filter(
          (mark) => mark.debt !== event.debt,
        );
        if (
          state.pending.length === 0 &&
          state.ruling === "Live" &&
          state.occupant &&
          !state.requested &&
          state.held
        )
          applyHeld();
        break;
      case "delayed":
        for (const mark of state.pending)
          if (mark.debt === event.debt) mark.delayed = event.delayed;
        if (
          onlyDelaysBelow(state) &&
          state.occupant &&
          !state.requested &&
          state.held
        )
          applyHeld();
        break;
      case "ruled":
        if (event.outcome === "declined") {
          if (!gone) state.ruling = "Gone";
          state.held = null;
        } else if (!gone) {
          state.ruling =
            event.outcome === "restart" ? "Restarting" : event.outcome;
          if (event.outcome !== "restart" && state.held) {
            state.held = null;
            cancelRestart = settleAtDelay();
          }
        }
        break;
      case "requested": {
        const own = ownRuling(state);
        // A nested supervisor restarting children below it is still
        // running: a terminate is never held behind that restart, and cuts
        // it (spec 5.3).
        const cuts =
          onlyDelaysBelow(state) ||
          (event.request.ends === "terminate" &&
            state.occupant?.kind === "supervisor" &&
            state.ruling === "Live" &&
            !state.pending.some((mark) => mark.taken));
        if (own === "Gone") break;
        const request = joinRequests(event.request, state.held);
        if ((own === "Live" || cuts) && state.occupant) {
          state.held = null;
          state.latest = state.occupant;
          state.requested = request.rules;
          state.failedAt = this.host.monotonicTimeNanos();
          state.ruling = event.budget
            ? requestRuling(state, request.rules)
            : "Gone";
          end = [state.occupant, this.endCause(owner, child, request.ends)];
        } else if (own === "BackoffDelay") {
          cancelRestart = settleAtDelay();
        } else {
          state.held = request;
        }
        break;
      }
      case "vacated":
        if (!sameValue(state.occupant, event.target)) break;
        state.occupant = null;
        state.stop?.();
        state.stop = null;
        state.latest = event.target;
        break;
      case "bounded":
        if (!state.stop && sameValue(state.occupant, event.target))
          state.stop = event.cancel;
        else event.cancel();
        break;
      case "endArrived":
        // A stop held behind a restart below a running nested role applies
        // now (spec 5.3).
        if (
          state.occupant?.kind === "supervisor" &&
          state.ruling === "Live" &&
          !state.requested &&
          state.held
        )
          applyHeld();
        break;
    }
    if (state.ruling === "Gone") state.passed.clear();
    if (cancelRestart) this.cancelArmedRestart(owner, child);
    if (event.kind === "ruled" || event.kind === "requested")
      this.leaveMember(owner, child, state);
    if (end) {
      const [value, cause] = end;
      this.requestEnd(value, cause);
    }
    this.notifyRoles();
  }

  /// Wake every role observer once; each reads again.
  private notifyRoles(): void {
    for (const wake of [...this.roleWaiters]) wake();
  }

  /// Watch the role books until `ready` holds, then run `done` once. The
  /// returned function withdraws the watch.
  private watchRoles(ready: () => boolean, done: () => void): () => void {
    const check = () => {
      if (!ready()) return;
      this.roleWaiters.delete(check);
      done();
    };
    this.roleWaiters.add(check);
    return () => this.roleWaiters.delete(check);
  }

  /// Cancel the restart role `child` waits for behind a delay, also one that
  /// has passed while the supervisor is busy: its crash stays unrecovered.
  /// The roles stopped with it still return.
  private cancelArmedRestart(owner: SupervisorInstance, child: number): void {
    owner.recovering.delete(child);
    owner.spent.add(child);
    const timer = owner.restartTimers.get(child);
    const queued = owner.pendingRestarts.findIndex(
      (pending) => pending.child === child && pending.fired,
    );
    const waiting =
      timer ??
      (queued < 0 ? undefined : owner.pendingRestarts.splice(queued, 1)[0]);
    if (!waiting) return;
    timer?.cancel();
    owner.restartTimers.delete(child);
    for (const debt of waiting.debts) this.settleFault(debt);
    const rest = waiting.unstarted.filter((role) => !owner.spent.has(role));
    if (rest.length > 0 && owner.alive && !this.ended)
      this.restartChild(owner, rest[0]!, [], false, true, rest);
  }

  /// A supervised fault reached its ruling: every role it marked returns to
  /// its own ruling. An unrecovered fault keeps counting toward the exit
  /// status.
  private settleFault(debt: number): void {
    // A crash under a subtree an ancestor's restart took over, which its own
    // supervisor can no longer rule on, joins the fault that restart answers
    // and settles with it, or takes its answer when that fault has already
    // been settled (matching native).
    const owed = this.faultDebts.get(debt);
    const into = owed?.chain
      .map((owner) => owner.handedTo)
      .find((handed) => handed !== undefined && handed !== debt);
    if (into !== undefined && !this.faultDebts.has(into)) {
      this.recoverFault(debt);
      return;
    }
    if (into !== undefined && !this.faultDebts.get(into)!.settled) {
      for (const [joined, target] of this.joinedFaults)
        if (target === debt) this.joinedFaults.set(joined, into);
      this.joinedFaults.set(debt, into);
      return;
    }
    // Unrecovered, as the answer it took was, when it took one.
    if (owed) owed.settled = true;
    const recovered = !owed;
    for (const [joined, target] of [...this.joinedFaults]) {
      if (target !== debt) continue;
      this.joinedFaults.delete(joined);
      if (recovered) this.recoverFault(joined);
      else this.settleFault(joined);
    }
    const marks = this.faultMarks.get(debt);
    if (!marks) return;
    this.faultMarks.delete(debt);
    for (const [owner, child] of marks)
      this.rule(owner, child, { kind: "settled", debt });
  }

  /// Tell each role that a crash marked whether its restart waits out a delay.
  private markDelayed(debts: number[], delayed: boolean): void {
    for (const debt of debts)
      for (const [owner, child] of this.faultMarks.get(debt) ?? [])
        this.rule(owner, child, { kind: "delayed", debt, delayed });
  }

  /// A supervisor recovered the fault.
  private recoverFault(debt: number): void {
    this.faultDebts.delete(debt);
    this.settleFault(debt);
  }

  /// Publish the ruling of `actor`'s crash before anything it explains is
  /// released: its own role's ruling, and a pending mark on each sibling its
  /// supervisor's strategy takes and on each nested role above it.
  private publishCrashRuling(actor: ActorInstance, debt: number): void {
    const slot = this.slotOf(actor.handle);
    if (!slot) return;
    const { owner, child } = slot;
    this.rule(owner, child, {
      kind: "faulted",
      target: actor.handle,
      debt,
      returns:
        !owner.spent.has(child) &&
        restartPolicyRestarts(
          owner.book[child]!.declaration.spec.restart,
          "Crashed",
        ) &&
        this.budgetAllows(owner, child),
    });
    this.markFault(owner, child, debt);
  }

  /// Mark each role that the fault `debt` of role `child` keeps returning
  /// until it settles: the role, the siblings its supervisor's strategy
  /// takes, and each nested role above.
  private markFault(
    owner: SupervisorInstance,
    child: number,
    debt: number,
  ): void {
    const marks: Array<[SupervisorInstance, number]> = [[owner, child]];
    for (const taken of this.restartGroup(owner, child)) {
      // A temporary sibling stops with the group and does not return.
      if (
        taken === child ||
        owner.book[taken]!.declaration.spec.restart === "temporary"
      )
        continue;
      this.rule(owner, taken, { kind: "marked", debt, taken: true });
      marks.push([owner, taken]);
    }
    for (
      let current = this.parentOf(owner);
      current;
      current = this.parentOf(current.owner)
    ) {
      this.rule(current.owner, current.child, {
        kind: "marked",
        debt,
        taken: false,
      });
      marks.push([current.owner, current.child]);
    }
    this.faultMarks.set(debt, marks);
  }

  /// Mark `owner`'s end as begun, before its stop returns or anything wakes:
  /// its tree closes to callers outside the outermost ending tree, then its
  /// nested role in its parent is ruled by the request, and its own ending
  /// ruling follows that role (spec 5.10.3, rule 2).
  private beginOwnerEnding(
    owner: SupervisorInstance,
    cause: "stop" | "terminate",
  ): void {
    if (owner.ending) return;
    let outermost = owner;
    while (outermost.supervisor?.owner.ending)
      outermost = outermost.supervisor.owner;
    this.closeToOutside(owner, outermost);
    let ruling: Ruling = "Gone";
    const slot = this.slotOf({ kind: "supervisor", id: owner.id });
    if (slot) {
      this.rule(slot.owner, slot.child, {
        kind: "endRequested",
        target: { kind: "supervisor", id: owner.id },
        cause,
        budget: true,
      });
      if (returning(ownRuling(slot.owner.book[slot.child]!)))
        ruling = "Restarting";
    }
    owner.ending = ruling;
    this.notifyRoles();
  }

  /// Close every incarnation below `owner`, depth first, to every sender
  /// outside the tree of `outermost`.
  private closeToOutside(
    owner: SupervisorInstance,
    outermost: SupervisorInstance,
  ): void {
    for (const value of owner.children.values()) {
      if (value?.kind === "actor") {
        const actor = this.actors.live.get(value.id);
        if (actor) actor.closedOutside ??= outermost;
      } else if (value?.kind === "supervisor") {
        const nested = this.supervisors.get(value.id);
        if (nested) this.closeToOutside(nested, outermost);
      }
    }
  }

  /// Whether `caller` is inside the tree of `owner`: `owner` is on its
  /// actor's supervisor chain.
  private senderInside(
    caller: ActorInstance | null,
    owner: SupervisorInstance,
  ): boolean {
    for (
      let current = caller?.supervisor?.owner;
      current;
      current = current.supervisor?.owner
    )
      if (current === owner) return true;
    return false;
  }

  /// Whether `actor` refuses a call or send from `caller`: its end has begun,
  /// or its tree is ending and `caller` is outside it.
  private refusesSender(
    actor: ActorInstance,
    caller: ActorInstance | null,
  ): boolean {
    return (
      !actor.alive ||
      actor.closing ||
      (!!actor.closedOutside && !this.senderInside(caller, actor.closedOutside))
    );
  }

  /// Resolve the receiver of a call or send to `target` from `caller`, or the
  /// error that refuses it: a role's occupant serves until its own end
  /// begins; a refusal is answered by the role's ruling (spec 5.10.3).
  private admissionTarget(
    target: VmValue,
    caller: ActorInstance | null,
  ): { actor: ActorInstance } | { refused: "Dead" | "Restarting" } {
    const role = "id" in target ? this.roles.get(target.id) : undefined;
    if (!role) {
      const actor = this.actorFor(target);
      return this.refusesSender(actor, caller)
        ? { refused: "Dead" }
        : { actor };
    }
    const owner = this.roleOwner(role);
    if (!owner) return { refused: "Dead" };
    const ruling = this.roleRuling(role);
    const occupant = owner.book[role.child]?.occupant;
    const actor = occupant?.kind === "actor" ? this.actorFor(occupant) : null;
    if (actor && !this.refusesSender(actor, caller)) return { actor };
    return {
      refused: actor
        ? returning(ruling ?? "Gone")
          ? "Restarting"
          : "Dead"
        : ruling === "Gone"
          ? "Dead"
          : "Restarting",
    };
  }

  /// Effective role answer for a message discarded unrun as `actor` ends:
  /// read synchronously when its mailbox drains, never re-derived afterwards
  /// (spec 5.10.3).
  private roleUnrunAnswer(actor: ActorInstance): "Dead" | "Restarting" {
    if (!actor.closing && !actor.crashing && actor.alive) return "Dead";
    const slot = actor.supervisor;
    if (!slot) return "Dead";
    const state = slot.owner.book[slot.child];
    if (!state || !sameValue(state.occupant, actor.handle)) return "Dead";
    return returning(this.effectiveRuling(slot.owner, slot.child))
      ? "Restarting"
      : "Dead";
  }

  private roleObservationId(roleId: string): bigint {
    let id = this.roleObservationIds.get(roleId);
    if (id === undefined) {
      id = ++this.nextRoleObservationId;
      this.roleObservationIds.set(roleId, id);
    }
    return id;
  }

  private linkedExitFault(peerFault: Fault | null): Fault {
    if (!peerFault) {
      return {
        kind: "panic",
        message: "linked actor exited",
        linkedExit: true,
      };
    }
    const origin = peerFault.primary ?? peerFault;
    if (origin.kind === "trap") {
      return {
        kind: "trap",
        trap: origin.trap,
        message: origin.message,
      };
    }
    return {
      kind: "panic",
      message: origin.message,
      handlerFailed: origin.handlerFailed,
      timerOverdue: origin.timerOverdue,
      waitCycle: origin.waitCycle,
      actorSendFailed: origin.actorSendFailed,
      linkedExit: true,
    };
  }

  private demonitorByRef(refId: bigint): void {
    const targetId = this.monitorByRef.get(refId);
    if (targetId !== undefined) {
      this.monitorByRef.delete(refId);
      const targetActor = this.actors.live.get(targetId);
      if (targetActor) {
        targetActor.monitors = targetActor.monitors.filter(
          (entry) => entry.refId !== refId,
        );
      }
    }
  }

  private deliverSystemMessage(actor: ActorInstance, msg: SystemMessage): void {
    if (actor.completed || actor.terminating || actor.releasing) return;
    actor.sysMailbox.push(msg);
    this.dispatchActor(actor);
  }

  private propagateExitToLinks(actor: ActorInstance): void {
    const linked = [...actor.links.keys()];
    actor.links.clear();
    const end = actor.endOutcome;
    for (const otherId of linked) {
      const other = this.actors.live.get(otherId);
      if (!other) continue;
      const linkedRole = other.links.get(actor.id);
      other.links.delete(actor.id);
      if (end?.reason === "Crashed") {
        this.deliverSystemMessage(other, {
          kind: "exit",
          target: { kind: "local", serial: actor.identity },
          fault: this.linkedExitFault(end.fault),
          crashKind: end.crashKind,
          linkedRole,
        });
      }
    }
  }

  private notifyMonitorsOnEnd(actor: ActorInstance): void {
    const entries = actor.monitors.splice(0);
    const end = actor.endOutcome;
    for (const { refId, watcherId } of entries) {
      this.monitorByRef.delete(refId);
      if (!end) continue;
      const watcher = this.actors.live.get(watcherId);
      if (!watcher) continue;
      this.deliverSystemMessage(watcher, {
        kind: "down",
        monitorId: refId,
        target: { kind: "local", serial: actor.identity },
        reason: end.reason,
        crashKind: end.crashKind,
      });
    }
  }

  private observeTarget(target: VmValue):
    | { kind: "actor"; actor: ActorInstance }
    | {
        kind: "vacant";
        roleId: bigint;
        end: {
          reason: "Stopped" | "Terminated" | "Crashed";
          crashKind: CrashKindRole;
          fault: Fault | null;
        };
      } {
    const role = "id" in target ? this.roles.get(target.id) : undefined;
    if (!role) return { kind: "actor", actor: this.actorFor(target) };
    const roleId = this.roleObservationId((target as { id: string }).id);
    const stopped: {
      reason: "Stopped" | "Terminated" | "Crashed";
      crashKind: CrashKindRole;
      fault: Fault | null;
    } = { reason: "Stopped", crashKind: "CrashKindFault", fault: null };
    const owner = this.roleOwner(role);
    if (!owner) return { kind: "vacant", roleId, end: stopped };
    const state = owner.book[role.child];
    if (!state) return { kind: "vacant", roleId, end: stopped };
    if (state.occupant?.kind === "actor") {
      const occ = this.actors.resolve(state.occupant);
      if (occ && !occ.completed) return { kind: "actor", actor: occ };
      return {
        kind: "vacant",
        roleId,
        end: occ?.endOutcome ?? stopped,
      };
    }
    const last = state.latest ?? state.last;
    if (last?.kind === "actor") {
      const lastActor = this.actors.resolve(last);
      if (lastActor && !lastActor.completed) {
        return { kind: "actor", actor: lastActor };
      }
      return {
        kind: "vacant",
        roleId,
        end: lastActor?.endOutcome ?? stopped,
      };
    }
    return { kind: "vacant", roleId, end: stopped };
  }

  private buildDownTarget(
    typeId: number,
    target: NotificationTargetPayload,
  ): VmValue {
    const row = this.managed.row(typeId);
    if (row.kind !== "variant")
      throw new Error("notification target is not a variant");
    return this.variant(
      row.shape,
      target.kind === "local" ? "DownTargetLocal" : "DownTargetRole",
      [
        {
          kind: "i64",
          value: target.kind === "local" ? target.serial : target.roleId,
        },
      ],
    );
  }

  private buildCrashNotification(
    actor: ActorInstance,
    target: NotificationTargetPayload,
    crashKind: CrashKindRole,
  ): VmValue {
    const type = this.functionAt(actor.layout.exit!).params[1]?.managed_type;
    if (type == null)
      throw new Error("exit hook lacks its CrashNotification descriptor");
    const row = this.managed.row(type);
    if (
      row.kind !== "aggregate" ||
      row.shape == null ||
      row.fields.length !== 2
    )
      throw new Error("CrashNotification lacks its two-field descriptor");
    const [targetType, kindType] = row.fields as [number, number];
    const kindRow = this.managed.row(kindType);
    if (kindRow.kind !== "variant")
      throw new Error("CrashNotification kind is not a variant");
    return {
      kind: "record",
      typeId: this.aggregateName(row.shape),
      shape: row.shape,
      fields: [
        this.buildDownTarget(targetType, target),
        this.variant(kindRow.shape, crashKind),
      ],
    };
  }

  private buildDownNotification(
    actor: ActorInstance,
    monitorId: bigint,
    target: NotificationTargetPayload,
    reason: "Stopped" | "Terminated" | "Crashed",
    crashKind: CrashKindRole,
  ): VmValue {
    const type = this.functionAt(actor.layout.down!).params[1]?.managed_type;
    if (type == null)
      throw new Error("down hook lacks its DownNotification descriptor");
    const row = this.managed.row(type);
    if (
      row.kind !== "aggregate" ||
      row.shape == null ||
      row.fields.length !== 3
    )
      throw new Error("DownNotification lacks its three-field descriptor");
    const [monitorType, targetType, reasonType] = row.fields as [
      number,
      number,
      number,
    ];
    const monitorRow = this.managed.row(monitorType);
    if (monitorRow.kind !== "aggregate" || monitorRow.shape == null)
      throw new Error("MonitorId lacks its aggregate descriptor");
    const monitorValue: VmValue = {
      kind: "record",
      typeId: this.aggregateName(monitorRow.shape),
      shape: monitorRow.shape,
      fields: [{ kind: "i64", value: monitorId }],
    };
    const reasonRow = this.managed.row(reasonType);
    if (reasonRow.kind !== "variant")
      throw new Error("DownReason is not a variant");
    const reasonPayload: VmValue[] = [];
    if (reason === "Crashed") {
      const crashedTag = runtimeTag(
        this.pkg.variants[reasonRow.shape]!,
        "DownReasonCrashed",
      );
      const kindType = reasonRow.cases[crashedTag]?.[0];
      if (kindType == null)
        throw new Error("DownReason.Crashed lacks its CrashKind descriptor");
      const kindRow = this.managed.row(kindType);
      if (kindRow.kind !== "variant")
        throw new Error("DownReason CrashKind is not a variant");
      reasonPayload.push(this.variant(kindRow.shape, crashKind));
    }
    const reasonRole =
      reason === "Stopped"
        ? "DownReasonStopped"
        : reason === "Terminated"
          ? "DownReasonTerminated"
          : "DownReasonCrashed";
    return {
      kind: "record",
      typeId: this.aggregateName(row.shape),
      shape: row.shape,
      fields: [
        monitorValue,
        this.buildDownTarget(targetType, target),
        this.variant(reasonRow.shape, reasonRole, reasonPayload),
      ],
    };
  }

  private buildMonitorRef(
    result: Extract<TermV1, { op: "actor.call" }>["result"],
    refId: bigint,
  ): VmValue {
    if (!result || result === "never" || result.managed_type == null)
      throw new Error("monitor lacks its MonitorRef managed descriptor");
    const resultRow = this.managed.row(result.managed_type);
    if (resultRow.kind !== "variant")
      throw new Error("monitor result is not a variant");
    const okTag = runtimeTag(this.pkg.variants[resultRow.shape]!, "ResultOk");
    const refType = resultRow.cases[okTag]?.[0];
    if (refType == null)
      throw new Error("monitor result Ok lacks its MonitorRef descriptor");
    const refRow = this.managed.row(refType);
    if (refRow.kind !== "aggregate" || refRow.shape == null)
      throw new Error("MonitorRef lacks its aggregate descriptor");
    return {
      kind: "record",
      typeId: this.aggregateName(refRow.shape),
      shape: refRow.shape,
      fields: [{ kind: "i64", value: refId }],
    };
  }

  /**
   * Remove the links `current` has to a target and the exits they have already
   * queued. A role stands for every occupant the caller linked through it.
   */
  private unlinkTarget(current: ActorInstance, target: VmValue): void {
    const observed = this.observeTarget(target);
    const role = this.observedRole(target);
    const removed = new Set<string>();
    if (observed.kind === "actor") removed.add(observed.actor.id);
    if (role !== undefined) {
      for (const [id, linkedRole] of current.links)
        if (linkedRole === role) removed.add(id);
    }
    for (const id of removed) {
      current.links.delete(id);
      this.actors.live.get(id)?.links.delete(current.id);
    }
    const serial =
      observed.kind === "actor" ? observed.actor.identity : undefined;
    current.sysMailbox = current.sysMailbox.filter(
      (msg) =>
        msg.kind !== "exit" ||
        !(
          (role !== undefined && msg.linkedRole === role) ||
          (msg.target.kind === "local" && msg.target.serial === serial)
        ),
    );
  }

  private observedRole(target: VmValue): bigint | undefined {
    return "id" in target && this.roles.has(target.id)
      ? this.roleObservationId(target.id)
      : undefined;
  }

  private handleLocalObservation(
    act: Activation,
    term: Extract<TermV1, { op: "actor.call" }>,
    kind: string,
    args: VmValue[],
  ): VmValue {
    if (kind === "demonitor") {
      const ref = args[0];
      if (ref?.kind !== "i64")
        throw new Error("demonitor requires a monitor reference id");
      this.demonitorByRef(ref.value);
      return UNIT;
    }
    const current = act.context.actor;
    if (kind === "unlink") {
      if (!current) return UNIT;
      this.unlinkTarget(current, args[0]!);
      return UNIT;
    }
    if (kind === "link") {
      if (!current) {
        return this.variant(term.result_shape, "ResultErr", [
          this.variant(term.error_shape, "LinkErrorNoContext"),
        ]);
      }
      const observed = this.observeTarget(args[0]!);
      const linkedRole = this.observedRole(args[0]!);
      if (observed.kind === "vacant") {
        if (observed.end.reason === "Crashed") {
          this.deliverSystemMessage(current, {
            kind: "exit",
            target: { kind: "role", roleId: observed.roleId },
            fault: this.linkedExitFault(observed.end.fault),
            crashKind: observed.end.crashKind,
            linkedRole,
          });
        }
      } else if (observed.actor.id !== current.id) {
        const targetActor = observed.actor;
        if (targetActor.crashing) {
          this.deliverSystemMessage(current, {
            kind: "exit",
            target: { kind: "local", serial: targetActor.identity },
            fault: this.linkedExitFault(targetActor.crashing),
            crashKind: faultCrashKindRole(targetActor.crashing),
            linkedRole,
          });
        } else if (targetActor.endOutcome) {
          if (targetActor.endOutcome.reason === "Crashed") {
            this.deliverSystemMessage(current, {
              kind: "exit",
              target: { kind: "local", serial: targetActor.identity },
              fault: this.linkedExitFault(targetActor.endOutcome.fault),
              crashKind: targetActor.endOutcome.crashKind,
              linkedRole,
            });
          }
        } else {
          const existing = current.links.get(targetActor.id);
          current.links.set(targetActor.id, existing ?? linkedRole);
          if (!targetActor.links.has(current.id))
            targetActor.links.set(current.id, undefined);
        }
      }
      return this.variant(term.result_shape, "ResultOk", [UNIT]);
    }
    if (kind === "monitor") {
      if (!current) {
        return this.variant(term.result_shape, "ResultErr", [
          this.variant(term.error_shape, "LinkErrorNoContext"),
        ]);
      }
      const refId = ++this.nextObservationId;
      const monitorRef = this.buildMonitorRef(term.result, refId);
      const observed = this.observeTarget(args[0]!);
      if (observed.kind === "vacant") {
        this.deliverSystemMessage(current, {
          kind: "down",
          monitorId: refId,
          target: { kind: "role", roleId: observed.roleId },
          reason: observed.end.reason,
          crashKind: observed.end.crashKind,
        });
      } else {
        const targetActor = observed.actor;
        if (targetActor.crashing) {
          this.deliverSystemMessage(current, {
            kind: "down",
            monitorId: refId,
            target: { kind: "local", serial: targetActor.identity },
            reason: "Crashed",
            crashKind: faultCrashKindRole(targetActor.crashing),
          });
        } else if (targetActor.endOutcome) {
          this.deliverSystemMessage(current, {
            kind: "down",
            monitorId: refId,
            target: { kind: "local", serial: targetActor.identity },
            reason: targetActor.endOutcome.reason,
            crashKind: targetActor.endOutcome.crashKind,
          });
        } else {
          targetActor.monitors.push({ refId, watcherId: current.id });
          this.monitorByRef.set(refId, targetActor.id);
        }
      }
      return this.variant(term.result_shape, "ResultOk", [monitorRef]);
    }
    throw new Error(`unknown local observation kind: ${kind}`);
  }

  /// The roles a restart of `child` takes with it under the supervisor's
  /// strategy: every unspent sibling under `one_for_all`, the later ones
  /// under `rest_for_one`, and the child itself.
  private restartGroup(owner: SupervisorInstance, child: number): number[] {
    const failed = owner.book[child]!.declaration;
    if (failed.spec.set_limit || owner.layout.strategy === "one_for_one")
      return owner.spent.has(child) ? [] : [child];
    return owner.declarations
      .filter(
        (declaration) =>
          owner.layout.strategy === "one_for_all" ||
          declaration.index >= failed.index,
      )
      .flatMap((declaration) => [...declaration.members])
      .filter((role) => !owner.spent.has(role));
  }

  /// `roles` in the order they stop: the reverse of the start order, so a
  /// child stops before the sibling it is wired to.
  private stopOrder(owner: SupervisorInstance, roles: Set<number>): number[] {
    return this.supervisorStartupOrder(owner)
      .reverse()
      .filter((index) => roles.has(index));
  }

  /// Whether a group restart stopping `actor` takes `role`, at any
  /// supervisor on the role's path.
  private waitsOnOwnStop(actor: ActorInstance, role: RoleSlot): boolean {
    const origin = actor.stopOrigin;
    if (!origin) return false;
    const groups = origin.group ? [origin.group] : [];
    for (
      let stopping: SupervisorInstance | undefined = origin.supervisor;
      stopping;
      stopping = stopping.alive ? undefined : stopping.supervisor?.owner
    )
      if (stopping.groupStop) groups.push(stopping.groupStop);
    for (
      let level: RoleSlot | undefined = role;
      level;
      level = this.roles.get(level.ownerId)
    ) {
      const owner = this.roleOwner(level);
      const child = level.child;
      if (
        groups.some((group) => group.owner === owner && group.roles.has(child))
      )
        return true;
    }
    return false;
  }

  /// Let each parked `restarted` wait read why its actor stops.
  private checkRestartWaits(): void {
    for (const check of [...this.restartWaits]) check();
  }

  private restartChild(
    owner: SupervisorInstance,
    child: number,
    debts: number[],
    delays = debts.length > 0,
    charged = false,
    unstarted: number[] = [],
  ): void {
    const state = owner.book[child];
    const declared = state?.declaration.spec.restart === "temporary";
    // Once the program's work has ended, a child that ends stays down.
    if (
      !state ||
      !owner.alive ||
      this.ended ||
      declared ||
      owner.spent.has(child)
    ) {
      owner.spent.add(child);
      owner.recovering.delete(child);
      this.rule(owner, child, { kind: "ruled", outcome: "declined" });
      // A `temporary` child's crash is ruled as the program declared, even
      // once its owner has stopped; any other crash here stays unrecovered.
      for (const debt of debts)
        if (declared) this.recoverFault(debt);
        else this.settleFault(debt);
      return;
    }
    const backoff = owner.book[child]!.declaration.backoff;
    const delayed = delays && !!backoff && backoff.initial > 0n;
    if (owner.joinRestart && owner.groupRoles?.has(child)) {
      // A role the group has taken, still stopping its roles, comes back
      // with the group: its crash joins the group, so no delay restarts it
      // and the budget is not charged again (spec 5.3, 5.4).
      owner.joinRestart(child, debts);
      return;
    }
    if ((owner.restarting || this.awaitsAdoption(owner)) && !delayed) {
      // A crash while a group restart still stops its siblings joins it; a
      // later one waits for it. A crash under a restart delay waits out its
      // delay first and is ruled on when it fires (matching native).
      if (owner.joinRestart) {
        // A crash the group's budget cannot take gives up: the supervisor's
        // stop takes over the sibling stop under way.
        if (charged || this.chargeRestart(owner, child))
          owner.joinRestart(child, debts);
        else {
          this.reportGiveup(owner, child);
          this.escalateSupervisor(owner, debts);
        }
        return;
      }
      // A restart already granted that takes the role answers for it too.
      const taker = owner.pendingRestarts.find(
        (pending) =>
          pending.refused === null &&
          this.restartGroup(owner, pending.child).includes(child),
      );
      if (taker) {
        taker.debts.push(...debts);
        return;
      }
      // The failure counts from now, not from when the construction ends.
      const restarts = this.spentRestarts(owner, child);
      const granted = charged || this.chargeRestart(owner, child);
      owner.pendingRestarts.push({
        child,
        debts: [...debts],
        incarnation: owner.children.get(child) ?? null,
        unstarted,
        fired: granted && state.ruling === "BackoffDelay",
        refused: granted ? null : restarts,
      });
      if (!granted && state.ruling === "BackoffDelay")
        this.rule(owner, child, {
          kind: "ruled",
          outcome: this.parentOf(owner) ? "restart" : "declined",
        });
      return;
    }
    const now = this.host.monotonicTimeNanos();
    if (delayed) {
      const previous = owner.restartDelays.get(child);
      const healthy =
        previous?.publishedAt != null &&
        now - previous.publishedAt >= owner.windowNs;
      const doubled = previous ? previous.delay * 2n : backoff.initial;
      const delay =
        !previous || healthy
          ? backoff.initial
          : doubled < backoff.maximum
            ? doubled
            : backoff.maximum;
      owner.restartDelays.set(child, { delay, publishedAt: null });
      owner.recovering.add(child);
      const cancel = this.scheduler.after(delay, () => {
        owner.restartTimers.delete(child);
        state.failedAt = null;
        this.markDelayed(debts, false);
        const rest = unstarted.filter((role) => !owner.spent.has(role));
        this.restartChild(owner, child, debts, false, false, rest);
      });
      owner.restartTimers.set(child, { cancel, debts, unstarted });
      for (const role of [child, ...unstarted])
        this.rule(owner, role, { kind: "ruled", outcome: "BackoffDelay" });
      this.markDelayed(debts, true);
      return;
    }
    if (!charged && !this.chargeRestart(owner, child)) {
      this.reportGiveup(owner, child);
      this.escalateSupervisor(owner, debts);
      return;
    }
    owner.restarting = [...debts];
    const failures = [{ child, debts }];
    const affected = new Set<number>();
    const group: GroupStop = { owner, roles: affected };
    // The group's own mark keeps the roles it takes returning until the last
    // is back, also without a crash to answer. It holds no stop above.
    const mark = ++this.nextFaultDebt;
    const marks: Array<[SupervisorInstance, number]> = [];
    this.faultMarks.set(mark, marks);
    owner.returning.clear();
    const takes = (index: number) => {
      affected.add(index);
      owner.returning.add(index);
      marks.push([owner, index]);
      this.rule(owner, index, {
        kind: "marked",
        debt: mark,
        taken: true,
        delayed: true,
      });
    };
    const include = (failed: number) => {
      for (const index of this.restartGroup(owner, failed)) {
        if (affected.has(index)) continue;
        affected.add(index);
        // The group answers the crash of every role it takes whose restart
        // waits out a delay: that timer neither restarts the role nor
        // charges the budget, even while the group still stops the siblings
        // before it (spec 5.4).
        const armed = owner.restartTimers.get(index);
        if (armed) {
          armed.cancel();
          owner.restartTimers.delete(index);
          this.markDelayed(armed.debts, false);
          failures.push({ child: index, debts: armed.debts });
          owner.restarting?.push(...armed.debts);
        }
        // A temporary role, or one whose requested stop keeps it down, stops
        // with the group and does not start again (spec 5.2).
        if (
          index !== failed &&
          (owner.book[index]!.declaration.spec.restart === "temporary" ||
            declinedByRequest(owner.book[index]!))
        ) {
          owner.spent.add(index);
          this.rule(owner, index, { kind: "ruled", outcome: "declined" });
          continue;
        }
        owner.recovering.add(index);
        this.rule(owner, index, { kind: "ruled", outcome: "restart" });
        takes(index);
      }
    };
    include(child);
    // The roles an interrupted group stopped and had not started again.
    for (const index of unstarted)
      if (!owner.spent.has(index) && !affected.has(index)) takes(index);
    owner.groupRoles = affected;
    owner.joinRestart = (joined, joinedDebts) => {
      include(joined);
      failures.push({ child: joined, debts: joinedDebts });
      if (owner.restarting)
        for (const debt of joinedDebts) owner.restarting.push(debt);
      // A wait parked before this end added its role re-checks it.
      this.checkRestartWaits();
    };
    this.trace.snapshot("supervisor.restart", {
      supervisor_id: owner.id,
      child,
    });
    // Each sibling stops as the supervisor's own stop takes it: gracefully,
    // within its `stop:` bound, and at once under `stop: 0s`, in reverse
    // start order, including a role a joined crash added.
    const stopped = new Set<number>();
    const stop = serialStops(() => {
      // A stop of the supervisor takes over the group's stops from here.
      const index = owner.alive
        ? this.stopOrder(owner, affected).find(
            (candidate) => !stopped.has(candidate),
          )
        : undefined;
      if (index === undefined) {
        owner.joinRestart = null;
        owner.groupRoles = null;
        starting = this.supervisorStartupOrder(owner).filter(
          (candidate) => affected.has(candidate) && !owner.spent.has(candidate),
        );
        start();
        return;
      }
      stopped.add(index);
      const child = owner.children.get(index) ?? null;
      if (child?.kind === "actor")
        this.actorFor(child).stopOrigin ??= { group, supervisor: owner };
      else if (child?.kind === "supervisor") {
        const nested = this.supervisorFor(child);
        nested.groupStop ??= group;
        // A subtree the group stops is the group's to answer, whether it
        // brings the subtree back or leaves it down (matching native).
        const first = failures[0]?.debts[0];
        if (first !== undefined) nested.handedTo ??= first;
      }
      this.stopChild(child, () => {
        if (child) this.rule(owner, index, { kind: "vacated", target: child });
        owner.children.delete(index);
        const state = owner.book[index];
        if (state) this.leaveMember(owner, index, state);
        stop();
      });
      this.checkRestartWaits();
    });
    let starting: number[] = [];
    const start = () => {
      if (!owner.alive) {
        // The supervisor's stop interrupted the restart: its faults stay
        // unrecovered.
        owner.restarting = null;
        for (const failure of failures)
          for (const debt of failure.debts) this.settleFault(debt);
        this.settleFault(mark);
        return;
      }
      if (this.ended) {
        // The program's work ended under this restart: what it has not
        // started stays down, as do the crashes queued behind it.
        const pending = owner.pendingRestarts.splice(0);
        for (const down of [
          ...starting,
          ...pending.map((each) => each.child),
        ]) {
          owner.spent.add(down);
          owner.recovering.delete(down);
          this.rule(owner, down, { kind: "ruled", outcome: "declined" });
        }
        owner.restarting = null;
        for (const debt of [
          ...failures.flatMap((failure) => failure.debts),
          ...pending.flatMap((each) => each.debts),
          mark,
        ])
          this.settleFault(debt);
        return;
      }
      const index = starting.shift();
      if (index === undefined) {
        // A supervisor about to give up hands on what its roles hold.
        if (owner.pendingRestarts.some((pending) => pending.refused !== null))
          this.passRequestsOn(owner);
        for (const failure of failures)
          for (const debt of failure.debts) this.recoverFault(debt);
        this.settleFault(mark);
        // This group replaced a queued crash's incarnation, which recovers it.
        // A replacement that crashed after its own publication still needs
        // its restart.
        const replaced = (pending: (typeof owner.pendingRestarts)[number]) =>
          affected.has(pending.child) &&
          (owner.children.get(pending.child) ?? null) !== pending.incarnation;
        for (const pending of owner.pendingRestarts.filter(replaced)) {
          for (const debt of pending.debts) this.recoverFault(debt);
        }
        owner.pendingRestarts = owner.pendingRestarts.filter(
          (pending) => !replaced(pending),
        );
        owner.restarting = null;
        this.resumeConstruction(owner);
        return;
      }
      this.startChild(
        owner,
        index,
        () => {
          owner.endCut = false;
          owner.returning.delete(index);
          const delay = owner.restartDelays.get(index);
          if (delay) delay.publishedAt = this.host.monotonicTimeNanos();
          start();
        },
        (fault) => {
          // It is no actor yet, so its report names the role alone (spec 5.8).
          if (fault.kind !== "panic" || !fault.cancelled)
            this.reportFault(fault, (fault.primary ?? fault).constructing);
          if (this.ended) {
            starting.unshift(index);
            start();
            return;
          }
          if (owner.endCut) {
            // The program's end cancelled the replacement in its `init`: the
            // restart does not run, so the roles it had not brought back stay
            // down, and nothing failed, so the supervisor does not give up
            // (spec 5.3).
            owner.endCut = false;
            owner.restarting = null;
            for (const down of [index, ...starting]) {
              owner.spent.add(down);
              owner.recovering.delete(down);
              this.rule(owner, down, { kind: "ruled", outcome: "declined" });
            }
            for (const failure of failures)
              for (const debt of failure.debts) this.settleFault(debt);
            this.settleFault(mark);
            // A crash that waited for this restart gets its own.
            this.resumeConstruction(owner);
            return;
          }
          owner.restarting = null;
          const debts = failures.flatMap((failure) => failure.debts);
          // An `init` that faults is a crash of its role (spec 5.5).
          if (owner.alive && !(fault.kind === "panic" && fault.cancelled)) {
            const debt = this.openFaultDebt({ owner, child: index }, fault);
            this.rule(owner, index, { kind: "marked", debt, taken: true });
            this.markFault(owner, index, debt);
            debts.push(debt);
          }
          owner.book[index]!.failedAt = null;
          const alone = this.restartGroup(owner, index).length === 1;
          const backoff = owner.book[index]!.declaration.backoff;
          if (!alone || !backoff || backoff.initial === 0n) {
            this.restartChild(owner, index, debts, true, false, starting);
            this.settleFault(mark);
            return;
          }
          // It waits out its own delay, and the roles that do not depend on
          // it start without it.
          this.restartChild(owner, index, debts);
          if (!owner.alive || starting.length === 0) {
            this.settleFault(mark);
            return;
          }
          this.rule(owner, index, { kind: "settled", debt: mark });
          failures.length = 0;
          owner.restarting = [];
          start();
        },
      );
      if (owner.constructor) owner.constructor.restart = true;
    };
    stop();
  }

  /// Charge one restart to the supervisor's budget, unless it is spent.
  private chargeRestart(owner: SupervisorInstance, child: number): boolean {
    const room = this.spentRestarts(owner, child) < owner.maxRestarts;
    // A failure not yet charged still counts from when it happened.
    const now = this.host.monotonicTimeNanos();
    const oldest = Object.values(owner.book).reduce(
      (at, { failedAt }) =>
        failedAt !== null && failedAt < at ? failedAt : at,
      now,
    );
    owner.restartTimes = owner.restartTimes.filter(
      (at) => oldest - at <= owner.windowNs,
    );
    if (room) owner.restartTimes.push(owner.book[child]!.failedAt ?? now);
    return room;
  }

  /// The most restarts that one window with the failure of `child` in it
  /// already holds. A crash hook can answer after a later crash was restarted,
  /// so the window can reach past the failure (matching native).
  private spentRestarts(owner: SupervisorInstance, child: number): number {
    const at = owner.book[child]!.failedAt ?? this.host.monotonicTimeNanos();
    let most = 0;
    for (const from of [...owner.restartTimes, at]) {
      const until = from + owner.windowNs;
      if (from > at || at > until) continue;
      const held = owner.restartTimes.filter(
        (then) => from <= then && then <= until,
      ).length;
      most = Math.max(most, held);
    }
    return most;
  }

  /// Report that `owner` exhausted its restart intensity on `child`, in the
  /// line native writes.
  private reportGiveup(
    owner: SupervisorInstance,
    child: number,
    restarts = this.spentRestarts(owner, child),
  ): void {
    const outcome = owner.supervisor ? "escalating" : "stopping";
    const window =
      owner.windowNs % 1_000_000_000n === 0n
        ? `${owner.windowNs / 1_000_000_000n}s`
        : `${owner.windowNs}ns`;
    this.trace.writeStderr(
      `hew: supervisor ${this.supervisorLabel(owner)} [${owner.layout.strategy}] giving up on child ${this.roleName(owner, child)}: restart intensity ${restarts} in ${window} exceeded; ${outcome}\n`,
      null,
    );
  }

  private escalateSupervisor(owner: SupervisorInstance, debts: number[]): void {
    // A supervisor already stopping escalates nothing more: its own stop, or
    // the escalation it made, answers what fails below it. A `temporary`
    // role was declared to stay down, so its give-up is ruled as the program
    // declared (matching native).
    if (!owner.alive) {
      const role = owner.supervisor;
      const declared =
        !!role &&
        role.owner.book[role.child]!.declaration.spec.restart === "temporary";
      for (const debt of debts)
        if (declared) this.recoverFault(debt);
        else this.settleFault(debt);
      return;
    }
    const parent = owner.supervisor;
    let charged = false;
    let gaveUp = false;
    // From here the subtree is the parent's to rule on.
    if (parent && debts.length > 0) {
      owner.handedTo ??= debts[0];
      const state = parent.owner.book[parent.child]!;
      const restarts =
        !parent.owner.spent.has(parent.child) &&
        restartPolicyRestarts(state.declaration.spec.restart, "Crashed");
      const backoff = state.declaration.backoff;
      // The parent charges its budget as it rules on the escalation, and
      // gives up there when the budget is spent (matching native). A restart
      // behind a delay, or one joining a group under way, charges later.
      if (
        restarts &&
        !(backoff && backoff.initial > 0n) &&
        parent.owner.alive &&
        !parent.owner.restarting &&
        !this.ended &&
        !declinedByRequest(state)
      ) {
        charged = this.chargeRestart(parent.owner, parent.child);
        gaveUp = !charged;
      }
      const returns =
        restarts &&
        (charged || (!gaveUp && this.budgetAllows(parent.owner, parent.child)));
      // Giving up is the nested role's own fault, not a requested stop: its
      // restart kind rules it as a crash (matching native).
      this.rule(parent.owner, parent.child, {
        kind: "faulted",
        target: { kind: "supervisor", id: owner.id },
        debt: debts[0]!,
        returns,
      });
    }
    if (parent) parent.owner.recovering.add(parent.child);
    owner.closed.push(() => {
      if (!parent) for (const debt of debts) this.settleFault(debt);
      else if (!gaveUp)
        this.restartChild(parent.owner, parent.child, debts, !charged, charged);
    });
    // A tree whose owner already asked it to stop failed its recovery because
    // of that stop, so it does not fail the program.
    const stopRequested = !owner.alive;
    if (!owner.completed) owner.endReason = "Crashed";
    this.stopSupervisor(owner);
    if (parent && gaveUp) {
      this.reportGiveup(parent.owner, parent.child);
      this.escalateSupervisor(parent.owner, debts);
    }
    // A failed top-level tree requests the program's shutdown (§5.9.2).
    if (!parent && !stopRequested) this.requestShutdown(null, 0n);
  }

  /// Stop `value` as its supervisor's teardown or group restart takes it, and
  /// run `done` once it has ended. A stop already under way is taken over,
  /// within its bound; `force` cuts it.
  private stopChild(
    value: VmValue | null,
    done: () => void,
    force = false,
  ): void {
    if (!value) {
      done();
      return;
    }
    if (value.kind === "actor") {
      const actor = this.actorFor(value);
      if (actor.completed) {
        done();
        return;
      }
      actor.closed.push(done);
    } else if (value.kind === "supervisor") {
      const nested = this.supervisorFor(value);
      if (nested.completed) {
        done();
        return;
      }
      nested.closed.push(done);
    } else throw new Error("supervisor child is neither actor nor supervisor");
    this.requestEnd(value, force ? "terminate" : "stop");
  }

  /// Stop an actor built for a set that never joined it: its stop hooks
  /// run, and a positive `stopNs` cuts them when it passes; zero ends it at
  /// once.
  private stopUnadopted(
    value: VmValue,
    stopNs: number | null,
    done: () => void,
  ): void {
    const end = (cause: EndCause) => {
      if (value.kind === "actor") this.beginEnd(this.actorFor(value), cause);
      else this.stopSupervisor(this.supervisorFor(value), cause !== "stop");
    };
    const subject =
      value.kind === "actor" ? this.actorFor(value) : this.supervisorFor(value);
    if (subject.completed) {
      done();
      return;
    }
    subject.closed.push(done);
    end(stopNs === 0 ? "bound" : "stop");
    if (stopNs === null || stopNs <= 0 || subject.completed) return;
    subject.closed.push(
      this.scheduler.after(BigInt(stopNs), () => end("bound")),
    );
  }

  private childStopBudget(
    owner: SupervisorInstance,
    child: number,
  ): number | null {
    const evaluated = owner.book[child]!.declaration.stopBound;
    if (evaluated != null) return evaluated;
    // A child without a `stop:` clause has no limit on its stop hooks.
    return owner.book[child]!.declaration.spec.stop_ns ?? null;
  }

  /// Request the end of `value` for `cause` (spec 5.10.2): the funnel every
  /// stop request passes through. The graceful stop of a supervised child is
  /// bounded by its `stop:` clause whichever verb asked for it: `stop: 0s`
  /// ends it at once, and a longer bound, held by its role, cuts it when it
  /// passes.
  private requestEnd(value: VmValue, cause: EndCause): void {
    const slot = this.slotOf(value);
    const stopNs = slot ? this.childStopBudget(slot.owner, slot.child) : null;
    const end = (begun: EndCause) => {
      if (value.kind === "actor") this.beginEnd(this.actorFor(value), begun);
      else this.stopSupervisor(this.supervisorFor(value), begun !== "stop");
    };
    end(cause === "stop" && stopNs === 0 ? "bound" : cause);
    if (!slot || cause !== "stop" || stopNs === null || stopNs <= 0) return;
    const subject =
      value.kind === "actor" ? this.actorFor(value) : this.supervisorFor(value);
    if (subject.completed) return;
    const cancel = this.scheduler.after(BigInt(stopNs), () => end("bound"));
    subject.closed.push(cancel);
    this.rule(slot.owner, slot.child, {
      kind: "bounded",
      target: value,
      cancel,
    });
  }

  /// Whether a crash's restart is still settling for one of `owner`'s
  /// roles: a role holds a mark and returns now. One gone, or waiting out a
  /// backoff delay, does not.
  private restartingRoles(owner: SupervisorInstance): boolean {
    return Object.values(owner.book).some(
      (state) =>
        state.pending.some((mark) => !mark.delayed) &&
        (state.ruling === "Live" || state.ruling === "Restarting"),
    );
  }

  /// `stop(sup)` or `terminate(sup)` of a top-level supervisor. A stop that
  /// meets a restart answering a crash is held until that restart settles,
  /// so the crash counts as recovered (spec 5.3); a terminate is never held
  /// and cuts the restart, and the program's end does not wait.
  private stopTopLevel(owner: SupervisorInstance, force: boolean): void {
    if (force) owner.stopHeld = false;
    if (owner.stopHeld) return;
    if (force || !owner.alive || !this.restartingRoles(owner)) {
      this.stopSupervisor(owner, force);
      return;
    }
    owner.stopHeld = true;
    this.refuseStarts();
    this.watchRoles(
      () => !owner.stopHeld || !owner.alive || !this.restartingRoles(owner),
      () => {
        if (!owner.stopHeld) return;
        owner.stopHeld = false;
        this.stopSupervisor(owner);
      },
    );
  }

  private stopSupervisor(owner: SupervisorInstance, force = false): void {
    if (!owner.completed && owner.endReason !== "Crashed")
      owner.endReason =
        force || owner.endReason === "Terminated" ? "Terminated" : "Stopped";
    if (force) {
      owner.terminating = true;
      if (owner.teardownChild)
        this.requestEnd(owner.teardownChild, "terminate");
    }
    if (!owner.alive) return;
    this.beginOwnerEnding(owner, force ? "terminate" : "stop");
    this.passRequestsOn(owner);
    owner.alive = false;
    const constructing = owner.constructor !== null;
    // A terminate cuts the construction first, as natively: an init waiting
    // on a start of this supervisor ends cancelled, not answered `Stopping`.
    if (force) this.cancelConstructions(owner);
    for (const refuse of owner.pendingStarts) refuse();
    for (const child of [...owner.restartTimers.keys()])
      this.cancelArmedRestart(owner, child);
    for (const { debts } of owner.pendingRestarts.splice(0))
      for (const debt of debts) this.settleFault(debt);
    if (!force) this.cancelConstructions(owner);
    if (!constructing) this.settleSupervisorStop(owner);
  }

  private cancelConstructions(owner: SupervisorInstance): void {
    for (const start of owner.memberStarts) this.cancelConstruction(start);
    if (owner.constructor) this.cancelConstruction(owner.constructor);
  }

  /// Every construction under way finishes before the children stop: the
  /// last one to end begins the stop.
  private settleSupervisorStop(owner: SupervisorInstance): void {
    if (owner.stopSettled || owner.constructor || owner.startsUnderway > 0)
      return;
    owner.stopSettled = true;
    this.finishSupervisorStop(owner);
  }

  private finishSupervisorStop(owner: SupervisorInstance): void {
    // The children stop one at a time in reverse start order, so a child
    // wired to a sibling stops before that sibling.
    const order = this.supervisorStartupOrder(owner);
    const next = serialStops(() => {
      owner.teardownChild = null;
      owner.teardownLeave = undefined;
      const index = order.pop();
      if (index !== undefined) {
        const child = owner.children.get(index) ?? null;
        // The child's end, or the stall that leaves it behind, moves on once.
        let moved = false;
        const done = () => {
          if (moved) return;
          moved = true;
          if (owner.book[index]?.declaration.spec.set_limit) {
            owner.recovering.delete(index);
            this.rule(owner, index, { kind: "ruled", outcome: "declined" });
          }
          next();
        };
        owner.teardownChild = child;
        owner.teardownLeave = () => {
          owner.leftChild = true;
          done();
        };
        if (child?.kind === "actor")
          this.actorFor(child).stopOrigin ??= {
            group: null,
            supervisor: owner,
          };
        this.stopChild(child, done, owner.terminating);
        this.checkRestartWaits();
        return;
      }
      if (owner.leftChild) {
        // The tree never finishes its stop; what waits on it goes on.
        owner.leftBehind = true;
        for (const wake of owner.closed.splice(0)) wake();
        return;
      }
      this.closeValueAsync(
        { kind: "record", typeId: "", fields: owner.config },
        null,
        (fault) => {
          const debt = fault
            ? this.openFaultDebt(owner.supervisor, fault)
            : undefined;
          owner.completed = true;
          this.settleSupervisedEnd(
            owner,
            fault ? "Crashed" : owner.terminating ? "Terminated" : "Stopped",
            debt === undefined ? [] : [debt],
          );
          for (const wake of owner.closed.splice(0)) wake();
          this.notifyRoles();
        },
      );
    });
    next();
  }

  private drainMailbox(
    actor: ActorInstance,
    fault: string | null,
    done: (fault: Fault | null) => void,
  ): void {
    const roleAnswer = this.roleUnrunAnswer(actor);
    // Native terminal detachment prepends each dequeued message. A
    // pending timer releases first, then the last queued payload, with
    // each discarded call answered after its payload has drained.
    const messages = actor.mailbox.splice(0).reverse();
    this.host.observe.record(
      actor,
      "mailbox.dropped_on_stop_total",
      messages.length,
    );
    const leases = [
      ...actor.disposalLeases.splice(0),
      ...messages.flatMap((message) =>
        message.managedLease ? [message.managedLease] : [],
      ),
    ];
    actor.drainingMailbox = true;
    this.closeValueAsync(
      {
        kind: "vector",
        elementType: "message",
        items: [
          ...actor.disposals.splice(0),
          ...messages.map<VmValue>((message) => ({
            kind: "record",
            typeId: "",
            fields: message.payload,
          })),
        ],
      },
      fault,
      (closeFault) => {
        leases.forEach((lease) => lease.release());
        actor.drainingMailbox = false;
        for (const message of messages) {
          message.unrun = true;
          message.unrunRoleAnswer = roleAnswer;
          message.complete(null, "Dead");
        }
        done(closeFault);
        for (const wake of actor.mailboxDrained.splice(0)) wake();
      },
      actor,
    );
  }

  /// Begin `actor`'s end for `cause`, the only way an end begins. A
  /// supervised incarnation's role is ruled by the request before admission
  /// closes. A stop closes admission and lets the running turn and the turns
  /// queued behind it finish before the stop hooks; every other cause cuts:
  /// the turn or hook is cancelled at its next suspension and the queue is
  /// discarded.
  private beginEnd(actor: ActorInstance, cause: EndCause): void {
    if (
      actor.completed ||
      (cause === "stop" ? actor.closing : actor.terminating)
    )
      return;
    const slot = actor.crashing ? null : this.slotOf(actor.handle);
    if (slot)
      this.rule(slot.owner, slot.child, {
        kind: "endRequested",
        target: actor.handle,
        cause,
        budget: this.budgetAllows(slot.owner, slot.child),
      });
    actor.closing = true;
    this.cancelActorTimers(actor);
    if (cause === "stop") {
      if (actor.constructing && actor.active) {
        actor.active.pendingCancellation ??= {
          kind: "panic",
          message: "actor construction stopped",
          cancelled: true,
        };
        actor.active.cancel?.(actor.active.pendingCancellation);
      }
    } else {
      actor.terminating = true;
      for (const context of [actor.active, actor.terminalHook]) {
        if (!context) continue;
        context.pendingCancellation ??= {
          kind: "panic",
          message: "actor terminated",
          cancelled: true,
        };
        context.cancel?.(context.pendingCancellation);
      }
    }
    this.dispatchActor(actor);
    this.wakeAdmission(actor);
  }

  private stopActor(actor: ActorInstance): void {
    const hooks = actor.terminating ? [] : [...actor.layout.stop];
    const next = () => {
      const hook = actor.terminating ? undefined : hooks.shift();
      if (hook !== undefined) {
        actor.terminalHook = this.beginTurn(
          this.invokeFrame(
            actor,
            hook,
            [actor.state],
            () => {
              actor.terminalHook = null;
              next();
            },
            (fault) => {
              actor.terminalHook = null;
              if (
                !(
                  actor.terminating &&
                  fault.kind === "panic" &&
                  fault.cancelled
                )
              )
                actor.closingFault = combineFaults(actor.closingFault, fault);
              hooks.length = 0;
              next();
            },
          ),
        );
      } else {
        actor.releasing = true;
        this.closeValueAsync(
          actor.state,
          this.faultText(actor.closingFault),
          (fault) => {
            actor.closingFault = combineFaults(actor.closingFault, fault);
            this.sweepRcOwner(actor.rcOwner, actor, (sweepFault) => {
              actor.closingFault = combineFaults(
                actor.closingFault,
                sweepFault,
              );
              // Stopped cleanup belongs to the completion barrier, independently
              // of handler-crash debt and supervisor restart decisions.
              actor.crashing = null;
              // A fault in a stop hook or a close counts toward the exit
              // status; it is not delivered to a `stopped` waiter.
              let closeDebt: number | undefined;
              if (actor.closingFault) {
                this.reportFault(actor.closingFault, this.crashContext(actor));
                closeDebt = this.openFaultDebt(
                  actor.supervisor,
                  actor.closingFault,
                );
              }
              actor.budget?.endTerminalCleanup();
              actor.completed = true;
              actor.alive = false;
              const endReason = actor.closingFault
                ? "Crashed"
                : actor.terminating
                  ? "Terminated"
                  : "Stopped";
              actor.endOutcome = {
                reason: endReason,
                crashKind: actor.closingFault
                  ? faultCrashKindRole(actor.closingFault)
                  : "CrashKindFault",
                fault: actor.closingFault,
              };
              this.propagateExitToLinks(actor);
              this.notifyMonitorsOnEnd(actor);
              this.retireActor(actor);
              actor.busy = false;
              this.trace.snapshot(
                actor.terminating ? "actor.terminate" : "actor.stop",
                { actor_id: actor.id },
              );
              this.settleSupervisedEnd(
                actor,
                endReason,
                closeDebt === undefined ? [] : [closeDebt],
              );
              for (const wake of actor.closed.splice(0)) wake();
            });
          },
          actor,
        );
      }
    };
    next();
  }

  private settleSupervisedEnd(
    subject: ActorInstance | SupervisorInstance,
    reason: "Stopped" | "Terminated" | "Crashed",
    debts: number[],
  ): void {
    const value: VmValue =
      "handle" in subject
        ? subject.handle
        : { kind: "supervisor", id: subject.id };
    const slot = subject.supervisor;
    if (
      !slot ||
      !sameValue(slot.owner.book[slot.child]?.occupant ?? null, value)
    )
      return;
    const { owner, child } = slot;
    // A requested end is ruled by its request, not by the bound that cut it
    // or a fault that followed it.
    const state = owner.book[child]!;
    const declined = state.requested
      ? declinedByRequest(state)
      : !restartPolicyRestarts(state.declaration.spec.restart, reason);
    this.rule(owner, child, { kind: "vacated", target: value });
    if (!owner.alive || owner.recovering.has(child)) return;
    if (declined) {
      owner.spent.add(child);
      this.rule(owner, child, { kind: "ruled", outcome: "declined" });
      return;
    }
    // The delay is for failures, and for the end that a `transient` role
    // returns from but a stop would not bring it back from (spec 5.4).
    const delays = state.requested ? !state.returnsAfter[0] : debts.length > 0;
    this.restartChild(owner, child, debts, delays);
  }

  // ── program end ──────────────────────────────────────────────────────────

  /// A select, await or join may reach Close through its prepared tasks.
  /// Every live fork in the turn still owns work until it too is observing.
  private onlyObservesShutdown(
    context: FrameContext,
    visiting = new Set<FrameContext>(),
  ): boolean {
    if (!context.parked || visiting.has(context)) return false;
    if (!this.shutdownObservers.has(context) && !context.waitingOnTasks?.length)
      return false;
    visiting.add(context);
    const dependencies = new Set(context.waitingOnTasks);
    for (
      let frame = context.activeFrame;
      frame?.context === context;
      frame = frame.caller ?? undefined
    ) {
      for (const group of frame.scopes.values()) {
        if (group.expiresAt !== undefined) return false;
        for (const task of group.tasks) dependencies.add(task);
      }
    }
    const idle = [...dependencies].every(
      (task) =>
        task.done ||
        (!!task.frame &&
          this.onlyObservesShutdown(task.frame.context, visiting)),
    );
    visiting.delete(context);
    return idle;
  }

  /// Work holds the program open (HEW-SPEC-2026 §5.9.1): a turn queued,
  /// running or suspended, a stop in progress, or a pending one-shot delivery.
  /// An idle actor, a periodic handler between ticks and everything a
  /// `#[background]` actor does are not. A `spawn` in progress is the work of
  /// the turn that runs it; a restart has no such turn.
  private actorHasWork(actor: ActorInstance, excludePeriodic = false): boolean {
    return (
      !actor.layout.background &&
      !actor.completed &&
      (!actor.constructing || actor.restarting) &&
      ((actor.busy &&
        !(excludePeriodic && (!actor.active || actor.active.periodic)) &&
        !(
          this.shutdownObservers.size &&
          actor.active &&
          this.onlyObservesShutdown(actor.active)
        )) ||
        actor.closing ||
        !actor.alive ||
        (excludePeriodic
          ? actor.mailbox.some((message) => !message.timer?.periodic)
          : actor.mailbox.length > 0) ||
        actor.sysMailbox.length > 0 ||
        actor.disposals.length > 0 ||
        [...actor.timers].some((timer) => timer.dueAt !== undefined))
    );
  }

  /// `main` still running, an actor with work, or a supervisor stopping,
  /// starting its children or with a child to bring back that is not
  /// `#[background]`.
  private workRemains(excludePeriodic = false): boolean {
    if (!this.rootComplete) return true;
    for (const actor of this.actors.live.values())
      if (this.actorHasWork(actor, excludePeriodic)) return true;
    for (const owner of this.supervisors.values())
      if (
        !owner.completed &&
        (!owner.alive ||
          (owner.constructor !== null && owner.restarting === null) ||
          owner.startsUnderway > 0)
      )
        return true;
    return this.pendingRestartRoles().length > 0;
  }

  /// Whether the actor type a supervisor's child slot declares is
  /// `#[background]`, or that of every child of a nested supervisor.
  private backgroundChild(owner: SupervisorInstance, child: number): boolean {
    const role = owner.book[child]?.declaration.spec.role;
    return !!role && this.backgroundRole(role);
  }

  private backgroundRole(role: SupervisedRole): boolean {
    if ("actor" in role)
      return !!this.pkg.actors?.find((actor) => actor.id === role.actor)
        ?.background;
    const nested = this.pkg.supervisors?.find(
      (layout) => layout.id === role.supervisor,
    );
    return !!nested?.children.every((child) => this.backgroundRole(child.role));
  }

  private actorsWithWork(): ActorInstance[] {
    return [...this.actors.live.values()].filter((actor) =>
      this.actorHasWork(actor),
    );
  }

  /// `shutdown(within:, code:)` requests an orderly stop and returns at once.
  /// Repeats keep the earliest deadline and the first non-zero code.
  private requestShutdown(within: bigint | null, code: bigint): void {
    if (code !== 0n && this.shutdownCode === 0n) this.shutdownCode = code;
    if (within !== null && !this.deadlineCut && this.phase !== "stopping") {
      const at = this.trace.virtualTimeMs + Number(within) / 1_000_000;
      if (!this.shutdownDeadline || at < this.shutdownDeadline.at) {
        this.shutdownDeadline = { at, within };
        this.scheduler.setDeadline(at, () => this.cutAtDeadline());
      }
    }
    this.endArrived();
    if (this.phase !== "running") return;
    this.phase = "requested";
    this.closeAdmission();
  }

  /// Refuse new root calls, cancel future actor timers and wake observers.
  private closeAdmission(): void {
    for (const actor of this.actors.live.values()) {
      for (const timer of actor.timers)
        if (timer.dueAt === undefined || timer.dueAt > this.trace.virtualTimeMs)
          timer.cancel();
      // Parked root senders retry and are refused. Other callers stay parked.
      this.wakeAdmission(actor);
    }
    for (const wake of this.shutdownObservers.values()) wake();
  }

  /// A cancelled backoff leaves its fault unrecovered (HEW-SPEC-2026 §5.8).
  private cancelBackoffs(owner: SupervisorInstance): void {
    for (const child of [...owner.restartTimers.keys()])
      this.cancelArmedRestart(owner, child);
  }

  /// The request's deadline arrived. The work that remains is cancelled and
  /// the run fails: `main` at its next suspension or safepoint, before the
  /// loss of an actor it waits for can wake it, then each actor with work,
  /// with terminate semantics, and each restart under way. With no work left
  /// the deadline changes nothing.
  private cutAtDeadline(): void {
    const { within } = this.shutdownDeadline!;
    if (!this.workRemains()) return;
    this.ended = true;
    this.deadlineCut = true;
    this.workLost = true;
    const cut = this.actorsWithWork();
    this.writeReport(
      (count) =>
        `shutdown deadline (${literalDuration(within)}) reached; cancelled ${actorCount(count)}`,
      !this.rootComplete,
    );
    this.cancelMain();
    for (const actor of cut) this.beginEnd(actor, "terminate");
    for (const owner of this.supervisors.values()) {
      this.cancelBackoffs(owner);
      for (const start of owner.memberStarts) this.cancelConstruction(start);
      if (owner.constructor) this.cancelConstruction(owner.constructor);
    }
  }

  /// Cancel `main` at its next suspension or safepoint. Its deferred actions
  /// run and its resources close.
  private cancelMain(): boolean {
    if (this.rootComplete || this.mainCancelled) return false;
    this.mainCancelled = true;
    this.root.pendingCancellation ??= { ...CANCELLED_MAIN };
    this.root.cancel?.(this.root.pendingCancellation);
    return true;
  }

  /** At quiescence a pipe remains external unless its only sender is
   * retained by a suspended joiner. Test that temporary dependency against
   * the actual task waits before declaring a program-wide stall. */
  private resumeJoinedPipeWait(): boolean {
    const holders = [this.root];
    for (const task of this.tasks.values()) {
      if (!task.done && task.frame && !task.frame.context.actor)
        holders.push(task.frame.context);
    }
    for (const actor of this.actors.live.values()) {
      const turn = actor.active?.turn;
      const stream = actor.active?.waitingOnPipe;
      if (!stream || turn?.state !== "outside") continue;
      for (const holder of holders) {
        const owner = holder.turn?.actor;
        if (!owner || !holder.activeFrame || !holder.waitingOnTasks?.length)
          continue;
        if (
          !this.frameManagedRoots(holder.activeFrame).some(({ value }) =>
            this.pipes.soleSender(stream, value),
          )
        )
          continue;
        if (this.turns.checkPipeWait(turn, owner)) return true;
      }
    }
    return false;
  }

  /// Run until `pending` clears, or until what it waits for can neither wake
  /// nor be cancelled. A stall, work that remains with nothing to wake it, is
  /// reported once and cancelled so the program can still stop in order.
  private async settle(pending: () => boolean): Promise<void> {
    const stepwise = !!this.pkg.actors?.some((actor) => actor.background);
    for (;;) {
      const status = await this.scheduler.run(pending, stepwise);
      if (status === "done") return;
      if (status === "budget") this.exhaustBudget("scheduler");
      if (this.resumeJoinedPipeWait()) continue;
      if (!this.stallReported) this.reportStall();
      if (!this.cancelStalledWork()) return;
    }
  }

  private reportStall(): void {
    this.stallReported = true;
    this.ended = true;
    this.workLost = true;
    // When only `main` is stuck, the heading names it rather than no actors.
    this.writeReport(
      (count) =>
        `program cannot finish: ${
          count === 0 && !this.rootComplete
            ? "main waits"
            : actorCount(count, "waits", "wait")
        } on work that cannot arrive`,
      !this.rootComplete,
    );
  }

  /// Cancel what can never wake (HEW-SPEC-2026 §5.9.5). `main` unwinds, and
  /// every parked handler turn is cancelled and its actor's queue discarded;
  /// the actor itself still stops in order with its hooks. When nothing more
  /// can be cancelled, an actor stuck in its stop is terminated, and one whose
  /// cleanup still waits after that is left behind. False when nothing is
  /// left to do.
  private cancelStalledWork(): boolean {
    let cancelled = this.cancelMain();
    const stuck = this.actorsWithWork().reverse();
    const emptied: ActorInstance[] = [];
    for (const actor of stuck) {
      const turn = actor.turn ? actor.active : null;
      if (!turn || turn.pendingCancellation) continue;
      turn.pendingCancellation = {
        kind: "panic",
        message: "task cancelled",
        cancelled: true,
      };
      turn.cancel?.(turn.pendingCancellation);
      emptied.push(actor);
      cancelled = true;
    }
    for (const actor of emptied)
      this.drainMailbox(actor, null, (fault) => {
        actor.closingFault = combineFaults(actor.closingFault, fault);
        this.dispatchActor(actor);
      });
    for (const owner of this.supervisors.values())
      for (const start of [
        ...(owner.constructor ? [owner.constructor] : []),
        ...owner.memberStarts,
      ])
        if (!start.pendingCancellation) {
          this.cancelConstruction(start);
          cancelled = true;
        }
    if (cancelled) return true;
    for (const actor of stuck)
      if (!actor.terminating) {
        this.beginEnd(actor, "stall");
        cancelled = true;
      }
    if (cancelled) return true;
    for (const actor of stuck) cancelled = this.leaveBehind(actor) || cancelled;
    // A supervisor stop that reached a nested tree left behind by a stop
    // another owner requested goes on to its next child.
    for (const owner of this.supervisors.values()) {
      const child = owner.teardownChild;
      if (
        child?.kind === "supervisor" &&
        this.supervisorFor(child).leftBehind
      ) {
        owner.teardownLeave?.();
        cancelled = true;
      }
    }
    return cancelled;
  }

  /// Not even termination ended `actor`: what its cleanup waits for cannot
  /// arrive. Its waiters wake, as natively: a supervisor stop or a group
  /// restart waiting on it goes on to the next child. True when one did.
  private leaveBehind(actor: ActorInstance): boolean {
    if (actor.leftBehind) return false;
    actor.leftBehind = true;
    actor.endOutcome ??= {
      reason: "Terminated",
      crashKind: "CrashKindFault",
      fault: null,
    };
    this.propagateExitToLinks(actor);
    this.notifyMonitorsOnEnd(actor);
    // `stopped` returns for an end left behind.
    this.notifyRoles();
    const owner = actor.supervisor?.owner;
    const child = owner?.teardownChild;
    const teardown = child?.kind === "actor" && this.actorFor(child) === actor;
    if (teardown) owner!.teardownLeave?.();
    const waiters = actor.closed.splice(0);
    for (const wake of waiters) wake();
    return teardown || waiters.length > 0;
  }

  private cancelConstruction(constructor: FrameContext): void {
    constructor.pendingCancellation ??= {
      kind: "panic",
      message: "supervisor construction cancelled",
      cancelled: true,
    };
    constructor.cancel?.(constructor.pendingCancellation);
  }

  /// What holds the program open, for an exhausted step budget.
  private reportHeldOpen(): void {
    this.writeReport(
      (count) =>
        this.rootComplete
          ? `main returned ${elapsedDuration(this.trace.virtualTimeMs - this.rootReturnedAt)} ago; held open by ${actorCount(count)}`
          : `main is running; ${actorCount(count, "holds", "hold")} work`,
      false,
    );
  }

  /// One report, in the native runtime's form: its heading, a `main` that the
  /// end of the program cancels, then what the heading counts: the actors with
  /// work and the restarts pending. A restart names its role rather than the
  /// actor it starts. A cut and a stall take effect between frames, so that
  /// `main` is suspended unless it waits for its turn to run.
  private writeReport(heading: (count: number) => string, main: boolean): void {
    const actors = this.actorsWithWork().filter((actor) => !actor.constructing);
    const restarts = this.pendingRestartRoles();
    const activity = this.scheduler.isReady(this.root.id)
      ? "running"
      : "suspended";
    this.trace.writeStderr(
      `hew: ${heading(actors.length + restarts.length)}\n` +
        (main ? `hew:   main: ${activity}\n` : "") +
        actors.map((actor) => `hew:   ${this.workLine(actor)}\n`).join("") +
        restarts.map((role) => `hew:   ${role}: restart pending\n`).join(""),
      null,
    );
  }

  /// Open the record of a fault until a supervisor recovers it.
  private openFaultDebt(
    role: ActorInstance["supervisor"],
    fault: Fault,
  ): number {
    const debt = ++this.nextFaultDebt;
    const chain: SupervisorInstance[] = [];
    for (let owner = role?.owner; owner; owner = this.parentOf(owner)?.owner)
      chain.push(owner);
    this.faultDebts.set(debt, {
      path: role ? this.rolePath(role.owner, role.child) : null,
      background: !!role && this.backgroundChild(role.owner, role.child),
      fault,
      chain,
    });
    return debt;
  }

  /// The role path of each child that a restart has yet to bring back, except
  /// a `#[background]` one (matching native). An ordinary crash that a restart
  /// answers stands for everything that restart takes. During its delay a
  /// restart owes what failed and what it has already stopped.
  private pendingRestartRoles(): string[] {
    const crashed: string[] = [];
    const returning = new Set<string>();
    const add = (
      owner: SupervisorInstance,
      debts: number[],
      roles: Iterable<number>,
    ) => {
      const paths = debts.flatMap((id) => {
        const debt = this.faultDebts.get(id);
        return debt?.path && !debt.background ? [debt.path] : [];
      });
      crashed.push(...paths);
      if (paths.length > 0) return;
      for (const role of roles)
        if (!this.backgroundChild(owner, role))
          returning.add(this.rolePath(owner, role));
    };
    for (const owner of this.supervisors.values()) {
      for (const [child, { debts, unstarted }] of owner.restartTimers)
        add(owner, debts, [child, ...unstarted]);
      for (const { child, debts } of owner.pendingRestarts)
        add(owner, debts, this.restartGroup(owner, child));
      if (owner.alive && owner.restarting)
        add(owner, owner.restarting, owner.returning);
    }
    for (const path of crashed) returning.delete(path);
    return [...crashed, ...returning].sort();
  }

  /// `Cache#4/cache`, the outermost supervisor first.
  private rolePath(owner: SupervisorInstance, child: number): string {
    let path = this.roleName(owner, child);
    for (
      let current: SupervisorInstance | undefined = owner;
      current;
      current = this.parentOf(current)?.owner
    )
      path = `${current.layout.name ?? "supervisor"}#${current.identity}/${path}`;
    return path;
  }

  /// `Type#id[ handler name]: activity[, N queued][, timer pending]`. A
  /// running or parked turn names its handler, and a parked one what it
  /// waits on. The VM runs every turn on one thread, where the native
  /// runtime names the process thread.
  private workLine(actor: ActorInstance): string {
    const running = this.running && this.current.context.actor === actor;
    const parked = Boolean(
      actor.active?.parked ||
      actor.terminalHook?.parked ||
      actor.terminalClose?.parked,
    );
    const activity = running
      ? "running on the main thread"
      : this.scheduler.isReady(actor.id)
        ? "runnable"
        : actor.busy || !actor.alive || actor.closing
          ? parked && actor.wait
            ? waitText(actor.wait, this.trace.virtualTimeMs)
            : "suspended"
          : null;
    const parts = [
      ...(activity ? [activity] : []),
      ...(actor.mailbox.length > 0 ? [`${actor.mailbox.length} queued`] : []),
      ...([...actor.timers].some((timer) => timer.dueAt !== undefined)
        ? ["timer pending"]
        : []),
    ];
    const handler =
      (running || parked) && actor.turn ? ` handler ${actor.turn.name}` : "";
    return `${actor.layout.name}#${actor.identity}${handler}: ${parts.join(", ")}`;
  }

  /// The stop order (HEW-SPEC-2026 §5.9.4), once no work remains or what
  /// remained was cancelled. A supervisor stop under way finishes first, then
  /// `#[background]` actors end quietly. Unsupervised actors stop next, in
  /// reverse spawn order and awaited together, so their stop hooks can still
  /// call supervised services; then each top-level supervisor, in reverse
  /// spawn order. Stop hooks may spawn, so the order repeats until nothing is
  /// left.
  private async stopProgram(): Promise<void> {
    this.phase = "stopping";
    this.ended = true;
    this.scheduler.clearDeadline();
    for (const actor of this.actors.live.values())
      this.cancelActorTimers(actor);
    const seen = new Set<ActorInstance | SupervisorInstance>();
    const next = <T extends ActorInstance | SupervisorInstance>(
      all: Map<string, T>,
    ): T[] =>
      [...all.values()]
        .filter(
          (each) => !each.supervisor && !each.completed && !seen.has(each),
        )
        .reverse();
    for (;;) {
      // A supervisor stop under way, such as one a stop hook requested,
      // finishes first, hooks included: they may still call any actor the
      // order ends next, a `#[background]` one included.
      const underWay = [...this.supervisors.values()].filter(
        (owner) => !owner.alive && !owner.completed,
      );
      if (underWay.length > 0) {
        await this.settle(() => underWay.some((owner) => !owner.completed));
        // One that nothing could end stays behind; the order goes on.
        if (underWay.every((owner) => owner.completed)) continue;
      }
      // `#[background]` actors go next, quietly, and so do any that a stop
      // hook starts (HEW-SPEC-2026 §5.9.1).
      const background = [...this.actors.live.values()]
        .filter((actor) => actor.layout.background && !actor.completed)
        .reverse();
      if (background.length > 0) {
        for (const actor of background) {
          seen.add(actor);
          this.beginEnd(actor, "terminate");
        }
        await this.settle(() => background.some((actor) => !actor.completed));
        continue;
      }
      const actors = next(this.actors.live);
      const roots = next(this.supervisors);
      if (actors.length === 0 && roots.length === 0) return;
      for (const actor of actors) {
        seen.add(actor);
        this.beginEnd(actor, "stop");
      }
      await this.settle(() => actors.some((actor) => !actor.completed));
      for (const owner of roots) {
        seen.add(owner);
        this.stopSupervisor(owner);
        await this.settle(() => !owner.completed);
      }
    }
  }

  /// The process status (HEW-SPEC-2026 §5.8): `main`'s, else the first
  /// non-zero `shutdown(code:)`. A zero becomes 1 when a fault went
  /// unrecovered or work was lost. A status is one byte on every target, and a
  /// non-zero code whose low byte is zero is 1, so it never reads as success.
  private finalStatus(main: bigint): number {
    const code = main !== 0n ? main : this.shutdownCode;
    if (code === 0n) return this.faultDebts.size > 0 || this.workLost ? 1 : 0;
    return Number(BigInt.asUintN(8, code)) || 1;
  }

  // ── exit and faults ──────────────────────────────────────────────────────

  private reportFault(fault: Fault, context?: string): void {
    const diagnostics = [fault.primary ?? fault, ...(fault.secondary ?? [])];
    diagnostics.forEach((diagnostic, index) => {
      const origin = diagnostic.primary ?? diagnostic;
      if (!origin.reported) {
        this.trace.writeStderr(faultDiagnostic(origin, index !== 0), null);
        if (
          index === 0 &&
          context &&
          (!origin.taskOrigin || context === origin.constructing)
        )
          this.trace.writeStderr(context, null);
        origin.reported = true;
      }
    });
  }

  private haltWithFault(fault: Fault): never {
    this.captureFault(this.current, fault);
    const status = fault.kind === "panic" ? "panic" : "trap";
    // Native writes the failure line to stderr before it exits; so does this.
    this.reportFault(fault);
    this.trace.fail(status, "runtime.failure", failureForFault(fault));
    throw new Halt(status);
  }
}

function failureForFault(fault: Fault): RuntimeFailure {
  const [code, kind] = faultInfo(fault);
  return runtimeFailure(
    fault.kind,
    fault.kind === "panic"
      ? fault.message
      : (fault.message ?? trapMessage(fault.trap)),
    fault.kind === "panic" ? "panic" : fault.trap,
    null,
    undefined,
    fault.kind === "panic" ? fault.assertion : undefined,
    { code, kind },
  );
}

/// Retain only bounded scratch space even when raw fault text or a compiler
/// function name is much larger than the public diagnostic limit.
function failureTextPrefix(text: string): {
  bytes: Uint8Array;
  complete: boolean;
} {
  const bytes = new Uint8Array(FAILURE_TEXT_LIMIT);
  const { read, written } = new TextEncoder().encodeInto(text, bytes);
  return { bytes: bytes.subarray(0, written), complete: read === text.length };
}

/// Match the owned native snapshot without changing raw fault reporting.
/// The suffix counts inside the UTF-8 limit and never splits a character.
function boundedFailureMessage(message: string): string {
  const { bytes, complete } = failureTextPrefix(message);
  if (complete) return message;
  let end = Math.min(
    bytes.length,
    FAILURE_TEXT_LIMIT -
      new TextEncoder().encode(FAILURE_TRUNCATED_SUFFIX).length,
  );
  while ((bytes[end]! & 0xc0) === 0x80) end--;
  return (
    new TextDecoder().decode(bytes.subarray(0, end)) + FAILURE_TRUNCATED_SUFFIX
  );
}

/// A child without hooks can finish inline. Advance those stops on one
/// stack frame, and let a parked child resume the loop when it finishes.
function serialStops(step: () => void): () => void {
  let draining = false;
  let resumed = false;
  return () => {
    if (draining) {
      resumed = true;
      return;
    }
    draining = true;
    do {
      resumed = false;
      step();
    } while (resumed);
    draining = false;
  };
}

/// A Gone member frees its place even while its hook drains. Keep the slot
/// in stop order until that cleanup has completed.
function memberCount(
  owner: SupervisorInstance,
  declaration: ChildDeclaration,
): number {
  let count = 0;
  for (const role of declaration.members) {
    if (ownRuling(owner.book[role]!) !== "Gone") ++count;
  }
  return count;
}

/// An explicit terminate retires a transient member under section 5.1.
function newRoleState(declaration: ChildDeclaration): RoleState {
  const { restart: policy, set_limit } = declaration.spec;
  return {
    declaration,
    serial: declaration.nextMember++,
    ruling: "Live",
    returnsAfter: [
      restartPolicyRestarts(policy, "Stopped"),
      !(set_limit && policy === "transient") &&
        restartPolicyRestarts(policy, "Terminated"),
    ],
    occupant: null,
    last: null,
    latest: null,
    below: null,
    held: null,
    passed: new Map(),
    requested: null,
    failedAt: null,
    fault: null,
    pending: [],
    stop: null,
  };
}

function restartPolicyRestarts(
  policy: SupervisorShape["children"][number]["restart"],
  reason: "Stopped" | "Terminated" | "Crashed",
): boolean {
  return (
    policy === "permanent" || (policy === "transient" && reason !== "Stopped")
  );
}

function combineFaults(
  primary: Fault | null,
  secondary: Fault | null,
): Fault | null {
  if (!primary) return secondary;
  if (!secondary || primary === secondary) return primary;
  const diagnostics: Fault[] = [];
  const visited = new Set<Fault>();
  const append = (fault: Fault) => {
    if (visited.has(fault)) return;
    visited.add(fault);
    const origin = fault.primary ?? fault;
    if (!diagnostics.includes(origin)) diagnostics.push(origin);
    for (const next of fault.secondary ?? []) append(next);
  };
  append(primary);
  append(secondary);
  // Reports own an immutable ordered view of original diagnostics. Faults can
  // be shared by a parked unwind, actor completion and multiple observers;
  // combining those views must neither duplicate nor mutate their graph.
  const control = (fault: Fault) =>
    (fault.kind === "panic" && fault.cancelled) ||
    (fault.kind === "trap" && fault.trap === "actor_refused");
  const retained = control(primary)
    ? diagnostics.filter((fault) => !control(fault))
    : diagnostics;
  const [first, ...rest] = retained.length ? retained : diagnostics;
  const view =
    first === (primary.primary ?? primary)
      ? primary
      : first === (secondary.primary ?? secondary)
        ? secondary
        : first!;
  return { ...view, primary: first!, secondary: rest };
}

function faultCrashKindRole(fault: Fault): CrashKindRole {
  const [code] = faultInfo(fault.primary ?? fault);
  return HEW_FAILURE_KIND_BY_CODE[code]?.crashKind ?? "CrashKindFault";
}

function faultInfo(fault: Fault): [number, string] {
  let code: HewTrapCode;
  if (fault.kind === "panic") {
    if (fault.handlerFailed) code = HEW_TRAP_CODES.ActorUnhandledFailure;
    else if (fault.timerOverdue) code = HEW_TRAP_CODES.ActorTimerOverdue;
    else if (fault.waitCycle) code = HEW_TRAP_CODES.ActorWaitCycle;
    else if (fault.actorSendFailed) code = HEW_TRAP_CODES.ActorSendFailed;
    else if (fault.cancelled) return [-1, "Cancelled"];
    else if (fault.deadline) return [-2, "Deadline"];
    else code = HEW_TRAP_CODES.UserPanic;
  } else {
    if (fault.trap === "actor_refused") return [-4, "Refused"];
    code = TRAP_FAULT_CODES[fault.trap];
  }
  return [code, HEW_FAILURE_KIND_BY_CODE[code].name];
}

/// Map bytecode trap instructions to their generated native failure codes.
const TRAP_FAULT_CODES = {
  integer_overflow: HEW_TRAP_CODES.IntegerOverflow,
  divide_by_zero: HEW_TRAP_CODES.DivideByZero,
  signed_min_div_neg_one: HEW_TRAP_CODES.SignedMinDivNegOne,
  shift_out_of_range: HEW_TRAP_CODES.ShiftOutOfRange,
  vector_bounds: HEW_TRAP_CODES.IndexOutOfBounds,
  heap_exceeded: HEW_TRAP_CODES.HeapExceeded,
  stack_overflow: HEW_TRAP_CODES.StackOverflow,
  metadata_limit: HEW_TRAP_CODES.MetadataLimit,
} satisfies Record<Exclude<TrapName, "actor_refused">, HewTrapCode>;

function faultApplicationMessage(fault: Fault): string | undefined {
  return fault.kind === "panic" &&
    (fault.cancelled ||
      fault.deadline ||
      fault.timerOverdue ||
      fault.actorSendFailed ||
      fault.linkedExit)
    ? undefined
    : fault.message;
}

function faultDiagnostic(fault: Fault, secondary = false): string {
  const [code, reason] = faultInfo(fault);
  const label = secondary ? "secondary failure" : "failure";
  const message = faultApplicationMessage(fault);
  const detail = message === undefined ? "" : `: ${message}`;
  return `hew: ${label}: ${reason} (${code})${detail}\n`;
}

function faultRecoveryMessage(fault: Fault): string {
  let text = faultApplicationMessage(fault) ?? faultInfo(fault)[1];
  for (const diagnostic of fault.secondary ?? []) {
    text += `; secondary failure: ${faultInfo(diagnostic)[1]}`;
    const detail = faultApplicationMessage(diagnostic);
    if (detail !== undefined) text += `: ${detail}`;
  }
  return text;
}

function faultReport(fault: Fault, secondary = false): string {
  return (
    faultDiagnostic(fault, secondary) +
    (fault.secondary ?? []).map((next) => faultReport(next, true)).join("")
  );
}

// ── refs ────────────────────────────────────────────────────────────────────

function ownedRef(value: VmValue, budget?: ManagedBudget, type?: number): Ref {
  if (budget && type == null)
    throw new Error("owned value has no managed descriptor");
  return {
    kind: "cell",
    cell: {
      value,
      valid: true,
      budget,
      type,
      lease: budget?.retain({ value, type: type! }),
    },
  };
}

function writeRef(ref: Ref, value: VmValue): void {
  switch (ref.kind) {
    case "cell":
      if (ref.cell.budget) {
        if (ref.cell.type == null)
          throw new Error("owned place has no managed descriptor");
        const lease = ref.cell.budget.retain({ value, type: ref.cell.type });
        ref.cell.lease?.release();
        ref.cell.lease = lease;
      }
      ref.cell.value = value;
      ref.cell.valid = true;
      return;
    case "field":
      fieldsOf(readRef(ref.parent))[ref.index] = value;
      return;
    case "payload":
      payloadOf(readRef(ref.parent))[ref.index] = value;
      return;
  }
}

/// Only a cell of its own can be ended; a projection lives as long as the
/// storage it reaches through.
function invalidateRef(ref: Ref): void {
  if (ref.kind === "cell") {
    ref.cell.valid = false;
    ref.cell.lease?.release();
    ref.cell.lease = undefined;
  } else writeRef(ref, UNIT);
}

function readRef(ref: Ref): VmValue {
  switch (ref.kind) {
    case "cell":
      if (!ref.cell.valid) {
        throw new Error(
          "read of a value whose ownership was already transferred or released",
        );
      }
      return ref.cell.value;
    case "field":
      return fieldsOf(readRef(ref.parent))[ref.index] ?? UNIT;
    case "payload":
      return payloadOf(readRef(ref.parent))[ref.index] ?? UNIT;
  }
}

// ── value helpers ───────────────────────────────────────────────────────────

/** Whether `value` is `target` or holds it in its aggregate contents. */
function holds(value: VmValue, target: object): boolean {
  if (value === target) return true;
  switch (value.kind) {
    case "start_keys":
      return value.keys.some((field) => holds(field, target));
    case "record":
      return value.fields.some((field) => holds(field, target));
    case "enum":
      return value.payload.some((field) => holds(field, target));
    case "vector":
      return value.items.some((item) => holds(item, target));
    case "closure":
      return holds(value.environment, target);
    case "dyn":
      return holds(value.storage.value, target);
    default:
      return false;
  }
}

function fieldsOf(value: VmValue): VmValue[] {
  if (value.kind !== "record") {
    throw new TypeError(`expected a record or tuple, got ${value.kind}`);
  }
  return value.fields;
}

function payloadOf(value: VmValue): VmValue[] {
  if (value.kind !== "enum") {
    throw new TypeError(`expected an enum value, got ${value.kind}`);
  }
  return value.payload;
}

const DURATION_UNITS = [
  ["h", 3_600_000_000_000n],
  ["m", 60_000_000_000n],
  ["s", 1_000_000_000n],
  ["ms", 1_000_000n],
  ["us", 1_000n],
  ["ns", 1n],
] as const;

/// A deadline in the report texts, written as the Hew literal it equals:
/// the largest unit that divides it exactly.
function literalDuration(nanos: bigint): string {
  if (nanos === 0n) return "0s";
  const [unit, size] = DURATION_UNITS.find(([, size]) => nanos % size === 0n)!;
  return `${nanos / size}${unit}`;
}

/// An observed duration in the largest whole unit it reaches (`42s`, `58m`).
function elapsedDuration(millis: number): string {
  const nanos = BigInt(Math.round(millis * 1_000_000));
  const [unit, size] = DURATION_UNITS.find(([, size]) => nanos >= size) ?? [
    "s",
    1_000_000_000n,
  ];
  return `${nanos / size}${unit}`;
}

/// A parked turn's wait as its report line names it.
function waitText(wait: TurnWait, nowMs: number): string {
  switch (wait.kind) {
    case "sleep":
      return `sleeping, wakes in ${elapsedDuration(Math.max(0, wait.wakesAtMs - nowMs))}`;
    case "reply":
      return "waiting for a reply";
    case "stream":
      return "waiting on a stream";
    case "io":
      return "waiting on I/O";
    case "task":
      return "waiting for a task";
  }
}

function actorCount(count: number, singular = "", plural = ""): string {
  const noun = count === 1 ? "1 actor" : `${count} actors`;
  const verb = count === 1 ? singular : plural;
  return verb ? `${noun} ${verb}` : noun;
}

function actorErrorRole(reason: string): RuntimeVariantRole {
  switch (reason) {
    case "Rejected":
      return "ActorErrorRejected";
    case "Failed":
      return "ActorErrorFailed";
    case "Trapped":
      return "ActorErrorTrapped";
    case "Refused":
      return "ActorErrorRefused";
    case "Dead":
      return "ActorErrorDead";
    case "Restarting":
      return "ActorErrorRestarting";
    case "Full":
      return "ActorErrorFull";
    case "TimedOut":
      return "ActorErrorTimedOut";
    case "NodeNotRunning":
      return "ActorErrorNodeNotRunning";
    case "RoutingFailed":
      return "ActorErrorRoutingFailed";
    case "EncodeFailed":
      return "ActorErrorEncodeFailed";
    case "MessageTooLarge":
      return "ActorErrorMessageTooLarge";
    case "ConnectionDropped":
      return "ActorErrorConnectionDropped";
    case "Partition":
      return "ActorErrorPartition";
    default:
      throw new Error(`unknown actor error reason ${reason}`);
  }
}

function sendErrorRole(reason: string): RuntimeVariantRole {
  switch (reason) {
    case "TimedOut":
      return "SendErrorTimedOut";
    case "MessageTooLarge":
      return "SendErrorMessageTooLarge";
    case "Full":
      return "SendErrorFull";
    case "Closed":
      return "SendErrorClosed";
    case "Partition":
      return "SendErrorPartition";
    case "StaleRef":
      return "SendErrorStaleRef";
    case "LocalShutdown":
      return "SendErrorLocalShutdown";
    case "Cancelled":
      return "SendErrorCancelled";
    case "VersionMismatch":
      return "SendErrorVersionMismatch";
    case "Backpressure":
      return "SendErrorBackpressure";
    case "Dead":
      return "SendErrorDead";
    case "Restarting":
      return "SendErrorRestarting";
    default:
      throw new Error(`unknown send error reason ${reason}`);
  }
}

function calleeFunction(
  value: VmValue,
  specialization: number | null = null,
): number {
  switch (value.kind) {
    case "function":
      return Number(value.id);
    case "closure": {
      const selected = specialization ?? value.specialization;
      const entry = value.entries.find(
        (candidate) => candidate.specialization === selected,
      );
      if (!entry)
        throw new Error("callable has no selected concrete invocation entry");
      return entry.body;
    }
    default:
      throw new TypeError(
        `indirect.call expected a callable value, got ${value.kind}`,
      );
  }
}

function truth(value: VmValue): boolean {
  return value.kind === "bool"
    ? value.value
    : value.kind === "i64" && value.value !== 0n;
}

function renderMessage(value: VmValue): string {
  return value.kind === "string" ? value.value : canonical(value);
}

function canonical(value: VmValue): string {
  return JSON.stringify(toComparable(value));
}

function toComparable(value: VmValue): unknown {
  switch (value.kind) {
    case "actor":
    case "supervisor":
      return [value.kind, value.id];
    case "i64":
      return value.value.toString();
    case "record":
      return value.fields.map(toComparable);
    case "enum":
      return [value.tag, value.payload.map(toComparable)];
    case "vector":
      return vectorItems(value).map(toComparable);
    case "rc":
      return "Rc";
    case "weak":
      return "Weak";
    case "map":
      return [...occupiedSlots(value.storage)].map((entry) => [
        toComparable(entry.key),
        toComparable(entry.value),
      ]);
    case "unit":
      return null;
    case "bool":
    case "f64":
    case "string":
      return value.value;
    default:
      return value.kind;
  }
}

/// A literal is held at its declared precision from the moment it is loaded,
/// so an `f32` never carries digits a single cannot represent.
function floatConst(op: Extract<OpV1, { op: "const.float" }>): number {
  switch (op.nonfinite) {
    case "nan":
      return Number.NaN;
    case "inf":
      return Number.POSITIVE_INFINITY;
    case "-inf":
      return Number.NEGATIVE_INFINITY;
    default:
      return narrowFloat(op.value ?? 0, op.ty);
  }
}

function trapMessage(trap: TrapName): string {
  switch (trap) {
    case "integer_overflow":
      return "integer overflow";
    case "divide_by_zero":
      return "divide by zero";
    case "signed_min_div_neg_one":
      return "signed minimum divided by -1";
    case "shift_out_of_range":
      return "shift amount out of range";
    case "vector_bounds":
      return "index out of bounds";
    case "actor_refused":
      return "delivery refused by interceptor";
    case "heap_exceeded":
      return "actor heap limit exceeded";
    case "stack_overflow":
      return "stack overflow";
    case "metadata_limit":
      return "metadata limit exceeded";
  }
}

// ── scalar arithmetic ───────────────────────────────────────────────────────

/// The VM holds every float as a double, so an `f32` operand rounds to single
/// precision after each step. `16777216f32 + 1.0 + 1.0` is `16777216` natively
/// because neither addition is representable, and rounding here reproduces it.
function narrowFloat(value: number, name: string | undefined): number {
  return name === "f32" ? Math.fround(value) : value;
}

function narrowInt(value: bigint, name: string | undefined): bigint {
  const ty = integerType(name);
  return ty.signed
    ? BigInt.asIntN(Number(ty.bits), value)
    : BigInt.asUintN(Number(ty.bits), value);
}

function inRange(value: bigint, ty: IntegerType): boolean {
  return ty.signed
    ? value >= -(1n << (ty.bits - 1n)) && value < 1n << (ty.bits - 1n)
    : value >= 0n && value < 1n << ty.bits;
}

/// Which failure edge a `checked.binary` must take, or `null` for the normal
/// edge. The VM never traps here: the package names every outcome.
function checkedFailure(
  op: string,
  lhs: VmValue,
  rhs: VmValue,
  ty: string | undefined,
): TrapName | null {
  if (lhs.kind !== "i64" || rhs.kind !== "i64") {
    return null;
  }
  const scalar = integerType(ty);
  if (op === "Divide" || op === "Modulo") {
    if (rhs.value === 0n) return "divide_by_zero";
    // Both the quotient and the remainder of the signed minimum by -1 trap,
    // although the remainder alone would be representable.
    if (
      scalar.signed &&
      rhs.value === -1n &&
      lhs.value === -(1n << (scalar.bits - 1n))
    ) {
      return "signed_min_div_neg_one";
    }
  }
  if (
    (op === "Shl" || op === "Shr") &&
    (rhs.value < 0n || rhs.value >= scalar.bits)
  ) {
    return "shift_out_of_range";
  }
  const exact = exactInt(op, lhs.value, rhs.value);
  return exact !== null && !inRange(exact, scalar) ? "integer_overflow" : null;
}

function exactInt(op: string, lhs: bigint, rhs: bigint): bigint | null {
  switch (op) {
    case "Add":
      return lhs + rhs;
    case "Subtract":
      return lhs - rhs;
    case "Multiply":
      return lhs * rhs;
    case "Divide":
      return rhs === 0n ? null : lhs / rhs;
    case "Modulo":
      return rhs === 0n ? null : lhs % rhs;
    default:
      // A shift's only checked outcome is its count; the shifted result wraps.
      return null;
  }
}

function applyUnary(op: string, value: VmValue, ty: string): VmValue {
  switch (op) {
    case "Not":
      return { kind: "bool", value: !truth(value) };
    case "Negate":
      return value.kind === "f64"
        ? { kind: "f64", value: narrowFloat(-value.value, ty) }
        : { kind: "i64", value: narrowInt(-asInt(value), ty) };
    case "BitNot":
      return { kind: "i64", value: narrowInt(~asInt(value), ty) };
    default:
      throw new Error(`unary operator ${op} has no sequential executor`);
  }
}

function applyBinary(
  op: string,
  lhs: VmValue,
  rhs: VmValue,
  ty: string,
): VmValue {
  switch (op) {
    case "Equal":
    case "NotEqual": {
      // Older v1 packages encoded actor identity as a binary comparison.
      const equal =
        lhs.kind === "actor" && rhs.kind === "actor"
          ? actorIdentical(lhs, rhs)
          : scalarEqual(lhs, rhs, ty);
      // `fcmp UNE`: unequal, or either operand is NaN.
      return { kind: "bool", value: op === "Equal" ? equal : !equal };
    }
    case "Less":
    case "LessEqual":
    case "Greater":
    case "GreaterEqual":
      return { kind: "bool", value: ordered(op, lhs, rhs) };
    case "And":
      return { kind: "bool", value: truth(lhs) && truth(rhs) };
    case "Or":
      return { kind: "bool", value: truth(lhs) || truth(rhs) };
    case "BitAnd":
    case "BitOr":
    case "BitXor":
      // Both operands were already evaluated; bool operands stay bool.
      if (lhs.kind === "bool" && rhs.kind === "bool") {
        return {
          kind: "bool",
          value:
            op === "BitAnd"
              ? lhs.value && rhs.value
              : op === "BitOr"
                ? lhs.value || rhs.value
                : lhs.value !== rhs.value,
        };
      }
      break;
    default:
      break;
  }
  if (lhs.kind === "f64" || rhs.kind === "f64") {
    return {
      kind: "f64",
      value: narrowFloat(floatBinary(op, asFloat(lhs), asFloat(rhs)), ty),
    };
  }
  if (lhs.kind === "string") {
    return stringValue(lhs.value + asString(rhs));
  }
  return {
    kind: "i64",
    value: narrowInt(
      intBinary(op, asInt(lhs), asInt(rhs), integerType(ty)),
      ty,
    ),
  };
}

/// The non-trapping family: wrapping arithmetic and bitwise operations. The
/// caller narrows the result to the operand type, which is the wrap.
function intBinary(
  op: string,
  lhs: bigint,
  rhs: bigint,
  ty: IntegerType,
): bigint {
  switch (op) {
    case "Add":
    case "WrappingAdd":
      return lhs + rhs;
    case "Subtract":
    case "WrappingSub":
      return lhs - rhs;
    case "Multiply":
    case "WrappingMul":
      return lhs * rhs;
    case "Divide":
      return rhs === 0n ? 0n : lhs / rhs;
    case "Modulo":
      return rhs === 0n ? 0n : lhs % rhs;
    case "BitAnd":
      return lhs & rhs;
    case "BitOr":
      return lhs | rhs;
    case "BitXor":
      return lhs ^ rhs;
    case "Shl":
      return lhs << (rhs % ty.bits);
    case "Shr":
      return lhs >> (rhs % ty.bits);
    default:
      throw new Error(`binary operator ${op} has no sequential executor`);
  }
}

function floatBinary(op: string, lhs: number, rhs: number): number {
  switch (op) {
    case "Add":
    case "WrappingAdd":
      return lhs + rhs;
    case "Subtract":
    case "WrappingSub":
      return lhs - rhs;
    case "Multiply":
    case "WrappingMul":
      return lhs * rhs;
    case "Divide":
      return lhs / rhs;
    case "Modulo":
      return lhs % rhs;
    default:
      throw new Error(`binary operator ${op} has no float executor`);
  }
}

function applyCast(value: VmValue, to: string): VmValue {
  switch (to) {
    case "f32":
    case "f64":
      return { kind: "f64", value: narrowFloat(asFloat(value), to) };
    case "bool":
      return { kind: "bool", value: truth(value) };
    default:
      break;
  }
  if (value.kind === "f64") {
    // Native float-to-integer conversion saturates at the target's bounds.
    return { kind: "i64", value: saturate(value.value, integerType(to)) };
  }
  return { kind: "i64", value: narrowInt(asInt(value), to) };
}

function saturate(value: number, ty: IntegerType): bigint {
  if (Number.isNaN(value)) {
    return 0n;
  }
  const low = ty.signed ? -(1n << (ty.bits - 1n)) : 0n;
  const high = (ty.signed ? 1n << (ty.bits - 1n) : 1n << ty.bits) - 1n;
  const truncated = BigInt(
    Math.trunc(Math.max(Math.min(value, Number(high)), Number(low))),
  );
  return truncated < low ? low : truncated > high ? high : truncated;
}

function scalarEqual(lhs: VmValue, rhs: VmValue, ty?: string): boolean {
  // The VM carries a Unicode scalar in a one-character string.
  if (ty === "char" && lhs.kind === "string" && rhs.kind === "string")
    return lhs.value === rhs.value;
  if (lhs.kind === "i64" && rhs.kind === "i64") return lhs.value === rhs.value;
  if (lhs.kind === "bool" && rhs.kind === "bool")
    return lhs.value === rhs.value;
  // LLVM fcmp OEQ also compares the two zeros equal and each NaN unequal.
  if (lhs.kind === "f64" && rhs.kind === "f64") return lhs.value === rhs.value;
  throw new Error("binary equality requires matching scalar operands");
}

function coalesceEqual(
  equality: CoalesceEquality | null | undefined,
  lhs: VmValue,
  rhs: VmValue,
): boolean {
  switch (equality) {
    case null:
    case undefined:
      // Pre-recipe v1 packages carried only the projection. Their checked
      // keys are still primitive, including the contents of a string handle.
      if (lhs.kind === "string" && rhs.kind === "string")
        return lhs.value === rhs.value;
      return scalarEqual(lhs, rhs);
    case "integer":
      if (lhs.kind === "i64" && rhs.kind === "i64")
        return lhs.value === rhs.value;
      break;
    case "bool":
      if (lhs.kind === "bool" && rhs.kind === "bool")
        return lhs.value === rhs.value;
      break;
    case "string":
      if (lhs.kind === "string" && rhs.kind === "string")
        return lhs.value === rhs.value;
      break;
  }
  throw new Error("mailbox key does not match its checked equality recipe");
}

function ordered(op: string, lhs: VmValue, rhs: VmValue): boolean {
  // A `char` or string orders by Unicode scalar, which is UTF-8 byte order;
  // JavaScript's own string comparison orders UTF-16 code units instead.
  if (lhs.kind === "string" && rhs.kind === "string") {
    const order = compareUtf8(lhs.value, rhs.value);
    return op === "Less"
      ? order < 0
      : op === "LessEqual"
        ? order <= 0
        : op === "Greater"
          ? order > 0
          : order >= 0;
  }
  const left = lhs.kind === "f64" ? lhs.value : asInt(lhs);
  const right = rhs.kind === "f64" ? rhs.value : asInt(rhs);
  switch (op) {
    case "Less":
      return left < right;
    case "LessEqual":
      return left <= right;
    case "Greater":
      return left > right;
    default:
      return left >= right;
  }
}

function asInt(value: VmValue): bigint {
  switch (value.kind) {
    case "i64":
      return value.value;
    case "bool":
      return value.value ? 1n : 0n;
    case "f64":
      return BigInt(Math.trunc(value.value));
    case "string":
      return BigInt(value.value.codePointAt(0) ?? 0);
    default:
      return 0n;
  }
}

function asFloat(value: VmValue): number {
  switch (value.kind) {
    case "f64":
      return value.value;
    case "i64":
      return Number(value.value);
    case "bool":
      return value.value ? 1 : 0;
    default:
      return 0;
  }
}

function asString(value: VmValue): string {
  return value.kind === "string" ? value.value : canonical(value);
}

function liveRef(ref: Ref): boolean {
  return ref.kind === "cell" ? ref.cell.valid : liveRef(ref.parent);
}
