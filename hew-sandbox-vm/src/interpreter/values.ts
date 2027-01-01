import { chargeAllocation, ELEMENT_BYTES, SLOT_BYTES } from "./allocation.js";
import type { CompiledRegex, JsonValue } from "./types.js";
import { IndexedString, stringValue } from "./strings.js";
import { cloneEncoding } from "./v1/encoding-storage.js";
export {
  boolStringValue,
  charValue,
  literalValue,
  stringValue,
} from "./strings.js";

/** The immutable context sealed with a request, separate from its Hew fields. */
export interface DeliveryContext {
  readonly trace: {
    readonly traceIdHi: bigint;
    readonly traceIdLo: bigint;
    readonly spanId: bigint;
    readonly parentSpanId: bigint;
  };
  readonly metadata?: ReadonlyMap<
    string,
    {
      readonly schema: string;
      readonly bytes: Uint8Array;
    }
  >;
}

/** One creator-owned membership list; payload destruction uses the ordinary VM release path. */
export interface RcOwner {
  blocks: Set<RcCell>;
  closed: boolean;
  /** The actor whose code is building these cells for an actor it starts.
   * They don't become its own. */
  builder?: object | null;
  /** While a new actor takes its state: the cells its starter still pays for. */
  arriving?: Set<RcCell>;
}
export interface RcCell {
  managedLease?: import("./v1/managed-budget.js").ManagedLease;
  managedPayload?: number;
  value: VmValue;
  refs: number;
  weak: number;
  dying: boolean;
  owner: RcOwner | null;
  typeName: string;
}

/** Only immutable child payloads can be cached. The unique writer
 * invalidates the summary before publishing new slots. */
export interface CollectionStorage {
  observation?: {
    counters: import("./v1/observe.js").RuntimeObservation;
    width: bigint;
  };
  owners: number;
  capacity: number;
  retained?: ReadonlyMap<object, bigint>;
}

/** The language payload allocation. JS arrays holding view metadata do not
 * determine its capacity or identity. Bytes views retain this complete owner. */
export interface VectorStorage extends CollectionStorage {
  /** Compiler-private delivery snapshot shared by byte owners and captures. */
  metadata?: DeliveryContext["metadata"];
  items: VmValue[];
  bytes: boolean;
  /** Consuming Vec operations move the ends of this backing's live range. */
  front?: number;
  length?: number;
}

export interface VmVector {
  kind: "vector";
  elementType: string;
  items: VmValue[];
  storage?: VectorStorage;
  /** Byte-slice offset into the complete shared byte buffer. */
  offset?: number;
  /** Byte-slice view window into `items` when slicing without copying. */
  viewStart?: number;
  viewLength?: number;
  closed?: boolean;
  storageChanged?: () => void;
  prepareMutation?: (
    capacity: number,
    detached: boolean,
    appended?: readonly VmValue[],
  ) => void;
  /** Count a new backing of this type until the returned call. */
  reserveBacking?: (capacity: number) => () => void;
}

/** A set uses the same slot table with a unit value. Tombstones and
 * capacity belong to the retained backing, never to individual handles. */
export interface MapStorage extends CollectionStorage {
  entries: Map<number, { key: VmValue; value: VmValue }>;
  tombstones: Set<number>;
}

export interface VmMap {
  kind: "map";
  storage: MapStorage;
  closed?: boolean;
  storageChanged?: () => void;
  prepareMutation?: (staged: MapStorage, copiedKey?: VmValue) => void;
}

/** Scan in native slot order, without sorting on each insertion. */
export function* occupiedSlots(
  storage: MapStorage,
  start = 0,
  counters?: import("./v1/observe.js").RuntimeObservation,
) {
  const reverse = start < 0;
  const first = reverse ? storage.capacity + start : start;
  const step = reverse ? -1 : 1;
  for (let slot = first; slot >= 0 && slot < storage.capacity; slot += step) {
    counters?.collectionTraversed(1);
    const entry = storage.entries.get(slot);
    if (entry) yield { slot, ...entry };
  }
}

function retain(storage: { owners: number }): void {
  if (!Number.isSafeInteger(storage.owners + 1) || storage.owners <= 0)
    throw new Error("invalid storage reference count");
  storage.owners++;
}

export function releaseMap(value: VmMap) {
  if (value.closed) return [];
  value.closed = true;
  return --value.storage.owners === 0 ? [...occupiedSlots(value.storage)] : [];
}

/** One erased handle per owner. Only a Clone-bound vtable may have
 * multiple handles to the same storage. The descriptor belongs to the box,
 * even when a suspended receiver returns a different value. */
export interface VmDyn {
  kind: "dyn";
  vtable: number;
  storage: {
    shared: boolean;
    owners: number;
    value: VmValue;
    managedPayload?: number;
  };
  closed?: boolean;
}

export function dynamicValue(
  vtable: number,
  shared: boolean,
  value: VmValue,
  managedPayload?: number,
): VmDyn {
  return {
    kind: "dyn",
    vtable,
    storage: { shared, owners: 1, value, managedPayload },
  };
}

/** Clone the concrete value only on the first write to shared storage. */
export function mutableDynamic(owner: VmDyn): VmValue {
  if (owner.closed) throw new Error("cannot write a released trait object");
  const old = owner.storage;
  if (old.owners !== 1) {
    owner.storage = { ...old, owners: 1, value: cloneValue(old.value) };
    old.owners--;
  }
  return owner.storage.value;
}

/** The final owner destroys the payload or transfers it to consume self. */
export function releaseDynamic(owner: VmDyn): VmValue | undefined {
  if (owner.closed) return undefined;
  owner.closed = true;
  return --owner.storage.owners === 0 ? owner.storage.value : undefined;
}

export type VmValue =
  | import("./v1/semaphores.js").SemaphoreHandle
  | import("./v1/encoding-storage.js").EncodingOwner
  | { kind: "rc"; cell: RcCell | null; closed: boolean }
  | { kind: "weak"; cell: RcCell; closed: boolean }
  | { kind: "unit" }
  | { kind: "bool"; value: boolean }
  | { readonly kind: "i64"; readonly value: bigint }
  | { kind: "f64"; value: number }
  | IndexedString
  | { kind: "actor"; id: string }
  | { kind: "supervisor"; id: string }
  | { kind: "children"; owner: string; declaration: number }
  | {
      kind: "start_keys";
      owner: string;
      declaration: number;
      spawn: number;
      keys: VmValue[];
      types: number[];
    }
  | { kind: "monitor"; id: string }
  | { kind: "reply"; id: string }
  | { kind: "channel"; id: string }
  | { kind: "task"; id: string }
  | {
      kind: "host_resource";
      resource: number;
      owner: import("./v1/browser-directory.js").BrowserFsOwner;
    }
  | { kind: "timer"; resource: number; cancel(): void; closed: boolean }
  | {
      kind: "deque";
      resource: number | null;
      items: Map<number, bigint>;
      front: number;
      /** Ring slots charged to the budget, grown as native `VecDeque` is. */
      capacity: number;
      closed: boolean;
    }
  | { kind: "generator"; id: string }
  | { kind: "stream"; channelId: string; remaining?: bigint }
  | { kind: "sink"; channelId: string }
  | { kind: "duplex"; channelId: string }
  | { kind: "regex"; source: string; handle: CompiledRegex }
  | {
      kind: "record";
      cloneImpl?: (value: VmValue) => VmValue;
      typeId: string;
      shape?: number;
      fields: VmValue[];
      managedCaptures?: readonly number[];
      delivery?: DeliveryContext;
    }
  | {
      kind: "enum";
      cloneImpl?: (value: VmValue) => VmValue;
      /** Set for an `indirect enum`, whose copy fills its nodes in a loop. */
      indirect?: boolean;
      typeId: string;
      shape: number;
      tag: number;
      payload: VmValue[];
    }
  | VmVector
  | VmMap
  /** A trait object: the vtable the checker selected, and the value it wraps.
   *  A `dyn.call` resolves its method through `vtable`, never through the
   *  wrapped value's shape. */
  | VmDyn
  /** A first-class function reference materialised by `const.function`.
   *  `id` is the bytecode function id (e.g. `"fn:my_handler"`).
   *  Function values are immutable: `cloneValue` is identity. */
  | { kind: "function"; id: string }
  /** A closure: the function that is its body, and the environment holding its
   *  captures. Calling it passes `environment` to the body's first parameter,
   *  which is where a `capture` place reaches its field. The environment is
   *  owned by the closure, so `cloneValue` clones it. */
  | {
      kind: "closure";
      entries: ReadonlyArray<{ body: number; specialization: number | null }>;
      specialization: number | null;
      environment: VmValue;
      managedCaptures?: readonly number[];
    };

export const UNIT: VmValue = { kind: "unit" };

const UTF8_ENCODER = new TextEncoder();

export function compareUtf8(a: string, b: string): number {
  const left = UTF8_ENCODER.encode(a);
  const right = UTF8_ENCODER.encode(b);
  const length = Math.min(left.length, right.length);
  for (let i = 0; i < length; i++) {
    if (left[i]! < right[i]!) return -1;
    if (left[i]! > right[i]!) return 1;
  }
  return left.length < right.length ? -1 : left.length > right.length ? 1 : 0;
}

const I64_LITERAL_DECIMAL = /^(?:0|-?[1-9]\d*)$/;

/** Storing an already-evaluated trivial value only separates the VM's
 * mutable field arrays. It must not invoke an authored Clone a second time. */
export function storeBits(value: VmValue): VmValue {
  if (value.kind === "record")
    return { ...value, fields: value.fields.map(storeBits) };
  if (value.kind === "enum")
    return { ...value, payload: value.payload.map(storeBits) };
  return cloneValue(value);
}

/** A copy can fail after earlier members have acquired owners. Keep
 * those members with the fault until the executor can unwind them. */
export class FailedCopy extends Error {
  readonly partial: VmValue[] = [];
}

/** Publish a collection's copies only once every element has succeeded. After
 * a failure those made so far close in index order. */
export function cloneItems(
  count: number,
  copy: (index: number) => VmValue,
  result: VmValue[] = [],
): VmValue[] {
  return cloneGroup(count, copy, result, (items) => ({
    kind: "vector",
    elementType: "",
    items,
  }));
}

/** As `cloneItems`, for the fields of one value, which close last to first. */
function cloneFields(
  count: number,
  copy: (index: number) => VmValue,
): VmValue[] {
  return cloneGroup(count, copy, [], (fields) => ({
    kind: "record",
    typeId: "",
    fields,
  }));
}

function cloneGroup(
  count: number,
  copy: (index: number) => VmValue,
  result: VmValue[],
  partial: (copies: VmValue[]) => VmValue,
): VmValue[] {
  chargeAllocation(count * ELEMENT_BYTES);
  const start = result.length;
  try {
    for (let index = 0; index < count; index++) result.push(copy(index));
  } catch (error) {
    if (error instanceof FailedCopy)
      error.partial.unshift(partial(start ? result.splice(start) : result));
    throw error;
  }
  return result;
}

/** Copy an indirect enum's nodes from a queue, each node before the nodes it
 * reaches, which keeps the order of authored copies the compiled one. */
function cloneNodes(root: VmEnum): VmValue {
  const pending: NodeCopy[] = [];
  const copied = cloneNode(root, pending);
  try {
    while (pending.length) {
      const { source, target } = pending.pop()!;
      const children: NodeCopy[] = [];
      chargeAllocation(source.payload.length * ELEMENT_BYTES);
      for (const field of source.payload)
        target.payload.push(cloneValue(field, children));
      pending.push(...children.reverse());
    }
  } catch (error) {
    if (error instanceof FailedCopy) error.partial.unshift(copied);
    throw error;
  }
  return copied;
}

type VmEnum = Extract<VmValue, { kind: "enum" }>;
type NodeCopy = { source: VmEnum; target: VmEnum };

function cloneNode(source: VmEnum, nodes: NodeCopy[]): VmValue {
  const target: VmEnum = {
    kind: "enum",
    indirect: true,
    typeId: source.typeId,
    shape: source.shape,
    tag: source.tag,
    payload: [],
  };
  nodes.push({ source, target });
  return target;
}

/** `nodes` collects the indirect enum nodes for the copy in progress. */
export function cloneValue(value: VmValue, nodes?: NodeCopy[]): VmValue {
  switch (value.kind) {
    case "encoding":
      return cloneEncoding(value);
    case "rc":
      if (value.closed) throw new Error("cannot copy a released Rc");
      if (!value.cell || value.cell.dying)
        return { kind: "rc", cell: null, closed: false };
      value.cell.refs += 1;
      return { kind: "rc", cell: value.cell, closed: false };
    case "weak":
      if (value.closed) throw new Error("cannot copy a released Weak");
      value.cell.weak += 1;
      return { kind: "weak", cell: value.cell, closed: false };
    case "start_keys":
      throw new Error("refused start keys cannot be copied");
    case "children":
      return value;
    case "host_resource":
      throw new Error("a filesystem owner cannot be copied");
    case "deque":
      if (value.resource != null)
        throw new Error("an owning deque cannot be copied");
      return value;
    case "semaphore":
      // The opaque ABI pointer is copied for calls borrowing the enclosing
      // affine Semaphore. Only its explicit clone operation creates an owner.
      return value;
    case "timer":
      throw new Error("a timer cancellation handle cannot be copied");
    case "unit":
      return UNIT;
    case "i64":
    case "actor": // Immutable handle. Its identity keeps the terminal outcome reachable.
      return value;
    case "bool":
    case "f64":
    case "supervisor":
    case "monitor":
    case "reply":
    case "channel":
    case "generator":
    case "task":
    case "stream":
    case "sink":
    case "duplex":
    case "function": // function values are immutable — identity clone
      return { ...value };
    case "string":
      return value.clone();
    case "regex":
      // Opaque handle bits are copied here. The resource's clone method
      // requests an independent handle through the regex bridge.
      return value;
    case "record":
      if (value.cloneImpl) return value.cloneImpl(value);
      return {
        kind: "record",
        typeId: value.typeId,
        shape: value.shape,
        managedCaptures: value.managedCaptures,
        delivery: value.delivery,
        fields: cloneFields(value.fields.length, (i) =>
          cloneValue(value.fields[i]!, nodes),
        ),
      };
    case "enum":
      if (value.cloneImpl) return value.cloneImpl(value);
      if (value.indirect)
        return nodes ? cloneNode(value, nodes) : cloneNodes(value);
      return {
        kind: "enum",
        typeId: value.typeId,
        shape: value.shape,
        tag: value.tag,
        payload: cloneFields(value.payload.length, (i) =>
          cloneValue(value.payload[i]!, nodes),
        ),
      };
    case "vector":
      return cloneVector(value);
    case "dyn":
      if (value.closed) throw new Error("cannot copy a released trait object");
      if (!value.storage.shared)
        throw new Error("copying a trait object requires dyn (Trait + Clone)");
      retain(value.storage);
      return { ...value };
    case "closure":
      return {
        kind: "closure",
        entries: value.entries,
        specialization: value.specialization,
        environment: cloneValue(value.environment),
        managedCaptures: value.managedCaptures,
      };
    case "map":
      if (value.closed) throw new Error("cannot copy a released map");
      retain(value.storage);
      value.storage.observation?.counters.collectionRetained();
      return { kind: "map", storage: value.storage };
  }
}

/** A partially drained backing retains its full capacity. */
export function vectorLength(value: VmVector): number {
  return value.viewLength ?? value.storage?.length ?? value.items.length;
}

export function vectorElement(
  value: VmVector,
  index: number,
): VmValue | undefined {
  if (index < 0 || index >= vectorLength(value)) return undefined;
  const base =
    value.viewLength !== undefined
      ? (value.viewStart ?? 0)
      : (value.storage?.front ?? 0);
  return value.items[base + index];
}

/** Materialize a view only for operations that already traverse its elements. */
export function vectorItems(value: VmVector): VmValue[] {
  if (value.viewLength !== undefined) {
    const base = value.viewStart ?? 0;
    return value.items.slice(base, base + value.viewLength);
  }
  const { front = 0, length } = value.storage ?? {};
  return length === undefined
    ? value.items
    : value.items.slice(front, front + length);
}

export function vectorStorage(value: VmVector): VectorStorage {
  if (value.closed) throw new Error("cannot read a released vector");
  return (value.storage ??= {
    items: value.items,
    capacity: value.items.length,
    owners: 1,
    bytes: false,
  });
}

// Byte vectors own their element slots. Their 256 possible integer values
// are immutable, so a large read need not allocate one object per byte.
const BYTE_VALUES = Array.from({ length: 256 }, (_, byte) =>
  Object.freeze({ kind: "i64" as const, value: BigInt(byte) }),
);

export function bytesValue(
  bytes: ArrayLike<number>,
  precharged = false,
): VmVector {
  if (!precharged) chargeAllocation(bytes.length * SLOT_BYTES);
  return ownedBytes(
    Array.from(bytes, (byte) => {
      if (!Number.isInteger(byte) || byte < 0 || byte > 255)
        throw new Error("invalid byte value");
      return BYTE_VALUES[byte]!;
    }),
  );
}

export function byteVectorValue(
  items: VmValue[],
  precharged = false,
): VmVector {
  if (!precharged) chargeAllocation(items.length * SLOT_BYTES);
  return ownedBytes(items);
}

function ownedBytes(items: VmValue[]): VmVector {
  return {
    kind: "vector",
    elementType: "u8",
    items,
    storage: {
      items,
      capacity: items.length ? Math.max(items.length, 16) : 0,
      owners: 1,
      bytes: true,
    },
    offset: 0,
  };
}

function cloneVector(value: VmVector): VmVector {
  const storage = vectorStorage(value);
  retain(storage);
  storage.observation?.counters.collectionRetained();
  return {
    kind: "vector",
    elementType: value.elementType,
    items: value.items,
    offset: value.offset,
    viewStart: value.viewStart,
    viewLength: value.viewLength,
    storage,
  };
}

export function sliceByteVector(
  value: VmVector,
  start: number,
  end: number,
): VmVector {
  const storage = vectorStorage(value);
  if (!storage.bytes) throw new Error("bytes slice has no bytes storage");
  if (start === end) return byteVectorValue([]);
  chargeAllocation(ELEMENT_BYTES);
  retain(storage);
  const prevStart = value.viewLength !== undefined ? (value.viewStart ?? 0) : 0;
  return {
    kind: "vector",
    elementType: value.elementType,
    items: value.items,
    storage,
    offset: (value.offset ?? 0) + start,
    viewStart: prevStart + start,
    viewLength: end - start,
  };
}

/** Establish uniqueness before any mutation, preserving native capacity rules. */
/** Copy elements of `source` while the backing they go into counts against
 * its heap. */
export function cloneIntoBacking<R>(
  source: VmVector,
  capacity: number,
  copy: () => R,
): R {
  const release = source.reserveBacking?.(capacity);
  try {
    return copy();
  } finally {
    release?.();
  }
}

export function mutableVector(
  value: VmVector,
  needed = vectorLength(value),
  appended?: readonly VmValue[],
): VmVector {
  let storage = vectorStorage(value);
  let capacity = storage.capacity;
  const detached = storage.owners !== 1;
  if (detached && storage.bytes) capacity = Math.max(vectorLength(value), 16);
  if (needed > capacity) {
    if (storage.bytes)
      capacity = Math.max(Math.min(capacity * 2, 0xffffffff), needed, 16);
    else {
      capacity = capacity || 4;
      while (capacity < needed) capacity *= 2;
    }
  }
  if (
    !Number.isSafeInteger(capacity) ||
    (storage.bytes && capacity > 0xffffffff)
  )
    throw new Error("vector capacity overflow");
  if (capacity > storage.capacity)
    chargeAllocation((capacity - storage.capacity) * SLOT_BYTES);
  const changed = detached || capacity !== storage.capacity;
  if (changed || appended?.length)
    value.prepareMutation?.(capacity, detached, appended);
  if (detached) {
    const items = cloneIntoBacking(value, capacity, () =>
      cloneItems(vectorLength(value), (i) =>
        cloneValue(vectorElement(value, i)!),
      ),
    );
    storage.owners--;
    const { observation } = storage;
    observation?.counters.collectionDetached(items.length, observation.width);
    storage = { bytes: storage.bytes, items, capacity, owners: 1, observation };
    value.storage = storage;
    value.items = items;
    value.offset = 0;
    value.viewStart = undefined;
    value.viewLength = undefined;
  } else if (value.viewLength !== undefined) {
    value.items = vectorItems(value);
    storage.items = value.items;
    value.viewStart = undefined;
    value.viewLength = undefined;
  } else if (storage.length !== undefined) {
    // Reclaim a consumed prefix without changing storage identity.
    if ((storage.front ?? 0) === 0) value.items.length = storage.length;
    else value.items = vectorItems(value);
    storage.items = value.items;
    storage.front = 0;
    storage.length = undefined;
  }
  if (capacity !== storage.capacity) {
    storage.capacity = capacity;
    value.offset = 0;
  } else if (storage.bytes && (value.offset ?? 0) + needed > capacity) {
    value.offset = 0;
  }
  storage.retained = undefined;
  if (changed) value.storageChanged?.();
  return value;
}

/** Slot writes and end removals can leave a consumed prefix in place.
 * Compacting it on a swap would make a newly unique cursor quadratic. */
export function writableVectorSlots(value: VmVector): VectorStorage {
  const storage = vectorStorage(value);
  if (storage.owners !== 1) return vectorStorage(mutableVector(value));
  storage.retained = undefined;
  return storage;
}

/** Move a normal Vec end in constant time, retaining its allocation identity. */
export function takeVectorEnd(value: VmVector, back: boolean): VmValue {
  const storage = vectorStorage(value);
  const length = vectorLength(value);
  if (length === 0) throw new Error("cannot take an empty vector end");
  if (storage.bytes) {
    mutableVector(value);
    return (back ? value.items.pop() : value.items.shift())!;
  }
  // Shared iterators use Index. An actual remove/pop is a
  // write, so transfer its element only from the unique backing.
  const writable = writableVectorSlots(value);
  const start = writable.front ?? 0;
  const index = start + (back ? length - 1 : 0);
  const item = value.items[index]!;
  value.items[index] = UNIT;
  writable.front = start + (back ? 0 : 1);
  writable.length = length - 1;
  return item;
}

/** Consume one handle; only its remaining live elements need destruction. */
export function releaseVector(value: VmVector): VmValue[] {
  if (value.closed) return [];
  const storage = vectorStorage(value);
  const items =
    --storage.owners === 0
      ? storage.bytes
        ? storage.items
        : vectorItems(value)
      : [];
  value.closed = true;
  return items;
}

/** Return only elements that this owner must release. A snapshot keeps
 * the old allocation and every element when a shared vector is cleared. */
export function clearVector(value: VmVector): VmValue[] {
  const storage = vectorStorage(value);
  if (storage.owners === 1) return mutableVector(value).items.splice(0);
  storage.owners--;
  value.items = [];
  const { observation } = storage;
  observation?.counters.collectionDetached();
  value.storage = {
    items: value.items,
    bytes: false,
    capacity: 0,
    owners: 1,
    observation,
  };
  value.storageChanged?.();
  return [];
}

export function clearByteVector(value: VmVector): VmVector {
  const storage = vectorStorage(value);
  storage.owners--;
  const empty = byteVectorValue([]);
  value.items = empty.items;
  value.storage = empty.storage;
  value.offset = 0;
  value.viewStart = undefined;
  value.viewLength = undefined;
  return value;
}

export function valueFromLiteral(value: JsonValue): VmValue {
  const taggedI64 = taggedI64Literal(value);
  if (taggedI64 !== null) {
    return { kind: "i64", value: taggedI64 };
  }
  if (value === null) {
    return UNIT;
  }
  switch (typeof value) {
    case "boolean":
      return { kind: "bool", value };
    case "number":
      return Number.isInteger(value)
        ? { kind: "i64", value: BigInt(value) }
        : { kind: "f64", value };
    case "string":
      return stringValue(value);
    default:
      return stringValue(canonicalJson(value));
  }
}

function taggedI64Literal(value: JsonValue): bigint | null {
  if (value === null || Array.isArray(value) || typeof value !== "object") {
    return null;
  }
  if (
    Object.keys(value).length !== 2 ||
    value.kind !== "i64" ||
    typeof value.value !== "string" ||
    !I64_LITERAL_DECIMAL.test(value.value)
  ) {
    return null;
  }
  const parsed = BigInt(value.value);
  return BigInt.asIntN(64, parsed) === parsed ? parsed : null;
}

/// Render a float as Hew displays it, the same rule as the native runtime's
/// `render_f64`: six significant digits, rounded to nearest with ties to even
/// on the exact binary value, trailing zeros and a trailing point dropped, and
/// exponent form (`e+NN`/`e-NN`, at least two exponent digits) when the
/// rounded exponent is below -4 or at least 6. Every NaN is `nan`.
export function renderF64(value: number): string {
  if (Number.isNaN(value)) return "nan";
  const sign = value < 0 || Object.is(value, -0) ? "-" : "";
  const magnitude = Math.abs(value);
  if (magnitude === Infinity) return `${sign}inf`;
  if (magnitude === 0) return `${sign}0`;

  const { digits: rounded, exponent } = sixSignificantDigits(magnitude);
  const digits = rounded.replace(/0+$/, "") || "0";
  let text: string;
  if (exponent >= -4 && exponent < 6) {
    const whole = exponent + 1;
    if (whole <= 0) {
      text = `0.${"0".repeat(-whole)}${digits}`;
    } else if (digits.length <= whole) {
      text = digits + "0".repeat(whole - digits.length);
    } else {
      text = `${digits.slice(0, whole)}.${digits.slice(whole)}`;
    }
  } else {
    const mantissa =
      digits.length > 1 ? `${digits[0]}.${digits.slice(1)}` : digits;
    const exponentDigits = String(Math.abs(exponent)).padStart(2, "0");
    text = `${mantissa}e${exponent < 0 ? "-" : "+"}${exponentDigits}`;
  }
  return sign + text;
}

/// The six significant decimal digits of a positive finite `magnitude` and the
/// decimal exponent of the first, rounded to nearest with ties to even.
/// `toExponential` rounds correctly except that it breaks an exact tie upward,
/// so an exact tie whose sixth digit is even keeps the truncated digits.
function sixSignificantDigits(magnitude: number): {
  digits: string;
  exponent: number;
} {
  const seven = splitExponential(magnitude.toExponential(6));
  if (
    seven.digits[6] === "5" &&
    Number(seven.digits[5]) % 2 === 0 &&
    isExactDecimal(magnitude, BigInt(seven.digits), seven.exponent - 6)
  ) {
    return { digits: seven.digits.slice(0, 6), exponent: seven.exponent };
  }
  return splitExponential(magnitude.toExponential(5));
}

function splitExponential(text: string): { digits: string; exponent: number } {
  const [mantissa, exponent] = text.split("e");
  return { digits: mantissa.replace(".", ""), exponent: Number(exponent) };
}

/// Whether the double `magnitude` equals `digits × 10^exponent` exactly.
function isExactDecimal(
  magnitude: number,
  digits: bigint,
  exponent: number,
): boolean {
  const view = new DataView(new ArrayBuffer(8));
  view.setFloat64(0, magnitude);
  const bits = view.getBigUint64(0);
  const biased = Number((bits >> 52n) & 0x7ffn);
  let significand = bits & ((1n << 52n) - 1n);
  let binaryExponent = -1074;
  if (biased !== 0) {
    significand |= 1n << 52n;
    binaryExponent = biased - 1075;
  }
  // significand × 2^binaryExponent = digits × 10^exponent, scaled to integers.
  let left = significand;
  let right = digits;
  if (binaryExponent >= 0) left <<= BigInt(binaryExponent);
  else right <<= BigInt(-binaryExponent);
  if (exponent >= 0) right *= 10n ** BigInt(exponent);
  else left *= 10n ** BigInt(-exponent);
  return left === right;
}

export function renderStdout(value: VmValue): string {
  switch (value.kind) {
    case "deque":
      return "Deque";
    case "semaphore":
      return "Semaphore";
    case "encoding":
      return JSON.stringify(value.value);
    case "host_resource":
      return "FilesystemOwner";
    case "timer":
      return "Timer";
    case "unit":
      return "()";
    case "bool":
      return value.value ? "true" : "false";
    case "i64":
      return value.value.toString();
    case "f64":
      return renderF64(value.value);
    case "string":
      return value.value;
    case "children":
      return `${value.owner}:children:${value.declaration}`;
    case "start_keys":
      return "StartKeys";
    case "actor":
    case "supervisor":
    case "monitor":
    case "reply":
      return value.id;
    case "channel":
      return value.id;
    case "generator":
    case "task":
      return value.id;
    case "stream":
    case "sink":
    case "duplex":
      return value.channelId;
    case "regex":
      return value.source;
    case "record":
      return canonicalJson({
        type: value.typeId,
        fields: value.fields.map((field) => toJsonValue(field)),
      });
    case "enum":
      return canonicalJson({
        type: value.typeId,
        tag: value.tag,
        payload: value.payload.map((field) => toJsonValue(field)),
      });
    case "vector":
      return canonicalJson(vectorItems(value).map((item) => toJsonValue(item)));
    case "rc":
      return "Rc";
    case "weak":
      return "Weak";
    case "map":
      return canonicalJson(mapEntriesJson(value));
    case "dyn":
      return renderStdout(value.storage.value);
    case "function":
      return value.id;
    case "closure":
      return `closure:${value.entries.find((entry) => entry.specialization === value.specialization)?.body ?? "generic"}`;
  }
}

/// Levels of a value that a trace event shows. A program may nest values far
/// deeper than JSON readers, or this recursion, can follow.
const TRACED_LEVELS = 64;

export function toJsonValue(
  value: VmValue,
  levels: number = TRACED_LEVELS,
): JsonValue {
  if (levels === 0) return "...";
  const inner = (item: VmValue) => toJsonValue(item, levels - 1);
  switch (value.kind) {
    case "deque":
      return "Deque";
    case "semaphore":
      return "Semaphore";
    case "encoding":
      return value.value;
    case "host_resource":
      return "FilesystemOwner";
    case "timer":
      return "Timer";
    case "unit":
      return null;
    case "bool":
    case "f64":
    case "string":
      return value.value;
    case "i64":
      return i64ToJsonValue(value.value);
    case "children":
      return `${value.owner}:children:${value.declaration}`;
    case "start_keys":
      return "StartKeys";
    case "actor":
    case "supervisor":
    case "monitor":
    case "reply":
      return value.id;
    case "channel":
      return value.id;
    case "generator":
    case "task":
      return value.id;
    case "stream":
    case "sink":
    case "duplex":
      return value.channelId;
    case "regex":
      return value.source;
    case "record":
      return { type: value.typeId, fields: value.fields.map(inner) };
    case "enum":
      return {
        type: value.typeId,
        tag: value.tag,
        payload: value.payload.map(inner),
      };
    case "vector":
      return vectorItems(value).map(inner);
    case "rc":
      return "Rc";
    case "weak":
      return "Weak";
    case "map":
      return mapEntriesJson(value, levels - 1);
    case "dyn":
      return inner(value.storage.value);
    case "function":
      return value.id;
    case "closure":
      return `closure:${value.entries.find((entry) => entry.specialization === value.specialization)?.body ?? "generic"}`;
  }
}

/// A map renders as its entries in slot order, each a `[key, value]` pair.
export function mapEntriesJson(
  value: Extract<VmValue, { kind: "map" }>,
  levels: number = Infinity,
): JsonValue {
  return [...occupiedSlots(value.storage)].map((entry) => [
    toJsonValue(entry.key, levels),
    toJsonValue(entry.value, levels),
  ]);
}

export function canonicalJson(value: JsonValue): string {
  if (value === null || typeof value !== "object") {
    return JSON.stringify(value);
  }
  if (Array.isArray(value)) {
    return `[${value.map(canonicalJson).join(",")}]`;
  }
  const entries = Object.entries(value).sort(([left], [right]) =>
    left.localeCompare(right),
  );
  return `{${entries.map(([key, item]) => `${JSON.stringify(key)}:${canonicalJson(item)}`).join(",")}}`;
}

export function i64ToJsonValue(value: bigint): JsonValue {
  if (
    value >= BigInt(Number.MIN_SAFE_INTEGER) &&
    value <= BigInt(Number.MAX_SAFE_INTEGER)
  ) {
    return Number(value);
  }
  return value.toString();
}

export function i64ComparableJson(value: bigint): JsonValue {
  return { kind: "i64", value: i64ToJsonValue(value) };
}
