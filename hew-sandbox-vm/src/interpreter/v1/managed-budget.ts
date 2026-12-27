import {
  dynamicValue,
  type VmDyn,
  vectorElement,
  type VmMap,
  type MapStorage,
  type CollectionStorage,
  vectorLength,
  vectorStorage,
  type VmValue,
} from "../values.js";
import type { ManagedType, VariantShape } from "./package.js";
import { cloneEncoding } from "./encoding-storage.js";
import { CLEANUP_RESERVE_BYTES } from "./failure-limits.generated.js";

const U64_MAX = 0xffffffffffffffffn;
export class HeapExceeded extends Error {
  constructor() {
    super("actor heap limit exceeded");
  }
}

type Allocations = Map<object, bigint>;
type StorageVisitor = (
  identity: object,
  bytes: bigint,
  parent: object | undefined,
) => boolean;
export interface ManagedRoot {
  value: VmValue;
  type: number;
  slots?: boolean;
  identity?: object;
}
export interface ManagedBacking {
  identity: object;
  bytes: bigint;
  children?: readonly ManagedBacking[];
}
export interface ManagedProjection {
  identity: object;
  bytes: bigint;
  children: readonly ManagedRoot[];
  backings?: readonly ManagedBacking[];
}
export interface ManagedLease {
  readonly roots?: readonly ManagedRoot[];
  release(): void;
}

/** Compiler-authored widths and children describe payloads; VM backings supply
 * identity and capacity. No host-object or allocator size enters this graph. */
export class ManagedLayouts {
  // Observe only committed guest storage, never the speculative copies used
  // for admission checks. Weak keys cannot keep a finished actor alive.
  private seen?: WeakMap<object, bigint>;
  private allocated = 0n;

  private counters?: import("./observe.js").RuntimeObservation;

  enableCounters(counters?: import("./observe.js").RuntimeObservation): void {
    this.counters = counters;
    this.seen = new WeakMap();
  }

  private account(identity: object, bytes: bigint): void {
    const before = this.seen!.get(identity) ?? 0n;
    if (bytes > before) this.allocated += bytes - before;
    this.seen!.set(identity, bytes);
  }

  // Stop at each backing. Its children arrive as separate values, and a
  // capacity change must not traverse the entire collection on every push.
  produced(root: ManagedRoot): void {
    if (!this.seen) return;
    this.collectGuest(root, new Map(), (identity, bytes) => {
      this.account(identity, bytes);
      return false;
    });
  }

  private readonly types = new WeakMap<object, number>();
  private readonly retired = new WeakSet<object>();
  private readonly adoption = new Map<number, boolean>();
  private readonly sealedTypes = new Set<number>();

  constructor(
    readonly rows: readonly ManagedType[],
    private readonly retained?: (
      value: VmValue,
      type: number,
    ) => ManagedProjection,
    variants: readonly VariantShape[] = [],
  ) {
    // Full identifies the opaque StartKeys type. Stopping wraps the same
    // type in an ordinary Option, which adoption traverses recursively.
    for (const row of rows) {
      if (row.kind !== "variant") continue;
      const tag = variants[row.shape]?.runtime_tags?.StartErrorFull;
      if (tag == null) continue;
      const type = row.cases[tag]?.[0];
      if (type != null) this.sealedTypes.add(type);
    }
  }

  row(type: number): ManagedType {
    const row = this.rows[type];
    if (!row) throw new Error(`managed type ${type} is absent`);
    return row;
  }

  stamp(value: VmValue, type: number): void {
    this.types.set(value, type);
    const row = this.row(type);
    if (
      row.kind === "callable" &&
      row.captures &&
      (value.kind === "closure" || value.kind === "record")
    )
      value.managedCaptures = row.captures;
    if (row.kind === "dynamic" && value.kind === "dyn")
      value.storage.managedPayload ??= this.types.get(value.storage.value);
    if (value.kind === "vector" && row.kind === "bytes")
      (value.storage ?? vectorStorage(value)).bytes = true;
  }

  private leaf(type: number): boolean {
    const row = this.row(type);
    return row.kind === "scalar" || row.kind === "handle";
  }

  width(type: number, capacity: number | bigint = 1): bigint {
    return checked(BigInt(this.row(type).slot_bytes) * BigInt(capacity));
  }

  /** Propagate nested compiler descriptors before an unbounded value is copied
   * or suspended. Unknown foreign payloads need no quota graph here; acquiring
   * the same value into a bounded owner still requires its real visitor. */
  stampGraph(root: ManagedRoot): void {
    this.collectGuest(root, new Map());
  }

  // Opaque resources belong to the host. Include the guest storage they
  // reference only when the provider describes it to the VM.
  private collectGuest(
    root: ManagedRoot,
    allocations: Allocations,
    visitor?: StorageVisitor,
  ): void {
    this.collect(
      root,
      allocations,
      undefined,
      undefined,
      undefined,
      (value, type) => {
        const row = this.row(type);
        if (row.kind === "provider" && row.provider === "opaque")
          return { identity: value, bytes: 0n, children: [] };
        if (!this.retained)
          throw new Error("managed provider has no retained-value visitor");
        return this.retained(value, type);
      },
      visitor,
    );
  }

  needsAdoption(type: number): boolean {
    const cached = this.adoption.get(type);
    if (cached != null) return cached;
    const active = new Set<number>();
    const contains = (type: number): boolean => {
      if (active.has(type)) return false;
      active.add(type);
      const row = this.row(type);
      switch (row.kind) {
        case "handle":
          return this.sealedTypes.has(type);
        case "generator":
        case "actor_call":
        case "dynamic":
          return true;
        case "provider":
          return ["task", "stream", "sink"].includes(row.provider);
        case "callable":
          return row.captures == null || row.captures.some(contains);
        case "aggregate":
          return row.fields.some(contains);
        case "variant":
          return row.cases.some((fields) => fields.some(contains));
        case "shared":
          return !row.weak;
        case "map":
          return contains(row.key) || contains(row.value);
        case "array":
        case "vector":
        case "slice":
        case "set":
          return contains(row.element);
        default:
          return false;
      }
    };
    const result = contains(type);
    this.adoption.set(type, result);
    return result;
  }

  retire(value: VmValue): void {
    this.retired.add(value);
  }

  layoutOf(value: VmValue): ManagedType | undefined {
    const type = this.types.get(value);
    return type === undefined ? undefined : this.row(type);
  }

  type(value: VmValue): number {
    const type = this.types.get(value);
    if (type == null)
      throw new Error("managed payload has no compiler descriptor");
    return type;
  }

  /** Describe native copy allocations without retaining or changing inputs. */
  copy(value: VmValue, type: number): VmValue {
    const row = this.row(type);
    this.stamp(value, type);
    // An authored clone can construct a different graph. Its instructions
    // account for their own allocations when the copy actually runs.
    if (row.clone_impl != null) return value;
    switch (row.kind) {
      case "scalar":
      case "handle":
      case "string":
      case "bytes":
      case "shared":
        return value;
      case "array":
      case "vector":
      case "slice":
        if (value.kind !== "vector")
          throw new Error("managed copy has no sequence");
        return value;
      case "aggregate":
        if (value.kind !== "record")
          throw new Error("managed copy has no fields");
        return {
          ...value,
          fields: value.fields.map((item, index) =>
            this.copy(item, row.fields[index]!),
          ),
        };
      case "variant":
        if (value.kind !== "enum")
          throw new Error("managed copy has no variant");
        return {
          ...value,
          payload: value.payload.map((item, index) =>
            this.copy(item, row.cases[value.tag]![index]!),
          ),
        };
      case "callable": {
        if (value.kind === "function") return value;
        const environment =
          value.kind === "record"
            ? value
            : value.kind === "closure" && value.environment.kind === "record"
              ? value.environment
              : null;
        if (
          !environment ||
          (value.kind !== "closure" && value.kind !== "record")
        )
          throw new Error("managed copy has no captures");
        const captures = row.captures ?? value.managedCaptures;
        if (!captures)
          throw new Error("callable has no concrete capture descriptor");
        const copied = {
          ...environment,
          fields: environment.fields.map((item, index) =>
            this.copy(item, captures[index]!),
          ),
        };
        const result: VmValue =
          value.kind === "record" ? copied : { ...value, environment: copied };
        if (result.kind === "closure" || result.kind === "record")
          result.managedCaptures = captures;
        return result;
      }
      case "map":
      case "set":
        if (value.kind !== "map") throw new Error("managed copy has no map");
        return value;
      case "dynamic":
        if (value.kind !== "dyn") throw new Error("managed copy has no box");
        if (!value.storage.shared)
          throw new Error("a plain trait object cannot be copied");
        return value;
      case "generator":
        throw new Error("a generator cannot be copied");
      case "actor_call":
        return value;
      case "provider":
        if (
          row.provider === "json" ||
          row.provider === "yaml" ||
          row.provider === "toml"
        ) {
          if (value.kind !== "encoding")
            throw new Error("managed encoding has no tree");
          return cloneEncoding(value, true);
        }
        if (row.provider === "task" || row.provider === "sink") return value;
        throw new HeapExceeded();
    }
  }

  /** Preview a fresh box and its concrete clone without retaining anything. */
  detachedDynamic(value: VmDyn): ManagedRoot {
    const { storage } = value;
    const payload = storage.managedPayload ?? this.type(storage.value);
    return {
      value: dynamicValue(
        value.vtable,
        storage.shared,
        this.copy(storage.value, payload),
        payload,
      ),
      type: this.type(value),
    };
  }

  measure(roots: Iterable<ManagedRoot>): {
    live: bigint;
    allocated: bigint;
    freed: bigint;
  } {
    const allocations: Allocations = new Map();
    for (const root of roots) this.collectGuest(root, allocations);
    const live = total(allocations);
    // The same reachability cut defines both live storage and releases.
    // A backing carried through a move or shared by two roots is still one
    // allocation. Include nested host projections first exposed by this cut.
    if (this.seen) {
      for (const [identity, bytes] of allocations)
        this.account(identity, bytes);
      this.seen = new WeakMap(allocations);
    }
    return { live, allocated: this.allocated, freed: this.allocated - live };
  }

  collect(
    root: ManagedRoot,
    allocations: Allocations,
    substitution?: { before: VmValue; after: VmValue; retired?: VmValue },
    stringGrowth?: { value: VmValue; identity: object; capacity: number },
    retained?: (value: VmValue, type: number) => void,
    providerGraph = this.retained,
    storageVisitor?: StorageVisitor,
    descendExistingProvider = false,
  ): void {
    // A recursive type can pass through arbitrarily many heap backings.
    // Keep the parent edge with each pending visit instead of using the JS stack.
    const pending: Array<{ identity: object; children: () => void }> = [];
    let parent: object | undefined;
    let recording: Allocations | undefined;
    const allocation = (
      identity: object,
      bytes: bigint,
      children?: () => void,
    ): void => {
      checked(bytes);
      recording?.set(identity, bytes);
      if (storageVisitor) {
        if (!storageVisitor(identity, bytes, parent)) return;
      } else {
        const prior = allocations.get(identity);
        if (prior != null && prior !== bytes)
          throw new Error("managed storage has conflicting widths");
        if (prior != null) return;
        allocations.set(identity, bytes);
      }
      if (children) pending.push({ identity, children });
    };
    // Transfer admission, commitment and sender release can all describe
    // the same immutable slots. Replay their distinct payload identities
    // without reading the elements or changing reference counts.
    const slots = (
      storage: CollectionStorage,
      children: number[],
      scan: () => void,
    ) => {
      if (storageVisitor && children.every((child) => this.leaf(child))) return;
      if (
        substitution ||
        stringGrowth ||
        storage.owners <= 1 ||
        !children.every(
          (child) =>
            this.leaf(child) ||
            ["string", "bytes"].includes(this.row(child).kind),
        )
      ) {
        scan();
        return;
      }
      if (storage.retained) {
        for (const [identity, bytes] of storage.retained)
          allocation(identity, bytes);
        return;
      }
      recording = new Map();
      scan();
      storage.retained = recording;
      recording = undefined;
    };
    const visit = (value: VmValue, type: number): void => {
      if (substitution?.before === value) value = substitution.after;
      else if (substitution?.retired === value) return;
      if (this.retired.has(value)) return;
      if (value.kind === "unit") return;
      this.stamp(value, type);
      const row = this.row(type);
      switch (row.kind) {
        case "scalar":
          return;
        case "handle":
          if (value.kind === "start_keys") {
            const width = value.types.reduce(
              (bytes, child) => checked(bytes + this.width(child)),
              0n,
            );
            allocation(value, width, () =>
              value.types.forEach((child, index) =>
                visit(value.keys[index]!, child),
              ),
            );
          }
          return;
        case "string": {
          if (value.kind !== "string")
            throw new Error("managed string has no UTF-8 backing");
          if (stringGrowth?.value === value) {
            allocation(stringGrowth.identity, BigInt(stringGrowth.capacity));
            return;
          }
          const storage = value.managedStorage();
          if (storage.capacity)
            allocation(storage.identity, BigInt(storage.capacity));
          return;
        }
        case "bytes": {
          if (value.kind !== "vector")
            throw new Error("managed bytes have no backing");
          const storage = value.storage ?? vectorStorage(value);
          if (storage.capacity) allocation(storage, BigInt(storage.capacity));
          return;
        }
        case "vector":
        case "array":
        case "slice": {
          if (value.kind !== "vector")
            throw new Error("managed sequence has no backing");
          const storage = value.storage ?? vectorStorage(value);
          if (
            this.counters &&
            !storage.bytes &&
            !storage.observation &&
            row.kind === "vector"
          )
            storage.observation = {
              counters: this.counters,
              width: this.width(row.element),
            };
          if (storage.capacity)
            allocation(storage, this.width(row.element, storage.capacity), () =>
              slots(storage, [row.element], () => {
                for (let index = 0; index < vectorLength(value); index++)
                  visit(vectorElement(value, index)!, row.element);
              }),
            );
          return;
        }
        case "aggregate":
          if (value.kind !== "record")
            throw new Error("managed aggregate has no fields");
          row.fields.forEach((child, index) =>
            visit(value.fields[index]!, child),
          );
          return;
        case "variant":
          if (value.kind !== "enum")
            throw new Error("managed variant has no payload");
          const payload = () =>
            row.cases[value.tag]!.forEach((child, index) =>
              visit(value.payload[index]!, child),
            );
          if (row.indirect)
            allocation(value, BigInt(row.payload_bytes), payload);
          else payload();
          return;
        case "map":
        case "set": {
          if (value.kind !== "map")
            throw new Error("managed map has no backing");
          const { capacity } = value.storage;
          const key = row.kind === "map" ? row.key : row.element;
          const slot =
            this.width(key) + (row.kind === "map" ? this.width(row.value) : 0n);
          if (this.counters && !value.storage.observation)
            value.storage.observation = {
              counters: this.counters,
              width: slot,
            };
          if (capacity)
            allocation(value.storage, checked(slot * BigInt(capacity)), () =>
              slots(
                value.storage,
                row.kind === "map" ? [key, row.value] : [key],
                () => {
                  for (const entry of value.storage.entries.values()) {
                    visit(entry.key, key);
                    if (row.kind === "map") visit(entry.value, row.value);
                  }
                },
              ),
            );
          return;
        }
        case "callable": {
          if (value.kind === "function") return;
          const environment =
            value.kind === "record"
              ? value
              : value.kind === "closure" && value.environment.kind === "record"
                ? value.environment
                : null;
          if (
            !environment ||
            (value.kind !== "closure" && value.kind !== "record")
          )
            throw new Error("managed callable has no capture environment");
          if (this.retired.has(environment)) return;
          const fields = environment.fields;
          const captures = row.captures ?? value.managedCaptures;
          if (!captures)
            throw new Error("callable has no concrete capture descriptor");
          const width = captures.reduce(
            (total, type) => checked(total + this.width(type)),
            0n,
          );
          allocation(environment, width, () =>
            captures.forEach((type, index) => visit(fields[index]!, type)),
          );
          return;
        }
        case "shared": {
          if (value.kind !== "rc" && value.kind !== "weak")
            throw new Error("managed shared value has no cell");
          if (value.closed || !value.cell || row.weak) return;
          retained?.(value, type);
          allocation(value.cell, this.width(row.payload), () =>
            visit(value.cell!.value, row.payload),
          );
          return;
        }
        case "dynamic": {
          if (value.kind !== "dyn")
            throw new Error("managed dynamic value has no box");
          const { storage } = value;
          const payload =
            storage.managedPayload ?? this.types.get(storage.value);
          if (payload == null)
            throw new Error(
              "managed dynamic payload has no compiler descriptor",
            );
          allocation(storage, this.width(payload), () =>
            visit(storage.value, payload),
          );
          return;
        }
        case "generator":
        case "actor_call":
        case "provider": {
          retained?.(value, type);
          if (!providerGraph)
            throw new Error("managed provider has no retained-value visitor");
          const graph = providerGraph(value, type);
          const visitBacking = (backing: ManagedBacking): void => {
            allocation(backing.identity, backing.bytes, () => {
              if (backing.children) {
                for (const child of backing.children) visitBacking(child);
              }
            });
          };
          const visitBackings = (): void => {
            if (graph.backings) {
              for (const backing of graph.backings) visitBacking(backing);
            }
          };
          const hadIdentity =
            !storageVisitor && allocations.has(graph.identity);
          allocation(graph.identity, graph.bytes, () => {
            visitBackings();
            for (const child of graph.children) {
              if (child.slots)
                allocation(
                  child.identity ?? child,
                  this.width(child.type),
                  () => visit(child.value, child.type),
                );
              else visit(child.value, child.type);
            }
          });
          if (descendExistingProvider && hadIdentity) visitBackings();
          return;
        }
      }
    };
    if (root.slots)
      allocation(root.identity ?? root, this.width(root.type), () =>
        visit(root.value, root.type),
      );
    else visit(root.value, root.type);
    while (pending.length) {
      const next = pending.pop()!;
      parent = next.identity;
      next.children();
    }
  }
}

interface RetainedStorage {
  bytes: bigint;
  children: Set<object>;
}

/** One incarnation owns backing edges. Retaining an existing backing does not
 * revisit its payload; its children belong to that backing until its final
 * local retention ends. Mutable/provider publication invalidates those edges
 * and reconciles them through the same typed visitor before acquisition. */
export class ManagedBudget {
  private readonly roots = new Set<ManagedRoot>();
  private nodes = new Map<object, RetainedStorage>();
  private edges = new Map<ManagedRoot, Set<object>>();
  private retainedBytes = 0n;
  private dirty = false;
  /** Fault origins whose cleanup has not settled; each opened the window. */
  private readonly cleanupFaults = new Set<object>();
  private terminalCleanup = false;
  private cleanupEnded = false;

  constructor(
    readonly layouts: ManagedLayouts,
    readonly limit: bigint,
    private readonly acquired?: (root: ManagedRoot) => void,
  ) {}

  allocations(
    extra: readonly ManagedRoot[] = [],
    substitution?: { before: VmValue; after: VmValue; retired?: VmValue },
    stringGrowth?: { value: VmValue; identity: object; capacity: number },
  ): Allocations {
    const allocations: Allocations = new Map();
    for (const root of this.roots)
      this.layouts.collect(root, allocations, substitution, stringGrowth);
    for (const root of extra) this.layouts.collect(root, allocations);
    return allocations;
  }

  /** The cap in force: the limit, raised by the one cleanup reserve while a
   * fault's cleanup window is open. Further faults share it. */
  get cap(): bigint {
    const open =
      !this.cleanupEnded &&
      (this.cleanupFaults.size > 0 || this.terminalCleanup);
    return open ? this.limit + CLEANUP_RESERVE_BYTES : this.limit;
  }

  /** A failure beginning to leave a frame this account charges. */
  claimCleanupReserve(origin: object): void {
    if (!this.cleanupEnded) this.cleanupFaults.add(origin);
  }

  /** Recovery settles these failures before its value exists. */
  settleCleanup(origins: Iterable<object>): void {
    for (const origin of origins) this.cleanupFaults.delete(origin);
  }

  /** A crashed incarnation's terminal cleanup runs inside the window. */
  beginTerminalCleanup(): void {
    this.terminalCleanup = true;
  }

  /** The end of terminal cleanup closes the window for good. */
  endTerminalCleanup(): void {
    this.cleanupEnded = true;
  }

  get liveBytes(): bigint {
    this.refresh();
    return this.retainedBytes;
  }

  changed(): void {
    this.dirty = true;
  }

  /** Whether `next` live bytes exceed the cap in force. A request that adds no
   * bytes is admitted: an account above its cap refuses new storage, not work
   * that allocates nothing. */
  private refuses(next: bigint): boolean {
    return next > this.cap && next > this.liveBytes;
  }

  private bytes(nodes: ReadonlyMap<object, RetainedStorage>): bigint {
    let bytes = 0n;
    for (const node of nodes.values()) bytes = checked(bytes + node.bytes);
    return bytes;
  }

  private graph(
    roots: readonly ManagedRoot[],
    known = new Map<object, RetainedStorage>(),
  ) {
    const nodes = new Map<object, RetainedStorage>();
    const edges = new Map<ManagedRoot, Set<object>>();
    let fresh = false;
    for (const root of roots) {
      const direct = new Set<object>();
      edges.set(root, direct);
      const storage: StorageVisitor = (identity, bytes, parent) => {
        const children = parent ? nodes.get(parent)!.children : direct;
        children.add(identity);
        const prior = nodes.get(identity) ?? known.get(identity);
        if (prior?.bytes === bytes) return false;
        fresh = true;
        if (prior && !known.has(identity))
          throw new Error("managed storage has conflicting widths");
        nodes.set(identity, { bytes, children: new Set<object>() });
        return true;
      };
      this.layouts.collect(
        root,
        new Map(),
        undefined,
        undefined,
        undefined,
        undefined,
        storage,
      );
    }
    return { nodes: fresh ? nodes : known, edges, fresh };
  }

  private refresh(): void {
    if (!this.dirty) return;
    const graph = this.graph([...this.roots]);
    this.nodes = graph.nodes;
    this.edges = graph.edges;
    this.retainedBytes = this.bytes(graph.nodes);
    this.dirty = false;
  }

  private prune(): void {
    const live = new Set<object>();
    const pending = [...this.edges.values()].flatMap((edges) => [...edges]);
    while (pending.length) {
      const identity = pending.pop()!;
      if (live.has(identity)) continue;
      live.add(identity);
      for (const child of this.nodes.get(identity)?.children ?? [])
        pending.push(child);
    }
    for (const [identity, node] of this.nodes)
      if (!live.has(identity)) {
        this.nodes.delete(identity);
        this.retainedBytes -= node.bytes;
      }
  }

  check(extra: readonly ManagedRoot[]): void {
    this.refresh();
    let graph = this.graph(extra, this.nodes);
    if (graph.fresh) graph = this.graph([...this.roots, ...extra]);
    if (graph.fresh && this.refuses(this.bytes(graph.nodes)))
      throw new HeapExceeded();
  }

  checkPayload(bytes: bigint, children: readonly ManagedRoot[]): void {
    // With no incoming edges the retained graph already accounts for
    // everything except the new allocation.
    const retained = children.length
      ? total(this.allocations(children))
      : this.liveBytes;
    if (this.refuses(checked(retained + checked(bytes))))
      throw new HeapExceeded();
    this.changed();
  }

  /** Stored inputs remain live across the call. An insertion only needs
   * additional storage for a copied key, growth, or the detached level. */
  checkMapMutation(
    value: VmMap,
    type: number,
    staged: MapStorage,
    copiedKey?: VmValue,
  ): void {
    const detached = value.storage.owners > 1;
    const { capacity } = staged;
    const row = this.layouts.row(type);
    if (row.kind !== "map" && row.kind !== "set")
      throw new Error("map has no canonical entry descriptor");
    const key = row.kind === "map" ? row.key : row.element;
    const children: ManagedRoot[] = [];
    if (copiedKey)
      children.push({ value: this.layouts.copy(copiedKey, key), type: key });
    if (detached) {
      // The staged table contains exactly the entries that survive the
      // mutation. In particular a shared clear has no children to copy.
      for (const entry of staged.entries.values()) {
        children.push({ value: this.layouts.copy(entry.key, key), type: key });
        if (row.kind === "map")
          children.push({
            value: this.layouts.copy(entry.value, row.value),
            type: row.value,
          });
      }
    }
    const additional = detached ? capacity : capacity - value.storage.capacity;
    if (additional) {
      const bytes =
        this.layouts.width(key, additional) +
        (row.kind === "map" ? this.layouts.width(row.value, additional) : 0n);
      this.checkPayload(bytes, children);
    } else if (children.length) {
      this.check(children);
    }
  }

  checkMutation(
    before: VmValue,
    after: VmValue,
    detached = false,
    retired?: VmValue,
  ): void {
    const allocations = this.allocations([], { before, after, retired });
    if (detached)
      this.layouts.collect(
        { value: before, type: this.layouts.type(before) },
        allocations,
        undefined,
        undefined,
        undefined,
        undefined,
        undefined,
        true,
      );
    if (this.refuses(total(allocations))) throw new HeapExceeded();
    this.changed();
  }

  checkStringGrowth(value: VmValue, capacity: number, detached = false): void {
    const allocations = this.allocations([], undefined, {
      value,
      identity: {},
      capacity,
    });
    if (detached)
      this.layouts.collect(
        { value, type: this.layouts.type(value) },
        allocations,
      );
    if (this.refuses(total(allocations))) throw new HeapExceeded();
    this.changed();
  }

  retain(root: ManagedRoot): ManagedLease {
    return this.retainMany([root]);
  }

  retainMany(roots: readonly ManagedRoot[]): ManagedLease {
    roots = roots.map((root) => ({
      ...root,
      ...(root.slots ? { identity: root.identity ?? root } : {}),
    }));
    this.refresh();
    let graph = this.graph(roots, this.nodes);
    const acquired = graph.fresh;
    // New storage can have been moved into an existing mutable owner since
    // its previous snapshot. Reconcile that ownership before committing any
    // new bytes; ordinary alias retains keep the existing child edges.
    if (graph.fresh) graph = this.graph([...this.roots, ...roots]);
    if (graph.fresh && this.refuses(this.bytes(graph.nodes)))
      throw new HeapExceeded();
    this.nodes = graph.nodes;
    if (graph.fresh) this.retainedBytes = this.bytes(graph.nodes);
    for (const [root, edges] of graph.edges) this.edges.set(root, edges);
    roots.forEach((root) => this.roots.add(root));
    if (acquired) roots.forEach((root) => this.acquired?.(root));
    let released = false;
    return {
      roots,
      release: () => {
        if (released) return;
        released = true;
        this.refresh();
        let retained = false;
        roots.forEach((root) => {
          this.roots.delete(root);
          retained ||= !!this.edges.get(root)?.size;
          this.edges.delete(root);
        });
        if (retained) this.prune();
      },
    };
  }
}

function checked(bytes: bigint): bigint {
  if (bytes < 0n || bytes > U64_MAX) throw new HeapExceeded();
  return bytes;
}

function total(allocations: Allocations): bigint {
  let bytes = 0n;
  for (const width of allocations.values()) bytes = checked(bytes + width);
  return bytes;
}
