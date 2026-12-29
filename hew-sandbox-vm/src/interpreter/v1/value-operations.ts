import { chargeAllocation, ELEMENT_BYTES } from "../allocation.js";
import type { RuntimeContinuation } from "./shims.js";
import {
  UNIT,
  clearVector,
  mutableVector,
  writableVectorSlots,
  takeVectorEnd,
  vectorStorage,
  occupiedSlots,
  type MapStorage,
  type VmMap,
  vectorItems,
  vectorLength,
  vectorElement,
  cloneValue,
  cloneItems,
  FailedCopy,
  compareUtf8,
  type VmValue,
  type RcOwner,
} from "../values.js";
import {
  runtimeTag,
  type PackageV1,
  type ManagedType,
  type ValueComponentCapabilities,
} from "./package.js";
import { ShimFault } from "./shims.js";
import { actorIdentical } from "./actor-identity.js";
import { integerType } from "./scalar-types.js";
import {
  FNV_OFFSET,
  FNV_PRIME,
  INITIAL_CAPACITY,
  homeSlot,
  insertionRehashCapacity,
  nextSlot,
} from "./hash-policy.generated.js";

export type ValueRequest =
  | { kind: "fault"; message: string }
  | { kind: "trap"; trap: "metadata_limit" }
  | { kind: "call"; callee: number; args: VmValue[] }
  | {
      kind: "release";
      value: VmValue;
      onFault?: VmValue;
      retained?: readonly VmValue[];
      /** Map cleanup alternates key and value slots in release order. */
      retainedType?: number | [number, number];
    };
export type ValueProgram = Generator<ValueRequest, VmValue, VmValue>;

/** A value operation that asks for a component's result instead of nesting a
 * generator for it, so a value of any depth fits the host's stack. */
type ValueStep<T = VmValue> = Generator<
  ValueRequest | { kind: "component"; id: number; args: VmValue[] },
  T,
  VmValue
>;

function* walk<T>(
  pkg: PackageV1,
  root: ValueStep<T>,
): Generator<ValueRequest, T, VmValue> {
  const components: ValueStep[] = [];
  let answer: VmValue = UNIT;
  for (;;) {
    const current = components.at(-1);
    let request;
    if (current) {
      const next = current.next(answer);
      if (next.done) {
        components.pop();
        answer = next.value;
        continue;
      }
      request = next.value;
    } else {
      const next = root.next(answer);
      if (next.done) return next.value;
      request = next.value;
    }
    if (request.kind === "component") {
      components.push(valueStep(pkg, request.id, request.args));
      answer = UNIT;
    } else answer = yield request;
  }
}

const integer = (value: bigint): VmValue => ({
  kind: "i64",
  value: BigInt.asIntN(64, value),
});
const boolean = (value: boolean): VmValue => ({ kind: "bool", value });
const tuple = (...fields: VmValue[]): VmValue => ({
  kind: "record",
  typeId: "",
  fields,
});
const mix = (state: bigint, value: bigint) =>
  BigInt.asUintN(64, (state ^ value) * FNV_PRIME);

function bytesHash(bytes: Iterable<number>): bigint {
  let state = FNV_OFFSET;
  for (const byte of bytes) state = mix(state, BigInt(byte));
  return state;
}

function orderingResult(
  capability: "Less" | "LessEqual" | "Greater" | "GreaterEqual",
  comparison: number,
): VmValue {
  switch (capability) {
    case "Less":
      return boolean(comparison < 0);
    case "LessEqual":
      return boolean(comparison <= 0);
    case "Greater":
      return boolean(comparison > 0);
    case "GreaterEqual":
      return boolean(comparison >= 0);
  }
}

function scalarOrdering(
  left: VmValue,
  right: VmValue | undefined,
  ty: string,
  capability: "Less" | "LessEqual" | "Greater" | "GreaterEqual",
): VmValue {
  if (left.kind === "f64") {
    if (
      right?.kind !== "f64" ||
      Number.isNaN(left.value) ||
      Number.isNaN(right.value)
    )
      return boolean(false);
    return orderingResult(
      capability,
      left.value < right.value ? -1 : left.value > right.value ? 1 : 0,
    );
  }
  if (!right || right.kind !== left.kind) return boolean(false);
  const { bits: width, signed } = integerType(ty);
  const lhs =
    left.kind === "i64" && signed
      ? BigInt.asIntN(Number(width), left.value)
      : bits(left, ty);
  const rhs =
    right.kind === "i64" && signed
      ? BigInt.asIntN(Number(width), right.value)
      : bits(right, ty);
  return orderingResult(capability, lhs < rhs ? -1 : lhs > rhs ? 1 : 0);
}

function bits(value: VmValue, ty: string): bigint {
  switch (value.kind) {
    case "unit":
      return 0n;
    case "bool":
      return value.value ? 1n : 0n;
    case "i64":
      return BigInt.asUintN(Number(integerType(ty).bits), value.value);
    case "string":
      return BigInt(value.value.codePointAt(0) ?? 0);
    case "f64": {
      // Every NaN reads as one value; JavaScript may keep a NaN's own bits.
      if (Number.isNaN(value.value))
        return ty === "f32" ? 0x7fc00000n : 0x7ff8000000000000n;
      const view = new DataView(new ArrayBuffer(8));
      if (ty === "f32") {
        view.setFloat32(0, value.value, true);
        return BigInt(view.getUint32(0, true));
      }
      view.setFloat64(0, value.value, true);
      return view.getBigUint64(0, true);
    }
    default:
      throw new Error(`selected scalar capability received ${value.kind}`);
  }
}

/** Execute the exact checked plan, including every derived component selection.
 * A user method yields to an ordinary VM frame and can suspend or fail. */
export function selectedValue(
  pkg: PackageV1,
  id: number,
  args: VmValue[],
): ValueProgram {
  return walk(pkg, valueStep(pkg, id, args));
}

function* valueStep(pkg: PackageV1, id: number, args: VmValue[]): ValueStep {
  const plan = pkg.value_capabilities[id];
  if (!plan) throw new Error(`selected value plan ${id} is missing`);
  if (plan.callable != null)
    return yield { kind: "call", callee: plan.callable, args };
  const [left, right] = args;
  if (!left) throw new Error("selected value operation has no receiver");
  const hash = plan.capability === "Hash";
  const equality = plan.capability === "Eq";
  const ordering =
    plan.capability === "Less" ||
    plan.capability === "LessEqual" ||
    plan.capability === "Greater" ||
    plan.capability === "GreaterEqual"
      ? plan.capability
      : undefined;
  if (plan.ty === "string") {
    if (left.kind !== "string")
      throw new Error("string capability has no string");
    if (hash) return integer(bytesHash(new TextEncoder().encode(left.value)));
    if (right?.kind !== "string") return boolean(false);
    if (equality) return boolean(left.value === right.value);
    return orderingResult(ordering!, compareUtf8(left.value, right.value));
  }
  if (plan.ty === "bytes") {
    if (left.kind !== "vector")
      throw new Error("bytes capability has no bytes");
    const bytes = vectorItems(left).map((value) => Number(bits(value, "u8")));
    if (hash) return integer(bytesHash(bytes));
    if (equality)
      return boolean(
        right?.kind === "vector" &&
          bytes.length === vectorLength(right) &&
          bytes.every(
            (value, i) =>
              BigInt(value) === bits(vectorElement(right, i)!, "u8"),
          ),
      );
    throw new Error("bytes ordering is outside the checked capability domain");
  }
  if (left.kind === "actor" || left.kind === "supervisor") {
    if (equality) return boolean(actorIdentical(left, right));
    throw new Error("actor capability is outside the checked equality domain");
  }
  if (left.kind === "map") return yield* keyedEquality(pkg, plan, left, right);
  const components = plan.components ?? [];
  let fields: VmValue[];
  let others: VmValue[] = [];
  let selections: ValueComponentCapabilities[];
  // A vector hash starts from its length and an enum hash from its tag, each
  // mixed into the FNV offset before the components, exactly as native does.
  let hashPrefix: bigint | undefined;
  if (left.kind === "record") {
    fields = left.fields;
    selections = components;
    if (!hash) {
      if (right?.kind !== "record" || right.fields.length !== fields.length)
        return boolean(false);
      others = right.fields;
    }
  } else if (left.kind === "enum") {
    fields = left.payload;
    selections = plan.variants?.[left.tag] ?? [];
    if (hash) {
      hashPrefix = BigInt(left.tag);
    } else {
      if (right?.kind !== "enum") return boolean(false);
      if (ordering && left.tag !== right.tag)
        return orderingResult(ordering, left.tag < right.tag ? -1 : 1);
      if (left.tag !== right.tag) return boolean(false);
      others = right.payload;
    }
  } else if (left.kind === "vector") {
    fields = vectorItems(left);
    if (hash) {
      const elementSelection = components[0];
      if (!elementSelection)
        throw new Error(
          "derived vector Hash lacks its checked element selection",
        );
      selections = fields.map(() => elementSelection);
      hashPrefix = BigInt(fields.length);
    } else {
      if (
        right?.kind !== "vector" ||
        vectorLength(left) !== vectorLength(right)
      )
        return boolean(false);
      others = vectorItems(right);
      selections = fields.map(() => components[0]!);
    }
  } else {
    if (hash) return integer(bits(left, plan.ty));
    if (equality)
      return boolean(!!right && bits(left, plan.ty) === bits(right, plan.ty));
    return scalarOrdering(left, right, plan.ty, ordering!);
  }
  let state =
    hashPrefix === undefined ? FNV_OFFSET : mix(FNV_OFFSET, hashPrefix);
  for (const [at, field] of fields.entries()) {
    const selection = selections[at];
    if (!selection)
      throw new Error("derived value operation lacks a component selection");
    if (ordering) {
      const selected = selection.ordering;
      if (!selected)
        throw new Error("derived ordering lacks exact component predicates");
      const pair = [field, others[at]!] as VmValue[];
      const less = yield { kind: "component", id: selected.less, args: pair };
      if (less.kind !== "bool")
        throw new Error("Less returned a non-boolean value");
      if (less.value)
        return boolean(ordering === "Less" || ordering === "LessEqual");
      const greater = yield {
        kind: "component",
        id: selected.greater,
        args: pair,
      };
      if (greater.kind !== "bool")
        throw new Error("Greater returned a non-boolean value");
      if (greater.value)
        return boolean(ordering === "Greater" || ordering === "GreaterEqual");
      const comparable = yield {
        kind: "component",
        id: selected.less_equal,
        args: pair,
      };
      if (comparable.kind !== "bool")
        throw new Error("LessEqual returned a non-boolean value");
      if (!comparable.value) return boolean(false);
      continue;
    }
    const result = yield {
      kind: "component",
      id: selection.selected,
      args: hash ? [field] : [field, others[at]!],
    };
    if (hash) {
      if (result.kind !== "i64")
        throw new Error("Hash returned a non-integer value");
      state = mix(state, result.value);
    } else {
      if (result.kind !== "bool")
        throw new Error("Eq returned a non-boolean value");
      if (!result.value) return boolean(false);
    }
  }
  if (hash) return integer(state);
  if (equality) return boolean(true);
  return boolean(ordering === "LessEqual" || ordering === "GreaterEqual");
}

function clonePair(key: VmValue, value: VmValue): [VmValue, VmValue] {
  const copied = cloneValue(key);
  try {
    return [copied, cloneValue(value)];
  } catch (error) {
    if (error instanceof FailedCopy) error.partial.unshift(copied);
    throw error;
  }
}

function emptyTable(capacity: number): MapStorage {
  return { owners: 1, entries: new Map(), tombstones: new Set(), capacity };
}

/** Grow by moving a unique table's slots, or copy just this level of a
 * shared table. Callbacks and quota admission finish before ownership moves. */
function publishTable(
  receiver: VmMap,
  staged: MapStorage,
  copiedKey?: VmValue,
): MapStorage {
  const old = receiver.storage;
  const detached = old.owners > 1;
  receiver.prepareMutation?.(staged, copiedKey);
  if (detached) {
    chargeAllocation(staged.entries.size * 2 * ELEMENT_BYTES);
    const result = emptyTable(staged.capacity);
    result.tombstones = new Set(staged.tombstones);
    try {
      for (const [slot, entry] of staged.entries) {
        const [key, value] = clonePair(entry.key, entry.value);
        result.entries.set(slot, { key, value });
      }
    } catch (error) {
      if (error instanceof FailedCopy)
        error.partial.unshift({ kind: "map", storage: result });
      throw error;
    }
    old.owners--;
    result.observation = old.observation;
    result.observation?.counters.collectionDetached(
      result.entries.size,
      result.observation.width,
      // A shared clear stages a fresh empty table without scanning slots.
      staged === old || staged.entries.size > 0 ? result.capacity : 0,
    );
    staged = result;
  }
  if (detached) {
    receiver.storage = staged;
  } else if (old !== staged) {
    // A resize replaces the table's slots without replacing its unique owner.
    old.entries = staged.entries;
    old.capacity = staged.capacity;
    old.tombstones = staged.tombstones;
  }
  receiver.storage.retained = undefined;
  if (old !== staged) receiver.storageChanged?.();
  return receiver.storage;
}

/** Map and set equality, as native runs it: equal lengths, then each entry of
 * the left operand in slot order is probed for in the right one, comparing a
 * map's values. The plan lists key `Eq`, a map's value `Eq`, then key `Hash`. */
function* keyedEquality(
  pkg: PackageV1,
  plan: PackageV1["value_capabilities"][number],
  left: VmMap,
  right: VmValue | undefined,
): ValueStep {
  if (plan.capability !== "Eq")
    throw new Error("a map or set has structural equality only");
  if (right?.kind !== "map") return boolean(false);
  const components = plan.components ?? [];
  const keyEq = components[0];
  const valueEq = components.length === 3 ? components[1] : undefined;
  const keyHash = components[components.length - 1];
  if (!keyEq || !keyHash || components.length < 2)
    throw new Error("map equality lacks its checked key selections");
  if (left.storage.entries.size !== right.storage.entries.size)
    return boolean(false);
  for (const entry of occupiedSlots(left.storage)) {
    const found = yield* probe(right.storage, entry.key, [
      keyHash.selected,
      keyEq.selected,
    ]);
    if (!found.found) return boolean(false);
    if (!valueEq) continue;
    const other = right.storage.entries.get(found.slot)!;
    const equal = yield {
      kind: "component",
      id: valueEq.selected,
      args: [entry.value, other.value],
    };
    if (equal.kind !== "bool")
      throw new Error("Eq returned a non-boolean value");
    if (!equal.value) return boolean(false);
  }
  return boolean(true);
}

function* probe(
  table: MapStorage,
  key: VmValue,
  callbacks: number[],
): ValueStep<{ slot: number; found: boolean }> {
  const hash = yield { kind: "component", id: callbacks[0]!, args: [key] };
  if (hash.kind !== "i64") throw new Error("Hash returned a non-integer value");
  const capacity = table.capacity;
  const start = homeSlot(hash.value, capacity);
  let slot = start;
  let vacant: number | null = null;
  do {
    const entry = table.entries.get(slot);
    if (entry) {
      const equal = yield {
        kind: "component",
        id: callbacks[1]!,
        args: [entry.key, key],
      };
      if (equal.kind !== "bool")
        throw new Error("Eq returned a non-boolean value");
      if (equal.value) return { slot, found: true };
    } else if (table.tombstones.has(slot)) vacant ??= slot;
    else return { slot: vacant ?? slot, found: false };
    slot = nextSlot(slot, capacity);
  } while (slot !== start);
  if (vacant !== null) return { slot: vacant, found: false };
  throw new Error("collection has no empty slot");
}

function option(
  pkg: PackageV1,
  shape: number | null | undefined,
  value?: VmValue,
): VmValue {
  const descriptor = shape == null ? undefined : pkg.variants[shape];
  if (!descriptor)
    throw new Error("collection result lacks its checked Option shape");
  const role = value === undefined ? "OptionNone" : "OptionSome";
  return {
    kind: "enum",
    typeId: descriptor.name,
    shape: descriptor.id,
    tag: runtimeTag(descriptor, role),
    payload: value === undefined ? [] : [value],
  };
}

export function* sharedOperation(
  operation: Extract<RuntimeContinuation, { handler: "shared" }>["operation"],
  args: VmValue[],
  owner: RcOwner | null,
  typeName: string,
  option: (value: VmValue | null) => VmValue,
): ValueProgram {
  if (operation === "RcNew") {
    if (owner?.closed)
      throw new Error("Rc allocation after actor cleanup quiesced");
    const cell = {
      value: args[0]!,
      refs: 1,
      weak: 0,
      dying: false,
      owner,
      typeName,
    };
    owner?.blocks.add(cell);
    return { kind: "rc", cell, closed: false };
  }
  const receiver = args[0];
  if (operation === "WeakCloneRc" || operation === "WeakUpgradeRc") {
    if (receiver?.kind !== "weak" || receiver.closed)
      throw new Error("shared operation has no live Weak");
    if (operation === "WeakCloneRc") return cloneValue(receiver);
    if (receiver.cell.dying || receiver.cell.refs === 0) return option(null);
    receiver.cell.refs += 1;
    return option({ kind: "rc", cell: receiver.cell, closed: false });
  }
  if (receiver?.kind !== "rc" || receiver.closed)
    throw new Error("shared operation has no live Rc");
  if (!receiver.cell || receiver.cell.dying) {
    yield { kind: "fault", message: "Rc payload is being released" };
    return UNIT;
  }
  switch (operation) {
    case "RcClone":
      return cloneValue(receiver);
    case "RcDowngrade":
      receiver.cell.weak += 1;
      return { kind: "weak", cell: receiver.cell, closed: false };
    case "RcGet":
      return cloneValue(receiver.cell.value);
    case "RcIsUnique":
      return boolean(receiver.cell.refs === 1);
    case "RcStrongCount":
      return integer(BigInt(receiver.cell.refs));
    case "RcWeakCount":
      return integer(BigInt(receiver.cell.weak));
    case "RcSet": {
      const old = receiver.cell.value;
      receiver.cell.value = args[1]!;
      yield { kind: "release", value: old };
      return UNIT;
    }
    default: {
      const exhaustive: never = operation;
      throw new Error(`shared operation ${String(exhaustive)} has no executor`);
    }
  }
}

/** Open-addressed collection operations preserve native callback ordering:
 * growth hashes occupied slots before probing the incoming key. Staged slots
 * borrow their owners until every fallible callback has completed. A map takes
 * the key it inserts unless `keyLent`, as in older v1 packages, which borrow it. */
export function* collectionOperation(
  pkg: PackageV1,
  request: Extract<RuntimeContinuation, { handler: "collection" }>,
  args: VmValue[],
  callbacks: number[],
  shape: number | null | undefined,
  layout?: ManagedType,
  keyLent = false,
): ValueProgram {
  const { family, operation } = request;
  if (family === "Vector") {
    const elementType =
      layout?.kind === "vector" || layout?.kind === "array"
        ? layout.element
        : undefined;
    const receiver = args[0];
    if (receiver?.kind !== "vector")
      throw new Error("vector operation has no vector");
    if (operation === "Clear") {
      const items = clearVector(receiver);
      if (!items.length) return receiver;
      yield {
        kind: "release",
        value: { kind: "vector", elementType: receiver.elementType, items },
        retained: items,
        retainedType: elementType,
      };
      return receiver;
    }
    if (operation === "RefillSlot") {
      const storage = vectorStorage(receiver);
      const index = args[1];
      const length = vectorLength(receiver);
      const at = index?.kind === "i64" ? Number(index.value) : -1;
      const start = storage.front ?? 0;
      const end = start + length;
      if (
        storage.owners !== 1 ||
        at < 0 ||
        at > length ||
        end >= storage.items.length
      )
        throw new Error("vector refill lacks an open slot");
      // Undo the swap removal without reallocating or moving a consumed prefix.
      if (at !== length) storage.items[end] = storage.items[start + at]!;
      storage.items[start + at] = args[2]!;
      storage.length = length + 1;
      return receiver;
    }
    if (operation === "Set" || operation === "OpenSlot") {
      const index = args[1];
      if (index?.kind !== "i64")
        throw new Error("vector mutation has no index");
      const at = Number(index.value);
      if (at < 0 || at >= vectorLength(receiver))
        throw new ShimFault(
          "vector_bounds",
          `vector index ${at} out of bounds for length ${vectorLength(receiver)}`,
        );
      const { items, front = 0 } = writableVectorSlots(receiver);
      const old = items[front + at]!;
      if (operation === "OpenSlot") {
        // Keep only live owners in the range traversed during cancellation.
        const last = takeVectorEnd(receiver, true);
        if (at !== vectorLength(receiver)) items[front + at] = last;
        return tuple(receiver, tuple(index, old));
      }
      items[front + at] = args[2]!;
      yield { kind: "release", value: old, retainedType: elementType };
      return receiver;
    }
    for (const item of vectorItems(receiver)) {
      const equal = yield* selectedValue(pkg, callbacks[0]!, [item, args[1]!]);
      if (equal.kind !== "bool")
        throw new Error("Eq returned a non-boolean value");
      if (equal.value) return boolean(true);
    }
    return boolean(false);
  }
  if (operation === "New")
    return { kind: "map", storage: emptyTable(INITIAL_CAPACITY) };
  const receiver = args[0];
  if (receiver?.kind !== "map")
    throw new Error("collection operation has no collection");
  const table = receiver.storage;
  if (operation === "RefillSlot") {
    const index = args[1];
    const slot = index?.kind === "i64" ? Number(index.value) : -1;
    if (table.owners !== 1 || !table.tombstones.delete(slot))
      throw new Error("map refill lacks an open slot");
    table.entries.set(slot, { key: args[2]!, value: args[3]! });
    return receiver;
  }
  const keyType =
    layout?.kind === "map"
      ? layout.key
      : layout?.kind === "set"
        ? layout.element
        : undefined;
  const valueType = layout?.kind === "map" ? layout.value : undefined;
  if (operation === "Len") return integer(BigInt(table.entries.size));
  if (operation === "CursorNext") {
    const position = args[1];
    if (position?.kind !== "i64")
      throw new Error("collection cursor has no valid slot position");
    for (const { slot, key, value } of occupiedSlots(
      table,
      Number(position.value),
      table.observation?.counters,
    )) {
      const next = integer(
        BigInt(position.value < 0n ? slot - table.capacity - 1 : slot + 1),
      );
      return option(
        pkg,
        shape,
        family === "Set"
          ? tuple(next, cloneValue(key))
          : tuple(next, ...clonePair(key, value)),
      );
    }
    return option(pkg, shape);
  }
  if (operation === "Clear") {
    if (table.owners > 1) {
      publishTable(receiver, emptyTable(INITIAL_CAPACITY));
      return receiver;
    }
    const target = publishTable(receiver, table);
    const entries = [...occupiedSlots(target)];
    const items =
      family === "Set"
        ? entries.map((entry) => entry.key)
        : entries.flatMap((entry) => [entry.key, entry.value]);
    target.entries.clear();
    target.tombstones.clear();
    yield {
      kind: "release",
      retained: items,
      retainedType:
        layout?.kind === "map" ? [layout.key, layout.value] : keyType,
      value: { kind: "vector", elementType: "", items },
    };
    return receiver;
  }
  if (
    operation === "Keys" ||
    operation === "Values" ||
    operation === "Elements" ||
    operation === "Entries"
  ) {
    const result: Extract<VmValue, { kind: "vector" }> = {
      kind: "vector",
      elementType: "",
      items: [],
    };
    const entries = [...occupiedSlots(table)];
    const items = cloneItems(entries.length, (index) => {
      const { key, value } = entries[index]!;
      return operation === "Values"
        ? cloneValue(value)
        : operation === "Entries"
          ? tuple(...clonePair(key, value))
          : cloneValue(key);
    });
    // Native snapshots push into an initially empty Vec, retaining its normal
    // growth capacity.
    mutableVector(result, items.length);
    for (const item of items) result.items.push(item);
    return result;
  }
  let staged = table;
  const oldCapacity = table.capacity;
  const rehashCapacity =
    operation === "Insert" || operation === "InsertVacant"
      ? insertionRehashCapacity(
          oldCapacity,
          table.entries.size,
          table.tombstones.size,
        )
      : null;
  if (rehashCapacity !== null) {
    chargeAllocation(table.entries.size * ELEMENT_BYTES);
    staged = emptyTable(rehashCapacity);
    for (const { key, value } of occupiedSlots(table)) {
      const entry = { key, value };
      const hash = yield* selectedValue(pkg, callbacks[0]!, [entry.key]);
      if (hash.kind !== "i64")
        throw new Error("Hash returned a non-integer value");
      let slot = homeSlot(hash.value, rehashCapacity);
      while (staged.entries.has(slot)) slot = nextSlot(slot, rehashCapacity);
      staged.entries.set(slot, entry);
    }
  }
  const result = yield* walk(pkg, probe(staged, args[1]!, callbacks));
  const entry = staged.entries.get(result.slot);
  if (operation === "Contains" || operation === "ContainsKey")
    return boolean(result.found);
  if (operation === "Get" || operation === "GetBorrow")
    return option(
      pkg,
      shape,
      entry
        ? operation === "GetBorrow"
          ? entry.value
          : cloneValue(entry.value)
        : undefined,
    );
  if (operation === "Index" || operation === "IndexBorrow") {
    if (!entry) throw new ShimFault("vector_bounds", "map key not found");
    return operation === "IndexBorrow" ? entry.value : cloneValue(entry.value);
  }
  if (operation === "OpenSlot" || operation === "TryOpenSlot") {
    if (!entry) {
      if (operation === "TryOpenSlot")
        return tuple(receiver, option(pkg, shape));
      throw new ShimFault("vector_bounds", "map key not found");
    }
    // All callbacks and quota checks complete before the first move. The
    // original key and value travel with the resolved slot across suspension.
    const target = publishTable(receiver, table);
    const { key, value } = target.entries.get(result.slot)!;
    target.entries.delete(result.slot);
    target.tombstones.add(result.slot);
    const opened = tuple(integer(BigInt(result.slot)), key, value);
    return tuple(
      receiver,
      operation === "TryOpenSlot" ? option(pkg, shape, opened) : opened,
    );
  }
  if (operation === "Insert" || operation === "InsertVacant") {
    const target = publishTable(
      receiver,
      staged,
      keyLent && !entry ? args[1]! : undefined,
    );
    // Reload after a detach. The probe referenced the source's children.
    const prior = target.entries.get(result.slot);
    if (family === "Set") {
      if (!prior)
        target.entries.set(result.slot, { key: args[1]!, value: UNIT });
      else yield { kind: "release", value: args[1]!, retainedType: keyType };
    } else {
      target.entries.set(result.slot, {
        key: prior?.key ?? (keyLent ? cloneValue(args[1]!) : args[1]!),
        value: args[2]!,
      });
      if (prior && keyLent)
        yield { kind: "release", value: prior.value, retainedType: valueType };
      else if (prior) {
        const displaced = [prior.value, args[1]!];
        yield {
          kind: "release",
          retained: displaced,
          retainedType: [valueType!, keyType!],
          value: { kind: "vector", elementType: "", items: displaced },
        };
      }
    }
    target.tombstones.delete(result.slot);
    return family === "Set"
      ? tuple(receiver, boolean(!result.found))
      : receiver;
  }
  if (operation === "Remove") {
    const target = entry ? publishTable(receiver, table) : table;
    const removed = target.entries.get(result.slot);
    if (removed) {
      target.entries.delete(result.slot);
      target.tombstones.add(result.slot);
      yield {
        kind: "release",
        value: removed.key,
        onFault: removed.value,
        retainedType: keyType,
      };
    }
    return tuple(
      receiver,
      family === "Set"
        ? boolean(result.found)
        : option(pkg, shape, removed?.value),
    );
  }
  const exhaustive: never = operation;
  throw new Error(`collection operation ${String(exhaustive)} has no executor`);
}
