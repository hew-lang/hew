import type { RuntimeContinuation } from "./shims.js";
import {
  UNIT,
  mutableVector,
  vectorItems,
  vectorLength,
  vectorElement,
  cloneValue,
  compareUtf8,
  type VmValue,
  type RcOwner,
} from "../values.js";
import {
  runtimeTag,
  type PackageV1,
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
  insertionCapacity,
  nextSlot,
} from "./hash-policy.generated.js";

export type ValueRequest =
  | { kind: "fault"; message: string }
  | { kind: "call"; callee: number; args: VmValue[] }
  | {
      kind: "release";
      value: VmValue;
      onFault?: VmValue;
      retained?: readonly VmValue[];
      retainedType?: number;
    };
export type ValueProgram = Generator<ValueRequest, VmValue, VmValue>;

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
export function* selectedValue(
  pkg: PackageV1,
  id: number,
  args: VmValue[],
): ValueProgram {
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
      const less = yield* selectedValue(pkg, selected.less, pair);
      if (less.kind !== "bool")
        throw new Error("Less returned a non-boolean value");
      if (less.value)
        return boolean(ordering === "Less" || ordering === "LessEqual");
      const greater = yield* selectedValue(pkg, selected.greater, pair);
      if (greater.kind !== "bool")
        throw new Error("Greater returned a non-boolean value");
      if (greater.value)
        return boolean(ordering === "Greater" || ordering === "GreaterEqual");
      const comparable = yield* selectedValue(pkg, selected.less_equal, pair);
      if (comparable.kind !== "bool")
        throw new Error("LessEqual returned a non-boolean value");
      if (!comparable.value) return boolean(false);
      continue;
    }
    const result = yield* selectedValue(
      pkg,
      selection.selected,
      hash ? [field] : [field, others[at]!],
    );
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

type MapValue = Extract<VmValue, { kind: "map" }>;
type Entry = { key: VmValue; value: VmValue };
function ordered(entries: Map<string, Entry>): Map<string, Entry> {
  return new Map([...entries].sort(([a], [b]) => Number(a) - Number(b)));
}

/** Map and set equality, as native runs it: equal lengths, then each entry of
 * the left operand in slot order is probed for in the right one, comparing a
 * map's values. The plan lists key `Eq`, a map's value `Eq`, then key `Hash`. */
function* keyedEquality(
  pkg: PackageV1,
  plan: PackageV1["value_capabilities"][number],
  left: MapValue,
  right: VmValue | undefined,
): ValueProgram {
  if (plan.capability !== "Eq")
    throw new Error("a map or set has structural equality only");
  if (right?.kind !== "map") return boolean(false);
  const components = plan.components ?? [];
  const keyEq = components[0];
  const valueEq = components.length === 3 ? components[1] : undefined;
  const keyHash = components[components.length - 1];
  if (!keyEq || !keyHash || components.length < 2)
    throw new Error("map equality lacks its checked key selections");
  if (left.entries.size !== right.entries.size) return boolean(false);
  for (const entry of ordered(left.entries).values()) {
    const found = yield* probe(pkg, right, entry.key, [
      keyHash.selected,
      keyEq.selected,
    ]);
    if (!found.found) return boolean(false);
    if (!valueEq) continue;
    const other = right.entries.get(found.slot)!;
    const equal = yield* selectedValue(pkg, valueEq.selected, [
      entry.value,
      other.value,
    ]);
    if (equal.kind !== "bool")
      throw new Error("Eq returned a non-boolean value");
    if (!equal.value) return boolean(false);
  }
  return boolean(true);
}

function* probe(
  pkg: PackageV1,
  table: MapValue,
  key: VmValue,
  callbacks: number[],
): Generator<ValueRequest, { slot: string; found: boolean }, VmValue> {
  const hash = yield* selectedValue(pkg, callbacks[0]!, [key]);
  if (hash.kind !== "i64") throw new Error("Hash returned a non-integer value");
  const capacity = table.capacity ?? INITIAL_CAPACITY;
  const start = homeSlot(hash.value, capacity);
  let slot = start;
  let vacant: number | null = null;
  do {
    const entry = table.entries.get(String(slot));
    if (entry) {
      const equal = yield* selectedValue(pkg, callbacks[1]!, [entry.key, key]);
      if (equal.kind !== "bool")
        throw new Error("Eq returned a non-boolean value");
      if (equal.value) return { slot: String(slot), found: true };
    } else if (table.tombstones?.has(slot)) vacant ??= slot;
    else return { slot: String(vacant ?? slot), found: false };
    slot = nextSlot(slot, capacity);
  } while (slot !== start);
  if (vacant !== null) return { slot: String(vacant), found: false };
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
 * borrow their owners until every fallible callback has completed. */
export function* collectionOperation(
  pkg: PackageV1,
  request: Extract<RuntimeContinuation, { handler: "collection" }>,
  args: VmValue[],
  callbacks: number[],
  shape: number | null | undefined,
  elementType?: number,
): ValueProgram {
  const { family, operation } = request;
  if (family === "Vector") {
    const receiver = args[0];
    if (receiver?.kind !== "vector")
      throw new Error("vector operation has no vector");
    if (operation === "Clear") {
      mutableVector(receiver);
      const items = receiver.items.splice(0);
      yield {
        kind: "release",
        value: { kind: "vector", elementType: receiver.elementType, items },
        retained: items,
        retainedType: elementType,
      };
      return receiver;
    }
    if (operation === "Set") {
      const index = args[1];
      if (index?.kind !== "i64")
        throw new Error("vector mutation has no index");
      const at = Number(index.value);
      if (at < 0 || at >= vectorLength(receiver))
        throw new ShimFault(
          "vector_bounds",
          `vector index ${at} out of bounds for length ${vectorLength(receiver)}`,
        );
      mutableVector(receiver);
      const old = receiver.items[at]!;
      receiver.items[at] = args[2]!;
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
    return {
      kind: "map",
      entries: new Map(),
      capacity: INITIAL_CAPACITY,
      tombstones: new Set(),
    };
  const receiver = args[0];
  if (receiver?.kind !== "map")
    throw new Error("collection operation has no collection");
  if (operation === "Len") return integer(BigInt(receiver.entries.size));
  if (operation === "Clear") {
    const entries = [...receiver.entries.values()];
    receiver.entries.clear();
    receiver.tombstones = new Set();
    yield {
      kind: "release",
      retained: entries.flatMap((entry) => [entry.key, entry.value]),
      value: {
        kind: "vector",
        elementType: "",
        items: entries.flatMap((entry) => [entry.key, entry.value]),
      },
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
    const items = [...receiver.entries.values()].map(({ key, value }) =>
      operation === "Values"
        ? cloneValue(value)
        : operation === "Entries"
          ? tuple(cloneValue(key), cloneValue(value))
          : cloneValue(key),
    );
    // Native snapshots push into an initially empty Vec, retaining its normal
    // growth capacity. A later semantic clone may use exact live length.
    mutableVector(result, items.length);
    for (const item of items) result.items.push(item);
    return result;
  }
  let staged = receiver;
  const oldCapacity = receiver.capacity ?? INITIAL_CAPACITY;
  const capacity =
    operation === "Insert" || operation === "InsertVacant"
      ? insertionCapacity(oldCapacity, receiver.entries.size)
      : oldCapacity;
  if (capacity !== oldCapacity) {
    staged = {
      kind: "map",
      entries: new Map(),
      capacity,
      tombstones: new Set(),
    };
    for (const entry of ordered(receiver.entries).values()) {
      const hash = yield* selectedValue(pkg, callbacks[0]!, [entry.key]);
      if (hash.kind !== "i64")
        throw new Error("Hash returned a non-integer value");
      let slot = homeSlot(hash.value, capacity);
      while (staged.entries.has(String(slot))) slot = nextSlot(slot, capacity);
      staged.entries.set(String(slot), entry);
    }
  }
  const result = yield* probe(pkg, staged, args[1]!, callbacks);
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
  if (operation === "Index") {
    if (!entry) throw new ShimFault("vector_bounds", "map key not found");
    return cloneValue(entry.value);
  }
  if (operation === "Insert" || operation === "InsertVacant") {
    receiver.prepareInsert?.(
      staged,
      result.slot,
      entry?.key ?? args[1]!,
      family === "Set" ? UNIT : args[2]!,
      family !== "Set" && !entry,
    );
    const changed = receiver.entries !== staged.entries;
    receiver.entries = staged.entries;
    receiver.capacity = staged.capacity;
    receiver.tombstones = staged.tombstones;
    if (changed) receiver.storageChanged?.();
    if (family === "Set") {
      if (!result.found)
        receiver.entries.set(result.slot, { key: args[1]!, value: UNIT });
      else yield { kind: "release", value: args[1]! };
    } else {
      receiver.entries.set(result.slot, {
        key: entry?.key ?? cloneValue(args[1]!),
        value: args[2]!,
      });
      if (entry) yield { kind: "release", value: entry.value };
    }
    receiver.tombstones?.delete(Number(result.slot));
    receiver.entries = ordered(receiver.entries);
    return family === "Set"
      ? tuple(receiver, boolean(!result.found))
      : receiver;
  }
  if (operation === "Remove") {
    if (entry) {
      receiver.entries.delete(result.slot);
      (receiver.tombstones ??= new Set()).add(Number(result.slot));
      yield { kind: "release", value: entry.key, onFault: entry.value };
    }
    return tuple(
      receiver,
      family === "Set"
        ? boolean(result.found)
        : option(pkg, shape, entry?.value),
    );
  }
  const exhaustive: never = operation;
  throw new Error(`collection operation ${String(exhaustive)} has no executor`);
}
