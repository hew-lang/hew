import assert from "node:assert/strict";
import test from "node:test";
import { RuntimeObservation } from "../dist/interpreter/v1/observe.js";
import { resolveRuntime } from "../dist/interpreter/v1/shims.js";
import { collectionOperation } from "../dist/interpreter/v1/value-operations.js";
import {
  FNV_OFFSET,
  INITIAL_CAPACITY,
  homeSlot,
} from "../dist/interpreter/v1/hash-policy.generated.js";
import {
  HeapExceeded,
  ManagedBudget,
  ManagedLayouts,
} from "../dist/interpreter/v1/managed-budget.js";
import {
  UNIT,
  byteVectorValue,
  bytesValue,
  clearByteVector,
  cloneValue,
  mutableVector,
  releaseVector,
  releaseMap,
  sliceByteVector,
  stringValue,
  takeVectorEnd,
  toJsonValue,
  vectorElement,
  vectorItems,
  vectorLength,
  vectorStorage,
} from "../dist/interpreter/values.js";

const int = (value) => ({ kind: "i64", value: BigInt(value) });
const vector = (items) => ({ kind: "vector", elementType: "", items });

// Charge element work, including manually written copies. Re-wrap any new
// header view between operations so replacing an array cannot hide later work.
function elementWork(budget) {
  const counts = { reads: 0, writes: 0 };
  const watched = new WeakSet();
  const charge = (kind, property) => {
    if (typeof property !== "string" || !/^(0|[1-9][0-9]*)$/.test(property))
      return;
    counts[kind]++;
    assert(
      counts.reads + counts.writes <= budget,
      "vector element work exceeded its linear budget",
    );
  };
  const watch = (items) => {
    if (watched.has(items)) return items;
    const proxy = new Proxy(items, {
      get(target, property, receiver) {
        charge("reads", property);
        return Reflect.get(target, property, receiver);
      },
      set(target, property, value, receiver) {
        charge("writes", property);
        return Reflect.set(target, property, value, receiver);
      },
    });
    watched.add(proxy);
    return proxy;
  };
  return { counts, watch };
}

// hew-cabi's tests expect the same slots, so that a compiled program visits a
// map in the same order.
test("home slots match the native runtime", () => {
  const slots = [0n, 1n, FNV_OFFSET, -1n].map((hash) =>
    [16, 4096].map((capacity) => homeSlot(hash, capacity)),
  );
  assert.deepEqual(slots, [
    [2, 1598],
    [5, 1273],
    [9, 1941],
    [14, 3018],
  ]);
});

test("mixed-end drains use linear element work for unique and shared storage", (t) => {
  for (const size of [1024, 4096]) {
    for (const shared of [false, true]) {
      const work = elementWork(4 * size);
      const source = vector(
        work.watch(Array.from({ length: size }, (_, index) => int(index))),
      );
      const storage = vectorStorage(source);
      const cursor = shared ? cloneValue(source) : source;
      // Shared cursors read by position. A unique cursor moves its slots.
      const read = resolveRuntime({
        family: "Vector",
        detail: "Index",
      }).shim;
      const unique = resolveRuntime({
        family: "Vector",
        detail: "IsUnique",
      }).shim;
      const take = (reverse) =>
        unique({}, [cursor]).value
          ? takeVectorEnd(cursor, reverse)
          : read({}, [cursor, int(reverse ? back - 1 : front)]);
      let front = 0;
      let back = size;
      while (front < back) {
        cursor.items = work.watch(cursor.items);
        assert.equal(take(false).value, BigInt(front++));
        cursor.items = work.watch(cursor.items);
        assert.equal(take(true).value, BigInt(--back));
        assert.equal(vectorLength(cursor), shared ? size : back - front);
      }
      t.diagnostic(
        `drain size=${size} shared=${shared} reads=${work.counts.reads} writes=${work.counts.writes}`,
      );
      assert.equal(vectorStorage(cursor), storage);
      if (shared)
        assert.equal(vectorElement(source, size - 1).value, BigInt(size - 1));
      else assert(storage.items.every((item) => item === UNIT));
      releaseVector(cursor);
      if (shared) releaseVector(source);
    }
  }
});

test("managed end moves clear references and release only the ordered remainder", () => {
  const items = ["front", "one", "two", "back"].map(stringValue);
  const value = vector(items);
  const storage = vectorStorage(value);
  const front = takeVectorEnd(value, false);
  const back = takeVectorEnd(value, true);
  assert.equal(storage.items[0], UNIT);
  assert.equal(storage.items[3], UNIT);
  assert.deepEqual(
    vectorItems(value).map((item) => item.value),
    ["one", "two"],
  );
  const copied = cloneValue(value);
  assert.equal(vectorStorage(copied), storage);
  assert.deepEqual(releaseVector(value), []);
  const remainder = releaseVector(copied);
  assert.deepEqual(
    remainder.map((item) => item.value),
    ["one", "two"],
  );
  remainder.forEach((item) => item.release());
  assert.equal(front.value, "front");
  assert.equal(back.value, "back");
  front.release();
  back.release();
});

test("back removal and refill use linear element work while retaining storage", (t) => {
  for (const size of [1024, 4096]) {
    const steps = size * 2;
    const work = elementWork(4 * steps);
    const value = vector(
      work.watch(Array.from({ length: size }, (_, index) => int(index))),
    );
    const storage = vectorStorage(value);
    for (let step = 0; step < steps; step++) {
      value.items = work.watch(value.items);
      const item = takeVectorEnd(value, true);
      mutableVector(value, vectorLength(value) + 1).items.push(item);
    }
    t.diagnostic(
      `refill size=${size} steps=${steps} reads=${work.counts.reads} writes=${work.counts.writes}`,
    );
    assert.equal(vectorStorage(value), storage);
    assert.equal(vectorElement(value, size - 1).value, BigInt(size - 1));
    assert.equal(vectorLength(value), size);
    releaseVector(value);
  }
});

test("shared end removal detaches on the first write only", () => {
  const source = vector([int(1), int(2), int(3), int(4)]);
  const backing = vectorStorage(source);
  const cursor = cloneValue(source);
  assert.equal(takeVectorEnd(cursor, false).value, 1n);
  const detached = vectorStorage(cursor);
  assert.notEqual(detached, backing);
  assert.equal(takeVectorEnd(cursor, true).value, 4n);
  assert.equal(vectorStorage(cursor), detached);
  assert.deepEqual(
    source.items.map((item) => item.value),
    [1n, 2n, 3n, 4n],
  );
  mutableVector(cursor).items[0] = int(9);
  assert.notEqual(vectorStorage(cursor), backing);
  assert.deepEqual(
    cursor.items.map((item) => item.value),
    [9n, 3n],
  );
  assert.deepEqual(
    source.items.map((item) => item.value),
    [1n, 2n, 3n, 4n],
  );
  releaseVector(source);
  releaseVector(cursor);
});

test("plain vectors retain capacity until a copy detaches for mutation", () => {
  const first = vector([int(1), int(2), int(3)]);
  const backing = vectorStorage(first);
  mutableVector(first, 4).items.push(int(4));
  assert.equal(backing.capacity, 6);
  const copy = cloneValue(first);
  assert.equal(vectorStorage(copy), backing);
  mutableVector(copy).items[0] = int(9);
  assert.equal(first.items[0].value, 1n);
  assert.equal(copy.items[0].value, 9n);
  assert.equal(vectorStorage(copy).capacity, 6);
  assert.deepEqual(
    releaseVector(first).map((item) => item.value),
    [1n, 2n, 3n, 4n],
  );
  assert.equal(copy.items[0].value, 9n);
});

test("managed vectors retain their capacity and detach before a write", () => {
  const first = vector([stringValue("before")]);
  mutableVector(first, 4);
  const copy = cloneValue(first);
  assert.equal(vectorStorage(copy), vectorStorage(first));
  mutableVector(copy);
  assert.notEqual(vectorStorage(copy), vectorStorage(first));
  assert.equal(vectorStorage(copy).capacity, 4);
  copy.items[0].append(stringValue(" after"));
  assert.equal(first.items[0].value, "before");
  assert.equal(copy.items[0].value, "before after");
  releaseVector(first).forEach((value) => value.release());
  assert.equal(copy.items[0].value, "before after");
});

test("byte copies share immutable integers and detach writable slots", () => {
  const source = Uint8Array.from({ length: 256 }, (_, i) => i);
  const original = bytesValue(source);
  const other = bytesValue([...source]);
  source.fill(0);
  const copy = cloneValue(original);
  mutableVector(copy);
  for (let i = 0; i < 256; i++) {
    assert.equal(original.items[i].value, BigInt(i));
    assert.equal(copy.items[i], other.items[i]);
    assert.ok(Object.isFrozen(copy.items[i]));
  }
  copy.items[1] = int(2);
  assert.equal(original.items[1].value, 1n);
  assert.equal(other.items[1].value, 1n);
  for (const invalid of [-1, 256, 1.5, NaN, "3"])
    assert.throws(() => bytesValue([invalid]), /invalid byte/);
});

test("a bytes slice retains full storage and mutation copies only its view", () => {
  const first = byteVectorValue(
    Array.from({ length: 40 }, (_, index) => int(index)),
  );
  const slice = sliceByteVector(first, 10, 12);
  assert.equal(vectorStorage(slice), vectorStorage(first));
  assert.equal(vectorStorage(slice).capacity, 40);
  mutableVector(slice, 3).items.push(int(99));
  assert.deepEqual(
    slice.items.map((value) => value.value),
    [10n, 11n, 99n],
  );
  assert.equal(vectorStorage(slice).capacity, 16);
  assert.equal(first.items[12].value, 12n);
  clearByteVector(first);
  assert.equal(vectorStorage(first).capacity, 0);
  assert.deepEqual(
    slice.items.map((value) => value.value),
    [10n, 11n, 99n],
  );
});

test("empty bytes slices release spare capacity while empty clones retain it", () => {
  const first = byteVectorValue([int(1)]);
  first.items.pop();
  const copy = cloneValue(first);
  assert.equal(vectorStorage(copy), vectorStorage(first));
  const empty = sliceByteVector(first, 0, 0);
  assert.equal(vectorStorage(empty).capacity, 0);
  clearByteVector(first);
  mutableVector(copy, 1).items.push(int(2));
  assert.equal(vectorStorage(copy).capacity, 16);
  assert.equal(copy.items[0].value, 2n);
});

function collection(family, operation, args) {
  const pkg = {
    value_capabilities: [
      { capability: "Hash", ty: "i64" },
      { capability: "Eq", ty: "i64" },
    ],
    variants: [
      {
        id: 0,
        name: "Option",
        runtime_tags: { OptionSome: 0, OptionNone: 1 },
        cases: [{}, {}],
      },
    ],
  };
  const iterator = collectionOperation(
    pkg,
    { handler: "collection", family, operation },
    args,
    [0, 1],
    0,
  );
  const result = iterator.next();
  assert.ok(result.done);
  return result.value;
}

for (const n of [32, 128]) {
  test(`clearing a shared vector never reads its ${n} discarded slots`, () => {
    const work = elementWork(0);
    const source = vector(work.watch(Array.from({ length: n }, () => int(1))));
    const copy = cloneValue(source);
    copy.prepareMutation = () => assert.fail("clear needs no backing bytes");
    assert.equal(collection("Vector", "Clear", [copy]), copy);
    assert.equal(vectorLength(copy), 0);
    assert.equal(vectorStorage(copy).capacity, 0);
    assert.equal(vectorStorage(source).owners, 1);
    assert.equal(vectorLength(source), n);
    assert.equal(releaseVector(source).length, n);
    assert.deepEqual(releaseVector(copy), []);
  });

  for (const family of ["Map", "Set"]) {
    test(`clearing a shared ${family} reserves only an empty table without visiting ${n} entries`, () => {
      const source = collection(family, "New", []);
      for (let i = 0; i < n; i++)
        collection(family, "Insert", [source, int(i), int(i)]);
      const original = source.storage;
      const copy = cloneValue(source);
      const map = family === "Map";
      const layouts = new ManagedLayouts([
        { id: 0, slot_bytes: "8", kind: "scalar" },
        map
          ? { id: 1, slot_bytes: "8", kind: "map", key: 0, value: 0 }
          : { id: 1, slot_bytes: "8", kind: "set", element: 0 },
      ]);
      const width = map ? 16n : 8n;
      const retained = BigInt(original.capacity) * width;
      const fresh = BigInt(INITIAL_CAPACITY) * width;
      let visits = 0;
      for (const entry of original.entries.values()) {
        const key = entry.key;
        Object.defineProperty(entry, "key", {
          get() {
            visits++;
            return key;
          },
        });
      }
      for (const limit of [retained + fresh - 1n, retained + fresh]) {
        const budget = new ManagedBudget(layouts, limit);
        const snapshot = budget.retain({ value: source, type: 1 });
        const writer = budget.retain({ value: copy, type: 1 });
        copy.prepareMutation = (...args) =>
          budget.checkMapMutation(copy, 1, ...args);
        const clear = () => collection(family, "Clear", [copy]);
        if (limit === retained + fresh - 1n) {
          assert.throws(clear, HeapExceeded);
          assert.equal(copy.storage, original);
          assert.equal(original.owners, 2);
          assert.equal(budget.liveBytes, retained);
        } else {
          assert.equal(clear(), copy);
          assert.equal(copy.storage.capacity, INITIAL_CAPACITY);
          assert.equal(copy.storage.entries.size, 0);
          assert.equal(original.owners, 1);
          assert.equal(budget.liveBytes, limit);
        }
        writer.release();
        assert.equal(budget.liveBytes, retained);
        snapshot.release();
        assert.equal(budget.liveBytes, 0n);
      }
      assert.equal(visits, 0);
      assert.equal(releaseMap(source).length, n);
      assert.deepEqual(releaseMap(copy), []);
    });
  }

  test(`retaining ${n} plain vector aliases allocates no backing`, () => {
    const work = elementWork(0);
    const source = vector(
      work.watch(Array.from({ length: n }, (_, i) => int(i))),
    );
    const storage = vectorStorage(source);
    const aliases = Array.from({ length: n }, () => cloneValue(source));
    assert.equal(storage.owners, n + 1);
    for (const alias of aliases) {
      assert.equal(vectorStorage(alias), storage);
      assert.deepEqual(releaseVector(alias), []);
    }
    assert.equal(releaseVector(source).length, n);
  });

  test(`copying ${n} Rc slots retains no child before a write`, () => {
    const cell = { refs: 2 * n, dying: false };
    const rc = () => ({ kind: "rc", cell, closed: false });
    const source = vector(Array.from({ length: n }, rc));
    const map = collection("Map", "New", []);
    for (let i = 0; i < n; i++)
      collection("Map", "Insert", [map, int(i), rc()]);
    const copy = cloneValue(source);
    const alias = cloneValue(map);
    assert.equal(cell.refs, 2 * n);
    assert.equal(alias.storage, map.storage);
    mutableVector(copy);
    assert.equal(cell.refs, 3 * n);
    mutableVector(copy);
    assert.equal(cell.refs, 3 * n);
    collection("Map", "Insert", [alias, int(n), int(1)]);
    assert.equal(cell.refs, 4 * n);
    assert.equal(map.storage.entries.size, n);
    assert.equal(alias.storage.entries.size, n + 1);
    assert.notEqual(alias.storage, map.storage);
    assert.equal(releaseMap(map).length, n);
    assert.equal(releaseMap(alias).length, n + 1);
  });

  test(`retaining a ${n}-entry set snapshot visits no slot`, () => {
    const source = collection("Set", "New", []);
    for (let i = 0; i < n; i++) collection("Set", "Insert", [source, int(i)]);
    let visited = 0;
    const entries = source.storage.entries;
    for (const entry of entries.values()) {
      const key = entry.key;
      Object.defineProperty(entry, "key", {
        get() {
          visited++;
          return key;
        },
      });
    }
    const copy = cloneValue(source);
    assert.equal(visited, 0);
    assert.equal(copy.storage, source.storage);
    const forward = [];
    let position = int(0);
    for (let i = 0; i < n; i++) {
      const row = collection("Set", "CursorNext", [copy, position]);
      assert.equal(row.tag, 0);
      const [next, key] = row.payload[0].fields;
      forward.push(key.value);
      position = next;
    }
    assert.equal(collection("Set", "CursorNext", [copy, position]).tag, 1);
    assert.equal(visited, n);
    assert.equal(new Set(forward).size, n);
    position = int(-1);
    for (let i = n - 1; i >= 0; i--) {
      const row = collection("Set", "CursorNext", [copy, position]);
      const [next, key] = row.payload[0].fields;
      assert.equal(key.value, forward[i]);
      position = next;
    }
    assert.equal(collection("Set", "CursorNext", [copy, position]).tag, 1);
    assert.equal(visited, 2 * n);
    assert.deepEqual(releaseMap(source), []);
    assert.equal(releaseMap(copy).length, n);
  });

  test(`capturing ${n} strings retains only the vector`, () => {
    const source = vector(
      Array.from({ length: n }, (_, i) => stringValue(String(i))),
    );
    let clones = 0;
    for (const text of source.items) {
      const clone = text.clone.bind(text);
      text.clone = () => {
        clones++;
        return clone();
      };
    }
    const capture = cloneValue({
      kind: "closure",
      entries: [],
      specialization: null,
      environment: source,
    });
    assert.equal(clones, 0);
    assert.equal(vectorStorage(source).owners, 2);
    assert.equal(vectorStorage(capture.environment), vectorStorage(source));
  });
}

test("clear preserves a unique vector's capacity but a shared clear sheds even unused slots", () => {
  const value = vector([int(1), int(2)]);
  const backing = vectorStorage(value);
  takeVectorEnd(value, false);
  const clearing = collectionOperation(
    {},
    { family: "Vector", operation: "Clear" },
    [value],
    [],
    null,
  );
  const release = clearing.next().value;
  assert.equal(release.kind, "release");
  assert.deepEqual(release.retained, [int(2)]);
  assert.equal(clearing.next().value, value);
  assert.equal(vectorStorage(value), backing);
  assert.equal(backing.capacity, 2);
  const copy = cloneValue(value);
  assert.equal(collection("Vector", "Clear", [copy]), copy);
  assert.equal(vectorStorage(copy).capacity, 0);
  assert.equal(backing.owners, 1);
  assert.equal(backing.capacity, 2);
  assert.deepEqual(releaseVector(value), []);
  assert.deepEqual(releaseVector(copy), []);
});

test("a partially advanced cursor drains linearly after becoming unique", () => {
  const swap = resolveRuntime({ family: "Vector", detail: "Swap" }).shim;
  const read = resolveRuntime({ family: "Vector", detail: "Index" }).shim;
  for (const n of [32, 128]) {
    const work = elementWork(7 * n);
    const values = vector(
      work.watch(Array.from({ length: n }, (_, i) => int(i))),
    );
    const cursor = cloneValue(values);
    assert.equal(read({}, [cursor, int(0)]).value, 0n);
    releaseVector(values);
    for (let i = 1; i < n; i++) {
      swap({}, [cursor, int(0), int(1)]);
      assert.equal(takeVectorEnd(cursor, false).value, BigInt(i));
    }
    assert.equal(releaseVector(cursor)[0].value, 0n);
  }
});

for (const n of [32, 128]) {
  test(`a shared map of ${n} vectors copies just its table on the first insert`, () => {
    const table = collection("Map", "New", []);
    const original = table.storage;
    for (let i = 0; i < n; i++)
      collection("Map", "Insert", [table, int(i), vector([int(i)])]);
    assert.equal(table.storage, original);
    const [slot, { key: firstKey, value: first }] = [...original.entries].sort(
      ([left], [right]) => left - right,
    )[0];
    const inner = vectorStorage(first);
    let visits = 0;
    const watch = (entries) => {
      const iterate = entries[Symbol.iterator].bind(entries);
      entries[Symbol.iterator] = function* () {
        for (const pair of iterate()) {
          visits++;
          yield pair;
        }
      };
    };
    watch(original.entries);
    const writer = cloneValue(table);
    const cursor = cloneValue(table);
    assert.equal(visits, 0);
    assert.equal(inner.owners, 1);
    collection("Map", "Insert", [writer, int(n), vector([])]);
    assert.equal(visits, n);
    assert.equal(inner.owners, 2);
    const detached = writer.storage;
    assert.notEqual(detached, original);
    const child = detached.entries.get(slot).value;
    assert.equal(vectorStorage(child), inner);
    watch(detached.entries);
    collection("Map", "Insert", [writer, int(n + 1), vector([])]);
    assert.equal(writer.storage, detached);
    assert.equal(visits, n);
    mutableVector(child).items[0] = int(42);
    assert.equal(inner.owners, 1);
    const row = collection("Map", "CursorNext", [cursor, int(0)]);
    const [next, key, read] = row.payload[0].fields;
    assert.equal(next.value, BigInt(slot + 1));
    assert.equal(key.value, firstKey.value);
    assert.equal(vectorStorage(read), inner);
    assert.equal(inner.owners, 2);
    assert.equal(vectorElement(read, 0).value, firstKey.value);
    assert.equal(vectorElement(child, 0).value, 42n);
    assert.deepEqual(releaseMap(cursor), []);
    releaseVector(read);
    for (const owner of [table, writer])
      for (const { value } of releaseMap(owner)) releaseVector(value);
    assert.equal(inner.owners, 0);
  });
}

test("vector refill preserves the backing and logical order after a front removal", () => {
  const first = stringValue("moved");
  const last = stringValue("last");
  const value = vector([int(0), first, last]);
  const storage = vectorStorage(value);
  takeVectorEnd(value, false);
  const [, opened] = collection("Vector", "OpenSlot", [value, int(0)]).fields;
  assert.equal(opened.fields[1], first);
  assert.equal(vectorLength(value), 1);
  assert.equal(vectorElement(value, 0), last);
  collection("Vector", "RefillSlot", [value, ...opened.fields]);
  assert.equal(vectorStorage(value), storage);
  assert.deepEqual(releaseVector(value), [first, last]);
  first.release();
  last.release();
});

test("a failed open leaves the shared backing and its owners intact", () => {
  const value = vector([int(1)]);
  const alias = cloneValue(value);
  assert.throws(
    () => collection("Vector", "OpenSlot", [value, int(1)]),
    /out of bounds/,
  );
  assert.equal(vectorStorage(value), vectorStorage(alias));
  assert.deepEqual(releaseVector(alias), []);
  assert.deepEqual(releaseVector(value), [int(1)]);

  const map = collection("Map", "New", []);
  collection("Map", "Insert", [map, int(1), int(2)]);
  const copy = cloneValue(map);
  const [, missing] = collection("Map", "TryOpenSlot", [map, int(2)]).fields;
  assert.equal(missing.tag, 1);
  assert.throws(
    () => collection("Map", "OpenSlot", [map, int(2)]),
    /key not found/,
  );
  assert.equal(map.storage, copy.storage);
  assert.deepEqual(releaseMap(map), []);
  assert.deepEqual(
    releaseMap(copy).map(({ key, value }) => [key, value]),
    [[int(1), int(2)]],
  );
});

test("map extraction waits for the probe and refill makes no callbacks", () => {
  const map = collection("Map", "New", []);
  const key = int(1);
  const value = vector([int(2)]);
  collection("Map", "Insert", [map, key, value]);
  const probe = collectionOperation(
    { value_capabilities: [{ callable: 3 }, { callable: 4 }] },
    { handler: "collection", family: "Map", operation: "OpenSlot" },
    [map, int(1)],
    [0, 1],
  );
  assert.equal(probe.next().value.callee, 3);
  assert.equal(map.storage.entries.size, 1);
  assert.equal(probe.next(int(1)).value.callee, 4);
  assert.equal(map.storage.entries.size, 1);
  const [, opened] = probe.next({ kind: "bool", value: true }).value.fields;
  assert.equal(map.storage.entries.size, 0);
  assert.equal(opened.fields[1], key);
  assert.equal(opened.fields[2], value);
  const refill = collectionOperation(
    { value_capabilities: [] },
    { handler: "collection", family: "Map", operation: "RefillSlot" },
    [map, ...opened.fields],
    [],
  );
  assert.deepEqual(refill.next(), { done: true, value: map });
  assert.equal(map.storage.tombstones.size, 0);
  const [, other] = collection("Map", "TryOpenSlot", [map, int(1)]).fields;
  assert.equal(other.payload[0].fields[2], value);
  // On a callback fault the callee cleans up the element, and the caller
  // owns only the original key and the now vacant table.
  assert.deepEqual(releaseMap(map), []);
  assert.deepEqual(releaseVector(value), [int(2)]);
});

test("hot observation counts actual retains, copies and cursor visits", () => {
  const layouts = new ManagedLayouts([
    { id: 0, slot_bytes: "8", kind: "scalar" },
    { id: 1, slot_bytes: "8", kind: "vector", element: 0 },
    { id: 2, slot_bytes: "8", kind: "map", key: 0, value: 0 },
  ]);
  const observe = (setting) =>
    new RuntimeObservation(
      setting,
      { queueDepth: 0, runnableActors: () => 0 },
      () => layouts.measure([]),
      new Map(),
    );
  const hot = observe("hot");
  const cold = observe("0");
  layouts.enableCounters(hot);
  const list = vector([int(1), int(2)]);
  layouts.produced({ value: list, type: 1 });
  const map = collection("Map", "New", []);
  collection("Map", "Insert", [map, int(0), int(1)]);
  layouts.produced({ value: map, type: 2 });
  mutableVector(cloneValue(list));
  collection("Map", "Insert", [cloneValue(map), int(1), int(2)]);
  const cursor = collection("Map", "CursorNext", [map, int(0)]);
  collection("Map", "CursorNext", [map, cursor.payload[0].fields[0]]);
  for (const [key, expected] of Object.entries({
    retains_total: 2n,
    detaches_total: 2n,
    copied_elements_total: 3n,
    copied_bytes_total: 32n,
    traversed_slots_total: 2n + 2n * BigInt(map.storage.capacity),
  })) {
    const name = "collection." + key;
    assert.equal(hot.read(name), expected, name);
    assert.ok(hot.series().split("\n").includes(name));
    assert.ok(hot.scrape().includes(`\ncollection_${key} ${expected}\n`));
    assert.equal(cold.read(name), -1n);
    assert.ok(!cold.scrape().includes("collection_" + key));
  }
});

test("a trace shows only the first levels of a deeply nested value", () => {
  let tree = vector([int(7)]);
  for (let level = 0; level < 100_000; level += 1) tree = vector([tree]);
  let shown = toJsonValue(tree);
  let levels = 0;
  while (Array.isArray(shown)) {
    shown = shown[0];
    levels += 1;
  }
  assert.equal(shown, "...");
  assert.equal(levels, 64);
  assert.deepEqual(toJsonValue(vector([vector([int(7)])])), [[7]]);
});

for (const lent of [false, true]) {
  test(`a map ${lent ? "copies a key that an older package lends" : "takes the key it is given"}`, () => {
    const pkg = {
      value_capabilities: [
        { capability: "Hash", ty: "string" },
        { capability: "Eq", ty: "string" },
      ],
    };
    const table = collection("Map", "New", []);
    const insert = (key, value) =>
      collectionOperation(
        pkg,
        { handler: "collection", family: "Map", operation: "Insert" },
        [table, key, value],
        [0, 1],
        null,
        undefined,
        lent,
      );
    const counted = () => {
      const key = stringValue("key");
      const clone = key.clone.bind(key);
      const count = { key, copies: 0 };
      key.clone = () => {
        count.copies++;
        return clone();
      };
      return count;
    };
    const first = counted();
    assert.ok(insert(first.key, int(10)).next().done);
    const [stored] = table.storage.entries.values();
    assert.equal(first.copies, lent ? 1 : 0);
    assert.equal(stored.key === first.key, !lent);

    // An equal key keeps the stored one; only a key it was given is released.
    const equal = counted();
    const replacing = insert(equal.key, int(20));
    const release = replacing.next().value;
    assert.equal(release.kind, "release");
    assert.deepEqual(
      release.retained ?? [release.value],
      lent ? [int(10)] : [int(10), equal.key],
    );
    assert.ok(replacing.next().done);
    assert.equal(equal.copies, 0);
    const [kept] = table.storage.entries.values();
    assert.equal(kept.key, stored.key);
    assert.equal(kept.value.value, 20n);
  });
}
