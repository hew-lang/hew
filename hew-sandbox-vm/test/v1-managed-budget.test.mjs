import assert from "node:assert/strict";
import test from "node:test";
import {
  ManagedBudget,
  ManagedLayouts,
  HeapExceeded,
} from "../dist/interpreter/v1/managed-budget.js";
import {
  byteVectorValue,
  cloneValue,
  dynamicValue,
  mutableDynamic,
  releaseDynamic,
  mutableVector,
  releaseVector,
  stringValue,
  vectorStorage,
} from "../dist/interpreter/values.js";
import { Pipes } from "../dist/interpreter/v1/pipes.js";

const rows = [
  { id: 0, slot_bytes: "8", kind: "scalar" },
  { id: 1, slot_bytes: "8", kind: "string" },
  { id: 2, slot_bytes: "8", kind: "bytes" },
  { id: 3, slot_bytes: "8", kind: "vector", element: 0 },
];
const integer = (value) => ({ kind: "i64", value: BigInt(value) });

test("unbounded descriptor propagation does not acquire opaque payloads", () => {
  const layouts = new ManagedLayouts(
    [
      ...rows,
      {
        id: 4,
        slot_bytes: "8",
        kind: "provider",
        provider: "opaque",
        children: [],
      },
      { id: 5, slot_bytes: "16", kind: "aggregate", fields: [3, 4] },
    ],
    () => {
      throw new HeapExceeded();
    },
  );
  const values = { kind: "vector", elementType: "", items: [integer(7)] };
  const foreign = { kind: "record", typeId: "foreign", fields: [] };
  const value = {
    kind: "record",
    typeId: "wrapper",
    fields: [values, foreign],
  };
  layouts.stampGraph({ value, type: 5 });
  assert.equal(layouts.measure([{ value, type: 5 }]).live, 8n);
  assert.equal(layouts.type(values), 3);
  assert.equal(layouts.type(values.items[0]), 0);
  const bounded = new ManagedBudget(layouts, 64n);
  assert.throws(() => bounded.retain({ value, type: 5 }), HeapExceeded);
  assert.equal(bounded.liveBytes, 0n);
});

test("sealed start keys retain their typed fields until retry or disposal", () => {
  const layouts = new ManagedLayouts(
    [
      ...rows,
      { id: 4, kind: "handle", category: "actor", slot_bytes: "8" },
      { id: 5, kind: "variant", shape: 0, cases: [[4], [6]], slot_bytes: "16" },
      { id: 6, kind: "variant", shape: 1, cases: [[4], []], slot_bytes: "12" },
    ],
    undefined,
    [
      { runtime_tags: { StartErrorFull: 0, StartErrorStopping: 1 } },
      { runtime_tags: { OptionSome: 0, OptionNone: 1 } },
    ],
  );
  assert.equal(layouts.needsAdoption(5), true);
  assert.equal(layouts.needsAdoption(6), true);
  const keys = {
    kind: "start_keys",
    owner: "supervisor:1",
    declaration: 0,
    spawn: 1,
    keys: [stringValue("abc"), integer(5)],
    types: [1, 0],
  };
  const root = { value: keys, type: 4 };
  assert.throws(() => cloneValue(keys), /cannot be copied/);
  const budget = new ManagedBudget(layouts, 19n);
  const lease = budget.retain(root);
  assert.equal(budget.liveBytes, 19n);
  lease.release();
  assert.equal(budget.liveBytes, 0n);
});

test("managed aliases charge backing once per retaining incarnation", () => {
  const layouts = new ManagedLayouts(rows);
  const source = new ManagedBudget(layouts, 3n);
  const recipient = new ManagedBudget(layouts, 3n);
  const value = stringValue("abc");
  const first = source.retain({ value, type: 1 });
  const alias = source.retain({ value: cloneValue(value), type: 1 });
  const destination = recipient.retain({ value: cloneValue(value), type: 1 });
  assert.equal(source.liveBytes, 3n);
  assert.equal(recipient.liveBytes, 3n);
  first.release();
  assert.equal(source.liveBytes, 3n);
  alias.release();
  assert.equal(source.liveBytes, 0n);
  assert.equal(recipient.liveBytes, 3n);
  destination.release();
  assert.equal(recipient.liveBytes, 0n);
});

test("managed recipient acquisition rolls back the complete typed graph", () => {
  const layouts = new ManagedLayouts(rows);
  const recipient = new ManagedBudget(layouts, 19n);
  const live = recipient.retain({ value: stringValue("ok"), type: 1 });
  assert.throws(
    () =>
      recipient.retainMany([
        { value: stringValue("aa"), type: 1 },
        { value: byteVectorValue([integer(1)]), type: 2 },
      ]),
    HeapExceeded,
  );
  assert.equal(recipient.liveBytes, 2n);
  live.release();
  assert.equal(recipient.liveBytes, 0n);
});

test("each retain of one ownership root requires its matching release", () => {
  const root = { value: stringValue("abc"), type: 1, slots: true };
  const budget = new ManagedBudget(new ManagedLayouts(rows), 11n);
  const first = budget.retain(root);
  const second = budget.retain(root);
  first.release();
  first.release();
  assert.equal(budget.liveBytes, 11n);
  second.release();
  assert.equal(budget.liveBytes, 0n);
});

test("retaining and releasing a live backing alias never revisits its elements", () => {
  const value = { kind: "vector", elementType: "", items: [integer(1)] };
  const backing = vectorStorage(value);
  const budget = new ManagedBudget(new ManagedLayouts(rows), 8n);
  const first = budget.retain({ value, type: 3 });
  Object.defineProperty(backing, "items", {
    get() {
      assert.fail("an existing backing owns its already-acquired children");
    },
  });
  const second = budget.retain({ value: { ...value }, type: 3 });
  first.release();
  assert.equal(budget.liveBytes, 8n);
  second.release();
  assert.equal(budget.liveBytes, 0n);
});

test("final creator membership release retires a cyclic typed backing graph", () => {
  const layouts = new ManagedLayouts([
    ...rows,
    { id: 4, slot_bytes: "16", kind: "aggregate", fields: [1, 5] },
    { id: 5, slot_bytes: "8", kind: "shared", payload: 4, weak: false },
  ]);
  const cell = {
    value: null,
    refs: 2,
    weak: 0,
    dying: false,
    owner: null,
    typeName: "",
  };
  const value = { kind: "rc", cell, closed: false };
  cell.value = {
    kind: "record",
    typeId: "",
    fields: [stringValue("abc"), value],
  };
  const budget = new ManagedBudget(layouts, 19n);
  const creator = budget.retain({ value, type: 5 });
  const alias = budget.retain({ value: { ...value }, type: 5 });
  alias.release();
  assert.equal(budget.liveBytes, 19n);
  creator.release();
  assert.equal(budget.liveBytes, 0n);
});

test("zero permits primitive SSA values but refuses a stored scalar slot", () => {
  const budget = new ManagedBudget(new ManagedLayouts(rows), 0n);
  const scalar = budget.retain({ value: integer(7), type: 0 });
  assert.equal(budget.liveBytes, 0n);
  assert.throws(
    () => budget.retain({ value: integer(7), type: 0, slots: true }),
    HeapExceeded,
  );
  scalar.release();
  assert.equal(budget.liveBytes, 0n);
});

test("managed capacity multiplication refuses u64 overflow without acquisition", () => {
  const layouts = new ManagedLayouts([
    { id: 0, slot_bytes: "18446744073709551615", kind: "scalar" },
    { id: 1, slot_bytes: "8", kind: "vector", element: 0 },
  ]);
  const budget = new ManagedBudget(layouts, 0xffffffffffffffffn);
  const value = {
    kind: "vector",
    elementType: "",
    items: [integer(1), integer(2)],
  };
  vectorStorage(value);
  assert.throws(() => budget.retain({ value, type: 1 }), HeapExceeded);
  assert.equal(budget.liveBytes, 0n);
});

test("managed stream admission faults the recipient without consuming refused input", () => {
  const pipes = new Pipes();
  const pair = pipes.create("quota", 3);
  const sink = pipes.extract(pair, "sink");
  const stream = pipes.extract(pair, "stream");
  const budget = new ManagedBudget(new ManagedLayouts(rows), 20n);
  let faults = 0;
  pipes.bind(stream, {
    owner: budget,
    acquire: (item) => {
      const lease = budget.retain({
        value: item.value,
        type: 1,
        slots: true,
        identity: item,
      });
      return () => lease.release();
    },
    refused: () => {
      faults++;
    },
  });
  const statuses = [];
  const accepted = stringValue("aa");
  const second = stringValue("bb");
  const refused = stringValue("cc");
  pipes.send(sink, accepted, false, (status) => statuses.push(status));
  pipes.send(sink, second, false, (status) => statuses.push(status));
  pipes.send(sink, refused, false, (status) => statuses.push(status));
  assert.deepEqual(statuses, [0, 0, 1]);
  assert.equal(faults, 1);
  assert.equal(refused.value, "cc");
  assert.equal(budget.liveBytes, 20n);
  assert.deepEqual(pipes.close(stream), [accepted, second]);
  // Payloads stay owned until their actual asynchronous drain completes.
  assert.equal(budget.liveBytes, 20n);
  pipes.finishClose(stream);
  assert.equal(budget.liveBytes, 0n);
});

test("managed stream waiting admission keeps producer ownership until a slot opens", () => {
  const pipes = new Pipes();
  const pair = pipes.create("waiting", 1);
  const sink = pipes.extract(pair, "sink");
  const stream = pipes.extract(pair, "stream");
  const budget = new ManagedBudget(new ManagedLayouts(rows), 20n);
  let acquisitions = 0;
  pipes.bind(stream, {
    owner: budget,
    acquire: (item) => {
      acquisitions++;
      const lease = budget.retain({
        value: item.value,
        type: 1,
        slots: true,
        identity: item,
      });
      return () => lease.release();
    },
    refused: () => assert.fail("admitted values fit the receiver"),
  });
  const statuses = [];
  pipes.send(sink, stringValue("aa"), true, (status) => statuses.push(status));
  pipes.send(sink, stringValue("bb"), true, (status) => statuses.push(status));
  assert.deepEqual(statuses, [0]);
  assert.equal(acquisitions, 1);
  assert.equal(budget.liveBytes, 10n);
  let release;
  pipes.receive(stream, false, (value, fault, released) => {
    assert.equal(value.value, "aa");
    assert.equal(fault, null);
    release = released;
  });
  assert.deepEqual(statuses, [0, 0]);
  assert.equal(acquisitions, 2);
  assert.equal(budget.liveBytes, 20n);
  release();
  assert.equal(budget.liveBytes, 10n);
  pipes.close(stream);
  pipes.finishClose(stream);
  assert.equal(budget.liveBytes, 0n);
});

test("a refused machine-state claim preserves the queued state and its receipt", () => {
  const pipes = new Pipes();
  const pair = pipes.create("watch", 1);
  const sink = pipes.extract(pair, "sink");
  const source = pipes.extract(pair, "stream");
  pipes.freePair(pair);
  let releases = 0;
  pipes.bind(source, {
    owner: {},
    acquire: () => () => releases++,
    refused: () => assert.fail("the state fits its owner"),
  });
  const state = integer(7);
  pipes.send(sink, state, false, (status) => assert.equal(status, 0));
  const first = pipes.watchStateReader(source);
  assert.throws(
    () =>
      pipes.claimWatchState(first, true, () => {
        throw new HeapExceeded();
      }),
    HeapExceeded,
  );
  pipes.close(first);
  pipes.finishClose(first);
  assert.equal(releases, 0);
  const second = pipes.watchStateReader(source);
  assert.ok(
    pipes.claimWatchState(second, true, (item) => assert.equal(item, state)),
  );
  assert.equal(releases, 1);
});

test("a deep shared payload has the same size in a gauge and an actor budget", () => {
  const layouts = new ManagedLayouts([
    { id: 0, slot_bytes: "8", kind: "vector", element: 0 },
    { id: 1, slot_bytes: "8", kind: "string" },
  ]);
  let value = { kind: "vector", elementType: "", items: [] };
  for (let i = 0; i < 20_000; i++)
    value = { kind: "vector", elementType: "", items: [value] };
  const root = { value, type: 0 };
  const bytes = 20_000n * 8n;
  assert.equal(layouts.measure([root, { ...root }]).live, bytes);
  const budget = new ManagedBudget(layouts, bytes);
  const lease = budget.retain(root);
  assert.equal(budget.liveBytes, bytes);
  assert.throws(
    () => budget.retain({ value: stringValue("xx"), type: 1 }),
    HeapExceeded,
  );
  const ascii = budget.retain({ value: stringValue("x"), type: 1 });
  assert.equal(budget.liveBytes, bytes);
  ascii.release();
  lease.release();
  assert.equal(budget.liveBytes, 0n);
});

test("hot heap counters follow backing identity, growth and final release", () => {
  const layouts = new ManagedLayouts(rows);
  layouts.enableCounters();
  const root = {
    value: { kind: "vector", elementType: "", items: [integer(1)] },
    type: 3,
  };
  layouts.produced(root);
  const other = { value: cloneValue(root.value), type: 3 };
  layouts.produced(other);
  assert.deepEqual(layouts.measure([root, other]), {
    live: 8n,
    allocated: 8n,
    freed: 0n,
  });
  assert.deepEqual(layouts.measure([other]), {
    live: 8n,
    allocated: 8n,
    freed: 0n,
  });
  vectorStorage(other.value).capacity = 4;
  layouts.produced(other);
  // A temporary can be born and die between two samples.
  layouts.produced({ value: stringValue("abc"), type: 1 });
  assert.deepEqual(layouts.measure([]), {
    live: 0n,
    allocated: 35n,
    freed: 35n,
  });
  assert.deepEqual(layouts.measure([]), {
    live: 0n,
    allocated: 35n,
    freed: 35n,
  });
});

for (const n of [32, 128]) {
  test(`a budget for ${n} string slots admits a second alias only`, () => {
    const layouts = new ManagedLayouts([
      ...rows,
      { id: 4, slot_bytes: "8", kind: "vector", element: 1 },
    ]);
    const value = {
      kind: "vector",
      elementType: "",
      items: Array.from({ length: n }, () => stringValue("aa")),
    };
    const budget = new ManagedBudget(layouts, BigInt(n * 10));
    const first = budget.retain({ value, type: 4 });
    budget.check([{ value: layouts.copy(value, 4), type: 4 }]);
    const copy = cloneValue(value);
    const second = budget.retain({ value: copy, type: 4 });
    assert.equal(budget.liveBytes, BigInt(n * 10));
    assert.throws(
      () =>
        budget.checkMutation(
          copy,
          { ...copy, storage: { ...vectorStorage(copy), owners: 1 } },
          true,
        ),
      HeapExceeded,
    );
    first.release();
    assert.equal(budget.liveBytes, BigInt(n * 10));
    second.release();
    assert.equal(budget.liveBytes, 0n);
  });
}

for (const n of [32, 128]) {
  test(`transfer of ${n} string slots reuses immutable accounting until mutation`, () => {
    const layouts = new ManagedLayouts([
      ...rows,
      { id: 4, slot_bytes: "8", kind: "vector", element: 1 },
    ]);
    let reads = 0;
    const items = new Proxy(
      Array.from({ length: n }, () => stringValue("xx")),
      {
        get(array, property, receiver) {
          if (typeof property === "string" && /^\d+$/.test(property)) reads++;
          return Reflect.get(array, property, receiver);
        },
      },
    );
    const source = { kind: "vector", elementType: "", items };
    const copy = cloneValue(source);
    const root = { value: copy, type: 4 };
    const bytes = BigInt(n * 10);
    const recipient = new ManagedBudget(layouts, bytes);
    recipient.check([root]);
    const lease = recipient.retain(root);
    assert.equal(reads, n);
    assert.equal(recipient.liveBytes, bytes);
    lease.release();
    releaseVector(copy);
    const slots = mutableVector(source).items;
    slots[0].release();
    slots[0] = stringValue("xxx");
    const after = cloneValue(source);
    assert.throws(
      () => recipient.retain({ value: after, type: 4 }),
      HeapExceeded,
    );
    assert.equal(recipient.liveBytes, 0n);
  });

  test(`a map with ${n} occupied slots reserves one level before detaching`, () => {
    const layouts = new ManagedLayouts([
      ...rows,
      { id: 4, slot_bytes: "8", kind: "map", key: 0, value: 1 },
    ]);
    const capacity = n * 2;
    const storage = {
      owners: 1,
      capacity,
      tombstones: new Set(),
      entries: new Map(
        Array.from({ length: n }, (_, i) => [
          i,
          { key: integer(i), value: stringValue("xx") },
        ]),
      ),
    };
    const source = { kind: "map", storage };
    const bytes = BigInt(capacity * 16 + n * 2);
    const budget = new ManagedBudget(layouts, bytes);
    const first = budget.retain({ value: source, type: 4 });
    const copy = cloneValue(source);
    const second = budget.retain({ value: copy, type: 4 });
    assert.equal(budget.liveBytes, bytes);
    assert.throws(
      () => budget.checkMapMutation(copy, 4, storage),
      HeapExceeded,
    );
    assert.equal(copy.storage, storage);
    assert.equal(storage.owners, 2);
    assert.equal(budget.liveBytes, bytes);
    first.release();
    second.release();
    assert.equal(budget.liveBytes, 0n);
  });
}

test("a shared dynamic box charges one payload until a detach is admitted", () => {
  const layouts = new ManagedLayouts([
    ...rows,
    { id: 4, slot_bytes: "16", kind: "dynamic" },
  ]);
  layouts.enableCounters();
  const first = dynamicValue(0, true, integer(10), 0);
  const second = cloneValue(first);
  const roots = [first, second].map((value) => ({ value, type: 4 }));
  const tight = new ManagedBudget(layouts, 8n);
  const lease = tight.retainMany(roots);
  assert.equal(tight.liveBytes, 8n);
  tight.check([{ value: layouts.copy(first, 4), type: 4 }]);
  assert.throws(() => tight.check([layouts.detachedDynamic(second)]), HeapExceeded);
  assert.equal(first.storage, second.storage);
  assert.equal(first.storage.owners, 2);
  assert.equal(tight.liveBytes, 8n);
  lease.release();
  const roomy = new ManagedBudget(layouts, 16n);
  const leases = roots.map((root) => roomy.retain(root));
  assert.deepEqual(layouts.measure(roots), { live: 8n, allocated: 8n, freed: 0n });
  roomy.checkPayload(0n, [layouts.detachedDynamic(second)]);
  mutableDynamic(second);
  roomy.changed();
  assert.equal(roomy.liveBytes, 16n);
  assert.deepEqual(layouts.measure(roots), { live: 16n, allocated: 16n, freed: 0n });
  leases[0].release();
  releaseDynamic(first);
  assert.equal(roomy.liveBytes, 8n);
  leases[1].release();
  releaseDynamic(second);
  assert.equal(roomy.liveBytes, 0n);
  assert.deepEqual(layouts.measure([]), { live: 0n, allocated: 16n, freed: 16n });
});
