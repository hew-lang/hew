// Trait objects: `dyn.make` wraps a value with the vtable the checker
// selected, and `dyn.call` resolves the method through that vtable's slot.
//
// The package under test is the shape of this program, which prints
// `hello Ada` natively:
//
//     trait Greeter { fn greet(self) -> string; }
//     type English { name: string }
//     impl Greeter for English { fn greet(self) -> string { f"hello {self.name}" } }
//     fn speak(g: dyn Greeter) -> string { g.greet() }
//     fn main() { let e = English { name: "Ada" }; println(speak(e)); }

import assert from "node:assert/strict";
import test from "node:test";
import { runBytecode } from "../dist/interpreter/index.js";
import { resolveRuntime } from "../dist/interpreter/v1/shims.js";
import {
  cloneValue,
  dynamicValue,
  mutableDynamic,
  releaseDynamic,
  releaseVector,
  vectorStorage,
} from "../dist/interpreter/values.js";

const PRINT_LN = { id: 0, family: "Print", detail: { kind: "Str", newline: true } };
const CONCAT = { id: 1, family: "StringConcat" };

/// `vtables` carries one entry per trait implementation. `slot` is the
/// checker's own index for the method, `callee` the function that implements
/// it, and `receiver` how the wrapped value reaches that function's `self`.
function traitPackage(options = {}) {
  const vtables = options.vtables ?? [
    { id: 0, slots: [{ slot: 3, method: "greet", callee: 1, receiver: options.receiver ?? "borrow" }] }
  ];
  const callSlot = options.callSlot ?? 3;

  return {
    schema_version: "hew.sandbox.bytecode.v1",
    hew_version: "0.15.0-rc5",
    compiler_version: "trait-object-test",
    profile: "sandbox-vm-export",
    entry: { function: 0, exit: "unit" },
    strings: ["Ada", "hello "],
    bytes: [],
    regex_patterns: [],
    aggregates: [{ id: 0, name: "English", fields: ["name"] }],
    variants: [],
    runtime_families: [PRINT_LN, CONCAT],
    externs: [],
    suspend_kinds: [],
    value_capabilities: [],
    closures: [],
    vtables,
    functions: [
      // main: build the record, wrap it as a trait object, hand it to speak.
      {
        id: 0,
        name: "main",
        params: [],
        entry: 0,
        places: [],
        blocks: [
          {
            id: 0,
            params: [],
            ops: [
              { op: "const.str", dst: 0, str: 0, span: null },
              { op: "aggregate.make", dst: 1, shape: 0, fields: [0], span: null },
              { op: "dyn.make", dst: 2, vtable: 0, value: 1, span: null }
            ],
            term: {
              op: "call",
              callee: 2,
              args: [{ value: 2, decision: "move" }],
              result: { value: 3, own: "owned" },
              normal: { to: 1, args: [] },
              unwind: null,
              span: null
            }
          },
          {
            id: 1,
            params: [],
            ops: [],
            term: {
              op: "runtime.call",
              family: 0,
              args: [{ value: 3, decision: "borrow" }],
              result: null,
              result_shape: null,
              normal: { to: 2, args: [] },
              unwind: null,
              span: null
            }
          },
          { id: 2, params: [], ops: [], term: { op: "return", value: null, span: null } }
        ]
      },
      // English::greet(self) -> string
      {
        id: 1,
        name: "English::greet",
        params: [{ value: 0, own: "owned" }],
        entry: 0,
        places: [],
        blocks: [
          {
            id: 0,
            params: [],
            ops: [
              { op: "const.str", dst: 1, str: 1, span: null },
              { op: "aggregate.project_copy", dst: 2, shape: 0, aggregate: 0, field: 0, span: null }
            ],
            term: {
              op: "runtime.call",
              family: 1,
              args: [
                { value: 1, decision: "borrow" },
                { value: 2, decision: "borrow" }
              ],
              result: { value: 3, own: "owned" },
              result_shape: null,
              normal: { to: 1, args: [] },
              unwind: null,
              span: null
            }
          },
          {
            id: 1,
            params: [],
            ops: [],
            term: { op: "return", value: { value: 3, decision: "move" }, span: null }
          }
        ]
      },
      // speak(g: dyn Greeter) -> string
      {
        id: 2,
        name: "speak",
        params: [{ value: 0, own: "owned" }],
        entry: 0,
        places: [],
        blocks: [
          {
            id: 0,
            params: [],
            ops: [],
            term: {
              op: "dyn.call",
              receiver: { value: 0, decision: "borrow" },
              slot: callSlot,
              args: [],
              result: { value: 1, own: "owned" },
              normal: { to: 1, args: [] },
              unwind: null,
              span: null
            }
          },
          {
            id: 1,
            params: [],
            ops: [],
            term: { op: "return", value: { value: 1, decision: "move" }, span: null }
          }
        ]
      }
    ]
  };
}

async function run(bytecode) {
  return await runBytecode(bytecode, {
    fixtureId: "trait-object",
    traceId: "trace:trait-object",
    replay: { seed: 1, step_budget: 1000, virtual_clock: { epoch_ms: 0, tick_ms: 1, current_ms: 0 }, inputs: [] }
  });
}

test("a dyn call reaches the implementation through its vtable slot", async () => {
  const trace = await run(traitPackage());

  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state.runtime_failures));
  assert.equal(trace.final_state.stdout.join(""), "hello Ada\n");
  assert.equal(trace.final_state.exit_code, 0);
});

test("the slot number is matched, not used as a position in the slot array", async () => {
  // Two slots in an order that does not match their numbers: resolving by
  // position would call the wrong method.
  const trace = await run(
    traitPackage({
      vtables: [
        {
          id: 0,
          slots: [
            { slot: 7, method: "other", callee: 0, receiver: "borrow" },
            { slot: 3, method: "greet", callee: 1, receiver: "borrow" }
          ]
        }
      ]
    })
  );

  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state.runtime_failures));
  assert.equal(trace.final_state.stdout.join(""), "hello Ada\n");
});

test("a dyn call rejects a missing vtable slot", async () => {
  const trace = await run(traitPackage({ callSlot: 9 }));

  assert.equal(trace.result, "runtime_failure");
  assert.deepEqual(trace.final_state.stdout, []);
});

test("only a shared trait object can be copied out of a place", async () => {
  // Take a copy of the trait object out of a place, then overwrite the place
  // with a different one. The copy must still carry the record it was made
  // from: if `load.copy` aliased the cell, `speak` would read the new name.
  const pkg = traitPackage();
  pkg.strings = ["Ada", "hello ", "Grace"];
  const main = pkg.functions[0];
  main.places = [{ id: 0, origin: "local" }];
  main.blocks[0].ops = [
    { op: "const.str", dst: 0, str: 0, span: null },
    { op: "aggregate.make", dst: 1, shape: 0, fields: [0], span: null },
    { op: "dyn.make", dst: 2, vtable: 0, value: 1, span: null },
    { op: "alloc_place", place: 0, span: null },
    { op: "store.init", place: 0, value: 2, span: null },
    { op: "load.copy", dst: 4, place: 0, span: null },
    { op: "const.str", dst: 5, str: 2, span: null },
    { op: "aggregate.make", dst: 6, shape: 0, fields: [5], span: null },
    { op: "dyn.make", dst: 7, vtable: 0, value: 6, span: null },
    { op: "store.assign", place: 0, value: 7, span: null }
  ];
  main.blocks[0].term = {
    op: "call",
    callee: 2,
    args: [{ value: 4, decision: "move" }],
    result: { value: 3, own: "owned" },
    normal: { to: 1, args: [] },
    unwind: null,
    span: null
  };

  const plain = await run(pkg);
  assert.equal(plain.result, "runtime_failure");
  assert.deepEqual(plain.final_state.stdout, []);

  pkg.vtables[0].shared = true;
  const trace = await run(pkg);
  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state.runtime_failures));
  assert.equal(trace.final_state.stdout.join(""), "hello Ada\n");

  // Negative control: reading the place back after the assignment does see the
  // new value, so the case above is the copy being independent and not the
  // store failing to land.
  const aliased = structuredClone(pkg);
  aliased.functions[0].blocks[0].term.args = [{ value: 8, decision: "move" }];
  aliased.functions[0].blocks[0].ops.push({
    op: "load.take",
    dst: 8,
    place: 0,
    span: null
  });
  const after = await run(aliased);
  assert.equal(after.result, "ok", JSON.stringify(after.final_state.runtime_failures));
  assert.equal(after.final_state.stdout.join(""), "hello Grace\n");
});

test("the slot's receiver decision is what reaches self", async () => {
  // Two `dyn.call`s on the same trait object in one activation. Under a
  // `borrow` receiver the object survives the first call; under `move` the
  // first call consumes it, so the second read fails rather than quietly
  // seeing a spent value.
  const twice = async (receiver) => {
    const pkg = traitPackage({ receiver });
    pkg.functions[0].blocks = [
      {
        id: 0,
        params: [],
        ops: [
          { op: "const.str", dst: 0, str: 0, span: null },
          { op: "aggregate.make", dst: 1, shape: 0, fields: [0], span: null },
          { op: "dyn.make", dst: 2, vtable: 0, value: 1, span: null }
        ],
        term: {
          op: "dyn.call",
          receiver: { value: 2, decision: "borrow" },
          slot: 3,
          args: [],
          result: { value: 3, own: "owned" },
          normal: { to: 1, args: [] },
          unwind: null,
          span: null
        }
      },
      {
        id: 1,
        params: [],
        ops: [],
        term: {
          op: "dyn.call",
          receiver: { value: 2, decision: "borrow" },
          slot: 3,
          args: [],
          result: { value: 4, own: "owned" },
          normal: { to: 2, args: [] },
          unwind: null,
          span: null
        }
      },
      {
        id: 2,
        params: [],
        ops: [],
        term: {
          op: "runtime.call",
          family: 0,
          args: [{ value: 4, decision: "borrow" }],
          result: null,
          result_shape: null,
          normal: { to: 3, args: [] },
          unwind: null,
          span: null
        }
      },
      { id: 3, params: [], ops: [], term: { op: "return", value: null, span: null } }
    ];
    return await run(pkg);
  };

  // `borrow` is what the emitter records for these methods today.
  const borrowed = await twice("borrow");
  assert.equal(borrowed.result, "ok", JSON.stringify(borrowed.final_state.runtime_failures));
  assert.equal(borrowed.final_state.stdout.join(""), "hello Ada\n");

  // A `copy` receiver also leaves the object usable: the callee got a clone.
  const copied = await twice("copy");
  assert.equal(copied.result, "ok", JSON.stringify(copied.final_state.runtime_failures));
  assert.equal(copied.final_state.stdout.join(""), "hello Ada\n");

  // A `move` receiver consumes the trait object, so the second call has
  // nothing left to read.
  const moved = await twice("move");
  assert.equal(moved.result, "runtime_failure");
});

test("shared reads and copies never clone the payload and two writes clone it once", () => {
  for (const n of [16, 64]) {
    // The nested vector gets one extra owner for every concrete record clone.
    const history = { kind: "vector", elementType: "i64", items: [] };
    const backing = vectorStorage(history);
    const value = {
      kind: "record",
      typeId: "Counter",
      fields: [{ kind: "i64", value: 40n }, history],
    };
    const first = dynamicValue(0, true, value);
    const second = cloneValue(first);
    for (let i = 0; i < n; i++) {
      const alias = cloneValue(first);
      assert.equal(alias.storage.value.fields[0].value, 40n);
      assert.equal(second.storage.value.fields[0].value, 40n);
      assert.equal(backing.owners, 1);
      assert.equal(releaseDynamic(alias), undefined);
    }
    for (const expected of [41n, 42n]) {
      const fields = mutableDynamic(second).fields;
      fields[0] = { kind: "i64", value: fields[0].value + 1n };
      assert.equal(second.storage.value.fields[0].value, expected);
      assert.equal(first.storage.value.fields[0].value, 40n);
      assert.equal(backing.owners, 2);
    }
    releaseVector(releaseDynamic(second).fields[1]);
    assert.equal(backing.owners, 1);
    assert.equal(releaseDynamic(second), undefined);
    releaseVector(releaseDynamic(first).fields[1]);
    assert.equal(backing.owners, 0);
  }
});

test("borrowed vector get exposes a plain object only while its slot owns it", () => {
  const payload = { kind: "i64", value: 42n };
  const owner = dynamicValue(0, false, payload);
  const values = { kind: "vector", elementType: "", items: [owner] };
  const host = { enumValue: (_shape, tag, fields) => ({ tag, fields }) };
  const read = (detail, index) =>
    resolveRuntime({ family: "Vector", detail }).shim(
      host, [values, { kind: "i64", value: index }], {},
    );
  assert.throws(() => read("Get", 0n), /dyn \(Trait \+ Clone\)/);
  assert.equal(read("GetBorrow", 0n).fields[0], owner);
  assert.equal(read("GetBorrow", 1n).tag, "OptionNone");
  assert.equal(releaseDynamic(releaseVector(values)[0]), payload);
});

test("erased dispatch calls the concrete Clone body only when detaching", async () => {
  const pkg = traitPackage();
  pkg.strings.push("Grace");
  pkg.managed_types = [
    { id: 0, kind: "string", slot_bytes: "8" },
    { id: 1, kind: "aggregate", shape: 0, fields: [0], slot_bytes: "8", clone_impl: 3 },
  ];
  pkg.vtables[0].shared = true;
  const main = pkg.functions[0].blocks[0];
  main.ops[1].definitions = [{ value: 1, own: "owned", managed_type: 1 }];
  main.ops.push({ op: "copy_value", source: 2, dst: 4, span: null });
  main.term.args[0].value = 4;
  pkg.functions.push({
    id: 3,
    name: "English::clone",
    params: [{ value: 0, own: "guaranteed", managed_type: 1 }],
    entry: 0,
    places: [],
    blocks: [{
      id: 0,
      params: [],
      ops: [
        { op: "const.str", dst: 1, str: 2, span: null },
        { op: "aggregate.make", dst: 2, shape: 0, fields: [1], span: null }
      ],
      term: { op: "return", value: { value: 2, decision: "move" }, span: null }
    }]
  });
  for (const receiver of ["borrow", "borrow_mut", "move"]) {
    pkg.vtables[0].slots[0].receiver = receiver;
    pkg.functions[2].blocks[0].term.receiver.decision = receiver;
    const trace = await run(pkg);
    assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
    assert.equal(trace.final_state.stdout.join(""),
      receiver === "borrow" ? "hello Ada\n" : "hello Grace\n");
  }
  // Invalid references and a function consuming its input are both refused
  // during admission, before the caller can observe any output.
  for (const invalid of [99, 2]) {
    pkg.managed_types[1].clone_impl = invalid;
    const trace = await run(pkg);
    assert.equal(trace.result, "sandbox_rejected");
    assert.equal(trace.final_state.step_count, 0);
  }
});
