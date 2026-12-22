import assert from "node:assert/strict";
import test from "node:test";
import { runBytecode } from "../dist/interpreter/index.js";

const call = (family, args, result, to) => ({
  op: "runtime.call",
  family,
  args,
  result,
  result_shape: null,
  normal: { to, args: [] },
  unwind: null,
  span: null,
});

/** Print a line, then repeat a one-byte string `count` times. */
function repeatPackage(count) {
  return {
    schema_version: "hew.sandbox.bytecode.v1",
    hew_version: "0.15.0",
    compiler_version: "allocation-budget-test",
    profile: "sandbox-vm-export",
    entry: { function: 0, exit: "unit" },
    strings: ["before", "a"],
    bytes: [],
    regex_patterns: [],
    aggregates: [],
    variants: [],
    externs: [],
    suspend_kinds: [],
    value_capabilities: [],
    closures: [],
    vtables: [],
    runtime_families: [
      { id: 0, family: "Print", detail: { kind: "Str", newline: true } },
      { id: 1, family: "StringRepeat" },
    ],
    functions: [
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
              { op: "const.str", dst: 1, str: 1, span: null },
              { op: "const.int", dst: 2, value: String(count), ty: "i64", span: null },
            ],
            term: call(0, [{ value: 0, decision: "borrow" }], null, 1),
          },
          {
            id: 1,
            params: [],
            ops: [],
            term: call(
              1,
              [
                { value: 1, decision: "borrow" },
                { value: 2, decision: "copy" },
              ],
              { value: 3, own: "owned" },
              2,
            ),
          },
          {
            id: 2,
            params: [],
            ops: [],
            term: { op: "return", value: null, span: null },
          },
        ],
      },
    ],
  };
}

test("a run stops before it allocates more than its budget", async () => {
  const trace = await runBytecode(repeatPackage(1e12));
  assert.equal(trace.result, "budget_exhausted", JSON.stringify(trace));
  assert.equal(
    trace.final_state.runtime_failures[0].message,
    "allocation budget exhausted",
  );
  assert.deepEqual(trace.final_state.stdout, ["before\n"]);
});

test("each run has its own allocation budget", async () => {
  const options = { allocationBudget: 4096 };
  for (let run = 0; run < 3; run++) {
    const trace = await runBytecode(repeatPackage(1000), options);
    assert.equal(trace.result, "ok", JSON.stringify(trace));
  }
  const trace = await runBytecode(repeatPackage(5000), options);
  assert.equal(trace.result, "budget_exhausted");
});
