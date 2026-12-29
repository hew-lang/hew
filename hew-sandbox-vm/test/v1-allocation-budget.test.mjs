import assert from "node:assert/strict";
import test from "node:test";
import {
  bridgesFromWasmModule,
  runBytecode,
  runProgram,
} from "../dist/interpreter/index.js";
import { loadTestWasm } from "./support/wasm-test-module.mjs";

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
    hew_version: "0.15.0-rc1",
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
              {
                op: "const.int",
                dst: 2,
                value: String(count),
                ty: "i64",
                span: null,
              },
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

// Each program repeats one operation that takes few steps for the bytes it uses.
const programs = {
  "printed output": `fn main() {
    let text = "x".repeat(20000);
    for _ in 0..1000 { print(text); }
}`,
  "string splitting": `fn main() {
    let text = "x".repeat(20000);
    for _ in 0..1000 { let parts = text.split(""); }
}`,
  "string replacement": `fn main() {
    let text = "x".repeat(1000);
    let wide = "y".repeat(1000000);
    let all = text.replace("x", wide);
}`,
  "map copies": `fn main() {
    var first: HashMap<i64, i64> = HashMap.new();
    for i in 0..200 { first.insert(i, i); }
    for i in 0..1000 {
        var copy = first;
        copy.insert(i, 0);
    }
}`,
};

test("operations that allocate in bulk count towards the budget", async (t) => {
  const wasmModule = await loadTestWasm(t);
  globalThis.__hewSandboxCompileToSandboxBytecode =
    wasmModule.compileToSandboxBytecode ??
    wasmModule.default?.compileToSandboxBytecode;
  t.after(() => {
    delete globalThis.__hewSandboxCompileToSandboxBytecode;
  });
  const options = {
    ...bridgesFromWasmModule(wasmModule),
    allocationBudget: 8 * 1024 * 1024,
  };
  for (const [name, source] of Object.entries(programs)) {
    await t.test(name, async () => {
      const result = await runProgram(source, "", undefined, options);
      assert.equal(
        result.status,
        "budget_exhausted",
        JSON.stringify(result).slice(0, 2000),
      );
      assert.equal(
        result.runtime_failures[0].message,
        "allocation budget exhausted",
      );
    });
  }
});

// The run's allocation budget is a browser limit, not the program's heap: it
// stops the run, while a length native refuses, or one a bounded actor cannot
// hold first, faults with HeapExceeded as it does natively.
const repeatLimits = {
  "a length native refuses faults the caller": {
    source: `fn main() {
    println("before");
    let text = "ab".repeat(4611686018427387904);
    println(text.len());
}`,
    status: "trap",
    stdout: "before\n",
    failure: "actor heap limit exceeded",
  },
  "a length past the run's budget stops the run": {
    source: `fn main() {
    println("before");
    let text = "ab".repeat(1000000000000);
    println(text.len());
}`,
    status: "budget_exhausted",
    stdout: "before\n",
    failure: "allocation budget exhausted",
  },
  "a length past the engine's longest string stops the run": {
    options: { allocationBudget: 2 ** 31 },
    source: `fn main() {
    println("before");
    let text = "a".repeat(600000000);
    println(text.len());
}`,
    status: "budget_exhausted",
    stdout: "before\n",
    failure: "allocation budget exhausted",
  },
  "a bounded actor with the smaller budget faults alone": {
    source: `#[max_heap(65536)]
actor Small {
    receive fn grow(count: i64) -> i64 {
        "ab".repeat(count).len()
    }
}

fn main() {
    let small = spawn Small;
    match small.grow(1000000) {
        .Err(.Trapped(info)) => println(f"trapped {info.kind:?}"),
        _ => println("admitted"),
    }
    stopped(small);
}`,
    stdout: "trapped HeapExceeded\n",
  },
  "an actor that cannot hold the result faults alone before the run's budget": {
    source: `#[max_heap(1073741824)]
actor Large {
    receive fn grow(count: i64) -> i64 {
        "ab".repeat(count).len()
    }
}

fn main() {
    println("before");
    let large = spawn Large;
    match large.grow(1073741824) {
        .Err(.Trapped(info)) => println(f"trapped {info.kind:?}"),
        .Ok(n) => println(f"admitted {n}"),
        .Err(_) => println("failed otherwise"),
    }
    stopped(large);
    println("main continues");
}`,
    stdout: "before\ntrapped HeapExceeded\nmain continues\n",
  },
  "a bounded actor that can hold the result stops the run at its budget": {
    options: { allocationBudget: 8 * 1024 * 1024 },
    source: `#[max_heap(1099511627776)]
actor Large {
    receive fn grow(count: i64) -> i64 {
        "ab".repeat(count).len()
    }
}

fn main() {
    println("before");
    let large = spawn Large;
    println(large.grow(100000000).expect("grow"));
}`,
    status: "budget_exhausted",
    stdout: "before\n",
    failure: "allocation budget exhausted",
  },
};

test("repeat faults an actor that cannot hold it, then charges the run", async (t) => {
  const wasmModule = await loadTestWasm(t);
  globalThis.__hewSandboxCompileToSandboxBytecode =
    wasmModule.compileToSandboxBytecode ??
    wasmModule.default?.compileToSandboxBytecode;
  t.after(() => {
    delete globalThis.__hewSandboxCompileToSandboxBytecode;
  });
  for (const [name, row] of Object.entries(repeatLimits)) {
    await t.test(name, async () => {
      const options = { ...bridgesFromWasmModule(wasmModule), ...row.options };
      const result = await runProgram(row.source, "", undefined, options);
      const report = JSON.stringify(result).slice(0, 2000);
      assert.equal(result.stdout, row.stdout, report);
      if (row.status) assert.equal(result.status, row.status, report);
      if (row.failure)
        assert.equal(result.runtime_failures[0].message, row.failure, report);
    });
  }
});
