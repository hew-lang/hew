import assert from "node:assert/strict";
import test from "node:test";
import {
  boolStringValue,
  literalValue,
  stringValue,
} from "../dist/interpreter/strings.js";
import { resolveRuntime } from "../dist/interpreter/v1/shims.js";
import { runBytecode } from "../dist/interpreter/index.js";

function literalPackage(literal, length) {
  return {
    schema_version: "hew.sandbox.bytecode.v1",
    hew_version: "0.15.0-rc2",
    compiler_version: "literal-append-test",
    profile: "sandbox-vm-export",
    entry: { function: 0, exit: "unit" },
    strings: ["left:", literal],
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
      { id: 0, family: "StringAppendLiteral" },
      { id: 1, family: "Print", detail: { kind: "Str", newline: true } },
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
                value: String(length),
                ty: "u32",
                span: null,
              },
            ],
            term: {
              op: "runtime.call",
              family: 0,
              args: [
                { value: 0, decision: "move" },
                { value: 1, decision: "copy" },
                { value: 2, decision: "copy" },
              ],
              result: { value: 3, own: "owned" },
              result_shape: null,
              normal: { to: 1, args: [] },
              unwind: null,
              span: null,
            },
          },
          {
            id: 1,
            params: [],
            ops: [],
            term: {
              op: "runtime.call",
              family: 1,
              args: [{ value: 3, decision: "borrow" }],
              result: null,
              result_shape: null,
              normal: { to: 2, args: [] },
              unwind: null,
              span: null,
            },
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

test("literal append honours the ABI byte length, including zero, UTF-8, BOM and NUL", async () => {
  for (const [literal, length, expected] of [
    ["é✓tail", 0, "left:"],
    ["é✓tail", 2, "left:é"],
    ["é✓tail", 5, "left:é✓"],
    ["é✓tail", 9, "left:é✓tail"],
    ["\ufeffé", 3, "left:\ufeff"],
    ["é\0tail", 3, "left:é\0"],
  ]) {
    const trace = await runBytecode(literalPackage(literal, length));
    assert.equal(trace.result, "ok", JSON.stringify(trace));
    assert.deepEqual(trace.final_state.stdout, [expected + "\n"]);
  }
});

test("literal append rejects an out-of-storage or split UTF-8 prefix before output", async () => {
  for (const length of [1, 20]) {
    const trace = await runBytecode(literalPackage("é✓tail", length));
    assert.equal(trace.result, "runtime_failure", JSON.stringify(trace));
    assert.deepEqual(trace.final_state.stdout, []);
  }
});

test("concatenation keeps both inputs and indexes across the join", () => {
  for (const prefix of ["a".repeat(32), "é".repeat(31), "漢".repeat(33), ""]) {
    const left = literalValue(prefix);
    const right = stringValue("🙂".repeat(34));
    const joined = left.concat(right);
    const expected = prefix + right.value;
    assert.equal(joined.value, expected);
    let offset = 0;
    for (const [index, scalar] of [...expected].entries()) {
      assert.equal(joined.scalarOffset(index), offset);
      offset += Buffer.byteLength(scalar);
    }
    joined.append(stringValue("!"));
    assert.equal(left.value, prefix);
    assert.equal(right.value, "🙂".repeat(34));
    assert.equal(joined.value, expected + "!");
  }
});

test("bool strings are immortal and no-op string ops retain exact or compact slack", () => {
  const t1 = boolStringValue(true);
  const t2 = boolStringValue(true);
  const f1 = boolStringValue(false);
  assert.equal(t1.value, "true");
  assert.equal(f1.value, "false");
  assert.equal(t1.managedStorage().capacity, 0);
  assert.equal(f1.managedStorage().capacity, 0);
  assert.equal(t1.managedStorage().identity, t2.managedStorage().identity);
  assert.notEqual(t1.managedStorage().identity, f1.managedStorage().identity);
  const grownBool = t1.clone().append(stringValue("!"));
  assert.equal(grownBool.value, "true!");
  assert.equal(t1.value, "true");
  assert.equal(t1.managedStorage().capacity, 0);

  const call = (entry, args) => {
    const reg = resolveRuntime(entry, undefined);
    assert.equal(reg.kind, "ordinary");
    return reg.shim({ observe: { stringCopied() {} } }, args);
  };

  // BoolToString returns immortal zero-byte storage matching boolStringValue.
  const bTrue = call({ id: 0, family: "BoolToString" }, [
    { kind: "bool", value: true },
  ]);
  const bFalse = call({ id: 0, family: "BoolToString" }, [
    { kind: "bool", value: false },
  ]);
  assert.equal(bTrue.managedStorage().capacity, 0);
  assert.equal(bFalse.managedStorage().capacity, 0);
  assert.equal(bTrue.managedStorage().identity, t1.managedStorage().identity);
  assert.equal(bFalse.managedStorage().identity, f1.managedStorage().identity);

  // Exact-capacity string: concat(empty), replace(no-op), singleton join retain identity.
  const exact = stringValue("ab");
  const exactId = exact.managedStorage().identity;
  const empty = stringValue("");
  const exactConcatL = call({ id: 0, family: "StringConcat" }, [exact, empty]);
  const exactConcatR = call({ id: 0, family: "StringConcat" }, [empty, exact]);
  const exactReplace = call({ id: 0, family: "StringReplace" }, [
    exact,
    stringValue("z"),
    stringValue("Z"),
  ]);
  const exactReplaceSame = call({ id: 0, family: "StringReplace" }, [
    exact,
    stringValue("a"),
    stringValue("a"),
  ]);
  const exactJoin = call({ id: 0, family: "Vector", detail: "Join" }, [
    { kind: "vector", elementType: "string", items: [exact] },
    stringValue(","),
  ]);
  for (const res of [
    exactConcatL,
    exactConcatR,
    exactReplace,
    exactReplaceSame,
    exactJoin,
  ]) {
    assert.equal(res.value, "ab");
    assert.equal(res.managedStorage().identity, exactId);
    assert.equal(res.managedStorage().capacity, 2);
  }

  // Excess-capacity appended string: compacted to exact capacity (2 bytes)
  // rather than carrying 16-byte append slack across actor budgets.
  const slack = stringValue("a").append(stringValue("b"));
  assert.equal(slack.value, "ab");
  assert.ok(slack.managedStorage().capacity > 2);
  const slackId = slack.managedStorage().identity;
  const slackConcatL = call({ id: 0, family: "StringConcat" }, [slack, empty]);
  const slackConcatR = call({ id: 0, family: "StringConcat" }, [empty, slack]);
  const slackReplace = call({ id: 0, family: "StringReplace" }, [
    slack,
    stringValue("z"),
    stringValue("Z"),
  ]);
  const slackJoin = call({ id: 0, family: "Vector", detail: "Join" }, [
    { kind: "vector", elementType: "string", items: [slack] },
    stringValue(","),
  ]);
  for (const res of [slackConcatL, slackConcatR, slackReplace, slackJoin]) {
    assert.equal(res.value, "ab");
    assert.notEqual(res.managedStorage().identity, slackId);
    assert.equal(res.managedStorage().capacity, 2);
  }
});
