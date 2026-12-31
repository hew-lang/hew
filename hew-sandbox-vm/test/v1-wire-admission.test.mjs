import assert from "node:assert/strict";
import fs from "node:fs";
import test from "node:test";
import { staticOperations } from "../dist/interpreter/v1/package.js";
import { runBytecode } from "../dist/interpreter/interpreter.js";

const external = JSON.parse(
  fs.readFileSync(
    new URL("../fixtures/01-hello-world/bytecode.json", import.meta.url),
    "utf8",
  ),
);
test("malformed instruction operands are rejected before any output", async () => {
  for (const value of [-1, 4294967296, "0", null]) {
    const package_ = structuredClone(external);
    const operation = package_.functions
      .flatMap((fn) => fn.blocks)
      .flatMap((block) => [...staticOperations(block)])
      .find((op) => op.op === "const.str");
    assert.ok(operation, "external package contains a string instruction");
    operation.str = value;
    const trace = await runBytecode(package_);
    assert.equal(trace.result, "sandbox_rejected", JSON.stringify(value));
    assert.equal(
      trace.final_state.sandbox_rejections[0].category,
      "invalid_package",
    );
    assert.deepEqual(trace.final_state.stdout, []);
  }
});
test("malformed call boundaries are rejected before execution", async () => {
  const package_ = structuredClone(external);
  const term = package_.functions
    .flatMap((fn) => fn.blocks)
    .map((block) => block.term)
    .find((term) => term.op === "runtime.call");
  assert.ok(term, "external package contains a runtime call");
  term.args[0].decision = "invent_ownership";
  const trace = await runBytecode(package_);
  assert.equal(trace.result, "sandbox_rejected");
  assert.equal(
    trace.final_state.sandbox_rejections[0].category,
    "invalid_package",
  );
  assert.deepEqual(trace.final_state.stdout, []);
});

async function assertBeforeOutput(
  bytecode,
  category = "invalid_package",
  options = {},
) {
  const trace = await runBytecode(bytecode, options);
  assert.equal(trace.result, "sandbox_rejected");
  assert.equal(trace.final_state.sandbox_rejections[0].category, category);
  assert.deepEqual(trace.final_state.stdout, []);
  assert.equal(trace.final_state.step_count, 0);
  return trace;
}

test("nested runtime identities reject unknown operations and malformed payloads before output", async () => {
  assert.equal(
    (await runBytecode(external)).result,
    "ok",
    "the independent package executes before mutation",
  );
  for (const identity of [
    { family: "Vector", detail: "InventOperation" },
    { family: "Array", detail: "Contains" },
    { family: "IntMethod", detail: ["RotateRight", "U128"] },
    { family: "IntArith", detail: ["WrappingDivide", "I64"] },
    { family: "MathIntrinsic", detail: null },
    { family: "Print", detail: { kind: "Str", newline: "true" } },
    { family: "TimestampNow", detail: "unexpected" },
  ]) {
    const bytecode = structuredClone(external);
    bytecode.runtime_families.push({
      id: bytecode.runtime_families.length,
      ...identity,
    });
    await assertBeforeOutput(bytecode);
  }
});

test("known unavailable runtime operations retain their declared capability identities", async () => {
  for (const [identity, capability] of [
    [{ family: "Semaphore", detail: "Acquire" }, "Semaphore::Acquire"],
  ]) {
    const bytecode = structuredClone(external);
    bytecode.runtime_families.push({
      id: bytecode.runtime_families.length,
      ...identity,
    });
    const trace = await assertBeforeOutput(bytecode, "not_implemented");
    assert.equal(
      trace.final_state.sandbox_rejections[0].capability,
      capability,
    );
  }
});

test("nested suspension details and manifest identities are checked before output", async () => {
  for (const replacement of [
    { kind: "Safepoint", detail: { budget: "4000" } },
    { kind: "NativeIo", detail: { operation: "InventOperation" } },
    { kind: "Join", detail: { scope: -1, mode: "wait" } },
    { kind: "StreamNext", detail: { park: null } },
  ]) {
    const bytecode = structuredClone(external);
    const term = bytecode.functions[0].blocks[0].term;
    assert.equal(term.op, "suspend");
    Object.assign(term, replacement);
    bytecode.suspend_kinds = [replacement.kind];
    await assertBeforeOutput(bytecode);
  }
  const bytecode = structuredClone(external);
  bytecode.suspend_kinds.push("InventSuspension");
  await assertBeforeOutput(bytecode);
});

function bridgePackage(term, ops = [], extra = {}) {
  const bytecode = structuredClone(external);
  Object.assign(bytecode, extra);
  bytecode.suspend_kinds = [];
  bytecode.strings = ["effect before bridge"];
  bytecode.runtime_families = [
    { id: 0, family: "Print", detail: { kind: "Str", newline: true } },
  ];
  bytecode.functions = [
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
          ops: [{ op: "const.str", dst: 0, str: 0 }],
          term: {
            op: "runtime.call",
            family: 0,
            args: [{ value: 0, decision: "borrow" }],
            result: null,
            result_shape: null,
            normal: { to: 1, args: [] },
            unwind: null,
          },
        },
        {
          id: 1,
          params: [],
          ops,
          term: {
            result: { value: 2, own: "owned" },
            normal: { to: 2, args: [] },
            unwind: null,
            ...term,
          },
        },
        { id: 2, params: [], ops: [], term: { op: "return", value: null } },
      ],
    },
  ];
  return bytecode;
}

test("missing codec bridge rejects before output; a supplied bridge executes the registered route", async () => {
  const bytecode = bridgePackage(
    {
      op: "wire.codec",
      codec: 0,
      format: 1,
      direction: "encode",
      decoded: null,
      callbacks: {},
      args: [{ value: 1, decision: "borrow" }],
    },
    [{ op: "const.unit", dst: 1 }],
    {
      codecs: [
        JSON.stringify({
          root: 0,
          nodes: ["Unit"],
          names: [""],
          aggregates: [null],
          variants: [null],
          grouped_payloads: [false],
        }),
      ],
    },
  );
  assert.equal(
    (await assertBeforeOutput(bytecode, "not_implemented")).final_state
      .sandbox_rejections[0].capability,
    "codecBridge",
  );
  let calls = 0;
  const trace = await runBytecode(bytecode, {
    codecBridge(request) {
      calls += 1;
      assert.equal(JSON.parse(request).value, null);
      return JSON.stringify({ ok: true, value: [110, 117, 108, 108] });
    },
  });
  assert.equal(trace.result, "ok");
  assert.equal(calls, 1);
  assert.deepEqual(trace.final_state.stdout, ["effect before bridge\n"]);

  // This valid control really invokes the bridge. A malformed package must
  // refuse before either the earlier print or that same callback can run.
  const malformed = structuredClone(bytecode);
  malformed.actors = [null];
  calls = 0;
  await assertBeforeOutput(malformed, "invalid_package", {
    codecBridge() {
      calls += 1;
      throw new Error("bridge must not run for an invalid package");
    },
  });
  assert.equal(calls, 0);
});

test("one metadata declaration requires a consistent schema across codec sites", async () => {
  const bytecode = bridgePackage(
    {
      op: "wire.codec",
      codec: 0,
      format: 0,
      direction: "encode",
      metadata: ["1234", "9876", null],
      decoded: null,
      callbacks: {},
      args: [{ value: 1, decision: "borrow" }, { value: 4, decision: "borrow" }],
    },
    [{ op: "const.bytes", dst: 4, bytes: 0 }, { op: "const.unit", dst: 1 }],
    {
      bytes: [[]],
      codecs: [
        JSON.stringify({
          root: 0,
          nodes: ["Unit"],
          names: [""],
          aggregates: [null],
          variants: [null],
          grouped_payloads: [false],
        }),
      ],
    },
  );
  const blocks = bytecode.functions[0].blocks;
  const second = structuredClone(blocks[1].term);
  second.result.value = 3;
  second.normal.to = 3;
  blocks[2].id = 3;
  blocks.splice(2, 0, { id: 2, params: [], ops: [], term: second });
  const options = {
    codecBridge: () => JSON.stringify({ ok: true, value: [246] }),
  };
  const trace = await runBytecode(bytecode, options);
  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
  second.metadata[1] = "9877";
  await assertBeforeOutput(bytecode, "invalid_package", options);
});

test("missing calendar bridge rejects before output and the supplied bridge receives the call", async () => {
  const bytecode = bridgePackage(
    {
      op: "extern.call",
      extern: 0,
      args: [],
      result_shape: null,
      aggregate_result_shape: 0,
    },
    [],
    {
      externs: [{ id: 0, symbol: "hew_calendar_format" }],
      aggregates: [
        {
          id: 0,
          name: "CalendarFormat",
          fields: ["status", "text", "message"],
        },
      ],
    },
  );
  assert.equal(
    (await assertBeforeOutput(bytecode, "not_implemented")).final_state
      .sandbox_rejections[0].capability,
    "calendarBridge",
  );
  let calls = 0;
  const trace = await runBytecode(bytecode, {
    calendarBridge(request) {
      calls += 1;
      assert.equal(JSON.parse(request).operation, "format");
      return JSON.stringify({ status: 0, text: "calendar", message: "" });
    },
  });
  assert.equal(trace.result, "ok");
  assert.equal(calls, 1);
  assert.deepEqual(trace.final_state.stdout, ["effect before bridge\n"]);
});

test("missing unicode, crypto, and url bridges reject before output and supplied bridges execute", async () => {
  const unicodePkg = bridgePackage(
    {
      op: "runtime.call",
      family: 1,
      args: [{ value: 1, decision: "borrow" }],
      result: { value: 2, own: "owned" },
      result_shape: null,
      normal: { to: 2, args: [] },
      unwind: null,
    },
    [{ op: "const.str", dst: 1, str: 1 }],
  );
  unicodePkg.strings.push("a");
  unicodePkg.runtime_families.push({
    id: 1,
    family: "CharToUpper",
    detail: null,
  });
  assert.equal(
    (await assertBeforeOutput(unicodePkg, "not_implemented")).final_state
      .sandbox_rejections[0].capability,
    "unicodeBridge",
  );
  assert.equal(
    (
      await assertBeforeOutput(unicodePkg, "not_implemented", {
        unicodeBridge: { charProperties: () => 0 },
      })
    ).final_state.sandbox_rejections[0].capability,
    "unicodeBridge",
  );
  let unicodeCalls = 0;
  const unicodeTrace = await runBytecode(unicodePkg, {
    unicodeBridge: {
      charProperties: () => 0,
      charToUpper(cp) {
        unicodeCalls += 1;
        return cp === 97 ? 65 : cp;
      },
      charToLower: (cp) => cp,
      charToTitle: (cp) => cp,
      stringToUpper: (s) => s,
      stringToLower: (s) => s,
      stringTrim: (s) => s,
    },
  });
  assert.equal(unicodeTrace.result, "ok");
  assert.equal(unicodeCalls, 1);

  for (const [family, method] of [
    ["StringToUppercase", "stringToUpper"],
    ["StringToLowercase", "stringToLower"],
    ["StringTrim", "stringTrim"],
  ]) {
    const strPkg = bridgePackage(
      {
        op: "runtime.call",
        family: 1,
        args: [{ value: 1, decision: "borrow" }],
        result: { value: 2, own: "owned" },
        result_shape: null,
        normal: { to: 2, args: [] },
        unwind: null,
      },
      [{ op: "const.str", dst: 1, str: 1 }],
    );
    strPkg.strings.push("ß");
    strPkg.runtime_families.push({ id: 1, family, detail: null });
    assert.equal(
      (await assertBeforeOutput(strPkg, "not_implemented")).final_state
        .sandbox_rejections[0].capability,
      "unicodeBridge",
    );
    let calls = 0;
    const bridge = {
      charProperties: () => 0,
      charToUpper: (cp) => cp,
      charToLower: (cp) => cp,
      charToTitle: (cp) => cp,
      stringToUpper: (s) => s,
      stringToLower: (s) => s,
      stringTrim: (s) => s,
      [method](s) {
        calls += 1;
        return s;
      },
    };
    const trace = await runBytecode(strPkg, { unicodeBridge: bridge });
    assert.equal(trace.result, "ok");
    assert.equal(calls, 1);
  }

  for (const [family, args, prep] of [
    [
      "ObserveReadU64",
      [{ value: 1, decision: "borrow" }],
      [{ op: "const.str", dst: 1, str: 1 }],
    ],
    ["ObserveScrape", [], []],
    ["ObserveSeries", [], []],
    ["ObserveBarrier", [], []],
  ]) {
    const observePkg = bridgePackage(
      {
        op: "runtime.call",
        family: 1,
        args,
        result: { value: 2, own: "owned" },
        result_shape: null,
        normal: { to: 2, args: [] },
        unwind: null,
      },
      prep,
    );
    observePkg.strings.push("actors.live");
    observePkg.runtime_families.push({ id: 1, family, detail: null });
    const trace = await runBytecode(observePkg);
    assert.equal(trace.result, "ok", `${family} should execute through UNIT_FAMILIES`);
  }

  const cryptoPkg = bridgePackage(
    {
      op: "extern.call",
      extern: 0,
      args: [
        { value: 1, decision: "borrow" },
        { value: 2, decision: "borrow" },
      ],
      result: { value: 3, own: "owned" },
      result_shape: null,
      normal: { to: 2, args: [] },
      unwind: null,
    },
    [
      { op: "const.int", dst: 1, value: "0", ty: "i32" },
      { op: "const.bytes", dst: 2, bytes: 0 },
    ],
    { bytes: [[]], externs: [{ id: 0, symbol: "hew_hash_digest" }] },
  );
  assert.equal(
    (await assertBeforeOutput(cryptoPkg, "not_implemented")).final_state
      .sandbox_rejections[0].capability,
    "cryptoBridge",
  );
  let cryptoCalls = 0;
  const cryptoTrace = await runBytecode(cryptoPkg, {
    cryptoBridge(request) {
      cryptoCalls += 1;
      assert.equal(JSON.parse(request).operation, "sha256");
      return JSON.stringify({ ok: true, bytes: [1, 2, 3] });
    },
  });
  assert.equal(cryptoTrace.result, "ok");
  assert.equal(cryptoCalls, 1);

  const randomPkg = bridgePackage(
    {
      op: "extern.call",
      extern: 0,
      args: [],
      result: { value: 2, own: "owned" },
      result_shape: null,
      normal: { to: 2, args: [] },
      unwind: null,
    },
    [],
    { externs: [{ id: 0, symbol: "hew_random_bytes_hew" }] },
  );
  assert.equal(
    (
      await assertBeforeOutput(randomPkg, "not_implemented", {
        cryptoBridge: () => {
          throw new Error("cryptoBridge must not run for random_bytes");
        },
      })
    ).final_state.sandbox_rejections[0].capability,
    "hew_random_bytes_hew",
  );

  const urlPkg = bridgePackage(
    {
      op: "extern.call",
      extern: 0,
      args: [{ value: 1, decision: "borrow" }],
      result: { value: 2, own: "none" },
      result_shape: null,
      normal: { to: 2, args: [] },
      unwind: null,
    },
    [{ op: "const.str", dst: 1, str: 1 }],
    { externs: [{ id: 0, symbol: "hew_url_parse" }] },
  );
  urlPkg.strings.push("https://example.com");
  assert.equal(
    (await assertBeforeOutput(urlPkg, "not_implemented")).final_state
      .sandbox_rejections[0].capability,
    "urlBridge",
  );
  let urlCalls = 0;
  const urlTrace = await runBytecode(urlPkg, {
    urlBridge(request) {
      urlCalls += 1;
      assert.equal(JSON.parse(request).operation, "parse");
      return JSON.stringify({
        ok: true,
        valid: true,
        href: "https://example.com/",
        scheme: "https",
        host: "example.com",
        port: -1,
        path: "/",
        query: "",
        fragment: "",
      });
    },
  });
  assert.equal(urlTrace.result, "ok");
  assert.equal(urlCalls, 1);
});
