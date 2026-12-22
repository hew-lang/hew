import assert from "node:assert/strict";
import fs from "node:fs";
import test from "node:test";
import { staticOperations } from "../dist/interpreter/v1/package.js";
import { runBytecode } from "../dist/interpreter/index.js";
import { packageNeedsWasmBridges } from "../dist/interpreter/wasm-bridges.js";

// Independently stored compiler output exercises the full loader, not a
// package assembled to match the validator's implementation.
const original = JSON.parse(
  fs.readFileSync(
    new URL("../fixtures/01-hello-world/bytecode.json", import.meta.url),
    "utf8",
  ),
);

async function rejected(pkg) {
  const trace = await runBytecode(pkg);
  assert.equal(trace.result, "sandbox_rejected");
  assert.equal(
    trace.final_state.sandbox_rejections[0].category,
    "invalid_package",
  );
  assert.equal(trace.final_state.step_count, 0);
  assert.deepEqual(trace.final_state.stdout, []);
  return trace;
}

test("complete package validation rejects malformed tables before execution", async () => {
  const baseline = await runBytecode(original);
  assert.equal(baseline.result, "ok");
  assert.ok(baseline.final_state.stdout.join("").length > 0);
  for (const mutate of [
    (pkg) => {
      pkg.source_sites = [{ file: "main.hew", line: 0, column: 1 }];
    },
    (pkg) => {
      pkg.functions[0].source_site = pkg.source_sites?.length ?? 0;
    },
    (pkg) => {
      pkg.functions[0].blocks[0].term.source_site =
        pkg.source_sites?.length ?? 0;
    },
    (pkg) => {
      pkg.actors = [null];
    },
    (pkg) => {
      pkg.functions[0].params = [null];
    },
    (pkg) => {
      pkg.resources = [{ kind: "record", shape: 0 }];
    },
    (pkg) => {
      pkg.structural_render = [{ kind: "display" }];
    },
  ]) {
    const pkg = structuredClone(original);
    mutate(pkg);
    await rejected(pkg);
  }
});

test("bridge discovery leaves malformed runtime entries to package validation", async () => {
  for (const entry of [
    { family: "Encoding", detail: null },
    { family: "Encoding" },
    { family: "Encoding", detail: { format: "Json" } },
    { family: "Encoding", detail: { op: "Parse" } },
    { family: "Encoding", detail: { format: "Json", op: 1 } },
    { family: "Array", detail: "unknown" },
    { family: "unknown" },
  ]) {
    const pkg = structuredClone(original);
    pkg.runtime_families.push(entry);
    assert.equal(packageNeedsWasmBridges(pkg), false, JSON.stringify(entry));
    const trace = await rejected(pkg);
    assert.equal(
      trace.final_state.sandbox_rejections[0].code,
      "sandbox.package.invalid",
    );
  }
});

test("invalid references, edge arguments and manifests fail before the first step", async () => {
  for (const mutate of [
    (pkg) => {
      pkg.entry.function = pkg.functions.length;
    },
    (pkg) => {
      pkg.functions.push(structuredClone(pkg.functions[0]));
    },
    (pkg) => {
      pkg.functions[0].blocks[0].term.resumes[0].to = 999;
    },
    (pkg) => {
      pkg.functions[0].blocks[0].term.resumes[0].args = [0];
    },
    (pkg) => {
      const op = pkg.functions[0].blocks
        .flatMap((block) => [...staticOperations(block)])
        .find((op) => op.op === "const.str");
      op.str = pkg.strings.length;
    },
    (pkg) => {
      pkg.suspend_kinds = [];
    },
    (pkg) => {
      pkg.functions[0].places = [
        { id: 0, origin: "aggregate", base: { place: 0 }, field: 0 },
      ];
    },
  ]) {
    const pkg = structuredClone(original);
    mutate(pkg);
    await rejected(pkg);
  }
});

test("codec string payloads and their references are checked at load", async () => {
  for (const shape of [
    "not JSON",
    JSON.stringify({
      root: 0,
      nodes: [null],
      names: [""],
      aggregates: [null],
      variants: [null],
      grouped_payloads: [false],
    }),
    JSON.stringify({
      root: 0,
      nodes: [{ Sequence: 1 }],
      names: [""],
      aggregates: [null],
      variants: [null],
      grouped_payloads: [false],
    }),
  ]) {
    const pkg = structuredClone(original);
    pkg.codecs = [shape];
    await rejected(pkg);
  }
});

test("a set start requires a set declaration, constructor and failure roles", async () => {
  const supervisor = JSON.parse(
    fs.readFileSync(
      new URL(
        "../fixtures/19-supervisor-restart/bytecode.json",
        import.meta.url,
      ),
      "utf8",
    ),
  );
  for (const mutate of [
    (pkg) => {
      pkg.supervisors[0].strategy = "simple_one_for_one";
    },
    (pkg) => {
      delete pkg.supervisors[0].children[0].set_limit;
    },
    (pkg, start) => {
      start.operation.spawn = pkg.functions.length;
    },
    (pkg, start) => {
      delete pkg.variants[start.error_shape].runtime_tags.StartErrorFaulted;
    },
  ]) {
    const pkg = structuredClone(supervisor);
    const start = pkg.functions
      .flatMap((fn) => fn.blocks)
      .map((block) => block.term)
      .find((term) => term.operation?.op === "supervisor_start");
    assert.ok(start);
    mutate(pkg, start);
    await rejected(pkg);
  }
});

test("negative supervisor stop deadlines reject before construction or host effects", async () => {
  const pkg = JSON.parse(
    fs.readFileSync(
      new URL(
        "../fixtures/19-supervisor-restart/bytecode.json",
        import.meta.url,
      ),
      "utf8",
    ),
  );
  assert.equal(
    (await runBytecode(pkg)).result,
    "ok",
    "independent supervisor package executes",
  );
  pkg.supervisors[0].children[0].stop_ns = -1;
  let calls = 0;
  const bridge = () => {
    calls++;
    throw new Error("malformed package reached a bridge");
  };
  const trace = await runBytecode(pkg, {
    codecBridge: bridge,
    calendarBridge: bridge,
    unicodeBridge: {
      charProperties: bridge,
      charToUpper: bridge,
      charToLower: bridge,
      charToTitle: bridge,
      stringToUpper: bridge,
      stringToLower: bridge,
      stringTrim: bridge,
    },
    cryptoBridge: bridge,
    urlBridge: bridge,
  });
  assert.equal(trace.result, "sandbox_rejected");
  assert.equal(
    trace.final_state.sandbox_rejections[0].category,
    "invalid_package",
  );
  assert.equal(trace.final_state.step_count, 0);
  assert.deepEqual(trace.final_state.stdout, []);
  assert.equal(calls, 0);
});

test("actor heap limits reject before execution when accounting is unavailable", async () => {
  const counter = JSON.parse(
    fs.readFileSync(
      new URL("../fixtures/15-actor-counter/bytecode.json", import.meta.url),
      "utf8",
    ),
  );
  counter.actors[0].max_heap_bytes = "1024";
  delete counter.actors[0].state_type;
  const trace = await runBytecode(counter);
  assert.equal(trace.result, "sandbox_rejected");
  assert.equal(
    trace.final_state.sandbox_rejections[0].capability,
    "actor.heap_limit",
  );
  assert.equal(trace.final_state.step_count, 0);
  assert.deepEqual(trace.final_state.stdout, []);
});

test("mailbox bounds preserve the signed admission range and reject unbounded waiters", async () => {
  const pkg = JSON.parse(
    fs.readFileSync(
      new URL("../fixtures/15-actor-counter/bytecode.json", import.meta.url),
      "utf8",
    ),
  );
  const actor = pkg.actors[0];
  actor.mailbox_capacity = 1;
  actor.mailbox_waiters = 0;
  assert.equal((await runBytecode(pkg)).result, "ok");
  for (const capacity of [0, 2147483648, null]) {
    actor.mailbox_capacity = capacity;
    await rejected(pkg);
  }
  actor.mailbox_capacity = 2147483647;
  for (const waiters of [-1, 2147483648]) {
    actor.mailbox_waiters = waiters;
    await rejected(pkg);
  }
});

test("only a rejecting completion requires a retained request layout", async () => {
  const pkg = JSON.parse(
    fs.readFileSync(
      new URL("../fixtures/16-actor-ask-reply/bytecode.json", import.meta.url),
      "utf8",
    ),
  );
  const ask = pkg.functions
    .flatMap((fn) => fn.blocks)
    .map((block) => block.term)
    .find((term) => term.kind === "Ask");
  assert.equal(ask.detail.policy, "wait");
  pkg.actors[ask.detail.actor].mailbox_capacity = 1;
  delete ask.request_shapes;
  assert.equal((await runBytecode(pkg)).result, "ok");
  ask.detail.policy = "reject";
  await rejected(pkg);
});

test("unknown actor and supervisor policies reject before execution", async () => {
  const supervisor = JSON.parse(
    fs.readFileSync(
      new URL(
        "../fixtures/19-supervisor-restart/bytecode.json",
        import.meta.url,
      ),
      "utf8",
    ),
  );
  assert.equal((await runBytecode(supervisor)).result, "ok");
  for (const mutate of [
    (pkg) => {
      pkg.actors[0].overflow = "invent_overflow";
    },
    (pkg) => {
      pkg.supervisors[0].strategy = "invent_strategy";
    },
    (pkg) => {
      pkg.supervisors[0].children[0].restart = "invent_restart";
    },
  ]) {
    const pkg = structuredClone(supervisor);
    mutate(pkg);
    await rejected(pkg);
  }
  const counter = JSON.parse(
    fs.readFileSync(
      new URL("../fixtures/15-actor-counter/bytecode.json", import.meta.url),
      "utf8",
    ),
  );
  counter.actors[0].overflow = "coalesce";
  counter.actors[0].coalesce = {
    fallback: "drop_new",
    keys: [{ message: 0, param: 0, equality: "integer" }],
  };
  assert.equal(
    (await runBytecode(counter)).result,
    "ok",
    "the recorded actor executes with a valid coalescing key",
  );
  delete counter.actors[0].coalesce.keys[0].equality;
  assert.equal((await runBytecode(counter)).result, "ok");
  counter.actors[0].coalesce.keys[0].equality = "structural";
  await rejected(counter);
  delete counter.actors[0].coalesce.keys[0].equality;
  counter.actors[0].coalesce.fallback = "invent_fallback";
  await rejected(counter);
});

test("managed aggregate shape identities and field arity validate before execution", async () => {
  const baseline = structuredClone(original);
  const shape = baseline.aggregates.length;
  baseline.aggregates.push({ id: shape, name: "ManagedRecord", fields: [] });
  baseline.managed_types ??= [];
  const type = baseline.managed_types.length;
  baseline.managed_types.push({
    id: type,
    slot_bytes: "0",
    kind: "aggregate",
    fields: [],
    shape,
  });
  assert.equal((await runBytecode(baseline)).result, "ok");
  const invalidRelease = structuredClone(baseline);
  invalidRelease.managed_types[type].release = [0];
  await rejected(invalidRelease);
  const missing = structuredClone(baseline);
  missing.managed_types[type].shape = shape + 1;
  await rejected(missing);
  const wrongArity = structuredClone(baseline);
  wrongArity.aggregates[shape].fields.push("i64");
  await rejected(wrongArity);
  delete wrongArity.managed_types[type].shape;
  assert.equal(
    (await runBytecode(wrongArity)).result,
    "ok",
    "older managed descriptors can omit aggregate identities",
  );
});

test("managed variant rows must cover every declared tag and payload field", async () => {
  const baseline = structuredClone(original);
  const shape = baseline.variants.length;
  baseline.variants.push({
    id: shape,
    name: "OwnedVariant",
    cases: [{ name: "Child", fields: ["0"] }],
  });
  baseline.managed_types ??= [];
  const child = baseline.managed_types.length;
  baseline.managed_types.push({ id: child, kind: "string", slot_bytes: "8" });
  const row = {
    id: child + 1,
    kind: "variant",
    slot_bytes: "16",
    shape,
    indirect: false,
    payload_bytes: "8",
    cases: [[child]],
    release: [[0]],
  };
  baseline.managed_types.push(row);
  assert.equal((await runBytecode(baseline)).result, "ok");

  for (const truncated of [
    { cases: [], release: [] },
    { cases: [[]], release: [[]] },
  ]) {
    const pkg = structuredClone(baseline);
    Object.assign(pkg.managed_types[row.id], truncated);
    const trace = await rejected(pkg);
    assert.equal(
      trace.final_state.sandbox_rejections[0].code,
      "sandbox.package.invalid",
    );
  }
});
