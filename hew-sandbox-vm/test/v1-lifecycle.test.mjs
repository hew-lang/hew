import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import test from "node:test";
import { runBytecode } from "../dist/interpreter/index.js";
import {
  BytecodeValidationError,
  validateBytecodePackage,
} from "../dist/interpreter/schema-validator.js";
import { ActorRegistry } from "../dist/interpreter/v1/actor-identity.js";
import { cloneValue } from "../dist/interpreter/values.js";
import { FrameScheduler } from "../dist/interpreter/v1/scheduler.js";
import { admitPackage } from "../dist/interpreter/v1/validate.js";

function call(operation, args, result, to) {
  return {
    op: "actor.call",
    operation,
    args,
    result,
    result_shape: null,
    error_shape: null,
    normal: { to, args: [] },
    unwind: null,
    span: null,
  };
}

function print(value, to) {
  return {
    op: "runtime.call",
    family: 0,
    args: [{ value, decision: "borrow" }],
    result: null,
    result_shape: null,
    normal: { to, args: [] },
    unwind: null,
    span: null,
  };
}

function block(id, ops, term) {
  return { id, params: [], ops, term };
}

function outputBody(id, name, stringIndex) {
  return {
    id,
    name,
    params: [{ value: 0, own: "guaranteed" }],
    entry: 0,
    places: [],
    blocks: [
      block(
        0,
        [{ op: "const.str", dst: 1, str: stringIndex, span: null }],
        print(1, 1),
      ),
      block(1, [], { op: "return", value: null, span: null }),
    ],
  };
}

function lifecyclePackage(request) {
  return {
    schema_version: "hew.sandbox.bytecode.v1",
    hew_version: "0.15.0-rc6",
    compiler_version: "lifecycle-test",
    profile: "sandbox-vm-export",
    entry: { function: 0, exit: "unit" },
    strings: ["after", "hook", "release"],
    bytes: [],
    regex_patterns: [],
    aggregates: [{ id: 0, name: "Resource", fields: [] }],
    variants: [],
    resources: [{ kind: "record", ty: "Resource", shape: 0, close: 2 }],
    runtime_families: [
      { id: 0, family: "Print", detail: { kind: "Str", newline: true } },
    ],
    externs: [],
    suspend_kinds: [],
    value_capabilities: [],
    closures: [],
    vtables: [],
    actors: [
      {
        id: 0,
        name: "Worker",
        state_fields: [{ mutable: false, deferred: false }],
        stop: [1],
        handlers: [],
        overflow: "block",
      },
    ],
    supervisors: [],
    functions: [
      {
        id: 0,
        name: "main",
        params: [],
        entry: 0,
        places: [],
        blocks: [
          block(
            0,
            [
              {
                op: "aggregate.make",
                dst: 0,
                shape: 0,
                fields: [],
                span: null,
              },
            ],
            call(
              { op: "spawn", actor: 0 },
              [{ value: 0, decision: "move" }],
              { value: 1, own: "none" },
              1,
            ),
          ),
          block(
            1,
            [],
            call(
              { op: request, actor: 0 },
              [{ value: 1, decision: "borrow" }],
              null,
              2,
            ),
          ),
          block(
            2,
            [{ op: "const.str", dst: 2, str: 0, span: null }],
            print(2, 3),
          ),
          block(
            3,
            [],
            call(
              { op: "await_stopped", actor: 0 },
              [{ value: 1, decision: "borrow" }],
              null,
              4,
            ),
          ),
          block(4, [], { op: "return", value: null, span: null }),
        ],
      },
      outputBody(1, "stop hook", 1),
      outputBody(2, "resource close", 2),
    ],
  };
}

async function run(bytecode) {
  return await runBytecode(bytecode, {
    fixtureId: "lifecycle",
    traceId: "trace:lifecycle",
    replay: {
      seed: 0,
      step_budget: 1000,
      virtual_clock: { epoch_ms: 0, tick_ms: 1, current_ms: 0 },
      inputs: [],
    },
  });
}

test("retired actors leave the scheduler while their copied handles remain useful", () => {
  const actors = new ActorRegistry();
  const first = { handle: { kind: "actor", id: "first" } };
  actors.register(first);
  const copy = cloneValue(first.handle);
  actors.retire(first);
  for (let i = 0; i < 1000; i++) {
    const next = { handle: { kind: "actor", id: String(i) } };
    actors.register(next);
    assert.equal(actors.live.size, 1);
    assert.equal(actors.resolve(copy), first);
    actors.retire(next);
  }
  assert.equal(actors.live.size, 0);
});

test("stop returns before the hook and releases state after it", async () => {
  const bytecode = lifecyclePackage("stop");
  assert.equal(admitPackage(bytecode), null);
  const trace = await run(bytecode);
  assert.equal(
    trace.result,
    "ok",
    JSON.stringify(trace.final_state.runtime_failures),
  );
  assert.equal(trace.final_state.stdout.join(""), "after\nhook\nrelease\n");
});

test("terminate skips the stop hook and still releases owned state", async () => {
  const bytecode = lifecyclePackage("terminate");
  assert.equal(admitPackage(bytecode), null);
  const trace = await run(bytecode);
  assert.equal(
    trace.result,
    "ok",
    JSON.stringify(trace.final_state.runtime_failures),
  );
  assert.equal(trace.final_state.stdout.join(""), "after\nrelease\n");
});

test("a crash hook requires its exact crash kind shape", () => {
  const bytecode = lifecyclePackage("stop");
  Object.assign(bytecode.actors[0], {
    crash: 1,
    crash_info: 0,
    crash_action: 0,
  });
  bytecode.variants = [
    { id: 0, name: "CrashAction", cases: [], runtime_tags: {} },
  ];
  assert.equal(
    admitPackage(bytecode)?.code,
    "sandbox.package.crash_hook_shapes",
  );
});

test("only an authored close may omit a safepoint cancellation edge, past its entry", () => {
  const bytecode = lifecyclePackage("stop");
  bytecode.suspend_kinds = ["Safepoint"];
  const poll = {
    op: "suspend",
    kind: "Safepoint",
    detail: { budget: 4000 },
    inputs: [],
    result: null,
    resumes: [{ to: 1, args: [] }],
    cancel: null,
    unwind: null,
    span: null,
  };
  bytecode.functions[2].blocks[1].term = poll;
  assert.equal(admitPackage(bytecode), null);
  // The close's entry keeps the edge on which an exhausted stack fails it.
  const entry = structuredClone(bytecode);
  entry.functions[2].blocks[0].term = poll;
  assert.equal(
    admitPackage(entry)?.code,
    "sandbox.package.cancellation_ancestry",
  );
  bytecode.functions[0].blocks[0].term = poll;
  assert.equal(
    admitPackage(bytecode)?.code,
    "sandbox.package.cancellation_ancestry",
  );
});

test("opaque constructors distinguish raw handles from owners and missing release facts", () => {
  const bytecode = lifecyclePackage("stop");
  const construct = {
    op: "extern.call",
    extern: 0,
    args: [],
    result: { value: 2, own: "none" },
    result_shape: null,
    normal: { to: 2, args: [] },
    unwind: null,
    span: null,
  };
  bytecode.externs.push({ id: 0, symbol: "hew_deque_new" });
  bytecode.functions[0].blocks[1].term = construct;
  assert.equal(admitPackage(bytecode), null);
  construct.result.own = "owned";
  assert.equal(admitPackage(bytecode)?.code, "sandbox.package.owner_result");
  construct.result_resource = null; // An affine handle with no automatic close.
  assert.equal(admitPackage(bytecode), null);
  construct.result.own = "none";
  assert.equal(admitPackage(bytecode)?.code, "sandbox.package.owner_result");
  construct.result.own = "owned";
  construct.result_resource = 0; // The record's close takes a different value.
  assert.equal(admitPackage(bytecode)?.code, "sandbox.package.owner_result");
  bytecode.resources.push({ kind: "opaque", ty: "Queue", close: 2 });
  construct.result_resource = 1;
  assert.equal(admitPackage(bytecode), null);
  construct.result.own = "none";
  assert.equal(admitPackage(bytecode)?.code, "sandbox.package.owner_result");
});

test("submission bytecode admits only declared and reject", () => {
  const bytecode = lifecyclePackage("stop");
  const operation = { op: "submit", actor: 0, policy: "reject" };
  bytecode.functions[0].blocks[1].term.operation = operation;
  validateBytecodePackage(bytecode);
  for (const policy of ["wait", "drop_newest"]) {
    operation.policy = policy;
    assert.throws(
      () => validateBytecodePackage(bytecode),
      BytecodeValidationError,
    );
  }
  operation.policy = "declared";
  validateBytecodePackage(bytecode);
});

test("timer admission excludes both retired sender overrides", () => {
  const bytecode = lifecyclePackage("stop");
  bytecode.actors[0].handlers = [
    {
      name: "tick",
      message_id: 1,
      callable: 1,
      params: 0,
      streams: false,
      fallible: false,
      result_shape: null,
    },
  ];
  bytecode.resources.push({ kind: "opaque", ty: "Timer", close: 2 });
  const operation = {
    op: "timer_schedule",
    actor: 0,
    message: 1,
    resource: 1,
    policy: "wait",
  };
  bytecode.functions[0].blocks[1].term = call(
    operation,
    Array.from({ length: 5 }, () => ({ value: 1, decision: "move" })),
    { value: 2, own: "owned" },
    2,
  );
  assert.equal(admitPackage(bytecode)?.code, "sandbox.package.invalid_timer");
  operation.policy = "drop_newest";
  assert.equal(admitPackage(bytecode)?.code, "sandbox.package.invalid_timer");
  for (const policy of ["declared", "reject"]) {
    operation.policy = policy;
    assert.equal(admitPackage(bytecode), null);
  }
});


test("nested settle returns after due work without jumping to a later timer", async () => {
  const picks = [];
  const events = [];
  const scheduler = new FrameScheduler(
    {
      replay: { seed: 42, inputs: [] },
      virtualTimeMs: 7,
      advanceVirtualClock() {
        assert.fail("settle moved virtual time");
      },
      stepCommitted(_, id) {
        picks.push(id);
      },
      recordReplayInput() {},
    },
    "round_robin",
  );
  scheduler.at(8, () => assert.fail("early timer"));
  scheduler.at(7, () => scheduler.enqueue("due", () => events.push("due")));
  scheduler.enqueue("worker", () => {
    events.push("started");
    scheduler.afterReady(() => events.push("worker returns"));
  });
  scheduler.afterReady(() => events.push("caller returns"));
  assert.equal(await scheduler.run(() => false), "done");
  assert.deepEqual(events, ["started", "due", "worker returns", "caller returns"]);
  assert.deepEqual(picks, ["worker", "due"]);
});

test("a single slice delivers deadlines in time order and ties in registration order", () => {
  const trace = {
    replay: { seed: 0, inputs: [], virtual_clock: { tick_ms: 1 } },
    virtualTimeMs: 0,
    advanceVirtualClock(ms) {
      this.virtualTimeMs += ms;
    },
  };
  const scheduler = new FrameScheduler(trace, "round_robin");
  const events = [];
  scheduler.at(0.9, () => events.push("last"));
  scheduler.at(0.2, () => {
    events.push("first");
    disarm();
  });
  const disarm = scheduler.at(0.5, () => assert.fail("cancelled timer ran"));
  scheduler.at(0.2, () => events.push("second"));
  scheduler.advanceSlice();
  assert.deepEqual(events, ["first", "second", "last"]);
});

test("a nanosecond delay advances even a large replay clock", async () => {
  const start = 1_700_000_000_000;
  const trace = {
    replay: { seed: 0, inputs: [] },
    virtualTimeMs: start,
    advanceVirtualClock(delta) {
      this.virtualTimeMs += delta;
    },
  };
  const scheduler = new FrameScheduler(trace, "round_robin");
  let pending = true;
  scheduler.after(1n, () => {
    pending = false;
  });
  assert.equal(await scheduler.run(() => pending), "done");
  assert.ok(trace.virtualTimeMs > start);
});

test("periodic descriptors require a positive interval and zero-argument body", () => {
  const bytecode = lifecyclePackage("stop");
  const handler = {
    name: "tick", message_id: 1, callable: 1, params: 0,
    streams: false, fallible: false, result_shape: null, every_ns: 1_000_000,
  };
  bytecode.actors[0].handlers.push(handler);
  for (const valid of [1, 250_000, 999_999, 1_000_000, 1_500_000]) {
    handler.every_ns = valid;
    assert.equal(admitPackage(bytecode), null);
  }
  for (const invalid of [0, -1, 1_000_000.5]) {
    handler.every_ns = invalid;
    assert.equal(admitPackage(bytecode)?.code, "sandbox.package.invalid_periodic");
  }
  handler.every_ns = 1_000_000;
  handler.params = 1;
  assert.equal(admitPackage(bytecode)?.code, "sandbox.package.invalid_periodic");
});

function crashActionFixture() {
  return JSON.parse(
    readFileSync(
      new URL(
        "../fixtures/27-actor-crash-action/bytecode.json",
        import.meta.url,
      ),
      "utf8",
    ),
  );
}

test("legacy v1 crash hooks execute without CrashAction runtime roles", async () => {
  const pkg = crashActionFixture();
  const actor = pkg.actors.find((actor) => actor.name === "Worker");
  assert.ok(actor && actor.crash_action != null);
  const shape = pkg.variants[actor.crash_action];
  for (const tags of [{}, undefined]) {
    if (tags === undefined) delete shape.runtime_tags;
    else shape.runtime_tags = tags;
    const trace = await runBytecode(pkg);
    assert.equal(trace.result, "ok");
    assert.deepEqual(trace.final_state.stdout, ["killed\n"]);
    assert.deepEqual(shape.runtime_tags, tags);
  }
});

test("CrashAction resolution follows RuntimeVariantRole across permuted tags and renamed cases", async () => {
  const template = crashActionFixture();
  const workerActor = template.actors.find((actor) => actor.name === "Worker");
  assert.ok(workerActor && workerActor.crash_action != null && workerActor.crash != null);

  const runWithVariant = async (selectedRole) => {
    const pkg = structuredClone(template);
    const shape = pkg.variants[workerActor.crash_action];
    // Permute declaration order to [GiveUp, Escalate, Restart] with hostile
    // decoy `.name` values so any name-based or positional lookup fails.
    shape.cases = [
      { fields: [], name: "Restart" },
      { fields: [], name: "GiveUp" },
      { fields: [], name: "Escalate" },
    ];
    shape.runtime_tags = {
      CrashActionGiveUp: 0,
      CrashActionEscalate: 1,
      CrashActionRestart: 2,
    };
    const hook = pkg.functions.find((fn) => fn.id === workerActor.crash);
    const makeOp = hook.blocks
      .flatMap((b) => b.ops)
      .find((op) => op.op === "variant.make" && op.shape === workerActor.crash_action);
    assert.ok(makeOp, "Worker crash hook must construct a CrashAction variant");
    makeOp.variant = shape.runtime_tags[selectedRole];
    return runBytecode(pkg);
  };

  // Tag 0 with decoy case name "Restart" resolves via runtime_tags to GiveUp -> kills worker.
  const killed = await runWithVariant("CrashActionGiveUp");
  assert.equal(killed.result, "ok");
  assert.deepEqual(killed.final_state.stdout, ["killed\n"]);

  // Tag 2 with decoy case name "Escalate" resolves via runtime_tags to Restart -> restarts worker.
  const restarted = await runWithVariant("CrashActionRestart");
  assert.equal(restarted.result, "ok");
  assert.deepEqual(restarted.final_state.stdout, ["unexpected\n"]);
});
