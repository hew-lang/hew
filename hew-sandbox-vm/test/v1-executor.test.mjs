// Behavioural tests for the `hew.sandbox.bytecode.v1` executor. Each package is
// hand-written in the shape the emitter produces, so a test states what a Hew
// programmer observes: what the program printed, what it exited with, and which
// edge the VM took.

import assert from "node:assert/strict";
import test from "node:test";
import { runBytecode } from "../dist/interpreter/index.js";

const PRINT_LN = {
  id: 0,
  family: "Print",
  detail: { kind: "Str", newline: true },
};

function pkg(overrides) {
  return {
    schema_version: "hew.sandbox.bytecode.v1",
    hew_version: "0.15.0-rc8",
    compiler_version: "v1-executor-test",
    profile: "sandbox-vm-export",
    entry: { function: 0, exit: "unit" },
    strings: [],
    bytes: [],
    regex_patterns: [],
    aggregates: [],
    variants: [],
    runtime_families: [],
    externs: [],
    suspend_kinds: [],
    value_capabilities: [],
    closures: [],
    vtables: [],
    functions: [],
    ...overrides,
  };
}

function fn(id, name, blocks, extra = {}) {
  return { id, name, params: [], entry: 0, places: [], blocks, ...extra };
}

function block(id, ops, term, params = []) {
  return { id, params, ops, term };
}

const RETURN_UNIT = { op: "return", value: null, span: null };

/// A `Print` call that writes `value` and continues at `to`.
function printTerm(value, to) {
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

async function run(bytecode, options = {}) {
  return await runBytecode(bytecode, {
    fixtureId: "v1-test",
    traceId: "trace:v1-test",
    directoryRoots: options.directoryRoots,
    replay: {
      seed: options.seed ?? 3,
      step_budget: options.stepBudget ?? 10_000,
      virtual_clock: { epoch_ms: 0, tick_ms: 1, current_ms: 0 },
      inputs: options.inputs ?? [],
    },
  });
}

function stdout(trace) {
  return trace.final_state.stdout.join("");
}

test("v1: a suspending envelope release surfaces the child's panic", async () => {
  const trace = await run(
    pkg({
      strings: ["child close panicked"],
      aggregates: [
        { id: 0, name: "Child", fields: [] },
        { id: 1, name: "Envelope", fields: ["child"] },
      ],
      resources: [{ kind: "record", shape: 0, close: 1 }],
      runtime_families: [{ id: 0, family: "ActorRequestRelease" }],
      suspend_kinds: ["Sleep"],
      functions: [
        fn(0, "main", [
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
              {
                op: "aggregate.make",
                dst: 1,
                shape: 1,
                fields: [0],
                span: null,
              },
            ],
            {
              op: "runtime.call",
              family: 0,
              args: [{ value: 1, decision: "move" }],
              result: null,
              result_shape: null,
              normal: { to: 1, args: [] },
              unwind: null,
              span: null,
            },
          ),
          block(1, [], RETURN_UNIT),
        ]),
        fn(
          1,
          "Child.close",
          [
            block(
              0,
              [
                {
                  op: "const.int",
                  dst: 1,
                  value: "1000000",
                  ty: "i64",
                  span: null,
                },
              ],
              {
                op: "suspend",
                kind: "Sleep",
                inputs: [{ value: 1, decision: "copy" }],
                result: null,
                resumes: [{ to: 1, args: [] }],
                cancel: { to: 2, args: [] },
                unwind: null,
                span: null,
              },
            ),
            block(1, [{ op: "const.str", dst: 2, str: 0, span: null }], {
              op: "panic",
              message: { value: 2, decision: "move" },
              cleanup: { to: 2, args: [] },
              span: null,
            }),
            block(2, [], { op: "resume_unwind", span: null }),
          ],
          { params: [{ value: 0, own: "owned" }] },
        ),
      ],
    }),
  );
  const failures = trace.final_state.runtime_failures;
  assert.equal(trace.result, "panic", JSON.stringify(failures));
  assert.equal(failures.length, 1);
  assert.equal(failures[0].hew_fault.kind, "UserPanic");
  assert.equal(failures[0].message, "child close panicked");
});

test("v1: legacy binary equality compares actor handle identities", async () => {
  const spawn = (value, to) => ({
    op: "actor.call",
    operation: { op: "spawn", actor: 0 },
    args: [],
    result: { value, own: "none" },
    result_shape: null,
    error_shape: null,
    normal: { to, args: [] },
    unwind: null,
    span: null,
  });
  const comparisons = [
    ["Equal", 0],
    ["Equal", 1],
    ["NotEqual", 0],
    ["NotEqual", 1],
  ];
  const trace = await run(
    pkg({
      actors: [
        {
          id: 0,
          name: "Worker",
          state_fields: [],
          handlers: [],
          stop: [],
          overflow: "block",
        },
      ],
      runtime_families: [
        { id: 0, family: "Print", detail: { kind: "Bool", newline: true } },
      ],
      functions: [
        fn(0, "main", [
          block(0, [], spawn(0, 1)),
          block(1, [], spawn(1, 2)),
          ...comparisons.map(([binary_op, rhs], index) =>
            block(
              index + 2,
              [
                {
                  op: "binary",
                  binary_op,
                  lhs: 0,
                  rhs,
                  dst: index + 2,
                  ty: "Worker",
                  span: null,
                },
              ],
              printTerm(index + 2, index + 3),
            ),
          ),
          block(6, [], RETURN_UNIT),
        ]),
      ],
    }),
  );
  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
  assert.equal(stdout(trace), "true\nfalse\nfalse\ntrue\n");
});

function greeting() {
  return pkg({
    strings: ["hello, sandbox"],
    runtime_families: [PRINT_LN],
    functions: [
      fn(0, "main", [
        block(
          0,
          [{ op: "const.str", dst: 0, str: 0, span: null }],
          printTerm(0, 1),
        ),
        block(1, [{ op: "destroy_value", value: 0, span: null }], RETURN_UNIT),
      ]),
    ],
  });
}

test("v1: a package prints its string literal and exits 0", async () => {
  const trace = await run(greeting());
  assert.equal(trace.result, "ok");
  assert.equal(stdout(trace), "hello, sandbox\n");
  assert.equal(trace.final_state.exit_code, 0);
});

test("v1: cancellation before entry prevents even a synchronous print", async () => {
  for (const beforeCall of [true, false]) {
    const controller = new AbortController();
    if (beforeCall) controller.abort();
    const running = runBytecode(greeting(), { signal: controller.signal });
    // Admission can yield before the first instruction.
    if (!beforeCall) controller.abort();
    const trace = await running;
    assert.equal(trace.result, "panic");
    assert.match(
      trace.final_state.runtime_failures[0].message,
      /execution cancelled/,
    );
    assert.equal(trace.final_state.step_count, 0);
    assert.equal(stdout(trace), "");
  }
});

test("v1: an entry that returns a status publishes it as the exit code", async () => {
  const trace = await run(
    pkg({
      entry: { function: 0, exit: "status" },
      functions: [
        fn(0, "main", [
          block(
            0,
            [{ op: "const.int", dst: 0, value: "7", ty: "i64", span: null }],
            {
              op: "return",
              value: { value: 0, decision: "move" },
              span: null,
            },
          ),
        ]),
      ],
    }),
  );

  assert.equal(trace.result, "ok");
  assert.equal(trace.final_state.exit_code, 7);
});

test("v1: copy_value is a deep clone, so mutating the original leaves the copy alone", async () => {
  // let v = Vec::new(); let c = v.clone(); v.push(1); print(c.len()); print(v.len())
  const trace = await run(
    pkg({
      runtime_families: [
        PRINT_LN,
        { id: 1, family: "Vector", detail: "New" },
        { id: 2, family: "Vector", detail: "Push" },
        { id: 3, family: "Vector", detail: "Len" },
        { id: 4, family: "I64ToString" },
      ],
      functions: [
        fn(0, "main", [
          block(0, [], {
            op: "runtime.call",
            family: 1,
            args: [],
            result: { value: 0, own: "owned" },
            result_shape: null,
            normal: { to: 1, args: [0] },
            unwind: null,
            span: null,
          }),
          block(
            1,
            [
              { op: "copy_value", dst: 2, source: 1, span: null },
              { op: "const.int", dst: 3, value: "1", ty: "i64", span: null },
            ],
            {
              op: "runtime.call",
              family: 2,
              args: [
                { value: 1, decision: "move" },
                { value: 3, decision: "move" },
              ],
              result: { value: 4, own: "owned" },
              result_shape: null,
              normal: { to: 2, args: [] },
              unwind: null,
              span: null,
            },
            [{ value: 1, own: "owned" }],
          ),
          // The copy's length, then the mutated original's length.
          block(2, [], lenCall(2, 5, 3)),
          block(3, [], toStringCall(5, 6, 4)),
          block(4, [], printTerm(6, 5)),
          block(5, [], lenCall(4, 7, 6)),
          block(6, [], toStringCall(7, 8, 7)),
          block(7, [], printTerm(8, 8)),
          block(8, [], RETURN_UNIT),
        ]),
      ],
    }),
  );

  assert.equal(trace.result, "ok");
  assert.equal(stdout(trace), "0\n1\n");
});

function lenCall(vector, dst, to) {
  return {
    op: "runtime.call",
    family: 3,
    args: [{ value: vector, decision: "borrow" }],
    result: { value: dst, own: "owned" },
    result_shape: null,
    normal: { to, args: [] },
    unwind: null,
    span: null,
  };
}

function toStringCall(value, dst, to) {
  return {
    op: "runtime.call",
    family: 4,
    args: [{ value, decision: "copy" }],
    result: { value: dst, own: "owned" },
    result_shape: null,
    normal: { to, args: [] },
    unwind: null,
    span: null,
  };
}

test("v1: a store through a place is visible through a live loan of it", async () => {
  const trace = await run(
    pkg({
      strings: ["before", "after"],
      runtime_families: [PRINT_LN],
      functions: [
        fn(
          0,
          "main",
          [
            block(
              0,
              [
                { op: "const.str", dst: 0, str: 0, span: null },
                { op: "alloc_place", place: 0, span: null },
                { op: "store.init", place: 0, value: 0, span: null },
                // The loan is taken before the assignment, and read after it.
                { op: "load.borrow", dst: 1, place: 0, span: null },
                { op: "const.str", dst: 2, str: 1, span: null },
                { op: "store.assign", place: 0, value: 2, span: null },
              ],
              printTerm(1, 1),
            ),
            block(
              1,
              [
                { op: "end_borrow", borrow: 1, span: null },
                { op: "end_lifetime", place: 0, span: null },
              ],
              RETURN_UNIT,
            ),
          ],
          { places: [{ id: 0, origin: "local" }] },
        ),
      ],
    }),
  );

  assert.equal(trace.result, "ok");
  assert.equal(stdout(trace), "after\n");
});

test("v1: an out-of-bounds index takes the unwind edge before the program ends", async () => {
  const indexPackage = (at) =>
    pkg({
      strings: ["cleanup ran"],
      runtime_families: [
        PRINT_LN,
        { id: 1, family: "Vector", detail: "New" },
        { id: 2, family: "Vector", detail: "Index" },
        { id: 3, family: "Vector", detail: "Push" },
        { id: 4, family: "I64ToString" },
      ],
      functions: [
        fn(0, "main", [
          block(0, [], {
            op: "runtime.call",
            family: 1,
            args: [],
            result: { value: 0, own: "owned" },
            result_shape: null,
            normal: { to: 1, args: [0] },
            unwind: null,
            span: null,
          }),
          block(
            1,
            [{ op: "const.int", dst: 2, value: "42", ty: "i64", span: null }],
            {
              op: "runtime.call",
              family: 3,
              args: [
                { value: 1, decision: "move" },
                { value: 2, decision: "move" },
              ],
              result: { value: 3, own: "owned" },
              result_shape: null,
              normal: { to: 2, args: [3] },
              unwind: null,
              span: null,
            },
            [{ value: 1, own: "owned" }],
          ),
          block(
            2,
            [
              {
                op: "const.int",
                dst: 5,
                value: String(at),
                ty: "i64",
                span: null,
              },
            ],
            {
              op: "runtime.call",
              family: 2,
              args: [
                { value: 4, decision: "borrow" },
                { value: 5, decision: "borrow" },
              ],
              result: { value: 6, own: "owned" },
              result_shape: null,
              normal: { to: 3, args: [] },
              unwind: { to: 5, args: [] },
              span: null,
            },
            [{ value: 4, own: "owned" }],
          ),
          block(3, [], toStringCall(6, 7, 4)),
          block(4, [], printTerm(7, 6)),
          // The unwind edge: run cleanup, then keep unwinding.
          block(
            5,
            [{ op: "const.str", dst: 8, str: 0, span: null }],
            printTerm(8, 7),
          ),
          block(6, [], RETURN_UNIT),
          block(7, [], { op: "resume_unwind", span: null }),
        ]),
      ],
    });

  const trapped = await run(indexPackage(9));
  assert.equal(trapped.result, "trap");
  assert.equal(
    stdout(trapped),
    "cleanup ran\n",
    "the cleanup the package names runs before the program ends",
  );
  // A failing run reports no exit code: the kind travels in runtime_failures,
  // and the page turns it into 205. Native exits 1 for every fault, so
  // publishing a status here would put the VM and native at odds in parity.
  assert.equal(trapped.final_state.exit_code, null);
  assert.equal(
    trapped.final_state.runtime_failures[0].trap_kind,
    "vector_bounds",
  );

  // Negative control: the same package with an index in range never reaches
  // the unwind edge.
  const fine = await run(indexPackage(0));
  assert.equal(fine.result, "ok");
  assert.equal(stdout(fine), "42\n");
  assert.equal(fine.final_state.exit_code, 0);
});

test("v1: checked.binary takes the failure edge the package names instead of trapping", async () => {
  const overflowing = (lhs) =>
    pkg({
      strings: ["overflowed"],
      runtime_families: [PRINT_LN, { id: 1, family: "I64ToString" }],
      functions: [
        fn(0, "main", [
          block(
            0,
            [
              {
                op: "const.int",
                dst: 0,
                value: String(lhs),
                ty: "i32",
                span: null,
              },
              { op: "const.int", dst: 1, value: "1", ty: "i32", span: null },
            ],
            {
              op: "checked.binary",
              binary_op: "Add",
              lhs: 0,
              rhs: 1,
              ty: "i32",
              result: { value: 2, own: "owned" },
              normal: { to: 1, args: [] },
              failures: [
                { trap: "integer_overflow", edge: { to: 3, args: [] } },
              ],
              span: null,
            },
          ),
          block(1, [], toStringCall2(2, 3, 2)),
          block(2, [], printTerm(3, 4)),
          block(
            3,
            [{ op: "const.str", dst: 4, str: 0, span: null }],
            printTerm(4, 4),
          ),
          block(4, [], RETURN_UNIT),
        ]),
      ],
    });

  // i32's largest value plus one leaves on the named overflow edge, and the
  // program keeps running: the VM never trapped on its own.
  const overflowed = await run(overflowing(2147483647));
  assert.equal(overflowed.result, "ok");
  assert.equal(stdout(overflowed), "overflowed\n");
  assert.equal(overflowed.final_state.exit_code, 0);

  // Negative control: one below the bound stays on the normal edge.
  const fine = await run(overflowing(2147483646));
  assert.equal(fine.result, "ok");
  assert.equal(stdout(fine), "2147483647\n");
});

/// A signed division whose failure edges print which trap fired. `minTrap`
/// names the edge for the signed minimum by -1: `signed_min_div_neg_one` today,
/// `integer_overflow` in packages emitted before that trap kind existed.
function signedDivision(op, ty, lhs, rhs, minTrap = "signed_min_div_neg_one") {
  return pkg({
    strings: ["divided by zero", "signed minimum by -1"],
    runtime_families: [PRINT_LN, { id: 1, family: "I64ToString" }],
    functions: [
      fn(0, "main", [
        block(
          0,
          [
            { op: "const.int", dst: 0, value: String(lhs), ty, span: null },
            { op: "const.int", dst: 1, value: String(rhs), ty, span: null },
          ],
          {
            op: "checked.binary",
            binary_op: op,
            lhs: 0,
            rhs: 1,
            ty,
            result: { value: 2, own: "owned" },
            normal: { to: 1, args: [] },
            failures: [
              { trap: "divide_by_zero", edge: { to: 3, args: [] } },
              { trap: minTrap, edge: { to: 5, args: [] } },
            ],
            span: null,
          },
        ),
        block(1, [], toStringCall2(2, 3, 2)),
        block(2, [], printTerm(3, 4)),
        block(
          3,
          [{ op: "const.str", dst: 4, str: 0, span: null }],
          printTerm(4, 4),
        ),
        block(4, [], RETURN_UNIT),
        block(
          5,
          [{ op: "const.str", dst: 5, str: 1, span: null }],
          printTerm(5, 4),
        ),
      ]),
    ],
  });
}

test("v1: signed MIN / -1 and MIN % -1 take the signed-minimum edge at every width", async () => {
  for (const bits of [8n, 16n, 32n, 64n]) {
    const ty = `i${bits}`;
    const min = -(1n << (bits - 1n));
    for (const op of ["Divide", "Modulo"]) {
      // The quotient is unrepresentable and the remainder, though 0, traps
      // with it, exactly as native does.
      const trapped = await run(signedDivision(op, ty, min, -1n));
      assert.equal(stdout(trapped), "signed minimum by -1\n", `${ty} ${op}`);

      // Negative controls: a divisor of 1 or a dividend above the minimum
      // stays on the normal edge, and zero still names its own edge.
      assert.equal(
        stdout(await run(signedDivision(op, ty, min, 1n))),
        op === "Divide" ? `${min}\n` : "0\n",
        `${ty} ${op} by 1`,
      );
      assert.equal(
        stdout(await run(signedDivision(op, ty, min + 1n, -1n))),
        op === "Divide" ? `${-(min + 1n)}\n` : "0\n",
        `${ty} ${op} above the minimum`,
      );
      assert.equal(
        stdout(await run(signedDivision(op, ty, min, 0n))),
        "divided by zero\n",
        `${ty} ${op} by zero`,
      );
    }
  }
});

test("v1: an earlier package's overflow edge catches signed MIN / -1 and MIN % -1", async () => {
  for (const bits of [8n, 16n, 32n, 64n]) {
    const ty = `i${bits}`;
    const min = -(1n << (bits - 1n));
    for (const op of ["Divide", "Modulo"]) {
      const old = (lhs, rhs) =>
        signedDivision(op, ty, lhs, rhs, "integer_overflow");
      assert.equal(
        stdout(await run(old(min, -1n))),
        "signed minimum by -1\n",
        `${ty} ${op}`,
      );
      assert.equal(
        stdout(await run(old(min + 1n, -1n))),
        op === "Divide" ? `${-(min + 1n)}\n` : "0\n",
        `${ty} ${op} above the minimum`,
      );
    }
  }
});

function toStringCall2(value, dst, to) {
  return {
    op: "runtime.call",
    family: 1,
    args: [{ value, decision: "copy" }],
    result: { value: dst, own: "owned" },
    result_shape: null,
    normal: { to, args: [] },
    unwind: null,
    span: null,
  };
}

test("v1: switch.variant dispatches on the recorded tag", async () => {
  const forTag = (tag) =>
    pkg({
      strings: ["none", "some"],
      variants: [
        {
          id: 0,
          name: "Option",
          cases: [
            { name: "Some", fields: ["0"] },
            { name: "None", fields: [] },
          ],
        },
      ],
      runtime_families: [PRINT_LN],
      functions: [
        fn(0, "main", [
          block(
            0,
            [
              { op: "const.int", dst: 0, value: "5", ty: "i64", span: null },
              {
                op: "variant.make",
                dst: 1,
                shape: 0,
                variant: tag,
                fields: tag === 0 ? [0] : [],
                span: null,
              },
            ],
            {
              op: "switch.variant",
              shape: 0,
              scrutinee: 1,
              arms: [
                {
                  variant: 0,
                  fields: [{ value: 2, own: "none" }],
                  edge: { to: 1, args: [] },
                },
                { variant: 1, fields: [], edge: { to: 3, args: [] } },
              ],
              span: null,
            },
          ),
          block(
            1,
            [{ op: "const.str", dst: 3, str: 1, span: null }],
            printTerm(3, 2),
          ),
          block(2, [], RETURN_UNIT),
          block(
            3,
            [{ op: "const.str", dst: 4, str: 0, span: null }],
            printTerm(4, 2),
          ),
        ]),
      ],
    });

  assert.equal(stdout(await run(forTag(0))), "some\n");
  assert.equal(stdout(await run(forTag(1))), "none\n");
});

test("v1: switch.variant does not join equal display names across shapes", async () => {
  const trace = await run(
    pkg({
      variants: [
        { id: 0, name: "Choice", cases: [{ name: "Yes", fields: [] }] },
        { id: 1, name: "Choice", cases: [{ name: "Yes", fields: [] }] },
      ],
      functions: [
        fn(0, "main", [
          block(
            0,
            [
              {
                op: "variant.make",
                dst: 0,
                shape: 0,
                variant: 0,
                fields: [],
                span: null,
              },
            ],
            {
              op: "switch.variant",
              shape: 1,
              scrutinee: 0,
              arms: [{ variant: 0, fields: [], edge: { to: 1, args: [] } }],
              span: null,
            },
          ),
          block(1, [], RETURN_UNIT),
        ]),
      ],
    }),
  );
  assert.equal(trace.result, "runtime_failure");
});

test("v1: a stdin line read resumes with the raw line bytes, then empty bytes at end of input", async () => {
  const trace = await run(
    pkg({
      runtime_families: [PRINT_LN, { id: 1, family: "BytesDecodeUtf8Lossy" }],
      suspend_kinds: ["NativeIo"],
      functions: [
        fn(0, "main", [
          block(0, [], readLineTerm(0, 1)),
          block(1, [], decodeTerm(0, 10, 2)),
          block(2, [], printTerm(10, 3)),
          block(3, [], readLineTerm(1, 4)),
          block(4, [], decodeTerm(1, 11, 5)),
          block(5, [], printTerm(11, 6)),
          block(6, [], readLineTerm(2, 7)),
          block(7, [], decodeTerm(2, 12, 8)),
          block(8, [], printTerm(12, 9)),
          block(9, [], RETURN_UNIT),
        ]),
      ],
    }),
    { inputs: [{ kind: "stdin", data: "first\r\nsecond" }] },
  );

  assert.equal(trace.result, "ok");
  assert.equal(stdout(trace), "first\r\n\nsecond\n\n");
});

// WASI preopens do not grant the browser VM access to guest paths. The VM
// accepts file operations only through a host-supplied directory handle.
for (const [operation, missing] of [
  ["TcpRead", "NativeIo::TcpRead"],
  ["FileOpenRead", "directoryRoots.read"],
  ["FileOpenWrite", "directoryRoots.write"],
  ["StreamOpenFile", "directoryRoots.read"],
]) {
  test(`v1: ${operation} without its host capability is refused at load`, async () => {
    const program = pkg({
      runtime_families: [PRINT_LN],
      suspend_kinds: ["NativeIo"],
      functions: [
        fn(0, "main", [
          block(0, [], {
            ...readLineTerm(0, 1),
            detail: { operation },
          }),
          block(1, [], RETURN_UNIT),
        ]),
      ],
    });
    assertRejected(await run(program), missing);
  });
}

function decodeTerm(source, dst, to) {
  return {
    op: "runtime.call",
    family: 1,
    args: [{ value: source, decision: "borrow" }],
    callbacks: [],
    result: { value: dst, own: "owned" },
    result_shape: null,
    normal: { to, args: [] },
    unwind: null,
    span: null,
  };
}

function readLineTerm(dst, to) {
  return {
    op: "suspend",
    kind: "NativeIo",
    detail: { operation: "StdinReadLine" },
    inputs: [],
    result: { value: dst, own: "owned" },
    result_shape: null,
    resumes: [{ to, args: [] }],
    cancel: { to, args: [] },
    unwind: null,
    span: null,
  };
}

test("v1: a seeded program prints the same numbers whatever the chaos seed is", async () => {
  const randomPackage = pkg({
    runtime_families: [
      PRINT_LN,
      { id: 1, family: "I64ToString" },
      { id: 2, family: "Print", detail: { kind: "F64", newline: true } },
    ],
    externs: [
      { id: 0, symbol: "hew_random_seed" },
      { id: 1, symbol: "hew_random_randint" },
      { id: 2, symbol: "hew_random_random" },
    ],
    functions: [
      fn(0, "main", [
        block(
          0,
          [{ op: "const.int", dst: 0, value: "1", ty: "i64", span: null }],
          {
            op: "extern.call",
            extern: 0,
            args: [{ value: 0, decision: "copy" }],
            result: null,
            result_shape: null,
            normal: { to: 1, args: [] },
            unwind: null,
            span: null,
          },
        ),
        block(
          1,
          [
            { op: "const.int", dst: 1, value: "0", ty: "i64", span: null },
            { op: "const.int", dst: 2, value: "99", ty: "i64", span: null },
          ],
          {
            op: "extern.call",
            extern: 1,
            args: [
              { value: 1, decision: "copy" },
              { value: 2, decision: "copy" },
            ],
            result: { value: 3, own: "owned" },
            result_shape: null,
            normal: { to: 2, args: [] },
            unwind: null,
            span: null,
          },
        ),
        block(2, [], toStringCall2(3, 4, 3)),
        block(3, [], printTerm(4, 4)),
        block(4, [], {
          op: "extern.call",
          extern: 2,
          args: [],
          result: { value: 5, own: "owned" },
          result_shape: null,
          normal: { to: 5, args: [] },
          unwind: null,
          span: null,
        }),
        block(5, [], { ...printTerm(5, 6), family: 2 }),
        block(6, [], RETURN_UNIT),
      ]),
    ],
  });

  // A seeded integer draw followed by a float shares the native MT19937 stream,
  // independently of the scheduler's seed.
  assert.equal(stdout(await run(randomPackage, { seed: 1 })), "17\n0.569204\n");
  assert.equal(
    stdout(await run(randomPackage, { seed: 9999 })),
    "17\n0.569204\n",
  );
});

// ── admission ───────────────────────────────────────────────────────────────

/// A package that would print if it ever started, so a rejection proves no
/// instruction ran rather than merely that nothing was printed by accident.
function wouldPrint(extra) {
  return pkg({
    strings: ["this must never be printed"],
    runtime_families: [PRINT_LN, ...(extra.runtime_families ?? [])],
    suspend_kinds: extra.suspend_kinds ?? [],
    externs: extra.externs ?? [],
    functions: [
      fn(0, "main", [
        block(
          0,
          [{ op: "const.str", dst: 0, str: 0, span: null }],
          printTerm(0, 1),
        ),
        block(1, [], RETURN_UNIT),
      ]),
    ],
  });
}

function assertRejected(trace, named) {
  assert.equal(trace.result, "sandbox_rejected");
  assert.equal(trace.final_state.status, "sandbox_rejected");
  assert.deepEqual(
    trace.final_state.stdout,
    [],
    "no instruction runs before admission",
  );
  assert.equal(trace.final_state.step_count, 0);
  assert.equal(trace.final_state.sandbox_rejections.length, 1);
  assert.equal(trace.final_state.sandbox_rejections[0].capability, named);
  assert.ok(
    trace.events.some(
      (event) =>
        event.type === "sandbox.rejected" &&
        event.rejection.capability === named,
    ),
    "the trace carries a sandbox.rejected event naming the capability",
  );
}

test("v1: a native-only runtime family is refused at load", async () => {
  assertRejected(
    await run(
      wouldPrint({
        runtime_families: [{ id: 1, family: "FileRead", detail: "Open" }],
      }),
    ),
    "FileRead::Open",
  );
});

test("v1: an unknown runtime identity is rejected before any output", async () => {
  const trace = await run(
    wouldPrint({ runtime_families: [{ id: 1, family: "NoSuchFamily" }] }),
  );
  assert.equal(trace.result, "sandbox_rejected");
  assert.equal(
    trace.final_state.sandbox_rejections[0].category,
    "invalid_package",
  );
  assert.deepEqual(trace.final_state.stdout, []);
  assert.equal(trace.final_state.step_count, 0);
});

test("v1: an extern symbol with no shim is refused at load", async () => {
  assertRejected(
    await run(wouldPrint({ externs: [{ id: 0, symbol: "hew_open_socket" }] })),
    "hew_open_socket",
  );
});

test("v1: a package with no entry is refused rather than picking a function to run", async () => {
  const headless = wouldPrint({});
  delete headless.entry;
  const trace = await run(headless);
  assert.equal(trace.result, "sandbox_rejected");
  assert.deepEqual(trace.final_state.stdout, []);
});

/// `down` recurses without end. Its entry safepoint is the stack check, so the
/// call past the frame limit fails with `StackOverflow` and each frame unwinds
/// through its own cleanup edge.
function recursionPackage() {
  const safepoint = {
    op: "suspend",
    kind: "Safepoint",
    detail: { budget: 4000 },
    inputs: [],
    result: null,
    resumes: [{ to: 1, args: [] }],
    cancel: { to: 2, args: [] },
    unwind: null,
    span: null,
  };
  const recurse = {
    op: "call",
    callee: 1,
    args: [],
    result: null,
    normal: { to: 3, args: [] },
    unwind: { to: 2, args: [] },
    span: null,
  };
  return pkg({
    suspend_kinds: ["Safepoint"],
    functions: [
      fn(0, "main", [
        block(0, [], {
          op: "call",
          callee: 1,
          args: [],
          result: null,
          normal: { to: 1, args: [] },
          unwind: { to: 2, args: [] },
          span: null,
        }),
        block(1, [], RETURN_UNIT),
        block(2, [], { op: "resume_unwind", span: null }),
      ]),
      fn(1, "down", [
        block(0, [], safepoint),
        block(1, [], recurse),
        block(2, [], { op: "resume_unwind", span: null }),
        block(3, [], RETURN_UNIT),
      ]),
    ],
  });
}

/// A call tree of `depth` levels whose every entry is a stack check alone, as
/// native code compiles a function that neither loops nor recurses. Each
/// function calls the one below it twice.
function callTreePackage(depth) {
  const entry = (next) => ({
    op: "suspend",
    kind: "Safepoint",
    detail: { budget: 4000, stack_check_only: true },
    inputs: [],
    result: null,
    resumes: [{ to: next, args: [] }],
    cancel: { to: 2, args: [] },
    unwind: null,
    span: null,
  });
  const call = (callee, to) => ({
    op: "call",
    callee,
    args: [],
    result: null,
    normal: { to, args: [] },
    unwind: { to: 2, args: [] },
    span: null,
  });
  const functions = [
    fn(0, "main", [
      block(0, [], call(depth, 1)),
      block(1, [], RETURN_UNIT),
      block(2, [], { op: "resume_unwind", span: null }),
    ]),
    fn(1, "leaf", [
      block(0, [], entry(1)),
      block(1, [], RETURN_UNIT),
      block(2, [], { op: "resume_unwind", span: null }),
    ]),
  ];
  for (let id = 2; id <= depth; id += 1)
    functions.push(
      fn(id, `level${id}`, [
        block(0, [], entry(1)),
        block(1, [], call(id - 1, 3)),
        block(2, [], { op: "resume_unwind", span: null }),
        block(3, [], call(id - 1, 4)),
        block(4, [], RETURN_UNIT),
      ]),
    );
  return pkg({ suspend_kinds: ["Safepoint"], functions });
}

test("v1: work under entries that do not poll still moves the clock", async () => {
  // 2^13 - 1 entries: two spent budgets of 4000.
  const trace = await run(callTreePackage(13), { stepBudget: 1_000_000 });
  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
  const advances = trace.events.filter(
    (event) => event.type === "clock.virtual_advance",
  );
  assert.deepEqual(
    advances.map((event) => event.amount_ms),
    [1, 1],
  );
});

test("v1: recursion past the frame limit fails with StackOverflow", async () => {
  const trace = await run(recursionPackage(), { stepBudget: 10_000_000 });
  assert.equal(
    trace.result,
    "trap",
    JSON.stringify(trace.final_state.runtime_failures),
  );
  const [failure] = trace.final_state.runtime_failures;
  assert.equal(failure.trap_kind, "stack_overflow");
  assert.deepEqual(failure.hew_fault, { code: 215, kind: "StackOverflow" });
  assert.equal(
    trace.final_state.stderr.join(""),
    "hew: failure: StackOverflow (215)\n",
  );
});

function deadlineCall(symbol, dst, to, args = []) {
  return {
    op: "extern.call",
    extern: symbol,
    args: args.map((value) => ({ value, decision: "copy" })),
    result: dst === null ? null : { value: dst, own: "none" },
    result_shape: null,
    normal: { to, args: [] },
    unwind: null,
    span: null,
  };
}

test("v1: virtual expiry leaves the next stdin line unread and reports TimedOut", async () => {
  const trace = await run(
    pkg({
      runtime_families: [
        PRINT_LN,
        { id: 1, family: "I64ToString" },
        { id: 2, family: "FileRead", detail: "LastErrorKind" },
        { id: 3, family: "BytesDecodeUtf8Lossy" },
      ],
      externs: [
        { id: 0, symbol: "hew_io_deadline_enter" },
        { id: 1, symbol: "hew_io_deadline_leave" },
      ],
      suspend_kinds: ["NativeIo"],
      functions: [
        fn(0, "main", [
          block(
            0,
            [{ op: "const.int", dst: 0, value: "0", ty: "i64", span: null }],
            deadlineCall(0, 7, 1, [0]),
          ),
          block(1, [], readLineTerm(1, 2)),
          block(2, [], deadlineCall(1, null, 3, [7])),
          block(3, [], {
            ...toStringCall2(0, 2, 4),
            family: 2,
            args: [],
          }),
          block(4, [], toStringCall2(2, 3, 5)),
          block(5, [], printTerm(3, 6)),
          block(6, [], readLineTerm(4, 7)),
          block(7, [], { ...decodeTerm(4, 5, 8), family: 3 }),
          block(8, [], printTerm(5, 9)),
          block(9, [], RETURN_UNIT),
        ]),
      ],
    }),
    { inputs: [{ kind: "stdin", data: "available" }] },
  );
  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
  assert.equal(stdout(trace), "4\navailable\n");
});

test("v1: deadline_remaining reports virtual nanoseconds of the earliest scope", async () => {
  const trace = await run(
    pkg({
      runtime_families: [PRINT_LN, { id: 1, family: "I64ToString" }],
      externs: [{ id: 0, symbol: "hew_deadline_remaining" }],
      functions: [
        fn(0, "main", [
          block(
            0,
            [
              { op: "const.int", dst: 0, value: "50", ty: "i64", span: null },
              { op: "const.int", dst: 1, value: "80", ty: "i64", span: null },
              {
                op: "task_scope.enter",
                scope: 0,
                parent: null,
                duration: 0,
                span: null,
              },
              {
                op: "task_scope.enter",
                scope: 1,
                parent: 0,
                duration: 1,
                span: null,
              },
            ],
            deadlineCall(0, 2, 1),
          ),
          block(1, [], toStringCall2(2, 3, 2)),
          block(2, [], printTerm(3, 3)),
          block(
            3,
            [
              { op: "task_scope.close", scope: 1, span: null },
              { op: "task_scope.close", scope: 0, span: null },
            ],
            deadlineCall(0, 4, 4),
          ),
          block(4, [], toStringCall2(4, 5, 5)),
          block(5, [], printTerm(5, 6)),
          block(6, [], RETURN_UNIT),
        ]),
      ],
    }),
  );
  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
  assert.equal(stdout(trace), "50\n-1\n");
});

test("v1: positive file deadline waits for host promise without advancing virtual time", async () => {
  const savedStorage = Object.getOwnPropertyDescriptor(
    globalThis.navigator,
    "storage",
  );
  const root = {
    kind: "directory",
    name: "root",
    async resolve(target) {
      return target === root ? [] : null;
    },
    async getFileHandle(name) {
      assert.equal(name, "note.txt");
      await new Promise((resolve) => setTimeout(resolve, 10));
      return {
        kind: "file",
        name,
        async getFile() {
          await new Promise((resolve) => setTimeout(resolve, 10));
          return new Blob(["from-host"]);
        },
      };
    },
  };
  Object.defineProperty(globalThis.navigator, "storage", {
    configurable: true,
    value: {
      async getDirectory() {
        return root;
      },
    },
  });
  try {
    const trace = await run(
      pkg({
        strings: ["note.txt"],
        runtime_families: [
          PRINT_LN,
          { id: 1, family: "BytesDecodeUtf8Lossy" },
        ],
        externs: [
          { id: 0, symbol: "hew_io_deadline_enter" },
          { id: 1, symbol: "hew_io_deadline_leave" },
          { id: 2, symbol: "hew_file_read_bytes" },
        ],
        functions: [
          fn(0, "main", [
            block(
              0,
              [
                {
                  op: "const.int",
                  dst: 0,
                  value: "3600000000000",
                  ty: "i64",
                  span: null,
                },
                { op: "const.str", dst: 1, str: 0, span: null },
              ],
              deadlineCall(0, 2, 1, [0]),
            ),
            block(1, [], {
              op: "extern.call",
              extern: 2,
              args: [{ value: 1, decision: "borrow" }],
              result: { value: 3, own: "owned" },
              result_shape: null,
              normal: { to: 2, args: [] },
              unwind: null,
              span: null,
            }),
            block(2, [], deadlineCall(1, null, 3, [2])),
            block(3, [], decodeTerm(3, 4, 4)),
            block(4, [], printTerm(4, 5)),
            block(5, [], RETURN_UNIT),
          ]),
        ],
      }),
      { directoryRoots: { read: root } },
    );
    assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
    assert.equal(stdout(trace), "from-host\n");
    assert.equal(trace.final_state.virtual_clock.current_ms, 0);
  } finally {
    if (savedStorage) {
      Object.defineProperty(globalThis.navigator, "storage", savedStorage);
    } else {
      delete globalThis.navigator.storage;
    }
  }
});
