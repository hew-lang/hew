import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import {
  bridgesFromWasmModule,
  buildPlaygroundState,
  runForResult,
  runBytecode,
  runProgram,
} from "../dist/interpreter/index.js";
import { packageNeedsWasmBridges } from "../dist/interpreter/wasm-bridges.js";
import { HEW_TRAP_CODES } from "../dist/interpreter/v1/failure-limits.generated.js";
import { assertFixtureTrace } from "./support/fixture-trace.mjs";
import { loadTestWasm } from "./support/wasm-test-module.mjs";

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const repoRoot = path.resolve(root, "..");
process.env.HEWPATH = repoRoot;
const wasmModule = await loadTestWasm(test, { retainArtifacts: true });
const wasmBridges = bridgesFromWasmModule(wasmModule);
globalThis.__hewSandboxCompileToSandboxBytecode =
  wasmModule.compileToSandboxBytecode ??
  wasmModule.default?.compileToSandboxBytecode;
assert.equal(
  typeof globalThis.__hewSandboxCompileToSandboxBytecode,
  "function",
);
globalThis.__hewSandboxExecuteCodec = wasmBridges.codecBridge;
globalThis.__hewSandboxCompileRegex = wasmBridges.regexBridge;
globalThis.__hewSandboxExecuteCalendar = wasmBridges.calendarBridge;
globalThis.__hewSandboxUnicode = wasmBridges.unicodeBridge;
globalThis.__hewSandboxExecuteCrypto = wasmBridges.cryptoBridge;
globalThis.__hewSandboxExecuteUrl = wasmBridges.urlBridge;
globalThis.__hewSandboxParseXml = wasmBridges.xmlBridge;
globalThis.__hewSandboxNewProtobuf = wasmBridges.protobufBridge;
globalThis.__hewSandboxCompileGlob = wasmBridges.globBridge;

test.after(() => {
  delete globalThis.__hewSandboxCompileToSandboxBytecode;
  delete globalThis.__hewSandboxExecuteCodec;
  delete globalThis.__hewSandboxCompileRegex;
  delete globalThis.__hewSandboxExecuteCalendar;
  delete globalThis.__hewSandboxUnicode;
  delete globalThis.__hewSandboxExecuteCrypto;
  delete globalThis.__hewSandboxExecuteUrl;
  delete globalThis.__hewSandboxParseXml;
  delete globalThis.__hewSandboxNewProtobuf;
  delete globalThis.__hewSandboxCompileGlob;
});

// Keep current emitter behaviour checked independently of the recorded v1
// packages, which deliberately retain older valid lowering and omitted fields.
for (const dir of fs.readdirSync(path.join(root, "fixtures"))) {
  const fixture = path.join(root, "fixtures", dir);
  if (!fs.existsSync(path.join(fixture, "bytecode.json"))) continue;
  test(`freshly compiled fixture replay: ${dir}`, async () => {
    const source = fs.readFileSync(path.join(fixture, "main.hew"), "utf8");
    const output = globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    );
    const compiled = typeof output === "string" ? JSON.parse(output) : output;
    assert.ok(compiled.bytecode, JSON.stringify(compiled.diagnostics));
    const expected = JSON.parse(
      fs.readFileSync(path.join(fixture, "expected.trace.json"), "utf8"),
    );
    const actual = await runBytecode(compiled.bytecode, {
      fixtureId: expected.fixture_id,
      traceId: expected.trace_id,
      ...wasmBridges,
      replay: expected.replay,
      sandboxVersion: expected.sandbox_version,
    });
    assertFixtureTrace(actual, expected, dir);
  });
}

test("runProgram returns the shutdown deadline report on stderr", async () => {
  const source = fs.readFileSync(
    path.join(
      root,
      "../tests/core-acceptance/cases/program-end-cut-permanent-child.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 1);
  assert.equal(result.stdout, "started\n");
  assert.match(
    result.stderr,
    /shutdown deadline \(10ms\) reached; cancelled 1 actor/,
  );
});

test("output-only execution consumes replay choices without retaining a new history", async () => {
  const bytecode = JSON.parse(
    fs.readFileSync(
      path.join(root, "fixtures/15-actor-counter/bytecode.json"),
      "utf8",
    ),
  );
  const traced = await runBytecode(bytecode, wasmBridges);
  assert.ok(traced.events.length > 0);
  assert.ok(traced.replay.inputs.length > 0);
  const plain = await runForResult(bytecode, wasmBridges);
  const replay = await runForResult(bytecode, {
    ...wasmBridges,
    replay: traced.replay,
  });
  assert.deepEqual(plain.replay.inputs, []);
  for (const run of [plain, replay]) {
    assert.deepEqual(run.events, []);
    assert.equal(run.result, "ok");
    for (const field of ["stdout", "stderr", "exit_code", "step_count"])
      assert.deepEqual(
        run.final_state[field],
        traced.final_state[field],
        field,
      );
  }
});

test("generator time and arguments are local to the run", async () => {
  const source = `
    import std.os;
    fn main() {
        println(os.args()[0]);
        println(os.args()[1]);
        var i = 0;
        while i < 2000 { i += 1; }
        println(timestamp.now() == timestamp.from_unix_secs(0));
    }
  `;
  const argv = ["user.hew", "α"];
  const replay = {
    virtual_clock: { epoch_ms: 1000, tick_ms: 1, current_ms: 1200 },
  };
  const generated = await runProgram(source, "", undefined, {
    argv,
    replay,
    env: { HEW_GENERATE_POLICY: "" },
  });
  assert.equal(generated.exit_code, 0, JSON.stringify(generated));
  assert.equal(generated.stdout, "hew generate\nα\ntrue\n");
  assert.equal(replay.virtual_clock.current_ms, 1200);
  const ordinary = await runProgram(source, "", undefined, { argv, replay });
  assert.equal(ordinary.exit_code, 0, JSON.stringify(ordinary));
  assert.equal(ordinary.stdout, "user.hew\nα\nfalse\n");
});

test("testing.seed preserves the full replay seed under either policy", async () => {
  const source = `
    import std.testing;
    fn main() { testing.settle(); println(testing.seed()); }
  `;
  const seed = "18446744073709551615";
  for (const schedulerPolicy of ["round_robin", "chaos"]) {
    const result = await runProgram(source, "", undefined, {
      schedulerPolicy,
      replay: { seed },
    });
    assert.equal(result.exit_code, 0, JSON.stringify(result));
    assert.equal(result.stdout, seed + "\n");
  }
});

test("a scheduler budget stops before dispatch without replacing the instruction limit", async () => {
  const program = JSON.parse(
    fs.readFileSync(
      path.join(root, "fixtures/15-actor-counter/bytecode.json"),
      "utf8",
    ),
  );
  const before = await runForResult(program, wasmBridges, 0);
  assert.equal(before.result, "budget_exhausted");
  assert.match(before.final_state.stderr.join(""), /runnable/);
  assert.equal(
    before.final_state.runtime_failures[0].message,
    "scheduler budget exhausted",
  );
  const inside = await runForResult(
    program,
    { ...wasmBridges, stepBudget: 1 },
    100,
  );
  assert.equal(inside.result, "budget_exhausted");
  assert.equal(
    inside.final_state.runtime_failures[0].message,
    "step budget exhausted",
  );
});

test("runProgram respects the host replay budget", async () => {
  const result = await runProgram(
    "fn main() { for i in 0..3 { println(i); } }",
    "",
    undefined,
    { replay: { step_budget: 1 } },
  );
  assert.equal(result.status, "budget_exhausted");
});

test("runProgram hello_world returns stdout and zero exit code", async () => {
  const source = fs.readFileSync(
    path.join(root, "fixtures/01-hello-world/main.hew"),
    "utf8",
  );
  const result = await runProgram(source, "");

  assert.equal(result.stdout, "Hello, sandbox!\n");
  assert.equal(result.exit_code, 0);
  assert.deepEqual(result.diagnostics, []);
});

test("flat binary and pattern forms compile in the browser and execute", async () => {
  const terms = " + x".repeat(3_000);
  const alternatives = Array.from({ length: 2_000 }, (_, n) => n).join(" | ");
  for (const [source, expected] of [
    [
      `fn f(x: i64) -> i64 { x${terms} } fn main() { println(f(1)); }`,
      "3001\n",
    ],
    [
      `fn f(x: i64) -> i64 { match x { ${alternatives} => 1, _ => 0 } }
      fn main() { println(f(1999)); println(f(2000)); }`,
      "1\n0\n",
    ],
  ]) {
    const result = await runProgram(source, "");
    assert.equal(result.exit_code, 0, JSON.stringify(result));
    assert.equal(result.stdout, expected);
    assert.deepEqual(result.diagnostics, []);
  }
});

test("long malformed forms and genuine nesting produce diagnostics", async () => {
  for (const source of [
    `fn main() { let _ = x${" + x".repeat(3_000)} +; }`,
    `fn main() { match 0 { ${Array.from({ length: 2_000 }, (_, n) => n).join(" | ")} | => 1 } }`,
    `fn main() { let _ = ${"(".repeat(2_000)}1${")".repeat(2_000)}; }`,
  ]) {
    const result = await runProgram(source, "");
    assert.equal(result.status, "compile_error");
    assert.ok(
      result.diagnostics.some((diagnostic) => diagnostic.severity === "error"),
    );
  }
  const next = await runProgram('fn main() { println("still usable"); }', "");
  assert.equal(next.exit_code, 0, JSON.stringify(next));
  assert.equal(next.stdout, "still usable\n");
});

for (const name of [
  "or-pattern-alternatives",
  "binary-chain-evaluation",
  "binary-chain-recovery",
]) {
  test(`flat source semantics preserve ${name}`, async () => {
    const source = fs.readFileSync(
      path.join(repoRoot, `tests/core-acceptance/cases/${name}.hew`),
      "utf8",
    );
    const result = await runProgram(source, "");
    if (name !== "binary-chain-evaluation") {
      assert.equal(result.exit_code, 0, JSON.stringify(result));
      assert.equal(
        result.stdout,
        name === "binary-chain-recovery" ? "a1\na2\no1\no2\n" : "",
      );
    } else {
      assert.equal(result.status, "trap", JSON.stringify(result));
      assert.ok(
        result.diagnostics.some(
          (diagnostic) => diagnostic.kind === "integer_overflow",
        ),
      );
      assert.equal(
        result.stdout,
        "a1\na2\nall=false\no1\no2\nany=true\nm1\nm3\nm4\nm5\nmixed=true\nn1\nn2\nn3\nn4\nn5\nsum=14\n10 7 8 true 1\nasbsc\nt1\nt2\n",
      );
    }
  });
}

for (const name of [
  "scope-failure-budget",
  "scope-failure-budget-exhaustion",
]) {
  test(`scope diagnostic budgeting preserves ${name}`, async () => {
    const source = fs.readFileSync(
      path.join(repoRoot, `tests/core-acceptance/cases/${name}.hew`),
      "utf8",
    );
    const output = globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    );
    const compiled = typeof output === "string" ? JSON.parse(output) : output;
    assert.deepEqual(compiled.diagnostics, []);
    assert.ok(compiled.bytecode);
    const trace = await runBytecode(compiled.bytecode, wasmBridges);
    assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
    assert.equal(trace.final_state.exit_code, 0);
    assert.deepEqual(trace.final_state.stdout, []);
    assert.deepEqual(trace.final_state.stderr, []);
    assert.deepEqual(trace.final_state.diagnostics, []);
    assert.deepEqual(trace.final_state.sandbox_rejections, []);
    assert.deepEqual(trace.final_state.runtime_failures, []);
  });
}

for (const [name, expected] of [
  ["capacity", "4\n4\nlimit\n"],
  ["alias", "8\nretained backing\n"],
  ["bytes-slice", "1\nslice capacity\n"],
  ["remote-cow", "5\ndetach transaction\n4\n"],
]) {
  test(`actor-owned budget preserves ${name} accounting through cleanup`, async () => {
    const source = fs.readFileSync(
      path.join(
        repoRoot,
        `tests/core-acceptance/cases/actor-owned-budget-${name}.hew`,
      ),
      "utf8",
    );
    const result = await runProgram(source, "");
    // Handling Trapped preserves the caller. An unsupervised actor crash
    // still leaves the existing unrecovered process-exit debt.
    assert.equal(result.exit_code, 1, JSON.stringify(result));
    assert.equal(result.stdout, expected);
  });
}

test("actor-owned task publication reserves result and pending callable storage", async () => {
  const result = await runProgram(
    `
fn ready() -> i64 { 7 }
#[max_heap(8)]
actor Small {
    receive fn run() -> i64 {
        scope { let task = fork ready(); await task }
    }
}
#[max_heap(16)]
actor Enough {
    receive fn run() -> i64 {
        scope { let task = fork ready(); await task }
    }
}
fn main() -> i64 {
    let enough = spawn Enough;
    match enough.run() { .Ok(n) => println(n), _ => return 2, }
    stop(enough); stopped(enough);
    let small = spawn Small;
    match small.run() { .Err(.Trapped(_)) => println("task limit"), _ => return 3, }
    stopped(small);
    0
}`,
    "",
  );
  assert.equal(result.stdout, "7\ntask limit\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned zero permits no-allocation turns and rejects oversized array backing", async () => {
  for (const count of ["4294967296", "9223372036854775807"]) {
    const result = await runProgram(
      `
#[max_heap(0)]
actor Empty {
    receive fn ready() {}
    receive fn allocate() {
        let values = [0; ${count}];
        println(values.len());
    }
}
fn main() -> i64 {
    let empty = spawn Empty;
    empty.ready().expect("zero-byte turn");
    match empty.allocate() { .Err(.Trapped(_)) => println("array limit"), _ => return 2, }
    stopped(empty);
    0
}`,
      "",
    );
    assert.equal(result.stdout, "array limit\n", JSON.stringify(result));
    assert.equal(result.exit_code, 1, JSON.stringify(result));
  }
});

test("actor-owned mailbox refusal rolls back the recipient and preserves caller storage", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-mailbox.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "admission limit\n5\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned Generator Stream retains typed outputs and its carrier", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-generator-stream.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(
    result.stdout,
    "7\n7\ngenerator carrier limit\n",
    JSON.stringify(result),
  );
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

for (const [name, file, stdout] of [
  [
    "String",
    "actor-owned-budget-pipe.hew",
    "6\n6\npipe limit\nsender retained\n",
  ],
  [
    "Bytes slice",
    "actor-owned-budget-pipe-bytes.hew",
    "1\nretained slice capacity\nsender retained\n",
  ],
]) {
  test(`actor-owned Pipe ${name} retains capacity and preserves a refused sender`, async () => {
    const source = fs.readFileSync(
      path.join(repoRoot, "tests/core-acceptance/cases", file),
      "utf8",
    );
    const result = await runProgram(source, "");
    assert.equal(result.stdout, stdout, JSON.stringify(result));
    assert.equal(result.exit_code, 1, JSON.stringify(result));
  });
}

for (const [name, file, stdout] of [
  ["Pipe input", "actor-owned-budget-pipe-input.hew", "7\ninput limit\n"],
  [
    "Sink encoder",
    "actor-owned-budget-sink-encoder.hew",
    "encoder ready\nencoder limit\n",
  ],
]) {
  test(`actor-owned ${name} charges its retained canonical slots`, async () => {
    const source = fs.readFileSync(
      path.join(repoRoot, "tests/core-acceptance/cases", file),
      "utf8",
    );
    const result = await runProgram(source, "");
    assert.equal(result.stdout, stdout, JSON.stringify(result));
    assert.equal(result.exit_code, 1, JSON.stringify(result));
  });
}

for (const [name, file, stdout, exit] of [
  [
    "vector operations",
    "actor-owned-budget-vector-operations.hew",
    "3\ndetach limit\n2\nslice limit\n8\nappend limit\n1\ncopy limit\n",
    1,
  ],
  [
    "Rc cells",
    "actor-owned-budget-rc.hew",
    "6\n6\nrc limit\n9\nscalar limit\n",
    1,
  ],
  [
    "indirect variants",
    "actor-owned-budget-variant.hew",
    "40\nvariant limit\n",
    1,
  ],
  [
    "encoding messages",
    "actor-owned-budget-encoding-message.hew",
    "40\n41\n42\n",
    0,
  ],
  [
    "leaf results",
    "actor-owned-budget-leaf-results.hew",
    "5\nnumber limit\n4\nstring slice limit\n4\noptional slice limit\n3\ndecode limit\n",
    1,
  ],
]) {
  test(`actor-owned ${name} follow the shared native publication contract`, async () => {
    const source = fs.readFileSync(
      path.join(repoRoot, "tests/core-acceptance/cases", file),
      "utf8",
    );
    const result = await runProgram(source, "");
    assert.equal(result.stdout, stdout, JSON.stringify(result));
    assert.equal(result.exit_code, exit, JSON.stringify(result));
  });
}

test("protobuf requires the message bridge and retires each owner once", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/protobuf-fields.hew"),
    "utf8",
  );
  const { bytecode } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.equal(packageNeedsWasmBridges(bytecode), true);
  const missing = await runBytecode(bytecode);
  assert.equal(missing.result, "sandbox_rejected");
  assert.equal(missing.final_state.step_count, 0);
  assert.equal(
    missing.final_state.sandbox_rejections[0].capability,
    "protobufBridge",
  );
  const releases = [];
  const result = await runProgram(source, "", undefined, {
    protobufBridge() {
      const message = wasmBridges.protobufBridge();
      const index = releases.push(0) - 1;
      const release = message.free.bind(message);
      message.free = () => {
        releases[index]++;
        release();
      };
      return message;
    },
  });
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.deepEqual(releases, [1, 1]);
});

// Script only the file snapshots. Each receive still goes through the checked
// OPFS acquisition, scheduler, selection and managed result publication.
async function runFileReader(t, source, getFile) {
  const root = {
    kind: "directory",
    resolve: async (handle) => (handle === root ? [] : null),
    getFileHandle: async (path) => ({ getFile: () => getFile(path) }),
  };
  const storage = Object.getOwnPropertyDescriptor(navigator, "storage");
  Object.defineProperty(navigator, "storage", {
    configurable: true,
    value: { getDirectory: async () => root },
  });
  t.after(() => {
    if (storage) Object.defineProperty(navigator, "storage", storage);
    else delete navigator.storage;
  });
  const compiled = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.ok(compiled.bytecode, JSON.stringify(compiled.diagnostics));
  const trace = await runBytecode(compiled.bytecode, {
    ...wasmBridges,
    directoryRoots: { read: root },
  });
  assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
  assert.deepEqual(trace.final_state.stdout, ["reader still alive\n"]);
}

test("file streams deliver one rejected pull and keep the actor responsive", async (t) => {
  const pulls = new Map();
  await runFileReader(
    t,
    String.raw`
    import std.fs;
    import std.stream;

    #[max_heap(256)]
    actor Limited {
        receive fn read(consume input: Stream<Result<bytes, fs.IoError>>) {
            let _ = input.recv();
        }
    }

    actor Reader {
        receive fn read() {
            let raw = stream.open("raw").expect("open");
            assert(raw.recv().expect("data").expect("chunk") == b"ok\n");
            match raw.try_recv() {
                .Some(.Err(fs.IoError.PermissionDenied(code))) => assert(code == 0),
                _ => panic("expected revoked permission"),
            }
            assert(raw.recv().is_none());

            let lines = stream.open("lines").expect("open").lines();
            assert(lines.recv().expect("data").expect("line") == "ok");
            match lines.recv() {
                .Some(.Err(fs.IoError.PermissionDenied(_))) => {}
                _ => panic("expected line error"),
            }
            assert(lines.recv().is_none());

            let frames: Stream<Result<string, stream.CodecError>> =
                stream.open("frames").expect("open").frames(stream.Lines.new());
            assert(frames.recv().expect("data").expect("frame") == "ok");
            match frames.recv() {
                .Some(.Err(stream.CodecError.Io(fs.IoError.PermissionDenied(_)))) => {}
                _ => panic("expected frame read error"),
            }
            assert(frames.recv().is_none());

            let chunks = stream.open("chunks").expect("open").chunks(3);
            var count = 0;
            for item in chunks {
                match item {
                    .Ok(chunk) => assert(count == 0 && chunk == b"ok\n"),
                    .Err(fs.IoError.PermissionDenied(_)) => assert(count == 1),
                    _ => panic("wrong chunk error"),
                }
                count += 1;
            }
            assert(count == 2);

            let clean = stream.open("clean").expect("open");
            let selected = stream.open("selected").expect("open");
            select {
                data from clean.recv() => assert(data.expect("data").expect("chunk") == b"ok\n"),
                _ from selected.recv() => panic("second arm won"),
            };
            assert(clean.recv().is_none());
            assert(clean.recv().is_none());
            assert(selected.recv().expect("data").expect("chunk") == b"ok\n");
            select {
                data from selected.recv() => match data {
                    .Some(.Err(fs.IoError.Message(detail))) => assert(detail == "read failed"),
                    _ => panic("expected selected failure"),
                }
                after 1s => panic("file must be ready"),
            };
            assert(selected.recv().is_none());
        }

        receive fn ping() { println("reader still alive"); }
    }

    fn main() {
        let reader = spawn Reader;
        reader.read().expect("reads");
        let small = spawn Limited;
        match small.read(stream.open("too-large").expect("open")) {
            .Err(.Trapped(info)) => assert(match info.kind { .HeapExceeded => true, _ => false }),
            _ => panic("allocation failure must fault"),
        }
        reader.ping().expect("ping");
        stop(reader);
        stopped(reader);
    }
  `,
    async (path) => {
      const n = (pulls.get(path) ?? 0) + 1;
      pulls.set(path, n);
      if (path === "too-large") return new Blob([new Uint8Array(4096)]);
      if (n === 1 || path === "clean") return new Blob(["ok\n"]);
      if (path === "selected") throw new Error("read failed");
      throw new DOMException("revoked", "NotAllowedError");
    },
  );
  assert.deepEqual(Object.fromEntries(pulls), {
    raw: 2,
    lines: 2,
    frames: 2,
    chunks: 2,
    clean: 2,
    selected: 2,
    "too-large": 1,
  });
});

test("an expired reader still receives ready bytes and EOF after a losing select", async (t) => {
  const pulls = [];
  await runFileReader(
    t,
    `
    import std.fs;
    import std.stream;

    actor Reader {
        receive fn read(consume ready: Stream<Result<bytes, fs.IoError>>,
                        consume empty: Stream<Result<bytes, fs.IoError>>,
                        consume failed: Stream<Result<bytes, fs.IoError>>, gate: Stream<i64>) {
            gate.recv().expect("release after deadline");
            let (send, win): (Sink<i64>, Stream<i64>) = stream.pipe(2).expect("pipe");
            send.send(7).expect("queue");
            send.send(8).expect("queue");
            select {
                v from win.recv() => assert(v.expect("first") == 7),
                _ from ready.recv() => panic("lost bytes"),
            };
            assert(ready.try_recv().expect("data").expect("bytes") == b"bbbb");
            assert(ready.recv().is_none());
            assert(empty.recv().is_none());
            select {
                v from win.recv() => assert(v.expect("second") == 8),
                _ from failed.recv() => panic("lost rejection"),
            };
            match failed.recv() {
                .Some(.Err(fs.IoError.Message(message))) => assert(message == "reset"),
                _ => panic("missing rejection"),
            }
            assert(failed.recv().is_none());
        }

        receive fn ping() { println("reader still alive"); }
    }

    fn main() {
        let reader = spawn Reader;
        let ready = stream.open("ready").expect("open");
        let empty = stream.open("empty").expect("open");
        let failed = stream.open("failed").expect("open");
        let (release, gate): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
        scope within 10ms {
            let _ = reader.read(ready, empty, failed, gate);
        } handle failure {
            match failure {
                .Deadline { message } => {}
                .Fault { message } => panic(message),
            }
        };
        release.send(1).expect("release");
        reader.ping().expect("ping");
        stop(reader);
        stopped(reader);
    }
  `,
    async (path) => {
      pulls.push(path);
      if (path === "failed") throw new Error("reset");
      return new Blob([path === "ready" ? "bbbb" : ""]);
    },
  );
  assert.deepEqual(pulls, ["ready", "ready", "empty", "failed"]);
});

test("try_recv returns None while the first browser file snapshot stays pending", async (t) => {
  let pulls = 0;
  await runFileReader(
    t,
    `
    import std.fs;
    import std.stream;

    actor Reader {
        receive fn read(consume input: Stream<Result<bytes, fs.IoError>>) {
            assert(input.try_recv().is_none());
            assert(input.recv().expect("ready").expect("bytes") == b"later");
            assert(input.recv().is_none());
        }

        receive fn ping() { println("reader still alive"); }
    }

    fn main() {
        let reader = spawn Reader;
        let input = stream.open("slow").expect("open");
        reader.read(input).expect("read");
        reader.ping().expect("ping");
        stop(reader);
        stopped(reader);
    }
  `,
    async () => {
      pulls += 1;
      // The reader can reach the second pull and answer ping only if
      // try_recv returns without waiting for this snapshot.
      if (pulls === 1) return new Promise(() => {});
      return new Blob(["later"]);
    },
  );
  assert.equal(pulls, 3);
});

test("a chunk completed across expiry precedes the terminal timeout", async (t) => {
  const pulls = [];
  await runFileReader(
    t,
    `
    import std.fs;
    import std.stream;

    actor Reader {
        receive fn read(consume input: Stream<Result<bytes, fs.IoError>>,
                        consume blocked: Stream<Result<bytes, fs.IoError>>) {
            assert(input.recv().expect("data").expect("bytes") == b"abc");
            match input.recv() {
                .Some(.Err(fs.IoError.TimedOut(code))) => assert(code == 0),
                _ => panic("expected deferred timeout"),
            }
            assert(input.recv().is_none());
            match blocked.recv() {
                .Some(.Err(fs.IoError.TimedOut(code))) => assert(code == 0),
                _ => panic("expected pending timeout"),
            }
            assert(blocked.recv().is_none());
        }

        receive fn ping() { println("reader still alive"); }
    }

    fn main() {
        let reader = spawn Reader;
        let input = stream.open("input").expect("open").chunks(3);
        let blocked = stream.open("blocked").expect("open");
        scope within 10ms {
            let _ = reader.read(input, blocked);
        } handle failure {
            match failure {
                .Deadline { message } => {}
                .Fault { message } => panic(message),
            }
        };
        reader.ping().expect("ping");
        stop(reader);
        stopped(reader);
    }
  `,
    async (path) => {
      // Virtual timers fire before the scheduler processes host completions.
      pulls.push(path);
      if (path === "blocked") return new Promise(() => {});
      return new Blob(["abc"]);
    },
  );
  assert.deepEqual(pulls, ["input", "blocked"]);
});

test("try_recv completed across expiry still precedes the terminal timeout", async (t) => {
  const pulls = [];
  await runFileReader(
    t,
    `
    import std.fs;
    import std.stream;

    actor Reader {
        receive fn read(consume input: Stream<Result<bytes, fs.IoError>>) {
            assert(input.try_recv().expect("data").expect("bytes") == b"abc");
            match input.recv() {
                .Some(.Err(fs.IoError.TimedOut(code))) => assert(code == 0),
                _ => panic("expected deferred timeout after try_recv"),
            }
            assert(input.recv().is_none());
        }

        receive fn ping() { println("reader still alive"); }
    }

    fn main() {
        let reader = spawn Reader;
        let input = stream.open("input").expect("open");
        scope within 10ms {
            let _ = reader.read(input);
        } handle failure {
            match failure {
                .Deadline { message } => {}
                .Fault { message } => panic(message),
            }
        };
        reader.ping().expect("ping");
        stop(reader);
        stopped(reader);
    }
  `,
    async (path) => {
      pulls.push(path);
      return new Blob(["abc"]);
    },
  );
  assert.deepEqual(pulls, ["input"]);
});

test("a crashed pipe producer still faults the reader after queued items", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/pipe-fault-main-message.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(
    result.stdout,
    "producer crashed\nitem 1\n",
    JSON.stringify(result),
  );
  assert.equal(result.exit_code, 1);
});

test("path inspection needs a read root and the shared glob matcher", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/path-inspection.hew"),
    "utf8",
  );
  const { bytecode } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.equal(packageNeedsWasmBridges(bytecode), true);
  const denied = await runBytecode(bytecode, wasmBridges);
  assert.equal(denied.result, "sandbox_rejected");
  assert.equal(denied.final_state.step_count, 0);
  assert.equal(
    denied.final_state.sandbox_rejections[0].capability,
    "directoryRoots.read",
  );
  const pattern = wasmBridges.globBridge("[αβ]?.txt");
  try {
    assert.equal(pattern.matches("β🌲.txt"), true);
    assert.equal(pattern.matches("β.txt"), false);
  } finally {
    pattern.free();
  }
});

test("an XML child remains readable after closing its parent", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/xml-independent-child.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.match(result.stdout, /Hew & café\n$/);
});

test("XML requires a parser before dispatch and releases live nodes on interruption", async () => {
  const source = `
    import std.encoding.xml;
    fn main() {
        let root = xml.parse("<root/>").expect("document");
        while root.is_element() == 1 {}
    }
  `;
  const { bytecode } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.equal(packageNeedsWasmBridges(bytecode), true);
  const missing = await runBytecode(bytecode);
  assert.equal(missing.result, "sandbox_rejected");
  assert.equal(missing.final_state.step_count, 0);
  assert.equal(
    missing.final_state.sandbox_rejections[0].capability,
    "xmlBridge",
  );

  let freed = 0;
  const interrupted = await runBytecode(bytecode, {
    ...wasmBridges,
    stepBudget: 1000,
    xmlBridge(source) {
      const node = wasmBridges.xmlBridge(source);
      const release = node.free.bind(node);
      node.free = () => {
        freed++;
        release();
      };
      return node;
    },
  });
  assert.equal(interrupted.result, "budget_exhausted");
  assert.equal(freed, 1);
});

test("Markdown needs the codec bridge before executing any instruction", async () => {
  const source = `
    import std.encoding.markdown;
    fn main() { print(markdown.to_html_safe("a <i>word</i>")); }
  `;
  const { bytecode } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.equal(packageNeedsWasmBridges(bytecode), true);
  const missing = await runBytecode(bytecode);
  assert.equal(missing.result, "sandbox_rejected");
  assert.equal(missing.final_state.step_count, 0);
  assert.equal(
    missing.final_state.sandbox_rejections[0].capability,
    "codecBridge",
  );
  const rendered = await runBytecode(bytecode, wasmBridges);
  assert.equal(rendered.result, "ok");
  assert.equal(rendered.final_state.stdout.join(""), "<p>a word</p>\n");
  // An incomplete request must never select the mode that keeps authored HTML.
  const request = JSON.stringify({ markdown: { source: "<i>word</i>" } });
  assert.ok(JSON.parse(wasmBridges.codecBridge(request)).failure);
});

test("heap-budgeted encoding messages discover the codec bridge automatically", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-encoding-message.hew",
    ),
    "utf8",
  );
  const compiled = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.ok(compiled.bytecode, JSON.stringify(compiled.diagnostics));
  const bytecode = compiled.bytecode;

  const withoutBridge = await runBytecode(bytecode);
  assert.equal(withoutBridge.result, "sandbox_rejected");
  assert.equal(withoutBridge.final_state.step_count, 0);
  assert.equal(
    withoutBridge.final_state.sandbox_rejections[0].capability,
    "codecBridge",
  );

  const needsBridges = packageNeedsWasmBridges(bytecode);
  assert.equal(needsBridges, true);
  const result = await runBytecode(bytecode, needsBridges ? wasmBridges : {});
  assert.equal(result.result, "ok");
  assert.equal(result.final_state.stdout.join(""), "40\n41\n42\n");
  assert.equal(result.final_state.exit_code, 0);
});

test("actor-owned map and set snapshots retain native Vec capacity", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-map.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "2\n2\nsnapshot limit\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned select charges the actual reply envelope and preserves the sender", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-reply.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "7\nreply limit\n7\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned direct ask charges a small plain reply exactly", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-inline-reply.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "7\n7\n7\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned direct ask charges the replying handler's whole envelope", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-direct-reply.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "7\n5\n3\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned asks type every reply shape through its handler", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-reply-shapes.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "12\n", JSON.stringify(result));
  assert.equal(result.exit_code, 0, JSON.stringify(result));
});

test("actor-owned select retains the complete declared failure envelope", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-fallible-reply.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(
    result.stdout,
    "9\ndeclared reply limit\n9\n",
    JSON.stringify(result),
  );
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned collection iterators and arena retain structural typed descendants", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-collections.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "13\n", JSON.stringify(result));
  assert.equal(result.exit_code, 0, JSON.stringify(result));
});

test("actor-owned select reserves its call carriers before publication", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-select.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "7\nselect limit\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned YAML copies retain one native tree until checked detach", async () => {
  const result = await runProgram(
    `
import std.encoding.yaml;
#[max_heap(80)]
actor Document {
    var values: yaml.Value;
    receive fn copied_len() -> i64 {
        let copy = values;
        copy.array_len().expect("array")
    }
    receive fn detach() {
        var copy = values;
        copy.push(yaml.from_int(5)).expect("array");
    }
}
fn main() -> i64 {
    let document = spawn Document { values: yaml.parse("[1,2,3,4]").expect("parse") };
    match document.copied_len() { .Ok(n) => println(n), _ => return 2, }
    match document.detach() { .Err(.Trapped(_)) => println("tree limit"), _ => return 3, }
    stopped(document);
    0
}`,
    "",
  );
  assert.equal(result.stdout, "4\ntree limit\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned JSON mutation follows native retained capacity", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-encoding.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "32\nencoding limit\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned shared JSON copies and subtrees follow native max_heap", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-encoding-json-shared.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(
    result.stdout,
    "17\ndetach limit\ncross_push 41 40\ncross_push limit\ndrop_parent 41\ndrop_parent limit\nreplace_twice 4\nreplace_twice limit\n",
    JSON.stringify(result),
  );
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("actor-owned generator adoption transfers a live gated task scope", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-generator-transfer.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "7\n", JSON.stringify(result));
  assert.equal(result.exit_code, 0, JSON.stringify(result));
});

test("actor-owned generator transfer rehomes cells in a live task", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-rc-transfer.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "9\n", JSON.stringify(result));
  assert.equal(result.exit_code, 0, JSON.stringify(result));
});

test("borrowed variant payload survives a failed pattern guard", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/match-payload-reassign-borrow-only-guard-fallthrough.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 3, JSON.stringify(result));
  assert.deepEqual(result.diagnostics, []);
});

test("actor-owned generator adoption rebinds suspended authored cleanup", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-cleanup-transfer.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(
    result.stdout,
    "cleanup transfer limit\n",
    JSON.stringify(result),
  );
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("a crash hook that gives up wakes a capacity-blocked caller with Dead", async () => {
  const result = await runProgram(
    `
import std.stream;

actor Worker {
    mailbox { capacity: 1; overflow: fail; }

    receive fn fail(ready: Sink<i64>, gate: Stream<i64>) {
        mailbox(self).queued().expect("fill the mailbox");
        ready.send(1).expect("ready");
        gate.recv();
        panic("worker failed");
    }
    receive fn queued() { panic("queued turn must not run"); }
    receive fn read() -> i64 { 1 }

    #[on(crash)]
    fn crashed(info: CrashInfo) -> CrashAction { .GiveUp }
}
supervisor Tree { intensity: 3 within 60s; child worker: Worker; }
fn crash(release: Sink<i64>, tree: Tree) {
    release.send(1).expect("release");
    stopped(tree);
}
fn main() {
    let tree = spawn Tree;
    let worker = tree.worker;
    let (ready, started): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("started");
    let (release, gate): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("gate");
    mailbox(worker).fail(ready, gate).expect("start the failing turn");
    started.recv();
    // Prepare the completion call before releasing the failing turn.
    select {
        result from worker.read() => match result {
            .Err(.Dead) => println("dead"),
            .Err(.Restarting) => println("restarting"),
            _ => panic("expected a terminal admission failure"),
        }
        _ from crash(release, tree) => panic("unexpected stop"),
    };
    stop(tree);
    stopped(tree);
}
`,
    "",
  );
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(result.stdout, "dead\n");
});

test("actor-owned supervised restart releases the old incarnation before fresh capacity", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-restart.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(
    result.stdout,
    "incarnation 0 kept its limit\nincarnation 1 kept its limit\nfresh account under the same limit after each restart\n",
    JSON.stringify(result),
  );
  assert.equal(result.exit_code, 0, JSON.stringify(result));
});

test("a failed Clone releases earlier fields and honours the new box's budget", async () => {
  // Two 16-byte boxes fit. The clone's extra 16-byte string does not.
  const source = `import std.string;

trait Counter {
    fn bump(var self);
    fn get(self) -> i64;
}
type Count { n: i64; tag: string; }
impl Clone for Count {
    fn clone(self) -> Count {
        let n = scope { self.n } handle failure { -1 };
        if n == 2 { panic("clone failed"); }
        Count { n: n, tag: ("x").repeat(16) }
    }
}
impl Counter for Count {
    fn get(self) -> i64 { self.n }
    fn bump(var self) { self.n = self.n + 1; }
}
type Pair { witness: Rc<i64>; count: Count; }

#[max_heap(40)]
actor Small {
    receive fn check() {
        let first: dyn (Counter + Clone) = Count { n: 40, tag: "a" };
        var writer = first;
        let copied = scope { writer.bump(); true } handle failure { false };
        assert(!copied);
        assert(first.get() == 40 && writer.get() == 40);
    }
}

fn main() {
    let witness = Rc.new(0);
    let source = Pair { witness: witness.clone(), count: Count { n: 2, tag: "x" } };
    let copied = scope {
        let pair = source.clone();
        println(pair.count.tag);
        true
    } handle failure { false };
    assert(!copied);
    assert(witness.strong_count() == 2);
    assert(source.count.n == 2);
    let small = spawn Small;
    small.check().expect("rollback");
    stop(small);
    stopped(small);
    println("preserved");
}`;
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "preserved\n", JSON.stringify(result));
  assert.equal(result.exit_code, 0, JSON.stringify(result));
});

test("prepared consume self keeps the erased box charged until completion", async () => {
  const source = `import std.observe;
trait Measured {
    fn[suspends] read(self) -> i64;
    fn[suspends] take(consume self) -> i64;
}
type Count { n: i64; tag: string; }
impl Measured for Count {
    fn read(self) -> i64 { observe.read("heap.live_bytes") ?? 0 }
    fn take(consume self) -> i64 { observe.read("heap.live_bytes") ?? 0 }
}
fn main() {
    let counter: dyn (Measured + Clone + Send + Sync) = Count { n: 42, tag: "counter" };
    let first = select { n from counter.read() => n, };
    let last = select { n from counter.take() => n, };
    assert(first > 0);
    assert(last == first);
    assert((observe.read("heap.live_bytes") ?? 0) < last);
    println("released");
}`;
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "released\n", JSON.stringify(result));
  assert.equal(result.exit_code, 0, JSON.stringify(result));
});

test("actor-owned final payload remains charged across suspended authored cleanup", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/actor-owned-budget-cleanup.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.stdout, "cleanup limit\n", JSON.stringify(result));
  assert.equal(result.exit_code, 1, JSON.stringify(result));
});

test("source-defined collection updates preserve ownership and callback recovery", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/collection-update.hew"),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result.diagnostics));
  assert.deepEqual(result.diagnostics, []);
  assert.equal(
    result.stdout,
    "factory coffee\nupdate coffee\nclosed update\nupdate recovered\nclosed factory\nfactory recovered\nclosed record\nrecord recovered\ncollection update ok\n",
  );
});

test("runProgram preserves timestamp codec values and located errors", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/timestamp-codecs.hew"),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result.diagnostics));
  assert.deepEqual(result.diagnostics, []);
  assert.equal(result.stdout, "timestamp codecs ok\n");
});

test("timestamp.now uses the replay clock's Unix coordinate exactly once", async () => {
  const output = globalThis.__hewSandboxCompileToSandboxBytecode(
    `
fn main() {
    let (seconds, nanos) = timestamp.now().unix_parts();
    println(f"{seconds}|{nanos}");
}
`,
    "sandbox-vm-export",
  );
  const compiled = typeof output === "string" ? JSON.parse(output) : output;
  assert.ok(compiled.bytecode, JSON.stringify(compiled.diagnostics));
  for (const [epoch_ms, current_ms, expected] of [
    [0, 0, "0|0\n"],
    [1700000000000, 1700000000123, "1700000000|123000000\n"],
    [-1000, -1, "-1|999000000\n"],
    [-1000, -1001, "-2|999000000\n"],
  ]) {
    const trace = await runBytecode(compiled.bytecode, {
      replay: { virtual_clock: { epoch_ms, current_ms, tick_ms: 0 } },
    });
    assert.equal(trace.result, "ok", JSON.stringify(trace.final_state));
    assert.equal(trace.final_state.stdout.join(""), expected);
  }
  for (const current_ms of [NaN, Infinity, -Infinity]) {
    const trace = await runBytecode(compiled.bytecode, {
      replay: { virtual_clock: { epoch_ms: 0, current_ms, tick_ms: 0 } },
    });
    assert.notEqual(trace.result, "ok");
  }
  const malformed = structuredClone(compiled.bytecode);
  const clockCall = malformed.functions
    .flatMap((fn) => fn.blocks)
    .map((block) => block.term)
    .find(
      (term) =>
        term.op === "runtime.call" &&
        malformed.runtime_families[term.family].family === "TimestampNow",
    );
  delete clockCall.aggregate_result_shape;
  assert.equal((await runBytecode(malformed)).result, "sandbox_rejected");
});

test("serialized bytecode preserves supervisor child i64 bounds", async () => {
  const compileOutput = globalThis.__hewSandboxCompileToSandboxBytecode(
    `
actor Bounds {
    let max: i64;
    let min: i64;
    receive fn bounds() -> string { f"{max}|{min}" }
}

supervisor BoundsTree {
    strategy: one_for_one;
    intensity: 1 within 60s;
    child bounds: Bounds { max: 9223372036854775807, min: -9223372036854775808 };
}

fn main() {
    let tree = spawn BoundsTree;
    println(match tree.bounds.bounds() { .Ok(value) => value, .Err(_) => "error" });
}
`,
    "sandbox-vm-export",
  );
  const compiled =
    typeof compileOutput === "string"
      ? JSON.parse(compileOutput)
      : compileOutput;

  assert.ok(
    compiled.diagnostics.every((diagnostic) => diagnostic.severity !== "error"),
    JSON.stringify(compiled.diagnostics),
  );
  assert.ok(compiled.bytecode, "compiler should emit bytecode");
  const bytecode = JSON.parse(JSON.stringify(compiled.bytecode));
  assert.equal(bytecode.schema_version, "hew.sandbox.bytecode.v1");
  const trace = await runBytecode(bytecode);
  assert.equal(trace.result, "ok");
  assert.equal(
    trace.final_state.stdout.join(""),
    "9223372036854775807|-9223372036854775808\n",
  );
});

test("runProgram reads two stdin lines from the page input buffer byte-cleanly", async () => {
  const result = await runProgram(
    `
import std.io;

fn main() {
    let first = io.read_line().expect("read stdin") ?? "<none>";
    let second = io.read_line().expect("read stdin") ?? "<none>";
    println(f"{first}|{second}");
}
`,
    "héw\r\nbytes\n",
  );

  assert.equal(result.stdout, "héw|bytes\n");
  assert.equal(result.exit_code, 0);
  assert.deepEqual(result.diagnostics, []);
});

test("runProgram hands a read_line loop successive lines, an empty line, then None at end of input", async () => {
  const result = await runProgram(
    `
import std.io;

fn main() {
    for i in 0..6 {
        match io.read_line().expect("read stdin") {
            .Some(line) => println(f"[{line}]"),
            .None => {
                println("end");
                return;
            }
        }
    }
}
`,
    "one\n\ntwo\r\nthree",
  );

  assert.equal(result.stdout, "[one]\n[]\n[two]\n[three]\nend\n");
  assert.equal(result.exit_code, 0);
  assert.deepEqual(result.diagnostics, []);
});

test("runProgram read_all keeps line endings and the unterminated tail after a read_line", async () => {
  const result = await runProgram(
    `
import std.io;

fn main() {
    let first = io.read_line().expect("read stdin") ?? "<none>";
    let rest = io.read_all().expect("read stdin");
    println(f"{first}|[{rest}]");
    let after = io.read_line().expect("read stdin") ?? "<none>";
    println(after);
}
`,
    "a\r\n\nb\r\nc",
  );

  assert.equal(result.stdout, "a|[\nb\r\nc]\n<none>\n");
  assert.equal(result.exit_code, 0);
  assert.deepEqual(result.diagnostics, []);
});

test("runProgram records each consumed stdin line as a replay.input event without duplicating the record", async () => {
  const compiled = globalThis.__hewSandboxCompileToSandboxBytecode(
    `
import std.io;

fn main() {
    let a = io.read_line().expect("read stdin") ?? "<none>";
    let b = io.read_line().expect("read stdin") ?? "<none>";
    println(a);
    println(b);
}
`,
    "sandbox-vm-export",
  );
  const bytecode =
    typeof compiled === "string"
      ? JSON.parse(compiled).bytecode
      : compiled.bytecode;
  const trace = await runBytecode(bytecode, {
    replay: { inputs: [{ kind: "stdin", data: "x\ny\n" }] },
  });
  // A read suspends, so the scheduler records its steps alongside; stdin is
  // persisted once, as given, and each read records the line it consumed.
  const stdin = (input) => input.kind === "stdin";
  assert.deepEqual(trace.replay.inputs.filter(stdin), [
    { kind: "stdin", data: "x\ny\n" },
  ]);
  assert.deepEqual(
    trace.events
      .filter((event) => event.type === "replay.input")
      .map((event) => event.replay_input)
      .filter(stdin),
    [
      { kind: "stdin", data: "x\n" },
      { kind: "stdin", data: "y\n" },
    ],
  );
  assert.deepEqual(trace.final_state.stdout, ["x\n", "y\n"]);
});

test("compute-only loops and recursion yield, cancel and close their owners", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/compute-safepoints.hew"),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result.diagnostics));
  assert.equal(
    result.stdout,
    "peer progressed\ndeferred loop 10000\nclosed loop\n7\npeer progressed\ndeferred recursion 10000\nclosed recursion\n7\ndeferred actor 10000\nclosed actor\nactor stopped\nclosed deadline\ndeadline recovered\nrollback:ORIGINAL\nmachine deadline recovered\n",
  );
});

test("authored close helpers yield without abandoning explicit or implicit release", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/compute-close-safepoints.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "", undefined, {
    stepBudget: 2000000,
  });
  assert.equal(result.exit_code, 0, JSON.stringify(result.diagnostics));
  assert.equal(
    result.stdout,
    "peer progressed\nfinished 40000\nclosed explicit\n7\npeer progressed\nfinished 40000\nclosed implicit\n7\n",
  );
});

test("runProgram parse errors return diagnostics and do not execute cached bytecode", async () => {
  const result = await runProgram('fn main( {\n    println("nope");\n}\n', "");

  assert.notEqual(result.exit_code, 0);
  assert.equal(result.stdout, "");
  assert.equal(result.stderr, "");
  assert.ok(result.diagnostics.length > 0);
  assert.ok(
    result.diagnostics.some((diagnostic) => diagnostic.phase === "parse"),
  );
});

test("runProgram type errors return diagnostics and do not execute", async () => {
  const result = await runProgram(
    'fn main() {\n    let x: i64 = "oops";\n    println(x);\n}\n',
    "",
  );

  assert.notEqual(result.exit_code, 0);
  assert.equal(result.stdout, "");
  assert.ok(result.diagnostics.length > 0);
  assert.ok(
    result.diagnostics.some((diagnostic) => diagnostic.phase === "typecheck"),
  );
});

for (const [name, trapKind, kind, source] of [
  ["panic", "panic", "UserPanic", 'fn main() { panic("sandbox panic"); }'],
  [
    "division by zero",
    "divide_by_zero",
    "DivideByZero",
    "fn main() { let z = 0; println(1 / z); }",
  ],
  [
    "integer overflow",
    "integer_overflow",
    "IntegerOverflow",
    "fn main() { let x: i8 = 127; let y: i8 = 1; println(x + y); }",
  ],
  [
    "an actor crash",
    "panic",
    "UserPanic",
    `actor Worker { receive fn fail() { panic("unrecovered actor crash"); } }
     fn main() { let worker = spawn Worker; let _ = worker.fail(); }`,
  ],
]) {
  test(`public runProgram returns 1 and retains fault metadata for ${name}`, async () => {
    const result = await runProgram(source, "");
    assert.equal(result.exit_code, 1, JSON.stringify(result));
    assert.equal(result.runtime_failures.length, 1, JSON.stringify(result));
    assert.deepEqual(result.runtime_failures[0].hew_fault, {
      code: HEW_TRAP_CODES[kind],
      kind,
    });
    assert.equal(result.runtime_failures[0].trap_kind, trapKind);
    assert.ok(
      result.diagnostics.some(
        (diagnostic) =>
          diagnostic.phase === "run" && diagnostic.trap_kind === trapKind,
      ),
    );
  });
}

test("public runProgram preserves explicit exits and normal completion", async () => {
  for (const [source, status] of [
    ["fn main() { exit(7); }", 7],
    ["fn main() { exit(0); }", 0],
    ["fn main() {}", 0],
  ]) {
    const result = await runProgram(source, "");
    assert.equal(result.status, "ok", JSON.stringify(result));
    assert.equal(result.exit_code, status);
    assert.deepEqual(result.runtime_failures, []);
  }
});

function runtimePolicyFixture(name) {
  return fs.readFileSync(
    path.join(repoRoot, "hew-wasm/tests/fixtures", name),
    "utf8",
  );
}

test("dynamic regex shims require the Rust bridge and use the native dialect", async () => {
  const source = runtimePolicyFixture("regex_runtime_policy.hew");
  const compiled = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.ok(compiled.bytecode, JSON.stringify(compiled.diagnostics));
  assert.ok(packageNeedsWasmBridges(compiled.bytecode));
  const unsupported = await runBytecode(compiled.bytecode);
  assert.equal(unsupported.result, "sandbox_rejected");
  assert.equal(
    unsupported.final_state.sandbox_rejections[0].capability,
    "regexBridge",
  );

  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(
    result.stdout,
    "invalid\naccepted true\né4\né\n🦀é:4 é: é:27\né4\né\né27\n",
  );
});

test("literal regex handles can close independently of the compiled literal", async () => {
  const result = await runProgram(
    `
    fn accepts() -> bool {
      let re = re"(?i)hello";
      let matched = re.is_match("HELLO");
      re.close();
      matched
    }
    fn main() { println(accepts()); println(accepts()); }
  `,
    "",
  );
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(result.stdout, "true\ntrue\n");
});

test("map and set histories match native slot order and roll back callback faults", async () => {
  const result = await runProgram(
    runtimePolicyFixture("hash_table_history.hew"),
    "",
  );
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(
    result.stdout,
    "3 20 11 7\ncallback 1 failed\ncallback 2 failed\nresize committed\n1: 53957\n7: 52347\n42: 50746\n111: 16422\n",
  );
});

test("restart budget and role admission agree at the inclusive virtual-clock boundary", async () => {
  const source = runtimePolicyFixture("restart_window_boundary.hew");
  for (const [stdin, status, output] of [
    ["inside\n", 1, "1000\nspent at crash\nintensity exceeded\n"],
    ["outside\n", 0, "1001\npending restart\nrestarted\n"],
  ]) {
    const result = await runProgram(source, stdin);
    assert.equal(result.exit_code, status, JSON.stringify(result));
    assert.equal(result.stdout, output);
    assert.equal(
      result.stderr.includes("restart intensity 1 in 1s exceeded"),
      status === 1,
    );
    assert.equal(result.runtime_failures.length, status);
  }
});

for (const [name, body, expected] of [
  [
    "repeated assignment",
    "fresh = Ticket { id: 2 }; fresh = Ticket { id: 3 };",
    "closed 1\nclosed 2\nclosed 3\n",
  ],
  [
    "explicit close",
    "fresh = Ticket { id: 2 }; fresh.close();",
    "closed 1\nclosed 2\n",
  ],
  [
    "reinitialization",
    "fresh.close(); fresh = Ticket { id: 2 };",
    "closed 1\nclosed 2\n",
  ],
]) {
  test(`compiled resource lifecycle: ${name}`, async () => {
    const result = await runProgram(
      `
#[resource]
type Ticket { id: i64; }
impl Ticket { fn close(consume self) { println(f"closed {self.id}"); } }
fn main() { var fresh = Ticket { id: 1 }; ${body} }
`,
      "",
    );
    assert.equal(result.exit_code, 0, JSON.stringify(result.diagnostics));
    assert.deepEqual(result.diagnostics, []);
    assert.equal(result.stdout, expected);
  });
}

test("runProgram shares checked UTC calendar semantics with native", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/timestamp-calendar.hew"),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result.diagnostics));
  // The fixture deliberately exercises an unsupported format directive.
  assert.equal(result.diagnostics.length, 1);
  const [warning] = result.diagnostics;
  assert.equal(warning.severity, "warning");
  assert.equal(warning.kind, "invalid_stdlib_literal");
  assert.match(warning.message, /unsupported strftime directive `%Q`/);
  assert.equal(result.stdout, "timestamp calendar ok\n");
});

test("runProgram executes the shared source cron parser and search", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/timestamp-cron.hew"),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result.diagnostics));
  assert.deepEqual(result.diagnostics, []);
  assert.equal(result.stdout, "timestamp cron ok\n");
});

test("calendar extern results require their checked record descriptor", async () => {
  const output = globalThis.__hewSandboxCompileToSandboxBytecode(
    'import std.time.datetime; fn main() { println(datetime.to_iso8601(timestamp.from_unix_secs(0)).expect("calendar")); }',
    "sandbox-vm-export",
  );
  const compiled = typeof output === "string" ? JSON.parse(output) : output;
  assert.ok(compiled.bytecode, JSON.stringify(compiled.diagnostics));
  for (const mismatch of ["missing", "reordered"]) {
    const malformed = structuredClone(compiled.bytecode);
    const call = malformed.functions
      .flatMap((fn) => fn.blocks)
      .map((block) => block.term)
      .find(
        (term) =>
          term.op === "extern.call" &&
          malformed.externs[term.extern].symbol ===
            "hew_calendar_format_iso8601",
      );
    assert.ok(call);
    if (mismatch === "missing") delete call.aggregate_result_shape;
    else malformed.aggregates[call.aggregate_result_shape].fields.reverse();
    const trace = await runBytecode(malformed, wasmBridges);
    assert.equal(trace.result, "sandbox_rejected");
    assert.deepEqual(trace.final_state.stdout, []);
  }
});

test("a selected rejecting call needs the original request layout before execution", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/select-actor-lifecycle.hew",
    ),
    "utf8",
  );
  const compiled = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.ok(compiled.bytecode, JSON.stringify(compiled.diagnostics));
  const start = compiled.bytecode.functions
    .flatMap((fn) => fn.blocks)
    .map((block) => block.term)
    .find(
      (term) =>
        term.operation?.op === "call_start" &&
        term.operation.protocol.policy === "reject",
    );
  assert.ok(start.request_shapes.request != null);
  start.request_shapes.request = null;
  const trace = await runBytecode(compiled.bytecode, wasmBridges);
  assert.equal(trace.result, "sandbox_rejected");
  assert.equal(
    trace.final_state.sandbox_rejections[0].category,
    "invalid_package",
  );
  assert.equal(trace.final_state.step_count, 0);
});

test("owned CrashInfo retains actor origin through hooks and caller completion", async () => {
  const result = await runProgram(
    `
import std.failure;
fn explode() -> i64 {
    defer { panic("secondary cleanup failure"); }
    let message = " origin ".trim().to_upper() + "-message";
    panic(message);
}
fn inspect(info: CrashInfo, label: string) {
    assert(match info.kind { .Fault => true, _ => false, });
    assert(match info.trap { .Some(.UserPanic) => true, _ => false, });
    assert(info.message == "ORIGIN-message");
    let site = info.site.expect("original panic site");
    assert(site.file == "playground.hew");
    assert(site.line == 6 && site.column == 5);
    let frames = failure.backtrace(info).expect("origin trace");
    assert(frames.len() >= 2);
    assert(frames[0].function.contains("explode"));
    assert(frames[0].repeat == 1);
    for frame in frames {
        let declaration = frame.site.expect("declaration site");
        assert(declaration.file == "playground.hew");
        assert(!frame.function.contains("__hew_fn_main"));
    }
    println(label + ":" + info.message);
}
actor Worker {
    receive fn run() -> i64 { explode() }
    #[on(crash)]
    fn crashed(info: CrashInfo) -> CrashAction {
        inspect(info, "hook");
        .GiveUp
    }
}
fn main() {
    let worker = spawn Worker;
    let retained = match worker.run() {
        .Err(.Trapped(info)) => info,
        _ => panic("expected original actor failure"),
    };
    stopped(worker);
    inspect(retained, "caller");
}
`,
    "",
  );
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.deepEqual(result.stdout.trim().split("\n").sort(), [
    "caller:ORIGIN-message",
    "hook:ORIGIN-message",
  ]);
  assert.equal(
    result.exit_code,
    1,
    "an unrecovered actor failure remains visible",
  );
});

test("checked actor traps retain their trap identity without a crash hook", async () => {
  const result = await runProgram(
    `
fn quotient(n: i64) -> i64 { 10 / n }
actor Divider { receive fn run(n: i64) -> i64 { quotient(n) } }
fn main() {
    let divider = spawn Divider;
    match divider.run(0) {
        .Err(.Trapped(info)) => {
            assert(match info.kind { .Fault => true, _ => false, });
            assert(match info.trap { .Some(.DivideByZero) => true, _ => false, });
            assert(info.message == "DivideByZero");
            let origin = info.site.expect("divide by zero site");
            assert(origin.line == 2);
            let frames = info.trace.expect("origin trace");
            assert(frames[0].function.contains("quotient"));
            println("checked trap retained");
        }
        _ => panic("expected checked actor failure"),
    }
}
`,
    "",
  );
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(result.stdout, "checked trap retained\n");
  assert.equal(result.exit_code, 1);
});

test("a trap in an imported file keeps its Unicode column and declaration", async () => {
  const compile =
    wasmModule.compileProjectToSandboxBytecode ??
    wasmModule.default?.compileProjectToSandboxBytecode;
  const failing = '    let detail = "café 🌲"; panic(detail);';
  const column =
    Array.from(failing.slice(0, failing.indexOf("panic"))).length + 1;
  const input = {
    entry: "main.hew",
    files: [
      { path: "helper.hew", source: `pub fn fail() -> i64 {\n${failing}\n}\n` },
      {
        path: "main.hew",
        source: `import helper;
actor Worker { receive fn run() -> i64 { helper.fail() } }
fn main() {
    let worker = spawn Worker;
    match worker.run() {
        .Err(.Trapped(info)) => {
            let site = info.site.expect("origin");
            let frames = info.trace.expect("trace");
            let decl = frames[0].site.expect("declaration");
            println(f"{site.file} {site.line} {site.column}");
            println(f"{decl.file} {decl.line}");
        }
        _ => panic("expected failed worker"),
    }
}`,
      },
    ],
  };
  const result = JSON.parse(
    compile(JSON.stringify(input), "sandbox-vm-export"),
  );
  assert.ok(result.bytecode, JSON.stringify(result.diagnostics));
  assert.ok(
    !JSON.stringify(result.bytecode.source_sites).includes(
      ".hew-browser-project",
    ),
  );
  const execution = await runBytecode(result.bytecode, wasmBridges);
  assert.equal(
    execution.final_state.stdout.join(""),
    `helper.hew 2 ${column}\nhelper.hew 1\n`,
  );
});

test("actor diagnostic budgets shed trace, site and message in order", async () => {
  for (const [budget, hasSite] of [
    [64, true],
    [24, false],
  ]) {
    const result = await runProgram(
      `
actor Worker { receive fn run() { panic("retained message"); } }
#[max_heap(${budget})]
actor Small {
    receive fn observe(worker: Worker) {
        match worker.run() {
            .Err(.Trapped(info)) => {
                assert(match info.trap { .Some(.UserPanic) => true, _ => false, });
                assert(info.trace.is_none());
                assert(info.site.is_some() == ${hasSite});
                assert(info.message == "retained message");
                println("message retained");
            }
            _ => panic("expected actor failure"),
        }
    }
}
#[max_heap(8)]
actor Tiny {
    receive fn observe(worker: Worker) -> i64 {
        match worker.run() {
            .Err(.Trapped(info)) => {
                assert(match info.kind { .Fault => true, _ => false, });
                assert(match info.trap { .Some(.UserPanic) => true, _ => false, });
                assert(info.trace.is_none());
                assert(info.site.is_none());
                assert(info.message.is_empty());
                1
            }
            _ => panic("expected actor failure"),
        }
    }
}
#[max_heap(8)]
actor Limited {
    receive fn run() { let _ = "x".repeat(100); }
    #[on(crash)]
    fn crashed(info: CrashInfo) -> CrashAction {
        assert(match info.kind { .HeapExceeded => true, _ => false, });
        assert(match info.trap { .Some(.HeapExceeded) => true, _ => false, });
        assert(info.trace.is_none());
        assert(info.site.is_none());
        assert(info.message.is_empty());
        .GiveUp
    }
}
fn main() {
    let first = spawn Worker;
    let small = spawn Small;
    small.observe(first).expect("small caller survives");
    let second = spawn Worker;
    let tiny = spawn Tiny;
    assert(tiny.observe(second).expect("tiny caller survives") == 1);
    println("identity retained");
    stop(small); stopped(small);
    stop(tiny); stopped(tiny);
    let limited = spawn Limited;
    match limited.run() {
        .Err(.Trapped(info)) => assert(match info.trap { .Some(.HeapExceeded) => true, _ => false, }),
        _ => panic("expected heap failure"),
    }
    stopped(limited);
    println("hook survived");
}
`,
      "",
    );
    assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
    assert.equal(
      result.stdout,
      "message retained\nidentity retained\nhook survived\n",
    );
    assert.equal(result.exit_code, 1);
  }
});

test("supervision preserves StackOverflow details through restart", async () => {
  const result = await runProgram(
    `
fn descend(n: i64) -> i64 { let below = descend(n + 1); below - n }
fn inspect(info: CrashInfo) {
    assert(match info.kind { .StackOverflow => true, _ => false, });
    assert(match info.trap { .Some(.StackOverflow) => true, _ => false, });
    let frames = info.trace.expect("stack trace");
    assert(frames[0].function.contains("descend"));
    var repeated = false;
    for frame in frames { if frame.repeat > 1 { repeated = true; } }
    assert(repeated);
}
actor Walker {
    receive fn run() -> i64 { descend(0) }
    receive fn fresh() -> i64 { 7 }
    #[on(crash)]
    fn crashed(info: CrashInfo) -> CrashAction { inspect(info); .Restart }
}
supervisor Group { intensity: 3 within 60s; child walker: Walker; }
fn main() {
    let group = spawn Group;
    let retained = match group.walker.run() {
        .Err(.Trapped(info)) => info,
        _ => panic("expected stack failure"),
    };
    restarted(group.walker);
    assert(group.walker.fresh().expect("replacement actor") == 7);
    inspect(retained);
    stop(group); stopped(group);
    println("stack recovered");
}
`,
    "",
    undefined,
    { stepBudget: 3_000_000 },
  );
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(result.stdout, "stack recovered\n");
  assert.equal(result.exit_code, 0);
});

test("owned actor messages match native UTF-8 snapshot bounds", async () => {
  const result = await runProgram(
    `
fn inspect(info: CrashInfo, expected: i64) {
    assert(info.message.byte_len() == expected);
    assert(info.message.ends_with(" [truncated]"));
}
actor Worker {
    var expected: i64;
    receive fn run(message: string) { panic(message); }
    #[on(crash)]
    fn crashed(info: CrashInfo) -> CrashAction { inspect(info, expected); .GiveUp }
}
fn main() {
    let ascii = spawn Worker { expected: 4096 };
    match ascii.run("x".repeat(5000)) {
        .Err(.Trapped(info)) => inspect(info, 4096),
        _ => panic("expected ASCII panic"),
    }
    stopped(ascii);
    let unicode = spawn Worker { expected: 4095 };
    match unicode.run("界".repeat(2000)) {
        .Err(.Trapped(info)) => inspect(info, 4095),
        _ => panic("expected Unicode panic"),
    }
    stopped(unicode);
    println("bounded messages retained");
}
`,
    "",
  );
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(result.stdout, "bounded messages retained\n");
  assert.equal(result.exit_code, 1);
});

test("distinct recursive call sites remain distinct physical trace frames", async () => {
  const result = await runProgram(
    `
fn alternate(n: i64) -> i64 {
    if n % 2 == 0 { let below = alternate(n + 1); below - n }
    else { let below = alternate(n + 1); below + n }
}
actor Walker { receive fn run() -> i64 { alternate(0) } }
fn main() {
    let walker = spawn Walker;
    match walker.run() {
        .Err(.Trapped(info)) => {
            assert(match info.trap { .Some(.StackOverflow) => true, _ => false, });
            let frames = info.trace.expect("origin trace");
            assert(frames.len() > 1);
            for frame in frames { assert(frame.repeat == 1); }
            println("distinct call sites retained");
        }
        _ => panic("expected stack failure"),
    }
}
`,
    "",
    undefined,
    { stepBudget: 3_000_000 },
  );
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(result.stdout, "distinct call sites retained\n");
  assert.equal(result.exit_code, 1);
});

test("a reply exceeding its actor caller budget retains HeapExceeded", async () => {
  const result = await runProgram(
    fs.readFileSync(
      path.join(
        repoRoot,
        "tests/core-acceptance/cases/actor-owned-budget-reply.hew",
      ),
      "utf8",
    ),
    "",
  );
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(result.stdout, "7\nreply limit\n7\n");
  assert.equal(result.exit_code, 1);
});

test("bounded messages fit a caller budget before optional trace storage", async () => {
  const result = await runProgram(
    `
fn explode() -> i64 { panic("x".repeat(5000)); }
actor Worker { receive fn run() -> i64 { explode() } }
#[max_heap(4200)]
actor Watcher {
    receive fn observe(worker: Worker) -> i64 {
        match worker.run() {
            .Err(.Trapped(info)) => {
                assert(match info.trap { .Some(.UserPanic) => true, _ => false, });
                assert(info.trace.is_none());
                assert(info.message.byte_len() == 4096);
                assert(info.message.ends_with(" [truncated]"));
                info.message.byte_len()
            }
            _ => panic("expected worker failure"),
        }
    }
}
fn main() {
    let worker = spawn Worker;
    let watcher = spawn Watcher;
    assert(watcher.observe(worker).expect("observer survives") == 4096);
    stop(watcher); stopped(watcher);
    println("bounded budget retained");
}
`,
    "",
  );
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(result.stdout, "bounded budget retained\n");
  assert.equal(result.exit_code, 1);
});

// This source is shared with native acceptance so the same semantic checks
// exercise the real browser compiler and VM, including custom Display calls.
test("streaming interpolation preserves rendering, order and aliases", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/fstring-append-order.hew"),
    "utf8",
  );
  const result = await runProgram(source, "", undefined, {
    stepBudget: 500000,
  });
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(
    result.stdout,
    "expression 1\ndisplay 1\nexpression 2\ndisplay 2\nexpression 3\ndisplay 3\ninterpolation passed\n",
  );
  assert.equal(result.exit_code, 0);
});

test("interpolation keeps originating faults and cleans up across suspension", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/fstring-append-fault.hew"),
    "utf8",
  );
  const result = await runProgram(source, "", undefined, {
    stepBudget: 1000000,
  });
  assert.equal(result.status, "ok", JSON.stringify(result.diagnostics));
  assert.equal(
    result.stdout,
    "interpolation cancelled\ninterpolation recovered\n",
  );
  assert.equal(result.exit_code, 0);
});

test("regex groups and out-of-scope match objects are unavailable as locals", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/match-regex-capture-refusals.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.status, "compile_error");
  assert.equal(result.stdout, "");
  for (const name of ["once", "m"]) {
    assert.ok(
      result.diagnostics.some(
        (diagnostic) =>
          diagnostic.phase === "typecheck" &&
          diagnostic.message.includes("undefined variable `" + name + "`"),
      ),
      JSON.stringify(result.diagnostics),
    );
  }
});

test("regex arm bindings preserve Unicode text and optional participation", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/match-regex-named-captures.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(
    result.stdout,
    "[] outer\nouter\nHello, Zoë 🦀!\nskip\nno greeting\nÉté: none\nÉté: some []\nÉté: some [fin]\nnone / none / []\nsome [a] / some [8] / [xx]\n",
  );
});

test("unicode scalar classification and case bridges match native semantics", async () => {
  const source = fs.readFileSync(
    path.join(
      repoRoot,
      "tests/core-acceptance/cases/string-indexed-unicode.hew",
    ),
    "utf8",
  );
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(result.stdout, "222:407\n222:407\nindexed Unicode preserved\n");
});

test("unicode string case-mapping and trim route through unicodeBridge with Rust str parity", async () => {
  const source = `
    fn main() {
      let sharp = "straße".to_upper();
      println(sharp);
      let dotted = "İ".to_lower();
      println(f"{dotted.len()}:{dotted.byte_len()}");
      println("ΟΔΟΣ".to_lower());
      let trimmed = "\u{00a0}\u{2003}\u{3000}hew\u{2009}\u{0085}".trim();
      println(trimmed);
      let bom = "\u{feff}hew\u{feff}".trim();
      println(f"{bom.len()}:{bom.byte_len()}");
    }
  `;
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(result.stdout, "STRASSE\n2:3\nοδος\nhew\n5:9\n");
});

test("std.crypto.hash digests, hmac, and constant_time_eq run via Wasm bridge while random_bytes stays refused", async () => {
  const source = `
    import std.crypto.hash;
    fn main() {
      let msg = "hew".to_bytes();
      println(hash.sha256(msg).len());
      println(hash.sha384(msg).len());
      println(hash.sha512(msg).len());
      println(hash.hmac_sha256("key".to_bytes(), msg).len());
      println(hash.constant_time_eq("abc".to_bytes(), "abc".to_bytes()));
      println(hash.constant_time_eq("abc".to_bytes(), "abd".to_bytes()));
      println(hash.constant_time_eq("abc".to_bytes(), "abcd".to_bytes()));
      let empty: bytes = bytes [];
      println(hash.constant_time_eq(empty, empty));
      println(hash.constant_time_eq(bytes [0, 9, 255], bytes [0, 9, 255]));
      println(hash.constant_time_eq(bytes [0, 9, 255], bytes [100, 200, 255]));
    }
  `;
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(
    result.stdout,
    "32\n48\n64\n32\ntrue\nfalse\nfalse\ntrue\ntrue\nfalse\n",
  );

  const randomSource = `
    import std.crypto.hash;
    fn main() {
      println("before refuse");
      let _ = hash.random_bytes(8);
    }
  `;
  const refused = await runProgram(randomSource, "");
  assert.equal(refused.status, "sandbox_rejected");
  assert.equal(refused.stdout, "");
});

test("std.net.url parser, getters, resolve, and close run via Wasm bridge", async () => {
  const source = `
    import std.net.url;
    fn main() {
      let parsed = url.parse("https://example.com:8443/v1/items?page=2#top").expect("valid url");
      println(parsed.scheme());
      println(parsed.host());
      match parsed.port() {
        .Some(p) => println(p),
        .None => println(-1),
      }
      println(parsed.path());
      println(parsed.query());
      println(parsed.fragment());
      println(parsed.to_string());
      let resolved = parsed.resolve("../next?ok=1").expect("resolved url");
      println(resolved.to_string());
      resolved.close();
      parsed.close();
      match url.parse("not a valid url") {
        .Ok(_) => panic("unexpected parse success"),
        .Err(.Invalid { input, reason }) => {
          assert(input == "not a valid url");
          assert(reason.contains("relative URL without a base"));
          println("invalid rejected");
        }
        .Err(_) => panic("expected UrlError.Invalid"),
      }
    }
  `;
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(
    result.stdout,
    "https\nexample.com\n8443\n/v1/items\npage=2\ntop\nhttps://example.com:8443/v1/items?page=2#top\nhttps://example.com:8443/next?ok=1\ninvalid rejected\n",
  );
});

test("std.fs and std.net raw errno helpers classify errors inside confined actors", async () => {
  const source = `
    import std.fs;
    import std.net;

    #[confined]
    fn classify() -> string {
      let a = to_string(fs.io_error_from_errno(2));
      let b = to_string(fs.io_error_from_errno(183));
      let c = to_string(fs.io_error_from_kind(7, 89));
      let d = to_string(net.net_error_from_errno(111));
      let e = to_string(net.net_error_from_errno(10048));
      f"{a} {b} {c} {d} {e}"
    }

    fn main() {
      println(classify());
    }
  `;
  const result = await runProgram(source, "");
  assert.equal(result.exit_code, 0, JSON.stringify(result));
  assert.equal(
    result.stdout,
    "NotFound(2): no such file or directory AlreadyExists(183): OS error 183 Cancelled(89): OS error 89 ConnectionRefused(111): connection refused AddressInUse(10048): OS error 10048\n",
  );
});

test("live host services require explicit, non-replayable execution", async () => {
  const source = `import std.uuid;
import std.crypto.hash;
fn main() {
  println("running");
  let a = uuid.v4();
  let b = uuid.v7();
  assert(a != uuid.v4() && b != uuid.v7());
  assert(hash.random_bytes(0).expect("empty").len() == 0);
  assert(hash.random_bytes(-1).is_err());
  assert(hash.random_bytes(hash.max_random_bytes_len()+1).is_err());
  assert(hash.random_bytes(65537).expect("two draws").len() == 65537);
  println(a);
  println(b);
}`;
  const { bytecode } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.ok(bytecode);
  const live = { ...wasmBridges, live: true };
  const before = Date.now();
  const result = await runForResult(bytecode, live);
  const after = Date.now();
  assert.equal(result.result, "ok", JSON.stringify(result.final_state));
  const [prefix, a, b] = result.final_state.stdout.join("").trim().split("\n");
  assert.equal(prefix, "running");
  assert.match(
    a,
    /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/,
  );
  assert.match(
    b,
    /^[0-9a-f]{8}-[0-9a-f]{4}-7[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/,
  );
  const ms = parseInt(b.replaceAll("-", "").slice(0, 12), 16);
  assert.ok(ms >= before && ms <= after);
  assert.equal(result.replay.replayable, false);
  assert.deepEqual(result.replay.inputs, []);
  assert.deepEqual(result.events, []);
  assert.throws(() => buildPlaygroundState(result), /no playground replay/);
  for (const refusal of [
    await runForResult(bytecode, wasmBridges),
    await runForResult(bytecode, { ...wasmBridges, replay: result.replay }),
    await runForResult(bytecode, { ...live, replay: { seed: 42 } }),
    await runForResult(bytecode, { ...live, env: { HEW_GENERATE_POLICY: "" } }),
    await runForResult(bytecode, {
      ...live,
      env: { HEW_DETERMINISTIC: "schedule=fifo" },
    }),
    await runBytecode(bytecode, live),
  ]) {
    assert.equal(refusal.result, "sandbox_rejected");
    assert.deepEqual(refusal.final_state.stdout, []);
  }
});

test("live mode still names the native service before output or cleanup", async () => {
  for (const [module, operation, capability] of [
    ["os", "shutdown_signal()", "hew_shutdown_signal_stream"],
    ["io", "watch_readable(0)", "hew_io_watch_readable"],
    ["net.http.client", 'get("http://localhost/")', "NativeIo::HttpSend"],
    ["net.smtp", 'connect("localhost", 25, "", "")', "NativeIo::SmtpConnect"],
    ["net.websocket", 'listen("127.0.0.1:0")', "hew_ws_server_new"],
    ["net.http.server", 'listen("127.0.0.1:0")', "hew_http_server_new"],
    ["net", 'listen("127.0.0.1:0")', "Tcp::Listen"],
    ["process", 'start(api.command("worker", []))', "hew_process_start"],
    [
      "net.tls",
      'connect("localhost", 443, api.options())',
      "NativeIo::TlsConnect",
    ],
    ["net.quic", "new_client()", "hew_quic_new_client"],
    ["net.dns", 'resolve("localhost")', "hew_dns_resolve"],
    ["os", "hostname()", "hew_hostname"],
    ["os", "pid()", "hew_pid"],
    ["net.cluster", "snapshot()", "hew_node_snapshot_current"],
  ]) {
    const source = `import std.${module} as api;
        fn main() { println("before"); let _result = api.${operation}; }`;
    const { bytecode, diagnostics } = JSON.parse(
      globalThis.__hewSandboxCompileToSandboxBytecode(
        source,
        "sandbox-vm-export",
      ),
    );
    assert.ok(bytecode, JSON.stringify(diagnostics));
    const trace = await runForResult(bytecode, { ...wasmBridges, live: true });
    assert.equal(trace.result, "sandbox_rejected", source);
    assert.deepEqual(trace.final_state.stdout, []);
    const [denied] = trace.final_state.sandbox_rejections;
    assert.equal(denied.capability, capability, source);
    assert.equal(denied.category, "native_only", source);
  }
});

test("blocking_on refuses a native-only loan before executing the program", async () => {
  const source = fs.readFileSync(
    path.join(repoRoot, "tests/core-acceptance/cases/blocking-on.hew"),
    "utf8",
  ).replaceAll("hew_deque_len", "native_size");
  const { bytecode, diagnostics } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(source, "sandbox-vm-export"),
  );
  assert.ok(bytecode, JSON.stringify(diagnostics));
  const trace = await runForResult(bytecode, wasmBridges);
  assert.equal(trace.result, "sandbox_rejected");
  assert.deepEqual(trace.final_state.stdout, []);
  const [denied] = trace.final_state.sandbox_rejections;
  assert.equal(denied.category, "native_only");
  assert.equal(denied.capability, "blocking-on");
});

test("hot observations count completed messages once and reset between runs", async () => {
  const source = `import std.observe;
actor Echo {
    receive fn reply(n: i64) -> i64 { n }
}
fn main() {
    let echo = spawn Echo;
    for n in 1..4 {
        assert(echo.reply(n).expect("reply") == n);
    }
    println(f"{observe.read("actors.turns_total"):?}");
    stop(echo);
    stopped(echo);
}`;
  const { bytecode, diagnostics } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.ok(bytecode, JSON.stringify(diagnostics));
  for (const setting of ["hot", "0", "1"]) {
    const trace = await runForResult(bytecode, {
      ...wasmBridges,
      env: { HEW_OBSERVE: setting },
    });
    assert.equal(trace.result, "ok");
    assert.equal(
      trace.final_state.stdout.join(""),
      setting === "0" ? "None\n" : "Some(3)\n",
    );
  }
});

test("select observes an exhausted take without starting or resuming its generator", async () => {
  const source = `import std.stream;

gen fn rows() -> i64 {
    println("first");
    yield 1;
    println("second");
    yield 2;
}

fn main() {
    let empty = stream.from_generator(rows()).take(0);
    select {
        item from empty.recv() => assert(item.is_none()),
    };
    empty.close();

    let one = stream.from_generator(rows()).take(1);
    assert(one.recv().expect("first") == 1);
    select {
        item from one.recv() => assert(item.is_none()),
    };
    one.close();
}`;
  const { bytecode, diagnostics } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.ok(bytecode, JSON.stringify(diagnostics));
  const trace = await runForResult(bytecode, { ...wasmBridges });
  assert.equal(trace.result, "ok");
  assert.equal(trace.final_state.stdout.join(""), "first\n");
});

test("deferred actor stream reads release mailbox waiter credits", async () => {
  const source = `import std.stream;

actor Source {
    mailbox { capacity: 1; waiters: 1; }

    receive fn hold(consume ready: Sink<i64>, consume gate: Stream<i64>) {
        ready.send(1).expect("ready");
        ready.close();
        let _ = gate.recv();
        gate.close();
    }

    receive fn fill() {}

    receive fn ping() -> i64 {
        7
    }

    receive gen fn rows() -> i64 {
        yield 42;
    }
}

actor Reader {
    receive fn expire_stream(
        source: Source,
        consume ready: Sink<i64>,
        consume gate: Stream<i64>,
    ) {
        let rows = source.rows();
        match rows.recv().expect("timed out") {
            .Err(ActorError.TimedOut) => println("expired"),
            _ => panic("expected TimedOut"),
        }
        ready.send(1).expect("ready");
        ready.close();
        let _ = gate.recv();
        gate.close();
        rows.close();
    }
}

fn check_single_waiter_credit(source: Source) {
    select {
        first from source.ping() => panic("first caller did not park"),
        second from source.ping() => match second {
            .Err(ActorError.Full) => {}
            _ => panic("expected Full"),
        }
    };
}

fn main() {
    let source = spawn Source;
    let reader = spawn Reader;
    let (go, gate): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("gate");
    let (ready, entered): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("ready");
    mailbox(source).hold(ready, gate).expect("hold");
    let _ = entered.recv().expect("entered");
    entered.close();
    mailbox(source).fill().expect("fill");

    let rows = source.rows();
    // Nonblocking try_recv must not leak the sole waiter credit.
    assert(rows.try_recv().is_none());
    check_single_waiter_credit(source);

    // A losing timed select must release the waiter credit too.
    select {
        _ from rows.recv() => panic("unadmitted stream became ready"),
        after 1ms => {}
    };
    check_single_waiter_credit(source);

    // A ready earlier select arm must not start a later actor stream arm.
    let (fast_tx, fast_rx): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("fast");
    fast_tx.send(1).expect("fast send");
    fast_tx.close();
    select {
        v from fast_rx.recv() => assert(v.expect("fast") == 1),
        _ from rows.recv() => panic("later arm won over ready arm"),
    };
    fast_rx.close();
    check_single_waiter_credit(source);

    // Cancelling a blocked stream read must release the waiter credit.
    scope within 1ms {
        let _ = rows.recv();
    } handle failure {
        match failure {
            .Deadline { message } => {}
            .Fault { message } => panic(message),
        }
    };
    check_single_waiter_credit(source);
    rows.close();

    // Expiring a stream read via an incoming request deadline must release
    // the waiter credit even while the stream handle remains open.
    let (exp_go, exp_gate): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("exp_gate");
    let (exp_ready, exp_entered): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("exp_ready");
    scope within 10ms {
        let _ = reader.expire_stream(source, exp_ready, exp_gate);
    } handle failure {
        match failure {
            .Deadline { message } => {}
            .Fault { message } => panic(message),
        }
    };
    let _ = exp_entered.recv().expect("expired observed");
    exp_entered.close();
    check_single_waiter_credit(source);
    exp_go.send(1).expect("exp_go");
    exp_go.close();

    go.send(1).expect("go");
    go.close();
    println(source.ping().expect("ping"));
    stop(reader);
    stopped(reader);
    stop(source);
    stopped(source);
}`;
  const { bytecode, diagnostics } = JSON.parse(
    globalThis.__hewSandboxCompileToSandboxBytecode(
      source,
      "sandbox-vm-export",
    ),
  );
  assert.ok(bytecode, JSON.stringify(diagnostics));
  const trace = await runForResult(bytecode, { ...wasmBridges });
  assert.equal(trace.result, "ok");
  assert.equal(trace.final_state.stdout.join(""), "expired\n7\n");
});

test("observing a shared Vec write reports the copied payload", async () => {
  const source = `
import std.observe;
fn main() {
    var items: Vec<i64> = Vec.new();
    items.push(1);
    items.push(2);
    let snapshot = items;
    items.push(3);
    assert(snapshot.len() == 2 && items.len() == 3);
    assert(observe.read("collection.retains_total").expect("retains") > 0);
    println(observe.read("collection.copied_elements_total").expect("elements"));
    println(observe.read("collection.copied_bytes_total").expect("bytes"));
    println(observe.read("collection.traversed_slots_total").expect("slots"));
}
`;
  const result = await runProgram(source, "", undefined, {
    env: { HEW_OBSERVE: "hot" },
  });
  assert.equal(result.status, "ok", JSON.stringify(result));
  assert.equal(result.stdout, "2\n16\n2\n");
});
