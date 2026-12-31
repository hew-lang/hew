import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import { runBytecode } from "../dist/interpreter/index.js";

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const runner = path.join(root, "cli/test-runner.mjs");

for (const [fixture, result, status] of [
  ["01-hello-world", "ok", 0],
  ["11-runtime-panic", "panic", 1],
]) {
  test(`test runner exports the complete ${result} trace`, () => {
    const directory = fs.mkdtempSync(path.join(os.tmpdir(), "hew-test-trace-"));
    try {
      const tracePath = path.join(directory, "trace.json");
      const reportPath = path.join(directory, "report.json");
      const bytecode = path.join(root, "fixtures", fixture, "bytecode.json");
      const run = spawnSync(process.execPath, [
        runner, bytecode, "--schedule", "fifo", "--seed", "11", "--step-budget", "1000",
      ], {
        encoding: "utf8",
        env: { ...process.env, HEW_TEST_TRACE_PATH: tracePath, HEW_TEST_REPORT: reportPath },
      });

      assert.equal(run.status, status, run.stderr);
      const traceText = fs.readFileSync(tracePath, "utf8");
      const trace = JSON.parse(traceText);
      const report = JSON.parse(fs.readFileSync(reportPath, "utf8"));
      assert.equal(trace.schema_version, "hew.sandbox.trace.v0");
      assert.equal(trace.result, result);
      assert.ok(Array.isArray(trace.events) && trace.events.length > 0);
      assert.ok(trace.final_state && trace.replay);
      assert.equal(report.status, status);
      assert.equal(traceText.endsWith("\n"), true);
      if (status !== 0) {
        assert.equal(report.outcome, "fault");
        assert.equal(trace.final_state.runtime_failures[0].kind, "panic");
      }
    } finally {
      fs.rmSync(directory, { recursive: true, force: true });
    }
  });
}

test("the parity runner keeps its instruction limit separate from guest inputs", () => {
  const directory = fs.mkdtempSync(path.join(os.tmpdir(), "hew-test-budget-"));
  try {
    const context = path.join(directory, "context.json");
    fs.writeFileSync(context, JSON.stringify({ stepBudget: 1, env: {} }));
    const run = (...options) =>
      spawnSync(
        process.execPath,
        [
          path.join(root, "dist/interpreter/parity-runner.js"),
          path.join(root, "fixtures/01-hello-world/bytecode.json"),
          "--context",
          context,
          ...options,
        ],
        { encoding: "utf8" },
      );
    const ordinary = run();
    assert.equal(ordinary.status, 0, ordinary.stderr);
    assert.equal(ordinary.stdout, "Hello, sandbox!\n");
    const stopped = run("--step-budget", "1");
    assert.equal(stopped.status, 1, stopped.stderr);
    assert.equal(stopped.stdout, "");
    const invalid = run("--step-budget", "0");
    assert.equal(invalid.status, 1);
    assert.match(invalid.stderr, /--step-budget requires a positive integer/);
  } finally {
    fs.rmSync(directory, { recursive: true, force: true });
  }
});

test("a reported fault keeps its original source position", async () => {
  const input = path.join(root, "fixtures/11-runtime-panic/bytecode.json");
  const sites = [];
  const trace = await runBytecode(JSON.parse(fs.readFileSync(input, "utf8")), {
    onReportedFaultSite: (site) => sites.push(site),
  });
  assert.equal(trace.result, "panic");
  assert.deepEqual(sites, [{ file: "playground.hew", line: 2, column: 11 }]);
});
