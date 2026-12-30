import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";

const compiler = path.resolve(
  process.env.HEW_NATIVE_BIN ??
    fileURLToPath(new URL("../../target/debug/hew", import.meta.url)),
);

test(
  "VM tests run in their module and report the peer that failed",
  { skip: !fs.existsSync(compiler) && "set HEW_NATIVE_BIN to the Hew compiler" },
  (t) => {
    const cwd = fs.mkdtempSync(path.join(os.tmpdir(), "hew module "));
    t.after(() => fs.rmSync(cwd, { recursive: true, force: true }));
    fs.mkdirSync(path.join(cwd, "depot"));
    fs.writeFileSync(
      path.join(cwd, "hew.toml"),
      '[package]\nname = "app"\nversion = "0.1.0"\n',
    );
    fs.writeFileSync(
      path.join(cwd, "depot/depot.hew"),
      "fn base(n: i64) -> i64 { n * 3 }\n#[test] fn entry() { assert(base(1) == 3); }\n",
    );
    fs.writeFileSync(
      path.join(cwd, "depot/rates.hew"),
      "\n\n#[test] fn peer() {\n    assert(base(2) == 5);\n}\n",
    );
    const run = spawnSync(
      compiler,
      ["test", "--engine", "vm", "--coverage", "--format", "junit"],
      { cwd, encoding: "utf8", timeout: 120_000 },
    );
    assert.equal(run.status, 1, run.error?.message ?? run.stderr);
    const report = run.stdout.replaceAll("\\", "/");
    assert.match(report, /name="entry" classname="depot\/depot.hew"/);
    assert.match(report, /name="peer" classname="depot\/rates.hew"/);
    assert.match(report, /depot\/rates.hew:4:/);
    const coverage = fs
      .readFileSync(path.join(cwd, ".hew/coverage/lcov.info"), "utf8")
      .replaceAll("\\", "/");
    assert.match(coverage, /depot\/rates\.hew\nDA:4,1\b/);
  },
);
