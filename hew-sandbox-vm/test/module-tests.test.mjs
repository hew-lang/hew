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
  {
    skip: !fs.existsSync(compiler) && "set HEW_NATIVE_BIN to the Hew compiler",
  },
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

test(
  "native and VM doc examples keep nested source locations",
  {
    skip: !fs.existsSync(compiler) && "set HEW_NATIVE_BIN to the Hew compiler",
  },
  (t) => {
    const cwd = fs.mkdtempSync(path.join(os.tmpdir(), "hew docs "));
    t.after(() => fs.rmSync(cwd, { recursive: true, force: true }));
    fs.mkdirSync(path.join(cwd, "demo"));
    fs.writeFileSync(
      path.join(cwd, "hew.toml"),
      '[package]\nname = "sample"\nversion = "0.1.0"\n',
    );
    fs.writeFileSync(
      path.join(cwd, "demo/peer.hew"),
      "fn twice(n: i64) -> i64 { n * 2 }\nmacro keep { ($x:expr) => expr { $x } }\n",
    );
    const source = [
      "//! ```hew",
      "//! assert(helper(2) == 4);",
      "//! ```",
      "import std.math;",
      "type Counter {",
      "    /// ```hew",
      "    /// assert(math.abs(-helper(3)) == 6);",
      "    /// ```",
      "    n: i64;",
      "}",
      "impl Counter {",
      "    /// ```hew",
      "    /// fn scale(n: i64) -> i64 {",
      "    ///     helper(n) + keep!(1)",
      "    /// }",
      "    /// let num = scale(3); // trailing",
      "    /// // between statements",
      "    /// assert(num == 8);",
      "    /// ```",
      "    /// ```hew",
      "    /// assert(keep!(helper(3)) == 6);",
      "    /// ```",
      "    fn read(self) -> i64 { self.n }",
      "}",
      "trait Sample {",
      "    /// ```hew",
      "    /// assert(helper(4) == 8);",
      "    /// ```",
      "    fn sample(self) -> i64;",
      "}",
      "actor Server {",
      "    /// ```hew",
      "    /// assert(helper(5) == 10);",
      "    /// ```",
      "    receive fn value() -> i64 { helper(2) }",
      "}",
      "enum Colour {",
      "    /// ```hew",
      '    /// let n: i64 = "bad";',
      "    /// ```",
      "    Red;",
      "}",
      "fn helper(n: i64) -> i64 { twice(n) }",
    ];
    fs.writeFileSync(path.join(cwd, "demo/demo.hew"), source.join("\r\n"));
    fs.writeFileSync(
      path.join(cwd, "guide.md"),
      [
        "```hew",
        "macro twice { ($x:expr) => expr { $x + $x } }",
        "fn main() { println(twice!(true)); }",
        "```",
      ].join("\n"),
    );
    for (const engine of ["native", "vm"]) {
      const run = spawnSync(
        compiler,
        [
          "test",
          "--doc",
          "--engine",
          engine,
          "--coverage",
          "--format",
          "json",
          "-j",
          "2",
        ],
        { cwd, encoding: "utf8", timeout: 120_000 },
      );
      assert.equal(run.status, 1, run.error?.message ?? run.stderr);
      const events = run.stdout
        .trim()
        .split("\n")
        .map((line) => JSON.parse(line));
      const passed = events.filter((event) => event.outcome === "passed");
      assert.equal(passed.length, 5, run.stdout);
      const failed = events.find((event) => event.outcome === "failed");
      assert.equal(failed.identity, "demo/demo.hew::doc(read)#1");
      assert.match(failed.report.site.file, /demo\.hew$/);
      assert.equal(failed.report.site.line, 18);
      const errors = events.filter(
        (event) => event.event === "file_compiled" && !event.ok,
      );
      const diagnostic = (file) =>
        errors.find((event) => event.file.endsWith(file))?.diagnostics;
      assert.match(diagnostic("demo.hew"), /demo\.hew:39:/);
      const guide = diagnostic("guide.md");
      // Both the bad operands and the invocation note belong to the fence.
      assert.equal(guide.match(/guide\.md:3:/g)?.length, 2, guide);
      const coverage = fs
        .readFileSync(path.join(cwd, ".hew/coverage/lcov.info"), "utf8")
        .replaceAll("\\", "/")
        .split("end_of_record")
        .find((record) => record.includes("/demo/demo.hew\n"));
      const hits = [...coverage.matchAll(/^DA:(\d+),(\d+)/gm)];
      for (const line of [14, 18, 43]) {
        assert.ok(
          hits.some(
            ([, at, count]) => Number(at) === line && Number(count) > 0,
          ),
          coverage,
        );
      }
      assert.ok(
        hits.every(([, at]) => Number(at) <= source.length),
        coverage,
      );
    }
  },
);
