// The build job has the native compiler. The browser job needs only its events.
import { createServer } from "node:http";
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { globSync, readFileSync, writeFileSync } from "node:fs";
import { resolve } from "node:path";

const target = resolve(process.env.CARGO_TARGET_DIR || "target");
const oracle = resolve(target, "test-events.json");
const examples = globSync("web/hew-browser-compiler/test/runner/*.hew").sort();
const sample = [
  "actor_self_send",
  "assert_integer_widths",
  "math",
  "regex_pattern_method_dispatch",
  "string",
  "typed_codec_bridge",
  "unicode",
  "vec",
].map((name) => "tests/hew/" + name + "_test.hew");
const sources = (paths) =>
  Object.fromEntries(paths.map((p) => [p, readFileSync(p, "utf8")]));

function native(paths, args = [], status = 0) {
  const run = spawnSync(
    "timeout",
    [
      "-k",
      "10",
      "90",
      resolve(target, "debug/hew"),
      "test",
      "-j",
      "1",
      "--format",
      "json",
      ...args,
      ...paths,
    ],
    { encoding: "utf8" },
  );
  assert.equal(run.status, status, run.stderr);
  const events = run.stdout
    .replaceAll(process.cwd() + "/", "")
    .trim()
    .split("\n")
    .map((s) => JSON.parse(s));
  assert.equal(events.at(-1).event, "run_finished");
  assert.ok(!events.some((e) => e.ok === false), run.stdout);
  return events.filter((e) => e.event === "test_finished");
}

if (process.argv.includes("--native")) {
  const expected = [
    native(sample),
    native(examples, ["--step-budget", "100"], 1),
  ];
  assert.ok(expected[0].length >= 130);
  assert.equal(expected[1].length, 12);
  writeFileSync(oracle, JSON.stringify(expected));
  process.exit(0);
}

const { browserAssets, chromium } = await import("./assets.mjs");
const [passing, negative] = JSON.parse(readFileSync(oracle));
const assets = browserAssets(
  resolve(target, "wasm32-wasip1/debug/hew_runtime.wasm"),
);
const readme = readFileSync("web/hew-browser-compiler/README.md", "utf8").split(
  "## Run tests in a page",
)[1];
const [worker, pageCode] = Array.from(
  readme.matchAll(/```js\n([\s\S]*?)```/g),
  (m) => m[1],
);
const server = createServer(({ url }, res) => {
  if (url === "/") return res.end("<!doctype html>");
  res.setHeader(
    "Content-Type",
    url.endsWith(".wasm") ? "application/wasm" : "text/javascript",
  );
  if (url === "/tests.js") return res.end(worker);
  const file = assets.get(
    url
      .replace(/^\/(compiler|host)\//, "/")
      .replace("hew_runtime.wasm", "runtime.wasm"),
  );
  if (!file) return res.writeHead(404).end();
  res.end(readFileSync(file));
});
const browser = await chromium.launch();
try {
  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  const page = await browser.newPage();
  page.on("pageerror", console.error);

  await page.goto("http://127.0.0.1:" + server.address().port + "/");
  // Execute both examples verbatim. The compiler worker receives its first
  // project immediately, including when the runtime is still downloading.
  const first = await page.evaluate(
    pageCode +
      `
    window.worker=worker;
    new Promise((resolve,reject)=>{
      worker.onerror=e=>reject(new Error(e.message));
      const finish=({data})=>{
        if(data.summary){
          worker.removeEventListener("message",finish);
          resolve(data.summary);
        }
      };
      worker.addEventListener("message",finish);
    })
  `,
  );
  assert.equal(first.passed, 2);
  await page.evaluate(() => {
    window.ask = (request, stopAt) =>
      new Promise((resolve, reject) => {
        const events = [];
        worker.onerror = (e) => reject(new Error(e.message));
        worker.onmessage = ({ data }) => {
          if (data.event) {
            events.push(data);
            if (
              stopAt &&
              data.event === "test_started" &&
              data.identity === stopAt
            )
              worker.postMessage({ stop: true });
          } else if (data.summary || Array.isArray(data.tests))
            resolve({ ...data, events });
        };
        worker.postMessage(request);
      });
  });
  const ask = (request, stopAt) =>
    page.evaluate(([r, s]) => window.ask(r, s), [request, stopAt]);
  for (const [paths, expected, options] of [
    [sample, passing, {}],
    [examples, negative, { step_budget: 100 }],
  ]) {
    const compiled = await ask({ files: sources(paths), options });
    assert.deepEqual(
      compiled.diagnostics.filter((d) => d.severity === "error"),
      [],
    );
    const ids = expected.map((e) => e.identity).sort();
    assert.deepEqual(
      compiled.events
        .filter((e) => e.event === "test_discovered")
        .map((e) => e.identity),
      ids,
    );
    const { events, summary } = await ask({});
    assert.equal(events[0].tests, ids.length);
    assert.equal(events.at(-1).event, "run_finished");
    const results = events.filter((e) => e.event === "test_finished");
    assert.deepEqual(results.map((e) => e.identity).sort(), ids);
    for (const result of results) {
      const reference = expected.find((e) => e.identity === result.identity);
      for (const key of ["selector", "outcome", "kind", "message", "reason"])
        assert.equal(result[key], reference[key], result.identity + " " + key);
      assert.equal(result.report?.seed, reference.report?.seed);
      assert.deepEqual(result.report?.assertion, reference.report?.assertion);
      // A hard worker stop cannot ask a process for its signal-time census.
      if (expected === negative && result.kind !== "timeout")
        assert.equal(result.output, reference.output);
      assert.ok(
        result.end > result.start && result.text.includes(result.identity),
      );
    }
    console.log({
      passed: summary.passed,
      failed: summary.failed,
      ignored: summary.ignored,
    });
    if (expected === negative) {
      assert.match(summary.text, /diff \(-left \+right\)/);
      assert.match(summary.text, /waiting for a task/);
      assert.match(summary.text, /minimal counterexample: \[Int\(-?1\)\]/);
      const failure = results.find((r) => r.name === "shrinks");
      const replay = await ask({
        only: failure.identity,
        seed: failure.report.seed,
      });
      assert.equal(replay.events[2].message, failure.message);
      assert.equal(replay.summary.failed, 1);
    }
  }
  const project = {
    "lib.hew": "pub fn n() -> i64 { 42 } #[test] fn same() {}",
    "app.hew": "import lib.{n}; #[test] fn same() { assert(n() == 42); }",
  };
  const all = await ask({ files: project });
  assert.deepEqual(
    all.tests.map((t) => t.identity),
    ["app.hew::same", "lib.hew::same"],
  );
  assert.equal(
    (await ask({ only: "lib.hew::same", seed: "18446744073709551615" }))
      .events[2].report.seed,
    "18446744073709551615",
  );
  assert.equal(
    (await ask({ files: project, options: { paths: ["app.hew"] } })).tests
      .length,
    1,
  );
  assert.equal(
    (await ask({ files: { "a.hew": "fn main() {}" } })).tests.length,
    0,
  );
  const bad = await ask({
    files: { "bad.hew": '#[test] fn bad() { let x: i64 = "wrong"; }' },
  });
  assert.ok(
    bad.diagnostics.some(
      (d) => d.severity === "error" && d.source_module === "bad.hew",
    ),
  );
  assert.equal((await ask({})).summary.failed, 0);
  const mixed = await ask({
    files: {
      "net.hew":
        'import std.net; #[test] fn safe() {} #[test] #[real_time] fn sock() { let _ = net.connect("localhost:1"); }',
      "fine.hew": "#[test] fn safe() {}",
    },
    options: { filter: "safe" },
  });
  assert.ok(mixed.diagnostics.some((d) => d.message.includes("TCP")));
  assert.equal((await ask({})).summary.passed, 1);
  const isolation = await ask({
    files: {
      "local.hew":
        'import std.fs; #[test] fn write_one() { fs.write("hello","one").expect("write"); } #[test] fn fresh() { assert(!fs.exists("hello")); }',
    },
  });
  assert.equal(isolation.tests.length, 2);
  assert.equal((await ask({})).summary.passed, 2);
  await ask({
    files: {
      "stop.hew":
        "#[test] fn first() {} #[test] fn spin() { while true {} } #[test] fn last() {}",
    },
  });
  const stopped = await ask({}, "stop.hew::spin");
  assert.ok(
    stopped.summary.cancelled &&
      stopped.summary.passed === 1 &&
      stopped.summary.failed === 0,
  );
  assert.equal((await ask({ only: "stop.hew::last" })).summary.passed, 1);
  await ask({
    files: {
      "deep.hew":
        "fn deep(n: i64) -> i64 { if n == 0 { return 0; } 1 + deep(n - 1) } #[test] fn exhaust() { println(deep(100000)); } #[test] fn next() {}",
    },
  });
  const deep = await ask({});
  assert.equal(deep.summary.failed, 1);
  assert.equal(deep.summary.passed, 1);
  assert.match(deep.summary.text, /StackOverflow/);
} finally {
  server.close();
  await browser.close();
}
